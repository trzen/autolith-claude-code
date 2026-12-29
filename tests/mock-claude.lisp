;;;; Standalone SBCL --script fake Claude Code stream-json CLI for tests.

(in-package #:cl-user)

;;;; -- Minimal JSON encoder / decoder --

(defun jobj (&rest pairs)
  (let ((ht (make-hash-table :test 'equal)))
    (loop for (k v) on pairs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(defun jarr (&rest items)
  (coerce items 'vector))

(defun jget (obj &rest keys)
  (reduce (lambda (val key) (and (hash-table-p val) (gethash key val)))
          keys :initial-value obj))

(defun json-write-string (string stream)
  (write-char #\" stream)
  (loop for ch across string
        for code = (char-code ch)
        do (cond
             ((char= ch #\") (write-string "\\\"" stream))
             ((char= ch #\\) (write-string "\\\\" stream))
             ((char= ch #\Newline) (write-string "\\n" stream))
             ((char= ch #\Return) (write-string "\\r" stream))
             ((char= ch #\Tab) (write-string "\\t" stream))
             ((char= ch #\Backspace) (write-string "\\b" stream))
             ((char= ch #\Page) (write-string "\\f" stream))
             ((< code 32) (format stream "\\u~4,'0X" code))
             (t (write-char ch stream))))
  (write-char #\" stream))

(defun json-write (value stream)
  (cond
    ((eq value :true) (write-string "true" stream))
    ((eq value :false) (write-string "false" stream))
    ((or (null value) (eq value :null)) (write-string "null" stream))
    ((stringp value) (json-write-string value stream))
    ((integerp value) (princ value stream))
    ((realp value)
     (let ((*read-default-float-format* 'double-float))
       (format stream "~F" (coerce value 'double-float))))
    ((hash-table-p value)
     (write-char #\{ stream)
     (let ((first-p t))
       (maphash (lambda (k v)
                  (if first-p (setf first-p nil) (write-char #\, stream))
                  (json-write-string k stream)
                  (write-char #\: stream)
                  (json-write v stream))
                value))
     (write-char #\} stream))
    ((vectorp value)
     (write-char #\[ stream)
     (loop for item across value
           for i from 0
           do (when (plusp i) (write-char #\, stream))
              (json-write item stream))
     (write-char #\] stream))
    ((listp value)
     (write-char #\[ stream)
     (loop for item in value
           for i from 0
           do (when (plusp i) (write-char #\, stream))
              (json-write item stream))
     (write-char #\] stream))
    (t (error "Unsupported JSON value: ~S" value))))

(defun json-encode-str (value)
  (with-output-to-string (out)
    (json-write value out)))

(defun parse-strict-decimal (string &key allow-leading-zeros-p)
  "Parse a JSON or decimal number from STRING into an integer or double-float."
  (let* ((len (length string))
         (pos 0)
         (neg-p nil)
         (int-val 0)
         (frac-val 0)
         (frac-digits 0)
         (exp-val 0)
         (float-p nil))
    (when (zerop len)
      (error "Empty number"))
    (when (char= (char string pos) #\-)
      (setf neg-p t)
      (incf pos))
    (when (>= pos len)
      (error "Invalid number: ~S" string))
    (cond
      ((and (not allow-leading-zeros-p) (char= (char string pos) #\0))
       (incf pos)
       (when (and (< pos len) (digit-char-p (char string pos)))
         (error "Leading zeros not allowed in JSON number: ~S" string)))
      ((digit-char-p (char string pos))
       (loop while (and (< pos len) (digit-char-p (char string pos)))
             do (setf int-val (+ (* int-val 10) (digit-char-p (char string pos))))
                (incf pos)))
      (t
       (error "Invalid number: ~S" string)))
    (when (and (< pos len) (char= (char string pos) #\.))
      (setf float-p t)
      (incf pos)
      (let ((frac-start pos))
        (loop while (and (< pos len) (digit-char-p (char string pos)))
              do (setf frac-val (+ (* frac-val 10) (digit-char-p (char string pos))))
                 (incf frac-digits)
                 (incf pos))
        (when (= pos frac-start)
          (error "Invalid fraction in number: ~S" string))))
    (when (and (< pos len) (member (char string pos) '(#\e #\E)))
      (setf float-p t)
      (incf pos)
      (let ((exp-neg-p nil))
        (when (and (< pos len) (member (char string pos) '(#\+ #\-)))
          (setf exp-neg-p (char= (char string pos) #\-))
          (incf pos))
        (let ((exp-start pos))
          (loop while (and (< pos len) (digit-char-p (char string pos)))
                do (setf exp-val (+ (* exp-val 10) (digit-char-p (char string pos))))
                   (incf pos))
          (when (= pos exp-start)
            (error "Invalid exponent in number: ~S" string)))
        (when exp-neg-p
          (setf exp-val (- exp-val)))))
    (unless (= pos len)
      (error "Trailing characters in number: ~S" string))
    (if (not float-p)
        (if neg-p (- int-val) int-val)
        (let* ((scaled    (+ (* int-val (expt 10 frac-digits)) frac-val))
               (total-exp (- exp-val frac-digits))
               (exact     (if (minusp total-exp)
                              (/ scaled (expt 10 (- total-exp)))
                              (* scaled (expt 10 total-exp))))
               (val       (coerce exact 'double-float)))
          (if neg-p (- val) val)))))

(defun json-parse (string)
  (let ((pos 0)
        (len (length string)))
    (labels
        ((ws ()
           (loop while (and (< pos len)
                            (member (char string pos) '(#\Space #\Tab #\Return #\Newline)))
                 do (incf pos)))
         (peek ()
           (when (< pos len) (char string pos)))
         (next ()
           (when (>= pos len)
             (error "Unexpected end of JSON"))
           (prog1 (char string pos) (incf pos)))
         (hex4 ()
           (when (> (+ pos 4) len)
             (error "Truncated \\u escape in JSON at ~D" pos))
           (loop for i from pos below (+ pos 4)
                 unless (digit-char-p (char string i) 16)
                   do (error "Invalid hex digit in \\u escape at ~D" i))
           (let ((val (parse-integer string :start pos :end (+ pos 4) :radix 16)))
             (incf pos 4)
             val))
         (parse-string ()
           (unless (eql (peek) #\")
             (error "Expected JSON string at ~D" pos))
           (next) ; opening "
           (with-output-to-string (out)
             (loop for ch = (next)
                   until (char= ch #\")
                   do (cond
                        ((< (char-code ch) 32)
                         (error "Unescaped control char in JSON string at ~D" pos))
                        ((char= ch #\\)
                         (let ((esc (next)))
                           (case esc
                             (#\" (write-char #\" out))
                             (#\\ (write-char #\\ out))
                             (#\/ (write-char #\/ out))
                             (#\b (write-char #\Backspace out))
                             (#\f (write-char #\Page out))
                             (#\n (write-char #\Newline out))
                             (#\r (write-char #\Return out))
                             (#\t (write-char #\Tab out))
                             (#\u
                              (let ((code (hex4)))
                                (if (and (<= #xD800 code #xDBFF)
                                         (<= (+ pos 6) len)
                                         (char= (char string pos) #\\)
                                         (char= (char string (1+ pos)) #\u))
                                    (progn
                                      (incf pos 2)
                                      (let ((low (hex4)))
                                        (unless (<= #xDC00 low #xDFFF)
                                          (error "Invalid UTF-16 low surrogate in JSON"))
                                        (write-char
                                         (code-char (+ #x10000
                                                       (ash (- code #xD800) 10)
                                                       (- low #xDC00)))
                                         out)))
                                    (write-char (code-char code) out))))
                             (t (error "Invalid JSON escape \\~C at ~D" esc pos)))))
                        (t (write-char ch out))))))
         (parse-number ()
           (let ((start pos))
             (loop while (and (< pos len)
                              (or (digit-char-p (char string pos))
                                  (member (char string pos) '(#\- #\+ #\. #\e #\E))))
                   do (incf pos))
             (parse-strict-decimal (subseq string start pos))))
         (parse-array ()
           (next) ; [
           (ws)
           (if (eql (peek) #\])
               (progn (next) #())
               (let ((items '()))
                 (loop
                   (push (parse-value) items)
                   (ws)
                   (let ((ch (next)))
                     (cond ((char= ch #\]) (return (coerce (nreverse items) 'vector)))
                           ((char= ch #\,) (ws))
                           (t (error "Expected , or ] in JSON array"))))))))
         (parse-object ()
           (next) ; {
           (ws)
           (let ((ht (make-hash-table :test 'equal)))
             (if (eql (peek) #\})
                 (progn (next) ht)
                 (loop
                   (ws)
                   (let ((key (parse-string)))
                     (ws)
                     (unless (char= (next) #\:)
                       (error "Expected : in JSON object"))
                     (setf (gethash key ht) (parse-value)))
                   (ws)
                   (let ((ch (next)))
                     (cond ((char= ch #\}) (return ht))
                           ((char= ch #\,) (ws))
                           (t (error "Expected , or } in JSON object"))))))))
         (parse-value ()
           (ws)
           (let ((ch (peek)))
             (cond
               ((null ch) (error "Unexpected end of JSON"))
               ((char= ch #\{) (parse-object))
               ((char= ch #\[) (parse-array))
               ((char= ch #\") (parse-string))
               ((or (char= ch #\-) (digit-char-p ch)) (parse-number))
               ((and (<= (+ pos 4) len) (string= string "true" :start1 pos :end1 (+ pos 4)))
                (incf pos 4) :true)
               ((and (<= (+ pos 5) len) (string= string "false" :start1 pos :end1 (+ pos 5)))
                (incf pos 5) :false)
               ((and (<= (+ pos 4) len) (string= string "null" :start1 pos :end1 (+ pos 4)))
                (incf pos 4) :null)
               (t (error "Unexpected JSON char ~S at ~D" ch pos))))))
      (let ((value (parse-value)))
        (ws)
        (unless (= pos len)
          (error "Trailing data in JSON at ~D" pos))
        value))))


;;;; -- Mock CLI state & helpers --

(defvar *mode* (or (sb-ext:posix-getenv "MOCK_CLAUDE_MODE") "normal"))
(defvar *counter-file* (sb-ext:posix-getenv "MOCK_COUNTER_FILE"))
(defvar *log-file* (sb-ext:posix-getenv "MOCK_LOG_FILE"))
(defvar *pid* (sb-unix:unix-getpid))
(defvar *argv* (rest sb-ext:*posix-argv*))
(defvar *tools* #())
(defvar *waiting-for-tools* nil)
(defvar *waiting-for-tool-result* nil)
(defvar *pending-users* '())

(defun log-msg (text)
  (when (and *log-file* (plusp (length *log-file*)))
    (with-open-file (f *log-file* :direction :output :if-exists :append
                                  :if-does-not-exist :create
                                  :external-format :utf-8)
      (write-line text f))))

(defun bump-counter ()
  (when (and *counter-file* (plusp (length *counter-file*)))
    (let ((n (or (ignore-errors
                   (with-open-file (f *counter-file* :if-does-not-exist nil)
                     (when f (parse-integer (string-trim '(#\Space #\Tab #\Return #\Newline)
                                                         (read-line f nil "0"))))))
                 0)))
      (with-open-file (f *counter-file* :direction :output :if-exists :supersede
                                        :if-does-not-exist :create)
        (format f "~D" (1+ n))))))

(defun send-json (obj)
  (write-line (json-encode-str obj) *standard-output*)
  (finish-output *standard-output*))

(defun send-event (event)
  (send-json (jobj "type" "stream_event" "event" event)))

(defun has-arg-p (arg)
  (member arg *argv* :test #'string=))

(defun parse-float-env (name default)
  (let ((raw (sb-ext:posix-getenv name)))
    (if (and raw (plusp (length raw)))
        (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) raw)))
          (coerce (parse-strict-decimal trimmed :allow-leading-zeros-p t) 'double-float))
        default)))

(defun sleep-forever ()
  (loop (sleep 0.5)))

(when (string= *mode* "ignore_term")
  (sb-sys:enable-interrupt sb-unix:sigterm :ignore))

(when (string= *mode* "stderr_fail")
  (format *error-output* "First error line~%Second error line~%   ~%")
  (finish-output *error-output*)
  (sb-ext:exit :code 1))

(log-msg (format nil "SPAWN pid=~D cfg=~A argv=~{~A~^ ~}"
                 *pid*
                 (or (sb-ext:posix-getenv "CLAUDE_CONFIG_DIR") "")
                 *argv*))

(defun first-tool-name (&optional (fallback "tool_a"))
  (if (and (vectorp *tools*) (plusp (length *tools*)))
      (or (jget (aref *tools* 0) "name") fallback)
      fallback))

(defun require-field (obj key)
  (unless (hash-table-p obj)
    (error "Expected JSON object for key ~S" key))
  (multiple-value-bind (val present-p) (gethash key obj)
    (unless present-p
      (error "Missing required JSON field ~S" key))
    val))

(defun handle-user (msg)
  (let* ((message (require-field msg "message"))
         (content (require-field message "content")))
    (log-msg (format nil "USER pid=~D content=~A" *pid* (json-encode-str content)))
    (when (eq (jget msg "shouldQuery") :false)
      (cond
        ((string= *mode* "replay_error")
         (send-json (jobj "type" "result" "is_error" :true "result" "replay rejected")))
        ((string= *mode* "replay_hang")
         (sleep-forever))
        ((and (string= *mode* "resume_replay_error") (has-arg-p "--resume"))
         (send-json (jobj "type" "result" "is_error" :true "result" "resume replay failed")))
        (t
         (send-json (jobj "type" "result" "is_error" :false))))
      (return-from handle-user nil))

    (when (member *mode* '("hang" "ignore_term") :test #'string=)
      (send-event (jobj "type" "message_start"
                        "message" (jobj "id" "msg_hang"
                                        "usage" (jobj "input_tokens" 5))))
      (sleep-forever))

    (when (member *mode* '("multi_step" "multi_step_cache") :test #'string=)
      (let ((u1 (jobj "input_tokens" 37 "output_tokens" 1)))
        (when (string= *mode* "multi_step_cache")
          (setf (gethash "cache_creation_input_tokens" u1) 17))
        (send-event (jobj "type" "message_start"
                          "message" (jobj "id" "msg_ms1" "type" "message" "role" "assistant"
                                          "model" "claude-opus-5-6" "content" #() "usage" u1)))
        (send-event (jobj "type" "content_block_start" "index" 0
                          "content_block" (jobj "type" "text" "text" "")))
        (send-event (jobj "type" "content_block_delta" "index" 0
                          "delta" (jobj "type" "text_delta" "text" "part1 ")))
        (send-event (jobj "type" "content_block_stop" "index" 0))
        (send-event (jobj "type" "message_delta"
                          "delta" (jobj "stop_reason" "max_tokens")
                          "usage" (jobj "output_tokens" 10)))
        (send-event (jobj "type" "message_stop"))
        (send-event (jobj "type" "message_start"
                          "message" (jobj "id" "msg_ms2" "type" "message" "role" "assistant"
                                          "model" "claude-opus-5-6" "content" #()
                                          "usage" (jobj "input_tokens" 97
                                                        "cache_read_input_tokens" 200
                                                        "cache_creation_input_tokens" 51
                                                        "output_tokens" 1))))
        (send-event (jobj "type" "content_block_start" "index" 0
                          "content_block" (jobj "type" "text" "text" "")))
        (send-event (jobj "type" "content_block_delta" "index" 0
                          "delta" (jobj "type" "text_delta" "text" "part2")))
        (send-event (jobj "type" "content_block_stop" "index" 0))
        (send-event (jobj "type" "message_delta"
                          "delta" (jobj "stop_reason" "end_turn")
                          "usage" (jobj "output_tokens" 26)))
        (send-event (jobj "type" "message_stop"))
        (send-json (jobj "type" "assistant" "uuid" "uuid-ms"))
        (send-json (jobj "type" "result" "is_error" :false)))
      (return-from handle-user nil))

    (when (string= *mode* "big_output")
      (send-event (jobj "type" "message_start"
                        "message" (jobj "id" "msg_big" "usage" (jobj "input_tokens" 5))))
      (send-event (jobj "type" "content_block_start" "index" 0
                        "content_block" (jobj "type" "text" "text" "")))
      (send-event (jobj "type" "content_block_delta" "index" 0
                        "delta" (jobj "type" "text_delta"
                                      "text" (make-string (* 2 1024 1024) :initial-element #\x))))
      (send-event (jobj "type" "content_block_stop" "index" 0))
      (send-event (jobj "type" "message_delta"
                        "delta" (jobj "stop_reason" "end_turn")
                        "usage" (jobj "output_tokens" 50)))
      (send-event (jobj "type" "message_stop"))
      (send-json (jobj "type" "assistant" "uuid" "uuid-big"))
      (send-json (jobj "type" "result" "is_error" :false))
      (return-from handle-user nil))

    (when (string= *mode* "unknown_tool")
      (send-event (jobj "type" "message_start"
                        "message" (jobj "id" "msg_unk" "usage" (jobj "input_tokens" 5))))
      (send-event (jobj "type" "content_block_start" "index" 0
                        "content_block" (jobj "type" "tool_use" "id" "toolu_unk"
                                              "name" "mcp__al__missing" "input" (jobj))))
      (send-event (jobj "type" "content_block_stop" "index" 0))
      (send-event (jobj "type" "message_delta"
                        "delta" (jobj "stop_reason" "tool_use")
                        "usage" (jobj "output_tokens" 5)))
      (send-event (jobj "type" "message_stop"))
      (return-from handle-user nil))

    (when (string= *mode* "bare_tool")
      (send-event (jobj "type" "message_start"
                        "message" (jobj "id" "msg_bare" "usage" (jobj "input_tokens" 5))))
      (send-event (jobj "type" "content_block_start" "index" 0
                        "content_block" (jobj "type" "tool_use" "id" "toolu_bare"
                                              "name" "tool_a" "input" (jobj))))
      (send-event (jobj "type" "content_block_stop" "index" 0))
      (send-event (jobj "type" "message_delta"
                        "delta" (jobj "stop_reason" "tool_use")
                        "usage" (jobj "output_tokens" 5)))
      (send-event (jobj "type" "message_stop"))
      (return-from handle-user nil))

    (when (string= *mode* "parallel_tools")
      (let ((prefixed (concatenate 'string "mcp__al__" (first-tool-name))))
        (send-event (jobj "type" "message_start"
                          "message" (jobj "id" "msg_par" "usage" (jobj "input_tokens" 5))))
        (send-event (jobj "type" "content_block_start" "index" 0
                          "content_block" (jobj "type" "tool_use" "id" "toolu_p1"
                                                "name" prefixed "input" (jobj))))
        (send-event (jobj "type" "content_block_stop" "index" 0))
        (send-event (jobj "type" "content_block_start" "index" 1
                          "content_block" (jobj "type" "tool_use" "id" "toolu_p2"
                                                "name" prefixed "input" (jobj))))
        (send-event (jobj "type" "content_block_stop" "index" 1))
        (send-event (jobj "type" "message_delta"
                          "delta" (jobj "stop_reason" "tool_use")
                          "usage" (jobj "output_tokens" 5)))
        (send-event (jobj "type" "message_stop")))
      (return-from handle-user nil))

    (when (string= *mode* "duplicate_tool_id")
      (let ((prefixed (concatenate 'string "mcp__al__" (first-tool-name))))
        (send-event (jobj "type" "message_start"
                          "message" (jobj "id" "msg_dup" "usage" (jobj "input_tokens" 5))))
        (send-event (jobj "type" "content_block_start" "index" 0
                          "content_block" (jobj "type" "tool_use" "id" "toolu_dup"
                                                "name" prefixed "input" (jobj))))
        (send-event (jobj "type" "content_block_stop" "index" 0))
        (send-event (jobj "type" "content_block_start" "index" 1
                          "content_block" (jobj "type" "tool_use" "id" "toolu_dup"
                                                "name" prefixed "input" (jobj))))
        (send-event (jobj "type" "content_block_stop" "index" 1))
        (send-event (jobj "type" "message_delta"
                          "delta" (jobj "stop_reason" "tool_use")
                          "usage" (jobj "output_tokens" 5)))
        (send-event (jobj "type" "message_stop")))
      (return-from handle-user nil))

    (let ((text0 (if (and (vectorp content) (plusp (length content)))
                     (or (jget (aref content 0) "text") "")
                     "")))
      (if (or (string= *mode* "force_tool_a")
              (and (plusp (length *tools*))
                   (or (search "call_long_tool" text0)
                       (search "call_tool_now" text0))))
          (let ((tname (if (string= *mode* "force_tool_a") "tool_a" (first-tool-name))))
            (setf *waiting-for-tool-result* t)
            (send-event (jobj "type" "message_start"
                              "message" (jobj "id" "msg_1" "usage" (jobj "input_tokens" 12))))
            (send-event (jobj "type" "content_block_start" "index" 0
                              "content_block" (jobj "type" "tool_use" "id" "toolu_1"
                                                    "name" (concatenate 'string "mcp__al__" tname)
                                                    "input" (jobj))))
            (send-event (jobj "type" "content_block_delta" "index" 0
                              "delta" (jobj "type" "input_json_delta"
                                            "partial_json" "{\"k\":\"v\"}")))
            (send-event (jobj "type" "content_block_stop" "index" 0))
            (send-event (jobj "type" "message_delta"
                              "delta" (jobj "stop_reason" "tool_use")
                              "usage" (jobj "output_tokens" 5)))
            (send-event (jobj "type" "message_stop"))
            (send-json (jobj "type" "assistant" "uuid" "uuid-1"))
            (send-json
             (jobj "type" "control_request"
                   "request_id" "mcp-call-1"
                   "request" (jobj "subtype" "mcp_message"
                                   "server_name" "al"
                                   "message" (jobj "jsonrpc" "2.0"
                                                   "id" 2
                                                   "method" "tools/call"
                                                   "params" (jobj "name" tname
                                                                  "arguments" (jobj "k" "v")
                                                                  "_meta" (jobj "claudecode/toolUseId" "toolu_1")))))))
          (progn
            (send-event (jobj "type" "message_start"
                              "message" (jobj "id" "msg_s" "type" "message" "role" "assistant"
                                              "model" "claude-opus-5-6" "content" #()
                                              "usage" (jobj "input_tokens" 4 "output_tokens" 1))))
            (send-event (jobj "type" "content_block_start" "index" 0
                              "content_block" (jobj "type" "text" "text" "")))
            (send-event (jobj "type" "content_block_delta" "index" 0
                              "delta" (jobj "type" "text_delta"
                                            "text" (format nil "ok pid=~D" *pid*))))
            (send-event (jobj "type" "content_block_stop" "index" 0))
            (send-event (jobj "type" "message_delta"
                              "delta" (jobj "stop_reason" "end_turn")
                              "usage" (jobj "output_tokens" 3)))
            (send-event (jobj "type" "message_stop"))
            (send-json (jobj "type" "assistant" "uuid" "uuid-s"))
            (send-json (jobj "type" "result" "is_error" :false)))))))

(loop for raw = (read-line *standard-input* nil nil)
      while raw
      for trimmed = (string-trim '(#\Space #\Tab #\Return #\Newline) raw)
      when (plusp (length trimmed))
        do (let* ((msg   (json-parse trimmed))
                  (mtype (jget msg "type")))
             (cond
               ((equal mtype "control_request")
                (let* ((rid (require-field msg "request_id"))
                       (req (require-field msg "request"))
                       (sub (require-field req "subtype")))
                  (log-msg (format nil "CTRL pid=~D subtype=~A req=~A"
                                   *pid* sub (json-encode-str req)))
                  (cond
                    ((equal sub "initialize")
                     (when (string= *mode* "init_hang")
                       (sleep-forever))
                     (cond
                       ((and (string= *mode* "resume_init_error") (has-arg-p "--resume"))
                        (send-json
                         (jobj "type" "control_response"
                               "response" (jobj "subtype" "error"
                                                "request_id" rid
                                                "error" "resume failed"))))
                       (t
                        (when (and (nth-value 1 (gethash "sdkMcpServers" req))
                                   (not (string= *mode* "stdin_block")))
                          (setf *waiting-for-tools* t)
                          (send-json
                           (jobj "type" "control_request"
                                 "request_id" "mcp-list"
                                 "request" (jobj "subtype" "mcp_message"
                                                 "server_name" "al"
                                                 "message" (jobj "jsonrpc" "2.0"
                                                                 "id" 1
                                                                 "method" "tools/list")))))
                        (send-json
                         (jobj "type" "control_response"
                               "response"
                               (jobj "subtype" "success"
                                     "request_id" rid
                                     "response"
                                     (jobj "models"
                                           (jarr
                                            (jobj "value" "default"
                                                  "resolvedModel" "claude-opus-5-6"
                                                  "displayName" "Default")
                                            (jobj "value" "opus"
                                                  "resolvedModel" "claude-opus-5-6"
                                                  "displayName" "Opus 5.6"
                                                  "supportedEffortLevels" (jarr "low" "medium" "high" "xhigh" "max")
                                                  "supportsAdaptiveThinking" :true)
                                            (jobj "value" "claude-opus-4-6"
                                                  "resolvedModel" "claude-opus-4-6"
                                                  "displayName" "Opus 4.6"
                                                  "supportedEffortLevels" (jarr "low" "medium" "high" "max")
                                                  "supportsAdaptiveThinking" :true)
                                            (jobj "value" "claude-haiku-4-5-20251001"
                                                  "resolvedModel" "claude-haiku-4-5-20251001"
                                                  "displayName" "Haiku 4.5"))))))
                        (when (string= *mode* "stdin_block")
                          (sleep-forever)))))
                    ((equal sub "get_usage")
                     (let ((delay (parse-float-env "MOCK_USAGE_DELAY" 0.0d0))
                           (pct   (parse-float-env "MOCK_USAGE_PCT" 42.3d0)))
                       (when (plusp delay)
                         (sleep delay))
                       (bump-counter)
                       (send-json
                        (jobj "type" "control_response"
                              "response"
                              (jobj "subtype" "success"
                                    "request_id" rid
                                    "response"
                                    (jobj "rate_limits"
                                          (jobj "five_hour" (jobj "utilization" pct
                                                                  "resets_at" "2026-12-29T05:00:00+00:00")
                                                "seven_day" (jobj "utilization" 17.8d0
                                                                  "resets_at" "2027-01-03T00:00:00+00:00"))))))))
                    ((equal sub "apply_flag_settings")
                     (send-json
                      (jobj "type" "control_response"
                            "response" (jobj "subtype" "success"
                                             "request_id" rid
                                             "response" (jobj))))))))
               ((equal mtype "control_response")
                (let ((res (jget msg "response" "response" "mcp_response" "result")))
                  (when (hash-table-p res)
                    (cond
                      ((nth-value 1 (gethash "tools" res))
                       (setf *tools* (or (jget res "tools") #())
                             *waiting-for-tools* nil)
                       (log-msg (format nil "TOOLS pid=~D names=~A"
                                        *pid*
                                        (json-encode-str
                                         (map 'vector (lambda (tool) (jget tool "name")) *tools*))))
                       (let ((queued (nreverse *pending-users*)))
                         (setf *pending-users* '())
                         (dolist (q queued) (handle-user q))))
                      ((nth-value 1 (gethash "content" res))
                       (setf *waiting-for-tool-result* nil)
                       (log-msg (format nil "TOOL_RESULT pid=~D res=~A" *pid* (json-encode-str res)))
                       (send-event (jobj "type" "message_start"
                                         "message" (jobj "id" "msg_2" "usage" (jobj "input_tokens" 10))))
                       (send-event (jobj "type" "content_block_start" "index" 0
                                         "content_block" (jobj "type" "text" "text" "")))
                       (send-event (jobj "type" "content_block_delta" "index" 0
                                         "delta" (jobj "type" "text_delta"
                                                       "text" (format nil "pid=~D done" *pid*))))
                       (send-event (jobj "type" "content_block_stop" "index" 0))
                       (send-event (jobj "type" "message_delta"
                                         "delta" (jobj "stop_reason" "end_turn")
                                         "usage" (jobj "output_tokens" 7)))
                       (send-event (jobj "type" "message_stop"))
                       (send-json (jobj "type" "assistant" "uuid" "uuid-2"))
                       (send-json (jobj "type" "result" "is_error" :false)))))))
               ((equal mtype "user")
                (cond
                  (*waiting-for-tools*
                   (push msg *pending-users*))
                  (*waiting-for-tool-result*
                   (let* ((message (require-field msg "message"))
                          (content (require-field message "content")))
                     (log-msg (format nil "QUEUED_USER pid=~D content=~A"
                                      *pid* (json-encode-str content)))))
                  (t
                   (handle-user msg)))))))
