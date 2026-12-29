(in-package #:autolith-claude-code/tests)

(defvar *tests* '())

(defmacro deftest (name &body body)
  `(progn
     (setf *tests* (remove ',name *tests* :key #'car))
     (setf *tests* (append *tests* (list (cons ',name (lambda () ,@body)))))))

(defun find-sbcl-binary ()
  (or (uiop:getenv "AUTOLITH_SBCL")
      (let ((argv0 (first sb-ext:*posix-argv*)))
        (when (and (stringp argv0) (search "sbcl" argv0 :test #'char-equal))
          argv0))
      "sbcl"))

(defun mock-cli-script-path ()
  (uiop:native-namestring
   (asdf:system-relative-pathname "autolith-claude-code" "tests/mock-claude.lisp")))

(defun sh-single-quote (string)
  (with-output-to-string (out)
    (write-char #\' out)
    (loop for ch across string
          do (if (char= ch #\')
                 (write-string "'\\''" out)
                 (write-char ch out)))
    (write-char #\' out)))

(defun make-mock-cli-executable (dir)
  "Create an executable trampoline in DIR launching tests/mock-claude.lisp
with the running SBCL binary."
  (let ((path (uiop:native-namestring (merge-pathnames "mock-claude" dir))))
    (with-open-file (out path :direction :output :if-exists :supersede :if-does-not-exist :create)
      (format out "#!/bin/sh~%exec ~A --script ~A \"$@\"~%"
              (sh-single-quote (find-sbcl-binary))
              (sh-single-quote (mock-cli-script-path))))
    (sb-posix:chmod path #o755)
    path))

(defun make-temp-dir ()
  (let ((dir (uiop:ensure-directory-pathname
              (format nil "/tmp/autolith-claude-code-test-~A/" (acc::random-hex 6)))))
    (ensure-directories-exist dir)
    dir))

(defun copy-hash-table (table)
  (let ((copy (make-hash-table :test (hash-table-test table))))
    (maphash (lambda (k v) (setf (gethash k copy) v)) table)
    copy))

(defun restore-hash-table (target snapshot)
  (clrhash target)
  (maphash (lambda (k v) (setf (gethash k target) v)) snapshot))

(defun snapshot-env (names)
  (mapcar (lambda (name) (cons name (uiop:getenv name))) names))

(defun restore-env (snapshot)
  (dolist (entry snapshot)
    (if (cdr entry)
        (sb-posix:setenv (car entry) (cdr entry) 1)
        (sb-posix:unsetenv (car entry)))))

(defun read-all (stream)
  (with-output-to-string (out)
    (loop for ch = (read-char stream nil nil)
          while ch do (write-char ch out))))

(defun read-until (stream needle)
  (let ((buf (make-string-output-stream)))
    (loop for line = (read-line stream nil nil)
          while line
          do (write-line line buf)
          when (search needle line)
            return (get-output-stream-string buf))))

(defun close-new-sessions (pre-existing)
  "Close only sessions created after PRE-EXISTING snapshot."
  (let ((created (remove-if (lambda (s) (member s pre-existing :test #'eq))
                            (sb-thread:with-mutex (acc::*sessions-lock*)
                              (copy-list acc::*sessions*)))))
    (mapc #'acc::close-session created)
    (when created
      (loop repeat 40
            while (some (lambda (s)
                          (sb-thread:with-mutex (acc::*sessions-lock*)
                            (member s acc::*sessions* :test #'eq)))
                        created)
            do (sleep 0.05)))))

(defmacro with-isolated-provider-state ((&optional tmp-var) &body body)
  (let ((dir         (or tmp-var (gensym "TMP")))
        (env-snap    (gensym "ENV"))
        (pre-sess    (gensym "SESS"))
        (overage     (gensym "OVERAGE"))
        (usage       (gensym "USAGE"))
        (caps        (gensym "CAPS"))
        (old-exe     (gensym "EXE"))
        (old-cache   (gensym "CACHE"))
        (old-extra   (gensym "EXTRA"))
        (old-allow   (gensym "ALLOW"))
        (old-start   (gensym "START"))
        (old-replay  (gensym "REPLAY"))
        (old-ucache  (gensym "UCACHE"))
        (old-max     (gensym "MAX")))
    `(let* ((,dir        (make-temp-dir))
            (,env-snap   (snapshot-env '("CLAUDE_CONFIG_DIR" "CLAUDE_CODE_OAUTH_TOKEN"
                                         "MOCK_CLAUDE_MODE" "MOCK_LOG_FILE" "MOCK_COUNTER_FILE"
                                         "MOCK_USAGE_PCT" "MOCK_USAGE_DELAY"
                                         "MOCK_API_FORCE_TOOL_NAME" "MOCK_API_STOP_REASON"
                                         "MOCK_API_TOOL_JSON")))
            (,pre-sess   (sb-thread:with-mutex (acc::*sessions-lock*)
                           (copy-list acc::*sessions*)))
            (,overage    (sb-thread:with-mutex (acc::*extra-usage-lock*)
                           (copy-hash-table acc::*extra-usage-windows*)))
            (,usage      (sb-thread:with-mutex (acc::*usage-cache-lock*)
                           (copy-hash-table acc::*usage-cache-entries*)))
            (,caps       (sb-thread:with-mutex (acc::*model-capabilities-lock*)
                           (copy-hash-table acc::*model-capabilities*)))
            (,old-exe    acc:*claude-executable*)
            (,old-cache  acc::*cache-directory*)
            (,old-extra  acc::*extra-environment*)
            (,old-allow  acc:*allow-extra-usage*)
            (,old-start  acc:*startup-timeout-seconds*)
            (,old-replay acc:*replay-timeout-seconds*)
            (,old-ucache acc:*usage-cache-seconds*)
            (,old-max    acc::*maximum-idle-processes*))
       (unwind-protect
            (progn
              (setf acc::*cache-directory* (merge-pathnames "cache/" ,dir))
              (sb-posix:setenv "CLAUDE_CONFIG_DIR"
                               (uiop:native-namestring (merge-pathnames "cfg/" ,dir))
                               1)
              (sb-posix:unsetenv "CLAUDE_CODE_OAUTH_TOKEN")
              ,@body)
         (close-new-sessions ,pre-sess)
         (setf acc:*claude-executable*        ,old-exe
               acc::*cache-directory*         ,old-cache
               acc::*extra-environment*       ,old-extra
               acc:*allow-extra-usage*        ,old-allow
               acc:*startup-timeout-seconds*  ,old-start
               acc:*replay-timeout-seconds*   ,old-replay
               acc:*usage-cache-seconds*      ,old-ucache
               acc::*maximum-idle-processes*  ,old-max)
         (sb-thread:with-mutex (acc::*extra-usage-lock*)
           (restore-hash-table acc::*extra-usage-windows* ,overage))
         (sb-thread:with-mutex (acc::*usage-cache-lock*)
           (restore-hash-table acc::*usage-cache-entries* ,usage))
         (sb-thread:with-mutex (acc::*model-capabilities-lock*)
           (restore-hash-table acc::*model-capabilities* ,caps))
         (restore-env ,env-snap)
         (ignore-errors (uiop:delete-directory-tree ,dir :validate t))))))

(defmacro with-mock-cli ((&key (mode "normal") tmp-var log-var) &body body)
  (let ((dir (or tmp-var (gensym "TMP"))))
    `(with-isolated-provider-state (,dir)
       (let (,@(when log-var
                 `((,log-var (concatenate 'string (uiop:native-namestring ,dir) "mock.log")))))
         (setf acc:*claude-executable* (make-mock-cli-executable ,dir))
         (sb-posix:setenv "MOCK_CLAUDE_MODE" ,mode 1)
         ,@(if log-var
               `((sb-posix:setenv "MOCK_LOG_FILE" ,log-var 1))
               '((sb-posix:unsetenv "MOCK_LOG_FILE")))
         ,@body))))

;;;; -- In-process SBCL loopback Anthropic Messages API simulator --

(defun read-http-header-octets (stream)
  "Read bytes from binary STREAM until CRLFCRLF; return UTF-8 header string or NIL on EOF."
  (let ((buf (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for b = (read-byte stream nil nil)
          while b
          do (vector-push-extend b buf)
             (let ((n (length buf)))
               (when (and (>= n 4)
                          (= (aref buf (- n 4)) 13)
                          (= (aref buf (- n 3)) 10)
                          (= (aref buf (- n 2)) 13)
                          (= (aref buf (- n 1)) 10))
                 (return (sb-ext:octets-to-string buf :external-format :utf-8)))))))

(defun read-exact-octets (stream count)
  (let ((buf (make-array count :element-type '(unsigned-byte 8)))
        (pos 0))
    (loop while (< pos count)
          for n = (read-sequence buf stream :start pos :end count)
          when (= n pos)
            do (error "Premature EOF reading HTTP body (~D of ~D bytes)." pos count)
          do (setf pos n))
    buf))

(defun read-crlf-line (stream)
  (let ((buf (make-array 32 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for b = (read-byte stream nil nil)
          while b
          do (vector-push-extend b buf)
             (let ((n (length buf)))
               (when (and (>= n 2) (= (aref buf (- n 2)) 13) (= (aref buf (- n 1)) 10))
                 (return (sb-ext:octets-to-string (subseq buf 0 (- n 2))
                                                  :external-format :utf-8)))))))

(defun read-chunked-octets (stream)
  (let ((chunks '())
        (total 0)
        (done-p nil))
    (loop for line = (read-crlf-line stream)
          while line
          for semi = (position #\; line)
          for size-str = (string-trim '(#\Space #\Tab) (if semi (subseq line 0 semi) line))
          do (unless (and (plusp (length size-str))
                          (every (lambda (c) (digit-char-p c 16)) size-str))
               (error "Invalid chunked HTTP size line: ~S" line))
             (let ((size (parse-integer size-str :radix 16)))
               (when (zerop size)
                 (loop for trailer = (read-crlf-line stream)
                       unless trailer
                         do (error "Premature EOF reading chunked HTTP trailers.")
                       until (zerop (length trailer)))
                 (setf done-p t)
                 (return))
               (let ((data (read-exact-octets stream size))
                     (crlf (read-exact-octets stream 2)))
                 (unless (and (= (aref crlf 0) 13) (= (aref crlf 1) 10))
                   (error "Malformed chunked HTTP framing: expected CRLF after chunk."))
                 (push data chunks)
                 (incf total (length data)))))
    (unless done-p
      (error "Premature EOF reading chunked HTTP body."))
    (let ((out (make-array total :element-type '(unsigned-byte 8)))
          (pos 0))
      (dolist (c (nreverse chunks) out)
        (replace out c :start1 pos)
        (incf pos (length c))))))

(defun write-utf8 (stream string)
  (write-sequence (sb-ext:string-to-octets string :external-format :utf-8) stream)
  (finish-output stream))

(defun write-http-error (stream status reason)
  (write-utf8 stream
              (format nil "HTTP/1.1 ~D ~A~C~CContent-Length: 0~C~CConnection: close~C~C~C~C"
                      status reason #\Return #\Newline #\Return #\Newline
                      #\Return #\Newline #\Return #\Newline)))

(defun handle-loopback-client (client log-path state-lock counter-cell)
  (unwind-protect
       (ignore-errors
         (let* ((stream (sb-bsd-sockets:socket-make-stream
                         client :input t :output t
                                :element-type '(unsigned-byte 8)
                                :buffering :none :auto-close t))
                (header-text (read-http-header-octets stream)))
           (when header-text
             (let* ((lines         (uiop:split-string header-text :separator '(#\Newline)))
                    (req-line      (string-trim '(#\Return #\Space) (first lines)))
                    (parts         (uiop:split-string req-line :separator '(#\Space)))
                    (method        (first parts))
                    (path          (second parts))
                    (version       (third parts))
                    (length-val    nil)
                    (bad-header-p  nil)
                    (chunked-p     nil))
               (cond
                 ((not (and (= (length parts) 3)
                            (plusp (length path))
                            (uiop:string-prefix-p "HTTP/" version)))
                  (write-http-error stream 400 "Bad Request"))
                 ((not (string= method "POST"))
                  (write-http-error stream 405 "Method Not Allowed"))
                 (t
                  (dolist (raw (rest lines))
                    (let* ((line  (string-trim '(#\Return #\Space) raw))
                           (colon (position #\: line)))
                      (when (plusp (length line))
                        (if (null colon)
                            (setf bad-header-p t)
                            (let ((k (string-downcase (string-trim '(#\Space #\Tab) (subseq line 0 colon))))
                                  (v (string-trim '(#\Space #\Tab) (subseq line (1+ colon)))))
                              (cond
                                ((string= k "content-length")
                                 (if (and (plusp (length v)) (every #'digit-char-p v))
                                     (let ((n (parse-integer v)))
                                       (if (and length-val (/= length-val n))
                                           (setf bad-header-p t)
                                           (setf length-val n)))
                                     (setf bad-header-p t)))
                                ((and (string= k "transfer-encoding")
                                      (search "chunked" (string-downcase v)))
                                 (setf chunked-p t))))))))
                  (if bad-header-p
                      (write-http-error stream 400 "Bad Request")
                      (multiple-value-bind (body ok-p)
                          (handler-case
                              (let* ((body-octets (cond
                                                    (chunked-p  (read-chunked-octets stream))
                                                    (length-val (read-exact-octets stream length-val))
                                                    (t          #())))
                                     (body-str    (sb-ext:octets-to-string body-octets :external-format :utf-8)))
                                (if (plusp (length body-str))
                                    (let ((decoded (json-decode body-str)))
                                      (if (hash-table-p decoded)
                                          (values decoded t)
                                          (values nil nil)))
                                    (values nil nil)))
                            (error () (values nil nil)))
                        (cond
                          ((not (uiop:string-prefix-p "/v1/messages" path))
                           (write-utf8 stream
                                       (format nil "HTTP/1.1 200 OK~C~CContent-Type: application/json~C~CContent-Length: 2~C~CConnection: close~C~C~C~C{}"
                                               #\Return #\Newline #\Return #\Newline
                                               #\Return #\Newline #\Return #\Newline #\Return #\Newline)))
                          ((not ok-p)
                           (write-http-error stream 400 "Bad Request"))
                          (t
                           (let ((req-num nil))
                             (sb-thread:with-mutex (state-lock)
                               (incf (car counter-cell))
                               (setf req-num (car counter-cell))
                               (with-open-file (f log-path :direction :output :if-exists :append
                                                           :if-does-not-exist :create
                                                           :external-format :utf-8)
                                 (write-line (json-encode (json-object "request_number" req-num
                                                                       "path" path
                                                                       "body" body))
                                             f)))
                             (let* ((forced   (uiop:getenv "MOCK_API_FORCE_TOOL_NAME"))
                                    (mcp-tool (or (and forced (plusp (length forced)) forced)
                                                  (let ((tools (acc::at body "tools")))
                                                    (when (vectorp tools)
                                                      (loop for tool across tools
                                                            for name = (acc::at tool "name")
                                                            when (and (stringp name)
                                                                      (uiop:string-prefix-p "mcp__al__" name))
                                                              return name)))))
                                    (model    (or (acc::at body "model") "claude-opus-5-6"))
                                    (events
                                      (if (and (= req-num 1) mcp-tool)
                                          (let ((stop-reason (let ((v (uiop:getenv "MOCK_API_STOP_REASON")))
                                                               (if (and v (plusp (length v))) v "tool_use")))
                                                (tool-json   (let ((v (uiop:getenv "MOCK_API_TOOL_JSON")))
                                                               (if (and v (plusp (length v))) v "{}"))))
                                            (list
                                             (cons "message_start"
                                                   (json-object "type" "message_start"
                                                                "message" (json-object
                                                                           "id" "msg_sim_1" "type" "message"
                                                                           "role" "assistant" "model" model
                                                                           "content" #()
                                                                           "stop_reason" nil "stop_sequence" nil
                                                                           "usage" (json-object "input_tokens" 20
                                                                                                "output_tokens" 1))))
                                             (cons "content_block_start"
                                                   (json-object "type" "content_block_start" "index" 0
                                                                "content_block" (json-object "type" "tool_use"
                                                                                             "id" "toolu_sim_1"
                                                                                             "name" mcp-tool
                                                                                             "input" (json-object))))
                                             (cons "content_block_delta"
                                                   (json-object "type" "content_block_delta" "index" 0
                                                                "delta" (json-object "type" "input_json_delta"
                                                                                     "partial_json" tool-json)))
                                             (cons "content_block_stop"
                                                   (json-object "type" "content_block_stop" "index" 0))
                                             (cons "message_delta"
                                                   (json-object "type" "message_delta"
                                                                "delta" (json-object "stop_reason" stop-reason
                                                                                     "stop_sequence" nil)
                                                                "usage" (json-object "output_tokens" 8)))
                                             (cons "message_stop"
                                                   (json-object "type" "message_stop"))))
                                          (list
                                           (cons "message_start"
                                                 (json-object "type" "message_start"
                                                              "message" (json-object
                                                                         "id" (format nil "msg_sim_~D" req-num)
                                                                         "type" "message" "role" "assistant"
                                                                         "model" model "content" #()
                                                                         "stop_reason" nil "stop_sequence" nil
                                                                         "usage" (json-object "input_tokens" 25
                                                                                              "output_tokens" 1))))
                                           (cons "content_block_start"
                                                 (json-object "type" "content_block_start" "index" 0
                                                              "content_block" (json-object "type" "text" "text" "")))
                                           (cons "content_block_delta"
                                                 (json-object "type" "content_block_delta" "index" 0
                                                              "delta" (json-object "type" "text_delta"
                                                                                   "text" (format nil "sim reply ~D" req-num))))
                                           (cons "content_block_stop"
                                                 (json-object "type" "content_block_stop" "index" 0))
                                           (cons "message_delta"
                                                 (json-object "type" "message_delta"
                                                              "delta" (json-object "stop_reason" "end_turn"
                                                                                   "stop_sequence" nil)
                                                              "usage" (json-object "output_tokens" 5)))
                                           (cons "message_stop"
                                                 (json-object "type" "message_stop"))))))
                               (write-utf8 stream
                                           (format nil "HTTP/1.1 200 OK~C~CContent-Type: text/event-stream~C~CCache-Control: no-cache~C~CConnection: close~C~C~C~C"
                                                   #\Return #\Newline #\Return #\Newline
                                                   #\Return #\Newline #\Return #\Newline #\Return #\Newline))
                               (dolist (ev events)
                                 (write-utf8 stream
                                             (format nil "event: ~A~%data: ~A~2%"
                                                     (car ev) (json-encode (cdr ev)))))))))))))))))
    (ignore-errors (sb-bsd-sockets:socket-close client))))

(defun start-loopback-api (log-path)
  (let ((listener       (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
        (stop-p         nil)
        (state-lock     (sb-thread:make-mutex :name "mock-anthropic-api"))
        (counter-cell   (list 0))
        (active-clients '()))
    (setf (sb-bsd-sockets:sockopt-reuse-address listener) t)
    (sb-bsd-sockets:socket-bind listener #(127 0 0 1) 0)
    (sb-bsd-sockets:socket-listen listener 16)
    (let* ((port (nth-value 1 (sb-bsd-sockets:socket-name listener)))
           (thread (sb-thread:make-thread
                    (lambda ()
                      (loop until stop-p
                            for client = (ignore-errors (sb-bsd-sockets:socket-accept listener))
                            while client
                            do (let ((c client)
                                     (entry (cons client nil))
                                     (accepted-p nil))
                                 (sb-thread:with-mutex (state-lock)
                                   (unless stop-p
                                     (push entry active-clients)
                                     (setf accepted-p t)))
                                 (if accepted-p
                                     (let ((cthread
                                             (sb-thread:make-thread
                                              (lambda ()
                                                (unwind-protect
                                                     (handle-loopback-client c log-path state-lock counter-cell)
                                                  (sb-thread:with-mutex (state-lock)
                                                    (setf active-clients (delete entry active-clients :test #'eq)))))
                                              :name "mock-anthropic-api client")))
                                       (sb-thread:with-mutex (state-lock)
                                         (setf (cdr entry) cthread)))
                                     (ignore-errors (sb-bsd-sockets:socket-close c))))))
                    :name "mock-anthropic-api accept")))
      (values port
              (lambda ()
                (sb-thread:with-mutex (state-lock)
                  (setf stop-p t))
                ;; Wake up blocking socket-accept on loopback, then close listener.
                (ignore-errors
                  (let ((wake (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
                    (unwind-protect
                         (sb-bsd-sockets:socket-connect wake #(127 0 0 1) port)
                      (ignore-errors (sb-bsd-sockets:socket-close wake)))))
                (ignore-errors (sb-bsd-sockets:socket-close listener))
                (ignore-errors (sb-thread:join-thread thread :timeout 2))
                ;; Shutdown active client sockets to wake blocked readers, then join
                ;; their handler threads (each handler closes its own socket on exit).
                (let ((clients (sb-thread:with-mutex (state-lock)
                                 (copy-list active-clients))))
                  (dolist (entry clients)
                    (ignore-errors (sb-bsd-sockets:socket-shutdown (car entry) :direction :io)))
                  (dolist (entry clients)
                    (if (cdr entry)
                        (ignore-errors (sb-thread:join-thread (cdr entry) :timeout 2))
                        (ignore-errors (sb-bsd-sockets:socket-close (car entry)))))))))))

(defmacro with-loopback-api ((port-var log-var tmp-dir) &body body)
  (let ((stop-fn (gensym "STOP-API")))
    `(let ((,log-var (concatenate 'string (uiop:native-namestring ,tmp-dir) "api.jsonl")))
       (multiple-value-bind (,port-var ,stop-fn) (start-loopback-api ,log-var)
         (unwind-protect (progn ,@body)
           (funcall ,stop-fn))))))


;;;; -- Unit & Integration Tests --

(deftest credential-status-and-random-tokens
  (with-isolated-provider-state ()
    (let* ((cfg  (al::configuration-create :immutable-p t :defer-provider-validation-p t))
           (p1   (acc::make-provider cfg))
           (p2   (acc::make-provider cfg))
           (mgr  (llm:provider-credential-manager p1))
           (c1   (rfc:credential-source-load (make-instance 'acc::cli-login)))
           (c2   (rfc:credential-source-load (make-instance 'acc::cli-login))))
      (assert (not (equal (rfc:oauth-credentials-access-token c1)
                          (rfc:oauth-credentials-access-token c2))))
      (assert (null (llm:provider-output-ceiling-p p1)))
      (assert (null (llm:provider-output-ceiling-p p2)))
      (let ((acc:*claude-executable* (mock-cli-script-path)))
        (assert (eq (al::credential-manager-local-status mgr) ':available)))
      (let ((acc:*claude-executable* "/nonexistent/claude-binary-xyz"))
        (assert (eq (al::credential-manager-local-status mgr) ':missing))))))

(deftest models-discovery-and-conservative-defaults
  (with-mock-cli ()
    (assert (= (acc::context-window "claude-unknown-9-9") 200000))
    (assert (equal (acc::known-efforts "claude-unknown-9-9") '("low" "medium" "high")))
    (assert (not (acc::adaptive-thinking-p "claude-unknown-9-9")))
    (assert (= (acc::context-window "claude-opus-5-6") 1000000))
    (assert (equal (acc::known-efforts "claude-opus-5-6") '("low" "medium" "high" "xhigh" "max")))
    (let ((models (acc::discover-models nil)))
      (assert (= (length models) 3))
      (assert (equal (acc::known-efforts "claude-opus-5-6") '("low" "medium" "high" "xhigh" "max")))
      (assert (equal (acc::known-efforts "claude-opus-4-6") '("low" "medium" "high" "max")))
      (assert (null (acc::known-efforts "claude-haiku-4-5")))
      (assert (acc::adaptive-thinking-p "claude-opus-5-6"))
      (assert (not (acc::adaptive-thinking-p "claude-haiku-4-5")))
      (dolist (spec models)
        (assert (llm:provider-model-create al::*provider-registry* spec))))))

(deftest tool-alias-collision-avoidance
  (let* ((long-name "very_long_autolith_namespace__extremely_descriptive_tool_operation_name_exceeding_limit")
         (colliding (acc::shorten-tool-name long-name 0))
         (tools     (vector (json-object "name" colliding)
                            (json-object "name" long-name))))
    (multiple-value-bind (fmap rmap) (acc::build-tool-aliases tools)
      (let ((alias-short (gethash colliding fmap))
            (alias-long  (gethash long-name fmap)))
        (assert (string= alias-short colliding))
        (assert (<= (+ (length acc::*tool-prefix*) (length alias-long)) 64))
        (assert (not (string= alias-short alias-long)))
        (assert (string= (gethash alias-short rmap) colliding))
        (assert (string= (gethash alias-long rmap) long-name)))))
  (let ((req (json-object
              "model" "claude-opus-5-6"
              "tools" (vector (json-object "name" "a") (json-object "name" "b"))
              "tool_choice" (json-object "type" "tool" "name" "b")
              "messages" (vector (json-object "role" "user" "content" "hi")))))
    (assert (= 2 (length (acc::turn-tools (acc::parse-turn req 0 #P"/tmp/" :one-shot-p nil)))))
    (let ((one-shot-tools (acc::turn-tools (acc::parse-turn req 0 #P"/tmp/" :one-shot-p t))))
      (assert (= 1 (length one-shot-tools)))
      (assert (string= "b" (acc::at (aref one-shot-tools 0) "name")))))
  (let ((req-none (json-object
                   "model" "claude-opus-5-6"
                   "tools" (vector (json-object "name" "a"))
                   "tool_choice" (json-object "type" "none")
                   "messages" (vector (json-object "role" "user" "content" "hi")))))
    (assert (= 1 (length (acc::turn-tools (acc::parse-turn req-none 0 #P"/tmp/" :one-shot-p nil)))))
    (assert (= 0 (length (acc::turn-tools (acc::parse-turn req-none 0 #P"/tmp/" :one-shot-p t)))))))

(deftest write-octets-bounded-never-writes-to-recycled-fd
  ;; Write 100 KB into a pipe, let it fill, close the original write stream,
  ;; open a new pipe reusing the fd number, and verify 0 bytes land on the new pipe.
  (multiple-value-bind (r1 w1) (sb-posix:pipe)
    (let* ((w1-stream (sb-sys:make-fd-stream w1 :output t :element-type '(unsigned-byte 8)
                                                :buffering :none :auto-close t))
           (payload   (make-array 100000 :element-type '(unsigned-byte 8) :initial-element 65))
           (err       nil)
           (writer    (sb-thread:make-thread
                       (lambda ()
                         (handler-case
                             (acc::write-octets-bounded w1-stream payload :timeout 2)
                           (error (c) (setf err c)))))))
      (unwind-protect
           (progn
             (sleep 0.1)
             ;; Close original write end, then open a replacement pipe (reuses fd number)
             (close w1-stream :abort t)
             (multiple-value-bind (r2 w2) (sb-posix:pipe)
               (unwind-protect
                    (progn
                      (let ((flags (sb-posix:fcntl r2 sb-posix:f-getfl)))
                        (sb-posix:fcntl r2 sb-posix:f-setfl (logior flags sb-posix:o-nonblock)))
                      ;; Drain r1 so dup-fd finishes or notices closed stream
                      (sb-posix:close r1)
                      (setf r1 nil)
                      (sb-thread:join-thread writer)
                      ;; Writer MUST have failed (stream closed / EPIPE), NOT succeeded!
                      (assert (not (null err)))
                      ;; Replacement pipe r2 MUST have received 0 bytes!
                      (let ((buf (make-array 64 :element-type '(unsigned-byte 8))))
                        (sb-sys:with-pinned-objects (buf)
                          (multiple-value-bind (n errno)
                              (sb-unix:unix-read r2 (sb-sys:vector-sap buf) 64)
                            (assert (or (null n) (zerop n)))
                            (assert (or (eql errno sb-unix:eagain)
                                        (eql errno sb-unix:ewouldblock)))))))
                 (ignore-errors (sb-posix:close r2))
                 (ignore-errors (sb-posix:close w2)))))
        (when r1 (ignore-errors (sb-posix:close r1)))))))

(deftest reply-key-distinguishes-assistant-text-and-tool-args
  (with-mock-cli (:tmp-var tmp)
    (let* ((req1 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "messages" (vector (json-object "role" "user" "content" "Q"))))
           (s1   (acc::open-reply req1 :conversation "conv-key" :directory tmp))
           (out1 (unwind-protect (read-all s1) (close s1 :abort t)))
           (sess (find "conv-key"
                       (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                       :key #'acc::session-conversation :test #'equal))
           (p0   (search "ok pid=" out1))
           (p1   (position #\" out1 :start p0))
           (ans  (subseq out1 p0 p1)))
      (assert (uiop:string-prefix-p "v1:" (acc::session-reply-key sess)))
      (let ((same (acc::parse-turn
                   (json-object "model" "claude-opus-5-6" "system" "sys"
                                "messages" (vector (json-object "role" "user" "content" "Q")
                                                   (json-object "role" "assistant" "content" ans)
                                                   (json-object "role" "user" "content" "Q2")))
                   0 tmp)))
        (assert (acc::continues-p sess same)))
      (let ((diff (acc::parse-turn
                   (json-object "model" "claude-opus-5-6" "system" "sys"
                                "messages" (vector (json-object "role" "user" "content" "Q")
                                                   (json-object "role" "assistant" "content" "edited B")
                                                   (json-object "role" "user" "content" "Q2")))
                   0 tmp)))
        (assert (not (acc::continues-p sess diff))))
      (let ((t1 (acc::parse-turn
                 (json-object "model" "claude-opus-5-6" "system" "sys"
                              "messages" (vector (json-object "role" "user" "content" "Q")
                                                 (json-object "role" "assistant"
                                                              "content" (vector (json-object "type" "tool_use"
                                                                                             "id" "t1" "name" "foo"
                                                                                             "input" (json-object "x" 1))))
                                                 (json-object "role" "user" "content" "ok")))
                 0 tmp))
            (t2 (acc::parse-turn
                 (json-object "model" "claude-opus-5-6" "system" "sys"
                              "messages" (vector (json-object "role" "user" "content" "Q")
                                                 (json-object "role" "assistant"
                                                              "content" (vector (json-object "type" "tool_use"
                                                                                             "id" "t1" "name" "foo"
                                                                                             "input" (json-object "x" 2))))
                                                 (json-object "role" "user" "content" "ok")))
                 0 tmp)))
        (assert (not (equal (acc::turn-reply-key t1 1) (acc::turn-reply-key t2 1))))))))

(deftest account-switch-and-atomic-login-snapshot
  (with-mock-cli (:tmp-var tmp :log-var log-path)
    (let ((dir-a (uiop:native-namestring (merge-pathnames "acct-A/" tmp)))
          (dir-b (uiop:native-namestring (merge-pathnames "acct-B/" tmp))))
      ;; 1. Start conversation under Account A
      (sb-posix:setenv "CLAUDE_CONFIG_DIR" dir-a 1)
      (let* ((login-a (acc::capture-login-context))
             (acct-a  (acc::login-context-account login-a))
             (req1    (json-object "model" "claude-opus-5-6" "system" "sys"
                                   "messages" (vector (json-object "role" "user" "content" "Q"))))
             (s1      (acc::open-reply req1 :conversation "conv-acct" :directory tmp))
             (out1    (unwind-protect (read-all s1) (close s1 :abort t)))
             (p0      (search "ok pid=" out1))
             (p1      (position #\" out1 :start p0))
             (ans     (subseq out1 p0 p1)))
        ;; 2. Record overage on Account A
        (acc::record-rate-limit acct-a (json-object "isUsingOverage" t
                                                    "rateLimitType" "five_hour"
                                                    "resetsAt" (- (+ (get-universal-time) 3600) 2208988800)))
        (assert (handler-case (progn (acc::check-extra-usage) nil) (error () t)))
        ;; 3. Switch CLAUDE_CONFIG_DIR to Account B and continue -> MUST spawn under B
        (sb-posix:setenv "CLAUDE_CONFIG_DIR" dir-b 1)
        (let* ((req2 (json-object "model" "claude-opus-5-6" "system" "sys"
                                  "messages" (vector (json-object "role" "user" "content" "Q")
                                                     (json-object "role" "assistant" "content" ans)
                                                     (json-object "role" "user" "content" "Q2"))))
               (s2   (acc::open-reply req2 :conversation "conv-acct" :directory tmp))
               (out2 (unwind-protect (read-all s2) (close s2 :abort t)))
               (log  (uiop:read-file-string log-path)))
          (assert (search "ok pid=" out2))
          (assert (not (search ans out2)))
          (assert (= 2 (count-if (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                                 (uiop:split-string log :separator '(#\Newline)))))
          (assert (search (format nil "cfg=~A" dir-b) log))
          (let ((turn-b (acc::parse-turn req2 0 tmp)))
            (assert (null (acc::find-point turn-b "conv-acct")))))
        ;; 4. Atomic snapshot: passing login-a to start-session while env is dir-b MUST still spawn under dir-a
        (let* ((turn-a (acc::parse-turn req1 0 tmp :account acct-a))
               (s3     (acc::start-session turn-a
                                           :login login-a :conversation "conv-snap"
                                           :directory tmp :short-lived-p t)))
          (unwind-protect (read-all s3) (close s3 :abort t))
          (let* ((lines (remove-if-not (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                                       (uiop:split-string (uiop:read-file-string log-path)
                                                          :separator '(#\Newline))))
                 (last-spawn (car (last lines))))
            (assert (search (format nil "cfg=~A" dir-a) last-spawn))))))))

(deftest input-and-output-backpressure-never-block-pooled-sessions
  ;; 1. Input backpressure (5 MB blocked stdin write) must not block an ordinary pooled session
  (with-mock-cli (:mode "stdin_block" :tmp-var tmp)
    (setf acc:*replay-timeout-seconds* 1)
    (let* ((huge   (make-string (* 5 1024 1024) :initial-element #\a))
           (req-b  (json-object "model" "claude-opus-5-6" "system" "sys"
                                "messages" (vector (json-object "role" "user" "content" huge)
                                                   (json-object "role" "assistant" "content" "ack")
                                                   (json-object "role" "user" "content" "next"))))
           (s-blk  (acc::open-reply req-b :conversation "conv-in-blk" :directory tmp :short-lived-p t))
           (sess-b (find "conv-in-blk"
                         (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                         :key #'acc::session-conversation :test #'equal))
           (proc-b (acc::session-process sess-b)))
      (sleep 0.15)
      ;; Ordinary POOLED unrelated session (calls make-room -> trim-idle-sessions!)
      (sb-posix:setenv "MOCK_CLAUDE_MODE" "normal" 1)
      (let* ((t0    (get-internal-real-time))
             (req-u (json-object "model" "claude-opus-5-6" "system" "sys"
                                 "messages" (vector (json-object "role" "user" "content" "hi"))))
             (s-u   (acc::open-reply req-u :conversation "conv-in-unrel" :directory tmp))
             (out-u (unwind-protect (read-all s-u) (close s-u :abort t)))
             (dt    (/ (- (get-internal-real-time) t0)
                       (float internal-time-units-per-second 1.0d0))))
        (assert (search "ok pid=" out-u))
        (assert (< dt 2.0d0)))
      (let ((out-b (unwind-protect (read-all s-blk) (close s-blk :abort t))))
        (assert (search "event: error" out-b))
        (assert (search "Timed out writing" out-b)))
      (loop repeat 60
            while (sb-ext:process-alive-p proc-b)
            do (sleep 0.05))
      (assert (not (sb-ext:process-alive-p proc-b)))))
  ;; 2. Output backpressure (2 MB event with paused reader) must NOT hold session-lock,
  ;; block make-room, or spin a CPU core on POLLERR when cancelled repeatedly.
  (let ((cancel-cpu-ticks 0))
    (dotimes (iter 5)
      (with-mock-cli (:mode "big_output" :tmp-var tmp)
        (let* ((conv  (format nil "conv-out-blk-~D" iter))
               (req-o (json-object "model" "claude-opus-5-6" "system" "sys"
                                   "messages" (vector (json-object "role" "user" "content" "big"))))
               (s-out (acc::open-reply req-o :conversation conv :directory tmp :short-lived-p t)))
          ;; Wait until relay is blocked writing 2 MB into the full pipe
          (sleep 0.15)
          (when (zerop iter)
            ;; Ordinary POOLED unrelated session (runs make-room across ALL sessions!)
            (sb-posix:setenv "MOCK_CLAUDE_MODE" "normal" 1)
            (let* ((t0    (get-internal-real-time))
                   (req-u (json-object "model" "claude-opus-5-6" "system" "sys"
                                       "messages" (vector (json-object "role" "user" "content" "hi"))))
                   (s-u   (acc::open-reply req-u :conversation "conv-out-unrel" :directory tmp))
                   (out-u (unwind-protect (read-all s-u) (close s-u :abort t)))
                   (dt    (/ (- (get-internal-real-time) t0)
                             (float internal-time-units-per-second 1.0d0))))
              (assert (search "ok pid=" out-u))
              (assert (< dt 2.0d0))))
          ;; Measure CPU strictly during cancellation + post-cancellation teardown
          (let ((c0 (get-internal-run-time)))
            (close s-out :abort t)
            (loop repeat 60
                  while (find conv
                              (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                              :key #'acc::session-conversation :test #'equal)
                  do (sleep 0.05))
            (incf cancel-cpu-ticks (- (get-internal-run-time) c0)))
          (assert (null (find conv
                              (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                              :key #'acc::session-conversation :test #'equal))))))
    (let ((cpu-sec (/ cancel-cpu-ticks
                      (float internal-time-units-per-second 1.0d0))))
      (assert (< cpu-sec 1.0d0)))))

(deftest runtime-context-expiry-tool-delivery-and-oversized-fallback
  (with-mock-cli (:tmp-var tmp :log-var log-path)
    (let* ((req1 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "tools" (vector (json-object "name" "tool_a" "description" "desc"
                                               "input_schema" (json-object "type" "object")))
                  "messages" (vector (json-object "role" "user"
                                                  "content" (vector (json-object "type" "text" "text" "call_tool_now")
                                                                    (json-object "type" "text" "text" "TEMP_CTX_1"))))))
           (s1   (acc::open-reply req1 :conversation "conv-ctx" :directory tmp :context-count 1))
           (out1 (unwind-protect (read-all s1) (close s1 :abort t))))
      (assert (search "\"stop_reason\":\"tool_use\"" out1))
      ;; Normal-sized tool result -> runtime context rides inline on TOOL_RESULT, never QUEUED_USER
      (let* ((req2 (json-object
                    "model" "claude-opus-5-6" "system" "sys"
                    "tools" (vector (json-object "name" "tool_a" "description" "desc"
                                                 "input_schema" (json-object "type" "object")))
                    "messages" (vector
                                (json-object "role" "user"
                                             "content" (vector (json-object "type" "text" "text" "call_tool_now")))
                                (json-object "role" "assistant"
                                             "content" (vector (json-object "type" "tool_use"
                                                                            "id" "toolu_1"
                                                                            "name" "tool_a"
                                                                            "input" (json-object "k" "v"))))
                                (json-object "role" "user"
                                             "content" (vector (json-object "type" "tool_result"
                                                                            "tool_use_id" "toolu_1"
                                                                            "content" "tool-output")
                                                               (json-object "type" "text" "text" "TEMP_CTX_2"))))))
             (s2   (acc::open-reply req2 :conversation "conv-ctx" :directory tmp :context-count 1))
             (out2 (unwind-protect (read-all s2) (close s2 :abort t)))
             (p0   (search "pid=" out2))
             (p1   (position #\" out2 :start p0))
             (ans2 (subseq out2 p0 p1))
             (log2 (uiop:read-file-string log-path)))
        (assert (search "done" out2))
        (assert (search "TEMP_CTX_2" log2))
        (assert (search "TOOL_RESULT " log2))
        (assert (not (search "QUEUED_USER " log2)))
        ;; Warm follow-up with NO temporary context -> explicit expiration notice
        (let* ((req3 (json-object
                      "model" "claude-opus-5-6" "system" "sys"
                      "tools" (vector (json-object "name" "tool_a" "description" "desc"
                                                   "input_schema" (json-object "type" "object")))
                      "messages" (vector
                                  (json-object "role" "user"
                                               "content" (vector (json-object "type" "text" "text" "call_tool_now")))
                                  (json-object "role" "assistant"
                                               "content" (vector (json-object "type" "tool_use"
                                                                              "id" "toolu_1"
                                                                              "name" "tool_a"
                                                                              "input" (json-object "k" "v"))))
                                  (json-object "role" "user"
                                               "content" (vector (json-object "type" "tool_result"
                                                                              "tool_use_id" "toolu_1"
                                                                              "content" "tool-output")))
                                  (json-object "role" "assistant" "content" ans2)
                                  (json-object "role" "user" "content" "follow-up"))))
               (s3   (acc::open-reply req3 :conversation "conv-ctx" :directory tmp :context-count 0))
               (out3 (unwind-protect (read-all s3) (close s3 :abort t)))
               (log3 (uiop:read-file-string log-path)))
          (assert (search "ok pid=" out3))
          (assert (search "have expired and no longer apply" log3))))))
  ;; Oversized (499,990 char) tool result -> skips warm MCP continuation and spawns fresh/resumed replay
  (with-mock-cli (:tmp-var tmp :log-var log-path)
    (let* ((req1 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "tools" (vector (json-object "name" "tool_a" "description" "desc"
                                               "input_schema" (json-object "type" "object")))
                  "messages" (vector (json-object "role" "user"
                                                  "content" (vector (json-object "type" "text" "text" "call_tool_now"))))))
           (s1   (acc::open-reply req1 :conversation "conv-bigtr" :directory tmp))
           (out1 (unwind-protect (read-all s1) (close s1 :abort t))))
      (assert (search "\"stop_reason\":\"tool_use\"" out1))
      (let* ((huge (make-string 499990 :initial-element #\Z))
             (req2 (json-object
                    "model" "claude-opus-5-6" "system" "sys"
                    "tools" (vector (json-object "name" "tool_a" "description" "desc"
                                                 "input_schema" (json-object "type" "object")))
                    "messages" (vector
                                (json-object "role" "user"
                                             "content" (vector (json-object "type" "text" "text" "call_tool_now")))
                                (json-object "role" "assistant"
                                             "content" (vector (json-object "type" "tool_use"
                                                                            "id" "toolu_1"
                                                                            "name" "tool_a"
                                                                            "input" (json-object "k" "v"))))
                                (json-object "role" "user"
                                             "content" (vector (json-object "type" "tool_result"
                                                                            "tool_use_id" "toolu_1"
                                                                            "content" huge)
                                                               (json-object "type" "text" "text" "BIG_CTX_SENTINEL"))))))
             (s2   (acc::open-reply req2 :conversation "conv-bigtr" :directory tmp :context-count 1))
             (out2 (unwind-protect (read-all s2) (close s2 :abort t)))
             (log  (uiop:read-file-string log-path)))
        (assert (search "ok pid=" out2))
        ;; Must NOT use warm MCP QUEUED_USER; must spawn a 2nd process and send via USER
        (assert (not (search "QUEUED_USER " log)))
        (assert (= 2 (count-if (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                               (uiop:split-string log :separator '(#\Newline)))))
        (assert (search "BIG_CTX_SENTINEL" log)))))
  ;; Supplementary Unicode runtime context exceeds inline budget (UTF-8 >= UTF-16)
  ;; and plan-warm-delivery handles multi-block parallel results in one pass
  (let* ((emoji-ctx (make-string 260000 :initial-element (code-char #x1F600)))
         (small-blk (json-object "type" "tool_result" "tool_use_id" "t1" "content" "ok"))
         (bytes     (acc::serialized-utf8-bytes (acc::mcp-result small-blk emoji-ctx)))
         (uni-turn  (acc::make-turn :blocks (list small-blk) :context (list emoji-ctx)))
         (par-blks  (loop for i from 1 to 4
                          collect (json-object "type" "tool_result"
                                               "tool_use_id" (format nil "tp_~D" i)
                                               "content" (make-string 100000 :initial-element #\P))))
         (par-turn  (acc::make-turn :blocks par-blks :context (list "PAR_CTX")))
         (par-plan  (acc::plan-warm-delivery par-turn nil)))
    (assert (> bytes acc::*inline-context-result-budget*))
    (assert (null (acc::plan-warm-delivery uni-turn nil)))
    (assert par-plan)
    (assert (eq :mcp (acc::delivery-plan-method par-plan)))
    (assert (= 4 (length (acc::delivery-plan-mcp-results par-plan))))
    (assert (search "PAR_CTX" (acc::json-encode (cdr (fourth (acc::delivery-plan-mcp-results par-plan)))))))
  ;; Small text-only failed tool_result stays warm; oversized failure falls back to resume/replay
  (with-mock-cli (:tmp-var tmp :log-var log-path)
    (let* ((req1 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "tools" (vector (json-object "name" "tool_a" "description" "desc"
                                               "input_schema" (json-object "type" "object")))
                  "messages" (vector (json-object "role" "user"
                                                  "content" (vector (json-object "type" "text" "text" "call_tool_now"))))))
           (s1   (acc::open-reply req1 :conversation "conv-errtr" :directory tmp))
           (out1 (unwind-protect (read-all s1) (close s1 :abort t))))
      (assert (search "\"stop_reason\":\"tool_use\"" out1))
      (let* ((req2 (json-object
                    "model" "claude-opus-5-6" "system" "sys"
                    "tools" (vector (json-object "name" "tool_a" "description" "desc"
                                                 "input_schema" (json-object "type" "object")))
                    "messages" (vector
                                (json-object "role" "user"
                                             "content" (vector (json-object "type" "text" "text" "call_tool_now")))
                                (json-object "role" "assistant"
                                             "content" (vector (json-object "type" "tool_use"
                                                                            "id" "toolu_1"
                                                                            "name" "tool_a"
                                                                            "input" (json-object "k" "v"))))
                                (json-object "role" "user"
                                             "content" (vector (json-object "type" "tool_result"
                                                                            "tool_use_id" "toolu_1"
                                                                            "is_error" t
                                                                            "content" "boom error details")
                                                               (json-object "type" "text" "text" "SMALL_ERR_CTX"))))))
             (s2   (acc::open-reply req2 :conversation "conv-errtr" :directory tmp :context-count 1))
             (out2 (unwind-protect (read-all s2) (close s2 :abort t)))
             (log  (uiop:read-file-string log-path)))
        ;; Small text-only failed tool_result stays warm (SPAWN=1, avoids forking transcripts)
        (assert (search "done" out2))
        (assert (= 1 (count-if (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                               (uiop:split-string log :separator '(#\Newline)))))
        (assert (search "SMALL_ERR_CTX" log)))))
  ;; Large failed tool_result (> *mcp-error-result-budget*) skips warm MCP delivery
  (with-mock-cli (:tmp-var tmp :log-var log-path)
    (let* ((req1 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "tools" (vector (json-object "name" "tool_a" "description" "desc"
                                               "input_schema" (json-object "type" "object")))
                  "messages" (vector (json-object "role" "user"
                                                  "content" (vector (json-object "type" "text" "text" "call_tool_now"))))))
           (s1   (acc::open-reply req1 :conversation "conv-bigerr" :directory tmp))
           (out1 (unwind-protect (read-all s1) (close s1 :abort t))))
      (assert (search "\"stop_reason\":\"tool_use\"" out1))
      (let* ((big-err (make-string 6000 :initial-element #\E))
             (req2 (json-object
                    "model" "claude-opus-5-6" "system" "sys"
                    "tools" (vector (json-object "name" "tool_a" "description" "desc"
                                                 "input_schema" (json-object "type" "object")))
                    "messages" (vector
                                (json-object "role" "user"
                                             "content" (vector (json-object "type" "text" "text" "call_tool_now")))
                                (json-object "role" "assistant"
                                             "content" (vector (json-object "type" "tool_use"
                                                                            "id" "toolu_1"
                                                                            "name" "tool_a"
                                                                            "input" (json-object "k" "v"))))
                                (json-object "role" "user"
                                             "content" (vector (json-object "type" "tool_result"
                                                                            "tool_use_id" "toolu_1"
                                                                            "is_error" t
                                                                            "content" big-err)
                                                               (json-object "type" "text" "text" "ERR_CTX_SENTINEL"))))))
             (s2   (acc::open-reply req2 :conversation "conv-bigerr" :directory tmp :context-count 1))
             (out2 (unwind-protect (read-all s2) (close s2 :abort t)))
             (log  (uiop:read-file-string log-path)))
        (assert (search "ok pid=" out2))
        (assert (= 2 (count-if (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                               (uiop:split-string log :separator '(#\Newline)))))
        (assert (search "ERR_CTX_SENTINEL" log))))))

(deftest complete-tool-choice-and-registry-validation
  ;; 1. tool_choice: none rejects any returned tool_use
  (with-mock-cli (:mode "force_tool_a" :tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "tools" (vector (json-object "name" "tool_a") (json-object "name" "tool_b"))
                 "tool_choice" (json-object "type" "none")
                 "messages" (vector (json-object "role" "user" "content" "go"))))
           (s   (acc::open-reply req :conversation "conv-tc-none" :directory tmp))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "invalid_tool_use" out))
      (assert (not (search "\"type\":\"tool_use\"" out)))))
  ;; 2. tool_choice: tool ("tool_b") rejects tool_a
  (with-mock-cli (:mode "force_tool_a" :tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "tools" (vector (json-object "name" "tool_a") (json-object "name" "tool_b"))
                 "tool_choice" (json-object "type" "tool" "name" "tool_b")
                 "messages" (vector (json-object "role" "user" "content" "go"))))
           (s   (acc::open-reply req :conversation "conv-tc-wrong" :directory tmp))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "invalid_tool_use" out))
      (assert (not (search "\"type\":\"tool_use\"" out)))))
  ;; 3. tool_choice: tool ("tool_b") rejects omitted tool call (text-only reply)
  (with-mock-cli (:mode "normal" :tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "tools" (vector (json-object "name" "tool_b"))
                 "tool_choice" (json-object "type" "tool" "name" "tool_b")
                 "messages" (vector (json-object "role" "user" "content" "go"))))
           (s   (acc::open-reply req :conversation "conv-tc-omit" :directory tmp))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "without calling required tool" out))))
  ;; 4. tool_choice: any rejects text-only reply
  (with-mock-cli (:mode "normal" :tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "tools" (vector (json-object "name" "tool_a"))
                 "tool_choice" (json-object "type" "any")
                 "messages" (vector (json-object "role" "user" "content" "go"))))
           (s   (acc::open-reply req :conversation "conv-tc-any" :directory tmp))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "while tool_choice is any" out))))
  ;; 5. Unknown tool mcp__al__missing is rejected and session terminates
  (with-mock-cli (:mode "unknown_tool" :tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "tools" (vector (json-object "name" "tool_a"))
                 "messages" (vector (json-object "role" "user" "content" "go"))))
           (s   (acc::open-reply req :conversation "conv-tc-unk" :directory tmp))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "unknown tool" out))
      (assert (not (search "\"type\":\"tool_use\"" out)))))
  ;; 6. Bare unprefixed tool call (tool_a without mcp__al__) is rejected
  (with-mock-cli (:mode "bare_tool" :tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "tools" (vector (json-object "name" "tool_a"))
                 "messages" (vector (json-object "role" "user" "content" "go"))))
           (s   (acc::open-reply req :conversation "conv-tc-bare" :directory tmp))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "invalid_tool_use" out))
      (assert (not (search "\"type\":\"tool_use\"" out)))))
  ;; 7. tool_choice: auto with disable_parallel_tool_use rejects 2 parallel calls
  (with-mock-cli (:mode "parallel_tools" :tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "tools" (vector (json-object "name" "tool_a"))
                 "tool_choice" (json-object "type" "auto" "disable_parallel_tool_use" t)
                 "messages" (vector (json-object "role" "user" "content" "go"))))
           (s   (acc::open-reply req :conversation "conv-tc-par" :directory tmp))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "parallel tool calls" out))))
  ;; 8. Swapping a 60-char tool for a literal tool with the old alias MUST NOT reuse session
  (with-mock-cli (:tmp-var tmp :log-var log-path)
    (let* ((long-name  "very_long_autolith_namespace__extremely_descriptive_tool_operation_name_exceeding_limit")
           (alias-name (acc::shorten-tool-name long-name 0))
           (req1 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "tools" (vector (json-object "name" long-name "description" "d"
                                               "input_schema" (json-object "type" "object")))
                  "messages" (vector (json-object "role" "user" "content" "hi"))))
           (s1   (acc::open-reply req1 :conversation "conv-swap" :directory tmp))
           (out1 (unwind-protect (read-all s1) (close s1 :abort t)))
           (p0   (search "ok pid=" out1))
           (p1   (position #\" out1 :start p0))
           (ans1 (subseq out1 p0 p1))
           (req2 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "tools" (vector (json-object "name" alias-name "description" "d"
                                               "input_schema" (json-object "type" "object")))
                  "messages" (vector (json-object "role" "user" "content" "hi")
                                     (json-object "role" "assistant" "content" ans1)
                                     (json-object "role" "user" "content" "call_tool_now"))))
           (s2   (acc::open-reply req2 :conversation "conv-swap" :directory tmp))
           (out2 (unwind-protect (read-all s2) (close s2 :abort t)))
           (log  (uiop:read-file-string log-path)))
      ;; Must spawn a 2nd process and emit alias-name rather than long-name.
      (assert (= 2 (count-if (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                             (uiop:split-string log :separator '(#\Newline)))))
      (assert (search alias-name out2))
      (assert (not (search long-name out2)))))
  ;; 9. Duplicate tool_use IDs are rejected (both within one reply AND across replies),
  ;; and same-ids-p enforces 1-to-1 multiplicity
  (assert (acc::same-ids-p '("t1" "t2") '("t2" "t1")))
  (assert (not (acc::same-ids-p '("t1") '("t1" "t1"))))
  (assert (not (acc::same-ids-p '("t1" "t1") '("t1" "t1"))))
  (with-mock-cli (:mode "duplicate_tool_id" :tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "tools" (vector (json-object "name" "tool_a"))
                 "messages" (vector (json-object "role" "user" "content" "go"))))
           (s   (acc::open-reply req :conversation "conv-dup-id" :directory tmp))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "duplicate tool_use id" out))))
  ;; Cross-reply duplicate tool_use ID (history already contains toolu_1)
  (with-mock-cli (:tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "tools" (vector (json-object "name" "tool_a"))
                 "messages" (vector
                             (json-object "role" "user" "content" "turn 1")
                             (json-object "role" "assistant"
                                          "content" (vector (json-object "type" "tool_use"
                                                                         "id" "toolu_1"
                                                                         "name" "tool_a"
                                                                         "input" (json-object))))
                             (json-object "role" "user"
                                          "content" (vector (json-object "type" "tool_result"
                                                                         "tool_use_id" "toolu_1"
                                                                         "content" "ok")))
                             (json-object "role" "assistant" "content" "done")
                             (json-object "role" "user" "content" "call_tool_now"))))
           (s   (acc::open-reply req :conversation "conv-dup-hist" :directory tmp))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "duplicate tool_use id" out))
      (assert (not (search "\"type\":\"tool_use\"" out)))))
  ;; 10. Historical long tool name edited to its literal alias changes reply key AND
  ;; gets a distinct non-colliding replay alias when the literal alias is registered
  (let* ((long-name  "very_long_autolith_namespace__extremely_descriptive_tool_operation_name_exceeding_limit")
         (alias-name (acc::shorten-tool-name long-name 0))
         (tools-long (vector (json-object "name" long-name "description" "d"
                                          "input_schema" (json-object "type" "object"))))
         (tools-lit  (vector (json-object "name" alias-name "description" "d"
                                          "input_schema" (json-object "type" "object"))))
         (msgs-long  (vector (json-object "role" "user" "content" "u1")
                             (json-object "role" "assistant"
                                          "content" (vector (json-object "type" "tool_use"
                                                                         "id" "t1"
                                                                         "name" long-name
                                                                         "input" (json-object))))
                             (json-object "role" "user" "content" "u2")))
         (msgs-lit   (vector (json-object "role" "user" "content" "u1")
                             (json-object "role" "assistant"
                                          "content" (vector (json-object "type" "tool_use"
                                                                         "id" "t1"
                                                                         "name" alias-name
                                                                         "input" (json-object))))
                             (json-object "role" "user" "content" "u2")))
         (turn-long  (acc::parse-turn (json-object "model" "claude-opus-5-6" "system" "sys"
                                                   "tools" tools-long "messages" msgs-long)
                                      0 #P"/tmp/"))
         (turn-lit   (acc::parse-turn (json-object "model" "claude-opus-5-6" "system" "sys"
                                                   "tools" tools-long "messages" msgs-lit)
                                      0 #P"/tmp/")))
    ;; Canonical reply keys MUST differ when historical tool name is edited to its literal alias
    (assert (not (equal (acc::turn-reply-key turn-long 1)
                        (acc::turn-reply-key turn-lit 1))))
      ;; Replay alias for historical long-name MUST NOT collide with newly registered literal alias-name
      (multiple-value-bind (fmap rmap replay-map)
          (acc::build-tool-aliases tools-lit msgs-long)
        (declare (ignore rmap))
        (assert (string= (gethash alias-name fmap) alias-name))
        (assert (null (gethash long-name fmap)))
        (let ((hist-alias (gethash long-name replay-map)))
          (assert (stringp hist-alias))
          (assert (not (string= hist-alias alias-name))))))
  ;; 11. Unsafe JS integers (> 2^53 - 1) are detected and rejected during historical replay
  (assert (null (acc::find-unsafe-js-integer (json-object "ok" 9007199254740991
                                                          "neg" -9007199254740991
                                                          "str" "9007199254740993"))))
  (assert (= 9007199254740993
             (acc::find-unsafe-js-integer (json-object "nested" (vector (json-object "id" 9007199254740993))))))
  (assert (= -9007199254740993
             (acc::find-unsafe-js-integer (json-object "id" -9007199254740993))))
  (with-mock-cli (:tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "tools" (vector (json-object "name" "tool_a"))
                 "messages" (vector
                             (json-object "role" "user" "content" "go")
                             (json-object "role" "assistant"
                                          "content" (vector (json-object "type" "tool_use"
                                                                         "id" "toolu_big"
                                                                         "name" "tool_a"
                                                                         "input" (json-object "id" 9007199254740993))))
                             (json-object "role" "user"
                                          "content" (vector (json-object "type" "tool_result"
                                                                         "tool_use_id" "toolu_big"
                                                                         "content" "ok")))
                             (json-object "role" "assistant" "content" "done")
                             (json-object "role" "user" "content" "next"))))
           (s   (acc::open-reply req :conversation "conv-bigint-hist" :directory tmp :one-shot-p t))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "outside JavaScript safe range" out)))))

(deftest warm-tool-continuation-effort-change-and-long-name-roundtrip
  (with-mock-cli (:tmp-var tmp :log-var log-path)
    (let* ((long-tool "very_long_autolith_namespace__extremely_descriptive_tool_operation_name_exceeding_limit")
           (req1 (json-object
                  "model" "claude-opus-5-6"
                  "system" "You are Autolith."
                  "tools" (vector (json-object "name" long-tool "description" "desc"
                                               "input_schema" (json-object "type" "object")))
                  "messages" (vector (json-object "role" "user"
                                                  "content" (vector (json-object "type" "text" "text" "call_long_tool"))))))
           (s1   (acc::open-reply req1 :conversation "conv-1" :directory tmp :effort "low"))
           (out1 (unwind-protect (read-all s1) (close s1 :abort t))))
      (assert (search long-tool out1))
      (assert (search "\"stop_reason\":\"tool_use\"" out1))
      ;; Same-effort tool continuation stays warm (SPAWN=1) and roundtrips long tool name
      (let* ((req2 (json-object
                    "model" "claude-opus-5-6"
                    "system" "You are Autolith."
                    "tools" (vector (json-object "name" long-tool "description" "desc"
                                                 "input_schema" (json-object "type" "object")))
                    "tool_choice" (json-object "type" "none")
                    "messages" (vector
                                (json-object "role" "user"
                                             "content" (vector (json-object "type" "text" "text" "call_long_tool")))
                                (json-object "role" "assistant"
                                             "content" (vector (json-object "type" "tool_use"
                                                                            "id" "toolu_1"
                                                                            "name" long-tool
                                                                            "input" (json-object "k" "v"))))
                                (json-object "role" "user"
                                             "content" (vector (json-object "type" "tool_result"
                                                                            "tool_use_id" "toolu_1"
                                                                            "content" "ok"))))))
             (s2   (acc::open-reply req2 :conversation "conv-1" :directory tmp :effort "low"))
             (out2 (unwind-protect (read-all s2) (close s2 :abort t)))
             (p0   (search "pid=" out2))
             (p1   (position #\" out2 :start p0))
             (ans2 (subseq out2 p0 p1))
             (log2 (uiop:read-file-string log-path)))
        (assert (search "done" out2))
        (assert (= 1 (count-if (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                               (uiop:split-string log2 :separator '(#\Newline)))))
        (assert (search "tool use is disabled" log2))
        ;; Ordinary user follow-up changing effort (low -> high) stays warm via apply_flag_settings
        (let* ((req3 (json-object
                      "model" "claude-opus-5-6"
                      "system" "You are Autolith."
                      "tools" (vector (json-object "name" long-tool "description" "desc"
                                                   "input_schema" (json-object "type" "object")))
                      "messages" (vector
                                  (json-object "role" "user"
                                               "content" (vector (json-object "type" "text" "text" "call_long_tool")))
                                  (json-object "role" "assistant"
                                               "content" (vector (json-object "type" "tool_use"
                                                                              "id" "toolu_1"
                                                                              "name" long-tool
                                                                              "input" (json-object "k" "v"))))
                                  (json-object "role" "user"
                                               "content" (vector (json-object "type" "tool_result"
                                                                              "tool_use_id" "toolu_1"
                                                                              "content" "ok")))
                                  (json-object "role" "assistant" "content" ans2)
                                  (json-object "role" "user" "content" "next question"))))
               (s3   (acc::open-reply req3 :conversation "conv-1" :directory tmp :effort "high"))
               (out3 (unwind-protect (read-all s3) (close s3 :abort t)))
               (log3 (uiop:read-file-string log-path)))
          (assert (search "ok pid=" out3))
          (assert (= 1 (count-if (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                                 (uiop:split-string log3 :separator '(#\Newline)))))
          (assert (search "apply_flag_settings" log3))
          (let ((st (find "conv-1" (acc:session-status)
                          :key (lambda (e) (getf e :conversation)) :test #'equal)))
            (assert (eq (getf st :origin) :continue))
            (assert (equal (getf st :effort) "high"))))))))

(deftest replay-error-and-resume-fallback
  (with-mock-cli (:mode "replay_error" :tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "messages" (vector (json-object "role" "user" "content" "old1")
                                    (json-object "role" "assistant" "content" "old2")
                                    (json-object "role" "user" "content" "new"))))
           (s   (acc::open-reply req :conversation "conv-rerr" :directory tmp :one-shot-p t))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "replay rejected" out))))
  (with-mock-cli (:mode "resume_init_error" :tmp-var tmp)
    (let* ((req  (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "messages" (vector (json-object "role" "user" "content" "old1")
                                     (json-object "role" "assistant" "content" "old2")
                                     (json-object "role" "user" "content" "new"))))
           (turn (acc::parse-turn req 0 tmp))
           (key  (acc::turn-reply-key turn 1)))
      (acc::save-reply "conv-rfall" key (acc::make-uuid) (acc::make-uuid))
      (let* ((s   (acc::open-reply req :conversation "conv-rfall" :directory tmp))
             (out (unwind-protect (read-all s) (close s :abort t))))
        (assert (search "ok pid=" out))
        (assert (not (search "event: error" out))))))
  (with-mock-cli (:mode "resume_replay_error" :tmp-var tmp)
    (let* ((req  (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "messages" (vector (json-object "role" "user" "content" "u1")
                                     (json-object "role" "assistant" "content" "a1")
                                     (json-object "role" "user" "content" "u2")
                                     (json-object "role" "assistant" "content" "a2")
                                     (json-object "role" "user" "content" "u3"))))
           (turn (acc::parse-turn req 0 tmp))
           (key  (acc::turn-reply-key turn 1)))
      (acc::save-reply "conv-rrfall" key (acc::make-uuid) (acc::make-uuid))
      (let* ((s   (acc::open-reply req :conversation "conv-rrfall" :directory tmp))
             (out (unwind-protect (read-all s) (close s :abort t))))
        (assert (search "ok pid=" out))
        (assert (not (search "event: error" out)))))))

(deftest startup-and-replay-deadlines
  (with-mock-cli (:mode "init_hang" :tmp-var tmp)
    (setf acc:*startup-timeout-seconds* 1
          acc:*replay-timeout-seconds*  1)
    (let* ((req (json-object "model" "claude-opus-5-6" "system" "sys"
                             "messages" (vector (json-object "role" "user" "content" "hi"))))
           (s   (acc::open-reply req :conversation "conv-ihang" :directory tmp :one-shot-p t))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "did not initialize" out))))
  (with-mock-cli (:mode "replay_hang" :tmp-var tmp)
    (setf acc:*startup-timeout-seconds* 1
          acc:*replay-timeout-seconds*  1)
    (let* ((req (json-object "model" "claude-opus-5-6" "system" "sys"
                             "messages" (vector (json-object "role" "user" "content" "old1")
                                                (json-object "role" "assistant" "content" "old2")
                                                (json-object "role" "user" "content" "new"))))
           (s   (acc::open-reply req :conversation "conv-rhang" :directory tmp :one-shot-p t))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "event: error" out))
      (assert (search "did not acknowledge replayed history" out)))))

(deftest extra-usage-guard-account-and-window-scoping
  (with-isolated-provider-state (tmp)
    (let ((future (+ (get-universal-time) 3600))
          (dir-a  (uiop:native-namestring (merge-pathnames "a/" tmp)))
          (dir-b  (uiop:native-namestring (merge-pathnames "b/" tmp))))
      (sb-posix:setenv "CLAUDE_CONFIG_DIR" dir-a 1)
      (let ((acct-a (acc::claude-account-key)))
        (acc::record-rate-limit acct-a (json-object "isUsingOverage" t
                                                    "rateLimitType" "five_hour"
                                                    "resetsAt" (- future 2208988800)))
        (assert (handler-case (progn (acc::check-extra-usage) nil) (error () t)))
        (acc::record-rate-limit acct-a (json-object "status" "allowed"))
        (assert (handler-case (progn (acc::check-extra-usage) nil) (error () t)))
        (acc::record-rate-limit acct-a (json-object "isUsingOverage" (argo:json-false)
                                                    "rateLimitType" "seven_day"))
        (assert (handler-case (progn (acc::check-extra-usage) nil) (error () t)))
        (sb-posix:setenv "CLAUDE_CONFIG_DIR" dir-b 1)
        (acc::check-extra-usage)
        (sb-posix:setenv "CLAUDE_CONFIG_DIR" dir-a 1)
        (acc::record-rate-limit acct-a (json-object "isUsingOverage" (argo:json-false)
                                                    "rateLimitType" "five_hour"))
        (acc::check-extra-usage)))))

(deftest multi-step-output-tokens-and-one-shot-teardown
  ;; 1. Automatic continuation (0 + 51 cache writes) with active telemetry & context request:
  ;; merges usage across result, completed event, terminal response-metadata event, and
  ;; active telemetry metadata, AND excludes merged multi-step usage from context calibration.
  (with-mock-cli (:mode "multi_step" :tmp-var tmp)
    (let* ((cfg    (al::configuration-create :immutable-p t :defer-provider-validation-p t))
           (prov   (acc::make-provider cfg))
           (req    (json-object "model" "claude-opus-5-6" "system" "sys"
                                "messages" (vector (json-object "role" "user" "content" "go"))))
           (s      (acc::open-reply req :conversation "conv-ms" :directory tmp :one-shot-p t))
           (ev-use nil)
           (last-meta nil)
           (al::*provider-context-request* (list :eligible-p t))
           (al::*telemetry-run* :test-run)
           (al::*telemetry-response-metadata* nil)
           (result (unwind-protect
                        (llm:provider-consume-stream
                         prov s
                         (lambda (ev)
                           (cond
                             ((typep ev 'llm:provider-completed-event)
                              (setf ev-use (llm:provider-completed-event-usage ev)))
                             ((typep ev 'llm:provider-response-metadata-event)
                              (setf last-meta (llm:provider-response-metadata-event-metadata ev))))))
                     (close s :abort t)))
           (usage  (llm:provider-result-usage result)))
      ;; Multi-step merged responses MUST NOT calibrate single-request context occupancy
      (assert (null (getf al::*provider-context-request* :eligible-p)))
      ;; Result, completed event, streamed terminal metadata event, AND telemetry metadata MUST agree
      (dolist (u (list usage ev-use
                       (llm:provider-response-metadata-usage last-meta)
                       (llm:provider-response-metadata-usage al::*telemetry-response-metadata*)))
        (assert (= 134 (acc::at u "uncached_input_tokens")))
        (assert (= 200 (acc::at u "cache_read_input_tokens")))
        (assert (= 51  (acc::at u "cache_creation_input_tokens")))
        (assert (= 385 (acc::at u "input_tokens")))
        (assert (= 36  (acc::at u "output_tokens")))
        (assert (= 421 (acc::at u "total_tokens"))))
      (assert (= 51 (llm:provider-response-metadata-cache-write-tokens last-meta)))
      (assert (= 51 (llm:provider-response-metadata-cache-write-tokens al::*telemetry-response-metadata*))))
    (sleep 0.2)
    (assert (null (find "conv-ms"
                        (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                        :key #'acc::session-conversation :test #'equal))))
  ;; 2. Standalone continuation with NO context request and NO active telemetry MUST NOT
  ;; mutate global *provider-context-request* or *telemetry-response-metadata*!
  (with-mock-cli (:mode "multi_step" :tmp-var tmp)
    (let* ((cfg  (al::configuration-create :immutable-p t :defer-provider-validation-p t))
           (prov (acc::make-provider cfg))
           (req  (json-object "model" "claude-opus-5-6" "system" "sys"
                              "messages" (vector (json-object "role" "user" "content" "go"))))
           (s    (acc::open-reply req :conversation "conv-ms-noleak" :directory tmp :one-shot-p t))
           (al::*provider-context-request* nil)
           (al::*telemetry-run* nil)
           (al::*telemetry-response-metadata* nil))
      (unwind-protect
           (llm:provider-consume-stream prov s (lambda (ev) (declare (ignore ev))))
        (close s :abort t))
      (assert (null al::*provider-context-request*))
      (assert (null al::*telemetry-response-metadata*))))
  ;; 3. Delayed consumer on multi_step_cache (17 + 51 = 68): initial message_start
  ;; metadata MUST remain unmerged (55 total, 17 cache writes) while terminal metadata
  ;; and telemetry report merged (438 total, 68 cache writes)!
  (with-mock-cli (:mode "multi_step_cache" :tmp-var tmp)
    (let* ((cfg    (al::configuration-create :immutable-p t :defer-provider-validation-p t))
           (prov   (acc::make-provider cfg))
           (req    (json-object "model" "claude-opus-5-6" "system" "sys"
                                "messages" (vector (json-object "role" "user" "content" "go"))))
           (s      (acc::open-reply req :conversation "conv-ms-c" :directory tmp :one-shot-p t))
           (metas  '())
           (al::*telemetry-run* :test-run)
           (al::*telemetry-response-metadata* nil))
      ;; Delay consumer so finish-reply publishes continuation-usage before byte 0 is read
      (sleep 0.25)
      (let ((result (unwind-protect
                         (llm:provider-consume-stream
                          prov s
                          (lambda (ev)
                            (when (typep ev 'llm:provider-response-metadata-event)
                              (push (llm:provider-response-metadata-event-metadata ev) metas))))
                      (close s :abort t))))
        (setf metas (nreverse metas))
        (assert (>= (length metas) 2))
        (let ((first-meta (first metas))
              (last-meta  (car (last metas))))
          (assert (= 17 (llm:provider-response-metadata-cache-write-tokens first-meta)))
          (assert (= 55 (acc::at (llm:provider-response-metadata-usage first-meta) "total_tokens")))
          (assert (= 68 (llm:provider-response-metadata-cache-write-tokens last-meta)))
          (assert (= 438 (acc::at (llm:provider-response-metadata-usage last-meta) "total_tokens")))
          (assert (= 68 (llm:provider-response-metadata-cache-write-tokens al::*telemetry-response-metadata*)))
          (assert (= 68 (llm:provider-response-metadata-cache-write-tokens (llm:provider-result-metadata result))))))))
  ;; 4. Failed continuation (missing required tool under tool_choice=any after 17 + 51 cache writes)
  ;; MUST still publish merged 68 cache writes into active telemetry metadata!
  (with-mock-cli (:mode "multi_step_cache" :tmp-var tmp)
    (let* ((cfg  (al::configuration-create :immutable-p t :defer-provider-validation-p t))
           (prov (acc::make-provider cfg))
           (req  (json-object "model" "claude-opus-5-6" "system" "sys"
                              "tools" (vector (json-object "name" "tool_a"))
                              "tool_choice" (json-object "type" "any")
                              "messages" (vector (json-object "role" "user" "content" "go"))))
           (s    (acc::open-reply req :conversation "conv-ms-fail" :directory tmp :one-shot-p t))
           (al::*telemetry-run* :test-run)
           (al::*telemetry-response-metadata* nil)
           (errored-p nil))
      (handler-case
          (unwind-protect
               (llm:provider-consume-stream prov s (lambda (ev) (declare (ignore ev))))
            (close s :abort t))
        (serious-condition () (setf errored-p t)))
      (assert errored-p)
      (assert al::*telemetry-response-metadata*)
      (assert (= 68 (llm:provider-response-metadata-cache-write-tokens al::*telemetry-response-metadata*)))))
  ;; 5. Normal single-step response MUST remain eligible for context-window calibration
  (with-mock-cli (:mode "normal" :tmp-var tmp)
    (let* ((cfg    (al::configuration-create :immutable-p t :defer-provider-validation-p t))
           (prov   (acc::make-provider cfg))
           (req    (json-object "model" "claude-opus-5-6" "system" "sys"
                                "messages" (vector (json-object "role" "user" "content" "hi"))))
           (s      (acc::open-reply req :conversation "conv-1s" :directory tmp :one-shot-p t))
           (al::*provider-context-request* (list :eligible-p t)))
      (unwind-protect
           (llm:provider-consume-stream prov s (lambda (ev) (declare (ignore ev))))
        (close s :abort t))
      (assert (eq t (getf al::*provider-context-request* :eligible-p))))))

(deftest cancellation-escalates-to-sigkill-on-sigterm-ignoring-child
  (with-mock-cli (:mode "ignore_term" :tmp-var tmp)
    (let* ((req  (json-object "model" "claude-opus-5-6" "system" "sys"
                              "messages" (vector (json-object "role" "user" "content" "hang"))))
           (s    (acc::open-reply req :conversation "conv-igterm" :directory tmp :short-lived-p t))
           (sess (find "conv-igterm"
                       (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                       :key #'acc::session-conversation :test #'equal))
           (proc (acc::session-process sess)))
      (read-until s "message_start")
      (close s :abort t)
      (loop repeat 70
            while (or (sb-ext:process-alive-p proc)
                      (sb-thread:with-mutex (acc::*sessions-lock*) (member sess acc::*sessions*)))
            do (sleep 0.05))
      (assert (not (sb-ext:process-alive-p proc)))
      (assert (null (sb-thread:with-mutex (acc::*sessions-lock*) (member sess acc::*sessions*)))))))

(deftest concurrent-completions-enforce-idle-cap
  (with-mock-cli (:tmp-var tmp)
    (setf acc::*maximum-idle-processes* 3)
    (let ((threads '()))
      (loop for i from 1 to 6
            do (let ((conv (format nil "conv-conc-~D" i)))
                 (push (sb-thread:make-thread
                        (lambda ()
                          (let* ((req (json-object "model" "claude-opus-5-6" "system" "sys"
                                                   "messages" (vector (json-object "role" "user" "content" "hi"))))
                                 (s (acc::open-reply req :conversation conv :directory tmp)))
                            (unwind-protect (read-all s) (close s :abort t)))))
                       threads)))
      (mapc #'sb-thread:join-thread threads))
    (sleep 0.3)
    (let ((alive (count-if (lambda (s)
                             (and (uiop:string-prefix-p "conv-conc-" (acc::session-conversation s))
                                  (acc::with-session (s) (acc::session-alive-p s))))
                           (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*)))))
      (assert (= alive 3)))))

(deftest eviction-during-finishing-never-truncates-terminal-events
  ;; Hold *saved-replies-lock* so finish-reply pauses inside save-reply in :finishing state,
  ;; set idle cap to 1, trigger make-room via an unrelated conversation, then release the lock.
  ;; The first stream MUST still receive message_delta and message_stop (no silent EOF).
  (with-mock-cli (:tmp-var tmp)
    (setf acc::*maximum-idle-processes* 1)
    (let* ((req1 (json-object "model" "claude-opus-5-6" "system" "sys"
                              "messages" (vector (json-object "role" "user" "content" "hi"))))
           (req2 (json-object "model" "claude-opus-5-6" "system" "sys"
                              "messages" (vector (json-object "role" "user" "content" "other"))))
           (s1   nil)
           (out1 nil)
           (reader-thread nil))
      (sb-thread:with-mutex (acc::*saved-replies-lock*)
        (setf s1 (acc::open-reply req1 :conversation "conv-fin-1" :directory tmp))
        (setf reader-thread
              (sb-thread:make-thread
               (lambda ()
                 (setf out1 (unwind-protect (read-all s1) (close s1 :abort t))))))
        ;; Wait until session enters :finishing (blocked on *saved-replies-lock*)
        (loop repeat 60
              until (some (lambda (st)
                            (and (equal (getf st :conversation) "conv-fin-1")
                                 (eq (getf st :state) :finishing)))
                          (acc:session-status))
              do (sleep 0.05))
        (assert (some (lambda (st)
                        (and (equal (getf st :conversation) "conv-fin-1")
                             (eq (getf st :state) :finishing)))
                      (acc:session-status)))
        ;; Trigger make-room -> trim-idle-sessions while conv-fin-1 is :finishing!
        (let* ((s2   (acc::open-reply req2 :conversation "conv-fin-2" :directory tmp :short-lived-p t))
               (out2 (unwind-protect (read-all s2) (close s2 :abort t))))
          (assert (search "ok pid=" out2))))
      (sb-thread:join-thread reader-thread)
      (assert (search "event: message_delta" out1))
      (assert (search "event: message_stop" out1))
      (assert (not (search "event: error" out1)))))
  ;; Same-conversation continuation arriving while session is :finishing for >150ms
  ;; MUST wait cleanly without SBCL condition-wait mutex-ownership errors and reuse warm session.
  (with-mock-cli (:tmp-var tmp :log-var log-path)
    (let* ((req1 (json-object "model" "claude-opus-5-6" "system" "sys"
                              "messages" (vector (json-object "role" "user" "content" "hi"))))
           (s1   nil)
           (out1 nil)
           (ans1 nil)
           (out2 nil)
           (err2 nil)
           (r1-thread nil)
           (c2-thread nil))
      (sb-thread:with-mutex (acc::*saved-replies-lock*)
        (setf s1 (acc::open-reply req1 :conversation "conv-wait-same" :directory tmp))
        (setf r1-thread
              (sb-thread:make-thread
               (lambda ()
                 (setf out1 (unwind-protect (read-all s1) (close s1 :abort t))))))
        (loop repeat 60
              until (some (lambda (st)
                            (and (equal (getf st :conversation) "conv-wait-same")
                                 (eq (getf st :state) :finishing)))
                          (acc:session-status))
              do (sleep 0.05))
        ;; Launch a same-conversation request while holding *saved-replies-lock* for 250ms
        (let ((pid (getf (find "conv-wait-same" (acc:session-status)
                               :key (lambda (e) (getf e :conversation)) :test #'equal)
                         :pid)))
          (setf ans1 (format nil "ok pid=~D" pid)))
        (setf c2-thread
              (sb-thread:make-thread
               (lambda ()
                 (handler-case
                     (let* ((req2 (json-object "model" "claude-opus-5-6" "system" "sys"
                                               "messages" (vector (json-object "role" "user" "content" "hi")
                                                                  (json-object "role" "assistant" "content" ans1)
                                                                  (json-object "role" "user" "content" "follow"))))
                            (s2   (acc::open-reply req2 :conversation "conv-wait-same" :directory tmp)))
                       (setf out2 (unwind-protect (read-all s2) (close s2 :abort t))))
                   (serious-condition (c) (setf err2 c))))))
        (sleep 0.25))
      (sb-thread:join-thread r1-thread)
      (sb-thread:join-thread c2-thread)
      (assert (null err2))
      (assert (search "event: message_stop" out1))
      (assert (search "ok pid=" out2))
      ;; Reused the warm session (only 1 spawn)!
      (assert (= 1 (count-if (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                             (uiop:split-string (uiop:read-file-string log-path)
                                                :separator '(#\Newline)))))))
  ;; Direct timeout test: wait-if-finishing returns NIL cleanly without mutex error on timeout
  (let ((fake (acc::make-session :finishing-p t :alive-p t)))
    (assert (null (acc::wait-if-finishing fake :timeout-seconds 0.05)))))

(deftest usage-ttl-cache-and-invalidation
  (with-mock-cli (:tmp-var tmp :log-var log-path)
    (let* ((counter (concatenate 'string (uiop:native-namestring tmp) "usage-count"))
           (cfg     (al::configuration-create :immutable-p t :defer-provider-validation-p t))
           (prov    (acc::make-provider cfg)))
      (sb-posix:setenv "MOCK_COUNTER_FILE" counter 1)
      (acc::invalidate-usage-cache)
      (let ((u1 (al::provider-rate-limits prov))
            (u2 (al::provider-rate-limits prov)))
        (assert (= (getf (getf u1 :primary) :used-percent) 42))
        (assert (equal u1 u2))
        (assert (= 1 (parse-integer (string-trim '(#\Space #\Newline) (uiop:read-file-string counter)))))
        (acc::invalidate-usage-cache)
        (al::provider-rate-limits prov)
        (assert (= 2 (parse-integer (string-trim '(#\Space #\Newline) (uiop:read-file-string counter))))))
      ;; Captured login snapshot keeps CLI env and cache key consistent across CLAUDE_CONFIG_DIR switch
      (let ((dir-a (uiop:native-namestring (merge-pathnames "u-acct-A/" tmp)))
            (dir-b (uiop:native-namestring (merge-pathnames "u-acct-B/" tmp))))
        (sb-posix:setenv "CLAUDE_CONFIG_DIR" dir-a 1)
        (let ((login-a (acc::capture-login-context)))
          (sb-posix:setenv "CLAUDE_CONFIG_DIR" dir-b 1)
          (let ((acct-b (acc::claude-account-key)))
            (acc::invalidate-usage-cache :all)
            (let ((u (acc::fetch-rate-limits login-a)))
              (assert (= (getf (getf u :primary) :used-percent) 42))
              (sb-thread:with-mutex (acc::*usage-cache-lock*)
                (assert (gethash (acc::login-context-account login-a) acc::*usage-cache-entries*))
                (assert (null (gethash acct-b acc::*usage-cache-entries*))))
              (let* ((lines (remove-if-not (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                                           (uiop:split-string (uiop:read-file-string log-path)
                                                              :separator '(#\Newline))))
                     (last-spawn (car (last lines))))
                (assert (search (format nil "cfg=~A" dir-a) last-spawn)))))))
      ;; Non-login-context account argument is rejected
      (assert (handler-case (progn (acc::fetch-rate-limits "raw-string") nil)
                (type-error () t)))
      ;; Superseded in-flight usage query MUST NOT overwrite fresher invalidated cache!
      (sb-posix:setenv "CLAUDE_CONFIG_DIR" (uiop:native-namestring (merge-pathnames "u-race/" tmp)) 1)
      (acc::invalidate-usage-cache :all)
      (sb-posix:setenv "MOCK_USAGE_PCT" "50" 1)
      (sb-posix:setenv "MOCK_USAGE_DELAY" "0.4" 1)
      (let* ((login (acc::capture-login-context))
             (slow  (sb-thread:make-thread (lambda () (acc::fetch-rate-limits login)))))
        (sleep 0.1)
        (acc::invalidate-usage-cache (acc::login-context-account login))
        (sb-posix:setenv "MOCK_USAGE_PCT" "100" 1)
        (sb-posix:setenv "MOCK_USAGE_DELAY" "0" 1)
        (let ((fresh (acc::fetch-rate-limits login)))
          (assert (= 100 (getf (getf fresh :primary) :used-percent))))
        (sb-thread:join-thread slow)
        (let ((after (acc::fetch-rate-limits login)))
          (assert (= 100 (getf (getf after :primary) :used-percent))))))))

(deftest saved-replies-pruning
  (with-isolated-provider-state ()
    (let ((acc::*maximum-saved-replies* 8)
          (conv (format nil "conv-prune-~A" (acc::random-hex 4))))
      (loop for i from 1 to 40
            do (acc::save-reply conv
                                (format nil "v1:~64,'0X" i)
                                (acc::make-uuid)
                                (acc::make-uuid)
                                :context-state (when (oddp i)
                                                 (acc::context-digest (list (format nil "ctx-~D" i))))))
      (let ((table (acc::saved-replies conv)))
        (assert (<= (hash-table-count table) 16))
        (assert (gethash (format nil "v1:~64,'0X" 40) table))
        (assert (null (gethash (format nil "v1:~64,'0X" 1) table)))
        (assert (equal (acc::context-digest (list "ctx-39"))
                       (third (gethash (format nil "v1:~64,'0X" 39) table))))))
    ;; Malformed entries are ignored; valid 5-column entries preserve digest and effort across prune
    (let* ((conv (format nil "conv-format-~A" (acc::random-hex 4)))
           (path (acc::saved-replies-path conv)))
      (ensure-directories-exist path)
      (with-open-file (out path :direction :output :if-exists :supersede :if-does-not-exist :create)
        (format out "v1:old3 sess-1 msg-1~%")
        (format out "v1:old4 sess-2 msg-2 1~%")
        (format out "v1:def5 sess-3 msg-3 - -~%")
        (format out "v1:hi5 sess-4 msg-4 - high~%")
        (format out "v1:dig5 sess-5 msg-5 deadbeefcafebabe0123456789abcdef high~%"))
      (let ((table (acc::saved-replies conv)))
        (assert (null (gethash "v1:old3" table)))
        (assert (null (gethash "v1:old4" table)))
        (assert (null (third (gethash "v1:def5" table))))
        (assert (null (fourth (gethash "v1:def5" table))))
        (assert (equal "high" (fourth (gethash "v1:hi5" table))))
        (assert (equal "deadbeefcafebabe0123456789abcdef" (third (gethash "v1:dig5" table)))))
      (acc::prune-saved-replies path)
      (let ((table (acc::saved-replies conv)))
        (assert (null (gethash "v1:old3" table)))
        (assert (null (gethash "v1:old4" table)))
        (assert (equal "deadbeefcafebabe0123456789abcdef" (third (gethash "v1:dig5" table))))
        (assert (null (fourth (gethash "v1:def5" table))))
        (assert (equal "high" (fourth (gethash "v1:hi5" table))))))
    ;; MCP lossless representability and historical tool ID extraction
    (let ((text-res (json-object "type" "tool_result" "tool_use_id" "t1" "content" "ok"))
          (b64-res  (json-object "type" "tool_result" "tool_use_id" "t2"
                                 "content" (vector (json-object "type" "image"
                                                                "source" (json-object "type" "base64"
                                                                                      "media_type" "image/png"
                                                                                      "data" "AA==")))))
          (url-res  (json-object "type" "tool_result" "tool_use_id" "t3"
                                 "content" (vector (json-object "type" "image"
                                                                "source" (json-object "type" "url"
                                                                                      "url" "https://example.invalid/red.png"))))))
      (assert (acc::mcp-result-lossless-p text-res))
      (assert (acc::mcp-result-lossless-p b64-res))
      (assert (not (acc::mcp-result-lossless-p url-res))))
    (let* ((msgs (make-array 2000))
           (t0   nil))
      (dotimes (i 2000)
        (setf (aref msgs i)
              (json-object "role" "assistant"
                           "content" (vector (json-object "type" "tool_use"
                                                          "id" (format nil "toolu_~D" i)
                                                          "name" "tool_a"
                                                          "input" (json-object))))))
      (setf t0 (get-internal-real-time))
      (let* ((ht (acc::historical-tool-use-ids msgs))
             (dt (/ (- (get-internal-real-time) t0)
                    (float internal-time-units-per-second 1.0d0))))
        (assert (hash-table-p ht))
        (assert (= 2000 (hash-table-count ht)))
        (assert (gethash "toolu_1999" ht))
        (assert (< dt 0.5d0))))))

(deftest stderr-multiline-diagnostics-and-context-counts
  (with-mock-cli (:mode "stderr_fail" :tmp-var tmp)
    (let* ((req (json-object "model" "claude-opus-5-6" "system" "sys"
                             "messages" (vector (json-object "role" "user" "content" "fail"))))
           (s   (acc::open-reply req :conversation "conv-err" :directory tmp :one-shot-p t))
           (out (unwind-protect (read-all s) (close s :abort t))))
      (assert (search "First error line" out))
      (assert (search "Second error line" out))))
  (let* ((cfg  (al::configuration-create :immutable-p t :defer-provider-validation-p t))
         (prov (acc::make-provider cfg))
         (proj (make-instance 'llm:wire-request
                              :model "claude-opus-5-6"
                              :items (list (json-object "type" "message" "role" "user" "content" "hi"))
                              :prefix '("sys")
                              :suffix '("ctx1" "ctx2")
                              :options '())))
    (multiple-value-bind (req volatile)
        (llm:provider-request-object prov proj #())
      (declare (ignore volatile))
      (assert (null (gethash "x_autolith_context_count" req)))
      (let ((copy (argo:json-object-copy req)))
        (assert (= 2 (sb-thread:with-mutex (acc::*context-counts-lock*)
                       (gethash (acc::at copy "messages") acc::*context-counts* 0))))))))

(deftest claim-session-never-deadlocks-with-firing-idle-timer
  (with-mock-cli (:tmp-var tmp)
    (let* ((req1 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "messages" (vector (json-object "role" "user" "content" "hello"))))
           (s1   (acc::open-reply req1 :conversation "conv-timer-race" :directory tmp))
           (out1 (unwind-protect (read-all s1) (close s1 :abort t)))
           (ans1 (let* ((pos (search "ok pid=" out1))
                        (end (position #\" out1 :start pos)))
                   (subseq out1 pos end)))
           (sess (find "conv-timer-race"
                       (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                       :key #'acc::session-conversation :test #'equal))
           (req2 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "messages" (vector (json-object "role" "user" "content" "hello")
                                     (json-object "role" "assistant" "content" ans1)
                                     (json-object "role" "user" "content" "follow up"))))
           (account (acc::claude-account-key))
           (turn2   (acc::parse-turn req2 0 tmp :account account))
           (timer-entered nil)
           (orig-install (fdefinition 'acc::install-reply)))
      (assert sess)
      (assert (acc::session-timer sess))
      (sb-ext:unschedule-timer (acc::session-timer sess))
      (setf (acc::session-timer sess)
            (sb-ext:make-timer
             (lambda ()
               (setf timer-entered t)
               (acc::close-if-idle sess))
             :thread t))
      (unwind-protect
           (progn
             (setf (fdefinition 'acc::install-reply)
                   (lambda (s turn reply)
                     (funcall orig-install s turn reply)
                     ;; Trigger the idle timer while SESSION-LOCK is held inside Phase 3
                     ;; so close-if-idle is actively blocked on SESSION-LOCK when
                     ;; claim-session reaches unschedule-timer.
                     (sb-ext:schedule-timer (acc::session-timer s) 0.001)
                     (loop repeat 100 until timer-entered do (sleep 0.005))
                     (sleep 0.01)))
             (sb-ext:with-timeout 3
               (multiple-value-bind (claimed reader plan)
                   (acc::claim-session turn2 account "conv-timer-race" nil)
                 (assert timer-entered)
                 (assert (eq claimed sess))
                 (assert (acc::session-alive-p sess))
                 (acc::deliver-plan claimed plan)
                 (let ((out2 (unwind-protect (read-all reader) (close reader :abort t))))
                   (assert (search "ok pid=" out2))))))
        (setf (fdefinition 'acc::install-reply) orig-install)))))

(deftest failed-warm-claim-preserves-context-and-session
  (with-mock-cli (:tmp-var tmp :log-var log-path)
    (let* ((req1 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "messages" (vector (json-object "role" "user" "content" "hello"))))
           (s1   (acc::open-reply req1 :conversation "conv-claim-fail" :directory tmp))
           (out1 (unwind-protect (read-all s1) (close s1 :abort t)))
           (ans1 (let* ((pos (search "ok pid=" out1))
                        (end (position #\" out1 :start pos)))
                   (subseq out1 pos end)))
           (sess (find "conv-claim-fail"
                       (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                       :key #'acc::session-conversation :test #'equal))
           (req2 (json-object
                  "model" "claude-opus-5-6" "system" "sys"
                  "messages" (vector
                              (json-object "role" "user" "content" "hello")
                              (json-object "role" "assistant" "content" ans1)
                              (json-object "role" "user"
                                           "content" (vector (json-object "type" "text" "text" "follow up")
                                                             (json-object "type" "text"
                                                                          "text" "MUST_SURVIVE_FAILED_CLAIM"))))))
           (orig-prepare (fdefinition 'acc::prepare-reply))
           (failed-p nil))
      (assert sess)
      (unwind-protect
           (progn
             (setf (fdefinition 'acc::prepare-reply)
                   (lambda (s turn)
                     (declare (ignore s turn))
                     (error "injected pipe failure")))
             (handler-case
                 (acc::open-reply req2 :conversation "conv-claim-fail" :directory tmp :context-count 1)
               (error () (setf failed-p t))))
        (setf (fdefinition 'acc::prepare-reply) orig-prepare))
      (assert failed-p)
      (acc::with-session (sess)
        (assert (acc::session-idle-p sess))
        (assert (null (acc::session-context-state sess))))
      (assert (sb-ext:timer-scheduled-p (acc::session-timer sess)))
      ;; Retrying the exact same request must reuse the warm session and send full context.
      (let* ((s2   (acc::open-reply req2 :conversation "conv-claim-fail" :directory tmp :context-count 1))
             (out2 (unwind-protect (read-all s2) (close s2 :abort t)))
             (log  (uiop:read-file-string log-path)))
        (assert (search "ok pid=" out2))
        (assert (= 1 (count-if (lambda (l) (uiop:string-prefix-p "SPAWN " l))
                               (uiop:split-string log :separator '(#\Newline)))))
        (assert (search "MUST_SURVIVE_FAILED_CLAIM" log))
        (assert (not (search "remains in effect" log)))))))

(deftest interrupted-startup-cleans-pool-and-process
  (with-mock-cli (:tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "messages" (vector (json-object "role" "user" "content" "hello"))))
           (orig-register (fdefinition 'acc::register-session))
           (captured nil)
           (failed-p nil))
      (unwind-protect
           (progn
             (setf (fdefinition 'acc::register-session)
                   (lambda (session)
                     (setf captured session)
                     (funcall orig-register session)
                     (error "injected post-register interrupt")))
             (handler-case
                 (acc::open-reply req :conversation "conv-startup-abort" :directory tmp)
               (error () (setf failed-p t))))
        (setf (fdefinition 'acc::register-session) orig-register))
      (assert failed-p)
      (assert captured)
      (assert (not (sb-thread:with-mutex (acc::*sessions-lock*)
                     (member captured acc::*sessions* :test #'eq))))
      (acc::with-session (captured)
        (assert (not (acc::session-alive-p captured)))
        (assert (null (acc::session-process captured)))
        (assert (null (acc::session-active-reply captured)))))))

(deftest resource-acquisition-survives-async-interrupt
  ;; 1. Async interrupt during spawn's set-nonblocking must never orphan the subprocess.
  (with-mock-cli (:tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "messages" (vector (json-object "role" "user" "content" "hello"))))
           (orig-spawn    (fdefinition 'acc::spawn))
           (orig-nonblock (fdefinition 'acc::set-nonblocking))
           (spawned-proc  nil)
           (fired-p       nil)
           (interrupted-p nil))
      (unwind-protect
           (progn
             (setf (fdefinition 'acc::spawn)
                   (lambda (&rest args)
                     (let ((proc (apply orig-spawn args)))
                       (setf spawned-proc proc)
                       proc))
                   (fdefinition 'acc::set-nonblocking)
                   (lambda (stream)
                     (unless fired-p
                       (setf fired-p t)
                       (sb-thread:interrupt-thread
                        sb-thread:*current-thread*
                        (lambda () (error "injected async spawn interrupt"))))
                     (funcall orig-nonblock stream)))
             (handler-case
                 (acc::open-reply req :conversation "conv-async-spawn" :directory tmp)
               (error () (setf interrupted-p t))))
        (setf (fdefinition 'acc::spawn)          orig-spawn
              (fdefinition 'acc::set-nonblocking) orig-nonblock))
      (assert fired-p)
      (assert interrupted-p)
      (assert spawned-proc)
      (assert (not (sb-ext:process-alive-p spawned-proc)))
      (assert (null (find "conv-async-spawn"
                          (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                          :key #'acc::session-conversation :test #'equal)))))
  ;; 2. Async interrupt during make-pipe's set-fd-nonblocking must not leak fds.
  (with-mock-cli (:tmp-var tmp)
    (let* ((req (json-object
                 "model" "claude-opus-5-6" "system" "sys"
                 "messages" (vector (json-object "role" "user" "content" "hello"))))
           (orig-fd-nb    (fdefinition 'acc::set-fd-nonblocking))
           (before-fds    (length (directory #P"/proc/self/fd/*")))
           (fired-p       nil)
           (interrupted-p nil))
      (unwind-protect
           (progn
             (setf (fdefinition 'acc::set-fd-nonblocking)
                   (lambda (fd)
                     (unless fired-p
                       (setf fired-p t)
                       (sb-thread:interrupt-thread
                        sb-thread:*current-thread*
                        (lambda () (error "injected async pipe interrupt"))))
                     (funcall orig-fd-nb fd)))
             (handler-case
                 (acc::open-reply req :conversation "conv-async-pipe" :directory tmp)
               (error () (setf interrupted-p t))))
        (setf (fdefinition 'acc::set-fd-nonblocking) orig-fd-nb))
      (assert fired-p)
      (assert interrupted-p)
      (assert (<= (length (directory #P"/proc/self/fd/*")) before-fds)))))

;;;; -- Runner (disposable isolated SBCL worker by default) --

(defun run-tests-in-process ()
  "Run every test in *TESTS* in the current image; signal an error if any fail."
  (let ((passed 0)
        (failed '()))
    (dolist (entry *tests*)
      (destructuring-bind (name . fn) entry
        (handler-case
            (progn
              (funcall fn)
              (incf passed)
              (format t "  PASS ~A~%" name)
              (finish-output))
          (serious-condition (c)
            (push (cons name c) failed)
            (format *error-output* "  FAIL ~A: ~A~%" name c)
            (finish-output *error-output*)))))
    (format t "~&~D passed, ~D failed.~%" passed (length failed))
    (finish-output)
    (when failed
      (error "~D test~:P failed: ~{~A~^, ~}" (length failed) (mapcar #'car (nreverse failed))))
    t))

(defun run-tests (&key in-process-p)
  "Run the test suite. By default, spawns a disposable SBCL worker process with
an isolated XDG_CACHE_HOME and CLAUDE_CONFIG_DIR so live provider sessions and
state in the calling Lisp image are never touched."
  (if in-process-p
      (run-tests-in-process)
      (let* ((tmp          (make-temp-dir))
             (sbcl         (find-sbcl-binary))
             (autolith-asd (uiop:native-namestring
                            (asdf:system-source-file (asdf:find-system "autolith"))))
             (lode-asd     (uiop:native-namestring
                            (asdf:system-source-file (asdf:find-system "autolith-claude-code"))))
             (cache-dir    (uiop:native-namestring (merge-pathnames "xdg-cache/" tmp)))
             (cfg-dir      (uiop:native-namestring (merge-pathnames "claude-cfg/" tmp)))
             (env          (append
                            (list (format nil "XDG_CACHE_HOME=~A" cache-dir)
                                  (format nil "CLAUDE_CONFIG_DIR=~A" cfg-dir))
                            (remove-if (lambda (e)
                                         (or (uiop:string-prefix-p "XDG_CACHE_HOME=" e)
                                             (uiop:string-prefix-p "CLAUDE_CONFIG_DIR=" e)))
                                       (sb-ext:posix-environ)))))
        (ensure-directories-exist (merge-pathnames "xdg-cache/" tmp))
        (ensure-directories-exist (merge-pathnames "claude-cfg/" tmp))
        (unwind-protect
             (let ((proc (sb-ext:run-program
                          sbcl
                          (list "--noinform" "--non-interactive"
                                "--eval" "(require :asdf)"
                                "--eval" (format nil "(asdf:load-asd ~S)" autolith-asd)
                                "--eval" "(asdf:load-system :autolith)"
                                "--eval" (format nil "(asdf:load-asd ~S)" lode-asd)
                                "--eval" "(asdf:load-system :autolith-claude-code/tests)"
                                "--eval" "(autolith-claude-code/tests:run-tests :in-process-p t)")
                          :search t :wait t
                          :output *standard-output*
                          :error  *error-output*
                          :environment env)))
               (unless (zerop (sb-ext:process-exit-code proc))
                 (error "autolith-claude-code/tests worker exited with code ~D."
                        (sb-ext:process-exit-code proc)))
               t)
          (ignore-errors (uiop:delete-directory-tree tmp :validate t))))))
