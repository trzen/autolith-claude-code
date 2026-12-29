(in-package #:autolith-claude-code/tests)

;;;; Real Claude Code CLI integration tests against an offline loopback
;;;; Anthropic Messages API simulator (spends zero subscription tokens).

(defun tool-a-spec ()
  (vector (json-object "name" "tool_a" "description" "desc"
                       "input_schema" (json-object "type" "object"))))

(defun make-real-req (messages &key (tools (tool-a-spec)))
  (let ((req (json-object "model" "claude-opus-5-6"
                          "system" "sys"
                          "messages" messages)))
    (when tools
      (setf (gethash "tools" req) tools))
    req))

(defun make-tool-followup-req (result-content &key is-error extra-blocks (tool-id "toolu_sim_1"))
  (let ((tr (json-object "type" "tool_result"
                         "tool_use_id" tool-id
                         "content" result-content)))
    (when is-error
      (setf (gethash "is_error" tr) t))
    (make-real-req
     (vector
      (json-object "role" "user" "content" "run tool")
      (json-object "role" "assistant"
                   "content" (vector (json-object "type" "tool_use"
                                                  "id" tool-id
                                                  "name" "tool_a"
                                                  "input" (json-object))))
      (json-object "role" "user"
                   "content" (coerce (cons tr extra-blocks) 'vector))))))

(defun read-reply (request &key conversation directory effort (short-lived-p t) (context-count 0) deadline)
  (let ((s (acc::open-reply request
                            :conversation  conversation
                            :directory     directory
                            :effort        effort
                            :short-lived-p short-lived-p
                            :context-count context-count)))
    (if deadline
        (sb-sys:with-deadline (:seconds deadline)
          (unwind-protect (read-all s) (close s :abort t)))
        (unwind-protect (read-all s) (close s :abort t)))))

(defun api-log-lines (log-path)
  (remove-if (lambda (l) (zerop (length l)))
             (uiop:split-string (uiop:read-file-string log-path)
                                :separator '(#\Newline))))

(defmacro def-real-cli-test (name (&key env) &body body)
  "Register a real-CLI loopback test; skips cleanly if `claude` is not on PATH."
  `(deftest ,name
     (if (not (acc::executable-available-p "claude"))
         (format t "    (skipped: claude CLI not on PATH)~%")
         (with-isolated-provider-state (tmp)
           ,@(loop for (k v) in env
                   collect `(sb-posix:setenv ,k ,v 1))
           (with-loopback-api (port api-log tmp)
             (setf acc:*claude-executable* "claude"
                   acc::*extra-environment*
                   (list (format nil "ANTHROPIC_BASE_URL=http://127.0.0.1:~D" port)
                         "ANTHROPIC_API_KEY=sk-ant-test-loopback"))
             ,@body)))))


(def-real-cli-test real-cli-eviction-emits-zero-extra-requests ()
  (let* ((req (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out (read-reply req :conversation "conv-real-evict" :directory tmp)))
    (assert (search "\"stop_reason\":\"tool_use\"" out))
    (assert (search "tool_a" out))
    (let ((sess (find "conv-real-evict"
                      (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                      :key #'acc::session-conversation :test #'equal)))
      (assert sess)
      (acc::close-if-idle sess)
      (loop repeat 60
            while (sb-thread:with-mutex (acc::*sessions-lock*)
                    (member sess acc::*sessions* :test #'eq))
            do (sleep 0.05)))
    (sleep 0.5)
    (assert (= 1 (length (api-log-lines api-log))))))

(def-real-cli-test real-cli-oversized-530k-tool-result ()
  (let* ((req1 (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out1 (read-reply req1 :conversation "conv-real-big" :directory tmp)))
    (assert (search "\"stop_reason\":\"tool_use\"" out1))
    (let* ((huge (concatenate 'string
                              (make-string 530000 :initial-element #\Z)
                              "END_OF_530K_RESULT"))
           (req2 (make-tool-followup-req
                  huge
                  :extra-blocks (list (json-object "type" "text" "text" "RUNTIME_CTX_SENTINEL_530K"))))
           (out2 (read-reply req2 :conversation "conv-real-big" :directory tmp :context-count 1))
           (log  (uiop:read-file-string api-log)))
      (assert (search "sim reply 2" out2))
      (assert (search "END_OF_530K_RESULT" log))
      (assert (search "RUNTIME_CTX_SENTINEL_530K" log))
      (assert (not (search "The user sent a new message while you were working" log))))))

(def-real-cli-test real-cli-unicode-runtime-context ()
  (let* ((req1 (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out1 (read-reply req1 :conversation "conv-real-uni" :directory tmp)))
    (assert (search "\"stop_reason\":\"tool_use\"" out1))
    (let* ((uni-ctx (concatenate 'string
                                 (make-string 260000 :initial-element (code-char #x1F600))
                                 "UNICODE_TRAILING_SENTINEL"))
           (req2 (make-tool-followup-req
                  "tiny-result"
                  :extra-blocks (list (json-object "type" "text" "text" uni-ctx))))
           (out2 (read-reply req2 :conversation "conv-real-uni" :directory tmp :context-count 1))
           (log  (uiop:read-file-string api-log)))
      (assert (search "sim reply 2" out2))
      (assert (search "UNICODE_TRAILING_SENTINEL" log))
      (assert (not (search "The user sent a new message while you were working" log))))))

(def-real-cli-test real-cli-rejects-bare-unprefixed-tool (:env (("MOCK_API_FORCE_TOOL_NAME" "tool_a")))
  (let* ((req (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out (read-reply req :conversation "conv-bad-bare" :directory tmp)))
    (assert (search "event: error" out))
    (assert (search "invalid_tool_use" out))
    (assert (not (search "\"type\":\"tool_use\"" out)))
    (sleep 0.5)
    (assert (= 1 (length (api-log-lines api-log))))))

(def-real-cli-test real-cli-rejects-unknown-prefixed-tool (:env (("MOCK_API_FORCE_TOOL_NAME" "mcp__al__unknown")))
  (let* ((req (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out (read-reply req :conversation "conv-bad-unk" :directory tmp)))
    (assert (search "event: error" out))
    (assert (search "invalid_tool_use" out))
    (assert (not (search "\"type\":\"tool_use\"" out)))
    (sleep 0.5)
    (assert (= 1 (length (api-log-lines api-log))))))

(def-real-cli-test real-cli-large-failed-tool-result ()
  (let* ((req1 (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out1 (read-reply req1 :conversation "conv-real-err" :directory tmp)))
    (assert (search "\"stop_reason\":\"tool_use\"" out1))
    (let* ((err-body (concatenate 'string
                                  "ERR_START_"
                                  (make-string 20000 :initial-element #\E)
                                  "_ERR_END"))
           (ctx-body (concatenate 'string
                                  "CTX_START_"
                                  (make-string 18000 :initial-element #\C)
                                  "_CTX_END"))
           (req2 (make-tool-followup-req
                  err-body
                  :is-error t
                  :extra-blocks (list (json-object "type" "text" "text" ctx-body))))
           (out2 (read-reply req2 :conversation "conv-real-err" :directory tmp :context-count 1))
           (log  (uiop:read-file-string api-log)))
      (assert (search "sim reply 2" out2))
      (assert (search "_ERR_END" log))
      (assert (search "CTX_START_" log))
      (assert (search "_CTX_END" log))
      (assert (not (search "The user sent a new message while you were working" log))))))

(def-real-cli-test real-cli-small-failed-tool-result-stays-warm ()
  (let* ((req1 (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out1 (read-reply req1 :conversation "conv-real-serr" :directory tmp)))
    (assert (search "\"stop_reason\":\"tool_use\"" out1))
    (let* ((req2 (make-tool-followup-req
                  "File not found: /missing.txt"
                  :is-error t
                  :extra-blocks (list (json-object "type" "text" "text" "SMALL_ERR_RUNTIME_CTX"))))
           (out2 (read-reply req2 :conversation "conv-real-serr" :directory tmp :context-count 1))
           (st   (find "conv-real-serr" (acc:session-status)
                       :key (lambda (e) (getf e :conversation)) :test #'equal))
           (lines (api-log-lines api-log))
           (r2   (json-decode (second lines)))
           (msgs (acc::at r2 "body" "messages"))
           (tr   (loop for m across msgs
                       for c = (acc::at m "content")
                       thereis (and (vectorp c)
                                    (find-if (lambda (b) (equal (acc::at b "type") "tool_result")) c)))))
      (assert (search "sim reply 2" out2))
      (assert (eq (getf st :origin) :continue))
      (assert tr)
      (assert (eq t (acc::at tr "is_error")))
      (assert (search "File not found: /missing.txt" (second lines)))
      (assert (search "SMALL_ERR_RUNTIME_CTX" (second lines)))
      (assert (not (search "The user sent a new message while you were working" (second lines)))))))

(def-real-cli-test real-cli-mid-tool-chain-effort-change ()
  (let* ((req1 (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out1 (read-reply req1 :conversation "conv-real-eff" :directory tmp :effort "low")))
    (assert (search "\"stop_reason\":\"tool_use\"" out1))
    (let* ((req2  (make-tool-followup-req "ok"))
           (out2  (read-reply req2 :conversation "conv-real-eff" :directory tmp :effort "high"))
           (lines (api-log-lines api-log))
           (r1    (json-decode (first lines)))
           (r2    (json-decode (second lines))))
      (assert (search "sim reply 2" out2))
      (assert (= 2 (length lines)))
      (assert (equal (acc::at r1 "body" "output_config" "effort") "low"))
      (assert (equal (acc::at r2 "body" "output_config" "effort") "high")))))

(def-real-cli-test real-cli-slash-leading-prompt ()
  (let* ((req (make-real-req (vector (json-object "role" "user" "content" "/help should return JSON"))
                             :tools nil))
         (out (read-reply req :conversation "conv-real-slash" :directory tmp))
         (log (uiop:read-file-string api-log)))
    (assert (search "sim reply 1" out))
    (assert (not (search "event: error" out)))
    (assert (search "/help should return JSON" log))))

(def-real-cli-test real-cli-mixed-tool-and-slash-path ()
  (let* ((req1 (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out1 (read-reply req1 :conversation "conv-real-mix1" :directory tmp)))
    (assert (search "\"stop_reason\":\"tool_use\"" out1))
    (let* ((msg  "/tmp/a.lisp needs review")
           (req2 (make-tool-followup-req "tool-ok"
                                         :extra-blocks (list (json-object "type" "text" "text" msg))))
           (out2 (read-reply req2 :conversation "conv-real-mix1" :directory tmp)))
      (sleep 0.4)
      (let ((lines (api-log-lines api-log)))
        (assert (search "sim reply 2" out2))
        (assert (= 2 (length lines)))
        (assert (search msg (second lines)))))))

(def-real-cli-test real-cli-mixed-tool-and-slash-command ()
  (let* ((req1 (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out1 (read-reply req1 :conversation "conv-real-mix2" :directory tmp)))
    (assert (search "\"stop_reason\":\"tool_use\"" out1))
    (let* ((msg  "/help marker")
           (req2 (make-tool-followup-req "tool-ok"
                                         :extra-blocks (list (json-object "type" "text" "text" msg))))
           (out2 (read-reply req2 :conversation "conv-real-mix2" :directory tmp)))
      (sleep 0.4)
      (let ((lines (api-log-lines api-log)))
        (assert (search "sim reply 2" out2))
        (assert (= 2 (length lines)))
        (assert (search msg (second lines)))))))

(def-real-cli-test real-cli-url-image-tool-result ()
  (let* ((req1 (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out1 (read-reply req1 :conversation "conv-real-urlimg" :directory tmp)))
    (assert (search "\"stop_reason\":\"tool_use\"" out1))
    (let* ((url-img (json-object "type" "image"
                                 "source" (json-object "type" "url"
                                                       "url" "https://example.invalid/red.png")))
           (req2    (make-tool-followup-req (vector url-img)))
           (out2    (read-reply req2 :conversation "conv-real-urlimg" :directory tmp))
           (r2      (json-decode (second (api-log-lines api-log))))
           (msgs    (acc::at r2 "body" "messages"))
           (tr-blk  (loop for m across msgs
                          for c = (acc::at m "content")
                          thereis (and (vectorp c)
                                       (find-if (lambda (b) (equal (acc::at b "type") "tool_result")) c))))
           (img-blk (and tr-blk (vectorp (acc::at tr-blk "content"))
                         (find-if (lambda (b) (equal (acc::at b "type") "image"))
                                  (acc::at tr-blk "content")))))
      (assert (search "sim reply 2" out2))
      (assert tr-blk)
      (assert img-blk)
      (assert (equal (acc::at img-blk "source" "type") "url"))
      (assert (equal (acc::at img-blk "source" "url") "https://example.invalid/red.png")))))

(def-real-cli-test real-cli-truncated-tool-call-no-deadlock (:env (("MOCK_API_STOP_REASON" "max_tokens")))
  (let* ((req (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out (read-reply req :conversation "conv-real-trunc" :directory tmp
                              :short-lived-p nil :deadline 15)))
    (assert (search "event: error" out))
    (assert (search "max_tokens" out))
    (assert (zerop (hash-table-count (acc::saved-replies "conv-real-trunc"))))))

(def-real-cli-test real-cli-historical-slash-replay ()
  (let* ((req (make-real-req
               (vector
                (json-object "role" "user" "content" "run tool")
                (json-object "role" "assistant"
                             "content" (vector (json-object "type" "tool_use"
                                                            "id" "toolu_hist_1"
                                                            "name" "tool_a"
                                                            "input" (json-object))))
                (json-object "role" "user"
                             "content" (vector (json-object "type" "tool_result"
                                                            "tool_use_id" "toolu_hist_1"
                                                            "content" "HISTORICAL_TOOL_VALUE_OK")
                                               (json-object "type" "text" "text" "/help marker")))
                (json-object "role" "assistant" "content" "previous answer")
                (json-object "role" "user" "content" "next question"))))
         (out (read-reply req :conversation "conv-real-hslash" :directory tmp))
         (log (uiop:read-file-string api-log)))
    (assert (search "toolu_sim_1" out))
    (assert (search "HISTORICAL_TOOL_VALUE_OK" log))
    (assert (not (search "Tool result missing due to internal error" log)))))

(def-real-cli-test real-cli-truncated-tool-json-zero-retry
    (:env (("MOCK_API_STOP_REASON" "max_tokens")
           ("MOCK_API_TOOL_JSON" "{\"a\": ")))
  (let* ((req (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out (read-reply req :conversation "conv-real-badjson" :directory tmp)))
    (assert (search "event: error" out))
    (assert (search "malformed tool arguments" out))
    (sleep 0.5)
    (assert (= 1 (length (api-log-lines api-log))))))

(def-real-cli-test real-cli-rejects-unsafe-js-integer
    (:env (("MOCK_API_TOOL_JSON" "{\"id\":9007199254740993}")))
  (let* ((req (make-real-req (vector (json-object "role" "user" "content" "run tool"))))
         (out (read-reply req :conversation "conv-real-bigint" :directory tmp)))
    (assert (search "event: error" out))
    (assert (search "outside JavaScript safe range" out))
    (sleep 0.4)
    (assert (= 1 (length (api-log-lines api-log))))))

(def-real-cli-test real-cli-resume-deduplicates-unchanged-context ()
  (let* ((ctx-a "RESUMED_CTX_BODY_SENTINEL")
         (ctx-b "UPDATED_CTX_BODY_SENTINEL")
         (req1  (make-real-req
                 (vector (json-object "role" "user"
                                      "content" (vector (json-object "type" "text" "text" "run tool")
                                                        (json-object "type" "text" "text" ctx-a))))))
         (out1  (read-reply req1 :conversation "conv-real-resdedup" :directory tmp
                                 :short-lived-p nil :context-count 1)))
    (assert (search "\"stop_reason\":\"tool_use\"" out1))
    ;; Mixed tool_result + user interruption forces --resume; identical context
    ;; should emit only the short repetition notice, not duplicate ctx-a.
    (let* ((req2  (make-real-req
                   (vector
                    (json-object "role" "user"
                                 "content" (vector (json-object "type" "text" "text" "run tool")))
                    (json-object "role" "assistant"
                                 "content" (vector (json-object "type" "tool_use"
                                                                "id" "toolu_sim_1"
                                                                "name" "tool_a"
                                                                "input" (json-object))))
                    (json-object "role" "user"
                                 "content" (vector (json-object "type" "tool_result"
                                                                "tool_use_id" "toolu_sim_1"
                                                                "content" "tool-ok")
                                                   (json-object "type" "text" "text" "interrupting now")
                                                   (json-object "type" "text" "text" ctx-a))))))
           (out2  (read-reply req2 :conversation "conv-real-resdedup" :directory tmp
                                   :short-lived-p nil :context-count 1))
           (st2   (find "conv-real-resdedup" (acc:session-status)
                        :key (lambda (e) (getf e :conversation)) :test #'equal))
           (line2 (second (api-log-lines api-log)))
           (pos1  (search ctx-a line2)))
      (assert (search "sim reply 2" out2))
      (assert (eq (getf st2 :origin) :resume))
      (assert (search "remains in effect" line2))
      ;; ctx-a appears once (from Turn 1's resumed history), never duplicated in Turn 2.
      (assert pos1)
      (assert (null (search ctx-a line2 :start2 (+ pos1 (length ctx-a))))))
    ;; Evict the warm session to force another --resume, now with changed context ctx-b.
    (let ((sess (find "conv-real-resdedup"
                      (sb-thread:with-mutex (acc::*sessions-lock*) (copy-list acc::*sessions*))
                      :key #'acc::session-conversation :test #'equal)))
      (assert sess)
      (acc::close-if-idle sess)
      (loop repeat 60
            while (sb-thread:with-mutex (acc::*sessions-lock*)
                    (member sess acc::*sessions* :test #'eq))
            do (sleep 0.05)))
    (let* ((req3  (make-real-req
                   (vector
                    (json-object "role" "user"
                                 "content" (vector (json-object "type" "text" "text" "run tool")))
                    (json-object "role" "assistant"
                                 "content" (vector (json-object "type" "tool_use"
                                                                "id" "toolu_sim_1"
                                                                "name" "tool_a"
                                                                "input" (json-object))))
                    (json-object "role" "user"
                                 "content" (vector (json-object "type" "tool_result"
                                                                "tool_use_id" "toolu_sim_1"
                                                                "content" "tool-ok")
                                                   (json-object "type" "text" "text" "interrupting now")))
                    (json-object "role" "assistant" "content" "sim reply 2")
                    (json-object "role" "user"
                                 "content" (vector (json-object "type" "text" "text" "after restart")
                                                   (json-object "type" "text" "text" ctx-b))))))
           (out3  (read-reply req3 :conversation "conv-real-resdedup" :directory tmp
                                   :short-lived-p nil :context-count 1))
           (st3   (find "conv-real-resdedup" (acc:session-status)
                        :key (lambda (e) (getf e :conversation)) :test #'equal))
           (line3 (third (api-log-lines api-log))))
      (assert (search "sim reply 3" out3))
      (assert (eq (getf st3 :origin) :resume))
      (assert (search ctx-b line3)))))
