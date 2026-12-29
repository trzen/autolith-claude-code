(in-package #:autolith-claude-code)

;;;; Individual Claude Code CLI subprocess lifecycle, stdio MCP bridge, and
;;;; reply coordination. Global session pooling lives in pool.lisp.
;;;;
;;;; Ownership invariants:
;;;;   - SESSION-LOCK protects in-memory state only; it is NEVER held across I/O,
;;;;     subprocess creation, or timer cancellation.
;;;;   - SESSION-WRITE-LOCK serializes stdin writes; descriptors are only closed
;;;;     after the subprocess has exited and WRITE-LOCK is acquired.
;;;;   - Lock order: FINISH-LOCK -> SESSION-LOCK (never reversed).
;;;;   - Cancellation and eviction signal the subprocess (SIGTERM -> async
;;;;     SIGKILL) without closing stdin early, so Claude Code never synthesizes
;;;;     interrupted tool results on EOF.

(defparameter *maximum-diagnostic-lines* 5
  "Maximum recent stderr lines kept for error diagnostics.")

(defvar *startup-timeout-seconds* 30
  "Seconds to wait for the CLI to initialize or resume a session.")

(defvar *replay-timeout-seconds* 30
  "Seconds to wait for the CLI to accept and acknowledge each replayed message.")

(defstruct session
  conversation account model process spawner tools effort idle-seconds cache-dir
  (registry (make-tool-registry))
  ;; Pool lifecycle hooks installed by pool.lisp when registering a session.
  on-idle on-exit
  ;; The CLI's id for this session, or NIL when it is not saved.
  id
  (lock (sb-thread:make-mutex :name "claude-code session"))
  (write-lock (sb-thread:make-mutex :name "claude-code stdin"))
  (finish-lock (sb-thread:make-mutex :name "claude-code finish"))
  (finish-cv (sb-thread:make-waitqueue :name "claude-code finish"))
  (alive-p t)
  (finishing-p nil)
  timer
  (used-at 0)
  (origin :fresh)
  (replayed-count 0)
  ;; What the CLI knows: digest up to its latest user message, reply key and
  ;; message id of its reply, and tool ids awaiting results.
  digest
  reply-key
  message-id
  (last-tool-ids '())
  (context-state nil)
  ;; Pending MCP tools/call requests and Autolith tool_result payloads, by tool_use id.
  (calls '())
  (results '())
  ;; In-flight REPLY struct while streaming, or NIL between replies.
  active-reply
  ;; Error/rate-limit diagnostics.
  api-error rate-limit (diagnostics '()))

(defmacro with-session ((session) &body body)
  `(sb-thread:with-recursive-lock ((session-lock ,session)) ,@body))

(defun send (session object &key (timeout *replay-timeout-seconds*))
  "Write OBJECT to SESSION's stdin using WRITE-LOCK without holding SESSION-LOCK."
  (let ((process (with-session (session)
                   (unless (session-alive-p session)
                     (error "Autolith closed this Claude Code session."))
                   (session-process session))))
    (unless process
      (error "Claude Code session has no running process."))
    (sb-thread:with-mutex ((session-write-lock session))
      (send-line process object :timeout timeout))))

(defun close-session-process (session process)
  "Stop PROCESS, wait for exit, then close its descriptors under WRITE-LOCK so
no concurrent writer can race with descriptor closure."
  (when process
    (stop-process-wait process)
    (sb-thread:with-mutex ((session-write-lock session))
      (ignore-errors (sb-ext:process-close process)))))

(defun session-cancelled-fn (session)
  "Return a predicate that becomes true once SESSION is closed or cancelled."
  (lambda () (not (with-session (session) (session-alive-p session)))))

(defun session-idle-p (session)
  "True when SESSION is alive, between replies, and not finishing delivery.
Caller must hold SESSION-LOCK."
  (and (session-alive-p session)
       (null (session-active-reply session))
       (not (session-finishing-p session))))

(defun stop-session (session &key predicate immediate-p)
  "Mark SESSION closed when PREDICATE (if given) holds under SESSION-LOCK,
then signal its subprocess outside the lock."
  (let ((process (with-session (session)
                   (when (or (null predicate) (funcall predicate session))
                     (setf (session-alive-p session) nil)
                     (session-process session)))))
    (when process
      (if immediate-p
          (kill-process-now process)
          (terminate-process-async process)))))

(defun kill-divergent-session (session)
  "Immediately SIGKILL a divergent CLI process before it can issue autonomous
follow-up requests (e.g. after a locally rejected tool call)."
  (stop-session session :immediate-p t))

(defun close-session (session)
  "Stop SESSION's process asynchronously. Its owning thread reaps and closes descriptors."
  (stop-session session))

(defun close-if-idle (session)
  (stop-session session :predicate #'session-idle-p))

(defun cancel-if-active (session writer)
  "Signal SESSION immediately when Autolith closes its stream before the reply finishes.
Ignored once SESSION enters :finishing (so closing after reading message_stop
does not kill a healthy warm session); a genuine premature close still aborts
emit immediately via POLLERR/EPIPE."
  (stop-session session
                :predicate (lambda (s)
                             (let ((reply (session-active-reply s)))
                               (and reply
                                    (eq (reply-writer reply) writer)
                                    (not (session-finishing-p s)))))))

(defun continues-p (session turn)
  "True when TURN holds what the CLI knows, its latest reply, and the results of
exactly the tools that reply called."
  (let ((key (turn-continuation-key turn)))
    (and key
         (equal key (session-reply-key session))
         (same-ids-p (session-last-tool-ids session)
                     (turn-tool-result-ids turn)))))


;;;; -- Sending, MCP bridge & warm delivery --

(defun slash-text-block-p (block)
  "True when BLOCK is a text block whose first non-whitespace character is #\\/."
  (and (equal (at block "type") "text")
       (let ((text (at block "text")))
         (and (stringp text)
              (uiop:string-prefix-p "/" (string-left-trim '(#\Space #\Tab #\Return #\Newline) text))))))

(defun guard-slash-blocks (blocks)
  "Append a trailing whitespace text block when BLOCKS contains slash-leading
user text so Claude Code does not intercept `/help` or filesystem paths like
`/tmp/a.lisp` as local CLI commands."
  (if (some #'slash-text-block-p blocks)
      (append blocks (list (json-object "type" "text" "text" " ")))
      blocks))

(defun send-message (session role blocks &key (query-p t) (timeout *replay-timeout-seconds*))
  (let* ((safe-blocks (if (equal role "user")
                          (guard-slash-blocks blocks)
                          blocks))
         (line (json-object "type" role
                            "message" (json-object "role" role
                                                   "content" (coerce safe-blocks 'vector)))))
    (unless query-p
      (setf (gethash "shouldQuery" line) (argo:json-false)))
    (send session line :timeout timeout)))

(defun send-mcp-response (session call result)
  (send session
        (json-object
         "type" "control_response"
         "response" (json-object
                     "subtype" "success"
                     "request_id" (at call "request_id")
                     "response" (json-object
                                 "mcp_response"
                                 (json-object "jsonrpc" "2.0"
                                              "id" (or (at call "request" "message" "id") 0)
                                              "result" result))))))

(defun answer-calls (session)
  "Answer pending MCP tools/call requests whose results are ready."
  (let ((pairs '()))
    (with-session (session)
      (loop for (id . call) in (session-calls session)
            for result = (assoc id (session-results session) :test #'equal)
            when result
              do (push (cons call (cdr result)) pairs)
                 (setf (session-results session) (remove result (session-results session)))
              and collect id into answered
            finally (setf (session-calls session)
                          (remove-if (lambda (call) (member (car call) answered :test #'equal))
                                     (session-calls session)))))
    (dolist (pair (nreverse pairs))
      (send-mcp-response session (car pair) (cdr pair)))))

(defun runtime-context-text (session context)
  "Advance SESSION's runtime-context state for CONTEXT and return rendered text or NIL."
  (with-session (session)
    (multiple-value-bind (text next-state)
        (plan-runtime-context (session-context-state session) context)
      (setf (session-context-state session) next-state)
      text)))

(defun change-effort (session effort)
  "Change the effort of a running process between top-level user turns."
  (let ((needed-p (with-session (session)
                    (not (equal effort (session-effort session))))))
    (when needed-p
      (send session
            (json-object "type" "control_request"
                         "request_id" "apply_flag_settings"
                         "request" (json-object "subtype" "apply_flag_settings"
                                                "settings" (json-object "effortLevel" effort)))
            :timeout *startup-timeout-seconds*)
      (with-session (session)
        (setf (session-effort session) effort)))))

(defun deliver-plan (session plan)
  "Execute a precomputed DELIVERY-PLAN on an already-claimed warm SESSION."
  (ecase (delivery-plan-method plan)
    (:mcp
     (with-session (session)
       (dolist (pair (delivery-plan-mcp-results plan))
         (push pair (session-results session))))
     (answer-calls session))
    (:message
     (when (delivery-plan-user-blocks plan)
       (send-message session "user" (delivery-plan-user-blocks plan))))))


;;;; -- Reply streaming coordination --

(defun prepare-reply (session turn)
  "Allocate pipe and REPLY state for TURN outside SESSION-LOCK so failures or
interrupts before claiming never mutate SESSION. Returns (VALUES STREAM REPLY)."
  (sb-sys:without-interrupts
    (multiple-value-bind (reader writer) (make-pipe)
      (let ((ok-p nil))
        (unwind-protect
             (let* ((stream (make-instance 'reply-stream
                                           :inner     reader
                                           :on-cancel (lambda () (cancel-if-active session writer))))
                    (reply  (make-reply :writer              writer
                                        :stream              stream
                                        :tool-choice         (turn-tool-choice turn)
                                        :historical-tool-ids (turn-historical-tool-ids turn))))
               (setf ok-p t)
               (values stream reply))
          (unless ok-p
            (ignore-errors (close reader :abort t))
            (ignore-errors (close writer :abort t))))))))

(defun install-reply (session turn reply)
  "Commit a prepared REPLY onto SESSION. Caller must hold SESSION-LOCK."
  (let ((digests (turn-digests turn)))
    (setf (session-digest session)       (aref digests (1- (length digests)))
          (session-reply-key session)    nil
          (session-message-id session)   nil
          (session-api-error session)    nil
          (session-active-reply session) reply)))

(defun finish-reply (session)
  "Validate, persist, emit terminal SSE events, and transition SESSION to :idle."
  (let (reply writer key id message-id conversation idle-seconds context-state
        effort cache-dir on-idle)
    (with-session (session)
      (setf reply (session-active-reply session))
      (unless reply
        (return-from finish-reply nil))
      (validate-reply-completion reply)
      (setf writer        (reply-writer reply)
            key           (reply-key (session-digest session) (reply-spoken-blocks reply))
            id            (session-id session)
            message-id    (session-message-id session)
            conversation  (session-conversation session)
            idle-seconds  (session-idle-seconds session)
            context-state (session-context-state session)
            effort        (session-effort session)
            cache-dir     (session-cache-dir session)
            on-idle       (session-on-idle session)
            ;; Mark :finishing while active-reply stays non-nil so eviction cannot
            ;; abort terminal delivery before message_delta and message_stop.
            (session-finishing-p session) t))
    (let ((cancel-p (session-cancelled-fn session))
          (done-p   nil))
      (unwind-protect
           (progn
             (when (and id message-id)
               (save-reply conversation key id message-id
                           :context-state context-state
                           :effort effort
                           :cache-dir cache-dir))
             (reply-merge-output-tokens reply)
             (reply-publish-continuation-usage reply)
             (emit writer (reply-final-delta reply) :cancel-p cancel-p)
             (emit writer (json-object "type" "message_stop") :cancel-p cancel-p)
             (setf done-p t))
        (ignore-errors (close writer :abort (not done-p)))
        (sb-thread:with-mutex ((session-finish-lock session))
          (with-session (session)
            (when (and done-p (session-alive-p session))
              (setf (session-reply-key session)     key
                    (session-last-tool-ids session) (reply-tool-ids reply)
                    (session-used-at session)       (get-internal-real-time))
              (when (and (session-timer session) (plusp idle-seconds))
                (sb-ext:schedule-timer (session-timer session) idle-seconds)))
            (setf (session-active-reply session) nil
                  (session-finishing-p session)  nil))
          (sb-thread:condition-broadcast (session-finish-cv session)))))
    (cond
      ((zerop idle-seconds) (close-session session))
      (on-idle              (funcall on-idle)))))

(defun relay (session event)
  "Relay one Anthropic stream EVENT. State updates run under SESSION-LOCK;
pipe writes run OUTSIDE SESSION-LOCK so output backpressure never freezes pool
management or cancellation."
  (let ((emit-writer nil)
        (finish-p nil))
    (handler-bind
        ((reply-failure
           (lambda (failure)
             (when (failure-divergent-p failure)
               (kill-divergent-session session)))))
      (with-session (session)
        (let ((reply (session-active-reply session)))
          (cond
            ((null reply)
             (when (equal (at event "type") "message_start")
               (error "Claude Code went on without Autolith's tool results.")))
            (t
             (case (reply-apply-stream-event reply event)
               (:emit-start (setf emit-writer (reply-writer reply)))
               (:block
                (reply-apply-block-event reply (session-registry session) event)
                (setf emit-writer (reply-writer reply)))
               (:finish (setf finish-p t))))))))
    (when emit-writer
      (emit emit-writer event :cancel-p (session-cancelled-fn session)))
    (when finish-p
      (finish-reply session))))


;;;; -- Reading from the CLI --

(defun diagnostic-text (session)
  (let ((lines (with-session (session) (copy-list (session-diagnostics session)))))
    (when lines
      (format nil "~{~A~^~%~}" (nreverse lines)))))

(defun failure-for (session &optional result)
  (let* ((limit     (with-session (session) (session-rate-limit session)))
         (api-error (with-session (session) (session-api-error session)))
         (reset     (at limit "resetsAt"))
         (text      (or (at result "result") (diagnostic-text session)
                        "Claude Code stopped without a reply."))
         (code      (or (at result "api_error_type") api-error "api_error")))
    (cond
      ((equal (at limit "status") "rejected")
       (make-condition 'reply-failure
                       :code "plan_limit_reached"
                       :text (format nil "Your Claude plan's limit is reached~@[ until ~A~]. ~A"
                                     (and (realp reset) (clock-text (universal-time reset)))
                                     text)))
      ((member code '("authentication_error" "authentication_failed") :test #'equal)
       (make-condition 'reply-failure
                       :code "authentication_error"
                       :text (format nil "Claude Code cannot use its login (~A). Sign in with ~
                                     `claude auth login`." text)))
      (t (make-condition 'reply-failure :code code :text text)))))

(defun next-line (session)
  "Return the CLI's next message, or NIL when it has exited."
  (let ((output (sb-ext:process-output (with-session (session) (session-process session)))))
    (loop for line = (read-line output nil)
          while line
          do (let ((message (ignore-errors (json-decode line))))
               (when (hash-table-p message)
                 (return message))))))

(defun handle-control-request (session line)
  (let* ((message (at line "request" "message"))
         (method  (at message "method")))
    (cond
      ((equal method "tools/call")
       (with-session (session)
         (push (cons (at message "params" "_meta" "claudecode/toolUseId") line)
               (session-calls session)))
       (answer-calls session))
      ((equal method "initialize")
       (send-mcp-response session line
                          (json-object "protocolVersion" (at message "params" "protocolVersion")
                                       "capabilities" (json-object "tools" (json-object))
                                       "serverInfo" (json-object "name" "autolith"
                                                                 "version" "1"))))
      ((equal method "tools/list")
       (send-mcp-response session line (json-object "tools" (session-tools session))))
      (t (send-mcp-response session line (json-object))))))

(defun handle-line (session line)
  (let ((type (at line "type")))
    (cond
      ((equal type "control_request")
       (handle-control-request session line))
      ((equal type "stream_event")
       (relay session (at line "event")))
      ((and (equal type "control_response") (equal (at line "response" "subtype") "error"))
       (error "Claude Code refused a request: ~A" (at line "response" "error")))
      ((equal type "rate_limit_event")
       (let ((info (at line "rate_limit_info")))
         (when (hash-table-p info)
           (with-session (session)
             (setf (session-rate-limit session) info))
           (record-rate-limit (session-account session) info))))
      ((equal type "result")
       (let ((reply (with-session (session) (session-active-reply session))))
         (when reply
           (if (and (eq (reply-phase reply) :held)
                    (not (eq t (at line "is_error"))))
               (finish-reply session)
               (error (failure-for session line))))))
      (t
       (let ((writer nil))
         (with-session (session)
           (when (equal type "assistant")
             (setf (session-message-id session) (at line "uuid"))
             (when (stringp (at line "error"))
               (setf (session-api-error session) (at line "error"))))
           (let ((reply (session-active-reply session)))
             (when reply
               (setf writer (reply-writer reply)))))
         ;; Autolith gives up on a stream without data for five minutes. Empty data
         ;; keeps it open while the CLI thinks or retries.
         (when writer
           (emit-keepalive writer :cancel-p (session-cancelled-fn session))))))))


;;;; -- Process startup, history replay & main loop --

(defun launch (session &optional point)
  "Start SESSION's process outside SESSION-LOCK, after the reply at POINT if
given. A resumed session is a copy, so the points in the original stay valid."
  (let (spawner session-id)
    (with-session (session)
      (unless (session-alive-p session)
        (error "Autolith closed this Claude Code session."))
      (when (session-id session)
        (setf (session-id session) (make-uuid)))
      (setf spawner    (session-spawner session)
            session-id (session-id session)))
    (let ((arguments   (append (if session-id
                                   (list "--session-id" session-id)
                                   '("--no-session-persistence"))
                               (when point
                                 (list "--resume" (point-session-id point)
                                       "--resume-session-at" (point-message-id point)
                                       "--fork-session"))))
          (process     nil)
          (installed-p nil))
      (unwind-protect
           (sb-sys:without-interrupts
             (setf process (funcall spawner arguments))
             (with-session (session)
               (when (session-alive-p session)
                 (setf (session-process session) process
                       installed-p t))))
        (unless installed-p
          (close-session-process session process)))
      (unless installed-p
        (error "Autolith closed this Claude Code session."))
      (sb-thread:make-thread
       (lambda ()
         (loop for line = (ignore-errors (read-line (sb-ext:process-error process) nil))
               while line
               for trimmed = (string-trim '(#\Space #\Tab #\Return #\Newline) line)
               when (plusp (length trimmed))
                 do (with-session (session)
                      (when (eq process (session-process session))
                        (let ((lines (cons trimmed (session-diagnostics session))))
                          (setf (session-diagnostics session)
                                (if (> (length lines) *maximum-diagnostic-lines*)
                                    (subseq lines 0 *maximum-diagnostic-lines*)
                                    lines)))))))
       :name "claude-code stderr"))))

(defun initialize (session system)
  (send session
        (json-object "type" "control_request"
                     "request_id" "initialize"
                     "request" (json-object "subtype" "initialize"
                                            "hooks" (json-object)
                                            "sdkMcpServers" (vector *server*)
                                            "systemPrompt" system))
        :timeout *startup-timeout-seconds*))

(defun wait-initialized (session)
  "Wait up to *STARTUP-TIMEOUT-SECONDS* for the CLI's initialize response.
Return (VALUES OK-P ERROR-MESSAGE)."
  (handler-case
      (sb-sys:with-deadline (:seconds *startup-timeout-seconds*)
        (loop for line = (next-line session)
              while line
              do (cond
                   ((equal (at line "type") "result")
                    (return (values nil (or (at line "result") "Claude Code stopped during startup."))))
                   ((equal (at line "response" "request_id") "initialize")
                    (if (equal (at line "response" "subtype") "success")
                        (return (values t nil))
                        (return (values nil (or (at line "response" "error")
                                                "Claude Code refused initialization.")))))
                   (t (handle-line session line)))
              finally (return (values nil (or (diagnostic-text session)
                                              "Claude Code exited during startup.")))))
    (sb-sys:deadline-timeout ()
      (values nil (format nil "Claude Code did not initialize within ~D seconds."
                          *startup-timeout-seconds*)))))

(defun replay (session messages)
  "Give the CLI earlier MESSAGES without asking for a reply. Both writing and
waiting for each acknowledgement are bounded by *REPLAY-TIMEOUT-SECONDS*."
  (let ((count 0)
        (rmap  (tool-registry-replay (session-registry session))))
    (loop for message across messages
          for role = (at message "role")
          for blocks = (spoken-blocks message :forward-map rmap :translate-tools-p t)
          when blocks
            do (when (equal role "assistant")
                 (dolist (block blocks)
                   (when (equal (at block "type") "tool_use")
                     (let ((bad-int (find-unsafe-js-integer (at block "input"))))
                       (when bad-int
                         (error 'reply-failure
                                :code "invalid_tool_use"
                                :text (format nil "Historical tool call ~A contains integer ~D outside JavaScript safe range."
                                              (at block "name") bad-int)))))))
               (incf count)
               (handler-case
                   (progn
                     (send-message session role blocks
                                   :query-p nil
                                   :timeout *replay-timeout-seconds*)
                     (when (equal role "user")
                       (sb-sys:with-deadline (:seconds *replay-timeout-seconds*)
                         (loop for line = (or (next-line session) (error (failure-for session)))
                               do (if (equal (at line "type") "result")
                                      (progn
                                        (when (eq t (at line "is_error"))
                                          (error (failure-for session line)))
                                        (return))
                                      (handle-line session line))))))
                 (write-timeout ()
                   (error 'reply-failure
                          :code "timeout_error"
                          :text (format nil "Timed out writing replayed history to Claude Code after ~D seconds."
                                        *replay-timeout-seconds*)))
                 (sb-sys:deadline-timeout ()
                   (error 'reply-failure
                          :code "timeout_error"
                          :text (format nil "Claude Code did not acknowledge replayed history within ~D seconds."
                                        *replay-timeout-seconds*)))))
    (with-session (session)
      (setf (session-replayed-count session) count))))

(defun give-history (session turn point)
  (multiple-value-bind (ok-p err)
      (handler-case
          (progn
            (initialize session (turn-system turn))
            (wait-initialized session))
        (write-timeout (c)
          (values nil (princ-to-string c))))
    (cond
      ((null point)
       (unless ok-p
         (error 'reply-failure :code "api_error" :text err))
       (with-session (session)
         (setf (session-context-state session) nil))
       (replay session (turn-messages turn)))
      ((and ok-p
            (handler-case (progn (replay session (point-messages point)) t)
              (error () nil)))
       (with-session (session)
         (setf (session-origin session) :resume
               ;; Reuse the saved context digest only when resuming directly at the
               ;; immediately preceding reply (zero replayed messages in between).
               (session-context-state session)
               (if (zerop (length (point-messages point)))
                   (point-context-state point)
                   (when (point-context-state point) :active)))))
      (t
       (let ((old-process nil))
         (with-session (session)
           (setf old-process (session-process session)
                 (session-diagnostics session) '()
                 (session-origin session) :resume-fallback))
         (close-session-process session old-process))
       (launch session)
       (give-history session turn nil)))))

(defun end-session (session)
  "Idempotently mark SESSION dead, unregister it from the pool, close any
active reply writer, and reap/close its subprocess."
  (let (timer process reply on-exit)
    (sb-thread:with-mutex ((session-finish-lock session))
      (with-session (session)
        (setf (session-alive-p session)     nil
              (session-finishing-p session) nil
              timer   (shiftf (session-timer session) nil)
              process (shiftf (session-process session) nil)
              reply   (shiftf (session-active-reply session) nil)
              on-exit (session-on-exit session)))
      (sb-thread:condition-broadcast (session-finish-cv session)))
    (when timer
      (sb-ext:unschedule-timer timer))
    (when (and reply (reply-writer reply))
      (ignore-errors (close (reply-writer reply) :abort t)))
    (when on-exit
      (funcall on-exit session))
    (close-session-process session process)))

(defun run-session (session turn point)
  "Serve SESSION's process until it exits. This is the session's own thread."
  (flet ((fail (code text)
           (let ((reply (with-session (session)
                          (setf (session-alive-p session) nil)
                          (shiftf (session-active-reply session) nil))))
             (when reply
               (reply-publish-continuation-usage reply)
               (let ((writer (reply-writer reply)))
                 (when writer
                   (ignore-errors
                    (emit writer (json-object "type" "error"
                                              "error" (json-object "type" code "message" text))
                          :timeout 5))
                   (ignore-errors (close writer :abort t))))))))
    (unwind-protect
         (handler-case
             (progn
               (give-history session turn point)
               (let* ((ctx-text (runtime-context-text session (turn-context turn)))
                      (blocks   (append (turn-blocks turn)
                                        (when ctx-text
                                          (list (json-object "type" "text" "text" ctx-text))))))
                 (send-message session "user" blocks :timeout *replay-timeout-seconds*))
               (loop for line = (next-line session)
                     while line do (handle-line session line))
               (when (with-session (session) (session-active-reply session))
                 (error (failure-for session))))
           (reply-failure (failure)
             (fail (failure-code failure) (failure-text failure)))
           (write-timeout (condition)
             (fail "timeout_error" (princ-to-string condition)))
           (error (condition)
             (fail "api_error" (princ-to-string condition))))
      (end-session session))))
