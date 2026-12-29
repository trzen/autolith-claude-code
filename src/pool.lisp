(in-package #:autolith-claude-code)

;;;; Global session pool: registration, warm session selection, idle eviction,
;;;; status reporting, and the OPEN-REPLY entry point.

(defparameter *maximum-idle-processes* 8
  "Processes kept waiting for a next request, at about 150 MB each.")

(defvar *sessions* '())
(defvar *sessions-lock* (sb-thread:make-mutex :name "claude-code sessions"))
(defvar *eviction-lock* (sb-thread:make-mutex :name "claude-code eviction"))

(defun register-session (session)
  (sb-thread:with-mutex (*sessions-lock*)
    (push session *sessions*)))

(defun unregister-session (session)
  (sb-thread:with-mutex (*sessions-lock*)
    (setf *sessions* (remove session *sessions*))))

(defun close-all-sessions ()
  (mapc #'close-session (sb-thread:with-mutex (*sessions-lock*) (copy-list *sessions*))))

(defun trim-idle-sessions (&key conversation (limit *maximum-idle-processes*))
  "Close idle sessions for CONVERSATION (when given) and any excess beyond LIMIT."
  (let ((processes '()))
    (sb-thread:with-mutex (*eviction-lock*)
      (let* ((snapshot (sb-thread:with-mutex (*sessions-lock*) (copy-list *sessions*)))
             (idle (loop for session in snapshot
                         for info = (with-session (session)
                                      (when (session-idle-p session)
                                        (cons session (session-used-at session))))
                         when info collect info)))
        (setf idle (sort idle #'> :key #'cdr))
        (let ((kept 0))
          (dolist (entry idle)
            (let ((session (car entry)))
              (cond
                ((or (and conversation (equal (session-conversation session) conversation))
                     (>= kept limit))
                 (with-session (session)
                   (when (session-idle-p session)
                     (setf (session-alive-p session) nil)
                     (when (session-process session)
                       (push (session-process session) processes)))))
                (t
                 (incf kept))))))))
    (dolist (process processes)
      (terminate-process-async process))))

(defun make-room (conversation)
  "Close idle processes that CONVERSATION left behind, and the oldest others."
  (trim-idle-sessions :conversation conversation
                      :limit (max 0 (1- *maximum-idle-processes*))))

(defun session-status ()
  "Return a list of plists describing active and idle Claude Code CLI sessions."
  (let ((now (get-internal-real-time)))
    (loop for session in (sb-thread:with-mutex (*sessions-lock*) (copy-list *sessions*))
          collect (with-session (session)
                    (let ((proc      (session-process session))
                          (busy      (not (null (session-active-reply session))))
                          (finishing (session-finishing-p session))
                          (used      (session-used-at session)))
                      (list :conversation (session-conversation session)
                            :account      (session-account session)
                            :model        (session-model session)
                            :effort       (session-effort session)
                            :state        (cond ((not (session-alive-p session)) :closing)
                                                (finishing :finishing)
                                                (busy :busy)
                                                (t :idle))
                            :origin       (session-origin session)
                            :replayed     (session-replayed-count session)
                            :idle-seconds (if (or busy finishing (zerop used))
                                              0
                                              (floor (- now used) internal-time-units-per-second))
                            :pid          (and proc (sb-ext:process-pid proc))))))))


;;;; -- Session startup & warm claiming --

(defun model-arguments (model effort)
  (append (list "--model" model
                "--include-partial-messages" "--tools" "" "--strict-mcp-config" "--disable-slash-commands"
                "--permission-mode" "dontAsk"
                "--allowed-tools" (format nil "mcp__~A" *server*)
                "--mcp-config"
                (json-encode (json-object
                              "mcpServers"
                              (json-object *server* (json-object "type" "sdk"
                                                                 "name" *server*)))))
          (when effort (list "--effort" effort))))

(defun model-environment (model short-lived-p login)
  (cli-environment
   :login login
   :entries
   (append
    ;; Models with adaptive thinking leave out the thinking text unless asked.
    (when (adaptive-thinking-p model)
      (list (format nil "CLAUDE_CODE_EXTRA_BODY=~A"
                    (json-encode
                     (json-object "thinking" (json-object "type" "adaptive"
                                                          "display" "summarized"))))))
    ;; A cache write for five minutes costs less than one for an hour.
    (when short-lived-p
      (list "CLAUDE_CODE_PROMPT_CACHE_TTL=5m")))))

(defun start-session (turn &key login conversation directory effort
                                short-lived-p one-shot-p)
  (let ((ephemeral-p (or short-lived-p one-shot-p)))
    (unless one-shot-p
      (make-room conversation))
    (let* ((model      (turn-model turn))
           (account    (login-context-account login))
           (cache-dir  *cache-directory*)
           (raw-point  (unless ephemeral-p
                         (find-point turn conversation :cache-dir cache-dir)))
           ;; Claude Code ignores effort changes during an ongoing tool chain
           ;; (both on warm MCP continuation and --resume); force fresh replay
           ;; when effort differs on a tool_result turn so the new effort takes
           ;; effect immediately.
           (point      (when (and raw-point
                                  (or (not (turn-tool-result-p turn))
                                      (equal effort (point-effort raw-point))))
                         raw-point))
           (idle       (cond (one-shot-p 0)
                             (short-lived-p 300)
                             (t 3600)))
           (executable *claude-executable*)
           (env        (model-environment model ephemeral-p login))
           (session    (make-session
                        :conversation conversation
                        :account      account
                        :model        model
                        :cache-dir    cache-dir
                        :origin       (cond (one-shot-p :one-shot)
                                            (point :resume)
                                            (t :fresh))
                        :id           (unless ephemeral-p (make-uuid))
                        :tools        (turn-tools turn)
                        :registry     (turn-registry turn)
                        :effort       effort
                        :idle-seconds idle
                        :on-idle      (lambda ()
                                        (trim-idle-sessions :limit *maximum-idle-processes*))
                        :on-exit      #'unregister-session
                        :spawner      (lambda (arguments)
                                        (let ((*claude-executable* executable))
                                          (spawn (append (model-arguments model effort) arguments)
                                                 :directory directory
                                                 :environment env)))))
           (reader              nil)
           (writer              nil)
           (owner-transferred-p nil))
      (unwind-protect
           (progn
             (sb-sys:without-interrupts
               (multiple-value-bind (stream reply) (prepare-reply session turn)
                 (setf reader stream
                       writer (reply-writer reply))
                 (with-session (session)
                   (install-reply session turn reply))))
             (when (plusp idle)
               (setf (session-timer session)
                     (sb-ext:make-timer (lambda () (close-if-idle session)) :thread t)))
             (launch session point)
             (register-session session)
             (sb-sys:without-interrupts
               (sb-thread:make-thread (lambda () (run-session session turn point))
                                      :name (format nil "claude-code ~A" conversation))
               (setf owner-transferred-p t))
             reader)
        (unless owner-transferred-p
          (end-session session)
          (when writer (ignore-errors (close writer :abort t)))
          (when reader (ignore-errors (close reader :abort t))))))))

(defun wait-if-finishing (session &key (timeout-seconds 2))
  "Wait up to TIMEOUT-SECONDS when SESSION is finishing terminal SSE delivery."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout-seconds internal-time-units-per-second)))))
    (sb-thread:with-mutex ((session-finish-lock session))
      (loop while (with-session (session)
                    (and (session-alive-p session)
                         (session-finishing-p session)))
            for remaining = (/ (- deadline (get-internal-real-time))
                               (float internal-time-units-per-second 1.0d0))
            while (plusp remaining)
            do (unless (sb-thread:condition-wait (session-finish-cv session)
                                                 (session-finish-lock session)
                                                 :timeout remaining)
                 ;; SBCL's condition-wait returns NIL without reacquiring the mutex.
                 (return-from wait-if-finishing nil))))))

(defun session-effort-compatible-p (session turn effort)
  "True when SESSION can handle TURN with requested EFFORT.
Claude Code applies effortLevel changes on top-level user turns, not during
an ongoing MCP tool chain."
  (and (or effort (null (session-effort session)))
       (or (not (turn-tool-result-p turn))
           (equal effort (session-effort session)))))

(defun claim-session (turn account conversation effort)
  "Find a warm session on ACCOUNT that TURN continues, build its DELIVERY-PLAN
and reply pipe outside SESSION-LOCK, atomically commit the claim under
SESSION-LOCK, then unschedule its idle timer outside SESSION-LOCK."
  (dolist (session (sb-thread:with-mutex (*sessions-lock*) (copy-list *sessions*)))
    (when (and (equal (session-conversation session) conversation)
               (equal (session-account session) account))
      (wait-if-finishing session)
      ;; Phase 1: fast eligibility check and context snapshot under lock.
      (multiple-value-bind (eligible-p prior-ctx-state)
          (with-session (session)
            (when (and (session-idle-p session)
                       (session-effort-compatible-p session turn effort)
                       (continues-p session turn))
              (values t (session-context-state session))))
        ;; Phase 2: build delivery plan & reply pipe outside lock.
        (when eligible-p
          (let ((plan (plan-warm-delivery turn prior-ctx-state)))
            (when plan
              (let ((stream       nil)
                    (reply        nil)
                    (claimed-p    nil)
                    (handed-off-p nil)
                    (timer        nil))
                (unwind-protect
                     (progn
                       (sb-sys:without-interrupts
                         (multiple-value-setq (stream reply) (prepare-reply session turn)))
                       ;; Phase 3: re-verify and atomically commit all claim state together.
                       (with-session (session)
                         (when (and (session-idle-p session)
                                    (session-effort-compatible-p session turn effort)
                                    (continues-p session turn)
                                    (equal prior-ctx-state (session-context-state session)))
                           (install-reply session turn reply)
                           (setf (session-origin session)        :continue
                                 (session-context-state session) (delivery-plan-next-context-state plan)
                                 timer                           (session-timer session)
                                 claimed-p                       t)))
                       (when claimed-p
                         ;; Unschedule outside SESSION-LOCK so an already-firing
                         ;; close-if-idle callback can acquire SESSION-LOCK, see the
                         ;; claimed session, and return without deadlocking.
                         (when timer
                           (sb-ext:unschedule-timer timer))
                         (setf handed-off-p t)
                         (return (values session stream plan))))
                  (unless handed-off-p
                    (when claimed-p
                      (close-session session))
                    (when stream
                      (ignore-errors (close stream :abort t)))
                    (when (and reply (reply-writer reply))
                      (ignore-errors (close (reply-writer reply) :abort t)))))))))))))

(defun open-reply (request &key conversation directory effort short-lived-p one-shot-p
                                (context-count 0))
  "Send an Anthropic Messages REQUEST through the CLI and return the reply as a
server-sent event stream. The last CONTEXT-COUNT blocks are for this request only."
  (let* ((login   (capture-login-context))
         (account (login-context-account login)))
    (check-extra-usage account)
    (let ((turn (parse-turn request context-count directory
                            :account    account
                            :one-shot-p one-shot-p)))
      (multiple-value-bind (session reader plan)
          (unless one-shot-p
            (claim-session turn account conversation effort))
        (if session
            (let ((sent-p nil))
              ;; An interrupt halfway leaves a broken line on the CLI's stdin.
              (unwind-protect (progn (change-effort session effort)
                                     (deliver-plan session plan)
                                     (setf sent-p t)
                                     reader)
                (unless sent-p
                  (close-session session)
                  (ignore-errors (close reader :abort t)))))
            (start-session turn
                           :login         login
                           :conversation  conversation
                           :directory     directory
                           :effort        effort
                           :short-lived-p short-lived-p
                           :one-shot-p    one-shot-p))))))
