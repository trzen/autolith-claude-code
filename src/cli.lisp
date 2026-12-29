(in-package #:autolith-claude-code)

(defvar *claude-executable*
  (or (uiop:getenv "AUTOLITH_CLAUDE_EXECUTABLE") "claude")
  "The Claude Code CLI, as a path or a name on PATH.")

(defvar *extra-environment* '()
  "Optional extra NAME=VALUE entries appended for test harnesses; empty in normal use.")

(defparameter *environment*
  '("CLAUDE_CODE_ENTRYPOINT=autolith"
    ;; Autolith owns instructions, memory, context and compaction.
    "CLAUDE_CODE_DISABLE_CLAUDE_MDS=1" "CLAUDE_CODE_DISABLE_AUTO_MEMORY=1"
    "CLAUDE_CODE_DISABLE_ATTACHMENTS=1" "CLAUDE_CODE_DISABLE_FILE_MENTIONS=1"
    "CLAUDE_CODE_TOTAL_TOKENS_REMINDER=off" "DISABLE_AUTO_COMPACT=1" "DISABLE_COMPACT=1"
    ;; `--tools ""` does not cover the artifact tool.
    "CLAUDE_CODE_DISABLE_ARTIFACT=1" "ENABLE_TOOL_SEARCH=false"
    ;; A call can wait hours for approval, and Autolith limits results itself.
    "MCP_TOOL_TIMEOUT=86400000" "MAX_MCP_OUTPUT_TOKENS=1000000"
    ;; Fine-grained streaming skips the API's JSON check, so long edits can
    ;; arrive as invalid arguments.
    "CLAUDE_CODE_ENABLE_FINE_GRAINED_TOOL_STREAMING=0"
    "CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1" "DISABLE_AUTOUPDATER=1"))

(defun at (object &rest keys)
  "Follow KEYS into nested JSON OBJECT, or return NIL."
  (reduce (lambda (value key) (and (hash-table-p value) (gethash key value)))
          keys :initial-value object))

(defun digest (value)
  "Return the lowercase hex SHA-256 of canonical JSON encoding of VALUE."
  (ironclad:byte-array-to-hex-string
   (ironclad:digest-sequence
    :sha256 (sb-ext:string-to-octets (argo:json-encode-sorted value)
                                     :external-format :utf-8))))

(defun random-hex (&optional (byte-count 16))
  (ironclad:byte-array-to-hex-string (ironclad:random-data byte-count)))

(defstruct login-context
  "Immutable snapshot of Claude login environment captured once at request entry."
  account config-dir oauth-token)

(defun capture-login-context ()
  "Snapshot CLAUDE_CONFIG_DIR and CLAUDE_CODE_OAUTH_TOKEN once and derive the
account key from those exact captured values."
  (let* ((raw-dir   (uiop:getenv "CLAUDE_CONFIG_DIR"))
         (dir       (when (and (stringp raw-dir) (plusp (length raw-dir)))
                      (uiop:native-namestring (uiop:ensure-directory-pathname raw-dir))))
         (raw-tok   (uiop:getenv "CLAUDE_CODE_OAUTH_TOKEN"))
         (token     (when (and (stringp raw-tok) (plusp (length raw-tok))) raw-tok))
         (account   (format nil "~A|~A"
                            (or dir "default")
                            (if token (subseq (digest token) 0 16) "config"))))
    (make-login-context :account account :config-dir dir :oauth-token token)))

(defun inherited-p (entry)
  "False for variables that would switch the CLI to API billing or another
backend, make it think it runs inside another Claude Code, or conflict with
a captured login-context."
  (notany (lambda (prefix) (uiop:string-prefix-p prefix entry))
          '("ANTHROPIC_" "CLAUDECODE" "CLAUDE_CODE_" "CLAUDE_CONFIG_DIR=")))

(defun login-environment-entries (login)
  "Return NAME=VALUE entries reproducing LOGIN's exact account selection."
  (append (when (login-context-config-dir login)
            (list (format nil "CLAUDE_CONFIG_DIR=~A" (login-context-config-dir login))))
          (when (login-context-oauth-token login)
            (list (format nil "CLAUDE_CODE_OAUTH_TOKEN=~A" (login-context-oauth-token login))))))

(defun cli-environment (&key entries (login (capture-login-context)))
  (append *extra-environment*
          entries
          (login-environment-entries login)
          *environment*
          (remove-if-not #'inherited-p (sb-ext:posix-environ))))

(defun executable-available-p (&optional (program *claude-executable*))
  "Return true when PROGRAM exists on disk or on PATH."
  (when (and (stringp program) (plusp (length program)))
    (if (find #\/ program)
        (and (ignore-errors (probe-file program)) t)
        (let ((path (uiop:getenv "PATH")))
          (and path
               (loop for directory in (uiop:split-string path :separator '(#\:))
                     thereis (and (plusp (length directory))
                                  (ignore-errors
                                    (probe-file
                                     (merge-pathnames
                                      program
                                      (uiop:ensure-directory-pathname directory))))
                                  t)))))))

(defun set-fd-nonblocking (fd)
  "Put POSIX file descriptor FD into O_NONBLOCK mode."
  (let ((flags (sb-posix:fcntl fd sb-posix:f-getfl)))
    (sb-posix:fcntl fd sb-posix:f-setfl (logior flags sb-posix:o-nonblock))
    fd))

(defun set-nonblocking (stream)
  "Put STREAM's underlying POSIX file descriptor into O_NONBLOCK mode."
  (set-fd-nonblocking (sb-sys:fd-stream-fd stream))
  stream)

(defun spawn (arguments &key (directory (user-homedir-pathname))
                             (environment (cli-environment)))
  (sb-sys:without-interrupts
    (let ((process (sb-ext:run-program *claude-executable*
                                       (list* "-p" "--input-format" "stream-json"
                                              "--output-format" "stream-json" "--verbose"
                                              "--setting-sources=" arguments)
                                       :search t :wait nil
                                       :input :stream :output :stream :error :stream
                                       :external-format '(:utf-8 :replacement #\?)
                                       :directory (uiop:native-namestring directory)
                                       :environment environment))
          (ready-p nil))
      (unwind-protect
           (progn
             (ignore-errors (set-nonblocking (sb-ext:process-input process)))
             (setf ready-p t)
             process)
        (unless ready-p
          (terminate-process process))))))

(defun wait-for-exit-or-kill (process &key (grace-seconds 2) (poll-seconds 0.02))
  "Wait up to GRACE-SECONDS for PROCESS to exit, then escalate to SIGKILL."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* grace-seconds internal-time-units-per-second)))))
    (loop while (and (sb-ext:process-alive-p process)
                     (< (get-internal-real-time) deadline))
          do (sleep poll-seconds)))
  (when (sb-ext:process-alive-p process)
    (ignore-errors (sb-ext:process-kill process 9))))

(defun stop-process-wait (process &key (grace-seconds 2))
  "Stop PROCESS with SIGTERM (without closing stdin first, so Claude Code does
not synthesize an interrupted tool result on EOF), escalate to SIGKILL after
GRACE-SECONDS, and wait for exit. Does NOT close descriptors."
  (when process
    (ignore-errors (sb-ext:process-kill process 15))
    (wait-for-exit-or-kill process :grace-seconds grace-seconds :poll-seconds 0.02)
    (ignore-errors (sb-ext:process-wait process))))

(defun kill-process-now (process)
  "Immediately send SIGKILL to PROCESS without closing stdin. Used when a
divergent CLI must be stopped before it can issue an autonomous retry request."
  (when process
    (ignore-errors (sb-ext:process-kill process 9))))

(defun terminate-process (process &key (grace-seconds 2))
  "Stop PROCESS, wait for exit, then close its descriptors."
  (when process
    (stop-process-wait process :grace-seconds grace-seconds)
    (ignore-errors (sb-ext:process-close process))))

(defun terminate-process-async (process &key (grace-seconds 2))
  "Send SIGTERM immediately (without closing stdin) and escalate to SIGKILL in
the background if PROCESS ignores SIGTERM. Reaping and descriptor closure remain
exclusively with the process's owning thread."
  (when process
    (ignore-errors (sb-ext:process-kill process 15))
    (when (sb-ext:process-alive-p process)
      (sb-thread:make-thread
       (lambda ()
         (wait-for-exit-or-kill process :grace-seconds grace-seconds :poll-seconds 0.05))
       :name "claude-code reaper"))))

(define-condition write-timeout (error)
  ((seconds :initarg :seconds :reader write-timeout-seconds))
  (:report (lambda (condition stream)
             (format stream "Timed out writing to Claude Code after ~D seconds."
                     (write-timeout-seconds condition)))))

(defun poll-fd-writable (fd timeout-ms)
  "Wait up to TIMEOUT-MS for FD to become writable or enter an error/hangup state.
Returns :READY, :ERROR (POLLERR/POLLHUP/POLLNVAL), or :TIMEOUT.
SB-SYS:WAIT-UNTIL-FD-USABLE does not wake on POLLERR, so checking error
readiness explicitly avoids spinning on a broken pipe."
  (sb-alien:with-alien ((pfd (sb-alien:struct sb-unix:pollfd)))
    (setf (sb-alien:slot pfd 'sb-unix:fd)      fd
          (sb-alien:slot pfd 'sb-unix:events)  sb-unix:pollout
          (sb-alien:slot pfd 'sb-unix:revents) 0)
    (multiple-value-bind (n errno)
        (sb-unix:unix-poll (sb-alien:addr pfd) 1 (max 0 (truncate timeout-ms)))
      (cond
        ((null n)
         (if (eql errno sb-unix:eintr) :timeout :error))
        ((zerop n) :timeout)
        (t
         (let ((revents (sb-alien:slot pfd 'sb-unix:revents)))
           (cond
             ((plusp (logand revents (logior sb-unix:pollerr
                                             sb-unix:pollhup
                                             sb-unix:pollnval)))
              :error)
             ((plusp (logand revents sb-unix:pollout))
              :ready)
             (t :timeout))))))))

(defun write-octets-bounded (stream octets &key (timeout 30) cancel-p)
  "Write all OCTETS to STREAM within TIMEOUT seconds. Duplicates the underlying
file descriptor for the duration of the write so concurrent closure of STREAM
can never redirect bytes onto a recycled descriptor. Uses explicit poll(2)
error detection so closing a paused reader exits immediately without spinning."
  (unless (open-stream-p stream)
    (error "Cannot write to closed stream."))
  (let* ((orig-fd  (sb-sys:fd-stream-fd stream))
         (dup-fd   nil)
         (total    (length octets))
         (offset   0)
         (deadline (when timeout
                     (+ (get-internal-real-time)
                        (round (* timeout internal-time-units-per-second))))))
    (unwind-protect
         (progn
           (sb-sys:without-interrupts
             (setf dup-fd (sb-posix:dup orig-fd))
             (set-fd-nonblocking dup-fd))
           (loop while (< offset total)
                 do (when (and cancel-p (funcall cancel-p))
                      (error "Write cancelled."))
                    (unless (open-stream-p stream)
                      (error "Stream was closed during write."))
                    (multiple-value-bind (written errno)
                        (sb-unix:unix-write dup-fd octets offset (- total offset))
                      (cond
                        ((and written (plusp written))
                         (incf offset written))
                        ((eql errno sb-unix:eintr)
                         nil)
                        ((or (eql errno sb-unix:eagain) (eql errno sb-unix:ewouldblock))
                         (let* ((rem-ms
                                  (if deadline
                                      (round (* 1000.0d0
                                                (/ (- deadline (get-internal-real-time))
                                                   (float internal-time-units-per-second 1.0d0))))
                                      200))
                                (slice-ms (min 100 (max 1 rem-ms))))
                           (when (and deadline (<= rem-ms 0))
                             (error 'write-timeout :seconds timeout))
                           (case (poll-fd-writable dup-fd slice-ms)
                             (:error
                              (error "Broken pipe during write."))
                             (:timeout
                              (when (and deadline (>= (get-internal-real-time) deadline))
                                (error 'write-timeout :seconds timeout))))))
                        (t
                         (error "Failed writing to stream (errno ~D)." errno))))))
      (when dup-fd
        (ignore-errors (sb-posix:close dup-fd))))))

(defun send-line (process object &key (timeout 30))
  (let* ((stdin  (sb-ext:process-input process))
         (text   (concatenate 'string (json-encode object) (string #\Newline)))
         (octets (sb-ext:string-to-octets text :external-format :utf-8)))
    (write-octets-bounded stdin octets :timeout timeout)))

(defun send-control-request (process subtype &rest fields)
  (send-line process (json-object "type" "control_request" "request_id" subtype
                                  "request" (apply #'json-object "subtype" subtype fields))))

(defun ask-cli-with-login (login subtype &optional fields)
  "Return a new CLI process's answer to one control request under LOGIN.
This uses no tokens."
  (let ((process nil))
    (unwind-protect
         (progn
           (sb-sys:without-interrupts
             (setf process
                   (spawn '()
                          ;; With this set, the CLI reports no usage and only part of
                          ;; the model list.
                          :environment (remove "CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1"
                                               (cli-environment :login login) :test #'string=))))
           (sb-sys:with-deadline (:seconds 10)
             (send-control-request process "initialize")
             (unless (equal subtype "initialize")
               (apply #'send-control-request process subtype fields))
             (loop for text = (read-line (sb-ext:process-output process) nil)
                   while text
                   for line = (ignore-errors (json-decode text))
                   when (equal (at line "response" "request_id") subtype)
                     return (when (equal (at line "response" "subtype") "success")
                              (at line "response" "response")))))
      (when process
        (terminate-process process)))))

(defun ask-cli (subtype &rest fields)
  "Return a new CLI process's answer to one control request. This uses no tokens."
  (ask-cli-with-login (capture-login-context) subtype fields))

(defun signed-in-p ()
  "Ask the CLI for its login. The answer holds account data, so it is not shown."
  (let ((status (uiop:run-program (list *claude-executable* "auth" "status" "--json")
                                  :environment (cli-environment)
                                  :output :string :ignore-error-status t)))
    (eq t (at (ignore-errors (json-decode status)) "loggedIn"))))
