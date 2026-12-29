(in-package #:autolith-claude-code)

;;;; Subscription plan limits for (status) and account-scoped overage protection.

(defvar *allow-extra-usage* nil
  "Whether to go on once Anthropic bills requests as paid extra usage.")

(defvar *usage-cache-seconds* 60
  "Seconds to cache plan rate limits before querying the CLI again.")

(defvar *extra-usage-lock*
  (sb-thread:make-mutex :name "claude-code extra usage"))

(defvar *extra-usage-windows* (make-hash-table :test 'equal)
  "Map from (ACCOUNT . LIMIT-TYPE) to universal time until which overage is billed.")

(defvar *usage-cache-lock*
  (sb-thread:make-mutex :name "claude-code usage cache"))

(defvar *usage-cache-entries* (make-hash-table :test 'equal)
  "Map from ACCOUNT to (CAPTURED-AT . SNAPSHOT) for cached rate limits.")

(defvar *usage-cache-generations* (make-hash-table :test 'equal)
  "Per-account cache generation counter to discard superseded in-flight queries.")

(defvar *usage-cache-global-generation* 0
  "Global generation bumped on :ALL invalidation.")

(defun usage-cache-generation (account)
  "Return ACCOUNT's effective cache generation. Caller must hold *USAGE-CACHE-LOCK*."
  (+ *usage-cache-global-generation*
     (gethash account *usage-cache-generations* 0)))

(defun claude-account-key ()
  "Return a stable key identifying the active Claude Code login configuration."
  (login-context-account (capture-login-context)))

(defun universal-time (unix-time)
  (+ (round unix-time) 2208988800))

(defun clock-text (time)
  (multiple-value-bind (second minute hour day month) (decode-universal-time time)
    (declare (ignore second))
    (format nil "~2,'0D:~2,'0D on ~D-~2,'0D" hour minute month day)))

(defun invalidate-usage-cache (&optional (account (claude-account-key)))
  "Expire cached plan limits for ACCOUNT (or all accounts when ACCOUNT is :ALL)
and bump generation so any older in-flight query cannot overwrite fresher state."
  (sb-thread:with-mutex (*usage-cache-lock*)
    (if (eq account :all)
        (progn
          (incf *usage-cache-global-generation*)
          (clrhash *usage-cache-entries*))
        (progn
          (incf (gethash account *usage-cache-generations* 0))
          (let ((entry (gethash account *usage-cache-entries*)))
            (when entry
              (setf (car entry) 0)))))))

(defun record-rate-limit (account info)
  "Update account- and window-scoped overage tracking from a rate_limit_event INFO."
  (when (hash-table-p info)
    (multiple-value-bind (overage present-p) (gethash "isUsingOverage" info)
      (let* ((acct       (or account (claude-account-key)))
             (limit-type (or (at info "rateLimitType") :default))
             (key        (cons acct limit-type)))
        (cond
          ((eq overage t)
           (let ((until (if (realp (at info "resetsAt"))
                            (universal-time (at info "resetsAt"))
                            (+ (get-universal-time) 300))))
             (sb-thread:with-mutex (*extra-usage-lock*)
               (setf (gethash key *extra-usage-windows*)
                     (max until (gethash key *extra-usage-windows* 0)))))
           (invalidate-usage-cache acct))
          ((and present-p (argo:json-false-p overage))
           (sb-thread:with-mutex (*extra-usage-lock*)
             (remhash key *extra-usage-windows*))))
        (when (equal (at info "status") "rejected")
          (invalidate-usage-cache acct))))))

(defun extra-usage-until (&optional (account (claude-account-key)))
  "Return the latest active overage expiry universal time for ACCOUNT, or 0."
  (let ((now (get-universal-time))
        (latest 0)
        (expired '()))
    (sb-thread:with-mutex (*extra-usage-lock*)
      (maphash (lambda (key until)
                 (cond
                   ((<= until now) (push key expired))
                   ((equal (car key) account)
                    (setf latest (max latest until)))))
               *extra-usage-windows*)
      (dolist (key expired)
        (remhash key *extra-usage-windows*)))
    latest))

(defun check-extra-usage (&optional (account (claude-account-key)))
  (unless *allow-extra-usage*
    (let ((until (extra-usage-until account)))
      (when (< (get-universal-time) until)
        (error "Your Claude plan is used up until ~A and requests are now billed as extra usage. ~
                To go on anyway: (setf autolith-claude-code:*allow-extra-usage* t)"
               (clock-text until))))))

(defun parse-utc (text)
  "Parse a time such as 2026-12-27T07:20:00+00:00, which is always in UTC."
  (destructuring-bind (year month day hour minute second)
      (loop for (start end) in '((0 4) (5 7) (8 10) (11 13) (14 16) (17 19))
            collect (parse-integer text :start start :end end))
    (encode-universal-time second minute hour day month year 0)))

(defun limit-window (limits name minutes)
  (let ((used  (at limits name "utilization"))
        (reset (at limits name "resets_at")))
    (when (realp used)
      (list :used-percent   (round used)
            :window-minutes minutes
            :resets-at      (and (stringp reset) (parse-utc reset))))))

(defun fetch-rate-limits (&optional (login (capture-login-context)))
  "Return cached or freshly queried 5-hour and 7-day plan limits for LOGIN.
LOGIN must be a LOGIN-CONTEXT captured by CAPTURE-LOGIN-CONTEXT so the cache
key and spawned CLI environment always agree."
  (check-type login login-context)
  (let* ((account (login-context-account login))
         (now     (get-universal-time)))
    (multiple-value-bind (cached stale-p query-gen)
        (sb-thread:with-mutex (*usage-cache-lock*)
          (let ((entry (gethash account *usage-cache-entries*)))
            (if (and entry (< (- now (car entry)) *usage-cache-seconds*))
                (values (cdr entry) nil 0)
                (progn
                  ;; Allocate a new generation per refresh so newer refreshes and
                  ;; invalidations always supersede older in-flight queries.
                  (incf (gethash account *usage-cache-generations* 0))
                  (values nil t (usage-cache-generation account))))))
      (unless stale-p
        (return-from fetch-rate-limits cached))
      (let* ((limits (handler-case
                         (at (ask-cli-with-login login "get_usage" '("skip_behaviors" t))
                             "rate_limits")
                       (serious-condition () nil)))
             (snapshot (when limits
                         (list :captured-at (get-universal-time)
                               :primary     (limit-window limits "five_hour" 300)
                               :secondary   (limit-window limits "seven_day" 10080)))))
        (sb-thread:with-mutex (*usage-cache-lock*)
          (cond
            ((and snapshot (= query-gen (usage-cache-generation account)))
             (setf (gethash account *usage-cache-entries*)
                   (cons (get-universal-time) snapshot))
             snapshot)
            (snapshot
             ;; Superseded by a newer refresh or invalidation; never overwrite cache.
             (let ((entry (gethash account *usage-cache-entries*)))
               (if (and entry (cdr entry) (plusp (car entry)))
                   (cdr entry)
                   snapshot)))
            (t
             (let ((entry (gethash account *usage-cache-entries*)))
               (when (and entry (cdr entry) (< (- now (car entry)) 300))
                 (cdr entry))))))))))
