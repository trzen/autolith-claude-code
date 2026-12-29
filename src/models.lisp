(in-package #:autolith-claude-code)

(defparameter *all-efforts* '("low" "medium" "high" "xhigh" "max"))
(defparameter *conservative-efforts* '("low" "medium" "high"))

(defvar *model-capabilities* (make-hash-table :test 'equal)
  "Discovered per-model capabilities keyed by undated model name.")

(defvar *model-capabilities-lock*
  (sb-thread:make-mutex :name "claude-code model capabilities"))

(defun undated (name)
  "Remove a release date such as -20251001 from the end of model NAME."
  (let ((dash (position #\- name :from-end t)))
    (if (and dash (= (- (length name) dash) 9)
             (every #'digit-char-p (subseq name (1+ dash))))
        (subseq name 0 dash)
        name)))

(defun million-context-model-p (model)
  "True for known Claude model families with a 1M context window."
  (and (stringp model)
       (some (lambda (prefix) (uiop:string-prefix-p prefix model))
             '("claude-opus-4-7" "claude-opus-4-8" "claude-opus-5"
               "claude-sonnet-5" "claude-haiku-5"
               "claude-fable-5" "claude-mythos-5"))))

(defun default-context-window (model)
  "Return the context window for MODEL before discovery; conservative 200k for unknowns."
  (if (million-context-model-p model) 1000000 200000))

(defun default-efforts (model)
  "Return known effort levels for MODEL before discovery; conservative for unknowns."
  (cond
    ((equal model "claude-haiku-4-5") nil)
    ((member model '("claude-opus-4-6" "claude-sonnet-4-6") :test #'equal)
     '("low" "medium" "high" "max"))
    ((million-context-model-p model) *all-efforts*)
    (t *conservative-efforts*)))

(defun default-adaptive-thinking-p (model)
  (or (million-context-model-p model)
      (member model '("claude-opus-4-6" "claude-sonnet-4-6") :test #'equal)))

(defun model-capabilities (model)
  (sb-thread:with-mutex (*model-capabilities-lock*)
    (gethash (undated model) *model-capabilities*)))

(defun context-window (model)
  (let* ((key  (undated model))
         (caps (model-capabilities key)))
    (or (and caps (getf caps :context-window))
        (default-context-window key))))

(defun known-efforts (model)
  "Return the effort levels supported by MODEL, or NIL when it takes none."
  (let ((key (undated model)))
    (multiple-value-bind (caps present-p)
        (sb-thread:with-mutex (*model-capabilities-lock*)
          (gethash key *model-capabilities*))
      (if present-p
          (getf caps :efforts)
          (default-efforts key)))))

(defun adaptive-thinking-p (model)
  "Return true when MODEL supports adaptive thinking with summarized display."
  (let ((key (undated model)))
    (multiple-value-bind (caps present-p)
        (sb-thread:with-mutex (*model-capabilities-lock*)
          (gethash key *model-capabilities*))
      (if present-p
          (getf caps :adaptive-thinking-p)
          (default-adaptive-thinking-p key)))))

(defun model-entry (name &optional description (efforts (known-efforts name))
                                   (window (context-window name)))
  (append (list :name name
                :description description
                :context-window window)
          (when efforts
            (list :reasoning-efforts efforts))))

(defparameter *default-models*
  (mapcar #'model-entry '("claude-opus-5-6" "claude-fable-5-2"
                          "claude-sonnet-5-6" "claude-haiku-5-5"))
  "Models offered until (models) asks the CLI for the account's own list.")

(defun parse-effort-levels (value)
  (when (and (vectorp value) (not (stringp value)))
    (loop for level across value
          when (and (stringp level) (plusp (length level)))
            collect level)))

(defun parse-context-window (model-json name)
  (let ((reported (or (at model-json "contextWindow")
                      (at model-json "context_window")
                      (at model-json "maxContextTokens"))))
    (if (and (integerp reported) (plusp reported))
        reported
        (default-context-window name))))

(defun discover-models (configuration)
  "Return the models that the CLI offers this account."
  (declare (ignore configuration))
  (let ((models (or (at (ask-cli "initialize") "models")
                    (error "Claude Code did not list its models."))))
    (remove-duplicates
     (loop for model across models
           for resolved = (at model "resolvedModel")
           unless (or (equal (at model "value") "default")
                      (not (stringp resolved)))
             collect (let* ((name       (undated resolved))
                            (efforts    (parse-effort-levels (at model "supportedEffortLevels")))
                            (adaptive-p (eq t (at model "supportsAdaptiveThinking")))
                            (window     (parse-context-window model name)))
                       (sb-thread:with-mutex (*model-capabilities-lock*)
                         (setf (gethash name *model-capabilities*)
                               (list :efforts efforts
                                     :adaptive-thinking-p adaptive-p
                                     :context-window window)))
                       (model-entry name (at model "displayName") efforts window)))
     :key (lambda (entry) (getf entry :name))
     :test #'string= :from-end t)))
