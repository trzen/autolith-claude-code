(in-package #:autolith-claude-code)

;;;; The CLI holds the login, but Autolith asks every provider for credentials.

(defclass cli-login (rfc:credential-source)
  ((access-token :initform (format nil "x-claude-code-local-~A" (random-hex 8))
                 :reader cli-login-access-token)
   (account-id   :initform (format nil "x-claude-code-account-~A" (random-hex 8))
                 :reader cli-login-account-id)))

(defmethod rfc:credential-source-label ((source cli-login))
  "Claude Code")

(defmethod rfc:credential-source-pathname ((source cli-login))
  (let ((directory (uiop:getenv "CLAUDE_CONFIG_DIR")))
    (if (plusp (length directory))
        (uiop:ensure-directory-pathname directory)
        (merge-pathnames ".claude/" (user-homedir-pathname)))))

(defmethod rfc:credential-source-load ((source cli-login))
  ;; Autolith redacts these values from tool traffic, so random per-instance
  ;; tokens avoid colliding with ordinary text or this source file.
  (make-instance 'rfc:oauth-credentials
                 :access-token  (cli-login-access-token source)
                 :refresh-token nil
                 :id-token      nil
                 :account-id    (cli-login-account-id source)
                 :expires-at    nil
                 :source-path   (rfc:credential-source-pathname source)))

(defmethod rfc:credential-source-save ((source cli-login) credentials)
  (declare (ignore credentials))
  nil)

(defclass cli-login-manager (al::credential-manager rfc:static-credential-manager) ())

(defmethod al::credential-manager-provider-label ((manager cli-login-manager))
  "Claude Code")

(defmethod al::credential-manager-local-status ((manager cli-login-manager))
  (declare (ignore manager))
  (if (executable-available-p *claude-executable*) ':available ':missing))


(defclass claude-code-provider (al::anthropic-api-key-provider) ())

(defmethod llm:provider-account-label ((provider claude-code-provider))
  "Claude Code")

(defmethod llm:provider-output-ceiling-p ((provider claude-code-provider))
  "Warm CLI sessions cannot dynamically change max_tokens per turn."
  (declare (ignore provider))
  nil)

(defmethod al::provider-model-price ((provider claude-code-provider) configuration &key usage)
  (declare (ignore configuration usage))
  (llm:make-model-price :input 0 :cache-read 0 :cache-write 0 :output 0
                        :source "Claude subscription"))

(defmethod al::provider-prompt-cache-lifetime ((provider claude-code-provider))
  3600)

(defmethod al::provider-rate-limits ((provider claude-code-provider))
  "Return the plan limits for (status), which shows two windows."
  (declare (ignore provider))
  (fetch-rate-limits))

(defvar *context-counts* (make-hash-table :test 'eq :weakness :key)
  "Weak map from an encoded request's messages vector to its request-only suffix block count.")

(defvar *context-counts-lock*
  (sb-thread:make-mutex :name "claude-code context counts"))

(defmethod llm:provider-request-object :around
    ((provider claude-code-provider) (projection llm:wire-request) (tools vector)
     &key &allow-other-keys)
  (multiple-value-bind (request volatile) (call-next-method)
    (let ((messages (at request "messages"))
          (count    (count-if (lambda (text) (and (stringp text) (plusp (length text))))
                              (llm:wire-request-suffix projection))))
      (when messages
        (sb-thread:with-mutex (*context-counts-lock*)
          (setf (gethash messages *context-counts*) count))))
    (values request volatile)))

(defun one-shot-request-p ()
  "True for single-turn auxiliary requests that never continue."
  (and (boundp 'al::*telemetry-request-role*)
       (member al::*telemetry-request-role*
               '(:title-generation :permission-classifier)
               :test #'eq)))

(defun short-lived-p (conversation configuration)
  "True for child agents and inference frames."
  (let ((path (al::conversation-pathname conversation)))
    (or (al::conversation-parent-identifier conversation)
        (and path (uiop:subpathp path (al::configuration-inference-root configuration))))))

(defmethod al::provider-open-response-stream
    ((provider claude-code-provider) (request hash-table) &key credentials conversation)
  (declare (ignore credentials))
  (let* ((configuration (llm:provider-configuration provider))
         (effort        (al::config :reasoning-effort configuration))
         (model         (at request "model"))
         (one-shot-p    (one-shot-request-p))
         (messages      (at request "messages"))
         (context-count (if messages
                            (sb-thread:with-mutex (*context-counts-lock*)
                              (gethash messages *context-counts* 0))
                            0)))
    (values (open-reply request
                        :conversation   (al::conversation-identifier conversation)
                        :directory      (al::config :working-directory configuration)
                        :effort         (find effort (known-efforts model) :test #'equal)
                        :short-lived-p  (or one-shot-p
                                            (short-lived-p conversation configuration))
                        :one-shot-p     one-shot-p
                        :context-count  context-count)
            200
            (make-hash-table :test 'equal))))

(defun merge-continuation-usage (portable extra)
  "Merge EXTRA input/cache usage from automatic CLI continuations into PORTABLE usage."
  (if (or (null extra) (not (hash-table-p portable)))
      portable
      (let* ((base-uncached       (or (at portable "uncached_input_tokens")
                                      (at portable "input_tokens")
                                      0))
             (base-cache-read     (at portable "cache_read_input_tokens"))
             (base-cache-creation (at portable "cache_creation_input_tokens"))
             (base-output         (or (at portable "output_tokens") 0))
             (uncached            (+ base-uncached (getf extra :input 0)))
             (cache-read          (+ (or base-cache-read 0) (getf extra :cache-read 0)))
             (cache-creation      (+ (or base-cache-creation 0) (getf extra :cache-creation 0)))
             (cache-present-p     (or base-cache-read base-cache-creation (getf extra :cache-seen-p)))
             (total-input         (+ uncached cache-read cache-creation))
             (merged              (json-object "input_tokens"  total-input
                                               "output_tokens" base-output
                                               "total_tokens"  (+ total-input base-output))))
        (when cache-present-p
          (setf (gethash "uncached_input_tokens" merged)       uncached
                (gethash "cache_read_input_tokens" merged)     cache-read
                (gethash "cache_creation_input_tokens" merged) cache-creation))
        merged)))

(defun merge-continuation-metadata (metadata merged-usage)
  (when metadata
    (make-instance 'llm:provider-response-metadata
                   :model              (llm:provider-response-metadata-model metadata)
                   :finish-reason      (llm:provider-response-metadata-finish-reason metadata)
                   :cache-write-tokens (or (at merged-usage "cache_creation_input_tokens")
                                           (llm:provider-response-metadata-cache-write-tokens metadata))
                   :usage              merged-usage
                   :reasoning-context  (llm:provider-response-metadata-reasoning-context metadata))))

(defun telemetry-active-p ()
  "True when an Autolith telemetry run is actively observing this request."
  (and (boundp 'al::*telemetry-run*)
       al::*telemetry-run*
       (boundp 'al::*telemetry-response-metadata*)))

(defmethod llm:provider-consume-stream :around
    ((provider claude-code-provider) stream event-callback &key headers)
  "Fold input and cache usage from automatic CLI continuations into terminal
response-metadata events, provider-completed-event, active telemetry metadata
(including failed continuations), and the returned provider-result, while
excluding merged multi-step usage from Autolith's context-window calibration."
  (let ((merged-telemetry-p nil))
    (flet ((stream-extra ()
             (and (typep stream 'reply-stream)
                  (reply-stream-continuation-usage stream)))
           (apply-continuation (raw-usage raw-meta extra &key update-telemetry-p)
             (let* ((usage (merge-continuation-usage raw-usage extra))
                    (meta  (merge-continuation-metadata raw-meta usage)))
               (when (and update-telemetry-p (telemetry-active-p))
                 (setf al::*telemetry-response-metadata* meta
                       merged-telemetry-p t))
               (values usage meta))))
      (let* ((wrapped-callback
               (lambda (event)
                 (let ((extra (stream-extra)))
                   (cond
                     ;; Merge into terminal message_delta metadata ONLY (never into the
                     ;; initial message_start snapshot, even if consumer reading was delayed).
                     ((and extra
                           (typep event 'llm:provider-response-metadata-event)
                           (llm:provider-response-metadata-finish-reason
                            (llm:provider-response-metadata-event-metadata event)))
                      (let ((raw-meta (llm:provider-response-metadata-event-metadata event)))
                        (multiple-value-bind (usage meta)
                            (apply-continuation (llm:provider-response-metadata-usage raw-meta)
                                                raw-meta extra :update-telemetry-p t)
                          (declare (ignore usage))
                          (when event-callback
                            (funcall event-callback
                                     (make-instance 'llm:provider-response-metadata-event
                                                    :metadata meta))))))
                     ((and extra (typep event 'llm:provider-completed-event))
                      (multiple-value-bind (usage meta)
                          (apply-continuation (llm:provider-completed-event-usage event)
                                              (llm:provider-completed-event-metadata event)
                                              extra :update-telemetry-p t)
                        (when event-callback
                          (funcall event-callback
                                   (make-instance 'llm:provider-completed-event
                                                  :response-id     (llm:provider-completed-event-response-id event)
                                                  :usage           usage
                                                  :metadata        meta
                                                  :turn-completion (llm:provider-completed-event-turn-completion event))))))
                     (t
                      (when event-callback
                        (funcall event-callback event)))))))
             (result
               (unwind-protect
                    (call-next-method provider stream wrapped-callback :headers headers)
                 ;; On failed continuations (e.g. missing required tool or truncated
                 ;; tool call), call-next-method unwinds before returning; fold any
                 ;; published continuation usage into active telemetry metadata once.
                 (let ((extra (stream-extra)))
                   (when (and extra
                              (not merged-telemetry-p)
                              (telemetry-active-p)
                              al::*telemetry-response-metadata*)
                     (apply-continuation
                      (llm:provider-response-metadata-usage al::*telemetry-response-metadata*)
                      al::*telemetry-response-metadata* extra :update-telemetry-p t))))))
        (let ((extra (stream-extra)))
          (if extra
              (multiple-value-bind (usage meta)
                  (apply-continuation (llm:provider-result-usage result)
                                      (llm:provider-result-metadata result)
                                      extra :update-telemetry-p t)
                ;; Multi-step cumulative usage counts the shared prompt multiple times,
                ;; so exclude an existing active request context from calibration.
                (when (and (boundp 'al::*provider-context-request*)
                           (consp al::*provider-context-request*))
                  (setf (getf al::*provider-context-request* :eligible-p) nil))
                (make-instance 'llm:provider-result
                               :response-id     (llm:provider-result-response-id result)
                               :output-items    (llm:provider-result-output-items result)
                               :tool-calls      (llm:provider-result-tool-calls result)
                               :usage           usage
                               :metadata        meta
                               :turn-state      (llm:provider-result-turn-state result)
                               :turn-completion (llm:provider-result-turn-completion result)))
              result))))))

(defun make-provider (configuration &key reasoning-summaries-p)
  (declare (ignore reasoning-summaries-p))
  (let ((login (make-instance 'cli-login)))
    (make-instance 'claude-code-provider
                   :configuration      configuration
                   :credential-manager (make-instance 'cli-login-manager
                                                      :primary-source   login
                                                      :bootstrap-source login)
                   :session-id         (al::make-identifier))))

(defun authenticate (provider &key stream open-browser-p)
  (declare (ignore provider open-browser-p))
  (unless (signed-in-p)
    (error 'al::authentication-error
           :message "Claude Code is signed out. Sign in with `claude auth login`."))
  (format (or stream *standard-output*) "~&Claude Code is signed in.~%")
  "claude-code")
