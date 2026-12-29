(in-package #:autolith-claude-code)

;;;; Lock-free Anthropic SSE stream relay state machine, tool call validation,
;;;; and multi-step continuation usage accounting. Operates purely on REPLY and
;;;; TOOL-REGISTRY structs; process/lock ownership stays in session.lisp.

(define-condition reply-failure (error)
  ((code        :initarg :code        :reader failure-code)
   (text        :initarg :text        :reader failure-text)
   (divergent-p :initarg :divergent-p :initform nil :reader failure-divergent-p))
  (:report (lambda (condition stream) (write-string (failure-text condition) stream))))

(defstruct reply
  "Mutable state for one in-flight streamed reply."
  writer
  stream
  tool-choice
  (historical-tool-ids (make-hash-table :test 'equal))
  (phase :new)
  (first-index 0)
  (block-count 0)
  (tool-ids '())
  (blocks (make-hash-table :test 'eql))
  final-delta
  (output-tokens 0)
  (extra-input-tokens 0)
  (extra-cache-read-tokens 0)
  (extra-cache-creation-tokens 0)
  (extra-cache-seen-p nil))

(defun fail-divergent (code format-control &rest args)
  (error 'reply-failure
         :code code
         :text (apply #'format nil format-control args)
         :divergent-p t))

(defun resolve-mcp-tool-name (registry raw-name)
  "Resolve RAW-NAME only when it carries *TOOL-PREFIX* and its suffix is an
exact registered alias in REGISTRY's reverse map."
  (unless (and (stringp raw-name)
               (uiop:string-prefix-p *tool-prefix* raw-name))
    (fail-divergent "invalid_tool_use"
                    "Claude Code called unknown or unprefixed tool ~A." raw-name))
  (let ((stripped (subseq raw-name (length *tool-prefix*))))
    (multiple-value-bind (wire-name present-p)
        (gethash stripped (tool-registry-reverse registry))
      (unless present-p
        (fail-divergent "invalid_tool_use"
                        "Claude Code called unknown tool ~A." raw-name))
      wire-name)))

(defun validate-tool-call (policy wire-name prior-call-count)
  "Enforce tool_choice and parallelism constraints before forwarding a tool_use."
  (when policy
    (let ((mode (tool-policy-mode policy)))
      (cond
        ((eq mode :none)
         (fail-divergent "invalid_tool_use"
                         "Claude Code called tool ~A while tool_choice is none." wire-name))
        ((and (eq mode :tool)
              (not (string= wire-name (tool-policy-required-name policy))))
         (fail-divergent "invalid_tool_use"
                         "Claude Code called tool ~A when tool_choice required ~A."
                         wire-name (tool-policy-required-name policy)))))
    (when (and (tool-policy-single-p policy) (plusp prior-call-count))
      (fail-divergent "invalid_tool_use"
                      "Claude Code made parallel tool calls while disable_parallel_tool_use was set."))))

(defun validate-tool-arguments (state)
  "Decode and validate accumulated tool_use JSON arguments at content_block_stop."
  (let* ((raw-json (get-output-stream-string (relayed-block-json-stream state)))
         (decoded  (if (plusp (length raw-json))
                       (handler-case (json-decode raw-json)
                         (error () :invalid))
                       (or (relayed-block-initial-input state) (json-object)))))
    (unless (hash-table-p decoded)
      (fail-divergent "invalid_tool_use"
                      "Claude Code emitted malformed tool arguments for ~A."
                      (relayed-block-name state)))
    (let ((bad-int (find-unsafe-js-integer decoded)))
      (when bad-int
        (fail-divergent "invalid_tool_use"
                        "Claude Code tool ~A received integer ~D outside JavaScript safe range; pass large integers as strings."
                        (relayed-block-name state) bad-int)))
    (setf (relayed-block-decoded-input state) decoded)))

(defun reply-all-tools-validated-p (reply)
  "True when every tool_use block in REPLY has completed content_block_stop validation."
  (maphash (lambda (idx state)
             (declare (ignore idx))
             (when (and (equal (relayed-block-type state) "tool_use")
                        (null (relayed-block-decoded-input state)))
               (return-from reply-all-tools-validated-p nil)))
           (reply-blocks reply))
  t)

(defun validate-reply-completion (reply)
  "Reject replies that omit a required tool call under :TOOL or :ANY policy."
  (let ((policy   (reply-tool-choice reply))
        (tool-ids (reply-tool-ids reply)))
    (when (and policy (null tool-ids))
      (case (tool-policy-mode policy)
        (:tool
         (error 'reply-failure
                :code "invalid_tool_use"
                :text (format nil "Claude Code finished without calling required tool ~A."
                              (tool-policy-required-name policy))))
        (:any
         (error 'reply-failure
                :code "invalid_tool_use"
                :text "Claude Code finished without calling any tool while tool_choice is any."))))))

(defun reply-accumulate-continuation-usage (reply message-start-event)
  "Fold prior step output tokens and this continuation step's input/cache usage into REPLY."
  (let ((prev-out (at (reply-final-delta reply) "usage" "output_tokens")))
    (when (integerp prev-out)
      (incf (reply-output-tokens reply) prev-out)))
  (let ((usage (at message-start-event "message" "usage")))
    (when (hash-table-p usage)
      (let ((in (at usage "input_tokens"))
            (cr (at usage "cache_read_input_tokens"))
            (cc (at usage "cache_creation_input_tokens")))
        (when (integerp in)
          (incf (reply-extra-input-tokens reply) in))
        (when (integerp cr)
          (incf (reply-extra-cache-read-tokens reply) cr)
          (setf (reply-extra-cache-seen-p reply) t))
        (when (integerp cc)
          (incf (reply-extra-cache-creation-tokens reply) cc)
          (setf (reply-extra-cache-seen-p reply) t))))))

(defun reply-publish-continuation-usage (reply)
  "Publish accumulated continuation usage onto REPLY's stream before terminal delivery."
  (when reply
    (let ((stream               (reply-stream reply))
          (extra-input          (reply-extra-input-tokens reply))
          (extra-cache-read     (reply-extra-cache-read-tokens reply))
          (extra-cache-creation (reply-extra-cache-creation-tokens reply))
          (extra-cache-seen-p   (reply-extra-cache-seen-p reply)))
      (when (and stream
                 (or (plusp extra-input)
                     (plusp extra-cache-read)
                     (plusp extra-cache-creation)
                     extra-cache-seen-p))
        (setf (reply-stream-continuation-usage stream)
              (list :input          extra-input
                    :cache-read     extra-cache-read
                    :cache-creation extra-cache-creation
                    :cache-seen-p   extra-cache-seen-p))))))

(defun reply-merge-output-tokens (reply)
  "Add accumulated continuation output tokens into REPLY's final message_delta."
  (let ((final-delta (reply-final-delta reply))
        (accumulated (reply-output-tokens reply)))
    (when (and final-delta (plusp accumulated))
      (let ((usage (at final-delta "usage")))
        (when (and (hash-table-p usage) (integerp (gethash "output_tokens" usage)))
          (incf (gethash "output_tokens" usage) accumulated))))))

(defun reply-spoken-blocks (reply)
  "Materialize canonical spoken blocks from REPLY for reply-key digesting."
  (relayed-spoken-blocks (reply-blocks reply)))

(defun reply-apply-block-event (reply registry event)
  "Update REPLY for one indexed content_block_* EVENT and rewrite tool names
from MCP aliases back to Autolith wire names."
  (let ((type  (at event "type"))
        (index (incf (gethash "index" event) (reply-first-index reply)))
        (block (at event "content_block")))
    (cond
      ((and (equal type "content_block_start") block)
       (setf (reply-block-count reply) (1+ index))
       (let ((block-type (at block "type")))
         (cond
           ((equal block-type "text")
            (let ((state (make-relayed-block :type "text"))
                  (text  (at block "text")))
              (when (and (stringp text) (plusp (length text)))
                (write-string text (relayed-block-text-stream state)))
              (setf (gethash index (reply-blocks reply)) state)))
           ((equal block-type "tool_use")
            (let* ((raw-name  (at block "name"))
                   (tool-id   (at block "id"))
                   (wire-name (resolve-mcp-tool-name registry raw-name)))
              (unless (and (stringp tool-id) (plusp (length tool-id)))
                (fail-divergent "invalid_tool_use"
                                "Claude Code emitted a tool_use block without an id."))
              (when (or (member tool-id (reply-tool-ids reply) :test #'equal)
                        (gethash tool-id (reply-historical-tool-ids reply)))
                (fail-divergent "invalid_tool_use"
                                "Claude Code emitted duplicate tool_use id ~A." tool-id))
              (validate-tool-call (reply-tool-choice reply)
                                  wire-name
                                  (length (reply-tool-ids reply)))
              (setf (gethash index (reply-blocks reply))
                    (make-relayed-block :type          "tool_use"
                                        :id            tool-id
                                        :name          wire-name
                                        :initial-input (at block "input")))
              (push tool-id (reply-tool-ids reply))
              (setf (gethash "name" block) wire-name))))))
      ((equal type "content_block_delta")
       (let ((state (gethash index (reply-blocks reply)))
             (delta (at event "delta")))
         (when (and state (hash-table-p delta))
           (let ((delta-type (at delta "type")))
             (cond
               ((and (equal delta-type "text_delta") (stringp (at delta "text")))
                (write-string (at delta "text") (relayed-block-text-stream state)))
               ((and (equal delta-type "input_json_delta") (stringp (at delta "partial_json")))
                (write-string (at delta "partial_json") (relayed-block-json-stream state))))))))
      ((equal type "content_block_stop")
       (let ((state (gethash index (reply-blocks reply))))
         (when (and state (equal (relayed-block-type state) "tool_use"))
           (validate-tool-arguments state)))))))

(defun reply-apply-stream-event (reply event)
  "Advance REPLY's stream state machine for EVENT.
Returns :EMIT-START, :BLOCK, :FINISH, or :NONE."
  (let ((type (at event "type")))
    (cond
      ((equal type "message_start")
       (let ((action :none))
         (case (reply-phase reply)
           (:new  (setf action :emit-start))
           (:held
            (reply-accumulate-continuation-usage reply event)
            (setf (reply-final-delta reply) nil
                  (reply-first-index reply) (reply-block-count reply)))
           (:open
            (unless (= (reply-first-index reply) (reply-block-count reply))
              (error 'reply-failure :code "overloaded_error"
                                    :text "The reply broke off halfway."))))
         (setf (reply-phase reply) :open)
         action))
      ((equal type "message_delta")
       (let ((stop-reason (at event "delta" "stop_reason")))
         (when (and (equal stop-reason "tool_use")
                    (or (null (reply-tool-ids reply))
                        (not (reply-all-tools-validated-p reply))))
           (fail-divergent "invalid_tool_use"
                           "Claude Code reported tool_use without completed tool calls.")))
       (setf (reply-final-delta reply) event)
       :none)
      ((equal type "message_stop")
       (let ((stop-reason (at (reply-final-delta reply) "delta" "stop_reason")))
         (cond
           ((equal stop-reason "tool_use")
            :finish)
           ((reply-tool-ids reply)
            ;; Truncated reply (e.g. max_tokens / model_context_window_exceeded)
            ;; after emitting tool_use blocks: Claude Code will wait on MCP while
            ;; Autolith waits on message_stop. Abort immediately without deadlock.
            (fail-divergent (or stop-reason "max_tokens")
                            "Claude Code stopped with ~A after emitting tool calls."
                            (or stop-reason "max_tokens")))
           (t
            (setf (reply-phase reply) :held)
            :none))))
      ((at event "index")
       :block)
      (t :none))))
