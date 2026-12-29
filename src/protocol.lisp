(in-package #:autolith-claude-code)

;;;; Pure translation between Autolith's Anthropic Messages requests and Claude
;;;; Code's stream-json + stdio SDK MCP protocol, plus exact history digesting
;;;; and collision-free MCP tool aliasing.

(defparameter *server* "al")
(defparameter *tool-prefix* "mcp__al__")
(defparameter *maximum-mcp-tool-name-length* (- 64 (length *tool-prefix*))
  "Maximum tool name length before *TOOL-PREFIX* to stay within Anthropic's 64-char limit.")
(defparameter *mcp-result-max-chars* 500000
  "Per-tool result limit advertised via anthropic/maxResultSizeChars.")
(defparameter *inline-context-result-budget* 400000
  "Maximum serialized UTF-8 byte size of a successful MCP tool_result (including
any inline runtime context) before falling back to resume/replay.")
(defparameter *mcp-error-result-budget* 4000
  "Conservative serialized UTF-8 byte budget for small text-only failed (is_error)
MCP tool_results. Larger failures route through resume/replay so Claude Code
does not truncate error text or attached runtime context.")
(defparameter *max-js-safe-integer* 9007199254740991
  "2^53 - 1: largest integer representable losslessly in Claude Code's JavaScript runtime.")
(defparameter *reply-key-version* "v1"
  "Version prefix for persisted reply keys.")

(defstruct tool-registry
  "Collision-free MCP tool alias maps for one request.
FORWARD (raw -> alias) and REVERSE (alias -> raw) cover ONLY currently declared
tools. REPLAY extends FORWARD with non-colliding aliases for historical tools."
  (forward (make-hash-table :test 'equal))
  (reverse (make-hash-table :test 'equal))
  (replay  (make-hash-table :test 'equal)))

(defstruct tool-policy
  "Parsed tool_choice policy for one request.
MODE is :AUTO, :ANY, :NONE, or :TOOL; REQUIRED-NAME is set for :TOOL;
SINGLE-P reflects disable_parallel_tool_use independently of MODE."
  (mode :auto)
  required-name
  (single-p nil))

(defstruct turn
  "Complete prepared representation of one Autolith request: MODEL, SYSTEM prompt,
TOOL-REGISTRY, advertised MCP TOOLS, prior MESSAGES, final user BLOCKS, request-only
runtime CONTEXT texts, TOOL-CHOICE policy, historical assistant TOOL-USE IDs hash
table, chained per-message DIGESTS, and precomputed continuation metadata."
  model
  system
  (registry (make-tool-registry))
  (tools #())
  (messages #())
  blocks
  context
  tool-choice
  (historical-tool-ids (make-hash-table :test 'equal))
  (digests #())
  continuation-key
  (tool-result-ids '()))

(defstruct point
  "A reply in a session the CLI saved, its runtime context state (NIL, :ACTIVE,
or a 32-hex-char digest), the effort active at that reply, and TURN's messages after it."
  session-id message-id context-state effort messages)

(defstruct relayed-block
  "Accumulator for one streamed assistant content block."
  type id name initial-input decoded-input
  (text-stream (make-string-output-stream))
  (json-stream (make-string-output-stream)))

(defun find-unsafe-js-integer (value)
  "Return the first integer inside JSON VALUE outside JavaScript's lossless
safe integer range [-2^53+1, 2^53-1], or NIL."
  (typecase value
    (integer (when (> (abs value) *max-js-safe-integer*) value))
    (hash-table
     (maphash (lambda (k v)
                (declare (ignore k))
                (let ((bad (find-unsafe-js-integer v)))
                  (when bad (return-from find-unsafe-js-integer bad))))
              value)
     nil)
    (string nil)
    (vector
     (loop for item across value
           thereis (find-unsafe-js-integer item)))
    (list
     (some #'find-unsafe-js-integer value))))

(defun effective-request-tools (request &key one-shot-p)
  "Return the tools vector to advertise. Warm sessions keep the full tool set
to preserve the prompt cache; ephemeral one-shots honor tool_choice directly."
  (let ((tools (or (at request "tools") #())))
    (if (not one-shot-p)
        tools
        (let* ((choice (at request "tool_choice"))
               (type   (at choice "type")))
          (cond
            ((equal type "none") #())
            ((and (equal type "tool") (stringp (at choice "name")))
             (let ((wanted (at choice "name")))
               (remove-if-not (lambda (tool) (equal (at tool "name") wanted)) tools)))
            (t tools))))))

(defun shorten-tool-name (raw &optional (attempt 0))
  "Return a deterministic <= *MAXIMUM-MCP-TOOL-NAME-LENGTH* alias for RAW."
  (let ((hash (subseq (digest (if (zerop attempt)
                                  raw
                                  (format nil "~A#~D" raw attempt)))
                      0 8)))
    (format nil "~A_~A"
            (subseq raw 0 (- *maximum-mcp-tool-name-length* 9))
            hash)))

(defun build-tool-aliases (tools &optional messages)
  "Allocate collision-free MCP tool names across TOOLS (and optionally
historical tool_use names in MESSAGES for replay).
Reserves all short names in TOOLS first, then assigns deterministic aliases
to long declared tools. REPLAY-MAP extends FORWARD-MAP with collision-free
aliases for any historical tool_use names absent from TOOLS.
Return (VALUES FORWARD-MAP REVERSE-MAP REPLAY-MAP)."
  (let ((forward    (make-hash-table :test 'equal))
        (reverse    (make-hash-table :test 'equal))
        (replay     (make-hash-table :test 'equal))
        (used       (make-hash-table :test 'equal))
        (long       '())
        (hist-short '())
        (hist-long  '()))
    (loop for tool across tools
          for raw = (at tool "name")
          when (stringp raw)
            do (if (<= (length raw) *maximum-mcp-tool-name-length*)
                   (setf (gethash raw forward) raw
                         (gethash raw reverse) raw
                         (gethash raw replay)  raw
                         (gethash raw used)    t)
                   (pushnew raw long :test #'string=)))
    (dolist (raw (sort long #'string<))
      (loop for attempt from 0
            for candidate = (shorten-tool-name raw attempt)
            unless (gethash candidate used)
              do (setf (gethash raw forward)       candidate
                       (gethash candidate reverse) raw
                       (gethash raw replay)        candidate
                       (gethash candidate used)    t)
                 (return)))
    (when messages
      (loop for message across messages
            when (equal (at message "role") "assistant")
              do (dolist (block (content-blocks (at message "content")))
                   (when (equal (at block "type") "tool_use")
                     (let ((raw (at block "name")))
                       (when (and (stringp raw) (not (gethash raw replay)))
                         (if (<= (length raw) *maximum-mcp-tool-name-length*)
                             (pushnew raw hist-short :test #'string=)
                             (pushnew raw hist-long :test #'string=))))))))
    (dolist (raw (sort hist-short #'string<))
      (if (not (gethash raw used))
          (setf (gethash raw replay) raw
                (gethash raw used)   t)
          (push raw hist-long)))
    (dolist (raw (sort hist-long #'string<))
      (loop for attempt from 0
            for candidate = (shorten-tool-name raw attempt)
            unless (gethash candidate used)
              do (setf (gethash raw replay)     candidate
                       (gethash candidate used) t)
                 (return)))
    (values forward reverse replay)))

(defun build-tool-registry (tools &optional messages)
  "Allocate collision-free MCP tool names across TOOLS and optional historical
tool_use names in MESSAGES, returning a TOOL-REGISTRY."
  (multiple-value-bind (forward reverse replay)
      (build-tool-aliases tools messages)
    (make-tool-registry :forward forward :reverse reverse :replay replay)))

(defun alias-tool-name (raw &optional forward-map)
  "Return RAW's MCP tool name using FORWARD-MAP when given, else a deterministic fallback."
  (or (and forward-map (gethash raw forward-map))
      (if (<= (length raw) *maximum-mcp-tool-name-length*)
          raw
          (shorten-tool-name raw 0))))

(defun mcp-tools (tools &optional forward-map)
  "Translate selected Autolith TOOLS vector into MCP tool declarations using FORWARD-MAP."
  (let ((fmap (or forward-map (build-tool-aliases tools))))
    (map 'vector
         (lambda (tool)
           (json-object "name" (alias-tool-name (at tool "name") fmap)
                        "description" (or (at tool "description") "")
                        "inputSchema" (or (at tool "input_schema") (json-object "type" "object"))
                        "_meta" (json-object "anthropic/maxResultSizeChars" *mcp-result-max-chars*)))
         tools)))

(defun content-blocks (content)
  (if (stringp content)
      (list (json-object "type" "text" "text" content))
      (coerce content 'list)))

(defun system-text (request)
  (format nil "~{~A~^~2%~}"
          (loop for block in (content-blocks (or (at request "system") ""))
                collect (at block "text"))))

(defun clean-block (block &key forward-map translate-tools-p)
  "Copy BLOCK without its cache marker. When TRANSLATE-TOOLS-P is true, rewrites
tool_use names to their prefixed MCP alias for Claude Code replay."
  (let ((copy (argo:json-object-copy block)))
    (remhash "cache_control" copy)
    (when (and translate-tools-p
               (equal (at copy "type") "tool_use")
               (stringp (at copy "name")))
      (setf (gethash "name" copy)
            (concatenate 'string *tool-prefix* (alias-tool-name (at copy "name") forward-map))))
    copy))

(defun clean-blocks (message &key forward-map translate-tools-p)
  (mapcar (lambda (block)
            (clean-block block :forward-map forward-map :translate-tools-p translate-tools-p))
          (content-blocks (at message "content"))))

(defun spoken-blocks (message &key forward-map translate-tools-p)
  "Return MESSAGE's blocks without thinking, which the API rejects from another
model and Autolith does not always keep."
  (remove-if (lambda (block)
               (member (at block "type") '("thinking" "redacted_thinking") :test #'equal))
             (clean-blocks message :forward-map forward-map
                                   :translate-tools-p translate-tools-p)))

(defun canonical-reply-blocks (blocks)
  "Normalize assistant spoken BLOCKS identically to relayed stream blocks.
Drops empty text blocks to match cl-llm-provider-api's replay projection."
  (loop for block in blocks
        for type = (at block "type")
        append (cond
                 ((equal type "text")
                  (let ((text (at block "text")))
                    (when (and (stringp text) (plusp (length text)))
                      (list (json-object "type" "text" "text" text)))))
                 ((equal type "tool_use")
                  (list (json-object "type"  "tool_use"
                                     "id"    (at block "id")
                                     "name"  (at block "name")
                                     "input" (or (at block "input") (json-object)))))
                 (t (list block)))))

(defun relayed-spoken-blocks (table)
  "Materialize canonical spoken blocks from validated relayed stream TABLE."
  (let ((indices (sort (loop for idx being the hash-keys of table collect idx) #'<)))
    (canonical-reply-blocks
     (loop for idx in indices
           for state = (gethash idx table)
           for type = (relayed-block-type state)
           collect (cond
                     ((equal type "text")
                      (json-object "type" "text"
                                   "text" (get-output-stream-string
                                           (relayed-block-text-stream state))))
                     ((equal type "tool_use")
                      (json-object "type"  "tool_use"
                                   "id"    (relayed-block-id state)
                                   "name"  (relayed-block-name state)
                                   "input" (or (relayed-block-decoded-input state)
                                               (relayed-block-initial-input state)
                                               (json-object))))
                     (t
                      (json-object "type" type)))))))

(defun parse-tool-choice (request)
  "Return a TOOL-POLICY describing REQUEST's tool_choice and parallelism constraints."
  (let* ((choice   (at request "tool_choice"))
         (type     (at choice "type"))
         (single-p (eq t (at choice "disable_parallel_tool_use"))))
    (cond
      ((equal type "none")
       (make-tool-policy :mode :none :single-p single-p))
      ((equal type "any")
       (make-tool-policy :mode :any :single-p single-p))
      ((and (equal type "tool") (stringp (at choice "name")))
       (make-tool-policy :mode :tool :required-name (at choice "name") :single-p single-p))
      (t
       (make-tool-policy :mode :auto :single-p single-p)))))

(defun tool-choice-hint (policy &optional forward-map)
  "Return a runtime directive for restricted tool_choice POLICY, or NIL."
  (let ((mode     (tool-policy-mode policy))
        (single-p (tool-policy-single-p policy)))
    (cond
      ((eq mode :none)
       "Tool restriction for this request only: tool use is disabled. Answer directly without calling any tools.")
      ((eq mode :tool)
       (format nil "Tool restriction for this request only: call only the tool ~A~A~:[~; (at most one call)~]."
               *tool-prefix*
               (alias-tool-name (tool-policy-required-name policy) forward-map)
               single-p))
      ((eq mode :any)
       (format nil "Tool restriction for this request only: you must call a tool~:[~; (at most one call)~]."
               single-p))
      (single-p
       "Tool restriction for this request only: make at most one tool call."))))

(defun render-runtime-context (texts &key expired-p repeated-p)
  "Wrap Autolith's request-local runtime context with explicit scope and
superseding semantics so it is clearly distinguished from user messages."
  (cond
    (expired-p
     "<autolith_runtime_context scope=\"current_request_only\" supersedes_prior=\"true\">
Notice from Autolith runtime (not a user message): all prior <autolith_runtime_context> blocks and temporary tool restrictions from earlier turns have expired and no longer apply.
</autolith_runtime_context>")
    (repeated-p
     "<autolith_runtime_context scope=\"current_request_only\" supersedes_prior=\"true\">
Notice from Autolith runtime (not a user message): the immediately preceding <autolith_runtime_context> remains in effect for this request only.
</autolith_runtime_context>")
    (texts
     (format nil "<autolith_runtime_context scope=\"current_request_only\" supersedes_prior=\"true\">~%Notice from Autolith runtime (not a user message): this runtime context applies to THIS request only and supersedes any earlier <autolith_runtime_context> blocks.~2%~{~A~^~2%~}~%</autolith_runtime_context>"
             texts))))

(defun context-digest (context)
  "Return a 32-hex-char SHA-256 digest identifying non-empty CONTEXT, or NIL."
  (when context
    (subseq (digest (coerce context 'vector)) 0 32)))

(defun plan-runtime-context (prior-state new-context)
  "Compute the rendered <autolith_runtime_context> text (or NIL) and next
CONTEXT-STATE (NIL or a 32-hex-char digest) for NEW-CONTEXT given PRIOR-STATE
(NIL, :ACTIVE, or a prior digest string), without mutating any session."
  (let ((new-digest (context-digest new-context)))
    (cond
      (new-digest
       (let ((repeated-p (and (stringp prior-state)
                              (string= prior-state new-digest))))
         (values (if repeated-p
                     (render-runtime-context nil :repeated-p t)
                     (render-runtime-context new-context))
                 new-digest)))
      (prior-state
       (values (render-runtime-context nil :expired-p t)
               nil))
      (t
       (values nil nil)))))

(defun canonical-tool-alias-map (forward-map)
  "Return a deterministic sorted vector of #(RAW ALIAS) pairs for FORWARD-MAP."
  (let ((pairs '()))
    (maphash (lambda (raw alias) (push (cons raw alias) pairs)) forward-map)
    (coerce (mapcar (lambda (pair) (vector (car pair) (cdr pair)))
                    (sort pairs #'string< :key #'car))
            'vector)))

(defun historical-tool-use-ids (messages)
  "Return an EQUAL hash table of all assistant tool_use IDs present in prior MESSAGES."
  (let ((ids (make-hash-table :test 'equal)))
    (loop for message across messages
          when (equal (at message "role") "assistant")
            do (dolist (block (content-blocks (at message "content")))
                 (when (equal (at block "type") "tool_use")
                   (let ((id (at block "id")))
                     (when (stringp id)
                       (setf (gethash id ids) t))))))
    ids))

(defun partition-turn-blocks (turn)
  "Split TURN's final user blocks into (VALUES RESULT-BLOCKS OTHER-BLOCKS)."
  (let ((blocks (turn-blocks turn)))
    (values (remove-if-not (lambda (b) (equal (at b "type") "tool_result")) blocks)
            (remove-if     (lambda (b) (equal (at b "type") "tool_result")) blocks))))

(defun turn-tool-result-p (turn)
  "True when TURN's final user message carries any tool_result blocks."
  (some (lambda (block) (equal (at block "type") "tool_result"))
        (turn-blocks turn)))

(defun parse-turn (request context-count directory
                   &key (account (claude-account-key)) one-shot-p)
  "Prepare REQUEST once into a TURN holding model, system prompt, collision-free
tool registry, advertised MCP tools, split history, chained digests, and
precomputed continuation key / tool-result IDs."
  (let* ((messages  (coerce (at request "messages") 'vector))
         (last      (1- (length messages)))
         (final     (aref messages last))
         (model     (at request "model"))
         (system    (system-text request))
         (eff-tools (effective-request-tools request :one-shot-p one-shot-p))
         (registry  (build-tool-registry eff-tools messages))
         (fmap      (tool-registry-forward registry))
         (mcp-list  (mcp-tools eff-tools fmap))
         (previous  (digest (vector account model system mcp-list
                                    (canonical-tool-alias-map fmap)
                                    (namestring directory)))))
    (unless (equal (at final "role") "user")
      (error "A Claude Code request must end with a user message."))
    (flet ((chain (role blocks)
             (setf previous (digest (vector previous role (coerce blocks 'vector))))))
      (let* ((blocks      (clean-blocks final))
             (split       (max 0 (- (length blocks) context-count)))
             (user-blocks (subseq blocks 0 split))
             (before      (subseq messages 0 last))
             (policy      (parse-tool-choice request))
             (hint        (tool-choice-hint policy fmap))
             (context     (append (mapcar (lambda (block) (at block "text")) (subseq blocks split))
                                  (when hint (list hint))))
             (digests     (concatenate
                           'vector
                           (map 'list (lambda (message)
                                        (chain (at message "role")
                                               (spoken-blocks message)))
                                before)
                           (list (chain "user" user-blocks))))
             (turn        (make-turn :model               model
                                     :system              system
                                     :registry            registry
                                     :tools               mcp-list
                                     :messages            before
                                     :blocks              user-blocks
                                     :context             context
                                     :tool-choice         policy
                                     :historical-tool-ids (historical-tool-use-ids before)
                                     :digests             digests
                                     :tool-result-ids     (block-ids user-blocks "tool_result" "tool_use_id"))))
        (setf (turn-continuation-key turn)
              (turn-reply-key turn (1- (length before))))
        turn))))

(defun block-ids (blocks type key)
  (loop for block in blocks
        when (equal (at block "type") type) collect (at block key)))

(defun same-ids-p (a b)
  "True when A and B contain the exact same unique IDs with 1-to-1 multiplicity."
  (and (= (length a) (length b))
       (= (length a) (length (remove-duplicates a :test #'equal)))
       (= (length b) (length (remove-duplicates b :test #'equal)))
       (null (set-exclusive-or a b :test #'equal))))

(defun reply-key (preceding-digest spoken-blocks)
  "Identify the assistant reply with SPOKEN-BLOCKS after PRECEDING-DIGEST."
  (concatenate 'string
               *reply-key-version* ":"
               (digest (vector *reply-key-version*
                               preceding-digest
                               (coerce spoken-blocks 'vector)))))

(defun turn-reply-key (turn index)
  "Return the key of TURN's message at INDEX if that is a reply."
  (let ((message (and (plusp index) (aref (turn-messages turn) index))))
    (when (equal (at message "role") "assistant")
      (reply-key (aref (turn-digests turn) (1- index))
                 (canonical-reply-blocks (spoken-blocks message))))))

(defun find-point (turn conversation &key (cache-dir *cache-directory*))
  (let ((saved    (saved-replies conversation cache-dir))
        (messages (turn-messages turn)))
    (when (plusp (hash-table-count saved))
      (loop for index from (1- (length messages)) downto 1
            for key = (turn-reply-key turn index)
            for info = (and key (gethash key saved))
            when info
              return (make-point :session-id    (first info)
                                 :message-id    (second info)
                                 :context-state (third info)
                                 :effort        (fourth info)
                                 :messages      (subseq messages (1+ index)))))))

(defun mcp-content-lossless-p (item)
  "True when tool_result content ITEM maps losslessly to MCP content."
  (let ((type (at item "type")))
    (or (and (equal type "text") (stringp (at item "text")))
        (and (equal type "image")
             (equal (at item "source" "type") "base64")
             (stringp (at item "source" "media_type"))
             (stringp (at item "source" "data"))))))

(defun mcp-result-lossless-p (block)
  "True when every content item in tool_result BLOCK maps losslessly to MCP."
  (every #'mcp-content-lossless-p (content-blocks (at block "content"))))

(defun mcp-content (block)
  (if (equal (at block "source" "type") "base64")
      (json-object "type" "image"
                   "mimeType" (at block "source" "media_type")
                   "data" (at block "source" "data"))
      (json-object "type" "text" "text" (or (at block "text") (json-encode block)))))

(defun mcp-result (block &optional runtime-context-text)
  (let* ((items (map 'list #'mcp-content (content-blocks (at block "content"))))
         (all   (if runtime-context-text
                    (append items (list (json-object "type" "text"
                                                     "text" runtime-context-text)))
                    items)))
    (json-object "content" (coerce all 'vector)
                 "isError" (argo:json-boolean (eq t (at block "is_error"))))))
