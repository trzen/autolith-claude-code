(in-package #:autolith-claude-code)

;;;; Pure warm-delivery planner. Computes once, outside any session lock,
;;;; whether a TURN can continue on a warm session and builds the exact
;;;; payloads to send (either :MESSAGE user blocks or :MCP tool_result pairs)
;;;; so eligibility checking and actual delivery can never diverge.

(defstruct delivery-plan
  "Precomputed payloads and next runtime-context state for warm delivery.
METHOD is :MESSAGE (ordinary user blocks) or :MCP (list of (ID . MCP-RESULT))."
  method
  user-blocks
  mcp-results
  next-context-state)

(defun serialized-utf8-bytes (object)
  "Return the UTF-8 byte length of JSON-encoded OBJECT.
Because UTF-8 byte length is always >= V8's UTF-16 string length (including
supplementary Unicode characters and JSON escapes), this gives a strictly
conservative bound against Claude Code's MCP truncation thresholds."
  (length (sb-ext:string-to-octets (json-encode object) :external-format :utf-8)))

(defun text-only-tool-result-p (block)
  "True when every content item in tool_result BLOCK is a plain text block."
  (every (lambda (item)
           (and (equal (at item "type") "text") (stringp (at item "text"))))
         (content-blocks (at block "content"))))

(defun mcp-block-budget (block)
  "Return the safe serialized UTF-8 byte budget for tool_result BLOCK, or NIL
if BLOCK cannot be delivered losslessly through warm MCP."
  (cond
    ((not (mcp-result-lossless-p block)) nil)
    ((eq t (at block "is_error"))
     ;; Claude Code truncates failed MCP results at a much lower threshold than
     ;; successful ones; allow only small text-only failures on warm MCP.
     (when (text-only-tool-result-p block)
       *mcp-error-result-budget*))
    (t *inline-context-result-budget*)))

(defun plan-warm-delivery (turn prior-context-state)
  "Plan warm delivery of TURN given a candidate session's PRIOR-CONTEXT-STATE.
Returns a DELIVERY-PLAN, or NIL when TURN must fall back to resume/replay."
  (multiple-value-bind (result-blocks user-blocks) (partition-turn-blocks turn)
    (multiple-value-bind (ctx-text next-state)
        (plan-runtime-context prior-context-state (turn-context turn))
      (cond
        ((null result-blocks)
         (make-delivery-plan
          :method             :message
          :user-blocks        (append user-blocks
                                      (when ctx-text
                                        (list (json-object "type" "text" "text" ctx-text))))
          :next-context-state next-state))
        ;; Mixed tool_result + extra user input turns always go through resume/replay
        ;; so Claude Code receives both in one user message.
        (user-blocks nil)
        (t
         ;; Fail fast before serializing anything if any block is unrepresentable.
         (unless (every #'mcp-block-budget result-blocks)
           (return-from plan-warm-delivery nil))
         ;; Walk backwards so ctx-text attaches to the last fitting block first;
         ;; pushing onto PAIRS restores the original result-blocks order.
         (let ((pairs '())
               (ctx-attached-p (null ctx-text)))
           (dolist (block (reverse result-blocks))
             (let* ((budget (mcp-block-budget block))
                    (built  (if (not ctx-attached-p)
                                (let ((with-ctx (mcp-result block ctx-text)))
                                  (if (<= (serialized-utf8-bytes with-ctx) budget)
                                      (progn (setf ctx-attached-p t) with-ctx)
                                      (let ((base (mcp-result block)))
                                        (when (> (serialized-utf8-bytes base) budget)
                                          (return-from plan-warm-delivery nil))
                                        base)))
                                (let ((base (mcp-result block)))
                                  (when (> (serialized-utf8-bytes base) budget)
                                    (return-from plan-warm-delivery nil))
                                  base))))
               (push (cons (at block "tool_use_id") built) pairs)))
           (unless ctx-attached-p
             (return-from plan-warm-delivery nil))
           (make-delivery-plan
            :method             :mcp
            :mcp-results        pairs
            :next-context-state next-state)))))))
