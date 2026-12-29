(in-package #:autolith-claude-code)

(defun activate (context)
  "Register the provider and return the lode's cleanup function. Autolith removes
the registration itself. This is not done at load time, because Autolith does
not load a lode again when it activates it again."
  (declare (ignore context))
  (al::register-provider
   "claude-code"
   :description              "Claude subscription through Claude Code"
   :family                   :anthropic
   :protocol                 :messages
   :endpoint                 "file:///claude-code"
   :models                   *default-models*
   :model-discovery          #'discover-models
   :model-discovery-endpoint "file:///claude-code"
   :factory                  #'make-provider
   :authenticator            #'authenticate)
  #'close-all-sessions)
