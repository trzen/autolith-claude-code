(defpackage #:autolith-claude-code
  (:use #:cl)
  (:local-nicknames (#:al  #:autolith)
                    (#:llm #:cl-llm-provider-api)
                    (#:rfc #:cl-rfc8628))
  (:import-from #:argo #:json-object #:json-encode #:json-decode)
  (:export #:activate
           #:*claude-executable*
           #:*allow-extra-usage*
           #:*startup-timeout-seconds*
           #:*replay-timeout-seconds*
           #:*usage-cache-seconds*
           #:session-status))
