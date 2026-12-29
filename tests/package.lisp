(defpackage #:autolith-claude-code/tests
  (:use #:cl)
  (:local-nicknames (#:acc #:autolith-claude-code)
                    (#:al  #:autolith)
                    (#:llm #:cl-llm-provider-api)
                    (#:rfc #:cl-rfc8628))
  (:import-from #:argo #:json-object #:json-encode #:json-decode)
  (:export #:run-tests))
