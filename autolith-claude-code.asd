(asdf:defsystem "autolith-claude-code"
  :description          "Use your Claude subscription inside Autolith."
  :license              "MIT"
  :version              "0.1.0"
  :defsystem-depends-on ("autolith-asdf")
  :class                "autolith-asdf:system"
  :depends-on           ("autolith")
  :activate             "autolith-claude-code:activate"
  :serial               t
  :components           ((:module "src"
                          :serial t
                          :components ((:file "package")
                                       (:file "cli")
                                       (:file "models")
                                       (:file "saved")
                                       (:file "limits")
                                       (:file "protocol")
                                       (:file "delivery")
                                       (:file "stream")
                                       (:file "relay")
                                       (:file "session")
                                       (:file "pool")
                                       (:file "provider")
                                       (:file "activation"))))
  :in-order-to          ((asdf:test-op (asdf:test-op "autolith-claude-code/tests"))))

(asdf:defsystem "autolith-claude-code/tests"
  :description "Tests for autolith-claude-code."
  :license     "MIT"
  :depends-on  ("autolith-claude-code" "sb-bsd-sockets")
  :serial      t
  :components  ((:module "tests"
                 :serial t
                 :components ((:file "package")
                              (:file "suite")
                              (:file "real-cli"))))
  :perform     (asdf:test-op (op c)
                 (declare (ignore op c))
                 (uiop:symbol-call '#:autolith-claude-code/tests '#:run-tests)))
