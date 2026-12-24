(defsystem "toml-protocol"
  :version "0.2.3"
  :description "CLOS TOML encode/decode protocol for cl-stack; implements serdes-protocol :toml"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "encoding-protocol" "0.12.0") "serdes-protocol")
  :properties (:cl-repo (:ci (:with ("toml-backend-tomlet"))))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "conditions")
               (:file "limits")
               (:file "protocol")
               (:file "serdes"))
  :in-order-to ((test-op (test-op "toml-protocol/tests"))))

(defsystem "toml-protocol/tests"
  :depends-on ("toml-protocol" "toml-backend-tomlet" "tomlet" "datetime-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "toml-test-suite")
               (:file "protocol-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
