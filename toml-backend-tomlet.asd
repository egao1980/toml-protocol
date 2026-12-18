(defsystem "toml-backend-tomlet"
  :version "0.2.2"
  :description "toml-protocol backend — tomlet decode + first-party emit"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "toml-protocol" "0.2.2") (:version "tomlet" "0.1.2") "datetime-protocol" "encoding-protocol")
  :serial t
  :pathname "src/backend-tomlet"
  :components ((:file "package")
               (:file "emitter")
               (:file "backend")))
