(defsystem "toml-backend-tomlet"
  :version "0.2.3"
  :description "toml-protocol backend — tomlet decode + first-party emit"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "toml-protocol" "0.2.3") (:version "tomlet" "0.1.3") "datetime-protocol" "encoding-protocol")
  :serial t
  :pathname "src/backend-tomlet"
  :components ((:file "package")
               (:file "emitter")
               (:file "backend")))
