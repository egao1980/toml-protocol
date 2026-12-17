(defpackage #:toml-protocol
  (:use #:cl)
  (:nicknames #:stack-toml)
  (:export #:toml-error
           #:toml-parse-error
           #:toml-encode-error
           #:toml-limit-error
           #:toml-parse-limit-error
           #:toml-limit-error-limit
           #:toml-limit-error-value
           #:toml-error-message
           #:toml-error-cause

           #:*toml-max-depth*
           #:*toml-max-key-segments*
           #:*toml-max-number-length*
           #:*toml-max-input-length*
           #:check-source-limits

           #:*toml-backend*
           #:toml-backend
           #:backend-encode
           #:backend-decode
           #:encode
           #:decode
           #:encode-to-octets
           #:decode-octets

           #:null-p
           #:true-p
           #:false-p

           #:toml-serdes-backend
           #:make-toml-serdes-backend
           #:use-toml-serdes-backend
           #:install-serdes-toml-hooks))

(in-package #:toml-protocol)
