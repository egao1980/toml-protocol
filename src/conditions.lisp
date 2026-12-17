(in-package #:toml-protocol)

(define-condition toml-error (error)
  ((message :initarg :message :reader toml-error-message :initform nil)
   (cause :initarg :cause :reader toml-error-cause :initform nil
          :documentation "The backend or encoding condition behind this one, or NIL."))
  (:report (lambda (c s)
             (format s "TOML error~@[: ~a~]" (toml-error-message c)))))

(define-condition toml-parse-error (toml-error) ())
(define-condition toml-encode-error (toml-error) ())

(define-condition toml-limit-error (toml-error) ())

(define-condition toml-parse-limit-error (toml-parse-error toml-limit-error)
  ((limit :initarg :limit :reader toml-limit-error-limit :initform nil
          :documentation ":MAX-DEPTH, :MAX-KEY-SEGMENTS, :MAX-NUMBER-LENGTH or
:MAX-INPUT-LENGTH.")
   (value :initarg :value :reader toml-limit-error-value :initform nil
          :documentation "The limit in force."))
  (:documentation "DECODE input exceeds a limit (see *TOML-MAX-DEPTH*,
*TOML-MAX-KEY-SEGMENTS*, *TOML-MAX-NUMBER-LENGTH* and *TOML-MAX-INPUT-LENGTH*).
A TOML-PARSE-ERROR, so callers that handle parse failures keep working, and a
TOML-LIMIT-ERROR. DECODE signals it with a USE-VALUE restart that returns a
value from DECODE in place of the document."))
