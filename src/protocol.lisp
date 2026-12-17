(in-package #:toml-protocol)

;;; Lisp mapping (see plan):
;;;   table        → hash-table (equal), string keys
;;;   array        → vector
;;;   no null      → omit keys
;;;   boolean      → t / nil
;;;   offset dt    → datetime-protocol zoned-moment
;;;   local dt     → datetime-protocol moment
;;;   local date   → datetime-protocol date
;;;   local time   → datetime-protocol time-of-day
;;;   numbers      → CL numbers

(defvar *toml-backend* nil
  "Current TOML backend object (satisfies BACKEND-ENCODE / BACKEND-DECODE).")

(defclass toml-backend () ()
  (:documentation "Base class for toml-protocol backends."))

(defgeneric backend-encode (backend value &key stream)
  (:documentation "Encode VALUE as TOML text, or write to STREAM when non-nil."))

(defgeneric backend-decode (backend source &key)
  (:documentation "Decode SOURCE (string, octets, pathname, or character stream)."))

(defun null-p (object)
  (eq object :null))

(defun true-p (object)
  (eq object t))

(defun false-p (object)
  (and (null object) (not (eq object :null))))

(defun encode (value &key stream)
  "Encode VALUE via *TOML-BACKEND*. Returns a string unless STREAM is given."
  (unless *toml-backend*
    (error 'toml-encode-error :message "*toml-backend* is unbound — load toml-backend-tomlet"))
  (backend-encode *toml-backend* value :stream stream))

(defun %octets-text (octets)
  "OCTETS as UTF-8 text; invalid UTF-8 signals TOML-PARSE-ERROR."
  (handler-case (encoding-protocol:decode octets :encoding :utf-8)
    (error (e)
      (error 'toml-parse-error
             :cause e
             :message (format nil "invalid UTF-8: ~a" e)))))

(defun %file-octets (pathname)
  (handler-case
      (with-open-file (in pathname :element-type '(unsigned-byte 8))
        (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
          (subseq octets 0 (read-sequence octets in))))
    (file-error (e)
      (error 'toml-parse-error
             :cause e
             :message (format nil "cannot read ~a: ~a" pathname e)))))

(defun %source-text (source)
  "SOURCE (string, UTF-8 octet vector, pathname or character stream) as a
string."
  (etypecase source
    (string source)
    (vector (%octets-text source))
    (pathname (%octets-text (%file-octets source)))
    (stream
     (with-output-to-string (o)
       (loop for c = (read-char source nil nil)
             while c do (write-char c o))))))

(defun decode (source &key (max-depth *toml-max-depth*)
                        (max-key-segments *toml-max-key-segments*)
                        (max-number-length *toml-max-number-length*)
                        (max-input-length *toml-max-input-length*))
  "Decode SOURCE (string, UTF-8 octet vector, pathname or character stream)
via *TOML-BACKEND*. The limits default to *TOML-MAX-DEPTH* (512),
*TOML-MAX-KEY-SEGMENTS* (128), *TOML-MAX-NUMBER-LENGTH* (4300) and
*TOML-MAX-INPUT-LENGTH* (NIL: none) and are checked on the text before the
backend parses it (CHECK-SOURCE-LIMITS). Input past one signals
TOML-PARSE-LIMIT-ERROR with a USE-VALUE restart: its value is returned from
DECODE. Every other failure is a TOML-PARSE-ERROR."
  (unless *toml-backend*
    (error 'toml-parse-error :message "*toml-backend* is unbound — load toml-backend-tomlet"))
  (let ((text (%source-text source)))
    (restart-case
        (check-source-limits text :max-depth max-depth
                                  :max-key-segments max-key-segments
                                  :max-number-length max-number-length
                                  :max-input-length max-input-length)
      (use-value (value)
        :report "Return a value from DECODE in place of the document."
        :interactive (lambda ()
                       (format *query-io* "Value (read with CL:READ): ")
                       (force-output *query-io*)
                       (list (read *query-io*)))
        (return-from decode value)))
    (backend-decode *toml-backend* text)))

(defun encode-to-octets (value &key)
  (encoding-protocol:encode (encode value)))

(defun decode-octets (octets &rest limits
                      &key max-depth max-key-segments max-number-length
                        max-input-length)
  "DECODE UTF-8 OCTETS, taking DECODE's limits. Invalid UTF-8 signals
TOML-PARSE-ERROR."
  (declare (ignore max-depth max-key-segments max-number-length max-input-length))
  (apply #'decode (%octets-text octets) limits))
