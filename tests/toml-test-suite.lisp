(in-package #:toml-protocol/tests)

;;; The TOML 1.0.0 cases of the official toml-test suite, frozen under
;;; tests/fixtures/toml-test/ by its generate.sh.

(defun table (&rest keys-and-values)
  "An EQUAL hash-table of KEYS-AND-VALUES."
  (let ((h (make-hash-table :test #'equal)))
    (loop for (k v) on keys-and-values by #'cddr
          do (setf (gethash k h) v))
    h))

(defun nesting-depth (value)
  "Containers (tables, arrays) around the deepest value: the root table is 1."
  (cond ((hash-table-p value)
         (1+ (loop for v being the hash-values of value maximize (nesting-depth v))))
        ((and (vectorp value) (not (stringp value)))
         (1+ (loop for v across value maximize (nesting-depth v))))
        (t 0)))

(defparameter *toml-test-dir*
  (asdf:system-relative-pathname "toml-protocol" "tests/fixtures/toml-test/"))

(defun toml-test-cases (kind)
  "Names of the KIND (\"valid\" or \"invalid\") .toml cases, as listed in
files-toml-1.0.0."
  (with-open-file (in (merge-pathnames "files-toml-1.0.0" *toml-test-dir*)
                      :external-format :utf-8)
    (loop with prefix = (concatenate 'string kind "/")
          for line = (read-line in nil)
          while line
          when (and (uiop:string-prefix-p prefix line)
                    (uiop:string-suffix-p line ".toml"))
            collect line)))

(defun toml-test-octets (name)
  (with-open-file (in (merge-pathnames name *toml-test-dir*)
                      :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun nan-p (x)
  ;; No arithmetic on NaN: comparisons trap on x86-64 SBCL.
  (tomlet/float-utils:float-nan-p x))

(defun same-value-p (a b)
  "A and B are the same decoded TOML value."
  (cond
    ((hash-table-p a)
     (and (hash-table-p b)
          (= (hash-table-count a) (hash-table-count b))
          (loop for k being the hash-keys of a using (hash-value v)
                always (multiple-value-bind (w found) (gethash k b)
                         (and found (same-value-p v w))))))
    ((stringp a) (and (stringp b) (string= a b)))
    ((vectorp a)
     (and (vectorp b) (not (stringp b))
          (= (length a) (length b))
          (every #'same-value-p a b)))
    ((or (nan-p a) (nan-p b)) (and (nan-p a) (nan-p b)))
    ((floatp a)
     (and (floatp b) (= a b) (= (float-sign a) (float-sign b))))
    ((integerp a) (eql a b))
    ((member a '(t nil)) (eq a b))
    ((datetime-protocol:zoned-moment-p a)
     (and (datetime-protocol:zoned-moment-p b)
          (datetime-protocol:value= (datetime-protocol:zoned-moment-moment a)
                                    (datetime-protocol:zoned-moment-moment b))
          (eql (datetime-protocol:zoned-moment-offset-seconds a)
               (datetime-protocol:zoned-moment-offset-seconds b))))
    (t (and (eq (type-of a) (type-of b))
            (datetime-protocol:value= a b)))))

(defun valid-case-agrees-p (name)
  "Decodes, and encode then decode gives the same value back."
  (handler-case
      (let ((value (decode-octets (toml-test-octets name))))
        (same-value-p value (decode (encode value))))
    (error () nil)))

(defun invalid-case-agrees-p (name)
  "Rejected with a TOML-PARSE-ERROR."
  (handler-case (progn (decode-octets (toml-test-octets name)) nil)
    (toml-parse-error () t)
    (error () nil)
    (storage-condition () nil)))

(defparameter *known-valid-failures*
  '(;; tomlet rejects [[arr.a.b]] under [[arr]] (toml-protocol#5).
    "valid/inline-table/key-dotted-07.toml")
  "Valid cases that do not round-trip because of a backend bug. A fix there
makes the test fail until the entry goes.")

(deftest toml-test-valid-cases
  (let* ((cases (toml-test-cases "valid"))
         (bad (remove-if #'valid-case-agrees-p cases)))
    (ok (= 205 (length cases)))
    (ok (equal bad *known-valid-failures*)
        (format nil "~d of ~d agree; not: ~{~a~^, ~}"
                (- (length cases) (length bad)) (length cases) bad))))

(deftest toml-test-invalid-cases
  (let* ((cases (toml-test-cases "invalid"))
         (bad (remove-if #'invalid-case-agrees-p cases)))
    (ok (= 474 (length cases)))
    (ok (null bad) (format nil "~d of ~d agree; not: ~{~a~^, ~}"
                           (- (length cases) (length bad)) (length cases) bad))))

(deftest toml-test-depth-never-overcounted
  ;; DECODE's depth limit never rejects a document as deep as the limit.
  (let ((bad (loop for name in (toml-test-cases "valid")
                   for octets = (toml-test-octets name)
                   for depth = (nesting-depth (decode-octets octets))
                   unless (handler-case (decode-octets octets :max-depth depth)
                            (toml-parse-limit-error () nil))
                     collect name)))
    (ok (null bad) (format nil "rejected at their own depth: ~{~a~^, ~}" bad))))
