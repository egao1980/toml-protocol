(in-package #:toml-protocol/tests)

(deftest toml-roundtrip-config-shape
  (let* ((text "
features = [\"auth\", \"cache\"]

[database]
host = \"localhost\"
port = 5432
enabled = true
")
         (ht (decode text)))
    (ok (hash-table-p ht))
    (ok (equalp #("auth" "cache") (gethash "features" ht)))
    (let ((db (gethash "database" ht)))
      (ok (string= "localhost" (gethash "host" db)))
      (ok (= 5432 (gethash "port" db)))
      (ok (eq t (gethash "enabled" db))))
    (let ((again (decode (encode ht))))
      (ok (string= "localhost" (gethash "host" (gethash "database" again))))
      (ok (= 5432 (gethash "port" (gethash "database" again)))))))

(deftest toml-octets
  (let* ((ht (decode "k = \"v\""))
         (oct (encode-to-octets ht)))
    (ok (typep oct '(vector (unsigned-byte 8))))
    (ok (string= "v" (gethash "k" (decode-octets oct))))))

(deftest toml-false-true
  (let ((ht (decode "on = true
off = false
")))
    (ok (eq t (gethash "on" ht)))
    (ok (eq nil (gethash "off" ht)))))

(deftest toml-pathname
  (uiop:with-temporary-file (:pathname path :prefix "toml-protocol-" :type "toml" :keep t)
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string "n = 1
" out))
    (ok (= 1 (gethash "n" (decode path))))))

(deftest toml-datetimes
  (let ((ht (decode "
odt = 1979-05-27T07:32:00Z
ldt = 1979-05-27T07:32:00
ld = 1979-05-27
lt = 07:32:00
")))
    (ok (datetime-protocol:zoned-moment-p (gethash "odt" ht)))
    (ok (datetime-protocol:momentp (gethash "ldt" ht)))
    (ok (datetime-protocol:datep (gethash "ld" ht)))
    (ok (datetime-protocol:time-of-day-p (gethash "lt" ht)))
    (let ((again (decode (encode ht))))
      (ok (datetime-protocol:zoned-moment-p (gethash "odt" again)))
      (ok (datetime-protocol:datep (gethash "ld" again))))))

(deftest toml-serdes
  (let ((ht (serdes-protocol:decode "k = 1" :format :toml)))
    (ok (= 1 (gethash "k" ht)))
    (ok (search "k" (serdes-protocol:encode ht :format :toml)))))

;;; #2: tables inside an array of tables keep their path.

(deftest toml-encode-array-of-tables-paths
  (dolist (value (list (table "arr" (vector (table "name" "a" "sub" (table "x" 1))))
                       (table "a" (table "b" (table "c" 1)
                                         "d" (vector (table "e" 1 "f" (vector (table "g" 2))))))
                       (table "arr" (vector (table "sub" (table "x" 1))
                                            (table "sub" (table "x" 2)
                                                   "aot" (vector (table "y" 3) (table "y" 4)))))
                       (table "t" (table "arr" (vector (table "name" "a" "sub" (table "x" 1)))))))
    (let ((text (encode value)))
      (ok (same-value-p value (decode text)) text))))

;;; #4: floats, control characters and non-ASCII keys.

(deftest toml-encode-floats
  (ok (string= (format nil "f = 1.5~%") (encode (table "f" 1.5f0))))
  (dolist (x (list 1.5f0 0.1f0 1f20 1.5d0 0.1d0 -0.0d0 1d300 1d-300 123456789.123d0
                   most-positive-double-float most-negative-double-float))
    ;; Not least-positive-double-float: some SBCL versions print it as
    ;; 4.9406564584124654e-324, which tomlet reads as a date (#6).
    (let* ((text (encode (table "f" x)))
           (back (gethash "f" (decode text))))
      (ok (and (floatp back)
               (if (typep x 'single-float)
                   (= x (coerce back 'single-float))
                   (and (= x back) (= (float-sign x) (float-sign back)))))
          text)))
  (let* ((specials (decode (format nil "a = inf~%b = -inf~%c = nan~%")))
         (text (encode specials)))
    (ok (search "a = inf" text) text)
    (ok (search "b = -inf" text) text)
    (ok (search "c = nan" text) text)
    (ok (same-value-p specials (decode text)))))

(deftest toml-encode-control-characters
  (let* ((controls (concatenate 'string
                                (loop for code from 0 below 32 collect (code-char code))
                                (list (code-char 127))))
         (value (table "s" (concatenate 'string "a" controls "\"\\éz")
                       (concatenate 'string "k" controls) 1)))
    (ok (same-value-p value (decode (encode value))))
    (ok (string= (format nil "k = \"a\\bb\"~%")
                 (encode (table "k" (format nil "a~cb" (code-char 8))))))))

(deftest toml-encode-non-ascii-keys
  (ok (string= (format nil "\"é\" = 1~%") (encode (table "é" 1))))
  (let ((value (table "é" 1 "ключ" (table "μ" 2 "plain-key_1" 3)
                      "a" (vector (table "ß" (table "x" 1))))))
    (ok (same-value-p value (decode (encode value))))))

(deftest toml-supplementary-character
  (let* ((text (encoding-protocol:code-point-string #x1F4A9))
         (value (table text text)))
    (ok (same-value-p value (decode "\"\\U0001F4A9\" = \"\\U0001F4A9\"")))
    (ok (same-value-p value (decode-octets (encode-to-octets value))))))

(deftest toml-surrogate-refused
  (dolist (escape '("\\uD800" "\\uDC00" "\\uD800\\uDC00"))
    (ok (signals (decode (format nil "s = \"~A\"" escape)) 'toml-parse-error)))
  ;; CCL cannot construct a surrogate character.
  (dolist (code '(#xD800 #xDC00))
    (let ((char (code-char code)))
      (when char
        (ok (signals (encode (table "s" (string char))) 'toml-encode-error))))))

;;; #3: decode limits.

(defun dotted-key (n)
  (format nil "~{~a~^.~} = 1" (make-list n :initial-element "a")))

(defun nested (n open close &optional (inner "1"))
  (with-output-to-string (o)
    (write-string "a = " o)
    (dotimes (i n) (write-string open o))
    (write-string inner o)
    (dotimes (i n) (write-string close o))))

(defun limit-signalled (text &rest options)
  "(values limit value seconds) of the TOML-PARSE-LIMIT-ERROR DECODE signals
on TEXT, or NIL and the condition's type."
  (let ((start (get-internal-real-time)))
    (flet ((seconds ()
             (/ (- (get-internal-real-time) start)
                (float internal-time-units-per-second))))
      (handler-case (progn (apply #'decode text options) (values nil :none (seconds)))
        (toml-parse-limit-error (e)
          (values (toml-limit-error-limit e) (toml-limit-error-value e) (seconds)))
        (serious-condition (e) (values nil (type-of e) (seconds)))))))

(deftest toml-decode-limits-hostile-input
  ;; The review's inputs: each stops at a limit, fast.
  (dolist (case `((,(dotted-key 4000) :max-key-segments 128)
                  (,(format nil "[~{~a~^.~}]~%x = 1" (make-list 4000 :initial-element "a"))
                   :max-key-segments 128)
                  (,(nested 100000 "[" "]") :max-depth 512)
                  (,(nested 50000 "{a=" "}") :max-depth 512)
                  (,(nested 600 "{a.b.c=" "}") :max-depth 512)
                  (,(concatenate 'string "i = " (make-string 20000 :initial-element #\1))
                   :max-number-length 4300)
                  (,(concatenate 'string "f = 1." (make-string 20000 :initial-element #\1))
                   :max-number-length 4300)))
    (destructuring-bind (text limit value) case
      (multiple-value-bind (got got-value seconds) (limit-signalled text)
        (ok (eq limit got) (format nil "~a: ~a ~a" limit got got-value))
        (ok (eql value got-value))
        (ok (< seconds 1) (format nil "~a took ~,2f s" limit seconds))))))

(deftest toml-decode-depth-limit-exact
  (dolist (case '(("a = [[[1]]]" 4 t) ("a = [[[[1]]]]" 4 nil)
                  ("a = {b = {c = 1}}" 3 t) ("a = {b = {c = {}}}" 3 nil)
                  ("a.b.c = 1" 3 t) ("a.b.c = []" 3 nil)
                  ("[a.b.c]" 4 t) ("[a.b.c.d]" 4 nil)
                  ("[[a.b]]" 4 t) ("[[a.b.c]]" 4 nil)
                  ("[a]
b.c = {d = 1}" 4 t)
                  ("[a]
b.c = {d = [1]}" 4 nil)
                  ("a = [{b = [1]}, [2]]" 4 t)
                  ("a = \"[[[[[[\" # [[[[[
b = '{{{{{'
c = '''[[[[
[[[[['''" 1 t)))
    (destructuring-bind (text max-depth passes) case
      (let ((got (limit-signalled text :max-depth max-depth)))
        (ok (eq got (if passes nil :max-depth)) text)))))

(deftest toml-decode-limit-options
  (ok (null (limit-signalled (dotted-key 200) :max-key-segments nil)))
  (ok (eq :max-key-segments (limit-signalled (dotted-key 5) :max-key-segments 4)))
  (ok (null (limit-signalled (dotted-key 4) :max-key-segments 4)))
  (let ((*toml-max-key-segments* 4))
    (ok (eq :max-key-segments (limit-signalled (dotted-key 5)))))
  (ok (eq :max-number-length (limit-signalled "n = 123456" :max-number-length 5)))
  (ok (null (limit-signalled "n = 12345" :max-number-length 5)))
  (ok (null (limit-signalled "s = \"123456\"" :max-number-length 5)))
  (ok (eq :max-input-length (limit-signalled "n = 1" :max-input-length 4)))
  (ok (null (limit-signalled "n = 1" :max-input-length 5)))
  (let ((*toml-max-input-length* 4))
    (ok (eq :max-input-length (limit-signalled "n = 1"))))
  (ok (null (limit-signalled (nested 600 "[" "]") :max-depth nil))))

(deftest toml-decode-limit-error-shape
  (let ((e (handler-case (decode (nested 3 "[" "]") :max-depth 2)
             (toml-parse-limit-error (e) e))))
    (ok (typep e 'toml-parse-error))
    (ok (typep e 'toml-limit-error))
    (ok (eq :max-depth (toml-limit-error-limit e)))
    (ok (eql 2 (toml-limit-error-value e))))
  (ok (eq :too-deep
          (handler-bind ((toml-parse-limit-error
                           (lambda (c) (use-value :too-deep c))))
            (decode (nested 3 "[" "]") :max-depth 2))))
  (ok (eq :too-long
          (handler-bind ((toml-parse-limit-error
                           (lambda (c) (use-value :too-long c))))
            (decode-octets (encode-to-octets (table "n" 123456))
                           :max-number-length 3)))))

(deftest toml-decode-error-cause
  (let ((e (handler-case (decode "a = ") (toml-parse-error (e) e))))
    (ok (typep e 'toml-parse-error))
    (ok (typep (toml-error-cause e) 'error)))
  (let ((e (handler-case (decode-octets (coerce #(97 32 61 32 34 255 34) '(vector (unsigned-byte 8))))
             (toml-parse-error (e) e))))
    (ok (typep e 'toml-parse-error))
    (ok (toml-error-cause e))))
