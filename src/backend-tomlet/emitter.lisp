(in-package #:toml-backend-tomlet)

(defun %bare-key-p (key)
  "KEY can be written bare: ASCII A-Z a-z 0-9 _ - only (TOML 1.0)."
  (and (plusp (length key))
       (every (lambda (c)
                (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)
                    (char= c #\_) (char= c #\-)))
              key)))

(defun %emit-escaped (string stream)
  "STRING's characters for a basic string: control characters (below U+0020,
and U+007F) escaped. Reject unpaired surrogates."
  (loop for i from 0 below (length string)
        for c = (char string i)
        for code = (char-code c)
        do (case c
             (#\" (write-string "\\\"" stream))
             (#\\ (write-string "\\\\" stream))
             (#\Backspace (write-string "\\b" stream))
             (#\Tab (write-string "\\t" stream))
             (#\Newline (write-string "\\n" stream))
             (#\Page (write-string "\\f" stream))
             (#\Return (write-string "\\r" stream))
             (t (cond ((or (< code #x20) (= code #x7F))
                       (format stream "\\u~4,'0X" code))
                      ;; A supplementary character takes two string positions on ABCL.
                      ((and (= char-code-limit #x10000)
                            (<= #xD800 code #xDBFF)
                            (< (1+ i) (length string))
                            (<= #xDC00 (char-code (char string (1+ i))) #xDFFF))
                       (write-char c stream)
                       (write-char (char string (incf i)) stream))
                      ((<= #xD800 code #xDFFF)
                       (error 'toml-encode-error
                              :message (format nil "surrogate U+~4,'0X has no TOML form"
                                               code)))
                      (t (write-char c stream)))))))

(defun %emit-key (key stream)
  (let ((s (if (stringp key) key (string-downcase (string key)))))
    (if (%bare-key-p s)
        (write-string s stream)
        (progn
          (write-char #\" stream)
          (%emit-escaped s stream)
          (write-char #\" stream)))))

(defun %table-p (value)
  (hash-table-p value))

(defun %array-of-tables-p (value)
  (and (vectorp value)
       (not (stringp value))
       (plusp (length value))
       (every #'hash-table-p value)))

(defun %frac-nanos (nano)
  (if (zerop nano)
      ""
      (concatenate 'string "." (string-right-trim "0" (format nil "~9,'0d" nano)))))

(defun %emit-datetime (value stream)
  (cond
    ((datetime-protocol:instantp value)
     (write-string (datetime-protocol:print-rfc3339 value) stream))
    ((datetime-protocol:zoned-moment-p value)
     (write-string (datetime-protocol:print-rfc3339 value) stream))
    ((datetime-protocol:momentp value)
     (write-string
      (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0d~a"
              (datetime-protocol:date-year (datetime-protocol:moment-date value))
              (datetime-protocol:date-month (datetime-protocol:moment-date value))
              (datetime-protocol:date-day (datetime-protocol:moment-date value))
              (datetime-protocol:time-of-day-hour (datetime-protocol:moment-time value))
              (datetime-protocol:time-of-day-minute (datetime-protocol:moment-time value))
              (datetime-protocol:time-of-day-second (datetime-protocol:moment-time value))
              (%frac-nanos (datetime-protocol:time-of-day-nano (datetime-protocol:moment-time value))))
      stream))
    ((datetime-protocol:datep value)
     (write-string
      (format nil "~4,'0d-~2,'0d-~2,'0d"
              (datetime-protocol:date-year value)
              (datetime-protocol:date-month value)
              (datetime-protocol:date-day value))
      stream))
    ((datetime-protocol:time-of-day-p value)
     (write-string
      (format nil "~2,'0d:~2,'0d:~2,'0d~a"
              (datetime-protocol:time-of-day-hour value)
              (datetime-protocol:time-of-day-minute value)
              (datetime-protocol:time-of-day-second value)
              (%frac-nanos (datetime-protocol:time-of-day-nano value)))
      stream))
    (t nil)))

(defun %emit-float (value stream)
  "VALUE in TOML float syntax: inf, -inf, nan, or digits with a fraction and
an optional e exponent, read back as the same float."
  (cond
    ((tomlet/float-utils:float-nan-p value) (write-string "nan" stream))
    ((tomlet/float-utils:float-infinity-p value)
     (write-string (if (plusp value) "inf" "-inf") stream))
    (t
     ;; Printed in its own format, so no exponent marker but e appears.
     (let ((*read-default-float-format* (let ((format (type-of value)))
                                          (if (member format '(short-float single-float double-float long-float))
                                              format
                                              'double-float)))
           (*print-readably* nil))
       (write-string (substitute #\e #\E (prin1-to-string value)) stream)))))

(defun %emit-scalar (value stream)
  (cond
    ((%emit-datetime value stream) t)
    ((eq value t) (write-string "true" stream))
    ((or (null value) (eq value :false)) (write-string "false" stream))
    ((eq value :true) (write-string "true" stream))
    ((stringp value)
     (write-char #\" stream)
     (%emit-escaped value stream)
     (write-char #\" stream))
    ((integerp value) (princ value stream))
    ((floatp value) (%emit-float value stream))
    ((and (vectorp value) (not (stringp value)))
     (write-char #\[ stream)
     (loop for i from 0 below (length value)
           for item = (aref value i)
           do (when (plusp i) (write-string ", " stream))
              (%emit-inline item stream))
     (write-char #\] stream))
    (t (error 'toml-encode-error
              :message (format nil "cannot encode ~S as TOML" (type-of value))))))

(defun %emit-inline-table (table stream)
  (write-char #\{ stream)
  (let ((first t))
    (maphash (lambda (k v)
               (unless first (write-string ", " stream))
               (setf first nil)
               (%emit-key k stream)
               (write-string " = " stream)
               (%emit-inline v stream))
             table))
  (write-char #\} stream))

(defun %emit-inline (value stream)
  (if (%table-p value)
      (%emit-inline-table value stream)
      (%emit-scalar value stream)))

(defun %dotted (path)
  (with-output-to-string (o)
    (loop for i from 0
          for key in path
          do (when (plusp i) (write-char #\. o))
             (%emit-key key o))))

(defvar *written* nil
  "Something is already written: a header gets a blank line before it.")

(defun %emit-header (stream path array-item-p)
  (when *written* (terpri stream))
  (format stream (if array-item-p "[[~A]]~%" "[~A]~%") (%dotted path))
  (setf *written* t))

(defun %emit-table (table stream path &optional header-written-p)
  "Write TABLE, at key PATH (NIL: the root). HEADER-WRITTEN-P: the caller wrote
its [[PATH]] header (an array-of-tables item)."
  (let ((scalars nil)
        (tables nil)
        (aots nil))
    (maphash (lambda (k v)
               (cond
                 ((%array-of-tables-p v) (push (cons k v) aots))
                 ((%table-p v) (push (cons k v) tables))
                 (t (push (cons k v) scalars))))
             table)
    (setf scalars (nreverse scalars)
          tables (nreverse tables)
          aots (nreverse aots))
    (when (and path (not header-written-p)
               (or scalars (and (null tables) (null aots))))
      (%emit-header stream path nil))
    (dolist (pair scalars)
      (%emit-key (car pair) stream)
      (write-string " = " stream)
      (%emit-inline (cdr pair) stream)
      (terpri stream)
      (setf *written* t))
    (dolist (pair tables)
      (%emit-table (cdr pair) stream (append path (list (car pair)))))
    (dolist (pair aots)
      (let ((item-path (append path (list (car pair)))))
        (loop for item across (cdr pair)
              do (%emit-header stream item-path t)
                 (%emit-table item stream item-path t))))))

(defun emit-toml (value stream)
  (let ((*written* nil))
    (cond
      ((hash-table-p value)
       (%emit-table value stream nil))
      ((and (consp value) (every #'consp value))
       (let ((ht (make-hash-table :test #'equal)))
         (dolist (pair value)
           (setf (gethash (if (stringp (car pair))
                              (car pair)
                              (string-downcase (string (car pair))))
                          ht)
                 (cdr pair)))
         (%emit-table ht stream nil)))
      (t
       (error 'toml-encode-error
              :message "TOML encode wants a table (hash-table or alist)")))))
