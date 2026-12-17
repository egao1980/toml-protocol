(in-package #:toml-protocol)

;;; Decode limits, checked on the source text before a backend parses it, in
;;; one pass and without recursion. Nothing is read or interned here.

(defvar *toml-max-depth* 512
  "Deepest nesting of tables and arrays DECODE accepts, or NIL for no limit.
The root table is depth 1; table headers, dotted keys, arrays and inline
tables each add their levels. The default, 512, stops hostile input before a
recursive parser exhausts the stack.")

(defvar *toml-max-key-segments* 128
  "Most segments in one key (a.b.c has 3) DECODE accepts, in a key/value line
or a table header, or NIL for no limit. Long dotted keys cost tomlet
polynomial time.")

(defvar *toml-max-number-length* 4300
  "Longest bare value token (number, date-time, boolean) DECODE accepts, in
characters, or NIL for no limit. The default is Python's int_max_str_digits;
long digit strings exhaust tomlet's stack.")

(defvar *toml-max-input-length* nil
  "Longest source text DECODE accepts, in characters, or NIL for no limit (the
default). Bind it to cap untrusted input.")

(defun %limit-error (limit value)
  (error 'toml-parse-limit-error
         :limit limit :value value
         :message (format nil "~(~a~) ~d exceeded" limit value)))

(defun %value-end-char-p (c)
  (member c '(#\Space #\Tab #\Return #\Newline #\, #\] #\} #\[ #\{ #\# #\" #\' #\=)))

(defun %scan-source (text max-depth max-key-segments max-number-length)
  "Walk TOML TEXT once, tracking key and value context, string and comment
spans, the nesting of arrays and inline tables and the depth of the current
table section. Signal TOML-PARSE-LIMIT-ERROR past a limit. Malformed text is
left to the parser."
  (declare (type string text))
  (let ((n (length text))
        (i 0)
        ;; Open arrays (+depth) and inline tables (-depth).
        (stack (make-array 16 :adjustable t :fill-pointer 0))
        (section 1)                     ; depth of the current [table]
        (expect :key)                   ; :key or :value
        (segments 0)                    ; segments of the key being read
        (cur 1))                        ; depth around the value position
    (declare (type fixnum n i section segments cur))
    (labels ((at (k)
               (let ((j (+ i k)))
                 (and (< j n) (char text j))))
             (top ()
               (and (plusp (fill-pointer stack))
                    (aref stack (1- (fill-pointer stack)))))
             (check-depth (d)
               (when (and max-depth (> d max-depth))
                 (%limit-error :max-depth max-depth)))
             (check-segments (s)
               (when (and max-key-segments (> s max-key-segments))
                 (%limit-error :max-key-segments max-key-segments)))
             (skip-string ()
               ;; I is on a quote: leave I after the closing quote, or at
               ;; the end of the line for an unterminated one-line string.
               (let* ((q (char text i))
                      (multi (and (eql (at 1) q) (eql (at 2) q))))
                 (incf i (if multi 3 1))
                 (loop while (< i n)
                       do (let ((c (char text i)))
                            (cond ((and (char= c #\\) (char= q #\"))
                                   (incf i 2))
                                  ((char= c q)
                                   (cond ((not multi) (incf i) (return))
                                         ((and (eql (at 1) q) (eql (at 2) q))
                                          (incf i 3)
                                          ;; """"" ends with up to two quotes inside.
                                          (loop repeat 2 while (eql (at 0) q) do (incf i))
                                          (return))
                                         (t (incf i))))
                                  ((and (not multi) (char= c #\Newline)) (return))
                                  (t (incf i)))))
                 (setf i (min i n))))
             (skip-comment ()
               (loop while (and (< i n) (char/= (char text i) #\Newline))
                     do (incf i)))
             (key-part ()
               ;; A bare key run or a quoted key: one segment, unless a
               ;; dot already counted it.
               (when (zerop segments)
                 (setf segments 1))
               (let ((start i))
                 (if (member (char text i) '(#\" #\'))
                     (skip-string)
                     (loop while (and (< i n)
                                      (not (%value-end-char-p (char text i)))
                                      (char/= (char text i) #\.))
                           do (incf i)))
                 (when (= i start) (incf i))))
             (key-dot ()
               (check-segments (incf segments))
               (incf i))
             (header ()
               ;; [a.b] or [[a.b]] at the top level.
               (let ((aot (eql (at 1) #\[)))
                 (incf i (if aot 2 1))
                 (setf segments 0)
                 (loop while (< i n)
                       do (let ((c (char text i)))
                            (cond ((member c '(#\] #\Newline #\#)) (return))
                                  ((member c '(#\Space #\Tab #\Return)) (incf i))
                                  ((char= c #\.) (key-dot))
                                  ((member c '(#\[ #\{ #\= #\, #\})) (incf i))
                                  (t (key-part)))))
                 (check-segments segments)
                 (setf section (+ 1 segments (if aot 1 0)))
                 (check-depth section)
                 (setf segments 0)
                 (loop repeat 2 while (eql (at 0) #\]) do (incf i))))
             (open-container (inline-table-p)
               (let ((d (1+ cur)))
                 (check-depth d)
                 (vector-push-extend (if inline-table-p (- d) d) stack)
                 (setf cur d)
                 (when inline-table-p
                   (setf expect :key segments 0))
                 (incf i)))
             (close-container ()
               (when (top) (vector-pop stack))
               (let ((top (top)))
                 (setf cur (if top (abs top) section)
                       expect :value))
               (incf i))
             (assign ()
               ;; = after a key: the value sits SEGMENTS - 1 tables below
               ;; the table the key is in.
               (check-segments segments)
               (let ((top (top)))
                 (setf cur (max 0 (+ (if top (abs top) section) segments -1))))
               (check-depth cur)
               (setf expect :value segments 0)
               (incf i))
             (value-token ()
               (let ((start i))
                 (loop while (and (< i n) (not (%value-end-char-p (char text i))))
                       do (incf i))
                 (when (and max-number-length (> (- i start) max-number-length))
                   (%limit-error :max-number-length max-number-length))
                 (when (= i start) (incf i)))))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   ((member c '(#\Space #\Tab #\Return)) (incf i))
                   ((char= c #\Newline)
                    (when (null (top))
                      (setf expect :key segments 0))
                    (incf i))
                   ((char= c #\#) (skip-comment))
                   ((eq expect :key)
                    (cond ((char= c #\.) (key-dot))
                          ((char= c #\=) (assign))
                          ((and (char= c #\[) (null (top))) (header))
                          ((char= c #\[) (open-container nil))
                          ((char= c #\{) (open-container t))
                          ((member c '(#\] #\})) (close-container))
                          ((char= c #\,) (setf segments 0) (incf i))
                          (t (key-part))))
                   ((member c '(#\" #\')) (skip-string))
                   ((char= c #\[) (open-container nil))
                   ((char= c #\{) (open-container t))
                   ((member c '(#\] #\})) (close-container))
                   ((char= c #\,)
                    (let ((top (top)))
                      (cond ((and top (minusp top))
                             (setf expect :key segments 0))
                            (top (setf cur top))))
                    (incf i))
                   ((char= c #\=) (incf i))
                   (t (value-token))))))
    text))

(defun check-source-limits (text &key max-depth max-key-segments
                                   max-number-length max-input-length)
  "Check TOML TEXT before it is parsed, in one pass and without recursion.
Signal TOML-PARSE-LIMIT-ERROR when TEXT is longer than MAX-INPUT-LENGTH
characters, tables and arrays nest deeper than MAX-DEPTH, a key has more than
MAX-KEY-SEGMENTS segments or a bare value token is longer than
MAX-NUMBER-LENGTH characters. NIL means no limit. Other malformed text is
left to the parser. Returns TEXT."
  (check-type text string)
  (check-type max-depth (or null (integer 0)))
  (check-type max-key-segments (or null (integer 0)))
  (check-type max-number-length (or null (integer 0)))
  (check-type max-input-length (or null (integer 0)))
  (when (and max-input-length (> (length text) max-input-length))
    (%limit-error :max-input-length max-input-length))
  (when (or max-depth max-key-segments max-number-length)
    (%scan-source text max-depth max-key-segments max-number-length))
  text)
