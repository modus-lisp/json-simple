;;;; write.lisp — Lisp values to JSON text.
;;;;
;;;; STRINGIFY writes what JZON:STRINGIFY writes, byte for byte, for the values
;;;; jzon's type mapping covers:
;;;;
;;;;   T -> true   NIL -> false   CL:NULL -> null
;;;;   integer, float, ratio -> number (floats shortest round-trip; ratios as
;;;;                            the nearest double)
;;;;   string, other symbol, character, pathname -> string
;;;;   hash-table -> object (keys: strings as is, symbols downcased unless
;;;;                 mixed-case, characters, integers, floats, else ~A)
;;;;   vector, list, multi-dimensional array -> array (arrays of arrays)
;;;;
;;;; :PRETTY gives jzon's layout (2-space indent, "key": value, empty {} / []).
;;;; CLOS instances and structures are not serialized (jzon walks their slots);
;;;; build a hash table.

(in-package #:json-simple)

;;; Output goes to a SINK, a simple-vector #(BUFFER FILL STREAM CHUNKS):
;;; characters are stored into BUFFER, a simple-string, and reach STREAM in one
;;; WRITE-STRING whenever the buffer fills and at the end.  With no STREAM a
;;; full buffer is kept on CHUNKS and a bigger one started, and the result is
;;; assembled once at the end: no copying while writing.  On modus every
;;; WRITE-CHAR to a stream costs most of a microsecond, and every character
;;; of a fresh string several nanoseconds, so both the stream calls and the
;;; copies are worth avoiding.

(defun %make-sink (stream)
  (vector (make-string (if stream 4096 256)) 0 stream nil))

(defun %sink-room (sink k)
  "Make room for K more characters in SINK's buffer; return the buffer."
  (let ((buf (svref sink 0)) (n (svref sink 1)) (stream (svref sink 2)))
    (declare (type (simple-array character (*)) buf) (type fixnum n k))
    (cond ((<= (+ n k) (length buf)) buf)
          ((and stream (<= k (length buf)))
           (write-string buf stream :end n)
           (setf (svref sink 1) 0)
           buf)
          (stream
           (write-string buf stream :end n)
           (setf (svref sink 1) 0)
           (setf (svref sink 0) (make-string k)))
          (t
           (push (cons buf n) (svref sink 3))
           (setf (svref sink 1) 0)
           (setf (svref sink 0) (make-string (max k (min 65536 (* 2 (length buf))))))))))

(defun %sink-finish (sink)
  "Flush SINK to its stream, or return its text when it has none."
  (let ((buf (svref sink 0)) (n (svref sink 1)) (stream (svref sink 2))
        (chunks (svref sink 3)))
    (declare (type fixnum n))
    (cond (stream (when (> n 0) (write-string buf stream :end n)) nil)
          ((null chunks) (subseq buf 0 n))
          (t
           (let* ((chunks (reverse (cons (cons buf n) chunks)))
                  (out (make-string (loop for c in chunks sum (the fixnum (cdr c)))))
                  (at 0))
             (declare (type fixnum at))
             (dolist (c chunks out)
               (replace out (car c) :start1 at :end2 (cdr c))
               (incf at (cdr c))))))))

(declaim (inline %sink-char))
(defun %sink-char (c sink)
  (let ((buf (%sink-room sink 1)) (n (svref sink 1)))
    (declare (type (simple-array character (*)) buf) (type fixnum n))
    (setf (schar buf n) c)
    (setf (svref sink 1) (1+ n))))

(defun %sink-string (string sink)
  (let* ((string (if (simple-string-p string) string (coerce string 'simple-string)))
         (k (length string))
         (buf (%sink-room sink k))
         (n (svref sink 1)))
    (declare (type (simple-array character (*)) buf) (type fixnum k n))
    (dotimes (i k) (setf (schar buf (+ n i)) (schar string i)))
    (setf (svref sink 1) (+ n k))))

(defun %sink-json-string (string sink canonical)
  "STRING as a JSON string literal into SINK (see WRITE-JSON-STRING)."
  (let* ((string (if (simple-string-p string) string (coerce string 'simple-string)))
         (k (length string))
         ;; The worst case is \u00XX, six characters, for every character.
         (buf (%sink-room sink (+ 2 (* 6 k))))
         (n (svref sink 1)))
    (declare (type (simple-array character (*)) buf) (type fixnum k n))
    (macrolet ((put (c) `(progn (setf (schar buf n) ,c) (incf n))))
      (put #\")
      (dotimes (i k)
        (let* ((c (schar string i)) (code (char-code c)))
          (cond ((char= c #\") (put #\\) (put #\"))
                ((char= c #\\) (put #\\) (put #\\))
                ((>= code #x20) (put c))
                ((= code 8) (put #\\) (put #\b))
                ((= code 12) (put #\\) (put #\f))
                ((= code 10) (put #\\) (put #\n))
                ((= code 13) (put #\\) (put #\r))
                ((= code 9) (put #\\) (put #\t))
                (canonical (put c))
                (t (put #\\) (put #\u) (put #\0) (put #\0)
                   (put (char "0123456789ABCDEF" (ash code -4)))
                   (put (char "0123456789ABCDEF" (logand code 15)))))))
      (put #\"))
    (setf (svref sink 1) n)))

(defun write-json-string (string stream &key canonical)
  "Write STRING to STREAM as a JSON string literal.  Escapes \\\" \\\\ \\b \\f
   \\n \\r \\t and, unless CANONICAL, every other C0 control as \\u00XX (jzon's
   output, and valid JSON).  CANONICAL is NIP-01's event-id serialization: only
   those seven are escaped and every other character is written verbatim, so the
   id computed is the id the author signed."
  (let ((sink (vector (make-string (+ 2 (* 6 (length string)))) 0
                      (case stream ((nil) *standard-output*) ((t) *terminal-io*) (t stream))
                      nil)))
    (%sink-json-string string sink canonical)
    (%sink-finish sink))
  string)

(defun %sink-integer (n sink)
  "The decimal digits of integer N into SINK."
  (if (typep n 'fixnum)
      (let* ((buf (%sink-room sink 20)) (at (svref sink 1))
             (m (abs n)) (len 1))
        (declare (type (simple-array character (*)) buf) (type fixnum at len))
        (loop for p = 10 then (* p 10) while (and (<= p m) (< len 19)) do (incf len))
        (when (minusp n) (setf (schar buf at) #\-) (incf at))
        (loop for i from (+ at len -1) downto at do
          (multiple-value-bind (q r) (truncate m 10)
            (setf (schar buf i) (code-char (+ 48 r)))
            (setq m q)))
        (setf (svref sink 1) (+ at len)))
      (%sink-string (let ((*print-base* 10) (*print-radix* nil)) (princ-to-string n)) sink)))

(defun %integer-text (n)
  (let ((sink (%make-sink nil))) (%sink-integer n sink) (%sink-finish sink)))

(defun %sink-float (x sink)
  "Float X into SINK as %FLOAT-TEXT describes."
  (let ((neg (minusp (float-sign x))))
    (if (zerop x)
        (%sink-string (if neg "-0.0" "0.0") sink)
        (multiple-value-bind (d e) (%shortest-digits (abs x))
          (declare (type simple-string d) (type fixnum e))
          (let* ((n (length d))
                 ;; Room for the sign, the digits, 7 padding zeros or "0.00",
                 ;; ".0" and "e-324".
                 (buf (%sink-room sink (+ n 16)))
                 (at (svref sink 1)))
            (declare (type (simple-array character (*)) buf) (type fixnum n at))
            (macrolet ((put (c) `(progn (setf (schar buf at) ,c) (incf at))))
              (when neg (put #\-))
              (cond
                ((and (>= e 0) (< e 7))
                 ;; d.ddd with the point after digit E+1, zero-padded.
                 (dotimes (i (max n (1+ e)))
                   (when (= i (1+ e)) (put #\.))
                   (put (if (< i n) (schar d i) #\0)))
                 (when (<= n (1+ e)) (put #\.) (put #\0)))
                ((and (< e 0) (>= e -3))
                 (put #\0) (put #\.)
                 (dotimes (i (- (- e) 1)) (put #\0))
                 (dotimes (i n) (put (schar d i))))
                (t
                 (put (schar d 0)) (put #\.)
                 (if (> n 1)
                     (loop for i from 1 below n do (put (schar d i)))
                     (put #\0))
                 (put #\e)
                 (setf (svref sink 1) at)
                 (%sink-integer e sink)
                 (setq at (svref sink 1)))))
            (setf (svref sink 1) at))))))

(defun %key-text (key)
  "jzon's COERCE-KEY: the string an object key is written as."
  (cond ((stringp key) key)
        ((symbolp key)
         (let ((name (symbol-name key)))
           (if (some #'lower-case-p name) name (string-downcase name))))
        ((characterp key) (string key))
        ((integerp key) (%integer-text key))
        ((floatp key) (%float-text key))
        (t (format nil "~A" key))))

(defun %newline-indent (sink indent)
  (%sink-char #\Newline sink)
  (loop repeat indent do (%sink-char #\Space sink)))

(defun %write-value (x sink pretty indent)
  (cond
    ((eq x t) (%sink-string "true" sink))
    ((null x) (%sink-string "false" sink))
    ((eq x 'null) (%sink-string "null" sink))
    ((integerp x) (%sink-integer x sink))
    ((floatp x) (%sink-float x sink))
    ((rationalp x) (%sink-float (float x 1d0) sink))
    ((stringp x) (%sink-json-string x sink nil))
    ((hash-table-p x) (%write-object x sink pretty indent))
    ((symbolp x) (%sink-json-string (symbol-name x) sink nil))
    ((characterp x) (%sink-json-string (string x) sink nil))
    ((pathnamep x) (%sink-json-string (namestring x) sink nil))
    ((vectorp x)
     (%write-array (length x) (lambda (i) (aref x i)) sink pretty indent))
    ((consp x)
     (let ((cell x))
       (%write-array (length x) (lambda (i) (declare (ignore i)) (pop cell)) sink pretty indent)))
    ((arrayp x) (%write-md-array x sink pretty indent))
    (t (error 'json-write-error :format-control "cannot write ~S as JSON"
                                :format-arguments (list x)))))

(defun %write-array (n elt sink pretty indent)
  "Write an N-element array whose I-th element is (FUNCALL ELT I), in order."
  (%sink-char #\[ sink)
  (if (zerop n)
      nil
      (let ((inner (+ indent 2)))
        (dotimes (i n)
          (when (> i 0) (%sink-char #\, sink))
          (when pretty (%newline-indent sink inner))
          (%write-value (funcall elt i) sink pretty inner))
        (when pretty (%newline-indent sink indent))))
  (%sink-char #\] sink))

(defun %write-md-array (a sink pretty indent)
  "A multi-dimensional array as nested arrays: #2A((1 2) (3 4)) -> [[1,2],[3,4]]."
  (labels ((emit (dims prefix indent)
             (%sink-char #\[ sink)
             (let ((d (car dims)) (inner (+ indent 2)))
               (when (> d 0)
                 (dotimes (i d)
                   (when (> i 0) (%sink-char #\, sink))
                   (when pretty (%newline-indent sink inner))
                   (if (cdr dims)
                       (emit (cdr dims) (cons i prefix) inner)
                       (%write-value (apply #'aref a (reverse (cons i prefix))) sink pretty inner)))
                 (when pretty (%newline-indent sink indent))))
             (%sink-char #\] sink)))
    (if (null (array-dimensions a))
        (%write-value (aref a) sink pretty indent)
        (emit (array-dimensions a) nil indent))))

(defun %write-object (ht sink pretty indent)
  (%sink-char #\{ sink)
  (let ((first t) (inner (+ indent 2)))
    (maphash (lambda (k v)
               (if first (setq first nil) (%sink-char #\, sink))
               (when pretty (%newline-indent sink inner))
               (%sink-json-string (%key-text k) sink nil)
               (%sink-char #\: sink)
               (when pretty (%sink-char #\Space sink))
               (%write-value v sink pretty inner))
             ht)
    (when (and pretty (not first)) (%newline-indent sink indent)))
  (%sink-char #\} sink))

(defun stringify (element &key stream pretty)
  "Serialize ELEMENT to JSON (mapping in the file header).  STREAM is a FORMAT
   destination or a pathname: NIL returns a fresh string, T writes to
   *STANDARD-OUTPUT*, a string with a fill pointer is appended to, a pathname
   is (over)written as UTF-8.  PRETTY indents.  Returns the string for NIL,
   else NIL."
  (flet ((emit (out)
           (let ((sink (%make-sink out)))
             (%write-value element sink (and pretty t) 0)
             (%sink-finish sink))))
    (cond ((null stream) (emit nil))
          ((eq stream t) (emit *standard-output*) nil)
          ((pathnamep stream)
           (with-open-file (out stream :direction :output :if-exists :supersede
                                       :if-does-not-exist :create :external-format :utf-8)
             (emit out))
           nil)
          ((stringp stream) (with-output-to-string (out stream) (emit out)) nil)
          (t (emit stream) nil))))
