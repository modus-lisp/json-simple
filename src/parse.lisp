;;;; parse.lisp — JSON text to Lisp values.
;;;;
;;;; Default mapping is com.inuoe.jzon's, so PARSE is a drop-in for JZON:PARSE:
;;;;
;;;;   object -> hash-table, :test EQUAL      array -> simple-vector
;;;;   string -> simple-string                number -> integer or double-float
;;;;   true -> T    false -> NIL    null -> the symbol CL:NULL
;;;;
;;;; and the representation is selectable, because not every consumer wants
;;;; jzon's: a Nostr relay keeps object key ORDER and needs false and null to
;;;; be distinguishable from an empty list --
;;;;
;;;;   (parse frame :object-type :alist :true :true :false :false :null :null)
;;;;
;;;; gives objects as ((key . value) ...) in source order.
;;;;
;;;; Strict RFC 8259: no comments, no trailing commas, no leading zeros, no raw
;;;; control characters in strings, nothing after the top-level value.

(in-package #:json-simple)

(defun %parse-fail (pos fmt &rest args)
  (error 'json-parse-error :position pos
                           :format-control (concatenate 'string fmt " at position ~D")
                           :format-arguments (append args (list pos))))

;; The two input types are written out rather than named by DEFTYPE: on modus
;; a TYPEP or TYPECASE of a DEFTYPE'd name costs about 11 us, which was most
;; of the time to parse a short message.

(defun %utf8-decode (octets start end)
  "Decode OCTETS[START,END) as strict UTF-8 into a fresh simple-string."
  (declare (type (simple-array (unsigned-byte 8) (*)) octets) (type fixnum start end)
           (optimize speed (safety 1)))
  (let ((out (make-string (- end start)))
        (i start) (o 0))
    (declare (type (simple-array character (*)) out) (type fixnum i o))
    (flet ((bad () (%parse-fail (- i start) "invalid UTF-8"))
           (cont (k)
             (declare (type fixnum k))
             (let ((b (if (< k end) (aref octets k) 0)))
               (if (= (logand b #xC0) #x80) (logand b #x3F) nil))))
      (loop while (< i end) do
        (let ((b (aref octets i)))
          (if (< b #x80)
              ;; ASCII, the common case: nothing to check.
              (progn (setf (schar out o) (code-char b)) (incf o) (incf i))
              (let ((code 0) (len 0))
                (declare (type fixnum code len))
                (cond ((= (logand b #xE0) #xC0) (setq code (logand b #x1F) len 2))
                      ((= (logand b #xF0) #xE0) (setq code (logand b #x0F) len 3))
                      ((= (logand b #xF8) #xF0) (setq code (logand b #x07) len 4))
                      (t (bad)))
                (loop for k of-type fixnum from 1 below len do
                  (let ((c (cont (+ i k))))
                    (unless c (bad))
                    (setq code (logior (ash code 6) (the fixnum c)))))
                ;; Overlong forms, surrogates and out-of-range code points.
                (when (or (and (= len 2) (< code #x80))
                          (and (= len 3) (< code #x800))
                          (and (= len 4) (< code #x10000))
                          (> code #x10FFFF)
                          (<= #xD800 code #xDFFF))
                  (bad))
                (setf (schar out o) (code-char code))
                (incf o)
                (incf i len))))))
    (if (= o (length out)) out (subseq out 0 o))))

(defun %input-string (in start end)
  "IN (string, octet vector, stream or pathname) as a simple-string of text;
   START and END bound a string or octet vector."
  (etypecase in
    (string
     (let ((end (or end (length in))))
       (if (and (typep in '(simple-array character (*))) (= start 0) (= end (length in)))
           in
           (coerce (subseq in start end) '(simple-array character (*))))))
    ((simple-array (unsigned-byte 8) (*)) (%utf8-decode in start (or end (length in))))
    ((vector (unsigned-byte 8))
     (%utf8-decode (coerce (subseq in start end) '(simple-array (unsigned-byte 8) (*))) 0 (- (or end (length in)) start)))
    (stream
     (if (subtypep (stream-element-type in) 'character)
         (with-output-to-string (s)
           (loop for c = (read-char in nil nil) while c do (write-char c s)))
         (let ((buf (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
           (loop for b = (read-byte in nil nil) while b do (vector-push-extend b buf))
           (%utf8-decode (coerce buf '(simple-array (unsigned-byte 8) (*))) 0 (length buf)))))
    (pathname
     (with-open-file (s in :element-type '(unsigned-byte 8))
       (%input-string s 0 nil)))))

;;; The parser is a set of global functions over the text S, each taking the
;;; position POS and returning (values VALUE NEW-POS).  A LABELS nest closing
;;; over a mutated POS is as fast on SBCL, but on modus every closed-over
;;; variable lives in a cell and every local call goes through a closure, which
;;; made it about twice as slow.  The options travel in CTX, a simple-vector
;;; #(TRUE FALSE NULL ALISTP MAX-DEPTH).

(defmacro %with-text ((s pos end) &body body)
  `(locally (declare (type (simple-array character (*)) ,s) (fixnum ,pos ,end)
                     (optimize speed (safety 1)))
     ,@body))

(declaim (inline %ws-p %skip-ws))
(defun %ws-p (c)
  (or (char= c #\Space) (char= c #\Newline) (char= c #\Return) (char= c #\Tab)))

(defun %skip-ws (s pos end)
  (%with-text (s pos end)
    (loop while (and (< pos end) (%ws-p (schar s pos))) do (incf pos))
    pos))

(defun %p-value (s pos end ctx depth)
  (%with-text (s pos end)
    (setq pos (%skip-ws s pos end))
    (when (>= pos end) (%parse-fail pos "unexpected end of input"))
    (let ((c (schar s pos)))
      (cond ((char= c #\") (%p-string s (1+ pos) end))
            ((char= c #\{) (%p-object s (1+ pos) end ctx depth))
            ((char= c #\[) (%p-array s (1+ pos) end ctx depth))
            ((or (char= c #\-) (char<= #\0 c #\9)) (%p-number s pos end))
            ((char= c #\t) (%p-lit s pos end "true" (svref ctx 0)))
            ((char= c #\f) (%p-lit s pos end "false" (svref ctx 1)))
            ((char= c #\n) (%p-lit s pos end "null" (svref ctx 2)))
            (t (%parse-fail pos "unexpected character ~S" c))))))

(defun %p-lit (s pos end word v)
  (%with-text (s pos end)
    (let ((n (length word)))
      (if (and (<= (+ pos n) end)
               (dotimes (i n t)
                 (unless (char= (schar word i) (schar s (+ pos i))) (return nil))))
          (values v (+ pos n))
          (%parse-fail pos "invalid literal")))))

(defun %p-deeper (pos ctx depth)
  "DEPTH + 1, refused past the maximum."
  (let ((d (1+ depth)))
    (when (> d (svref ctx 4)) (%parse-fail pos "nesting deeper than ~D" (svref ctx 4)))
    d))

(defun %p-object (s pos end ctx depth)
  ;; POS is just past the {.
  (%with-text (s pos end)
    (let* ((depth (%p-deeper pos ctx depth))
           (ht (if (svref ctx 3) nil (make-hash-table :test 'equal)))
           (acc nil))
      (setq pos (%skip-ws s pos end))
      (if (and (< pos end) (char= (schar s pos) #\}))
          (incf pos)
          (loop
            (setq pos (%skip-ws s pos end))
            (unless (and (< pos end) (char= (schar s pos) #\"))
              (%parse-fail pos "expected object key"))
            (multiple-value-bind (k p) (%p-string s (1+ pos) end)
              (setq pos (%skip-ws s p end))
              (unless (and (< pos end) (char= (schar s pos) #\:))
                (%parse-fail pos "expected ~A" "':'"))
              (multiple-value-bind (v p) (%p-value s (1+ pos) end ctx depth)
                (if ht (setf (gethash k ht) v) (push (cons k v) acc))
                (setq pos (%skip-ws s p end))))
            (when (>= pos end) (%parse-fail pos "unterminated object"))
            (let ((c (schar s pos)))
              (incf pos)
              (cond ((char= c #\,))
                    ((char= c #\}) (return))
                    (t (%parse-fail (1- pos) "expected ',' or '}'"))))))
      (values (or ht (nreverse acc)) pos))))

(defun %p-array (s pos end ctx depth)
  ;; POS is just past the [.
  (%with-text (s pos end)
    (let ((depth (%p-deeper pos ctx depth))
          (acc nil) (n 0))
      (declare (fixnum n))
      (setq pos (%skip-ws s pos end))
      (if (and (< pos end) (char= (schar s pos) #\]))
          (incf pos)
          (loop
            (multiple-value-bind (v p) (%p-value s pos end ctx depth)
              (push v acc)
              (setq pos (%skip-ws s p end)))
            (incf n)
            (when (>= pos end) (%parse-fail pos "unterminated array"))
            (let ((c (schar s pos)))
              (incf pos)
              (cond ((char= c #\,))
                    ((char= c #\]) (return))
                    (t (%parse-fail (1- pos) "expected ',' or ']'"))))))
      (let ((v (make-array n)))
        (loop for i from (1- n) downto 0 do (setf (svref v i) (pop acc)))
        (values v pos)))))

(defun %p-hex4 (s pos end)
  (%with-text (s pos end)
    (when (> (+ pos 4) end) (%parse-fail pos "truncated \\u escape"))
    (let ((code 0))
      (declare (fixnum code))
      (loop repeat 4 do
        (let ((d (digit-char-p (schar s pos) 16)))
          (unless d (%parse-fail pos "bad \\u escape"))
          (setq code (+ (* code 16) d))
          (incf pos)))
      (values code pos))))

(defun %p-string (s pos end)
  ;; POS is just past the opening quote.
  (%with-text (s pos end)
    (let ((start pos))
      (declare (fixnum start))
      ;; Fast path: no escapes.  A plain copying loop, which on modus is
      ;; several times cheaper than SUBSEQ.
      (loop
        (when (>= pos end) (%parse-fail start "unterminated string"))
        (let ((c (schar s pos)))
          (cond ((char= c #\")
                 (let ((r (make-string (- pos start))))
                   (declare (type (simple-array character (*)) r))
                   (dotimes (i (- pos start)) (setf (schar r i) (schar s (+ start i))))
                   (return-from %p-string (values r (1+ pos)))))
                ((char= c #\\) (return))
                ((< (char-code c) #x20) (%parse-fail pos "control character in string"))
                (t (incf pos)))))
      ;; Slow path: an escape at POS.  The text goes into a string of our own
      ;; (on modus a WRITE-CHAR to a string stream costs most of a
      ;; microsecond), doubled when full.
      (let* ((out (make-string (max 16 (* 2 (- pos start)))))
             (o (- pos start)))
        (declare (type (simple-array character (*)) out) (fixnum o))
        (replace out s :start2 start :end2 pos)
        (macrolet ((emit (ch)
                     `(let ((ch ,ch))
                        (when (= o (length out))
                          (let ((new (make-string (* 2 o))))
                            (replace new out)
                            (setq out new)))
                        (setf (schar out o) ch)
                        (incf o))))
          (loop
            (when (>= pos end) (%parse-fail start "unterminated string"))
            (let ((c (schar s pos)))
              (incf pos)
              (cond
                ((char= c #\") (return))
                ((< (char-code c) #x20) (%parse-fail (1- pos) "control character in string"))
                ((char/= c #\\) (emit c))
                (t
                 (when (>= pos end) (%parse-fail pos "truncated escape"))
                 (let ((e (schar s pos)))
                   (incf pos)
                   (case e
                     (#\" (emit #\"))
                     (#\\ (emit #\\))
                     (#\/ (emit #\/))
                     (#\b (emit (code-char 8)))
                     (#\f (emit (code-char 12)))
                     (#\n (emit (code-char 10)))
                     (#\r (emit (code-char 13)))
                     (#\t (emit (code-char 9)))
                     (#\u
                      (let ((at (- pos 2)) (code 0))
                        (multiple-value-setq (code pos) (%p-hex4 s pos end))
                        ;; A high surrogate must be followed by \u and a low
                        ;; surrogate (together one character, U+10000..U+10FFFF);
                        ;; any other surrogate is an error, so every string read
                        ;; is valid Unicode and encodes to UTF-8.  (jzon keeps a
                        ;; lone LOW surrogate, and combines pairs with LOGIOR,
                        ;; which drops planes 2-16.)
                        (cond
                          ((<= #xD800 code #xDBFF)
                           (unless (and (< (+ pos 1) end)
                                        (char= (schar s pos) #\\)
                                        (char= (schar s (1+ pos)) #\u))
                             (%parse-fail at "lone surrogate"))
                           (multiple-value-bind (lo p) (%p-hex4 s (+ pos 2) end)
                             (setq pos p)
                             (unless (<= #xDC00 lo #xDFFF)
                               (%parse-fail at "lone surrogate"))
                             (setq code (+ #x10000 (ash (- code #xD800) 10) (- lo #xDC00)))))
                          ((<= #xDC00 code #xDFFF)
                           (%parse-fail at "lone surrogate")))
                        (emit (code-char code))))
                     (t (%parse-fail (1- pos) "bad escape \\~A" e)))))))))
        (values (subseq out 0 o) pos)))))

(defun %p-digits (s pos end)
  "[0-9]+ at POS: (values integer count new-pos)."
  (%with-text (s pos end)
    (let ((v 0) (n 0))
      (declare (fixnum n))
      (loop while (and (< pos end) (char<= #\0 (schar s pos) #\9)) do
        (setq v (+ (* v 10) (- (char-code (schar s pos)) 48)))
        (incf n) (incf pos))
      (values v n pos))))

(defun %p-number (s pos end)
  (%with-text (s pos end)
    (let ((start pos) (neg nil))
      (declare (fixnum start))
      (when (char= (schar s pos) #\-) (setq neg t) (incf pos))
      (when (or (>= pos end) (not (char<= #\0 (schar s pos) #\9)))
        (%parse-fail start "bad number"))
      (when (and (char= (schar s pos) #\0) (< (1+ pos) end)
                 (char<= #\0 (schar s (1+ pos)) #\9))
        (%parse-fail start "leading zero in number"))
      (multiple-value-bind (int nint p) (%p-digits s pos end)
        (setq pos p)
        (let ((frac 0) (nfrac 0) (exp 0) (floatp nil))
          (when (and (< pos end) (char= (schar s pos) #\.))
            (setq floatp t)
            (multiple-value-setq (frac nfrac pos) (%p-digits s (1+ pos) end))
            (when (zerop nfrac) (%parse-fail start "bad number")))
          (when (and (< pos end) (let ((c (schar s pos))) (or (char= c #\e) (char= c #\E))))
            (incf pos) (setq floatp t)
            (let ((eneg nil))
              (when (< pos end)
                (case (schar s pos)
                  (#\- (setq eneg t) (incf pos))
                  (#\+ (incf pos))))
              (multiple-value-bind (e ne p) (%p-digits s pos end)
                (setq pos p)
                (when (zerop ne) (%parse-fail start "bad number"))
                (setq exp (if eneg (- e) e)))))
          (when (and (< pos end)
                     (let ((c (schar s pos)))
                       (not (or (%ws-p c) (char= c #\,) (char= c #\]) (char= c #\})))))
            (%parse-fail pos "bad number"))
          (values
           (if (not floatp)
               ;; "-0" is negative zero to jzon, which no integer is.
               (cond ((not neg) int) ((zerop int) -0d0) (t (- int)))
               (let ((d (%decimal-double neg (+ (* int (expt 10 nfrac)) frac)
                                         (+ nint nfrac) (- exp nfrac))))
                 (if (eq d :overflow)
                     (%parse-fail start "number out of double-float range")
                     d)))
           pos))))))

(defun parse (in &key (max-depth 128) (object-type :hash-table)
                      (true t) (false nil) (null 'null) (start 0) end)
  "Read one JSON value from IN -- a string, a (vector (unsigned-byte 8)) of
   UTF-8, a character or binary stream, or a pathname.  See the file header for
   the mapping; OBJECT-TYPE is :HASH-TABLE (default) or :ALIST, and TRUE /
   FALSE / NULL are the values those literals read as.  MAX-DEPTH bounds the
   nesting of arrays and objects (NIL = no bound).  START and END select part
   of a string or octet vector (a frame inside a larger buffer); error
   positions count from START.  Signals JSON-PARSE-ERROR."
  (let* ((s (%input-string in start end))
         (end (length s))
         (ctx (vector true false null (eq object-type :alist)
                      (or max-depth most-positive-fixnum))))
    (multiple-value-bind (v pos) (%p-value s 0 end ctx 0)
      (setq pos (%skip-ws s pos end))
      (when (< pos end) (%parse-fail pos "content after the JSON value"))
      v)))
