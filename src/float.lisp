;;;; float.lisp — floats to the shortest JSON text that reads back the same
;;;; float, and decimal JSON numbers to correctly rounded doubles.
;;;;
;;;; Both directions are EXACT rational arithmetic rather than a port of
;;;; Schubfach / Eisel-Lemire: the digits are the shortest that round-trip,
;;;; chosen as the closest at that length, which is what those algorithms
;;;; produce, and the rounding is whatever FLOAT of a rational gives (correct
;;;; rounding).  Slower per number than the specialised algorithms, which does
;;;; not matter for the JSON this stack moves (mostly strings and integers);
;;;; small and obviously right does.

(in-package #:json-simple)

(defun %expt10 (k)
  "10^K as an exact rational, for any integer K."
  (if (>= k 0) (expt 10 k) (/ 1 (expt 10 (- k)))))

(defun %floor-log2 (r)
  "The integer E with 2^E <= R < 2^(E+1), for a positive rational R."
  (let ((e (- (integer-length (numerator r)) (integer-length (denominator r)))))
    ;; integer-length difference is E or E+1.
    (if (< r (if (>= e 0) (expt 2 e) (/ 1 (expt 2 (- e))))) (1- e) e)))

(defun %floor-log10 (r)
  "The integer E with 10^E <= R < 10^(E+1), for a positive rational R,
   estimated from the binary exponent and corrected exactly."
  (let ((e (floor (* (%floor-log2 r) 30103) 100000)))
    (loop while (< r (%expt10 e)) do (decf e))
    (loop while (>= r (%expt10 (1+ e))) do (incf e))
    e))

(defun %rounding-interval (x)
  "For a positive finite float X = M x 2^K: (values LOW HIGH INCLUSIVE), the
   exact rationals bounding every real number that rounds to X under IEEE
   round-to-nearest-even, and whether the bounds themselves round to X (they
   do when M is even).  The gap below is half the usual when X is a power of
   two above the smallest normal.  Pure rational arithmetic: no conversion
   back to a float, which some hosts get wrong for subnormals."
  (multiple-value-bind (m k) (integer-decode-float x)
    (let* ((p (float-digits x))
           (ulp (expt 2 k))
           (half (/ ulp 2))
           (r (* m ulp))
           (low-half (if (and (= m (expt 2 (1- p)))
                              (> k (nth-value 1 (integer-decode-float
                                                 (if (typep x 'double-float)
                                                     least-positive-normalized-double-float
                                                     least-positive-normalized-single-float)))))
                         (/ half 2)
                         half)))
      (values (- r low-half) (+ r half) (evenp m)))))

(defun %shortest-digits-reference (x)
  "For a positive finite float X: (values DIGITS E10), DIGITS the shortest
   decimal digit string (no trailing zeros, at least one digit) such that
   D.IGITS x 10^E10 reads back as X, the closest such at that length.  The
   definition, in exact rationals; %SHORTEST-DIGITS computes the same answer
   with integers and is what the writer uses (the tests compare the two)."
  (let* ((r (rational x))
         (e10 (%floor-log10 r))
         (max-n (if (typep x 'double-float) 17 9)))
    (multiple-value-bind (low high inclusive) (%rounding-interval x)
      (loop for n from 1 to max-n do
        (let* ((q (round (* r (%expt10 (- (1- n) e10)))))
               (ee e10))
          ;; Rounding up can carry into an extra digit (9.99.. -> 10.0..).
          (when (= q (expt 10 n))
            (setq q (expt 10 (1- n)) ee (1+ e10)))
          (let ((cand (* q (%expt10 (- ee (1- n))))))
            (when (if inclusive (<= low cand high) (< low cand high))
              (let* ((s (princ-to-string q))
                     (end (length s)))
                (loop while (and (> end 1) (char= (char s (1- end)) #\0)) do (decf end))
                (return-from %shortest-digits-reference (values (subseq s 0 end) ee))))))))
    ;; Unreachable for IEEE floats (17 / 9 digits always round-trip).
    (error 'json-write-error :format-control "cannot print float ~S" :format-arguments (list x))))

;;; The writer's digit generator.  The same answer as
;;; %SHORTEST-DIGITS-REFERENCE, one digit at a time with integers only
;;; (Steele & White / Burger & Dybvig): X = R/S units of its first digit, and
;;; the rounding interval's two half-widths are MM below and MP above, in the
;;; same units.  Each step multiplies R, MM and MP by 10 and takes a digit.
;;; Where the reference rounds to the closest N-digit decimal and asks whether
;;; it lies in the interval, this asks the same of the two candidates either
;;; side of X.  For doubles from about 0.01 up to 2^53 every number here stays
;;; below 2^61 -- fixnums, no bignum or rational arithmetic -- and outside that
;;; range the same code runs on bignums.

(defun %shortest-digits (x)
  "For a positive finite float X: (values DIGITS E10), as
   %SHORTEST-DIGITS-REFERENCE."
  (multiple-value-bind (m k) (integer-decode-float x)
    (let* ((p (float-digits x))
           ;; At a power of two above the smallest normal the gap below is
           ;; half the gap above: count in quarter-units there.
           (boundary (and (= m (ash 1 (1- p)))
                          (> k (nth-value 1 (integer-decode-float
                                             (if (typep x 'double-float)
                                                 least-positive-normalized-double-float
                                                 least-positive-normalized-single-float))))))
           (shift (if boundary 2 1))
           (r (ash m shift)) (mp (if boundary 2 1)) (mm 1) (s 1)
           (ke (- k shift))
           ;; floor(log10 X), estimated from the binary exponent; fixed below.
           (e10 (floor (* (+ (integer-length m) k -1) 30103) 100000)))
      ;; X = R x 2^KE; make it R/S.
      (if (>= ke 0)
          (setq r (ash r ke) mp (ash mp ke) mm (ash mm ke))
          (setq s (ash 1 (- ke))))
      ;; Divide by 10^(E10+1), so that 1/10 <= R/S < 1.
      (let ((j (1+ e10)))
        (if (>= j 0)
            (setq s (* s (expt 10 j)))
            (let ((f (expt 10 (- j)))) (setq r (* r f) mp (* mp f) mm (* mm f)))))
      (loop while (>= r s) do (setq s (* s 10)) (incf e10))
      (loop while (< (* r 10) s) do (setq r (* r 10) mp (* mp 10) mm (* mm 10)) (decf e10))
      (let ((buf (make-string 20)) (n 0) (inclusive (evenp m)))
        (loop
          (setq r (* r 10) mp (* mp 10) mm (* mm 10))
          (multiple-value-bind (d rem) (floor r s)
            (setq r rem)
            (let* ((twice (* 2 r))
                   ;; The closest candidate (ties to an even last digit), and
                   ;; whether it lies in the interval.
                   (up (or (> twice s) (and (= twice s) (oddp d))))
                   (in (if up
                           (if inclusive (<= (- s r) mp) (< (- s r) mp))
                           (if inclusive (<= r mm) (< r mm)))))
              (setf (char buf n) (code-char (+ 48 d)))
              (incf n)
              (when in
                (when up
                  ;; Add one at the last digit, carrying through nines.
                  (let ((i (1- n)))
                    (loop while (and (>= i 0) (char= (char buf i) #\9)) do
                      (setf (char buf i) #\0) (decf i))
                    (if (< i 0)
                        (return-from %shortest-digits (values "1" (1+ e10)))
                        (setf (char buf i) (code-char (1+ (char-code (char buf i))))))))
                (loop while (and (> n 1) (char= (char buf (1- n)) #\0)) do (decf n))
                (return-from %shortest-digits (values (subseq buf 0 n) e10))))))))))

(defun %float-text (x)
  "X (a float) as jzon writes it: plain decimal when its decimal exponent is in
   [-3, 7) -- 100.0, 0.0012 -- otherwise d.ddde<exp> -- 1.0e7, 2.5e-10.  Zero
   is 0.0 or -0.0."
  (let ((neg (minusp (float-sign x))))
    (if (zerop x)
        (if neg "-0.0" "0.0")
        (multiple-value-bind (d e) (%shortest-digits (abs x))
          (let ((n (length d)))
            (concatenate
             'string
             (if neg "-" "")
             (cond
               ((and (>= e 0) (< e 7))
                (if (> n (1+ e))
                    (concatenate 'string (subseq d 0 (1+ e)) "." (subseq d (1+ e)))
                    (concatenate 'string d (make-string (- (1+ e) n) :initial-element #\0) ".0")))
               ((and (< e 0) (>= e -3))
                (concatenate 'string "0." (make-string (- (- e) 1) :initial-element #\0) d))
               (t
                (concatenate 'string (subseq d 0 1) "." (if (> n 1) (subseq d 1) "0")
                             "e" (princ-to-string e))))))))))

(defun %rational-double (r)
  "The double nearest the positive rational R (below the largest double), ties
   to even; 0d0 when R rounds to zero.  Done here because CL:FLOAT need not be
   correctly rounded and is not everywhere: SBCL 2.2.9 misrounds subnormals and
   reads 4.9e-324 as 0.  Builds the result only from an integer below 2^54 by
   SCALE-FLOAT to a normal double and, for subnormals, one exact multiply."
  ;; E: the exponent of R's last significant bit -- 52 below its leading bit,
  ;; or the subnormal floor 2^-1074.
  (let* ((e (max (- (%floor-log2 r) 52) -1074))
         (m (round (* r (if (>= e 0) (/ 1 (expt 2 e)) (expt 2 (- e)))))))   ; ties to even
    (if (>= e -1022)
        (scale-float (float m 1d0) e)
        ;; M x 2^E is exactly representable; get there from a normal double.
        (* (scale-float (float m 1d0) (+ e 1074)) least-positive-double-float))))

(defparameter +exact-powers-of-ten+
  (let ((v (make-array 23)))
    ;; 10^i = 5^i x 2^i, and 5^22 < 2^53: every entry is an exact double.
    (dotimes (i 23 v) (setf (svref v i) (scale-float (float (expt 5 i) 1d0) i))))
  "10^0 .. 10^22 as doubles, all exact.")

(defun %decimal-double (negative mantissa ndigits exponent)
  "MANTISSA x 10^EXPONENT as a correctly rounded double, negated when NEGATIVE,
   or :OVERFLOW when it is out of range.  jzon's range rules: a value up to one
   unit past the largest double reads as the largest double, anything bigger is
   an error, and so is a nonzero value that rounds to zero.  NDIGITS is
   MANTISSA's decimal length, used to refuse absurd exponents before computing
   (EXPT 10 ...) -- \"1e999999999\" must not allocate a gigabyte."
  (let ((mag (+ ndigits exponent)))
    (cond
      ((zerop mantissa) (if negative -0d0 0d0))
      ((and (< mantissa #.(expt 2 53)) (<= -22 exponent 22))
       ;; Clinger's fast path: the mantissa and 10^|EXPONENT| are both exact
       ;; doubles, so one IEEE multiply or divide is the correctly rounded
       ;; answer.
       (let* ((m (float mantissa 1d0))
              (p (svref +exact-powers-of-ten+ (abs exponent)))
              (d (if (minusp exponent) (/ m p) (* m p))))
         (if negative (- d) d)))
      ((or (> mag 310) (< mag -330)) :overflow)
      (t
       (let ((r (* mantissa (%expt10 exponent))))
         (if (>= r most-positive-double-float)
             ;; In rationals: a double operand would turn R into a double first.
             (if (< r (+ (rational most-positive-double-float) (expt 2 971)))
                 (if negative (- most-positive-double-float) most-positive-double-float)
                 :overflow)
             (let ((d (%rational-double r)))
               (cond ((zerop d) :overflow)
                     (negative (- d))
                     (t d)))))))))
