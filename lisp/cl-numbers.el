;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 12, Numbers.

(IN-PACKAGE "EMACS-CL")

;;; System Class NUMBER
;;; System Class COMPLEX
;;; System Class REAL
;;; System Class FLOAT
;;; Type SHORT-FLOAT, SINGLE-FLOAT, DOUBLE-FLOAT, LONG-FLOAT
;;; System Class RATIONAL
;;; System Class RATIO
;;; System Class INTEGER
;;; Type SIGNED-BYTE
;;; Type UNSIGNED-BYTE
;;; Type Specifier MOD
;;; Type BIT
;;; Type FIXNUM
;;; Type BIGNUM

(define-storage-layout ratio (num den))

(define-storage-layout complex (real imag))

(define-storage-layout random-state (s1 s2))

;;; Integers of any size and floats are represented by Emacs Lisp integers
;;; and floats, for which Emacs Lisp arithmetic has the right semantics.
;;; Only ratios and complex numbers need more.

;;; Emacs refuses to make integers with more than 65536 bits by default.
(setq integer-width (max integer-width (ash 1 24)))

(defmacro truth (form)
  "Turn an Emacs Lisp boolean into a Common Lisp one."
  `(if ,form 'T nil))

(defun check-number (object)
  (unless (NUMBERP object)
    (type-error object 'NUMBER)))

(defun check-real (object)
  (unless (REALP object)
    (type-error object 'REAL)))

(defun check-rational (object)
  (unless (RATIONALP object)
    (type-error object 'RATIONAL)))

(defun check-integer (object)
  (unless (integerp object)
    (type-error object 'INTEGER)))

(defun check-float (object)
  (unless (floatp object)
    (type-error object 'FLOAT)))

(defun arithmetic-error (condition operation &rest operands)
  (ERROR condition (kw OPERATION) operation (kw OPERANDS) operands))

(defun float-finite-p (float)
  (and (< float 1.0e+INF) (> float -1.0e+INF)))

(defun compare-ratios (function x y)
  "Call FUNCTION, an Emacs Lisp comparison, with two numbers that compare
like the reals X and Y."
  (check-real x)
  (check-real y)
  (cond
    ;; Any finite number compares alike with an infinity or a NaN.
    ((and (floatp x) (not (float-finite-p x)))
     (funcall function x 0))
    ((and (floatp y) (not (float-finite-p y)))
     (funcall function 0 y))
    (t
     (let ((x (RATIONAL x))
	   (y (RATIONAL y)))
       (funcall function
		(* (NUMERATOR x) (DENOMINATOR y))
		(* (NUMERATOR y) (DENOMINATOR x)))))))

(defun cl:= (number &rest numbers)
  (if (and numbers (null (cdr numbers))
	   (numberp number) (numberp (car numbers)))
      (truth (= number (car numbers)))
      (check-number number)
      (truth (every (lambda (n) (binary= number n)) numbers))))

(defun binary= (num1 num2)
  (cond
    ((and (numberp num1) (numberp num2))
     (truth (= num1 num2)))
    ((or (COMPLEXP num1) (COMPLEXP num2))
     (check-number num1)
     (check-number num2)
     (and (binary= (REALPART num1) (REALPART num2))
	  (binary= (IMAGPART num1) (IMAGPART num2))))
    (t
     (check-number num1)
     (check-number num2)
     (truth (compare-ratios #'= num1 num2)))))

(defun cl:/= (number &rest numbers)
  (check-number number)
  (let ((result 'T))
    (while (and numbers result)
      (when (some (lambda (num) (binary= number num)) numbers)
	(setq result nil))
      (setq number (pop numbers)))
    result))

(defun monotonic-p (function number numbers)
  "Whether the binary comparison FUNCTION holds between all neighbours."
  (check-real number)
  (while (and numbers (funcall function number (first numbers)))
    (setq number (pop numbers)))
  (null numbers))

;; Most calls, such as those by SORT, have two numbers of the host.
(defmacro defun-comparison (name operator function)
  "Define the comparison NAME of any number of numbers.
OPERATOR compares two numbers of the host, and FUNCTION any two."
  `(defun ,name (number &rest numbers)
     (if (and numbers (null (cdr numbers))
	      (numberp number) (numberp (car numbers)))
	 (truth (,operator number (car numbers)))
	 (truth (monotonic-p ,function number numbers)))))

(defun-comparison cl:< < #'binary<)

(defun binary< (num1 num2)
  (if (and (numberp num1) (numberp num2))
      (truth (< num1 num2))
      (truth (compare-ratios #'< num1 num2))))

(defun-comparison cl:> > (lambda (x y) (binary< y x)))

(defun-comparison cl:<= <= #'binary<=)

(defun binary<= (num1 num2)
  (if (and (numberp num1) (numberp num2))
      (truth (<= num1 num2))
      (truth (compare-ratios #'<= num1 num2))))

(defun-comparison cl:>= >= (lambda (x y) (binary<= y x)))

(defun MAX (number &rest numbers)
  (check-real number)
  (dolist (num numbers number)
    (when (binary< number num)
      (setq number num))))

(defun MIN (number &rest numbers)
  (check-real number)
  (dolist (num numbers number)
    (when (binary< num number)
      (setq number num))))

(defun MINUSP (num)
  (cond
    ((numberp num)
     (truth (< num 0)))
    (t
     (check-real num)
     (truth (< (ratio-num num) 0)))))

(defun PLUSP (num)
  (cond
    ((numberp num)
     (truth (> num 0)))
    (t
     (check-real num)
     (truth (> (ratio-num num) 0)))))

(defun ZEROP (num)
  (cond
    ((numberp num)
     (truth (= num 0)))
    ((COMPLEXP num)
     (and (ZEROP (REALPART num)) (ZEROP (IMAGPART num))))
    (t
     (check-number num)
     nil)))

(defun scale-integer (integer exponent)
  "The float nearest to INTEGER * 2^EXPONENT."
  (if (minusp exponent)
      (ratio-float integer (ash 1 (- exponent)))
      (FLOAT (ash integer exponent))))

(defun float-parts (float)
  "A cons of integers N and E so that the absolute value of FLOAT is N * 2^E."
  (unless (float-finite-p float)
    (arithmetic-error 'FLOATING-POINT-INVALID-OPERATION 'RATIONAL float))
  (if (= float 0)
      (cons 0 0)
      (let ((exponent (max -1074 (- (cdr (frexp float)) 53))))
	(cons (truncate (ldexp (abs float) (- exponent))) exponent))))

(defun signed-float-parts (float)
  (let ((parts (float-parts float)))
    (when (< float 0)
      (setcar parts (- (car parts))))
    parts))

(defun divide (function number divisor)
  "Return the quotient, rounded to an integer by FUNCTION, and the remainder.
FUNCTION is an Emacs Lisp function like `floor'."
  (cond
    ((and (integerp number) (integerp divisor))
     (when (eq divisor 0)
       (arithmetic-error 'DIVISION-BY-ZERO '/ number divisor))
     (let ((quotient (funcall function number divisor)))
       (cl:values quotient (- number (* quotient divisor)))))
    ((and (floatp number) (or (eq divisor 1) (eql divisor 1.0)))
     (unless (float-finite-p number)
       (arithmetic-error 'FLOATING-POINT-INVALID-OPERATION '/ number divisor))
     (let ((quotient (funcall function number)))
       (cl:values quotient (- number quotient))))
    ((or (floatp number) (floatp divisor))
     (setq number (FLOAT number)
	   divisor (FLOAT divisor))
     (when (= divisor 0)
       (arithmetic-error 'DIVISION-BY-ZERO '/ number divisor))
     ;; Work on integers, so that the result is exact however large the
     ;; quotient is.
     (let* ((n (signed-float-parts number))
	    (d (signed-float-parts divisor))
	    (exponent (min (cdr n) (cdr d)))
	    (n (ash (car n) (- (cdr n) exponent)))
	    (d (ash (car d) (- (cdr d) exponent)))
	    (quotient (funcall function n d)))
       (cl:values quotient
		  (scale-integer (- n (* quotient d)) exponent))))
    (t
     (check-real number)
     (check-real divisor)
     (when (eq divisor 0)
       (arithmetic-error 'DIVISION-BY-ZERO '/ number divisor))
     (let ((quotient (funcall function
			      (* (NUMERATOR number) (DENOMINATOR divisor))
			      (* (DENOMINATOR number) (NUMERATOR divisor)))))
       (cl:values quotient
		  (binary- number (binary* quotient divisor)))))))

(defun divide-to-float (function number divisor)
  (MULTIPLE-VALUE-BIND (quotient remainder) (divide function number divisor)
    (cl:values (FLOAT quotient) remainder)))

(defun FLOOR (number &optional divisor)
  (divide #'floor number (or divisor 1)))

(defun FFLOOR (number &optional divisor)
  (divide-to-float #'floor number (or divisor 1)))

(defun CEILING (number &optional divisor)
  (divide #'ceiling number (or divisor 1)))

(defun FCEILING (number &optional divisor)
  (divide-to-float #'ceiling number (or divisor 1)))

(defun TRUNCATE (number &optional divisor)
  (divide #'truncate number (or divisor 1)))

(defun FTRUNCATE (number &optional divisor)
  (divide-to-float #'truncate number (or divisor 1)))

(defun ROUND (number &optional divisor)
  (divide #'round number (or divisor 1)))

(defun FROUND (number &optional divisor)
  (divide-to-float #'round number (or divisor 1)))

(DEFCONSTANT PI 3.141592653589793)

;;; Functions of floats which Emacs Lisp doesn't have.

(defun real-expm1 (x)
  "e^X - 1, accurate for small X."
  (let ((y (exp x)))
    (cond
      ((= y 1.0)		x)
      ((> (abs x) 1.0)		(- y 1.0))
      (t			(/ (* (- y 1.0) x) (log y))))))

(defun real-log1p (x)
  "The logarithm of 1 + X, accurate for small X."
  (let ((y (+ 1.0 x)))
    (if (= y 1.0)
	x
	(/ (* (log y) x) (- y 1.0)))))

(defun real-sinh (x)
  (if (< (abs x) 1.0)
      (let ((y (real-expm1 x)))
	(* 0.5 (+ y (/ y (+ y 1.0)))))
      (* 0.5 (- (exp x) (exp (- x))))))

(defun real-cosh (x)
  (* 0.5 (+ (exp x) (exp (- x)))))

(defun real-tanh (x)
  (if (> (abs x) 22.0)
      (copysign 1.0 x)
      (let ((y (real-expm1 (* 2.0 x))))
	(/ y (+ y 2.0)))))

(defun real-asinh (x)
  (let ((y (abs x)))
    (copysign (if (> y 1e8)
		  (+ (log y) (log 2.0))
		  (real-log1p
		   (+ y (/ (* y y) (+ 1.0 (sqrt (+ 1.0 (* y y))))))))
	      x)))

(defun real-acosh (x)
  (if (> x 1e8)
      (+ (log x) (log 2.0))
      (let ((y (- x 1.0)))
	(real-log1p (+ y (sqrt (+ (* 2.0 y) (* y y))))))))

(defun real-atanh (x)
  (let ((y (abs x)))
    (copysign (* 0.5 (real-log1p (/ (* 2.0 y) (- 1.0 y)))) x)))

(defun real-hypot (x y)
  (let* ((x (abs x))
	 (y (abs y))
	 (large (max x y)))
    (if (or (= large 0) (not (float-finite-p large)))
	large
	(let ((ratio (/ (min x y) large)))
	  (* large (sqrt (+ 1.0 (* ratio ratio))))))))

(defun check-range (result operation &rest operands)
  "Signal an error if RESULT, which can't be zero mathematically, has
overflowed or underflowed.  Return RESULT."
  (cond
    ((= result 0)
     (apply #'arithmetic-error 'FLOATING-POINT-UNDERFLOW operation operands))
    ((and (= (abs result) 1.0e+INF)
	  (every (lambda (x) (or (not (floatp x)) (float-finite-p x)))
		 operands))
     (apply #'arithmetic-error 'FLOATING-POINT-OVERFLOW operation operands)))
  result)

(defmacro define-float-function (name real-form real-part imaginary-part)
  "Define a function of X.  The forms for a complex X refer to its parts
as A and B."
  `(defun ,name (x)
     (cond
       ((REALP x)
	(setq x (FLOAT x))
	,real-form)
       ((COMPLEXP x)
	(let ((a (FLOAT (complex-real x)))
	      (b (FLOAT (complex-imag x))))
	  (vector 'COMPLEX ,real-part ,imaginary-part)))
       (t
	(type-error x 'NUMBER)))))

(define-float-function SIN (sin x)
  (* (sin a) (real-cosh b))
  (* (cos a) (real-sinh b)))

(define-float-function COS (cos x)
  (* (cos a) (real-cosh b))
  (- (* (sin a) (real-sinh b))))

(define-float-function TAN (tan x)
  (if (> (abs b) 22.0)
      (/ (* 2.0 (sin (* 2.0 a))) (exp (* 2.0 (abs b))))
      (/ (sin (* 2.0 a)) (+ (cos (* 2.0 a)) (real-cosh (* 2.0 b)))))
  (if (> (abs b) 22.0)
      (copysign 1.0 b)
      (/ (real-sinh (* 2.0 b)) (+ (cos (* 2.0 a)) (real-cosh (* 2.0 b))))))

(define-float-function SINH (real-sinh x)
  (* (real-sinh a) (cos b))
  (* (real-cosh a) (sin b)))

(define-float-function COSH (real-cosh x)
  (* (real-cosh a) (cos b))
  (* (real-sinh a) (sin b)))

(define-float-function TANH (real-tanh x)
  (if (> (abs a) 22.0)
      (copysign 1.0 a)
      (/ (real-sinh (* 2.0 a)) (+ (real-cosh (* 2.0 a)) (cos (* 2.0 b)))))
  (if (> (abs a) 22.0)
      (/ (* 2.0 (sin (* 2.0 b))) (exp (* 2.0 (abs a))))
      (/ (sin (* 2.0 b)) (+ (real-cosh (* 2.0 a)) (cos (* 2.0 b))))))

(define-float-function EXP (check-range (exp x) 'EXP x)
  (* (exp a) (cos b))
  (* (exp a) (sin b)))

;;; The inverse functions of complex numbers, and of reals whose result is
;;; complex, use the formulas in W. Kahan, "Branch Cuts for Complex
;;; Elementary Functions", which are accurate and agree with the standard
;;; on the branch cuts.

(defun complex-asin (x)
  (let ((y (SQRT (binary- 1 x)))
	(z (SQRT (binary+ 1 x))))
    (vector 'COMPLEX
	    (atan (FLOAT (REALPART x)) (FLOAT (REALPART (binary* y z))))
	    (real-asinh (FLOAT (IMAGPART (binary* (CONJUGATE y) z)))))))

(defun complex-acos (x)
  (let ((y (SQRT (binary- 1 x)))
	(z (SQRT (binary+ 1 x))))
    (vector 'COMPLEX
	    (* 2.0 (atan (FLOAT (REALPART y)) (FLOAT (REALPART z))))
	    (real-asinh (FLOAT (IMAGPART (binary* (CONJUGATE z) y)))))))

(defun complex-acosh (x)
  (let ((y (SQRT (binary- x 1)))
	(z (SQRT (binary+ x 1))))
    (vector 'COMPLEX
	    (real-asinh (FLOAT (REALPART (binary* (CONJUGATE y) z))))
	    (* 2.0 (atan (FLOAT (IMAGPART y)) (FLOAT (REALPART z)))))))

(defun complex-atanh (x)
  (let ((y (binary* 0.5 (binary- (LOG (binary+ 1 x)) (LOG (binary- 1 x))))))
    (vector 'COMPLEX (FLOAT (REALPART y)) (FLOAT (IMAGPART y)))))

(defun times-i (x)
  (vector 'COMPLEX (- (FLOAT (IMAGPART x))) (FLOAT (REALPART x))))

(defun divide-by-i (x)
  (vector 'COMPLEX (complex-imag x) (- (complex-real x))))

(defun ASIN (x)
  (check-number x)
  (if (and (REALP x) (binary<= -1 x) (binary<= x 1))
      (asin (FLOAT x))
      (complex-asin x)))

(defun ACOS (x)
  (check-number x)
  (if (and (REALP x) (binary<= -1 x) (binary<= x 1))
      (acos (FLOAT x))
      (complex-acos x)))

(defun ATAN (y &rest x)
  (cond
    (x
     (when (rest x)
       (ERROR 'PROGRAM-ERROR))
     (check-real y)
     (check-real (first x))
     (atan (FLOAT y) (FLOAT (first x))))
    ((REALP y)
     (atan (FLOAT y)))
    (t
     (check-number y)
     (divide-by-i (complex-atanh (times-i y))))))

(defun ASINH (x)
  (check-number x)
  (if (REALP x)
      (real-asinh (FLOAT x))
      (divide-by-i (complex-asin (times-i x)))))

(defun ACOSH (x)
  (check-number x)
  (if (and (REALP x) (binary<= 1 x))
      (real-acosh (FLOAT x))
      (complex-acosh x)))

(defun ATANH (x)
  (check-number x)
  (if (and (REALP x) (binary< -1 x) (binary< x 1))
      (real-atanh (FLOAT x))
      (complex-atanh x)))

(defun cl:* (&rest numbers)
  (let ((product (if numbers (pop numbers) 1)))
    (unless (numberp product)
      (check-number product))
    (dolist (num numbers product)
      (setq product (binary* product num)))))

(defun binary* (x y)
  (cond
    ((and (numberp x) (numberp y))
     (* x y))
    ((COMPLEXP x)
     (check-number y)
     (let ((rx (complex-real x))
	   (ix (complex-imag x)))
       (if (COMPLEXP y)
	   (let ((ry (complex-real y))
		 (iy (complex-imag y)))
	     (COMPLEX (binary- (binary* rx ry) (binary* ix iy))
		      (binary+ (binary* rx iy) (binary* ix ry))))
	   (COMPLEX (binary* rx y) (binary* ix y)))))
    ((COMPLEXP y)
     (check-number x)
     (binary* y x))
    ((floatp x)
     (check-number y)
     (* x (FLOAT y)))
    ((floatp y)
     (check-number x)
     (* (FLOAT x) y))
    (t
     (check-number x)
     (check-number y)
     (make-ratio (* (NUMERATOR x) (NUMERATOR y))
		 (* (DENOMINATOR x) (DENOMINATOR y))))))

(defun cl:+ (&rest numbers)
  (let ((sum (if numbers (pop numbers) 0)))
    (unless (numberp sum)
      (check-number sum))
    (dolist (num numbers sum)
      (setq sum (binary+ sum num)))))

(defun binary+ (x y)
  (cond
    ((and (numberp x) (numberp y))
     (+ x y))
    ((or (COMPLEXP x) (COMPLEXP y))
     (check-number x)
     (check-number y)
     (COMPLEX (binary+ (REALPART x) (REALPART y))
	      (binary+ (IMAGPART x) (IMAGPART y))))
    ((floatp x)
     (check-number y)
     (+ x (FLOAT y)))
    ((floatp y)
     (check-number x)
     (+ (FLOAT x) y))
    (t
     (check-number x)
     (check-number y)
     (make-ratio (+ (* (NUMERATOR x) (DENOMINATOR y))
		    (* (DENOMINATOR x) (NUMERATOR y)))
		 (* (DENOMINATOR x) (DENOMINATOR y))))))

(defun cl:- (number &rest numbers)
  (cond
    ((null numbers)
     (cond
       ((numberp number)
	(- number))
       ((ratiop number)
	(vector 'RATIO (- (ratio-num number)) (ratio-den number)))
       (t
	(check-number number)
	(vector 'COMPLEX (cl:- (complex-real number))
			 (cl:- (complex-imag number))))))
    (t
     (dolist (num numbers number)
       (setq number (binary- number num))))))

(defun binary- (x y)
  (if (and (numberp x) (numberp y))
      (- x y)
      (binary+ x (cl:- y))))

(defun cl:/ (number &rest numbers)
  (if (null numbers)
      (binary/ 1 number)
      (dolist (num numbers number)
	(setq number (binary/ number num)))))

(defun binary/ (x y)
  (check-number x)
  (check-number y)
  (cond
    ((and (integerp x) (integerp y))
     (make-ratio x y))
    ((COMPLEXP y)
     (let* ((ry (complex-real y))
	    (iy (complex-imag y))
	    (numerator (binary* x (CONJUGATE y)))
	    (divisor (binary+ (binary* ry ry) (binary* iy iy))))
       (COMPLEX (binary/ (REALPART numerator) divisor)
		(binary/ (IMAGPART numerator) divisor))))
    ((COMPLEXP x)
     (COMPLEX (binary/ (complex-real x) y)
	      (binary/ (complex-imag x) y)))
    ((or (floatp x) (floatp y))
     (/ (FLOAT x) (FLOAT y)))
    (t
     (make-ratio (* (NUMERATOR x) (DENOMINATOR y))
		 (* (DENOMINATOR x) (NUMERATOR y))))))

(defun cl:1+ (number)
  (binary+ number 1))

(defun cl:1- (number)
  (binary- number 1))

(defun ABS (number)
  (cond
    ((numberp number)
     (abs number))
    ((ratiop number)
     (vector 'RATIO (abs (ratio-num number)) (ratio-den number)))
    (t
     (check-number number)
     (real-hypot (FLOAT (complex-real number))
		 (FLOAT (complex-imag number))))))

(defun EVENP (num)
  (unless (integerp num)
    (check-integer num))
  (truth (eq (logand num 1) 0)))

(defun ODDP (num)
  (unless (integerp num)
    (check-integer num))
  (truth (eq (logand num 1) 1)))

(defun EXPT (base power)
  (check-number base)
  (check-number power)
  (cond
    ((integerp power)
     (cond
       ((floatp base)
	(real-expt base (float power)))
       ((minusp power)
	(binary/ 1 (exact-expt base (- power))))
       (t
	(exact-expt base power))))
    ((and (REALP base) (REALP power)
	  (or (not (MINUSP base))
	      (= (FLOAT power) (ftruncate (FLOAT power)))))
     (real-expt (FLOAT base) (FLOAT power)))
    ((not (ZEROP base))
     (EXP (binary* power (LOG base))))
    ((PLUSP (REALPART power))
     (binary* base power))
    (t
     (arithmetic-error 'DIVISION-BY-ZERO 'EXPT base power))))

(defun real-expt (base power)
  (cond
    ((/= base 0)
     (check-range (expt base power) 'EXPT base power))
    ((< power 0)
     (arithmetic-error 'DIVISION-BY-ZERO 'EXPT base power))
    (t
     (expt base power))))

(defun exact-expt (base power)
  "Raise BASE to a nonnegative integer POWER by multiplication."
  (cond
    ((integerp base)
     (expt base power))
    ((ratiop base)
     (if (eq power 0)
	 1
	 (vector 'RATIO (expt (ratio-num base) power)
			(expt (ratio-den base) power))))
    (t
     (let ((result (COMPLEX (binary+ 1 (binary* 0 (REALPART base)))
			    (binary* 0 (IMAGPART base)))))
       (while (> power 0)
	 (when (eq (logand power 1) 1)
	   (setq result (binary* result base)))
	 (setq power (ash power -1))
	 (when (> power 0)
	   (setq base (binary* base base))))
       result))))

(defun GCD (&rest numbers)
  (let ((gcd 0))
    (dolist (num numbers gcd)
      (check-integer num)
      (setq gcd (binary-gcd gcd num)))))

(defun binary-gcd (x y)
  (while (not (eq y 0))
    (psetq y (% x y) x y))
  (abs x))

(defun increment-expansion (function place delta env)
  "Expand INCF or DECF with FUNCTION, whose name is a string, and DELTA."
  (MULTIPLE-VALUE-BIND (temps values variables setter getter)
      (GET-SETF-EXPANSION place env)
    (with-gensyms (temp)
      ;; DELTA is evaluated before PLACE is read.
      (let ((bindings (MAPCAR #'list temps values)))
	(unless (or (null delta) (numberp delta))
	  (setq bindings (append bindings `((,temp ,delta)))
		delta temp))
	`(LET* (,@bindings
		(,(first variables)
		 ,(if (memq delta '(nil 1))
		      `(,(INTERN (concat "1" function) *cl-package*) ,getter)
		      `(,(INTERN function *cl-package*) ,getter ,delta))))
	   ,setter)))))

(cl:defmacro INCF (place &optional delta &environment env)
  (increment-expansion "+" place delta env))

(cl:defmacro DECF (place &optional delta &environment env)
  (increment-expansion "-" place delta env))

(defun LCM (&rest numbers)
  (let ((lcm 1))
    (dolist (num numbers lcm)
      (check-integer num)
      (setq lcm (if (or (eq num 0) (eq lcm 0))
		    0
		    (abs (* lcm (/ num (binary-gcd lcm num)))))))))

(defun LOG (number &optional base)
  (check-number number)
  (cond
    ((null base)
     (natural-log number))
    ((ZEROP base)
     (if (and (RATIONALP number) (RATIONALP base)) 0 0.0))
    ((and (floatp number) (REALP base) (PLUSP number) (PLUSP base))
     (log number (FLOAT base)))
    ((and (integerp number) (integerp base) (< 0 number (ash 1 1000))
	  (< 0 base (ash 1 1000)))
     (log (float number) (float base)))
    (t
     (binary/ (natural-log number) (natural-log base)))))

(defun natural-log (number)
  (cond
    ((ZEROP number)
     (arithmetic-error 'DIVISION-BY-ZERO 'LOG number))
    ((COMPLEXP number)
     (vector 'COMPLEX (log (ABS number)) (PHASE number)))
    ((MINUSP number)
     (vector 'COMPLEX (natural-log (cl:- number)) PI))
    ((floatp number)
     (log number))
    ((ratiop number)
     (if (< -1000 (- (INTEGER-LENGTH (ratio-num number))
		     (INTEGER-LENGTH (ratio-den number)))
	    1000)
	 (log (FLOAT number))
	 (- (natural-log (ratio-num number))
	    (natural-log (ratio-den number)))))
    (t
     ;; The number may be too large for a float.
     (let ((shift (max 0 (- (INTEGER-LENGTH number) 1000))))
       (+ (log (float (ash number (- shift)))) (* shift (log 2.0)))))))

(defun MOD (number divisor)
  (if (and (integerp number) (integerp divisor) (not (eq divisor 0)))
      (mod number divisor)
      (NTH-VALUE 1 (divide #'floor number divisor))))

(defun REM (number divisor)
  (if (and (integerp number) (integerp divisor) (not (eq divisor 0)))
      (% number divisor)
      (NTH-VALUE 1 (divide #'truncate number divisor))))

(defun SIGNUM (number)
  (check-number number)
  (cond
    ((ZEROP number)	number)
    ((COMPLEXP number)	(binary/ number (ABS number)))
    ((floatp number)	(if (< number 0) -1.0 1.0))
    ((MINUSP number)	-1)
    (t			1)))

(defun SQRT (number)
  (cond
    ((REALP number)
     (if (MINUSP number)
	 (vector 'COMPLEX 0.0 (real-sqrt (cl:- number)))
	 (real-sqrt number)))
    ((COMPLEXP number)
     (let* ((x (FLOAT (complex-real number)))
	    (y (FLOAT (complex-imag number)))
	    ;; Halve before adding to avoid an overflow.
	    (root (sqrt (+ (* 0.5 (real-hypot x y)) (* 0.5 (abs x))))))
       (cond
	 ((= root 0)
	  (vector 'COMPLEX 0.0 y))
	 ((< x 0)
	  (vector 'COMPLEX (/ (abs y) root 2.0) (copysign root y)))
	 (t
	  (vector 'COMPLEX root (/ y root 2.0))))))
    (t
     (type-error number 'NUMBER))))

(defun real-sqrt (number)
  (let ((shift (if (integerp number)
		   (/ (max 0 (- (INTEGER-LENGTH number) 1000)) 2)
		   0)))
    (if (zerop shift)
	(sqrt (FLOAT number))
	;; The number may be too large for a float though its root isn't.
	(check-range (ldexp (sqrt (float (ash number (* -2 shift)))) shift)
		     'SQRT number))))

(defun ISQRT (number)
  (unless (and (integerp number) (>= number 0))
    (type-error number '(INTEGER 0)))
  (if (eq number 0)
      0
      ;; Newton's method, from above.
      (let* ((root (ash 1 (/ (1+ (INTEGER-LENGTH number)) 2)))
	     (next (/ (+ root (/ number root)) 2)))
	(while (< next root)
	  (setq root next
		next (/ (+ root (/ number root)) 2)))
	root)))

;;; System Class RANDOM-STATE

;;; Emacs has one generator, whose state can't be copied, so implement
;;; another: P. L'Ecuyer, "Efficient and Portable Combined Random Number
;;; Generators".  Its state is two integers.

(defconst random-modulus-1 2147483563)
(defconst random-modulus-2 2147483399)

(defun MAKE-RANDOM-STATE (&optional state)
  (cond
    ((null state)
     (copy-sequence *RANDOM-STATE*))
    ((or (eq state 'T) (eq state t))
     (vector 'RANDOM-STATE (1+ (random (1- random-modulus-1)))
			   (1+ (random (1- random-modulus-2)))))
    ((RANDOM-STATE-P state)
     (copy-sequence state))
    (t
     (type-error state '(OR BOOLEAN RANDOM-STATE)))))

(defun random-bits (state)
  "The next 30 random bits from STATE."
  (logand (- (setf (random-state-s1 state)
		   (% (* 40014 (random-state-s1 state)) random-modulus-1))
	     (setf (random-state-s2 state)
		   (% (* 40692 (random-state-s2 state)) random-modulus-2)))
	  #x3fffffff))

(defun RANDOM (limit &optional state)
  (setq state (or state *RANDOM-STATE*))
  (unless (RANDOM-STATE-P state)
    (type-error state 'RANDOM-STATE))
  (cond
    ((and (integerp limit) (> limit 0))
     ;; Take at least 30 more bits than the limit has, so that the modulo
     ;; operation doesn't favour small numbers noticeably.
     (let ((bits (random-bits state))
	   (limit-left limit))
       (while (> limit-left 0)
	 (setq bits (logior (ash bits 30) (random-bits state))
	       limit-left (ash limit-left -30)))
       (% bits limit)))
    ((and (floatp limit) (> limit 0))
     (let ((bits (logior (ash (random-bits state) 23)
			 (ash (random-bits state) -7))))
       (* limit (ldexp (float bits) -53))))
    (t
     (type-error limit '(OR (INTEGER (0)) (FLOAT (0.0)))))))

(defun RANDOM-STATE-P (object)
  (truth (vector-and-typep object 'RANDOM-STATE)))

(DEFVAR *RANDOM-STATE* (vector 'RANDOM-STATE 12345 67890))

(defun NUMBERP (object)
  (truth (or (numberp object)
	     (and (vectorp object)
		  (> (length object) 0)
		  (memq (aref object 0) '(RATIO COMPLEX))))))

(defun CIS (x)
  (check-real x)
  (setq x (FLOAT x))
  (vector 'COMPLEX (cos x) (sin x)))

(defun COMPLEX (realpart &optional imagpart)
  (setq imagpart (or imagpart 0))
  (check-real realpart)
  (check-real imagpart)
  (cond
    ((or (floatp realpart) (floatp imagpart))
     (vector 'COMPLEX (FLOAT realpart) (FLOAT imagpart)))
    ((eq imagpart 0)
     realpart)
    (t
     (vector 'COMPLEX realpart imagpart))))

(defun COMPLEXP (object)
  (truth (vector-and-typep object 'COMPLEX)))

(defun CONJUGATE (num)
  (cond
    ((COMPLEXP num)
     (vector 'COMPLEX (complex-real num) (cl:- (complex-imag num))))
    (t
     (check-number num)
     num)))

(defun PHASE (num)
  (cond
    ((COMPLEXP num)
     (atan (FLOAT (complex-imag num)) (FLOAT (complex-real num))))
    ((MINUSP num)
     PI)
    (t
     0.0)))

(defun REALPART (num)
  (cond
    ((COMPLEXP num)
     (complex-real num))
    (t
     (check-number num)
     num)))

(defun IMAGPART (num)
  (cond
    ((COMPLEXP num)
     (complex-imag num))
    ((floatp num)
     (* 0 num))
    (t
     (check-number num)
     0)))

(defun UPGRADED-COMPLEX-PART-TYPE (typespec &optional env)
  'REAL)

(defun REALP (num)
  (truth (or (numberp num) (ratiop num))))

(defun make-ratio (num den)
  "The rational number NUM / DEN, for integers NUM and DEN."
  (check-integer num)
  (check-integer den)
  (when (eq den 0)
    (arithmetic-error 'DIVISION-BY-ZERO '/ num den))
  (let ((gcd (binary-gcd num den)))
    (when (< den 0)
      (setq gcd (- gcd)))
    (unless (eq gcd 1)
      (setq num (/ num gcd)
	    den (/ den gcd)))
    (if (eq den 1)
	num
	(vector 'RATIO num den))))

(defun ratiop (num)
  (vector-and-typep num 'RATIO))

(defun NUMERATOR (num)
  (cond
    ((integerp num)	num)
    ((ratiop num)	(ratio-num num))
    (t			(type-error num 'RATIONAL))))

(defun DENOMINATOR (num)
  (cond
    ((integerp num)	1)
    ((ratiop num)	(ratio-den num))
    (t			(type-error num 'RATIONAL))))

(defun RATIONAL (num)
  (cond
    ((floatp num)
     (let* ((parts (signed-float-parts num))
	    (exponent (cdr parts)))
       (if (minusp exponent)
	   (make-ratio (car parts) (ash 1 (- exponent)))
	   (ash (car parts) exponent))))
    (t
     (check-real num)
     num)))

(defun simplest-rational (n1 d1 n2 d2)
  "The rational with the smallest denominator strictly between the positive
fractions N1/D1 and N2/D2."
  (let ((integer (/ n1 d1)))
    (if (< (* (1+ integer) d2) n2)
	(1+ integer)
	;; The integer parts are equal, or N2/D2 is the next integer.
	(let ((n1 (- n1 (* integer d1)))
	      (n2 (- n2 (* integer d2))))
	  (if (eq n1 0)
	      ;; Find the smallest N for which 1/N is less than N2/D2.
	      (make-ratio (1+ (* integer (1+ (/ d2 n2)))) (1+ (/ d2 n2)))
	      (binary+ integer
		       (binary/ 1 (simplest-rational d2 n2 d1 n1))))))))

(defun RATIONALIZE (num)
  (cond
    ((floatp num)
     (let* ((parts (signed-float-parts num))
	    (significand (abs (car parts)))
	    (exponent (cdr parts)))
       (cond
	 ((eq significand 0)
	  0)
	 ((>= exponent 0)
	  (ash (car parts) exponent))
	 (t
	  ;; Every number nearer than half a unit in the last place is
	  ;; rounded to the same float.  Below a power of two, the unit is
	  ;; half as large.
	  (let* ((den (ash 1 (- 2 exponent)))
		 (n (* 4 significand))
		 (result (simplest-rational
			  (- n (if (= significand 4503599627370496) 1 2)) den
			  (+ n 2) den)))
	    (if (< num 0) (cl:- result) result))))))
    (t
     (check-real num)
     num)))

(defun RATIONALP (num)
  (truth (or (integerp num) (ratiop num))))

(defun ASH (num shift)
  (check-integer num)
  (check-integer shift)
  (ash num shift))

(defun INTEGER-LENGTH (num)
  (check-integer num)
  (when (< num 0)
    (setq num (lognot num)))
  (if (eq num 0)
      0
      (1+ (logb num))))

(defun INTEGERP (num)
  (truth (integerp num)))

(cl:defun PARSE-INTEGER (string &KEY (START 0) END (RADIX 10) JUNK-ALLOWED)
  (let* ((string (el-string string))
	 (length (length string))
	 (end (or END length))
	 (i START)
	 (sign 1)
	 (integer nil)
	 digit)
    (unless (and (integerp START) (integerp end) (<= 0 START end length))
      (ERROR "~S and ~S don't delimit a part of ~S." START end string))
    (cl-flet ((skip-whitespace ()
		(while (and (< i end) (memq (aref string i) '(32 9 10 12 13)))
		  (incf i))))
      (skip-whitespace)
      (when (and (< i end) (memq (aref string i) '(43 45)))
	(when (eq (aref string i) 45)
	  (setq sign -1))
	(incf i))
      (while (and (< i end)
		  (setq digit (DIGIT-CHAR-P (CODE-CHAR (aref string i)) RADIX)))
	(setq integer (+ (* (or integer 0) RADIX) digit))
	(incf i))
      (unless JUNK-ALLOWED
	(skip-whitespace)
	(when (or (null integer) (< i end))
	  (ERROR 'PARSE-ERROR)))
      (cl:values (and integer (* sign integer)) i))))

(DEFCONSTANT BOOLE-1		 1)
(DEFCONSTANT BOOLE-2		 2)
(DEFCONSTANT BOOLE-AND		 3)
(DEFCONSTANT BOOLE-ANDC1	 4)
(DEFCONSTANT BOOLE-ANDC2	 5)
(DEFCONSTANT BOOLE-C1		 6)
(DEFCONSTANT BOOLE-C2		 7)
(DEFCONSTANT BOOLE-CLR		 8)
(DEFCONSTANT BOOLE-EQV		 9)
(DEFCONSTANT BOOLE-IOR		10)
(DEFCONSTANT BOOLE-NAND		11)
(DEFCONSTANT BOOLE-NOR		12)
(DEFCONSTANT BOOLE-ORC1		13)
(DEFCONSTANT BOOLE-ORC2		14)
(DEFCONSTANT BOOLE-SET		15)
(DEFCONSTANT BOOLE-XOR		16)

(defun BOOLE (op integer1 integer2)
  (check-integer integer1)
  (check-integer integer2)
  (case op
    (1	integer1)
    (2	integer2)
    (3	(LOGAND integer1 integer2))
    (4	(LOGANDC1 integer1 integer2))
    (5	(LOGANDC2 integer1 integer2))
    (6	(LOGNOT integer1))
    (7	(LOGNOT integer2))
    (8	0)
    (9	(LOGEQV integer1 integer2))
    (10	(LOGIOR integer1 integer2))
    (11	(LOGNAND integer1 integer2))
    (12	(LOGNOR integer1 integer2))
    (13	(LOGORC1 integer1 integer2))
    (14	(LOGORC2 integer1 integer2))
    (15	-1)
    (16	(LOGXOR integer1 integer2))
    (t	(type-error op '(INTEGER 1 16)))))

(defun LOGNOT (num)
  (check-integer num)
  (lognot num))

(defun LOGAND (&rest numbers)
  (mapc #'check-integer numbers)
  (apply #'logand numbers))

(defun LOGIOR (&rest numbers)
  (mapc #'check-integer numbers)
  (apply #'logior numbers))

(defun LOGXOR (&rest numbers)
  (mapc #'check-integer numbers)
  (apply #'logxor numbers))

(defun LOGEQV (&rest numbers)
  (let ((result -1))
    (dolist (num numbers result)
      (check-integer num)
      (setq result (lognot (logxor result num))))))

(defun LOGNAND (x y)
  (lognot (LOGAND x y)))

(defun LOGANDC1 (x y)
  (LOGAND (LOGNOT x) y))

(defun LOGANDC2 (x y)
  (LOGAND x (LOGNOT y)))

(defun LOGNOR (x y)
  (lognot (LOGIOR x y)))

(defun LOGORC1 (x y)
  (LOGIOR (LOGNOT x) y))

(defun LOGORC2 (x y)
  (LOGIOR x (LOGNOT y)))

(defun LOGBITP (index integer)
  (unless (and (integerp index) (>= index 0))
    (type-error index '(INTEGER 0)))
  (check-integer integer)
  (truth (eq (logand 1 (ash integer (- index))) 1)))

(defun LOGCOUNT (num)
  (check-integer num)
  (logcount num))

(defun LOGTEST (num1 num2)
  (truth (not (eq (LOGAND num1 num2) 0))))

(defun BYTE (size pos)
  (list size pos))

(defun BYTE-SIZE (bytespec)
  (first bytespec))

(defun BYTE-POSITION (bytespec)
  (second bytespec))

(defun DEPOSIT-FIELD (newbyte bytespec integer)
  (LOGIOR (LOGAND integer (LOGNOT (DPB -1 bytespec 0)))
	  (MASK-FIELD bytespec newbyte)))

(defun DPB (newbyte bytespec integer)
  (check-integer newbyte)
  (check-integer integer)
  (let ((mask (1- (ash 1 (BYTE-SIZE bytespec))))
	(position (BYTE-POSITION bytespec)))
    (logior (logand integer (lognot (ash mask position)))
	    (ash (logand newbyte mask) position))))

(defun LDB (bytespec integer)
  (check-integer integer)
  (logand (ash integer (- (BYTE-POSITION bytespec)))
	  (1- (ash 1 (BYTE-SIZE bytespec)))))

(defun byte-setf-expansion (bytespec integer reader writer env)
  "The setf expansion of the place (READER BYTESPEC INTEGER).  WRITER
returns an updated integer."
  (MULTIPLE-VALUE-BIND (temps values variables setter getter)
      (GET-SETF-EXPANSION integer env)
    (with-gensyms (byte value)
      (cl:values (cons byte temps)
		 (cons bytespec values)
		 (list value)
		 `(LET ((,(first variables) (,writer ,value ,byte ,getter)))
		    ,setter
		    ,value)
		 `(,reader ,byte ,getter)))))

(DEFINE-SETF-EXPANDER LDB (bytespec integer &environment env)
  (byte-setf-expansion bytespec integer 'LDB 'DPB env))

(defun LDB-TEST (bytespec integer)
  (truth (not (eq (LDB bytespec integer) 0))))

(defun MASK-FIELD (bytespec integer)
  (LOGAND integer (DPB -1 bytespec 0)))

(DEFCONSTANT MOST-POSITIVE-FIXNUM most-positive-fixnum)

(DEFCONSTANT MOST-NEGATIVE-FIXNUM most-negative-fixnum)

(DEFINE-SETF-EXPANDER MASK-FIELD (bytespec integer &environment env)
  (byte-setf-expansion bytespec integer 'MASK-FIELD 'DEPOSIT-FIELD env))

(defun DECODE-FLOAT (float)
  (check-float float)
  (let ((parts (frexp (abs float))))
    (cl:values (car parts) (cdr parts) (copysign 1.0 float))))

(defun SCALE-FLOAT (float integer)
  (check-float float)
  (unless (INTEGERP integer)
    (type-error integer 'INTEGER))
  (ldexp float integer))

(defun FLOAT-RADIX (float)
  (check-float float)
  2)

(cl:defun FLOAT-SIGN (float1 &OPTIONAL (float2 1.0))
  (unless (floatp float1)
    (type-error float1 'FLOAT))
  (unless (floatp float2)
    (type-error float2 'FLOAT))
  (copysign float2 float1))

(defun FLOAT-DIGITS (float)
  (check-float float)
  53)

(defun FLOAT-PRECISION (float)
  (check-float float)
  (if (zerop float)
      0
    (min 53 (+ (cdr (frexp float)) 1074))))

(defun INTEGER-DECODE-FLOAT (float)
  (check-float float)
  (let ((parts (float-parts float)))
    (cl:values (car parts) (cdr parts)
	       (if (minusp (copysign 1.0 float)) -1 1))))

(defun ratio-float (num den)
  "The float nearest to NUM / DEN, for integers NUM and DEN > 0."
  (if (eq num 0)
      0.0
      ;; Make a quotient which has more bits than the result, but fewer when
      ;; the result is denormalized, so that rounding happens only once.
      (let* ((shift (min 1076 (- (+ 60 (INTEGER-LENGTH den))
				 (INTEGER-LENGTH num))))
	     (n (if (> shift 0) (ash (abs num) shift) (abs num)))
	     (d (if (< shift 0) (ash den (- shift)) den))
	     (quotient (/ n d))
	     (float (ldexp (float (if (eq (% n d) 0)
				      quotient
				      (logior quotient 1)))
			   (- shift))))
	(when (= float 1.0e+INF)
	  (arithmetic-error 'FLOATING-POINT-OVERFLOW 'FLOAT
			    (make-ratio num den)))
	(if (< num 0) (- float) float))))

(defun FLOAT (num &optional prototype)
  (when prototype
    (check-float prototype))
  (cond
    ((floatp num)
     num)
    ((integerp num)
     (let ((float (float num)))
       (unless (float-finite-p float)
	 (arithmetic-error 'FLOATING-POINT-OVERFLOW 'FLOAT num))
       float))
    ((ratiop num)
     (ratio-float (ratio-num num) (ratio-den num)))
    (t
     (type-error num 'REAL))))

(defun FLOATP (object)
  (if (floatp object) 'T nil))

;; Emacs stores all four Common Lisp float formats as binary64.
(DEFCONSTANT MOST-POSITIVE-SHORT-FLOAT 1.7976931348623157e+308)
(DEFCONSTANT LEAST-POSITIVE-SHORT-FLOAT 5e-324)
(DEFCONSTANT LEAST-POSITIVE-NORMALIZED-SHORT-FLOAT 2.2250738585072014e-308)
(DEFCONSTANT MOST-POSITIVE-DOUBLE-FLOAT 1.7976931348623157e+308)
(DEFCONSTANT LEAST-POSITIVE-DOUBLE-FLOAT 5e-324)
(DEFCONSTANT LEAST-POSITIVE-NORMALIZED-DOUBLE-FLOAT 2.2250738585072014e-308)
(DEFCONSTANT MOST-POSITIVE-LONG-FLOAT 1.7976931348623157e+308)
(DEFCONSTANT LEAST-POSITIVE-LONG-FLOAT 5e-324)
(DEFCONSTANT LEAST-POSITIVE-NORMALIZED-LONG-FLOAT 2.2250738585072014e-308)
(DEFCONSTANT MOST-POSITIVE-SINGLE-FLOAT 1.7976931348623157e+308)
(DEFCONSTANT LEAST-POSITIVE-SINGLE-FLOAT 5e-324)
(DEFCONSTANT LEAST-POSITIVE-NORMALIZED-SINGLE-FLOAT 2.2250738585072014e-308)
(DEFCONSTANT MOST-NEGATIVE-SHORT-FLOAT -1.7976931348623157e+308)
(DEFCONSTANT LEAST-NEGATIVE-SHORT-FLOAT -5e-324)
(DEFCONSTANT LEAST-NEGATIVE-NORMALIZED-SHORT-FLOAT -2.2250738585072014e-308)
(DEFCONSTANT MOST-NEGATIVE-SINGLE-FLOAT -1.7976931348623157e+308)
(DEFCONSTANT LEAST-NEGATIVE-SINGLE-FLOAT -5e-324)
(DEFCONSTANT LEAST-NEGATIVE-NORMALIZED-SINGLE-FLOAT -2.2250738585072014e-308)
(DEFCONSTANT MOST-NEGATIVE-DOUBLE-FLOAT -1.7976931348623157e+308)
(DEFCONSTANT LEAST-NEGATIVE-DOUBLE-FLOAT -5e-324)
(DEFCONSTANT LEAST-NEGATIVE-NORMALIZED-DOUBLE-FLOAT -2.2250738585072014e-308)
(DEFCONSTANT MOST-NEGATIVE-LONG-FLOAT -1.7976931348623157e+308)
(DEFCONSTANT LEAST-NEGATIVE-LONG-FLOAT -5e-324)
(DEFCONSTANT LEAST-NEGATIVE-NORMALIZED-LONG-FLOAT -2.2250738585072014e-308)

(DEFCONSTANT SHORT-FLOAT-EPSILON 1.1102230246251568e-16)
(DEFCONSTANT SHORT-FLOAT-NEGATIVE-EPSILON 5.551115123125784e-17)
(DEFCONSTANT SINGLE-FLOAT-EPSILON 1.1102230246251568e-16)
(DEFCONSTANT SINGLE-FLOAT-NEGATIVE-EPSILON 5.551115123125784e-17)
(DEFCONSTANT DOUBLE-FLOAT-EPSILON 1.1102230246251568e-16)
(DEFCONSTANT DOUBLE-FLOAT-NEGATIVE-EPSILON 5.551115123125784e-17)
(DEFCONSTANT LONG-FLOAT-EPSILON 1.1102230246251568e-16)
(DEFCONSTANT LONG-FLOAT-NEGATIVE-EPSILON 5.551115123125784e-17)

;;; Defined in cl-conditions.el: ARITHMETIC-ERROR,
;;; ARITHMETIC-ERROR-OPERANDS, ARITHMETIC-ERROR-OPERATION,
;;; DIVISION-BY-ZERO, FLOATING-POINT-INVALID-OPERATION,
;;; FLOATING-POINT-INEXACT, FLOATING-POINT-OVERFLOW,
;;; FLOATING-POINT-UNDERFLOW
