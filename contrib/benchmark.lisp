;;;; Timings of the operations programs depend on.  Run with bin/emcl-bench.
;;;;
;;;; Each line is the best of several runs in milliseconds, so that results on
;;;; an idle machine can be compared before and after a change.  The functions
;;;; are compiled in memory, except those that measure EVAL or the compiler.

(defpackage #:emacs-cl-benchmark (:use #:common-lisp))
(in-package #:emacs-cl-benchmark)

(defvar *benchmarks* nil)

(defmacro define-benchmark (name (&rest bindings) &body body)
  "Define a benchmark that times BODY, compiled inside BINDINGS."
  `(push (list ,(string-downcase name)
               '(lambda ()
                  (let* ,bindings (lambda () ,@body))))
         *benchmarks*))

(defun time-once (function)
  (let ((start (el:|float-time|)))
    (funcall function)
    (* 1000 (- (el:|float-time|) start))))

(defun best-time (function)
  "The least time of a few runs, fewer if they are slow."
  (let ((best (time-once function)) (total 0))
    (dotimes (i 6 best)
      (let ((time (time-once function)))
        (setq best (min best time))
        (when (> (incf total time) 2000) (return best))))))

;;; Functions the benchmarks share.

(defparameter *definitions*
  '((defun tak (x y z)
      (if (not (< y x)) z
          (tak (tak (1- x) y z) (tak (1- y) z x) (tak (1- z) x y))))
    (defun fib (n) (if (< n 2) 1 (+ (fib (1- n)) (fib (- n 2)))))
    (defun keywords (a &key (b 1) c) (list a b c))
    (defun optional (a &optional (b 1)) (+ a b))
    (defvar *special* 0)
    (defun bind-special (n) (if (= n 0) *special*
                                (let ((*special* n)) (bind-special (1- n)))))
    (defun exits (n) (dotimes (i n) (block nil (mapc (lambda (x) (when x (return x))) '(1 2)))))
    (defstruct point x (y 0))
    (defclass shape () ((area :initarg :area :accessor area :initform 0)))
    (defclass circle (shape) ((radius :initarg :radius :reader radius)))
    (defgeneric visit (shape thing))
    (defmethod visit ((shape shape) thing) thing)
    (defmethod visit ((shape circle) (thing integer)) (call-next-method))
    (defun numbers (n) (let ((list nil)) (dotimes (i n list) (push (mod (* i 7919) 1009) list))))))

(defparameter *source*
  '(lambda (list &key (key #'identity) (test #'eql) limit)
    (let ((table (make-hash-table :test 'equal)) (result nil))
      (flet ((note (x) (push x (gethash (funcall key x) table))))
        (loop for x in list for i from 0
              until (and limit (>= i limit))
              do (note x)
              finally (maphash (lambda (k v)
                                 (when (every (lambda (y) (funcall test k (funcall key y))) v)
                                   (push (cons k (length v)) result)))
                               table))
        (multiple-value-bind (small large)
            (values (remove-if #'plusp result :key #'cdr) (sort result #'> :key #'cdr))
          (case (length large) (0 nil) (1 (car large)) (t (list small large))))))))

;;; Calls and control

(define-benchmark tak () (tak 14 8 4))
(define-benchmark fib () (fib 18))
(define-benchmark keyword-arguments () (dotimes (i 5000) (keywords i :c 3)))
(define-benchmark optional-arguments () (dotimes (i 10000) (optional i)))
(define-benchmark special-variables () (dotimes (i 100) (bind-special 100)))
(define-benchmark closures ()
  (let ((sum 0)) (dolist (f (mapcar (lambda (x) (lambda (y) (+ x y))) (numbers 5000)) sum)
                   (incf sum (funcall f 1)))))
(define-benchmark non-local-exits () (exits 5000))
(define-benchmark multiple-values ()
  (let ((sum 0)) (dotimes (i 10000 sum)
                   (multiple-value-bind (q r) (floor i 7) (incf sum (+ q r))))))

;;; Numbers

(define-benchmark integer-loop () (let ((x 0)) (dotimes (i 50000 x) (setq x (logand (+ (* x 3) i) 65535)))))
(define-benchmark float-loop () (let ((x 0d0)) (dotimes (i 50000 x) (setq x (+ (* x 0.5d0) i)))))
(define-benchmark factorial () (let ((x 1)) (dotimes (i 400 x) (setq x (* x (1+ i))))))
(define-benchmark ratios () (let ((x 0)) (loop for i from 1 to 200 do (setq x (+ x (/ 1 i)))) x))

;;; Data

(define-benchmark structures ()
  (dotimes (i 5000) (let ((p (make-point :x i))) (setf (point-y p) (point-x p)))))
(define-benchmark make-instance () (dotimes (i 1000) (make-instance 'circle :radius i :area 2)))
(define-benchmark slot-access ((c (make-instance 'circle :radius 1)))
  (dotimes (i 10000) (setf (area c) (radius c))))
(define-benchmark generic-dispatch ((c (make-instance 'circle :radius 1)) (s (make-instance 'shape)))
  (dotimes (i 5000) (visit c i) (visit s i) (visit c "x")))
(define-benchmark vectors ((v (make-array 1000 :initial-element 1)))
  (dotimes (k 20) (dotimes (i 1000) (setf (aref v i) (+ i (aref v i))))))
(define-benchmark matrix ((m (make-array '(50 50) :initial-element 1)))
  (let ((sum 0)) (dotimes (i 50 sum) (dotimes (j 50) (incf sum (aref m i j))))))
(define-benchmark hash-tables ()
  (let ((table (make-hash-table :test 'equal)))
    (dotimes (i 3000) (setf (gethash (list i) table) i))
    (dotimes (i 3000) (gethash (list i) table))))
(define-benchmark sort-list ((list (numbers 2000))) (sort (copy-list list) #'<))
(define-benchmark sequence-functions ((list (numbers 2000)) (vector (coerce list 'vector)))
  (list (reduce #'+ vector) (find 1000 list) (position 1008 vector) (count-if #'evenp list)
        (length (remove-if #'oddp vector)) (length (remove-duplicates list))
        (every #'integerp vector) (map 'vector #'1+ list)))
(define-benchmark list-functions ((list (numbers 500)) (alist (mapcar #'list list)))
  (dotimes (i 100) (assoc i alist) (member i list) (append list '(1)) (mapcar #'1+ list)))
(define-benchmark strings ()
  (dotimes (i 1000) (string= (string-upcase (concatenate 'string "foo" "bar")) "FOOBAR")))

;;; Types

(define-benchmark typep () (dotimes (i 5000) (typep i '(integer 0 100)) (typep i 'symbol)))
(define-benchmark typep-computed ((types '((or symbol cons) (member 1 2) (vector t) sequence)))
  (dotimes (i 500) (dolist (type types) (typep i type))))
(define-benchmark subtypep () (dotimes (i 300) (subtypep '(integer 0 10) 'number) (subtypep '(or symbol cons) 'list)))

;;; Reading and printing

(define-benchmark read ((text (prin1-to-string (loop repeat 100 collect '(foo "bar" 12 (:baz . 1.5))))))
  (read-from-string text))
(define-benchmark prin1 ((data (loop repeat 100 collect '(foo "bar" 12 (:baz . 1.5)))))
  (prin1-to-string data))
(define-benchmark format () (dotimes (i 500) (format nil "~A is ~S~%" i :x)))
(define-benchmark format-columns () (dotimes (i 50) (format nil "~8D|~10,2F|~(~A~)" i 2.5 'foo)))
(define-benchmark pretty-print ((form (loop repeat 5 collect '(let ((a 1) (b 2)) (when (> a b) (print (list a b)))))))
  (write-to-string form :pretty t))
(define-benchmark string-output ()
  (with-output-to-string (s) (dotimes (i 10000) (write-char #\a s))))

;;; Evaluation and compilation

(define-benchmark eval () (eval '(let ((sum 0)) (dotimes (i 3000 sum) (setq sum (+ sum (car (list i))))))))
(define-benchmark macroexpand () (macroexpand '(loop for x in list for i from 0 when (oddp x) collect i)))
(define-benchmark compile () (compile nil *source*))
(define-benchmark defclass () (eval '(defclass temporary (shape) ((a :initarg :a) (b :accessor temporary-b)))))

(defun run (&optional names)
  (dolist (form *definitions*)
    (eval form)
    (when (eq (first form) 'defun) (compile (second form))))
  (dolist (benchmark (reverse *benchmarks*))
    (when (or (null names) (member (first benchmark) names :test #'string=))
      (let ((time (best-time (funcall (compile nil (second benchmark))))))
        (el:|princ| (el:|format| (string "%-20s %9.2f
") (first benchmark) time))))))

(let ((names (el:getenv "EMCL_BENCHMARKS")))
  (run (when (plusp (length names))
         (loop for start = 0 then (1+ end) for end = (position #\Space names :start start)
               collect (subseq names start end) while end))))
