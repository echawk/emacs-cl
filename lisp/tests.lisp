;;;; -*- lisp -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.

(defpackage :emacs-cl-tests (:use "CL"))
(in-package :emacs-cl-tests)

(setq *readtable* (copy-readtable))
(defconstant +true+ (make-symbol "TRUE"))
(set-dispatch-macro-character #\# #\t (constantly +true+))

(defparameter *pass* 0)
(defparameter *fail-eval* 0)
(defparameter *fail-comp* 0)
(defparameter *fail-exe* 0)

(defvar *emacs-version*
  (let ((n (position #\. el:|emacs-version|)))
    (values (read-from-string (subseq el:|emacs-version| 0 n)))))

(defmacro ignore-all-errors (form)
  `(ignore-errors (ignore-elisp-error (lambda () ,form))))

(defmacro el-defun (symbol string)
  `(setf (symbol-function ',symbol)
         (el:|byte-compile| (car (el:|read-from-string| ,string)))))

(el-defun ignore-elisp-error
  "(lambda (fn)
     (condition-case cond (FUNCALL fn)
       (error nil)))")

(defun deftest-equal (x y)
  (cond
    ((eq x +true+)
     y)
    ((eq y +true+)
     x)
    ((and (consp x) (consp y))
     (and (deftest-equal (car x) (car y))
	  (deftest-equal (cdr x) (cdr y))))
    ((and (vectorp x) (vectorp y))
     (every #'deftest-equal x y))
    (t
     (equal x y))))

(defmacro deftest (name form result)
  `(try-test ,(string name) ',form ',result))

(defun try-test (name form result)
  (let ((pass t))
    (format t "~&Test ~A: " name)
    (write-string "                                        " nil
		  :start (min 40 (length name)))
    (let ((actual (ignore-errors (eval form))))
      (if (deftest-equal actual result)
	  (incf *pass*)
	(progn
	  (format t "FAIL evaluation (got ~S, expected ~S) " actual result)
	  (incf *fail-eval*)
	  (setq pass nil))))
    ;;(format t "~& -> ~A <-~%" (el:|compile2| `(lambda () ,form)))
    (let ((fn (ignore-all-errors (compile nil `(lambda () ,form)))))
      (cond
	(fn
	 (incf *pass*)
	 (let ((actual (ignore-all-errors (funcall fn))))
	   (if (deftest-equal actual result)
	       (incf *pass*)
	     (progn
	       (incf *fail-exe*)
	       (format t "FAIL execution (got ~S, expected ~S)" actual result)
	       (setq pass nil)))))
	(t
	 (incf *fail-comp*)
	 (princ "FAIL compilation ")
	 (setq pass nil))))
    (when pass
      (princ "pass"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deftest "bignum arithmetic"
  (list
   (+ 67108864 67108864)
   (+ 134217727 1)
   (+ -134217728 -1)
   (+ -134217728 -134217728)
   (+ 268435455 268435455)
   (+ -268435456 -268435456)
   (+ 536870912 -268435456)
   (+ -268435456 536870912)
   (+ 268435456 -536870912)
   (+ -536870912 268435456)
   (+ 536870914 -536870913)
   (+ 536870914 -536870915)
   (+ 1824724491 4579695115)
   (+ 3330866858093 8219800381946)
   (+ 671088640 -1)
   (+ 26843545600000000 26843545600000000)
   (+ 27658482871109005 27658482871109005))
  (134217728
   134217728
   -134217729
   -268435456
   536870910
   -536870912
   268435456
   268435456
   -268435456
   -268435456
   1
   -1
   6404419606
   11550667240039
   671088639
   53687091200000000
   55316965742218010))

(deftest "SETF CADR"
  (let ((x (list 1 2 3)))
    (setf (cadr x) 42)
    x)
  (1 42 3))

(deftest "#- at end of list"
  (read-from-string "(#-emacs-cl 1)")
  nil)

(deftest "#| |# at end of list"
  (read-from-string "(1 #| 2 |#)")
  (1))

(deftest "reading dotted lists"
  (list (read-from-string "(1 . 2)")
        (read-from-string "(1 . #.(list 2 3) #| trailing comment |# )"))
  ((1 . 2) (1 2 3)))

(deftest "lowercase digits in nondecimal radices"
  (list (digit-char-p #\a 16) (digit-char-p #\f 16)
        (digit-char-p #\z 36) (digit-char-p #\_ 16))
  (10 15 35 nil))

(deftest "string input bounds, index, and values"
  (let ((index nil))
    (list (multiple-value-list
           (with-input-from-string (input "x42y" :start 1 :end 3 :index index)
             (values (read input) :second)))
          index))
  ((42 :second) 3))

(deftest "string output element type keyword"
  (with-output-to-string (output nil :element-type 'character)
    (write-string "text" output))
  "text")

(deftest "collecting string output drains the stream"
  (let ((output (make-string-output-stream)))
    (write-string "héλ" output)
    (let ((first (get-output-stream-string output))
          (empty (get-output-stream-string output)))
      (write-string "again" output)
      (list first empty (get-output-stream-string output))))
  ("héλ" "" "again"))

(deftest "opening files honors :if-exists, :if-does-not-exist and aborts"
  (let ((file "temporary.dat"))
    (flet ((contents ()
             (with-open-file (s file) (read-line s nil :empty)))
           (file-error-p (function)
             (handler-case (progn (funcall function) nil)
               (file-error () t))))
      (when (probe-file file) (delete-file file))
      (unwind-protect
           (list (file-error-p (lambda () (open file)))
                 (open file :direction :probe)
                 (block nil
                   (with-open-file (s file :direction :output)
                     (write-string "lost" s)
                     (return (not (null (probe-file file))))))
                 (probe-file file)
                 (with-open-file (s file :direction :output)
                   (write-string "abcdef" s)
                   (file-position s))
                 (file-error-p (lambda () (open file :direction :output)))
                 (open file :direction :output :if-exists nil)
                 (with-open-file (s file :direction :output :if-exists :append)
                   (write-string "gh" s)
                   (contents))
                 (with-open-file (s file :direction :io :if-exists :overwrite)
                   (list (read-char s) (write-char #\X s) (read-char s)
                         (file-position s 0) (read-line s) (file-length s)))
                 (block nil
                   (with-open-file (s file :direction :output
                                           :if-exists :supersede)
                     (return (contents))))
                 (contents))
        (when (probe-file file) (delete-file file)))))
  (#t nil #t nil 6 #t nil "abcdef" (#\a #\X #\c #t "aXcdefgh" 8)
   "aXcdefgh" "aXcdefgh"))

(deftest "binary files keep integers of any width"
  (let ((file "temporary.dat"))
    (unwind-protect
         (mapcar (lambda (type)
                   (with-open-file (s file :direction :output :element-type type
                                           :if-exists :supersede)
                     (write-byte 1 s)
                     (write-sequence '(7 0) s)
                     (unless (subtypep type 'unsigned-byte)
                       (write-byte -5 s)))
                   (with-open-file (s file :element-type type)
                     (let ((v (make-array 4 :initial-element nil)))
                       (list (file-length s)
                             (read-sequence v s)
                             v
                             (progn (file-position s 1) (read-byte s))
                             (file-position s)))))
                 '((unsigned-byte 8) (signed-byte 16) (integer -5 100000)
                   (unsigned-byte 70)))
      (when (probe-file file) (delete-file file))))
  ((3 3 #(1 7 0 nil) 7 2) (4 4 #(1 7 0 -5) 7 2) (4 4 #(1 7 0 -5) 7 2)
   (3 3 #(1 7 0 nil) 7 2)))

(deftest "composite streams use the streams they're made of"
  (let ((out (make-string-output-stream)))
    (list (with-input-from-string (*standard-input* "ab")
            (let ((in (make-synonym-stream '*standard-input*)))
              (list (read-char in) (peek-char nil in) (read-char)
                    (read-char in nil :eof))))
          (let ((echo (make-echo-stream (make-string-input-stream "xyz") out)))
            (list (peek-char nil echo) (get-output-stream-string out)
                  (read-char echo) (unread-char #\x echo) (read-line echo)
                  (get-output-stream-string out)))
          (let ((s (make-concatenated-stream (make-string-input-stream "ab")
                                             (make-string-input-stream "c"))))
            (list (read-line s) (listen s)))
          (let ((s (make-two-way-stream (make-string-input-stream "q") out)))
            (write-line "w" s)
            (list (fresh-line s) (read-char s) (get-output-stream-string out)))
          (handler-case (read-char (make-string-output-stream))
            (type-error () :type-error))
          (let ((s (make-string-input-stream "a")))
            (close s)
            (handler-case (read-char s)
              (stream-error () :stream-error)))))
  ((#\a #\b #\b :eof) (#\x "" #\x nil "xyz" "xyz") ("abc" nil)
   (nil #\q "w
") :type-error :stream-error))

(deftest "strings made with a size hold characters above 127"
  (let ((string (make-string 2 :initial-element #\a))
        (vector (make-array 2 :element-type 'character :fill-pointer 0)))
    (setf (char string 1) (code-char 233))
    (vector-push #\a vector)
    (vector-push (code-char 233) vector)
    (list (equal string vector) (equal string (coerce vector 'simple-string))))
  (#t #t))

(deftest "standard cons functions use Constrictor after bootstrap"
  (list (eq #'cl:copy-tree #'constrictor:copy-tree)
        (eq #'cl:list-length #'constrictor:list-length)
        (eq #'cl:nreconc #'constrictor:nreconc)
        (handler-case (list-length '(a . b))
          (type-error () :dotted)))
  (#t #t #t :dotted))

(deftest "ordinary control macros use Common Macros after bootstrap"
  (list (eq (macro-function 'cl:when) (macro-function 'common-macro-definitions::when))
        (eq (macro-function 'cl:unless) (macro-function 'common-macro-definitions::unless))
        (multiple-value-list (when t (values :primary :secondary)))
        (multiple-value-list (block nil (return (values :primary :secondary)))))
  (#t #t (:primary :secondary) (:primary :secondary)))

(deftest "binding global special variable"
  (progn
    (makunbound '*foo*)
    (defvar *foo* 10)
    (defun foo () *foo*)
    (list
     (let ((*foo* 20)) (foo))
     (foo)))
  (20 10))

(deftest "setting global special variable"
  (progn
    (makunbound '*foo*)
    (defvar *foo*)
    (defun foo () *foo*)
    (setq *foo* 30)
    (foo))
  30)

;;; XEmacs' byte-compiler is known to fail on this.
(deftest "binding local special variable"
  (progn
    (defun bar () (declare (special %bar%)) %bar%)
    (let ((%bar% 99)) (declare (special %bar%)) (bar)))
  99)

(deftest "passing &optional and &key arguments"
  (progn
    (defun foo (a &optional b (c 100) &key d (e 101))
      (list a b c d e))
    (append
     (foo 1)
     (foo 1 2)
     (foo 1 2 3)
     (foo 1 2 3 :d 4)
     (foo 1 2 3 :e 5 :d 4)))
  (1 nil 100 nil 101
   1  2  100 nil 101
   1  2   3  nil 101
   1  2   3   4  101
   1  2   3   4   5))

(deftest "passing &rest and &key arguments"
  (progn
    (defun foo (&rest a) a)
    (defun bar (&rest a &key b c) (list a b c))
    (list
     (foo)
     (foo 1)
     (foo 1 2 3)
     (bar)
     (bar :b 1)
     (bar :c 1 :b 2)))
  (()
   (1)
   (1 2 3)
   (() nil nil)
   ((:b 1) 1 nil)
   ((:c 1 :b 2) 2 1)))

(deftest "returning the right number of multiple values"
  (list
   (length (multiple-value-list (1+ (values 1 2))))
   (length (multiple-value-list (values (progn 1) (progn 2))))
   (length (multiple-value-list (values (values 1 2))))
   (length (multiple-value-list (unwind-protect (values 1 2) (values 1 2 3)))))
  (1 2 1 2))

(deftest "backquoting"
  (let ((a 1) (b '(2 3)) (c '(4 5)))
    (list `(a b c)
	  `(a ,b ,c)
	  `(a ,b ,@c)
	  `(a ,@b ,c)
	  `(a ,@b ,@c)
	  `(a `(b ,',a c) d)))
  ((a b c)
   (a (2 3) (4 5))
   (a (2 3) 4 5)
   (a 2 3 (4 5))
   (a 2 3 4 5)
   (a '(b 1 c) d)))

(defmacro nested-template (value)
  `(let ((local ,value))
     `(,local ,',value)))

(deftest "nested backquote preserves inner lexical references"
  (nested-template 42)
  (42 42))

(deftest "reading character constants"
  (concatenate 'string '(#\A #\Space #\( #\) #\* #\# #\\ #\"))
  "A ()*#\\\"")

(deftest "character case and classes beyond ASCII"
  (let ((lower (code-char 233)) (upper (code-char 201)) (kanji (code-char 26085)))
    (list (char= (char-upcase lower) upper) (char-equal lower upper)
          (upper-case-p upper) (both-case-p kanji) (alpha-char-p kanji)
          (char/= #\a #\b #\a) (char< #\a #\b #\c)
          (char= (name-char (char-name (code-char 1))) (code-char 1))
          (handler-case (char-code 'a) (type-error (c) (type-error-datum c)))))
  (#t #t #t nil #t nil #t #t a))

(deftest "suppressing undefined reader macros"
  (read-from-string "#-emacs-cl #% 1 2")
  2)

(unless (el:|featurep| 'el:|xemacs|)
  (deftest "accessing hash tables"
    (let ((eq-ht (make-hash-table :test #'eq))
	  (eql-ht (make-hash-table))
	  (equal-ht (make-hash-table :test #'equal)))
      ;;(equalp-ht (make-hash-table :test #'equalp)))
      (setf (gethash 'foo eq-ht) 1)
      (setf (gethash #\A eql-ht) 2)
      (setf (gethash (list 1 2 3) equal-ht) 3)
      ;;(setf (gethash "foo" equalp-ht) 4)
      (list (gethash 'foo eq-ht)
	    (gethash #\A eql-ht)
	    (gethash (list 1 2 3) equal-ht)))
      ;;(gethash "FOO" equalp-ht)))
    (1 2 3))) ;4)))

(deftest "declare in do and dolist"
  (list
   (do ((i 0 (1+ i)))
       ((>= i 10)
	42)
     (declare (fixnum i)))
   (dolist (x '(1 2 3) 17)
     (declare (fixnum x))
     x))
  (42 17))

(defun compose (fn1 fn2)
  (lambda (&rest args)
    (funcall fn1 (apply fn2 args))))

(defun curry (fn &rest args1)
  (lambda (&rest args2)
    (apply fn (append args1 args2))))

(defun rcurry (fn &rest args2)
  (lambda (&rest args1)
    (apply fn (append args1 args2))))

(deftest "merging pathname directories"
  ;;(pathname-directory (merge-pathnames "a/b/c.d" "/x/y/z"))
  (mapcar (compose #'pathname-directory (curry #'apply #'merge-pathnames))
	  '(("a.b"     "x/y/z")
	    ("a/b/c.d" "/x/y/z")))
  ((:relative "x" "y")
   (:absolute "x" "y" "a" "b")))

(deftest "butlast"
  (list (butlast (list 1 2))
	(butlast (list 1))
	(butlast nil))
  ((1) nil nil))

(deftest "case"
  (list (case 'white
	  (black 'red)
	  (white 'green))
	(case 'bar
	  ((1 2 3) 42)
	  ((foo bar baz) 17)))
  (green 17))

(deftest "remove-if-not"
  (remove-if-not #'oddp '(1 2 3 4 5 6))
  (1 3 5))

(deftest "remove-if sequence bounds, order, and element type"
  (list (remove-if #'oddp #(1 3 4 5 7) :start 1 :end 4 :count 1 :from-end t)
        (remove-if #'oddp '(1 3 4 5 7) :start 1 :end 4 :count 1)
        (remove-if #'oddp #(1 3 4) :count 0)
        (remove-if #'upper-case-p "aBcD")
        (remove-if #'zerop #*1010)
        (remove-if #'oddp #((1) (2) (3)) :key #'first)
        (remove-if-not #'oddp #(1 2 3)))
  (#(1 3 4 7) (1 4 5 7) #(1 3 4) "ac" #*11 #((2)) #(1 3)))

(deftest "tree substitution with keys and shared predicates"
  (list (sublis '((t . "yes")) '(a 2 (3 4)) :key (lambda (x) (and (integerp x) (evenp x))))
        (sublis '((1 . x) (2 . y)) '(1 (2 3) . 1))
        (subst-if-not 'x #'consp '(1 (2)))
        (nsubst-if-not 'x #'listp (list 1 (list 2 "a") nil))
        (subst 'x 3 '(1 2 3 4) :test #'equal)
        (length (subst 1 2 (make-list 50000 :initial-element 2)))
        (tree-equal '(1 (2 . 3)) '(1 (2 . 4)))
        (tree-equal '(1 ("a")) '(1 ("A")) :test-not (lambda (x y) (eql x 5))))
  ((a "yes" (3 "yes")) (x (y 3) . x) (x (x . x) . x) (x (x x) nil)
   (1 2 x 4) 50000 nil #t))

(deftest "set operations apply the key to both lists and keep the order of arguments"
  (flet ((ordered (function)
           (sort (funcall function (list 1 2 3) (list 13 14 15)
                          :test (lambda (x y) (assert (< x 10 y)) (= (+ x 10) y)))
                 #'<))
         (type-error-p (function)
           (handler-case (progn (funcall function) nil)
             (type-error () t))))
    (list (ordered #'union) (ordered #'intersection)
          (ordered #'set-difference) (ordered #'set-exclusive-or)
          (union '((a 1)) '((a 2)) :key #'car)
          (subsetp '((a . 1)) '((b . 1) (a . 2)) :key #'car)
          (adjoin '(a 1) '((a 2)) :key #'car)
          (rassoc-if-not #'evenp '((a . 2) nil (b . 3)))
          (type-error-p (lambda () (union '(1 . 2) nil)))
          (type-error-p (lambda () (nthcdr -1 '(1))))
          (type-error-p (lambda () (nthcdr 3 '(1 . 2))))
          (type-error-p (lambda () (mapcar #'1+ '(1 . 2))))
          (handler-case (union nil nil :bad t)
            (program-error () t))))
  ((1 2 13 14 15) (3) (1 2) (1 2 14 15) ((a 2)) #t ((a 2)) (b . 3)
   #t #t #t #t #t))

(deftest "substitution on all sequences honors bounds, count and direction"
  (list (substitute 'x 1 '(1 2 1 1) :count 1)
        (substitute 'x 1 '(1 2 1 1) :count 2 :from-end t)
        (substitute 'x 1 #(1 2 1 1) :start 1 :end 3)
        (substitute-if #\- #'upper-case-p "aBcDE" :count 2 :from-end t)
        (substitute-if-not 'x #'oddp '(1 2 3 4) :key #'1+)
        (nsubstitute-if-not 1 #'zerop (copy-seq #*0110))
        (nsubstitute 'x 1 (list 1 2 1) :count -1)
        (let* ((list (list 1 2 1))
               (new (substitute 'x 1 list)))
          (list list new)))
  ((x 2 1 1) (1 2 x x) #(1 2 x 1) "aBc--" (x 2 x 4) #*0110 (1 2 1)
   ((1 2 1) (x 2 x))))

(deftest "searching from the end and mismatches"
  (list (find-if #'oddp '(1 2 3 4) :from-end t :end 2)
        (position 1 #(1 1 1) :from-end t :start 1 :end 2)
        (position-if #'oddp '(1 2 3) :start 1 :from-end t :end 2)
        (search "ab" "ababab" :from-end t :end2 5)
        (search '(1) '(1 2 1) :start2 1)
        (search "" "abc" :from-end t)
        (mismatch "abc" "xbc" :from-end t)
        (mismatch "xabc" "abc" :from-end t)
        (mismatch '(1 2 3) #(1 2))
        (mismatch "abc" "abc" :from-end t))
  (1 1 nil 2 2 3 1 1 2 nil))

(deftest "duplicates are removed at the right end, within bounds"
  (list (remove-duplicates '(a b a c a))
        (remove-duplicates '(a b a c a) :from-end t)
        (remove-duplicates #(a a b a a) :start 1 :end 4)
        (remove-duplicates '(1 2 5 3) :test #'<)
        (remove-duplicates "aBAb" :test #'char-equal :from-end t))
  ((b c a) (a b c) #(a b a a) (5 3) "aB"))

(deftest "sequence functions check indices, types and lengths"
  (flet ((type-errors (&rest functions)
           (mapcar (lambda (function)
                     (handler-case (progn (funcall function) :none)
                       (type-error () t)))
                   functions)))
    (type-errors (lambda () (elt '(1 2) 2))
                 (lambda () (elt (vector 1 2) -1))
                 (lambda () (elt (make-array 3 :fill-pointer 1) 2))
                 (lambda () (find 1 '(3 . 2)))
                 (lambda () (subseq '(1 2) 1 3))
                 (lambda () (fill (list 1 2) 0 :start 2 :end 1))
                 (lambda () (make-sequence '(vector * 2) 3))
                 (lambda () (concatenate '(string 3) "ab"))
                 (lambda () (merge 'symbol (list 1) (list 2) #'<))
                 (lambda () (map 'integer #'identity '(1)))))
  (t t t t t t t t t t))

(deftest "map-into sets the fill pointer"
  (let ((vector (make-array 5 :fill-pointer 1 :initial-element 0)))
    (map-into vector #'+ '(1 2 3) #(10 20 30 40))
    (list vector (map-into (list 1 2 3) #'1+ '(5)) (elt vector 2)))
  (#(11 22 33) (6 2 3) 33))

(deftest "destructuring-bind"
  (list
   (destructuring-bind (&rest a) nil
     a)
   (destructuring-bind (a &optional b (c 42 d) &rest e) '(1 2 3 4 5)
     (list a b c d e))
   (destructuring-bind (a &optional b (c 42 d) &body e) '(1)
     (list a b c d e))
   (destructuring-bind (foo &key bar baz) '(1 :bar 2 :baz 3)
     (list baz bar foo))
   (destructuring-bind (&rest foo &key bar baz) '(:bar 2 :baz 3)
     (list foo bar baz))
   (destructuring-bind (&key (foo 10) (bar 20)) '(:foo 30)
     (list foo bar))
   (destructuring-bind (&key (foo 10 foop) (bar 20 barp)) '(:bar 30)
     (list foo foop bar barp))
   (destructuring-bind (&key ((foo bar))) '(foo 42) bar)
   (destructuring-bind (x . y) '(1 2 3) (list x y))
   (destructuring-bind (&whole w) () w)
   (destructuring-bind (&whole w) 42  w)
   (destructuring-bind (&whole w) '(42)  w)
   (destructuring-bind (&whole w &rest x) () (list w x))
   (destructuring-bind (&whole w x) '(42) (list w x)))
  (nil
   (1 2 3 t (4 5))
   (1 nil 42 nil nil)
   (3 2 1)
   ((:bar 2 :baz 3) 2 3)
   (30 20)
   (10 nil 30 t)
   42
   (1 (2 3))
   ()
   42
   (42)
   (() ())
   ((42) 42)))

(deftest "butlast"
  (let (lst foo)
    (list
     (setq lst '(1 2 3 4 5 6 7 8 9))
     (butlast lst)
     (butlast lst 5)
     (butlast lst (+ 5 5))
     lst
     (progn
       (setq lst (list 1 2 3 4 5 6 7 8 9))
       (nbutlast lst 3))
     lst
     (nbutlast lst 99)
     lst
     (butlast '(a b c d))
     (butlast '((a b) (c d)))
     (butlast '(a))
     (butlast nil)
     (setq foo (list 'a 'b 'c 'd))
     (progn
       (setq foo (list 'a 'b 'c 'd))
       (nbutlast foo))
     foo
     (nbutlast (list 'a))
     (nbutlast '())
     (butlast '(1 2 3 . 4) 0)
     (butlast '(1 2 3 . 4) 1)
     (butlast '(1 2 3 . 4) 2)))
  ((1 2 3 4 5 6 7 8 9)
   (1 2 3 4 5 6 7 8)
   (1 2 3 4)
   nil
   (1 2 3 4 5 6 7 8 9)
   (1 2 3 4 5 6)
   (1 2 3 4 5 6)
   nil
   (1 2 3 4 5 6)
   (a b c)
   ((a b))
   nil
   nil
   (a b c d)
   (a b c)
   (a b c)
   nil
   nil
   (1 2 3)
   (1 2)
   (1)))

(deftest "last"
  (let (x)
    (list
     (last nil)
     (last '(1 2 3))
     (last '(1 2 . 3))
     (setq x (list 'a 'b 'c 'd))
     (last x)
     (progn
       (setq x (list 'a 'b 'c 'd))
       (rplacd (last x) (list 'e 'f))
       x)
     (last x)
     (last '(a b c))
     (last '(a b c) 0)
     (last '(a b c) 1)
     (last '(a b c) 2)
     (last '(a b c) 3)
     (last '(a b c) 4)
     (last '(a . b) 0)
     (last '(a . b) 1)
     (last '(a . b) 2)))
  (nil
   (3)
   (2 . 3)
   (a b c d)
   (d)
   (a b c d e f)
   (f)
   (c)
   ()
   (c)
   (b c)
   (a b c)
   (a b c)
   b
   (a . b)
   (a . b)))

(deftest "ldiff and tailp"
  (let ((lists '#((a b c) (a b c . d)))
	(result nil))
    (dotimes (i (length lists) (nreverse result))
      (let ((list (aref lists i)))
	(let ((objects (vector list (cddr list) (copy-list (cddr list))
			       '(f g h) '() 'd 'x)))
	  (dotimes (j (length objects))
	    (let ((object (aref objects j)))
	      (push (tailp object list) result)
	      (push (ldiff list object) result)))))))
  (#t	nil
   #t	(a b)
   nil	(a b c)
   nil	(a b c)
   #t	(a b c)
   nil	(a b c)
   nil	(a b c)
   #t	nil
   #t	(a b)
   nil	(a b c . d)
   nil	(a b c . d)
   nil	(a b c . d)
   #t	(a b c)
   nil	(a b c . d)))

(deftest "every, some, notevery, and notany"
  (list
   (every #'characterp "abc")
   (some #'= '(1 2 3 4 5) '(5 4 3 2 1))
   (notevery #'< '(1 2 3 4) '(5 6 7 8) '(9 10 11 12))
   (notany #'> '(1 2 3 4) '(5 6 7 8) '(9 10 11 12)))
  (#t #t nil #t))

(deftest "printing a symbol named ||"
  (prin1-to-string '||)
  "||")

(deftest "reading escaped gensyms"
  (princ-to-string
   (list (read-from-string "#:|foo|") (read-from-string "#:||")))
  "(foo )")

(deftest "nested macrolets"
  (macrolet ((foo () ''win))
    (macrolet ((foo () ''lose)) nil)
    (foo))
  win)

(deftest "reading a zero length bit vector"
  (prin1-to-string (read-from-string "#*"))
  "#*")

(deftest "array-dimensions"
  (array-dimensions "abc")
  (3))

(deftest "multiple-value-setq"
  (let (x y z)
    (multiple-value-setq (x y z) (values 1 2 3))
    (list x y z))
  (1 2 3))

(unless (el:|featurep| 'el:|xemacs|)
  (deftest "rational"
    (rational 8.0e20)
    800000000000000000000))

(deftest "exact reciprocals"
  (let ((large 123456789123456789))
    (list (/ 1) (/ -2) (/ #c(1 2))
          (and (= (/ (complex 0 large)) (complex 0 (/ (- large)))) t)
          (and (= (/ (complex 0 most-negative-fixnum))
                  (complex 0 (/ (- most-negative-fixnum)))) t)
          (handler-case (/ 0) (division-by-zero () :division-by-zero))))
  (1 -1/2 #c(1/5 -2/5) t t :division-by-zero))

(unless (el:|featurep| 'el:|xemacs|)
  (deftest "truncate"
    (truncate 5075863620026369.0)
    5075863620026369))

(deftest "floor and ceiling"
  (list (floor -1/2)
	(floor 1/2)
	(ceiling -1/2)
	(ceiling 1/2))
  (-1 0 0 1))

(deftest "plusp and minusp"
  (list (plusp 1/2)
	(plusp 100000000000000000/3)
	(plusp -100000000000000000/3)
	(minusp 100000000000000000/3)
	(minusp -100000000000000000/3))
  (#t #t nil nil #t))

(deftest "logand, logior, and logxor"
  (list
   (logand 8236387328762348762138787623487 1234978634857634056)
   (logior 8236387328762348762138787623487 1234978634857634056)
   (logxor 8236387328762348762138787623487 1234978634857634056))
  (72761281498746888
   8236387328763510979492146510655
   8236387328763438218210647763767))
  
(deftest "typep"
  (list
   (typep 42 '(unsigned-byte 9))

   (typep #() 'vector)
   (typep #() '(vector *))
   (typep #() '(vector t))
   (typep #() '(vector bit))
   (typep #() '(vector * 0))
   (typep #() '(vector * 1))

   (typep #() 'array)
   (typep #() '(array *))
   (typep #() '(array * *))
   (typep #() '(array * 1))
   (typep #() '(array * (*)))
   (typep #() '(array * (0)))
   (typep #() '(array * (1))))
  (#t
   #t #t #t nil #t nil
   #t #t #t #t #t #t nil))

(deftest "expt"
  (expt 1/2 -1)
  2)

(deftest "length"
  (length (make-array 3 :adjustable t))
  3)

(deftest "adjustable vector preserves contents"
  (let ((v (make-array 2 :adjustable t :initial-contents '(10 20))))
    (list (eq v (adjust-array v 4 :initial-element 0))
          (length v) (aref v 1) (aref v 3)
          (eq v (adjust-array v 1)) (length v) (aref v 0)))
  (#t 4 20 0 #t 1 10))

(deftest "multidimensional specialized arrays"
  (let ((bits (make-array '(2 3) :element-type 'bit
                                 :initial-contents '((0 1 1) (1 0 0))))
        (chars (make-array '(2 2) :element-type 'character
                                  :initial-element #\a)))
    (setf (aref chars 1 0) #\b)
    (list (aref bits 1 0) (aref (bit-not bits) 1 0) (array-dimensions bits)
          (row-major-aref chars 2) (aref chars 0 1)
          (array-element-type chars)))
  (1 0 (2 3) #\b #\a character))

(deftest "array subscripts are checked in every dimension"
  (let ((a (make-array '(2 3))))
    (list (array-in-bounds-p a 1 2) (array-in-bounds-p a 0 3)
          (handler-case (aref a 0 3) (error () :error))
          (handler-case (aref a 1) (error () :error))))
  (#t nil :error :error))

(deftest "displaced arrays share elements at an offset"
  (let* ((a (make-array '(2 3) :initial-contents '((1 2 3) (4 5 6))))
         (v (make-array 4 :displaced-to a :displaced-index-offset 1))
         (w (make-array 2 :displaced-to v :displaced-index-offset 2)))
    (setf (aref w 0) :new)
    (list (aref a 1 0) (coerce v 'list) (subseq v 2) (length w)
          (multiple-value-list (array-displacement w))
          (eq (array-displacement v) a)
          (multiple-value-list (array-displacement #(1)))))
  (:new (2 3 :new 5) #(:new 5) 2 (#(2 3 :new 5) 2) #t (nil 0)))

(deftest "simple arrays are neither adjustable nor have fill pointers"
  (mapcar (lambda (a)
            (list (typep a 'simple-array) (adjustable-array-p a)
                  (array-has-fill-pointer-p a)))
          (list (make-array '(2 2)) (make-array 2 :adjustable t)
                (make-array 2 :fill-pointer 0)
                (make-array 2 :displaced-to (make-array 4))))
  ((#t nil nil) (nil #t nil) (nil #t #t) (nil #t nil)))

(deftest "vector-push-extend keeps the element type"
  (let ((s (make-array 1 :element-type 'character :fill-pointer 0
                         :adjustable t))
        (b (make-array 1 :element-type 'bit :fill-pointer 0 :adjustable t)))
    (list (vector-push #\a s) (vector-push #\b s) (vector-push-extend #\b s)
          s (vector-pop s) (fill-pointer s)
          (vector-push-extend 1 b) (vector-push-extend 0 b) b
          (array-element-type b)))
  (0 nil 1 "ab" #\b 1 0 1 #*10 bit))

(deftest "adjust-array keeps elements by subscript"
  (let ((a (make-array '(2 3) :adjustable t
                              :initial-contents '((1 2 3) (4 5 6)))))
    (list (eq a (adjust-array a '(3 2) :initial-element 0))
          (equalp a #2a((1 2) (4 5) (0 0)))))
  (#t #t))

(deftest "upgraded array element types"
  (mapcar #'upgraded-array-element-type
          '((integer 0 1) (integer (0) (1)) (unsigned-byte 1) (mod 3) fixnum
            (integer 0) standard-char (member 0 1) symbol (eql #\a)
            single-float nil))
  (bit nil bit t t t character bit t character t nil))

(deftest "mapping and concatenating to a bit vector"
  (list (map 'bit-vector #'identity '(1 0 1)) (map 'bit-vector #'identity nil)
        (concatenate 'bit-vector #*10 '(1)))
  (#*101 #* #*101))

(deftest "bit operations"
  (list (bit-and #*0011 #*0101) (bit-andc1 #*0011 #*0101)
        (bit-andc2 #*0011 #*0101) (bit-eqv #*0011 #*0101)
        (bit-ior #*0011 #*0101) (bit-nand #*0011 #*0101)
        (bit-nor #*0011 #*0101) (bit-orc1 #*0011 #*0101)
        (bit-orc2 #*0011 #*0101) (bit-xor #*0011 #*0101)
        (let ((a (copy-seq #*0011))) (list (eq a (bit-not a t)) a)))
  (#*0001 #*0100 #*0010 #*1001 #*0111 #*1110 #*1000 #*1101 #*1011 #*0110
   (#t #*1100)))

(deftest "typep returns one value and accepts deftyped class objects"
  (list (multiple-value-list (typep 1 '(integer 0 2)))
        (multiple-value-list (typep #(1) (find-class 'vector))))
  ((#t) (#t)))

(defgeneric precedence-example (left right)
  (:argument-precedence-order right left))
(defmethod precedence-example ((left string) right) :left)
(defmethod precedence-example (left (right integer)) :right)

(deftest "generic function argument precedence"
  (unwind-protect
      (list (precedence-example "text" 1)
            (progn
              (defgeneric precedence-example (left right)
                (:argument-precedence-order left right))
              (precedence-example "text" 1))
            (handler-case
                (eval '(defgeneric invalid-precedence (left right)
                         (:argument-precedence-order right right)))
              (program-error () :invalid)))
    (defgeneric precedence-example (left right)
      (:argument-precedence-order right left)))
  (:right :left :invalid))

(defvar *struct-default* 0)
(defstruct (test-point (:conc-name pt-) (:constructor test-point (x &optional y &aux (z x)))
                       (:constructor make-test-point))
  "A point."
  x (y (incf *struct-default*) :read-only t) z)
(defstruct (test-point-3d (:include test-point (x 10)) (:conc-name pt-)) w)
(defstruct (test-row (:type list) :named (:initial-offset 1)) a (b 2))
(defstruct (test-wide-row (:type list) :named (:include test-row) (:initial-offset 2)) c)

(deftest "defstruct options"
  (let* ((*struct-default* 0)
         (p (test-point 1))
         (q (make-test-point-3d :w 4)))
    (setf (pt-x p) 7)
    (list (pt-x p) (pt-y p) (pt-z p) (pt-x q) (pt-y q) (pt-w q)
          (test-point-p q) (test-point-3d-p p) (typep q 'test-point)
          (handler-case (pt-w p) (type-error () :type-error))
          (documentation 'test-point 'structure)
          (equalp p (copy-test-point p))
          (make-test-row :a 1)
          (make-test-wide-row :a 1 :c 3)
          (test-row-p (make-test-wide-row))
          (test-wide-row-c (make-test-wide-row :c 5))
          (typep (find-class 'test-point) 'structure-class)))
  (7 1 1 10 2 4 #t nil #t :type-error "A point." #t (nil test-row 1 2)
   (nil test-row 1 2 nil nil test-wide-row 3) #t 5 #t))

(deftest "universal time round trip"
  (list (multiple-value-list (decode-universal-time 0 0))
        (multiple-value-list (decode-universal-time 3913056000 -1/2))
        (encode-universal-time 0 30 0 1 1 2024 -1/2)
        (let ((now (get-universal-time)))
          (= now (apply #'encode-universal-time
                        (subseq (multiple-value-list (decode-universal-time now))
                                0 6)))))
  ((0 0 0 1 1 1900 0 nil 0) (0 30 0 1 1 2024 0 nil -1/2) 3913056000 #t))

(deftest "compile-file pathnames and load designators"
  (list (equal (pathname-directory (compile-file-pathname "a/b.lisp"))
               (pathname-directory (merge-pathnames "a/b.lisp")))
        (equal (pathname-directory
                (compile-file-pathname "a/b.lisp" :output-file "c/d"))
               (pathname-directory (merge-pathnames "c/d")))
        (load (make-string-input-stream "(defun loaded-from-string () 3)"))
        (loaded-from-string)
        (load "no-such-file" :if-does-not-exist nil)
        (handler-case (load "no-such-file") (file-error () :file-error))
        (multiple-value-list (with-compilation-unit () (values 1 2))))
  (#t #t #t 3 nil :file-error (1 2)))

(deftest "compile-file"
  (progn
    (with-open-file (f "temporary.lisp" :direction :output
                                     :if-exists :supersede)
      (format f "(defun foo () #*11111111111010110101)~@
                 (defvar *bar* '#1=(1 . 1))~@
		 (defun bar () (let ((*bar* t)) (foo)))~@
		 (defvar *baz* #'foo)~@
                 (defun literal-in-loop ()~@
                   (loop for (nil item) in '((:skip :item))~@
                         collect '#:literal))~@
                 (defun compiled-forward-reader () #'emacs-cl::test-forward-target)~@
                 (defun emacs-cl::test-forward-target () :forward)~@
                 (defvar *compiled-argument* :outside)~@
                 (defun observe-compiled-argument () *compiled-argument*)~@
                 (defun use-compiled-argument~@
                     (value *compiled-argument*~@
                      &optional (default (list value (observe-compiled-argument))))~@
                   (list default value (observe-compiled-argument)))~@
                 (macrolet ((small-type () '(quote (integer 1 4))))~@
                   (deftype compiled-small () (small-type)))~@
                 (defmacro compiled-nested-key ((() &key value)) value)"))
    (let ((*compile-print* nil)
	  (*compile-verbose* nil)
	  (*load-print* nil)
	  (*load-verbose* nil))
      (let ((output (compile-file "temporary.lisp")))
        (load output)
        (when el:|emacs-cl-native-compiler|
          (assert (el:|subr-native-elisp-p| #'foo)))
        (delete-file output))
      (bar))
    (delete-file "temporary.lisp")
    (let ((literal (first (literal-in-loop))))
      (list (foo) (symbol-name literal) (symbol-package literal)
            (use-compiled-argument :value :inside) (observe-compiled-argument)
            (typep 3 'compiled-small) (typep 5 'compiled-small)
            (funcall (compiled-forward-reader))
            (eval '(compiled-nested-key (() :value 42))))))
  (#*11111111111010110101 "LITERAL" nil ((:value :inside) :value :inside) :outside #t nil :forward 42))

(deftest "compile preserves the identity of constants in returned functions"
  (let* ((literal (vector (gensym)))
         (maker (compile nil `(lambda () (lambda () ',literal))))
         (function (funcall maker)))
    (when el:|emacs-cl-native-compiler|
      (assert (el:|subr-native-elisp-p| maker))
      (assert (el:|subr-native-elisp-p| function)))
    (eq literal (funcall function)))
  #t)

(defvar *test-special* :global)
(defun test-special () *test-special*)

(defun values-in-all-modes (form)
  "The values of FORM, if the interpreter, COMPILE and COMPILE-FILE agree."
  (with-open-file (f "temporary.lisp" :direction :output
                                     :if-exists :supersede)
    (format f "(defun form-in-file () ~S)" form))
  (let* ((*error-output* (make-broadcast-stream))
         (file (compile-file "temporary.lisp"))
         (results nil))
    (load file)
    (delete-file file)
    (delete-file "temporary.lisp")
    (dolist (function (list (lambda () (eval form))
                            (compile nil `(lambda () ,form))
                            #'form-in-file))
      (pushnew (multiple-value-list
                (block nil
                  (handler-bind ((error (lambda (c) (return (type-of c)))))
                    (funcall function))))
               results :test #'equalp))
    (if (null (rest results)) (first results) (cons :differ results))))

(define-modify-macro test-appendf (&optional first &rest more) append)
(defsetf test-ends (list &key from-end) (start end)
  `(if ,from-end
       (progn (setf (car ,list) ,end) (values ,end ,start))
       (progn (setf (car ,list) ,start) (values ,start ,end))))

(deftest "setf expansions work in all modes"
  (mapcar #'values-in-all-modes
          '((let ((x (vector 1 2 3)) (i 0))
              (setf (apply #'aref x (incf i) nil) :new)
              (list x i))
            (let (a b c d)
              (setf (values a (values b c) d) (values 1 2 3))
              (list a b c d))
            (let ((v (vector '(a) '(b))) (i 0))
              (test-appendf (svref v (incf i)) '(c) '(d))
              v)
            (let ((l (list 0)))
              (list (multiple-value-list
                     (setf (test-ends l :from-end t) (values 1 2)))
                    l))
            (let ((x (list 1 2)))
              (funcall #'(setf cadr) 3 x)
              x)
            (let ((i 0) (x (list nil)))
              (symbol-macrolet ((y (car (progn (incf i) x))))
                (multiple-value-setq (y) i))
              x)
            (let ((x 1) (y 2))
              (multiple-value-list (shiftf (values x y) (floor 10 3))))))
  (((#(1 :new 3) 1)) ((1 2 nil 3)) (#((a) (b c d))) (((2 1) (2)))
   ((1 3)) ((1)) ((1 2))))

(define-symbol-macro test-symbol-macro (car *test-symbol-macro-list*))
(defvar *test-symbol-macro-list* (list 1))

(deftest "standard places with defaults and global symbol macros"
  (mapcar #'values-in-all-modes
          '((let ((x (list :a 1)) (h (make-hash-table)))
              (incf (getf x :a))
              (incf (getf x :b 10))
              (incf (gethash :c h 5))
              (list (copy-list x) (gethash :c h)
                    (remf x :a) (remf x :a) x))
            (let ((v (vector 1 2 3)) (i 0))
              (psetf (svref v (incf i)) (incf i) (svref v (incf i -1)) i)
              v)
            (progn (setf test-symbol-macro 4) *test-symbol-macro-list*)))
  ((((:b 11 :a 2) 6 #t nil (:b 11))) (#(1 1 3)) ((4))))

(deftest "typecase, iteration and structures work in all modes"
  (mapcar #'values-in-all-modes
          '((typecase 1 (t :good) (otherwise :bad))
            (let ((n 0))
              (list (dotimes (i (incf n 3) (list i n))
                      (declare (type integer i))
                      (when (< i 2) (go skip))
                      (incf n 10)
                      skip)
                    (dotimes (i -3 i))))
            (let ((x :good))
              (declare (special x))
              (let ((x :bad)) (do () (t x) (declare (special x)))))
            (equalp (list 1 #\a "ab" (vector 'x)) (list 1.0 #\A "AB" (vector 'x)))))
  ((:good) (((3 13) 0)) (:good) (#t)))

(deftest "special parameters are bound in all modes"
  (mapcar #'values-in-all-modes
          '(((lambda (&optional (*test-special* 7) (y (test-special)))
               (list y (test-special))))
            ((lambda (&key ((:foo *test-special*) *test-special*) (y (test-special)))
               (list y (test-special)))
             :foo 2)
            ((lambda (&rest *test-special*) (test-special)) 1 2)
            ((lambda (&aux (*test-special* 8) (y (test-special))) y))
            (list (catch 'a (let ((*test-special* 5)) (throw 'a (test-special))))
                  (test-special))
            (let ((x 1))
              (declare (special x))
              (let ((x 2))
                (list x (locally (declare (special x)) x))))))
  (((7 7)) ((2 2)) ((1 2)) (8) ((5 :global)) ((2 1))))

(deftest "handler-case and check-type"
  (mapcar #'values-in-all-modes
          '((handler-case (values 3 4) (error () 1) (:no-error (a b) (list b a)))
            (handler-case (error "x") (error () 1) (:no-error (a b) (list b a)))
            (let ((r nil))
              (handler-case (unwind-protect (error "x") (push :cleanup r))
                (error () (push :clause r))))
            (handler-case
                (handler-bind ((error #'identity)) (error 'program-error))
              (program-error (c) (type-of c)))
            (let ((x 'a))
              (list (handler-bind ((type-error (lambda (c) (store-value 15 c))))
                      (check-type x number))
                    x))))
  (((4 3)) (1) ((:clause :cleanup)) (program-error) ((nil 15))))

(deftest "simple conditions"
  (mapcar (lambda (type)
            (let ((c (make-condition type :format-control "~A!"
                                          :format-arguments '(1))))
              (list (typep c 'simple-condition)
                    (simple-condition-format-control c)
                    (simple-condition-format-arguments c))))
          '(simple-condition simple-error simple-warning simple-type-error))
  ((#t "~A!" (1)) (#t "~A!" (1)) (#t "~A!" (1)) (#t "~A!" (1))))

(deftest "condition designators"
  (flet ((type-of-error (function)
           (handler-case (funcall function)
             (type-error () 'type-error)
             (error (c) (type-of c)))))
    (list (type-of (make-condition (find-class 'division-by-zero)))
          (type-of-error (lambda () (error (formatter "~A") 1)))
          (type-of-error (lambda () (error (make-condition 'control-error) 1)))
          (type-of-error (lambda () (warn 'simple-condition)))
          (type-of-error (lambda () (make-condition 'no-such-condition)))
          (typep (make-condition 'reader-error) 'parse-error)))
  (division-by-zero simple-error type-error type-error type-error #t))

(deftest "endless recursion is a storage condition"
  (labels ((recurse (x) (list (recurse x))))
    (handler-case (recurse 1)
      (storage-condition () :exhausted)))
  :exhausted)

(deftest "endless recursion in compiled code is a storage condition"
  (let ((f (compile nil '(lambda (f x) (list (funcall f f x))))))
    (handler-case (funcall f f 1)
      (storage-condition () :exhausted)))
  :exhausted)

(define-compiler-macro notinline-test (x) `(list :macro ,x))
(defun notinline-test (x) (list :function x))

(deftest "NOTINLINE turns off compiler macros"
  (mapcar (lambda (body) (funcall (compile nil `(lambda (x) ,@body)) 1))
          '(((notinline-test x))
            ((declare (notinline notinline-test)) (notinline-test x))
            ((declare (notinline notinline-test))
             (locally (declare (inline notinline-test)) (notinline-test x)))))
  ((:macro 1) (:function 1) (:macro 1)))

(defgeneric traced-generic-test (x))

(deftest "a traced generic function takes new methods"
  (progn
    (trace traced-generic-test)
    (unwind-protect
         (let ((output (with-output-to-string (*trace-output*)
                         (eval '(defmethod traced-generic-test ((x t)) (list x)))
                         (assert (equal (traced-generic-test 1) '(1))))))
           (list (trace) (plusp (length output))))
      (untrace traced-generic-test)))
  ((traced-generic-test) #t))

(deftest "SYMBOL-FUNCTION accepts whatever is FBOUNDP"
  (list (symbol-function 'with-standard-io-syntax) (symbol-function 'if)
        (functionp (symbol-function 'car))
        (handler-case (symbol-function (gensym)) (undefined-function () :none)))
  (nil nil #t :none))

(deftest "host objects have a type and a description"
  (let ((buffer (el:|current-buffer|)))
    (list (typep buffer (type-of buffer)) (typep 1 (type-of buffer))
          (plusp (length (prin1-to-string buffer)))
          (plusp (length (with-output-to-string (s) (describe buffer s))))
          (plusp (length (with-output-to-string (s) (describe *readtable* s))))))
  (#t nil #t #t #t))

(deftest "describe works on objects of every kind"
  (mapcar (lambda (object)
            (plusp (length (with-output-to-string (s) (describe object s)))))
          (list 'car t '(1 2) 3 "s" #(1 2) (make-condition 'type-error)
                (make-condition 'simple-error)))
  (#t #t #t #t #t #t #t #t))

(defgeneric eql-method-printing-test (x))
(defmethod eql-method-printing-test ((x (eql 3))) x)

(deftest "methods on EQL specializers print"
  (not (search "(EQL 3)"
               (prin1-to-string (first (closette:generic-function-methods
                                        #'eql-method-printing-test)))))
  nil)

(deftest "forms return the right number of values in all modes"
  (mapcar #'values-in-all-modes
          '((let ((x 1)) (floor 7 2) x)
            (if (floor 7 2) 1 2)
            (cons (floor 7 2) nil)
            (values 1 (floor 7 2) 3)
            (cond ((floor 7 2)))
            (block a (list (return-from a (values 1 2))))
            (unwind-protect (values 1 2) (floor 7 2))
            (mapcar #'floor '(7 8) '(2 3))
            (let (a) (multiple-value-setq (a) (values 1 2)))
            (tagbody (values 1 2))))
  ((1) (1) ((3)) (1 3 3) (3) (1 2) (1 2) ((3 2)) (1) (nil)))

(deftest "exits reach the right activation in all modes"
  (mapcar #'values-in-all-modes
          '((labels ((f (n k)
                       (block b
                         (if (= n 0)
                             (funcall k)
                             (f (1- n) (or k (lambda () (return-from b n)))))
                         (list :fell n))))
              (f 3 nil))
            (let ((x 0))
              (tagbody
                 (setq x 1)
                 (go 2)
               1 (incf x 100)
                 (go 3)
               2 (mapc (lambda (y) (when (= y 3) (go 1)) (incf x y)) '(1 2 3 4))
               3)
              x)
            (block nil (unwind-protect (return 1) (return 2)))
            (funcall (block nil (return (lambda () (return 1)))))
            (block nil
              (handler-bind ((error (lambda (c) (return (values (type-of c) 1)))))
                (car 1)))))
  ((3) (104) (2) (control-error) (type-error 1)))

(deftest "argument mistakes are program errors in all modes"
  (mapcar #'values-in-all-modes
          '(((lambda (&optional (a 5)) a) 1 2)
            ((lambda (a) a) 1 2)
            ((lambda (&key a) a) :b 1)
            ((lambda (&key a) a) :b 1 :allow-other-keys t :a 9)
            ((lambda (&key a) a) :a)))
  ((program-error) (program-error) (program-error) (9) (program-error)))

(deftest "places are evaluated once and in order in all modes"
  (mapcar #'values-in-all-modes
          '((let ((l (list 1 2 3)) (i 0))
              (rotatef (nth (incf i) l) (nth i l) (nth (1+ i) l))
              (list l i))
            (let ((l (list 1 2 3)))
              (if (pop l) (pop l) 0))
            (let ((o nil))
              (flet ((a () (push 1 o) 3) (b () (push 2 o) 2))
                (when (> (a) (b)) o)))))
  ((((1 3 2) 1)) (2) ((2 1))))

(deftest "literal vectors in a compiled file keep their symbols"
  (values-in-all-modes '(eq (svref '#(foo) 0) 'foo))
  (#t))

(deftest "compiled auxiliary parameters initialize in order"
  (funcall (compile nil '(lambda (x &aux (y (+ x 1)) (z (* y 2)))
                          (list y z)))
           5)
  (6 12))

(deftest "multiple-value-bind initializes and restores special variables"
  (let ((*multiple-bind-test* :outer))
    (declare (special *multiple-bind-test*))
    (list (multiple-value-bind (local *multiple-bind-test*)
              (values :lexical :inner)
            (declare (special *multiple-bind-test*))
            (list local *multiple-bind-test*))
          *multiple-bind-test*))
  ((:lexical :inner) :outer))

(deftest "symbol-macrolet"
  (symbol-macrolet ((x y))
    (let ((y nil))
      (setf x 42)
      y))
  42)

(deftest "not and null"
  (list (not nil) (null nil))
  (t t))

(deftest "nested handler-bind"
  (block foo
    (handler-bind ((error (lambda (c) (return-from foo 'lose))))
      (handler-bind ((error (lambda (c) (return-from foo 'win))))
	(error "error"))))
  win)

(deftest "load-time-value"
  (list (load-time-value (list 1 2 3))
	(progn
	  (fmakunbound '*value*)
	  (with-open-file (f "temporary.lisp" :direction :output
                                     :if-exists :supersede)
	    (format f "(defparameter *value* (list 1 2 3))~@
                       (defparameter *load-time-value*~@
				     (load-time-value *value*))"))
	  (let ((*compile-print* nil)
		(*compile-verbose* nil)
		(*load-print* nil)
		(*load-verbose* nil))
	    (let ((output (compile-file "temporary.lisp")))
	      (load output)
	      (delete-file output)))
          (delete-file "temporary.lisp")
	  *load-time-value*))
  ((1 2 3)
   (1 2 3)))

(deftest "complement"
  (list (funcall (complement (lambda () t)))
	(funcall (complement #'zerop) 0)
	(funcall (complement '=) 1 1))
  (nil nil nil))

(deftest "defclass"
  (let ((foo-class (defclass foo () ()))
	(bar-class (defclass bar (foo) ()))
	(foo-instance (make-instance 'foo))
	(bar-instance (make-instance 'bar)))
    (and (typep foo-class t)
	 (typep foo-class 'standard-class)
	 (typep foo-instance t)
	 (typep foo-instance 'standard-object)
	 (typep foo-instance 'foo)
	 (typep bar-class t)
	 (typep bar-class 'standard-class)
	 (typep bar-instance t)
	 (typep bar-instance 'standard-object)
	 (typep bar-instance 'foo)
	 (typep bar-instance 'bar)))
  #t)

(deftest "slot options and method combination"
  (progn
    (defclass shape ()
      ((name :initarg :name :initform "anonymous" :accessor shape-name)
       (log :initform nil :accessor shape-log)))
    (defclass circle (shape)
      ((radius :initarg :radius :reader circle-radius)))
    (defgeneric describe-shape (s))
    (defmethod describe-shape ((s shape))
      (push :shape (shape-log s))
      (list :shape (shape-name s)))
    (defmethod describe-shape ((s circle))
      (push :circle (shape-log s))
      (append (list :circle (circle-radius s)) (call-next-method)))
    (defmethod describe-shape :before ((s circle))
      (push :before (shape-log s)))
    (defmethod describe-shape :after ((s shape))
      (push :after (shape-log s)))
    (defmethod describe-shape :around ((s circle))
      (cons :around (call-next-method)))
    (let ((c (make-instance 'circle :radius 3))
	  (s (make-instance 'shape :name "box")))
      (list (describe-shape c)
	    (reverse (shape-log c))
	    (shape-name s)
	    (progn (setf (shape-name s) "crate") (shape-name s))
	    (typep c 'shape)
	    (typep s 'circle)
	    (subtypep 'circle 'shape)
	    (subtypep 'shape 'circle))))
  ((:around :circle 3 :shape "anonymous")
   (:before :circle :shape :after)
   "box" "crate" t nil t nil))

(deftest "slot-value"
  (let ((test-class (defclass test () (x y)))
	(test-instance (make-instance 'test)))
    (and (slot-exists-p test-instance 'x)
	 (slot-exists-p test-instance 'y)
	 (not (slot-exists-p test-instance 'z))
	 (not (slot-boundp test-instance 'x))
	 (not (slot-boundp test-instance 'y))
	 (setf (slot-value test-instance 'x) 42)
	 (slot-boundp test-instance 'x)
	 (not (slot-boundp test-instance 'y))
	 (eql (slot-value test-instance 'x) 42)
	 (slot-makunbound test-instance 'x)
	 (not (slot-boundp test-instance 'x))
	 (not (slot-boundp test-instance 'y))))
  t)

(deftest "find-symbol"
  (let* ((foo-package (make-package "foo" :use ()))
	 (bar-package (make-package "bar" :use ())))
    (use-package foo-package bar-package)
    (use-package bar-package foo-package)
    (prog1 (find-symbol "foo" foo-package)
      (unuse-package foo-package bar-package)
      (delete-package foo-package)
      (delete-package bar-package)))
  nil)

(deftest "package operators signal name conflicts that can be continued"
  (flet ((conflict-p (function)
           (block nil
             (handler-bind ((package-error
                              (lambda (c)
                                (return (not (null (find-restart 'continue c)))))))
               (funcall function)
               nil)))
         (names (symbols)
           (mapcar (lambda (s) (list (package-name (symbol-package s))
                                     (symbol-name s)))
                   symbols)))
    (dolist (name '("CONFLICT-C" "CONFLICT-B" "CONFLICT-A"))
      (when (find-package name) (delete-package name)))
    (let* ((a (make-package "CONFLICT-A" :use nil))
           (b (make-package "CONFLICT-B" :use nil))
           (c (make-package "CONFLICT-C" :use (list a)))
           (ax (intern "X" a))
           (bx (intern "X" b)))
      (export ax a)
      (export bx b)
      (list (package-used-by-list a)
            (conflict-p (lambda () (use-package b c)))
            (conflict-p (lambda () (import bx c)))
            (conflict-p (lambda () (make-package "CONFLICT-A")))
            (conflict-p (lambda () (delete-package a)))
            (conflict-p (lambda () (export bx a)))
            (handler-bind ((package-error #'continue))
              (use-package b c))
            (names (package-shadowing-symbols c))
            (multiple-value-list (unintern bx c))
            (shadowing-import bx c)
            (names (package-shadowing-symbols c))
            (conflict-p (lambda () (unintern bx c)))
            (let ((seen '()))
              (do-symbols (s c) (push s seen))
              (names seen))
            (eq (rename-package c "CONFLICT-D" '("CONFLICT-C")) c)
            (eq (find-package "CONFLICT-D") c)
            (delete-package c) (package-name c) (package-used-by-list a)
            (find-package "CONFLICT-C"))))
  ((#t) #t #t #t #t #t #t (("CONFLICT-A" "X")) (nil) #t (("CONFLICT-B" "X"))
   #t (("CONFLICT-B" "X")) #t #t #t nil nil nil))

(deftest "defpackage checks its options"
  (mapcar (lambda (options)
            (handler-case (progn (macroexpand `(defpackage "CHECKED" ,@options))
                                 nil)
              (program-error () t)))
          '(((:use) (:export "A" "B")) ((:foo)) ((:size 1) (:size 2))
            ((:shadow "A") (:intern "A")) ((:intern "A") (:export "A"))
            ((:import-from "CL" "CAR") (:shadowing-import-from "CL" "CAR"))))
  (nil #t #t #t #t #t))

(deftest "shadowing-import"
  (let* ((foo-package (make-package "foo" :use ()))
	 (bar-package (make-package "bar" :use ()))
	 (baz-package (make-package "baz" :use '("foo")))
	 (foo-x (intern "x" foo-package))
	 (bar-x (intern "x" bar-package)))
    (shadowing-import foo-x bar-package)
    (shadowing-import foo-x baz-package)
    (prog1 (and (eq (find-symbol "x" "foo") (find-symbol "x" "bar"))
		(eq (find-symbol "x" "foo") (find-symbol "x" "baz")))
      (delete-package baz-package)
      (delete-package bar-package)
      (delete-package foo-package)))
  #t)

(deftest "defconstant"
  (progn
    (makunbound '+foo+)
    (fmakunbound 'foo)
    (defconstant +foo+ '(1 . 2))
    (defun foo () +foo+)
    (foo))
  (1 . 2))

(deftest "parsing function bodies"
  (macrolet
      ((test-bodies ()
	 `(list
	   ,@(let ((result nil))
	       (dolist (decl1 '(nil ((declare (optimize speed)))))
		 (dolist (doc '(nil ("doc")))
		   (dolist (decl2 '(nil ((declare (special *package*)))))
		     (dolist (form '(nil ("str") (42)))
		       (push `(let ((fn (lambda ()
					  ,@decl1 ,@doc ,@decl2 ,@form)))
			       (list (funcall fn) (documentation fn t)))
			     result)))))
	       (nreverse result)))))
    (test-bodies))
  ((nil   nil)   ("str" nil)   (42 nil)
   (nil   nil)   ("str" nil)   (42 nil)
   ("doc" nil)   ("str" "doc") (42 "doc")
   (nil   "doc") ("str" "doc") (42 "doc")
   (nil   nil)   ("str" nil)   (42 nil)
   (nil   nil)   ("str" nil)   (42 nil)
   ("doc" nil)   ("str" "doc") (42 "doc")
   (nil   "doc") ("str" "doc") (42 "doc")))

(deftest "coerce"
  (let ((list '(#\a #\b))
	(vector #(#\c #\d))
	(string "ef")
	(result nil))
    (dolist (object (list list vector string))
      (dolist (type '(list vector simple-vector string simple-string))
	(push (coerce object type) result)))
    (nreverse result))
  ((#\a #\b) #(#\a #\b) #(#\a #\b) "ab" "ab"
   (#\c #\d) #(#\c #\d) #(#\c #\d) "cd" "cd"
   (#\e #\f) "ef" "ef" "ef" "ef"))

(deftest "make-sequence"
  (list (make-sequence 'list 2 :initial-element t)
	(make-sequence 'simple-bit-vector 2 :initial-element 1)
	(make-sequence 'simple-string 2 :initial-element #\a)
	(make-sequence 'simple-vector 2 :initial-element t))
  ((t t) #*11 "aa" #(t t)))

(deftest "concatenate"
  (let ((list '(#\a #\b))
	(vector #(#\c #\d))
	(string "ef")
	(result nil))
    (dolist (type '(list vector simple-vector string simple-string))
      (push (concatenate type list vector string) result))
    (nreverse result))
  ((#\a #\b #\c #\d #\e #\f)
   #(#\a #\b #\c #\d #\e #\f)
   #(#\a #\b #\c #\d #\e #\f)
   "abcdef"
   "abcdef"))

(deftest "coerce checks the length and kind of sequence"
  (mapcar (lambda (type)
            (handler-case (coerce '(1 2 3) type)
              (type-error () :error)))
          '((vector * 3) (vector * 2) cons (or (vector t) (vector character))))
  (#(1 2 3) :error (1 2 3) :error))

(deftype optional-bound (&optional low) `(integer ,low))
(deftype keyword-bound (&key low (high 9)) `(integer ,low ,high))

(deftest "deftype parameters default to *"
  (mapcar (lambda (type) (typep -5 type))
          '(optional-bound (optional-bound 0) (optional-bound -5)
            keyword-bound (keyword-bound :low 0)))
  (#t nil #t #t nil))

(defclass subtype-class-a () ())
(defclass subtype-class-b () ())
(defclass subtype-class-ab (subtype-class-a subtype-class-b) ())
(defstruct subtype-structure)

(deftest "subtypep on compound types and classes"
  (mapcar (lambda (types)
            (multiple-value-list (subtypep (first types) (second types))))
          '((hash-table cons) (hash-table (not cons))
            ((and symbol subtype-structure) nil)
            (subtype-class-a (not subtype-class-b))
            ((and subtype-class-a subtype-class-b) subtype-class-ab)
            ((and generic-function standard-object) function)
            ((member 10 20) (integer 0 100))
            ((integer 0 10) (real * 10))
            ((rational 0 1) (or (member 0 1) (rational (0) (1))))
            ((float 0.0) (or (float (0.0)) (member 0.0)))
            ((float 0.0) (or (float (0.0)) (member 0.0 -0.0)))
            ((eql "a") (eql "a"))
            ((cons (or integer symbol)) (or (cons integer) (cons symbol)))
            ((cons (eql 0) cons) (cons integer symbol))
            ((array t (3 4)) (array * (* 4)))
            ((array t (1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1)) (array t 20))
            (vector (or simple-array (array * (2))))
            (integer (satisfies evenp))
            ((and (satisfies evenp) integer) integer)))
  ((nil #t) (#t #t) (#t #t) (nil #t) (#t #t) (#t #t) (#t #t) (#t #t) (#t #t)
   (nil #t) (#t #t) (nil #t) (#t #t) (nil #t) (#t #t) (#t #t) (nil #t)
   (nil nil) (#t #t)))

(deftest "type-of gives recognizable types"
  (mapcar (lambda (object)
            (let ((type (type-of object)))
              (list (typep object type)
                    (every (lambda (name)
                             (or (not (typep object name)) (subtypep type name)))
                           '(standard-char base-string simple-base-string string
                             simple-string simple-array simple-vector)))))
          (list #\a "abc" (make-array '(2 2)) (make-array 2 :element-type nil)
                (make-array 2 :fill-pointer 1 :element-type 'character)))
  ((#t #t) (#t #t) (#t #t) (#t #t) (#t #t)))

(deftest "subtypep"
  (list
   ;; These should be subtypes.
   (loop for (t1 t2)
	 on '((simple-vector 3)		sequence
	      integer			number
	      (integer 1 3)		number
	      null			symbol)
	 by #'cddr
	 unless (subtypep t1 t2) collect (list t1 t2))
   ;; These should not be subtypes.
   (loop for (t1 t2)
	 on '(simple-vector		string)
	 by #'cddr
	 when (subtypep t1 t2) collect (list t1 t2))
   ;; These should be type-equal.
   (loop for (t1 t2)
	 on '((or fixnum bignum)	integer
	      (or integer ratio)	rational
	      (or rational float)	real
	      (or real complex)		number
	      (or null cons)		list
	      (or list vector)		sequence
	      (array * (*))		vector
	      (simple-array t (3 4))	(and (array t (3 *))
					     (simple-array * (* 4))))
	 by #'cddr
	 unless (and (subtypep t1 t2) (subtypep t2 t1))
	 collect (list t1 t2)))
  (nil nil nil))

(deftest "a changed loop form is expanded again"
  (let ((form (list 'loop 'repeat 2 'collect 1)))
    (list (eval form) (eval form)
          (progn (setf (third form) 3) (eval form))))
  ((1 1) (1 1) (1 1 1)))

(deftest "conditional loop accumulators"
  (loop for (key . values) in '((:nicknames one two) (:documentation doc))
        when (eq key :nicknames) append values into nicknames
        else when (eq key :documentation) collect (car values) into documentation
        finally (return (list nicknames documentation)))
  ((one two) (doc)))

(deftest "nested loop conditional actions and typed variables"
  (let ((actions nil))
    (list (loop for value in '("a" "b")
                for name of-type string = value
                when name
                  unless (equal name "b")
                    do (push :first actions) (push :second actions)
                  end
                  and do (push name actions)
                end
                collect name)
          (reverse actions)))
  (("a" "b") (:first :second "a" "b")))

(deftest "flet and labels"
  (macrolet
      ((test (flet)
	 `(,flet ((foo () 42))
	    (list (functionp #'foo)
	          (foo)))))
    (list
     (test flet)
     (test labels)
     (labels ((foo () #'foo))
       (eq #'foo (foo)))))
  ((#t 42)
   (#t 42)
   #t))

(deftest "compiled closure captures a local setf function"
  (let ((make-setter
          (compile nil '(lambda (offset)
                         (flet (((setf value) (new) (+ offset new)))
                           (lambda (new) (funcall #'(setf value) new)))))))
    (funcall (funcall make-setter 40) 2))
  42)

(deftest "compiled closures retain the binding from each recursive call"
  (let ((walk (compile nil '(lambda (root)
                             (labels ((visit (tail)
                                        (when tail
                                          (let ((value (car tail)))
                                            (cons (lambda () value)
                                                  (visit (cdr tail)))))))
                               (visit root))))))
    (mapcar #'funcall (funcall walk '(first second third))))
  (first second third))

(deftest "compiled sibling closures share updates to their binding"
  (let* ((make-counter (compile nil '(lambda (value)
                                       (list (lambda () (incf value))
                                             (lambda () value)))))
         (counter (funcall make-counter 0)))
    (list (funcall (second counter))
          (funcall (first counter))
          (funcall (second counter))))
  (0 1 1))

(deftest "compiled recursive local function shares a captured binding"
  (let ((fn (compile nil '(lambda (value)
                            (let ((read-value (lambda () value)))
                              (labels ((walk (steps)
                                         (incf value)
                                         (when (plusp steps)
                                           (walk (1- steps)))))
                                (walk 2))
                              (funcall read-value))))))
    (funcall fn 39))
  42)

(deftest "compiled closures keep separate bindings with the same name"
  (let ((fn (compile nil '(lambda (value)
                            (let ((outer (lambda () value))
                                  (inner (let ((value :inner))
                                           (lambda () value))))
                              (list (funcall outer) (funcall inner)))))))
    (funcall fn :outer))
  (:outer :inner))

(defgeneric describe-test-class (object))
(defmethod describe-test-class ((object class))
  (class-name object))

(deftest "class metaobjects support class specialization"
  (let ((class (find-class 'standard-class)))
    (list (typep class (find-class 'class))
          (subtypep 'standard-class 'class)
          (describe-test-class class)
          (eq (class-of (find-class 'class)) class)))
  (#t #t standard-class #t))

(defmacro foo1 (&whole w) (cdr w))
(defmacro foo2 (&whole w x) `(cons ',x ',w))
(defmacro foo3 (&rest x) `',x)

(deftest "malformed tokens and macro characters are reader errors"
  (remove :reader-error
          '("." "(.)" "(a .)" "(. b)" "(a . b c)" "#(1 . 2)" "..." "a:b:c" "a:"
            "::a" "cl::" "no-such-package:a" "cl:no-such-symbol" ")" "," "#)"
            "#<" "# " "#2*011" "#1*" "#*012" "#:a:b" "1/0" "1e999" "#\\foo"
            "#1(1 2)" "#2r3" "#1#" "#1=#1#")
          :key (lambda (string)
                 (handler-case (read-from-string string)
                   (reader-error (c)
                     (if (streamp (stream-error-stream c)) :reader-error c)))))
  nil)

(deftest "tokens keep escaped characters out of case conversion and syntax"
  (let ((*readtable* (copy-readtable nil)))
    (flet ((names (case)
             (setf (readtable-case *readtable*) case)
             (mapcar (lambda (string)
                       (symbol-name (read-from-string string)))
                     '("abc" "ABC" "aBc" "a|b|c" "\\abc" "||" "|.|" "1\\2"))))
      (let ((results (mapcar #'names '(:invert :downcase :preserve :upcase))))
        (append results
                (list (multiple-value-list (read-from-string "abc def"))
                      (multiple-value-list
                       (read-from-string "abc def" t nil
                                         :preserve-whitespace t))
                      (read-from-string "(a . |.|)")
                      (read-from-string "#|a#|b|#|# 5"))))))
  (("ABC" "abc" "aBc" "AbC" "aBC" "" "." "12")
   ("abc" "abc" "abc" "abc" "abc" "" "." "12")
   ("abc" "ABC" "aBc" "abc" "abc" "" "." "12")
   ("ABC" "ABC" "ABC" "AbC" "aBC" "" "." "12")
   (abc 4) (abc 3) (a . |.|) 5))

(deftest "copying syntax copies macro and dispatch functions"
  (let ((*readtable* (copy-readtable nil)))
    (set-syntax-from-char #\! #\#)
    (set-syntax-from-char #\% #\')
    (set-dispatch-macro-character #\! #\z
                                  (lambda (stream char n)
                                    (declare (ignore stream))
                                    (list char n)))
    (list (read-from-string "!12Z") (read-from-string "!(1 2)")
          (read-from-string "%a")
          (get-dispatch-macro-character #\# #\Z)
          (get-macro-character #\a)
          (handler-case (get-dispatch-macro-character #\a #\b)
            (error () :not-dispatching))))
  ((#\Z 12) #(1 2) (quote a) nil nil :not-dispatching))

(deftest "labels in nested and circular structure"
  (let ((x (read-from-string "#1=(a #2=(b #2# . #1#) #(#1#) #2#)")))
    (list (eq x (cddr (second x))) (eq (second x) (second (second x)))
          (eq x (aref (third x) 0)) (eq (second x) (fourth x))
          (read-from-string "(#1=(nil) #1#)")))
  (#t #t #t #t ((nil) (nil))))

(deftest "destructuring binds sequentially and checks its argument"
  (let ((outer 5))
    (list
     (destructuring-bind (a &key b (c a) ((:d (d1 d2)) '(3 4) dp)) '(1 :b 2)
       (list a b c d1 d2 dp))
     (destructuring-bind (&whole (a . b) c . d) '(1 . 2) (list a b c d))
     (destructuring-bind (&optional (a outer)) nil (declare (special outer)) a)
     (mapcar (lambda (args)
               (handler-case (destructuring-bind (a () &key b) args (list a b))
                 (program-error () :error)))
             '((1 () :b 2) (1 (2)) (1 ()) (1 () :c 2) (1 () :b) (1)
               (1 () :c 2 :allow-other-keys t)))))
  ((1 2 1 3 4 nil) (1 2 1 2) 5 ((1 2) :error (1 nil) :error :error :error (1 nil))))

(deftest "defmacro"
  (list
   (foo1 . 42)
   (foo2 42)
   (foo3 . 42)
   (foo3 42))
  (42 (42 foo2 42) 42 (42)))

(define-compiler-macro bar1 (&whole w) `',w)
(define-compiler-macro bar2 (&whole w x) `'(,x . ,w))
(define-compiler-macro bar3 (&rest x) `',x)
(define-compiler-macro (setf bar4) (&whole w) `',w)
(defun leave-call (x) (1+ x))
(define-compiler-macro leave-call (&whole form x)
  (declare (ignore x))
  form)

(deftest "define-compiler-macro"
  (funcall (compile nil '(lambda ()
			  (list
			   (bar1 42)
			   (funcall #'bar1 42)
			   (bar2 42)
			   (funcall 'bar2 42)
			   (bar3 42)
			   (funcall #'bar3 42)
			   (funcall #'(setf bar4) 42)
                           (leave-call 42)
                           (funcall #'leave-call 42)))))
  ((bar1 42)		(funcall #'bar1 42)
   (42 bar2 42)		(42 funcall 'bar2 42)
   (42)			(42)
   (funcall #'(setf bar4) 42) 43 43))

(deftest "string-left-trim and string-right-trim"
  (list
   (string-left-trim " " " foo ")
   (string-left-trim '(#\O #\F) 'foobar)
   (string-left-trim " " "   ")
   (string-right-trim " " " foo ")
   (string-right-trim '(#\A #\R) 'foobar)
   (string-right-trim " " "   "))
  ("foo " "BAR" ""
   " foo" "FOOB" ""))

(deftest "string comparisons"
  (mapcar (lambda (fn) (mapcar fn '("ab" "abc" "abcd")
			          '("abc" "abc" "abc")))
	  (list #'string< #'string> #'string<= #'string>=))
  ((2 nil nil)
   (nil nil 3)
   (2 3 nil)
   (nil 3 3)))

(deftest "string comparisons with bounds return an index in the first string"
  (list (string/= "abc" "abd") (string/= "abc" "abc")
        (string< "xxabc" "abd" :start1 2)
        (string-lessp "ABC" "xabd" :start2 1)
        (string-not-equal "aB" "Ab") (string= "xabx" "ab" :start1 1 :end1 3)
        (handler-case (string= "ab" "ab" :end1 3) (type-error () :error)))
  (2 nil 4 2 nil #t :error))

(deftest "string case conversion preserves the argument"
  (let ((s (make-array 5 :element-type 'character :fill-pointer 3
                         :initial-contents "aBcde")))
    (list (string-upcase s) (string-capitalize "foo BAR 2bAz" :start 1)
          (string-downcase "ABCD" :start 1 :end 3) (copy-seq s)
          (eq s (nstring-upcase s)) s))
  ("ABC" "fOo Bar 2baz" "AbcD" "aBc" #t "ABC"))

(deftest "symbols print so that they read back"
  (let ((*package* (find-package :emacs-cl-tests)))
    (mapcar #'prin1-to-string
            (list '|foo| '|a b| '|| '|1| '|+1| '|1e5| '|.| '|a:b| '|a\|b|
                  '1+ '+ ':|x| (make-symbol "G"))))
  ("|foo|" "|a b|" "||" "|1|" "|+1|" "|1e5|" "|.|" "|a:b|" "|a\\|b|"
   "1+" "+" ":|x|" "#:G"))

(deftest "readtable case and *PRINT-CASE* determine the case of symbols"
  (let ((result nil))
    (dolist (readtable-case '(:upcase :downcase :preserve :invert) (nreverse result))
      (dolist (print-case '(:upcase :downcase :capitalize))
        (let ((*readtable* (copy-readtable nil)))
          (setf (readtable-case *readtable*) readtable-case)
          (push (with-output-to-string (s)
                  (dolist (name '("ABC" "Abc" "abc"))
                    (write (make-symbol name) :stream s :case print-case
                           :escape nil)
                    (write-char #\Space s)))
                result)))))
  ("ABC Abc abc " "abc abc abc " "Abc Abc abc "
   "ABC ABC ABC " "ABC Abc abc " "ABC Abc Abc "
   "ABC Abc abc " "ABC Abc abc " "ABC Abc abc "
   "abc Abc ABC " "abc Abc ABC " "abc Abc ABC "))

(deftest "printing numbers in a radix"
  (mapcar (lambda (base) (write-to-string '(10 -5 1/2) :base base :radix t))
          '(2 3 8 10 16))
  ("(#b1010 #b-101 #b1/10)" "(#3r101 #3r-12 #3r1/2)" "(#o12 #o-5 #o1/2)"
   "(10. -5. #10r1/2)" "(#xA #x-5 #x1/2)"))

(deftest "letters that are digits do not mark an exponent"
  (list (read-from-string "#15r1E5") (read-from-string "#32r45F5")
        (let ((*read-base* 16)) (read-from-string "-2D6"))
        (let ((*read-base* 14)) (read-from-string "2E6")))
  (440 136677 -726 2000000.0))

(deftest "printing floats"
  (mapcar #'prin1-to-string
          '(0.0 -0.0 1.5 0.001 1e-4 1.5e-5 1e6 9999999.0 1e7 123456789.5 1e22))
  ("0.0" "-0.0" "1.5" "0.001" "1.0e-4" "1.5e-5" "1000000.0" "9999999.0"
   "1.0e7" "1.234567895e8" "1.0e22"))

(deftest "~G and ~$ follow the magnitude of the number"
  (list (mapcar (lambda (x) (format nil "~G|~10,3G" x x)) '(1234.5 -2.5 1e10 1e-5))
        (mapcar (lambda (x) (format nil "~$|~1$" x x)) '(0.001 0.04 0.0 1.005 -12.5)))
  (("1234.5    |  1.235e+3" "-2.5    | -2.50    " "1.0000000e+10| 1.000e+10"
    "1.0e-5|  1.000e-5")
   ("0.00|0.0" "0.04|0.0" "0.00|0.0" "1.00|1.0" "-12.50|-12.5")))

(deftest "simple reader and package errors are simple conditions"
  (list (handler-case (read-from-string ")")
          (reader-error (c) (list (typep c 'simple-condition)
                                  (plusp (length (princ-to-string c))))))
        (handler-case (intern "X" "NO-SUCH-PACKAGE")
          (package-error (c) (plusp (length (princ-to-string c))))))
  ((#t #t) #t))

(deftest "*PRINT-LEVEL* and *PRINT-LENGTH* limit lists and arrays"
  (list (write-to-string '(1 (2 (3)) #(1 (2)) #2a((1 2) (3 4))) :level 2)
        (write-to-string '(1 2 3 4 #(1 2 3 4)) :length 3)
        (write-to-string #(1 2 3 4) :length 3)
        (write-to-string '(1 2 3) :length 3))
  ("(1 (2 #) #(1 #) #2A(# #))" "(1 2 3 ...)" "#(1 2 3 ...)" "(1 2 3)"))

(deftest "arrays print readably whatever their dimensions and element type"
  (let ((array (read-from-string
                (write-to-string (make-array '(2 0 3)) :readably t)))
        (characters (read-from-string
                     (write-to-string (make-array '(1 2) :element-type 'character
                                                         :initial-element #\a)
                                      :readably t))))
    (list (array-dimensions array) (array-element-type characters)
          (aref characters 0 1)))
  ((2 0 3) character #\a))

; (unless (or (= *emacs-version* 20)
; 	    (el:|featurep| 'el:|xemacs|))
;   (deftest "printing circular structures"
;     (mapcar (rcurry #'write-to-string :circle t)
;   	  (list
;   	    (let ((x (list 1 2 3))) (setf (cdddr x) x))
;   	    (let ((x (list 1 2 3))) (setf (car x) x))
;   	    (let ((x (list 1 2 3))) (setf (second x) (cddr x)) x)
;   	    (let ((x (cons t t))) (setf (car x) (setf (cdr x) x)))))
;     ("#1=(1 2 3 . #1#)" "#1=(#1# 2 3)" "(1 #1=(3) . #1#)" "#1=(#1# . #1#)")))

(deftest "sequential lexical shadowing"
  (let ((x 1))
    (let* ((x (1+ x))
           (x (1+ x)))
      x))
  3)

(deftest "keyword supplied flag and leftmost duplicate"
  (flet ((probe (&key (value :default supplied)) (list value supplied)))
    (list (probe :value 1 :value 2) (probe :value nil) (probe)))
  ((1 t) (nil t) (:default nil)))

(deftest "explicit pathname components override defaults"
  (let* ((defaults (make-pathname :directory '(:absolute "tmp")
                                  :name "base" :type "lisp"))
         (neutral (make-pathname :defaults defaults :directory nil :name nil :type nil))
         (relative (make-pathname :defaults defaults :directory '(:relative "sub"))))
    (list (namestring neutral) (namestring relative)))
  ("" "sub/base.lisp"))

(defpackage :reexported-nil-test (:use :cl))
(export (list nil) :reexported-nil-test)
(deftest "re-exporting inherited nil"
  (multiple-value-list (find-symbol "NIL" :reexported-nil-test))
  (nil :external))

(let ((base 40))
  (defun el:|emcl-test-command| (offset)
    "Add OFFSET to the captured base."
    (declare (emacs-cl:interactive (list (+ 1 1))) (optimize speed))
    (+ base offset)))

(deftest "calling an Emacs command"
  (list (eq el:nil nil)
        (eq 'el:call-interactively 'el:|call-interactively|)
        (el:commandp 'el:emcl-test-command)
        (el:call-interactively 'el:emcl-test-command))
  (#t #t #t 42))

(defclass shared-slot-base ()
  ((item :allocation :class :initarg :item :initform 10 :accessor shared-item)))
(defclass shared-slot-child (shared-slot-base) ())
(defclass shared-slot-local (shared-slot-base)
  ((item :allocation :instance)))
(defclass shared-slot-override (shared-slot-base)
  ((item :allocation :class :initform 40)))

(deftest "class-allocated slot storage"
  (let* ((a (make-instance 'shared-slot-base :item 10))
         (b (make-instance 'shared-slot-child))
         (local (make-instance 'shared-slot-local :item 20)))
    (setf (shared-item b) 30)
    (let ((result (list (shared-item a) (shared-item local)
                        (shared-item (make-instance 'shared-slot-override)))))
      (slot-makunbound a 'item)
      (let ((unbound (handler-case (shared-item (make-instance 'shared-slot-child))
                       (unbound-slot (condition) (eq (cell-error-name condition) 'item)))))
        (setf (shared-item a) 10)
        (append result (list unbound)))))
  (30 20 40 #t))

(defvar *default-test-count* 0)
(defclass default-argument-base ()
  ((item :initarg :item :reader default-item))
  (:default-initargs :item (incf *default-test-count*)))
(defclass default-argument-child (default-argument-base) ()
  (:default-initargs :item :child))

(deftest "class default initargs are lazy and inherited"
  (let ((*default-test-count* 0))
    (list *default-test-count*
          (default-item (make-instance 'default-argument-base))
          (default-item (make-instance 'default-argument-child))
          (default-item (make-instance 'default-argument-base :item nil))
          (default-item (make-instance 'default-argument-base))))
  (0 1 :child nil 2))

(defmethod eql-dispatch ((object symbol)) :symbol)
(defmethod eql-dispatch ((object (eql :first))) (list :first (call-next-method)))
(defmethod eql-dispatch ((object (eql :second))) :second)

(deftest "EQL method dispatch"
  (list (eql-dispatch :other)
        (eql-dispatch :first)
        (eql-dispatch :second)
        (eql-dispatch :other)
        (length (compute-applicable-methods #'eql-dispatch '(:first))))
  (:symbol (:first :symbol) :second :symbol 2))

(defmethod eql-cache-test ((object t)) :default)

(deftest "EQL dispatch invalidates cached methods and preserves captured functions"
  (progn
    (eval '(defmethod eql-cache-test ((object (eql :special))) :old))
    (let* ((function (fdefinition 'eql-cache-test))
           (before (funcall function :special)))
      (eval '(defmethod eql-cache-test ((object (eql :special))) :new))
      (list before (funcall function :special)
            (eql-cache-test :other) (eql-cache-test :special))))
  (:old :new :default :new))

(defclass slot-layout-test ()
  ((first :initarg :first)
   (second :initarg :second)))

(deftest "class finalization recalculates slot storage"
  (let* ((class (find-class 'slot-layout-test))
         (slots (closette:class-direct-slots class))
         (before (closette::slot-location class 'first)))
    (unwind-protect
         (progn
           (setf (closette:class-direct-slots class) (reverse slots))
           (closette:finalize-inheritance class)
           (let ((instance (make-instance class :first :left :second :right)))
             (list (/= before (closette::slot-location class 'first))
                   (slot-value instance 'first) (slot-value instance 'second))))
      (setf (closette:class-direct-slots class) slots)
      (closette:finalize-inheritance class)))
  (#t :left :right))

(defgeneric combined-method (object)
  (:method-combination nconc :most-specific-last))

(defmethod combined-method nconc ((object t)) (list :general))
(defmethod combined-method nconc ((object symbol)) (list :specific))
(defmethod combined-method :around ((object symbol))
  (cons :around (call-next-method)))

(deftest "short method combination dispatch"
  (list (combined-method 0) (combined-method :symbol))
  ((:general) (:around :general :specific)))

(define-method-combination grouped-method-test (operator)
    ((around (:around)) (primary () :required t))
  (let ((form `(,operator ,@(mapcar (lambda (method) `(call-method ,method)) primary))))
    (if around
        `(call-method ,(first around) (,@(rest around) (make-method ,form)))
        form)))

(defgeneric grouped-method (object)
  (:method-combination grouped-method-test append))

(defmethod grouped-method ((object t)) (list object))
(defmethod grouped-method ((object symbol)) (list :specific))
(defmethod grouped-method :around ((object symbol))
  (cons :around (call-next-method :replacement)))

(deftest "Clostrophilia expands long method combinations"
  (list (grouped-method 1) (grouped-method :original))
  ((1) (:around :specific :replacement)))

(deftest "ratio comparisons preserve precision beyond the float range"
  (let* ((denominator (ash 1 2048))
         (above (/ (1+ denominator) denominator))
         (below (/ (1- denominator) denominator)))
    (list (< below 1 above) (<= below above above) (<= above 1)))
  (#t #t nil))

(deftest "comparing a ratio with a float is exact"
  (list (= 1/3 (/ 1.0 3)) (< (/ 1.0 3) 1/3) (= 1/2 0.5) (<= 1/2 0.5))
  (nil #t #t #t))

(deftest "compiled arithmetic evaluates its arguments once, in order"
  (let ((x 1))
    (flet ((next () (incf x)))
      (list (> (next) (next)) (- (next) (next) (next)) (+ x (setq x 1/2))
            (multiple-value-list (+ 1 (floor 5 2)))
            (= x 0.5) (/= x 1 x) (1+ x) (* x x 2.0))))
  (nil -7 13/2 (3) #t nil 3/2 0.5))

(deftest "arithmetic signals standard errors"
  (mapcar (lambda (fn) (handler-case (funcall fn)
                         (division-by-zero () :zero)
                         (floating-point-overflow () :overflow)
                         (type-error (c) (type-error-datum c))))
          (list (lambda () (/ 1 0)) (lambda () (floor 1 0))
                (lambda () (mod 1 0)) (lambda () (expt 0 -1))
                (lambda () (exp 1000)) (lambda () (float (expt 10 400)))
                (lambda () (+ 1 :a)) (lambda () (< #c(1 2) 1))
                (lambda () (gcd 2 1.5))))
  (:zero :zero :zero :zero :overflow :overflow :a #c(1 2) 1.5))

(deftest "exact complex arithmetic"
  (list (* #c(0 1) #c(0 1)) (/ #c(1 2) #c(3 4)) (expt #c(1 1) -2)
        (expt #c(1 1) 0) (- #c(1 1) #c(0 1)) (conjugate 2) (phase 2))
  (-1 #c(11/25 2/25) #c(0 -1/2) 1 1 2 0.0))

(deftest "elementary functions of complex numbers"
  (flet ((near (x y) (< (abs (- x y)) 1d-14)))
    (list (sqrt -4) (near (expt (sqrt #c(3 4)) 2) #c(3 4))
          (near (exp (log #c(1 -2))) #c(1 -2))
          (near (sin (asin 2)) 2) (near (cos (acos #c(1 2))) #c(1 2))
          (near (tan (atan #c(1 2))) #c(1 2))
          (near (sinh (asinh #c(1 2))) #c(1 2))
          (near (cosh (acosh -2)) -2) (near (tanh (atanh 3)) 3)
          (near (log -1) (complex 0 pi)) (near (atan 1 -1) (* 3/4 pi))))
  (#c(0.0 2.0) #t #t #t #t #t #t #t #t #t #t))

(deftest "rationalize finds the simplest rational"
  (list (rationalize 0.1) (rationalize -0.75) (rationalize 1d20)
        (= (float (rationalize pi) pi) pi) (rational 0.1))
  (1/10 -3/4 100000000000000000000 #t 3602879701896397/36028797018963968))

(deftest "random states are independent"
  (let* ((s (make-random-state)) (r (make-random-state s))
         (n (expt 10 40)))
    (list (equal (list (random 100 s) (random 1.0 s) (random n s))
                 (list (random 100 r) (random 1.0 r) (random n r)))
          (random-state-p (make-random-state t)) (random 1)
          (handler-case (random 0) (type-error () :error))))
  (#t #t 0 :error))

(deftest "round uses the nearest even quotient and exact rational remainder"
  (let ((denominator (ash 1 2048)))
    (list (multiple-value-list (round 5 2))
          (multiple-value-list (round 7 -2))
          (multiple-value-list (round -7/2))
          (multiple-value-bind (quotient remainder)
              (round (/ (1+ denominator) denominator))
            (and (= quotient 1) (= remainder (/ denominator))))))
  ((2 1) (-4 -1) (-4 1/2) #t))

(defclass callable-test-object (mop:funcallable-standard-object)
  ((value :initarg :value :accessor callable-test-value))
  (:metaclass mop:funcallable-standard-class))

(defmethod documentation ((object callable-test-object) (type (eql 'function)))
  (princ-to-string (callable-test-value object)))

(deftest "funcallable instances retain their slots when their function changes"
  (let ((object (make-instance 'callable-test-object :value 4)))
    (mop:set-funcallable-instance-function
     object (lambda (argument)
              (values (+ (callable-test-value object) argument) :called)))
    (let ((result (multiple-value-list (funcall object 3))))
      (mop:set-funcallable-instance-function
       object (lambda (argument) (* (callable-test-value object) argument)))
      (list (functionp object) (typep object 'callable-test-object)
            result (apply object '(3)) (documentation object 'function))))
  (#t #t (7 :called) 12 "4"))

(defun ordinary-function-for-generic-test () :ordinary)

(deftest "ensure-generic-function preserves ordinary functions"
  (list (handler-case
            (ensure-generic-function 'ordinary-function-for-generic-test)
          (error () :rejected))
        (ordinary-function-for-generic-test))
  (:rejected :ordinary))

(defstruct metaobject-structure a (b 2))

(deftest "classes of metaobjects"
  (flet ((metaclass (name) (class-name (class-of (find-class name)))))
    (list (metaclass 'integer) (metaclass 't) (metaclass 'standard-object)
          (metaclass 'built-in-class) (metaclass 'metaobject-structure)
          (class-name (class-of #'make-instance))
          (typep #'make-instance 'generic-function)
          (subtypep 'standard-method 'method)
          (eq (find-class 'integer nil) (class-of 1))))
  (built-in-class built-in-class standard-class standard-class structure-class
   standard-generic-function #t #t #t))

(deftest "slot access on structures"
  (let ((s (make-metaobject-structure :a 1))
        (new (allocate-instance (find-class 'metaobject-structure))))
    (setf (slot-value s 'a) 3)
    (list (metaobject-structure-a s) (slot-value s 'b)
          (slot-exists-p s 'b) (slot-exists-p s 'c)
          (metaobject-structure-p new)
          (handler-case (slot-value s 'c) (error () :missing))))
  (3 2 #t nil #t :missing))

(deftest "a generic function is its own metaobject"
  (progn
    (when (fboundp 'metaobject-function) (fmakunbound 'metaobject-function))
    (let* ((function (eval '(defgeneric metaobject-function (x))))
           (method (eval '(defmethod metaobject-function ((x (eql 1))) :one))))
      (list (eq function #'metaobject-function)
            (eq function (ensure-generic-function 'metaobject-function))
            (eq method (find-method function '() '((eql 1))))
            (funcall function 1)
            (eq function (remove-method function method))
            (handler-case (funcall function 1) (error () :none))
            (eq function (add-method function method))
            (funcall function 1))))
  (#t #t #t :one #t :none #t :one))

(deftest "defgeneric replaces its own methods"
  (progn
    (eval '(defgeneric initial-method-function (x) (:method ((x symbol)) :old)))
    (eval '(defmethod initial-method-function ((x integer)) :kept))
    (eval '(defgeneric initial-method-function (x) (:method ((x t)) :new)))
    (list (eval '(initial-method-function 'a)) (eval '(initial-method-function 1))))
  (:new :kept))

(deftest "lambda lists of methods are congruent"
  (flet ((congruent-p (gf method)
           (eval `(defgeneric congruence-function ,gf))
           (prog1 (handler-case (progn (eval `(defmethod congruence-function ,method))
                                       t)
                    (error () nil))
             (fmakunbound 'congruence-function))))
    (list (congruent-p '(x) '(x)) (congruent-p '(x) '(x y))
          (congruent-p '(x &optional y) '(x &optional (y 1)))
          (congruent-p '(x &optional y) '(x))
          (congruent-p '(x &rest y) '(x &key z)) (congruent-p '(x &rest y) '(x))
          (congruent-p '(x &key y) '(x &key y z)) (congruent-p '(x &key y) '(x &key))
          (congruent-p '(x &key y) '(x &rest r))
          (congruent-p '(x &key y) '(x &key &allow-other-keys))))
  (#t nil #t nil #t nil #t nil #t #t))

(defgeneric keyword-check-function (x &key))
(defmethod keyword-check-function ((x number) &key a) (list x a))
(defmethod keyword-check-function ((x integer) &key b) (list b (call-next-method)))

(deftest "generic functions check keyword arguments"
  (flet ((try (&rest args)
           (handler-case (apply #'keyword-check-function args)
             (program-error () :error))))
    (list (try 1 :a 2 :b 3) (try 1.5 :a 2) (try 1.5 :b 3) (try 1 :a) (try)
          (try 1.5 :b 3 :allow-other-keys t) (try 1.5 "b" 3)))
  ((3 (1 2)) (1.5 2) :error :error :error (1.5 nil) :error))

(defgeneric last-method-function (x))
(defmethod last-method-function ((x integer)) (list (next-method-p) (call-next-method)))
(defmethod no-next-method ((gf (eql #'last-method-function)) method &rest args)
  (list :no-next (eq method (first (compute-applicable-methods gf args))) args))
(defmethod no-applicable-method ((gf (eql #'last-method-function)) &rest args)
  (list :none args))

(deftest "missing methods"
  (list (last-method-function 1) (last-method-function 'a))
  ((nil (:no-next #t (1))) (:none (a))))

(defgeneric changed-arguments-function (x))
(defmethod changed-arguments-function ((x number)) x)
(defmethod changed-arguments-function ((x integer)) (call-next-method (/ x 2)))

(deftest "call-next-method with changed arguments"
  (list (changed-arguments-function 4)
        (handler-case (changed-arguments-function 3) (error () :error)))
  (2 :error))

(defmethod update-instance-for-redefined-class :before
    ((instance standard-object) added discarded plist &rest initargs)
  (declare (ignore initargs))
  (when (slot-exists-p instance 'updates)
    (setf (slot-value instance 'updates) (list added discarded plist))))

(deftest "class redefinition"
  (let* ((class (eval '(defclass redefined-class ()
                        ((a :initarg :a :reader redefined-class-a) (b :initform 2)
                         (updates :initform nil)
                         (s :allocation :class :initform 5)))))
         (child (eval '(defclass redefined-class-child (redefined-class) ())))
         (object (make-instance child :a 1)))
    (setf (slot-value object 's) 6)
    (list (eq class (eval '(defclass redefined-class ()
                            ((b :initform 3) (c :initform 4)
                             (updates :initform nil)
                             (s :allocation :class :initform 7)))))
          (eq (class-of object) child)
          (slot-value object 'c)
          (slot-value object 'b)
          (slot-value object 's)
          (slot-exists-p object 'a)
          (slot-value object 'updates)
          (handler-case (funcall 'redefined-class-a object)
            (error () :no-reader))))
  (#t #t 4 2 6 nil ((c) (a) (a 1)) :no-reader))

(deftest "superclasses defined later"
  (progn
    (setf (find-class 'later-class) nil)
    (eval '(defclass earlier-class (later-class) ((b :initform 2))))
    (list (find-class 'later-class nil)
          (handler-case (make-instance 'earlier-class) (error () :undefined))
          (progn (eval '(defclass later-class () ((a :initform 1))))
                 (let ((object (make-instance 'earlier-class)))
                   (list (slot-value object 'a) (slot-value object 'b)
                         (typep object 'later-class))))
          (handler-case (eval '(defclass later-class (earlier-class) ()))
            (error () :circular))))
  (nil :undefined (1 2 #t) :circular))

(deftest "invalid class definitions"
  (mapcar (lambda (form)
            (handler-case (progn (eval form) nil)
              (program-error () t)))
          '((defclass invalid-class () (a (a)))
            (defclass invalid-class () ((a :initform 1 :initform 2)))
            (defclass invalid-class () ((a :no-such-option 1)))
            (defclass invalid-class () () (:no-such-option 1))
            (defclass invalid-class () () (:default-initargs :a 1 :a 2))
            (defclass integer () ())))
  (#t #t #t #t #t #t))

(defclass initarg-class () ((a :initarg :a :initform 0)))
(defclass initarg-class-child (initarg-class) ())
(defmethod initialize-instance :after ((object initarg-class-child) &key extra)
  (when extra (setf (slot-value object 'a) extra)))
(defmethod reinitialize-instance :after ((object initarg-class) &key again)
  (declare (ignore again)))

(deftest "validity of initialization arguments"
  (flet ((try (function &rest args)
           (handler-case (slot-value (apply function args) 'a)
             (error () :error))))
    (let ((object (make-instance 'initarg-class)))
      (list (try 'make-instance 'initarg-class :a 1)
            (try 'make-instance 'initarg-class :extra 1)
            (try 'make-instance 'initarg-class :extra 1 :allow-other-keys t)
            (try 'make-instance 'initarg-class-child :extra 1)
            (try 'reinitialize-instance object :again 1)
            (try 'reinitialize-instance object :extra 1)
            (try 'change-class object 'initarg-class-child :again 1)
            (try 'change-class object 'initarg-class-child :a 2))))
  (1 :error 0 1 0 :error :error 2))

(deftest "make-load-form-saving-slots"
  (flet ((copy (object &rest args)
           (multiple-value-bind (create initialize)
               (apply #'make-load-form-saving-slots object args)
             (let ((new (eval create)))
               (eval (subst new object initialize))
               new))))
    (list (slot-value (copy (make-instance 'initarg-class :a '(x))) 'a)
          (slot-boundp (copy (make-instance 'initarg-class) :slot-names '()) 'a)
          (metaobject-structure-b (copy (make-metaobject-structure :b 3)))))
  ((x) nil 3))

(deftest "classes of built-in objects"
  (mapcar (lambda (object) (class-name (class-of object)))
          (list (vector 1) (make-array 2 :fill-pointer 1) (make-array '(1 1))
                "a" #*1 (make-array 1 :element-type nil) #'car (lambda (x) x)
                1/2 nil *readtable* (make-condition 'type-error)))
  (vector vector array string bit-vector string function function
   ratio null readtable type-error))

(defclass mop-class ()
  ((x :initarg :x :accessor mop-class-x :type integer)
   (y :allocation :class :initform 3))
  (:default-initargs :x 1))

(deftest "MOP functions"
  (let* ((class (find-class 'mop-class))
         (slot (first (c2mop:class-slots class)))
         (method (first (c2mop:generic-function-methods #'mop-class-x))))
    (list (c2mop:class-finalized-p class)
          (c2mop:standard-instance-access (make-instance 'mop-class)
                                          (c2mop:slot-definition-location slot))
          (c2mop:slot-definition-type slot)
          (typep (c2mop:class-prototype class) 'mop-class)
          (typep method 'c2mop:standard-reader-method)
          (c2mop:slot-definition-name (c2mop:accessor-method-slot-definition method))
          (length (c2mop:specializer-direct-methods class))
          (typep class 'c2mop:specializer)
          (first (first (c2mop:class-default-initargs class)))))
  (#t 1 integer #t #t x 2 #t :x))

(defgeneric many-values-method (x))
(defmethod many-values-method ((x integer)) (values x 2 3))
(defmethod many-values-method ((x symbol)) (values))
(defmethod many-values-method :around ((x t)) (call-next-method))

(deftest "call-next-method returns all values"
  (list (multiple-value-list (many-values-method 1))
        (multiple-value-list (many-values-method 'a)))
  ((1 2 3) ()))

(deftest "defclass preserves built-in classes"
  (let ((before (find-class 'random-state)))
    (list (handler-case (eval '(defclass random-state () ()))
            (program-error () :rejected))
          (eq before (find-class 'random-state))))
  (:rejected #t))

(deftest "pretty-printing directives on ordinary streams"
  (format nil "before~3I~:@_after")
  "beforeafter")

(defmethod declared-method ((object symbol) &optional (offset 0) &key (delta 0))
  "Add DELTA and OFFSET."
  (declare (ignore object))
  (return-from declared-method (+ offset delta)))

(deftest "FORMAT directives with parameters and modifiers"
  (list (format nil "~5D|~,,,3:D|~5,'0D|~+3@A|~V,VD" 42 1234567 7 'a 4 #\* 3)
        (format nil "~{~A~^, ~}|~:{~A~}|~@{~A~#[~:;,~]~}" '(1 2) '((3 4) (5)) 6 7)
        (format nil "~[a~;b~:;c~]~:[f~;t~]~@[~A~]~D item~:P" 9 nil 3 1)
        (format nil "~A ~? ~@?~%" 1 "~A" '(2) "~A" 3)
        (format nil "a~~b~
                     c~A ~:*~A ~2@*~A" 'x 'y 'z))
  ("   42|1,234,567|00007|  A|***3" "1, 2|35|6,7" "cf31 item" "1 2 3
" "a~bcX X Z"))

(deftest "FORMAT iteration with an empty body and omitted parameters"
  (list (format nil (concatenate 'string "~{~" (string #\Newline) "~}") nil)
        (format nil "~{~}" "~A;" '(1 2))
        (format nil "~:{~v^~A~}" '((nil) (nil 1) (1 2) (0 3) (4 5))))
  ("" "1;2;" "125"))

(deftest "FORMAT directives interpreted by Invistra"
  (list (format nil "~5,2F|~E|~$" 3.14159 314.0 2.5)
        (format nil "~R ~:R ~@R" 1234 21 1999)
        (format nil "~10<a~;b~>|~10:@<a~>|~(ABC~)|~:(abc def~)" )
        (format nil "a~5Tb~3@Tc"))
  (" 3.14|3.14e+2|2.50"
   "one thousand two hundred thirty-four twenty-first MCMXCIX"
   "a        b|    a     |abc|Abc Def" "a    b   c"))

(deftest "FORMAT prints characters by name and in reader syntax"
  (format nil "~C~:C~:C~:C|~@C~@C|~:@C" #\a #\b #\Space #\Newline #\a #\Newline
          #\Space)
  "abSpaceNewline|#\\a#\\Newline|Space")

(deftest "FORMATTER returns the arguments it does not use"
  (let ((rest nil))
    (list (with-output-to-string (s)
            (push (funcall (formatter "~A~A") s 1 2 3 4) rest)
            (push (funcall (formatter "~A~5D") s 1 2 3 4) rest)
            (push (funcall (formatter "~A~4F") s 1 2 3 4) rest))
          rest))
  ("121    21 2.0" ((3 4) (3 4) (3 4))))

(deftest "pretty printing"
  (list (write-to-string '(defun foo (a) (let ((b `(a ,a))) (list 'a #'b b)))
                         :pretty t :right-margin 30)
        (with-output-to-string (s)
          (pprint-logical-block (s '(a b c) :prefix "<" :suffix ">")
            (loop (pprint-exit-if-list-exhausted)
                  (write (pprint-pop) :stream s)
                  (pprint-exit-if-list-exhausted)
                  (write-char #\- s))))
        (let ((*print-level* 1) (*print-pretty* t))
          (with-output-to-string (s)
            (pprint-logical-block (s '((1)) :prefix "{" :suffix "}")
              (pprint-logical-block (s '(1)) (write 1 :stream s))))))
  ("(DEFUN FOO (A)
  (LET ((B `(A ,A)))
    (LIST 'A #'B B)))" "<A-B-C>" "{#}"))

(deftest "a pprint dispatch table overrides the standard printing"
  (let ((*print-pprint-dispatch* (copy-pprint-dispatch nil)))
    (set-pprint-dispatch 'integer (lambda (s object) (format s "<~D>" (- object))))
    (list (write-to-string '(1 a) :pretty t) (write-to-string '(1 a) :pretty nil)
          (nth-value 1 (pprint-dispatch 1 nil))))
  ("(<-1> A)" "(1 A)" nil))

(deftest "method bodies are compiled in their lexical environment"
  (progn
    (defgeneric lexical-method (x &key &allow-other-keys))
    (let ((offset 10))
      (macrolet ((plus (x) `(+ offset ,x)))
        (defmethod lexical-method ((x integer) &key (by 1) &aux (y (* x by)))
          (plus y))
        (defmethod lexical-method ((x symbol) &key) (plus 0))))
    (list (lexical-method 2 :by 3 :other 4)
          (lexical-method 'a :other 4)
          (typep (closette::method-body
                  (find-method #'lexical-method '() (list (find-class 'symbol))))
                 'function)))
  (16 10 #t))

(deftest "SEARCH returns where the match starts"
  (list (search "bc" "abcbc") (search "abc" "abc") (search "" "") (search "x" "abc")
        (search "bc" "abcbc" :from-end t) (search "c" "abcbc" :start2 3))
  (1 0 0 nil 3 4))

(deftest "a generic function rejects arguments its lambda list has no place for"
  (progn
    (defgeneric two-arguments (x &optional y))
    (defmethod two-arguments (x &optional y) (list x y))
    (list (two-arguments 1) (two-arguments 1 2)
          (handler-case (two-arguments 1 2 3) (program-error () :error))))
  ((1 nil) (1 2) :error))

(deftest "&AUX parameters are bound in sequence, special ones dynamically"
  (let ((*print-level* 5))
    (funcall (compile nil '(lambda (x &aux (*print-level* (1- *print-level*))
                                           (y (+ x *print-level*)))
                            (list y (symbol-value '*print-level*))))
             1))
  (5 4))

(deftest "method declarations and optional arguments"
  (list (declared-method :symbol 40 :delta 2) (eq (eql 42 42) t))
  (42 #t))

(deftest "numeric predicates return Common Lisp truth values"
  (list (eq (zerop 0) (null nil))
        (eq (plusp 1) (null nil))
        (eq (minusp -1) (null nil)))
  (#t #t #t))

(deftest "hash table attributes, and keys that equalp but not equal compares"
  (let ((table (make-hash-table :test 'equalp)))
    (setf (gethash "Abc" table) 1
          (gethash 0.0 table) 2
          (gethash #(1 #\a) table) 3)
    (list (gethash "aBC" table) (gethash #(#\A #\b #\C) table)
          (gethash -0.0 table) (gethash 0 table) (gethash #(1.0 #\A) table)
          (mapcar (lambda (test) (hash-table-test (make-hash-table :test test)))
                  '(eq eql equal equalp))
          (typep (hash-table-rehash-size table) '(or (integer 1) (float (1.0))))
          (typep (hash-table-rehash-threshold table) '(real 0 1))
          (remhash 0 table) (remhash 'none table)
          (= (sxhash (make-symbol "A")) (sxhash (make-symbol "A")))))
  (1 1 2 2 3 (eq eql equal equalp) #t #t #t nil #t))

(deftest "predicates return T, and symbol functions check their arguments"
  (list (vectorp "a") (arrayp #*1) (bit-vector-p #*1) (simple-vector-p #(1))
        (floatp 1.0) (characterp #\a) (constantp 1) (boundp '*package*)
        (hash-table-p (make-hash-table)) (keywordp :a) (packagep *package*)
        (get (let ((s (make-symbol "S"))) (setf (get s 'a) 'b) s) 'b :default)
        (mapcar (lambda (f)
                  (handler-case (funcall f 1)
                    (type-error () :type-error)))
                (list #'symbol-package #'make-symbol #'gentemp #'boundp)))
  (t t t t t t t t t t t :default
   (:type-error :type-error :type-error :type-error)))

(deftest "equal hash keys containing mutable identity objects"
  (let* ((vector (vector 0))
         (key (list vector))
         (table (make-hash-table :test 'equal))
         (hash (sxhash key)))
    (setf (gethash key table) 42
          (aref vector 0) 1)
    (list (gethash (list vector) table)
          (= (sxhash key) hash)))
  (42 #t))

(deftest "equalp hash pathname keys"
  (let ((table (make-hash-table :test 'equalp)))
    (setf (gethash (pathname "/tmp/systems/") table) 42)
    (gethash (pathname "/tmp/systems/") table))
  42)

(deftest "directory wildcard returns directories"
  (let ((paths (directory (merge-pathnames "lib/*/" el:|emacs-cl-root-directory|))))
    (and paths
         (every (lambda (path) (null (pathname-name path))) paths)
         t))
  #t)

(deftest "translate a subtree into an output cache"
  (namestring
   (translate-pathname #p"/project/lib/example.elc"
                       #p"/**/*.*"
                       #p"/cache/**/*.*"))
  "/cache/project/lib/example.elc")

(deftest "Unicode source and reader characters"
  (list (read-from-string "\"février 日本語\"")
        (char-code (code-char 26085)))
  ("février 日本語" 26085))

(deftest "coercion to a complex float type"
  (let ((value (coerce 1 '(complex double-float))))
    (list (typep value '(complex double-float))
          (realpart value)
          (imagpart value)))
  (#t 1.0 0.0))

(deftest "satisfies invokes a Lisp predicate"
  (progn
    (eval '(defun positive-even-p (value)
             (and (plusp value) (evenp value))))
    (list (typep 4 '(satisfies positive-even-p))
          (typep -2 '(satisfies positive-even-p))))
  (#t nil))

(deftest "macrolet accepts a leading environment parameter"
  (macrolet ((probe (&environment env)
               (and (macro-function 'probe env) 42)))
    (probe))
  42)

(deftest "restart unwinds before entering its clause"
  (handler-bind ((simple-error (lambda (condition) (use-value 41 condition))))
    (restart-case (error "test")
      (use-value (n) (list (1+ n) (find-restart 'use-value)))))
  (42 nil))

(deftest "restart report and interactive arguments"
  (let ((report nil))
    (restart-case
        (progn
          (setq report (princ-to-string (find-restart 'use-value)))
          (invoke-restart-interactively 'use-value))
      (use-value (n)
        :report "Supply a value"
        :interactive (lambda () (list 42))
        (list report n))))
  ("Supply a value" 42))

(deftest "displaced and fill-pointer package names"
  (let* ((name (make-array 4 :element-type 'character :fill-pointer 3
                             :displaced-to "xPACKy" :displaced-index-offset 1))
         (package (make-package name :use nil)))
    (unwind-protect
         (let ((*package* *package*))
           (list (package-name (eval (list 'in-package name)))
                 (eq *package* package)))
      (delete-package package)))
  ("PAC" #t))

(deftest "reduce initial value and ordering"
  (list (reduce #'cons nil :initial-value nil)
        (reduce #'+ '(3) :key #'1+)
        (reduce #'cons '(1 2 3) :from-end t :initial-value nil)
        (reduce #'- '(1 2 3))
        (reduce #'- '(1 2 3) :from-end t :initial-value 4)
        (reduce #'+ '(1 2 3) :allow-other-keys nil))
  (nil 4 (1 2 3) -4 -2 6))

(deftest "sized simple array types"
  (list (typep #(x y) '(simple-vector 2))
        (typep #(x y) '(simple-vector 3))
        (typep "xy" '(simple-string 2)))
  (#t nil #t))

(deftest "binary64 float decomposition and limits"
  (list (multiple-value-list (integer-decode-float -1.5d0))
        (multiple-value-list (integer-decode-float least-positive-double-float))
        (float-precision least-positive-double-float)
        (float-sign (scale-float -1.0d0 -2000))
        (= (scale-float 1.0d0 -1022) least-positive-normalized-double-float)
        (eq (find-class 'single-float) (find-class 'double-float)))
  ((6755399441055744 -52 -1) (1 -1074 1) 1 -1.0d0 #t #t))

(deftest "bit tests cover binary64 sign bits and large indices"
  (list (logbitp 63 (ash 1 63)) (logbitp 64 (ash 1 63))
        (logbitp (ash 1 100) -1) (logbitp (ash 1 100) 1)
        (integer-length -1) (integer-length -4))
  (#t nil #t nil 0 2))

(deftest "incf evaluates the delta before reading the place"
  (let ((x 0) (y 10))
    (list (incf x (setf x 1)) x (decf y (setf y 3)) (incf y 1/2)))
  (2 2 0 1/2))

(deftest "byte places"
  (let ((x 5) (y 5))
    (setf (ldb (byte 2 1) x) 1 (mask-field (byte 2 1) y) 0)
    (list x y (dpb 3 (byte 2 4) 0) (ldb (byte 4 2) -1) (logcount -8)
          (logeqv 1 2)))
  (3 1 48 15 3 -4))

(deftest "parse-integer bounds and junk"
  (list (multiple-value-list (parse-integer " -12 "))
        (multiple-value-list (parse-integer "x7fz" :start 1 :radix 16
                                                   :junk-allowed t))
        (multiple-value-list (parse-integer "" :junk-allowed t))
        (handler-case (parse-integer "12x") (parse-error () :error)))
  ((-12 5) (127 3) (nil 0) :error))

(deftest "startup installs the bundled Common Lisp operators"
  (list (every (lambda (feature) (member feature *features*))
               '(:closette :constrictor :common-macros :khazern :ecclesia
                 :concrete-syntax-tree :nontrivial-gray-streams))
        (eq #'copy-tree #'constrictor:copy-tree)
        (eq (macro-function 'when)
            (macro-function 'common-macro-definitions::when))
        (loop for i from 1 to 3 collect i))
  (#t #t #t (1 2 3)))

(defclass gray-output-test (ngray:fundamental-character-output-stream)
  ((target :initarg :target :reader gray-output-test-target)))

(defpackage #:local-nickname-test
  (:use)
  (:local-nicknames (#:l #:common-lisp)))

(deftest "package local nicknames resolve and print only in their owning package"
  (list (find-package "L")
        (let ((*package* (find-package "LOCAL-NICKNAME-TEST")))
          (list (eq (find-package #\L) (find-package "COMMON-LISP"))
                (eq (read-from-string "L:CONS") 'cons)
                (prin1-to-string 'cons))))
  (nil (#t #t "L:CONS")))

(defmethod ngray:stream-write-char ((stream gray-output-test) character)
  (write-char character (gray-output-test-target stream)))

(deftest "standard operations support Gray character output"
  (let* ((target (make-string-output-stream))
         (stream (make-instance 'gray-output-test :target target)))
    (write-string "abcde" stream :start 1 :end 3)
    (assert (fresh-line stream))
    (format stream "~A" :done)
    (list (streamp stream) (output-stream-p stream) (input-stream-p stream)
          (stream-element-type stream) (get-output-stream-string target)
          (close stream) (open-stream-p stream)
          (handler-case (write-char #\a stream)
            (stream-error () :closed))))
  (#t #t nil character "bc
DONE" #t nil :closed))

(deftest "SHADOW creates a symbol even when the name is inherited"
  (let ((package (make-package (symbol-name (gensym "SHADOW-TEST")) :use '("CL"))))
    (shadow '(#:car "CDR") package)
    (list (eq (find-symbol "CAR" package) 'car)
          (nth-value 1 (find-symbol "CDR" package))
          (length (package-shadowing-symbols package))
          (eq (find-symbol "CONS" package) 'cons)))
  (nil :internal 2 #t))

(deftest "pathname merging, matching and namestrings"
  (let ((d (make-pathname :directory '(:absolute "a" "b") :name "n" :type "t")))
    (list (mapcar #'namestring
                  (list (merge-pathnames "x/y" d) (merge-pathnames "c/" "d/e")
                        (merge-pathnames
                         (make-pathname :directory '(:relative :back "z")) d)
                        "foo." ".emacs" "a.b.c"
                        (translate-pathname "/a/b/c.d" "/a/**/*.*" "/z/**/*.e")
                        (make-pathname :name "FOO" :type "Lisp" :case :common)))
          (file-namestring "x/a.b") (directory-namestring "a.b")
          (enough-namestring "/a/b/c.d" d) (enough-namestring "/a/b/x/c.d" d)
          (enough-namestring "/a/c/c.d" d)
          (pathname-match-p "/a/b/c.d" "/a/**/*.d")
          (pathname-match-p "/a/b/c.d" "/x/*/*.d")
          (wild-pathname-p "a/*/b") (wild-pathname-p "a/*/b" :name)
          (pathname-name "foo" :case :common)
          (multiple-value-list (parse-namestring "xxfoo.bar" nil d :start 2))
          (handler-case (pathname (make-string-input-stream ""))
            (type-error () :type-error))))
  (("/a/b/x/y.t" "d/c/e" "/a/z/n.t" "foo." ".emacs" "a.b.c" "/z/b/c.e"
    "foo.Lisp")
   "a.b" "" "c.d" "x/c.d" "/a/c/c.d" t nil t nil "FOO" (#p"foo.bar" 9)
   :type-error))

(deftest "files through logical and wild pathnames"
  (let ((root (namestring (truename "."))))
    (setf (logical-pathname-translations "filetest")
          `(("**;*.*.*" ,(concatenate 'string root "temporary-dir/**/*.*"))))
    (flet ((names (list)
             (sort (mapcar (lambda (p) (subseq (namestring p) (length root)))
                           list)
                   #'string<))
           (file-error-p (function)
             (handler-case (progn (funcall function) nil)
               (file-error () t))))
      (unwind-protect
           (list (nth-value 1 (ensure-directories-exist "filetest:a;b;x.txt"))
                 (nth-value 1 (ensure-directories-exist "filetest:a;b;x.txt"))
                 (with-open-file (s "filetest:a;b;x.txt" :direction :output)
                   (list (namestring (pathname s))
                         (names (list (truename s)))))
                 (names (directory "filetest:**;*.*"))
                 (names (directory "temporary-dir/*/*/*.txt"))
                 (names (mapcar #'second
                                (list (multiple-value-list
                                       (rename-file "filetest:a;b;x.txt"
                                                    "filetest:a;b;y.txt")))))
                 (names (list (probe-file "temporary-dir/a")))
                 (probe-file "filetest:a;b;x.txt")
                 (delete-file "filetest:a;b;y.txt")
                 (file-error-p (lambda () (truename "filetest:a;b;y.txt")))
                 (file-error-p (lambda () (probe-file "*.txt")))
                 (file-error-p (lambda () (open "*.txt")))
                 (file-error-p (lambda () (directory "/../x"))))
        (el:|delete-directory| (concatenate 'string root "temporary-dir")
                               el:t))))
  (#t nil ("FILETEST:A;B;X.TXT.NEWEST" ("temporary-dir/a/b/x.txt"))
   ("temporary-dir/a/" "temporary-dir/a/b/" "temporary-dir/a/b/x.txt")
   ("temporary-dir/a/b/x.txt") ("temporary-dir/a/b/x.txt") ("temporary-dir/a/")
   nil #t #t #t #t #t))

(deftest "logical pathnames parse, print, merge and translate"
  (progn
    (setf (logical-pathname-translations "emcltest")
          '(("CODE;**;*.*" "/src/**/") ("**;*.*" "/other/")))
    (list (namestring (pathname "EMCLTEST:code;sub;file.lisp"))
          (namestring (translate-logical-pathname "emcltest:code;sub;file.lisp"))
          (namestring (translate-logical-pathname "emcltest:doc;a.txt"))
          (typep (pathname "emcltest:a") 'logical-pathname)
          (typep (pathname "nohost:a") 'logical-pathname)
          (pathname-directory "emcltest:;a;b.c")))
  ("EMCLTEST:CODE;SUB;FILE.LISP" "/src/sub/file.lisp" "/other/a.txt" #t nil
   (:relative "A")))

;;; The evaluator compiles functions and loops that run often.
(deftest "a hot closure shares its variables with interpreted code"
  (let ((n 0) (fs nil))
    (dotimes (i 200)
      (incf n i)
      (when (= (mod i 90) 0)
        (let ((j i)) (push (lambda () (incf j) (incf n) j) fs))))
    (list n (mapcar #'funcall fs) (mapcar #'funcall fs) n))
  (19900 (181 91 1) (182 92 2) 19906))

(deftest "a hot function keeps its environment and lambda expression"
  (let* ((k 3) (f (eval '(let ((k 3)) (lambda (y) (setq k (+ k 1)) (list y k)))))
         (r nil))
    (dotimes (i 120) (setq r (funcall f i)))
    (list k r (functionp (compile nil f)) (funcall f 0)))
  (3 (119 123) #t (0 124)))

(deftest "a hot loop leaves for outer blocks and tags"
  (list (block nil
          (let ((i 0))
            (flet ((esc (x) (when (> x 100) (return x))))
              (loop (esc (incf i))))))
        (let ((i 0) (z 0))
          (tagbody
           a (incf i)
             (tagbody
              b (incf z)
                (when (< (mod z 7) 5) (go b))
                (when (< i 100) (go a))))
          (list i z))
        (multiple-value-list
         (let ((i 0))
           (block nil
             (tagbody a (incf i)
                (if (< i 80) (go a) (return (values i 2))))))))
  (101 (100 349) (80 2)))

(deftest "a hot loop expands local macros and binds specials"
  (let ((i 0))
    (declare (special *hot*))
    (macrolet ((inc (x) `(setq ,x (1+ ,x))))
      (symbol-macrolet ((ii i))
        (list (loop (inc ii) (when (> ii 99) (return ii)))
              (let ((*hot* 5))
                (declare (special *hot*))
                (dotimes (i 100) (incf *hot*))
                *hot*)))))
  (100 105))

(deftest "a hot loop signals its errors"
  (handler-case (dotimes (i 100) (when (= i 70) (car i)))
    (type-error (e) (type-error-datum e)))
  70)

(deftest "Emacs Lisp functions call Common Lisp ones"
  (let ((table (make-hash-table)) (keys nil) (k 10))
    (setf (gethash 1 table) 2)
    (el:|maphash| (lambda (key value) (push (list key value k) keys)) table)
    (list keys (el:|mapcar| (lambda (x) (+ x k)) '(1 2))
          (block nil (el:|mapc| (lambda (x) (return x)) '(1 2)))))
  (((1 2 10)) (11 12) 1))

;;; Compiled code refers to a (SETF NAME) function through a symbol.
(deftest "compiled calls see new definitions of a setf function"
  (let ((call (compile nil '(lambda (x) (setf (setf-function-test x) 1)))))
    (list (handler-case (funcall call 5) (undefined-function () :undefined))
          (progn (defun (setf setf-function-test) (new x) (list new x))
                 (funcall call 5))
          (progn (setf (fdefinition '(setf setf-function-test))
                       (lambda (new x) (+ new x)))
                 (funcall call 5))
          (progn (fmakunbound '(setf setf-function-test))
                 (handler-case (funcall call 5)
                   (undefined-function (c) (cell-error-name c))))))
  (:undefined (1 5) 6 (setf setf-function-test)))

(defclass accessor-cache-test () ((a :initform 1 :accessor cached-a)))
(defclass accessor-cache-test-2 (accessor-cache-test)
  ((b :initform 2) (a :allocation :class)))

(deftest "accessors find a slot after the class or the instance changes"
  (let ((x (make-instance 'accessor-cache-test))
        (y (make-instance 'accessor-cache-test-2))
        (results nil))
    (flet ((note (value) (push value results)))
      (note (cached-a x)) (note (cached-a x))
      (note (setf (cached-a y) 5))
      (note (cached-a (make-instance 'accessor-cache-test-2)))
      (note (cached-a x))
      (eval '(defclass accessor-cache-test ()
              ((z :initform 9) (a :initform 1 :accessor cached-a))))
      (note (cached-a x))
      (note (setf (cached-a x) 7)) (note (cached-a x))
      (slot-makunbound x 'a)
      (note (handler-case (cached-a x) (unbound-slot () :unbound))))
    (nreverse results))
  (1 1 5 5 1 1 7 7 :unbound))

(deftype type-test-small () '(integer 0 (10)))

(deftest "type tests in compiled code agree with TYPEP"
  (let ((mismatches nil))
    (dolist (type '(symbol keyword null cons list atom integer fixnum bignum
                    bit unsigned-byte signed-byte float double-float ratio
                    rational real number complex character string
                    simple-vector bit-vector vector array sequence hash-table
                    package pathname function stream t nil
                    (integer 0 5) (integer (0) *) (float 0.0 1.0)
                    (member a 1 2.0) (eql 1.5) (or string (integer 3))
                    (and integer (not (eql 3))) (not symbol) type-test-small
                    (vector t 3) (cons integer) (unsigned-byte 3) (mod 4)
                    (satisfies evenp-integer) boolean standard-object class)
                  mismatches)
      (let ((test (compile nil `(lambda (x) (typep x ',type)))))
        (dolist (x (list nil t 'a :k 0 1 3 5 -1 2.0 0.5 1.5 3/4 #c(1 2)
                         (expt 10 30) #\a "abc" #(1 2 3) #*101 '(1 2)
                         (make-hash-table) *package* #p"a" #'car
                         *standard-output* (find-class 'class)))
          (unless (eq (funcall test x) (typep x type))
            (push (list type x) mismatches))))))
  nil)

(defun evenp-integer (x) (and (integerp x) (evenp x)))

(deftest "strings of bytes and of characters compare alike"
  (let ((bytes (make-string 2 :initial-element (code-char 233)))
        (other (concatenate 'string (list (code-char 233) (code-char 233)))))
    (list (equal bytes other) (equalp bytes (string-upcase other))
          (search other bytes) (equal bytes "ab") (equalp "aBc" "AbC")
          (search "lo" "hello") (search "lo" "hello" :end2 4)
          (search "l" "hello" :start2 3)))
  (#t #t 0 nil #t 3 nil 3))

(deftest "the reader handles escapes, comments and strings in one text"
  (let ((*package* (find-package "KEYWORD")))
    (mapcar (lambda (x) (if (symbolp x) (symbol-name x) x))
            (read-from-string
             (format nil "(a|b c|d \\e ; no ) here~%\"x\\\"y\" #|a #|b|# |#1.5 foo.bar)"))))
  ("Ab cD" "e" "x\"y" 1.5 "FOO.BAR"))

;;; Metaobjects that a program supplies

(defvar *slot-log* nil)
(defclass logged-class (standard-class) ())
(defmethod c2mop:validate-superclass ((class logged-class) (super standard-class))
  t)
(defclass logged-direct-slot (c2mop:standard-direct-slot-definition)
  ((note :initarg :note :initform nil :accessor slot-note)))
(defclass logged-effective-slot (c2mop:standard-effective-slot-definition)
  ((note :initform nil :accessor slot-note)))
(defmethod c2mop:direct-slot-definition-class ((class logged-class) &rest args)
  (declare (ignore args))
  (find-class 'logged-direct-slot))
(defmethod c2mop:effective-slot-definition-class
    ((class logged-class) &rest args)
  (declare (ignore args))
  (find-class 'logged-effective-slot))
(defmethod c2mop:compute-effective-slot-definition :around
    ((class logged-class) name directs)
  (let ((slot (call-next-method)))
    (setf (slot-note slot) (list name (slot-note (first directs))))
    slot))
(defmethod c2mop:slot-value-using-class :before
    ((class logged-class) object slot)
  (push (list :read (slot-note slot)) *slot-log*))
(defmethod (setf c2mop:slot-value-using-class) :before
    (new (class logged-class) object slot)
  (push (list :write (c2mop:slot-definition-name slot) new) *slot-log*))
(defmethod c2mop:slot-boundp-using-class :before
    ((class logged-class) object slot)
  (push (list :boundp (c2mop:slot-definition-name slot)) *slot-log*))

(defclass logged-item ()
  ((a :initarg :a :accessor logged-item-a :note "first")
   (b :initform 2 :reader logged-item-b))
  (:metaclass logged-class))

(deftest "a metaclass has its own slot definitions and slot access"
  (let ((item (make-instance 'logged-item :a 1)))
    (setq *slot-log* nil)
    (list (logged-item-a item)
          (setf (logged-item-a item) 5)
          (slot-value item 'b)
          (slot-boundp item 'a)
          (slot-exists-p item 'c)
          (progn (slot-makunbound item 'a) (slot-boundp item 'a))
          (handler-case (logged-item-a item)
            (unbound-slot (c) (cell-error-name c)))
          (reverse *slot-log*)))
  (1 5 2 #t nil nil a
   ((:read (a "first")) (:write a 5) (:read (b nil)) (:boundp a) (:boundp a)
    (:read (a "first")))))

(defclass slot-definition-test ()
  ((x :initarg :x :initform (+ 1 2) :type integer :reader slot-definition-test-x
      :documentation "doc")
   (y :allocation :class :initform 4)))

(deftest "slot definitions are instances"
  (let* ((class (find-class 'slot-definition-test))
         (direct (first (c2mop:class-direct-slots class)))
         (effective (first (c2mop:class-slots class)))
         (made (make-instance 'c2mop:standard-direct-slot-definition
                              :name 'q :initargs '(:q) :readers '(q-of))))
    (list (typep direct 'c2mop:standard-direct-slot-definition)
          (typep effective 'c2mop:standard-effective-slot-definition)
          (typep effective 'c2mop:direct-slot-definition)
          (c2mop:slot-definition-initform direct)
          (funcall (c2mop:slot-definition-initfunction direct))
          (c2mop:slot-definition-readers direct)
          (documentation direct t)
          (c2mop:slot-definition-location effective)
          (consp (c2mop:slot-definition-location
                  (second (c2mop:class-slots class))))
          (c2mop:slot-definition-name made)
          (c2mop:slot-definition-allocation made)))
  (#t #t nil (+ 1 2) 3 (slot-definition-test-x) "doc" 0 #t q :instance))

(defclass watcher () ((seen :initform () :accessor watcher-seen)))
(defmethod c2mop:update-dependent (metaobject (watcher watcher) &rest args)
  (push (first args) (watcher-seen watcher)))
(defclass watched () ())
(defgeneric watched-generic (x))

(deftest "dependents hear of changes to classes and generic functions"
  (let ((of-class (make-instance 'watcher))
        (of-function (make-instance 'watcher))
        (mapped ()))
    (c2mop:add-dependent (find-class 'watched) of-class)
    (c2mop:add-dependent #'watched-generic of-function)
    (reinitialize-instance (find-class 'watched) :documentation "x")
    (remove-method #'watched-generic
                   (eval '(defmethod watched-generic ((x watched)) 1)))
    (c2mop:map-dependents #'watched-generic
                          (lambda (x) (push (eq x of-function) mapped)))
    (c2mop:remove-dependent #'watched-generic of-function)
    (remove-method #'watched-generic
                   (eval '(defmethod watched-generic ((x watched)) 1)))
    (list (watcher-seen of-class) (reverse (watcher-seen of-function)) mapped))
  ((:documentation) (add-method remove-method) (#t)))

(defclass incompatible-class (standard-class) ())

(deftest "a class can't inherit from one with an incompatible metaclass"
  (handler-case
      (eval '(defclass incompatible (watched) ()
              (:metaclass incompatible-class)))
    (error () :rejected))
  :rejected)

(defgeneric foreign-method (x) (:method ((x number)) (list :number x)))

(deftest "a program can give the function of a method"
  (progn
    (add-method #'foreign-method
                (make-instance
                 'standard-method
                 :lambda-list '(x) :qualifiers ()
                 :specializers (list (find-class 'integer))
                 :function
                 (lambda (args next)
                   (list :integer args (length next)
                         (funcall (c2mop:method-function (first next))
                                  args (rest next))))))
    (list (foreign-method 3) (foreign-method 1.5)))
  ((:integer (3) 1 (:number 3)) (:number 1.5)))

(defclass wrapping-function (standard-generic-function) ()
  (:metaclass c2mop:funcallable-standard-class))
(defmethod c2mop:compute-effective-method
    ((gf wrapping-function) combination methods)
  `(list :wrapped ,(call-next-method)))
(defgeneric wrapped (x)
  (:generic-function-class wrapping-function)
  (:method ((x integer)) (list :int (call-next-method)))
  (:method ((x t)) x)
  (:method :before ((x t)) nil)
  (:method :around ((x integer)) (list :around (call-next-method))))

(deftest "a program can compute effective methods"
  (list (wrapped 3) (wrapped 'a))
  ((:wrapped (:around (:int 3))) (:wrapped a)))

(defclass reversing-function (standard-generic-function) ()
  (:metaclass c2mop:funcallable-standard-class))
(defmethod c2mop:compute-applicable-methods-using-classes
    ((gf reversing-function) classes)
  (values (reverse (call-next-method)) t))
(defmethod compute-applicable-methods ((gf reversing-function) args)
  (reverse (call-next-method)))
(defgeneric reversed (x)
  (:generic-function-class reversing-function)
  (:method ((x integer)) :integer)
  (:method ((x t)) :t))
(defgeneric eql-or-t (x) (:method ((x (eql 3))) 3) (:method ((x t)) x))

(deftest "a program can compute the applicable methods"
  (list (reversed 3)
        (nth-value 1 (c2mop:compute-applicable-methods-using-classes
                      #'eql-or-t (list (class-of 3))))
        (length (c2mop:compute-applicable-methods-using-classes
                 #'eql-or-t (list (class-of "x")))))
  (:t nil 1))

(defclass counting-function (standard-generic-function) ()
  (:metaclass c2mop:funcallable-standard-class))
(defvar *counted* 0)
(defmethod c2mop:make-method-lambda
    ((gf counting-function) method lambda environment)
  (call-next-method gf method
                    `(lambda ,(second lambda) (incf *counted*) ,@(cddr lambda))
                    environment))
(defgeneric counted (x) (:generic-function-class counting-function))
(defmethod counted ((x integer)) (list 1 (call-next-method)))
(defmethod counted ((x t)) 2)

(deftest "a program can process the bodies of methods"
  (progn (setq *counted* 0) (list (counted 1) *counted*))
  ((1 2) 2))

(deftest "a method combination is an object"
  (list (typep (c2mop:generic-function-method-combination #'counted)
               'method-combination)
        (eq (c2mop:find-method-combination #'counted 'progn ())
            (c2mop:find-method-combination #'wrapped 'progn ()))
        (handler-case (c2mop:find-method-combination #'counted 'foreign-method ())
          (error () :unknown)))
  (#t #t :unknown))

(defclass default-class (standard-class) ())
(defmethod c2mop:validate-superclass
    ((class default-class) (super standard-class))
  t)
(defmethod c2mop:compute-default-initargs ((class default-class))
  (list* (list :z ''zed (constantly 'zed)) (call-next-method)))
(defclass default-item () ((z :initarg :z :reader default-item-z))
  (:metaclass default-class))

(deftest "a metaclass can add default initialization arguments"
  (list (default-item-z (make-instance 'default-item))
        (default-item-z (make-instance 'default-item :z 1)))
  (zed 1))

(deftest "ENSURE-CLASS makes a class with accessors"
  (progn
    (c2mop:ensure-class 'ensured-class
                        :direct-superclasses '(slot-definition-test)
                        :direct-slots '((:name w :initargs (:w)
                                         :readers (ensured-class-w))))
    (let ((instance (make-instance 'ensured-class :w 6)))
      (list (funcall 'ensured-class-w instance)
            (slot-definition-test-x instance))))
  (6 3))

(deftest "a class can be a literal"
  (list (make-load-form (find-class 'watched))
        (class-name '#.(find-class 'generic-function))
        (handler-case (make-load-form (make-instance 'watched))
          (error (e) (type-of e))))
  ((find-class 'watched) generic-function error))

(deftest "conditions print as a report"
  (mapcar #'princ-to-string
          (list (make-condition 'unbound-variable :name 'x)
                (make-condition 'undefined-function :name '(setf x))
                (make-condition 'type-error :datum 1 :expected-type 'list)
                (make-condition 'simple-error :format-control "~A!"
                                              :format-arguments '(a))))
  ("The variable X is unbound." "The function (SETF X) is undefined."
   "The value 1 is not of type LIST." "A!"))

;;; The compiler's optimizer

(defun two-values (x) (values nil x))

(deftest "a function sees how many values a form has, whatever its caller did"
  (progn
    (two-values 1)
    (mapcar #'(lambda (x) (two-values x) (multiple-value-list (car x)))
            '((1) (2))))
  ((1) (2)))

(deftest "a throw through a cleanup form keeps its values"
  (list (multiple-value-list
         (catch 'tag (unwind-protect (throw 'tag 1) (two-values 2))))
        (multiple-value-list
         (catch 'tag (unwind-protect (throw 'tag (values 1 2 3))
                       (two-values 2)))))
  ((1) (1 2 3)))

(deftest "a local function called once keeps its bindings apart"
  (let ((functions ()))
    (dotimes (i 3)
      (flet ((note (x &rest more)
               (push #'(lambda () (list (incf x) i more)) functions)))
        (note (* i 10) i)))
    (mapcar #'(lambda (f) (funcall f) (funcall f)) (reverse functions)))
  ((2 3 (0)) (12 3 (1)) (22 3 (2))))

(deftest "a variable that names another keeps its value when that changes"
  (let* ((x 1) (y x) (z y))
    (setq x 2)
    (list x y z (let ((x y)) (incf x) (list x y))))
  (2 1 1 (2 1)))

(deftest "a loop with exits and jumps out of nested tags"
  (let ((trace ()) (i 0))
    (list (block nil
            (tagbody
             next
               (incf i)
               (tagbody
                  (when (oddp i) (go next))
                  (when (> i 6) (return (values i :done)))
                  (push i trace)
                  (when (= i 4) (go skip)))
               (push :inner trace)
             skip
               (go next)))
          trace))
  (8 (:inner 6 4 :inner 2)))

(deftest "arithmetic in compiled loops leaves the types of the host"
  (let ((sum 0) (product 1) (half 1/2))
    (dotimes (i 5)
      (setq sum (+ sum (if (evenp i) i half))
            product (* product (if (= i 3) 1.5d0 2))))
    (list sum product (max 1 half) (- half 1/2) (ash -5 -1) (mod -5 3)
          (truncate 7.5d0 (+ sum -5)) (rem 7.5d0 2)))
  (7 24.0d0 1 0 -3 1 3 1.5d0))

(defstruct redefined-accessor a)
(defstruct accessed-structure a)
(deftest "a structure accessor can be redefined"
  (let ((object (make-redefined-accessor :a 1)))
    (setf (fdefinition 'redefined-accessor-a) #'(lambda (x) (list x)))
    (length (funcall (compile nil '(lambda (x) (redefined-accessor-a x)))
                     object)))
  1)

(deftest "structure accessors and AREF check their arguments"
  (let ((vector (vector 1 2)) (object (make-accessed-structure :a 1)))
    (flet ((type (function)
             (handler-case (funcall function)
               (type-error () :type) (error () :error))))
      (list (type #'(lambda () (accessed-structure-a vector)))
            (type #'(lambda () (setf (accessed-structure-a 3) 1)))
            (type #'(lambda () (aref object 0)))
            (type #'(lambda () (char-code 1))))))
  (:type :type :type :type))

(define-method-combination by-predicate ()
    ((methods small-qualifier-p))
  `(list ,@(mapcar #'(lambda (method) `(call-method ,method)) methods)))
(defun small-qualifier-p (qualifiers)
  (typep qualifiers '(cons (integer 0 9) null)))
(defgeneric by-predicate (x) (:method-combination by-predicate))
(defmethod by-predicate 1 ((x integer)) :integer)
(defmethod by-predicate 2 (x) :any)

(deftest "a predicate chooses the methods of a method group"
  (by-predicate 1)
  (:integer :any))

(format t "~&~@
  All tests completed.~@
  ~@
  PASS:              ~D~@
  FAIL evaluation:   ~D~@
  FAIL compilation:  ~D~@
  FAIL execution:    ~D~%~%"
  *pass* *fail-eval* *fail-comp* *fail-exe*)
