;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 18, Hash Tables.

(IN-PACKAGE "EMACS-CL")

(defun eql-hash (object)
  (cond
    ((CHARACTERP object) (sxhash (CHAR-CODE object)))
    ((NUMBERP object) (sxhash object))
    ((fboundp 'sxhash-eq) (sxhash-eq object))
    (t 0)))

(defun bounded-equal-hash (object depth)
  ;; Bound the walk for deep or circular lists. Objects compared by identity
  ;; must keep their hash when their contents change.
  (cond
    ((zerop depth) 0)
    ((consp object)
     (logxor (* 33 (bounded-equal-hash (car object) (1- depth)))
             (bounded-equal-hash (cdr object) (1- depth))))
    ((STRINGP object) (sxhash (el-string object)))
    ((BIT-VECTOR-P object) (LENGTH object))
    ((PATHNAMEP object)
     (bounded-equal-hash (list (PATHNAME-DIRECTORY object)
                               (PATHNAME-NAME object)
                               (PATHNAME-TYPE object))
                         (1- depth)))
    (t (eql-hash object))))

(defun equal-hash (object)
  (logand most-positive-fixnum (bounded-equal-hash object 6)))

(if (eval-when-compile (eq (type-of (make-hash-table)) 'hash-table))
    (progn
      (cl:defun MAKE-HASH-TABLE (&KEY TEST (SIZE 10) REHASH-SIZE
				 REHASH-THRESHOLD)
	(make-hash-table :test (el-test TEST) :size SIZE))

      (when (eval-when-compile (fboundp 'define-hash-table-test))
	(define-hash-table-test 'EQL #'EQL #'eql-hash)
	(define-hash-table-test 'EQUAL #'EQUAL #'equal-hash)
	(define-hash-table-test 'EQUALP #'EQUALP #'equalp-hash)

	(defun equalp-hash (object)
	  (cond
	    ((CHARACTERP object)	(sxhash (CHAR-UPCASE object)))
	    ((REALP object)		(sxhash (FLOAT object)))
	    ((NUMBERP object)		(+ (sxhash (FLOAT (REALPART object)))
					   (sxhash (FLOAT (IMAGPART object)))))
	    ((consp object)		(+ (equalp-hash (car object))
					   (equalp-hash (cdr object))))
	    ((ARRAYP object)		(equal-hash (ARRAY-DIMENSIONS object)))
	    ((PATHNAMEP object)		(equal-hash object))
	    (t				(eql-hash object)))))

      (defun el-test (fn)
	(cond
	  ((null fn)				'EQL)
	  ((eq fn 'EQ)				'eq)
	  ((eq fn (symbol-function 'EQ))	'eq)
	  ((eq fn 'EQL)			'EQL)
	  ((eq fn (symbol-function 'EQL))	'EQL)
	  ((eq fn 'EQUAL)			'EQUAL)
	  ((eq fn (symbol-function 'EQUAL))	'EQUAL)
	  ((eq fn 'EQUALP)			'EQUALP)
	  ((eq fn (symbol-function 'EQUALP))	'EQUALP)
	  (t
	   (ERROR "Unknown hash table test function"))))

      (defmacro htab (hash)
	hash)

      (cl:defmacro HTAB (hash)
	hash)

      (defun HASH-TABLE-P (object)
	(hash-table-p object))

      (defun HASH-TABLE-TEST (hash)
	(hash-table-test hash)))

    ;; If there isn't a real hash-table type, make one using defstruct.
    (progn
      (DEFSTRUCT (HASH-TABLE (:copier nil) (:constructor mkhash (TABLE TEST)))
        TABLE TEST)

      (cl:defun MAKE-HASH-TABLE (&KEY (TEST #'EQL) (SIZE 10) REHASH-SIZE
				 REHASH-THRESHOLD)
	(mkhash (make-hash-table :test TEST :size SIZE) TEST))

      (defun htab (hash)
	(HASH-TABLE-TABLE hash))

      (cl:defmacro HTAB (hash)
	`(HASH-TABLE-TABLE ,hash))))

(defun HASH-TABLE-COUNT (hash)
  (hash-table-count (htab hash)))

(defun HASH-TABLE-REHASH-SIZE (hash)
  ;; TODO
  0)

(defun HASH-TABLE-REHASH-THRESHOLD (hash)
  ;; TODO
  0)

(defun HASH-TABLE-SIZE (hash)
  ;; TODO
  0)

(defun GETHASH (key hash &optional default)
  (let ((object (gethash key (htab hash) not-found)))
    (if (eq object not-found)
	(cl:values default nil)
	(cl:values object T))))

(DEFINE-SETF-EXPANDER GETHASH (key hash &optional (default nil default-p))
  (with-gensyms (keytemp hashtemp dtemp val)
    (cl:values `(,keytemp ,hashtemp ,@(when default-p `(,dtemp)))
	       `(,key ,hash ,@(when default-p `(,default)))
	       (list val)
	       `(puthash ,keytemp ,val (HTAB ,hashtemp))
	       `(GETHASH ,keytemp ,hashtemp ,@(when default-p `(,dtemp))))))

(defun REMHASH (key hash)
  (remhash key (htab hash)))

(defun MAPHASH (fn hash)
  (maphash (el-function fn) (htab hash))
  nil)

(defun hashlist (hash)
  (let ((list nil))
    (maphash (lambda (k v) (push (cons k v) list)) (htab hash))
    list))

(cl:defmacro WITH-HASH-TABLE-ITERATOR ((name hash) &body body)
  (with-gensyms (list)
    `(LET ((,list (hashlist ,hash)))
       (MACROLET ((,name ()
		    (QUOTE (IF (NULL ,list)
			       nil
			       (LET ((cons (POP ,list)))
				 (VALUES T (CAR cons) (CDR cons)))))))
	 ,@body))))

(defun CLRHASH (hash)
  (clrhash (htab hash))
  hash)

(fset 'SXHASH (symbol-function 'equal-hash))
