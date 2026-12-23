;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 18, Hash Tables.

(IN-PACKAGE "EMACS-CL")

(defun eql-hash (object)
  (cond
    ((integerp object) (sxhash object))
    ((or (symbolp object) (consp object)) (sxhash-eq object))
    ((CHARACTERP object) (sxhash (CHAR-CODE object)))
    ((NUMBERP object) (sxhash object))
    (t (sxhash-eq object))))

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

(defun bounded-equalp-hash (object depth)
  "Hash the first elements of lists and vectors.  Numbers that are = have the
same hash, as do characters that differ in case."
  (cond
    ((zerop depth) 0)
    ((CHARACTERP object)	(sxhash (CHAR-CODE (CHAR-UPCASE object))))
    ;; Adding 0.0 makes the zeros the same.
    ((REALP object)		(sxhash (+ 0.0 (FLOAT object))))
    ((NUMBERP object)		(+ (sxhash (+ 0.0 (FLOAT (REALPART object))))
				   (sxhash (+ 0.0 (FLOAT (IMAGPART object))))))
    ((consp object)
     (logxor (* 33 (bounded-equalp-hash (car object) (1- depth)))
	     (bounded-equalp-hash (cdr object) (1- depth))))
    ((VECTORP object)
     ;; A vector of characters is EQUALP to a string.
     (if (and (not (eq (LENGTH object) 0))
	      (or (STRINGP object) (EVERY #'CHARACTERP object)))
	 (sxhash (upcase (if (STRINGP object)
			     (el-string object)
			     (host-string (mapcar #'CHAR-CODE
						  (sequence-to-list object))))))
	 (let ((hash (LENGTH object)))
	   (dotimes (i (min depth hash) hash)
	     (setq hash (logxor (* 33 hash)
				(bounded-equalp-hash (AREF object i)
						     (1- depth))))))))
    ((ARRAYP object)		(ARRAY-TOTAL-SIZE object))
    ((PATHNAMEP object)		(bounded-equal-hash object depth))
    ((hash-table-p object)	(hash-table-count object))
    ;; The instances of a structure have the same first element.
    ((and (vectorp object) (> (length object) 0))
				(eql-hash (aref object 0)))
    (t				(eql-hash object))))

(defun equalp-hash (object)
  (logand most-positive-fixnum (bounded-equalp-hash object 6)))

(if (eval-when-compile (eq (type-of (make-hash-table)) 'hash-table))
    (progn
      (cl:defun MAKE-HASH-TABLE (&KEY TEST (SIZE 10) REHASH-SIZE
				 REHASH-THRESHOLD)
	(make-hash-table :test (el-test TEST) :size SIZE))

      (when (eval-when-compile (fboundp 'define-hash-table-test))
	(define-hash-table-test 'EQL #'EQL #'eql-hash)
	(define-hash-table-test 'EQUAL #'EQUAL #'equal-hash)
	(define-hash-table-test 'EQUALP #'EQUALP #'equalp-hash))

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
	(if (hash-table-p object) 'T nil))

      (defun HASH-TABLE-TEST (hash)
	(let ((test (hash-table-test hash)))
	  (if (eq test 'eq) 'EQ test))))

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

(fset 'HASH-TABLE-REHASH-SIZE (symbol-function 'hash-table-rehash-size))

(fset 'HASH-TABLE-REHASH-THRESHOLD
      (symbol-function 'hash-table-rehash-threshold))

(fset 'HASH-TABLE-SIZE (symbol-function 'hash-table-size))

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
  (let ((count (hash-table-count (htab hash))))
    (remhash key (htab hash))
    (if (eq count (hash-table-count (htab hash))) nil 'T)))

(defun MAPHASH (fn hash)
  (maphash (sequence-function fn) (htab hash))
  (cl:values nil))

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

;;; Unlike equal-hash, this must return the same value for symbols with the
;;; same name.
(defun SXHASH (object)
  (if (symbolp object)
      (logand most-positive-fixnum (sxhash (SYMBOL-NAME object)))
      (equal-hash object)))
