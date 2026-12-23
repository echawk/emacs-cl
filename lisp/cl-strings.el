;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 16, Strings.

(IN-PACKAGE "EMACS-CL")

;;; System Class STRING

(defun host-string (codes)
  "An Emacs Lisp string of the characters whose codes are in a list."
  ;; CONCAT would return a unibyte string for raw bytes.
  (apply #'string codes))

(defun ascii-string-p (string)
  "Whether the host's STRING only has ASCII characters."
  (let ((string (if (multibyte-string-p string)
		    string
		    (string-to-multibyte string))))
    (eq (string-bytes string) (length string))))

;;; Type BASE-STRING

;;; Type SIMPLE-STRING

;;; Type SIMPLE-BASE-STRING

(defun SIMPLE-STRING-P (object)
  (if (or (stringp object)
	  (and (vector-and-typep object 'nil-vector)
	       (simple-header-p object)))
      'T
      nil))

(defun CHAR (string index)
  (cond
    ((stringp string)
     (SCHAR string index))
    ((STRINGP string)
     (ROW-MAJOR-AREF string index))
    (t
     (type-error string 'STRING))))

(defsetf CHAR (string index) (char)
  `(SET-CHAR ,char ,string ,index))

(DEFINE-SETF-EXPANDER CHAR (string index)
  (let ((obj (gensym))
	(stemp (gensym))
	(itemp (gensym)))
    (cl:values (list stemp itemp)
	       (list string index)
	       (list obj)
	       `(SET-CHAR ,obj ,stemp ,itemp)
	       `(CHAR ,stemp ,itemp))))

(defun SET-CHAR (char string index)
  (cond
    ((stringp string)
     (SET-SCHAR char string index))
    ((STRINGP string)
     (set-row-major-aref string index char))
    (t
     (type-error string 'STRING))))

(if use-character-type-p
    (defun SCHAR (string index)
      (aref string index))
    (defun SCHAR (string index)
      (CODE-CHAR (aref string index))))

(if use-character-type-p
    (defsetf SCHAR (string index) (char)
      `(aset ,string ,index ,char))
    (defsetf SCHAR (string index) (char)
      (let ((temp (gensym)))
	`(let ((,temp ,char))
	   (aset ,string ,index (CHAR-CODE ,temp))
	   ,temp))))
	

(DEFINE-SETF-EXPANDER SCHAR (string index)
  (let ((obj (gensym))
	(stemp (gensym))
	(itemp (gensym)))
    (cl:values (list stemp itemp)
	       (list string index)
	       (list obj)
	       `(SET-SCHAR ,obj ,stemp ,itemp)
	       `(SCHAR ,stemp ,itemp))))

(if use-character-type-p
    (defun SET-SCHAR (char string index)
      (aset string index char))
    (defun SET-SCHAR (char string index)
      (aset string index (CHAR-CODE char))
      char))

(defun STRING (x)
  (cond
    ((STRINGP x)	x)
    ((SYMBOLP x)	(SYMBOL-NAME x))
    ((CHARACTERP x)	(MAKE-STRING 1 (kw INITIAL-ELEMENT) x))
    (t			(type-error x '(OR STRING SYMBOL CHARACTER)))))

(defun string-range-end (string start end)
  "Check START and END, and return the index they designate as the end."
  (let ((length (LENGTH string)))
    (unless end
      (setq end length))
    (unless (and (integerp end) (<= 0 end length))
      (type-error end (list 'INTEGER 0 length)))
    (unless (and (integerp start) (<= 0 start end))
      (type-error start (list 'INTEGER 0 end)))
    end))

(defun nstring-map (function string start end)
  "Replace each character code in part of STRING by what FUNCTION returns."
  (unless (STRINGP string)
    (type-error string 'STRING))
  (setq end (string-range-end string start end))
  (let ((storage (array-own-storage string))
	(i start))
    (while (< i end)
      (let* ((code (if storage
		       (aref storage i)
		       (CHAR-CODE (ROW-MAJOR-AREF string i))))
	     (new (funcall function code)))
	(unless (eq new code)
	  (if storage
	      (aset storage i new)
	      (set-row-major-aref string i (CODE-CHAR new)))))
      (setq i (1+ i))))
  string)

(cl:defun NSTRING-UPCASE (string &KEY (START 0) END)
  (nstring-map #'upcase-code string START END))

(cl:defun NSTRING-DOWNCASE (string &KEY (START 0) END)
  (nstring-map #'downcase-code string START END))

(cl:defun NSTRING-CAPITALIZE (string &KEY (START 0) END)
  (let ((in-word-p nil))
    (nstring-map (lambda (code)
		   (prog1 (if in-word-p
			      (downcase-code code)
			      (upcase-code code))
		     (setq in-word-p (ALPHANUMERICP (CODE-CHAR code)))))
		 string START END)))

(cl:defun STRING-UPCASE (string &KEY (START 0) END)
  (if (and (stringp string) (eq START 0) (null END) (ascii-string-p string))
      (upcase string)
      (nstring-map #'upcase-code (COPY-SEQ (STRING string)) START END)))

(cl:defun STRING-DOWNCASE (string &KEY (START 0) END)
  (if (and (stringp string) (eq START 0) (null END) (ascii-string-p string))
      (downcase string)
      (nstring-map #'downcase-code (COPY-SEQ (STRING string)) START END)))

(cl:defun STRING-CAPITALIZE (string &KEY (START 0) END)
  (NSTRING-CAPITALIZE (COPY-SEQ (STRING string)) (kw START) START (kw END) END))

(defun trim-string (bag string leftp rightp)
  (setq string (STRING string))
  (let ((codes nil)
	(start 0)
	(end (LENGTH string)))
    (dosequence (char bag)
      (when (CHARACTERP char)
	(push (CHAR-CODE char) codes)))
    (when leftp
      (while (and (< start end)
		  (memq (CHAR-CODE (CHAR string start)) codes))
	(incf start)))
    (when rightp
      (while (and (< start end)
		  (memq (CHAR-CODE (CHAR string (1- end))) codes))
	(decf end)))
    (SUBSEQ string start end)))

(defun STRING-TRIM (chars string)
  (trim-string chars string t t))

(defun STRING-LEFT-TRIM (chars string)
  (trim-string chars string t nil))

(defun STRING-RIGHT-TRIM (chars string)
  (trim-string chars string nil t))

(defun string-order (string1 string2 start1 end1 start2 end2 fold-case)
  "Compare parts of two string designators.  Return a cons of the first index
in STRING1 where they differ, and a negative number if STRING1 is less,
zero if the strings are equal, or a positive number if STRING1 is greater."
  (setq string1 (el-string (STRING string1))
	string2 (el-string (STRING string2))
	end1 (string-range-end string1 start1 end1)
	end2 (string-range-end string2 start2 end2))
  (let ((order (compare-strings string1 start1 end1 string2 start2 end2
				fold-case)))
    (if (eq order t)
	(cons end1 0)
	(cons (+ start1 (abs order) -1) order))))

(defmacro define-string-comparison (name fold-case result)
  "Define a function which returns RESULT, a form with the variables INDEX and
ORDER bound to the parts of what `string-order' returns."
  `(cl:defun ,name (string1 string2 &KEY (START1 0) END1 (START2 0) END2)
     (let* ((result (string-order string1 string2 START1 END1 START2 END2
				  ,fold-case))
	    (index (car result))
	    (order (cdr result)))
       ,result)))

(define-string-comparison STRING= nil
  (if (= order 0) 'T nil))

(define-string-comparison STRING/= nil
  (if (= order 0) nil index))

(define-string-comparison STRING< nil
  (if (< order 0) index nil))

(define-string-comparison STRING> nil
  (if (> order 0) index nil))

(define-string-comparison STRING<= nil
  (if (<= order 0) index nil))

(define-string-comparison STRING>= nil
  (if (>= order 0) index nil))

(define-string-comparison STRING-EQUAL t
  (if (= order 0) 'T nil))

(define-string-comparison STRING-NOT-EQUAL t
  (if (= order 0) nil index))

(define-string-comparison STRING-LESSP t
  (if (< order 0) index nil))

(define-string-comparison STRING-GREATERP t
  (if (> order 0) index nil))

(define-string-comparison STRING-NOT-GREATERP t
  (if (<= order 0) index nil))

(define-string-comparison STRING-NOT-LESSP t
  (if (>= order 0) index nil))

(defun STRINGP (object)
  (if (or (stringp object)
	  (vector-and-typep object 'STRING)
	  (vector-and-typep object 'nil-vector))
      'T
      nil))

(if use-character-type-p
    (cl:defun MAKE-STRING (size &KEY INITIAL-ELEMENT ELEMENT-TYPE)
      (make-string size (or INITIAL-ELEMENT ?\000)))
    (cl:defun MAKE-STRING (size &KEY INITIAL-ELEMENT ELEMENT-TYPE)
      (make-string size (if INITIAL-ELEMENT (CHAR-CODE INITIAL-ELEMENT) 0)
		   t)))
