;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003 Lars Brinkhoff.
;;; This file implements operators in chapter 13, Characters.

(IN-PACKAGE "EMACS-CL")

;;; System Class CHARACTER
;;; Type BASE-CHAR
;;; Type STANDARD-CHAR
;;; Type EXTENDED-CHAR

(unless use-character-type-p
  (define-storage-layout char (code)))

(defmacro define-character-comparison (name function key)
  `(defun ,name (char &rest chars)
     ;; There are usually two characters.
     (if (and chars (null (cdr chars)))
	 (if (,function (,key char) (,key (car chars))) 'T nil)
       (compare-characters #',function #',key char chars))))

(defun compare-characters (function key char chars)
  "Whether FUNCTION holds between the KEYs of all neighbours in CHAR and CHARS."
  (let ((code (funcall key char))
	(result 'T))
    (dolist (char chars result)
      (let ((next (funcall key char)))
	(unless (funcall function code next)
	  (setq result nil))
	(setq code next)))))

(defun different-characters-p (key char chars)
  "Whether no two of the KEYs of CHAR and CHARS are equal."
  (let ((codes (mapcar key (cons char chars)))
	(result 'T))
    (while codes
      (when (memq (pop codes) codes)
	(setq result nil)))
    result))

(defun char-upcase-code (char)
  (upcase-code (CHAR-CODE char)))

(define-character-comparison CHAR= eq CHAR-CODE)

(defun CHAR/= (char &rest chars)
  (different-characters-p #'CHAR-CODE char chars))

(define-character-comparison CHAR< < CHAR-CODE)

(define-character-comparison CHAR> > CHAR-CODE)

(define-character-comparison CHAR<= <= CHAR-CODE)

(define-character-comparison CHAR>= >= CHAR-CODE)

(define-character-comparison CHAR-EQUAL eq char-upcase-code)

(defun CHAR-NOT-EQUAL (char &rest chars)
  (different-characters-p #'char-upcase-code char chars))

(defun CHAR-LESSP (char &rest chars)
  (compare-characters #'< #'char-upcase-code char chars))

(defun CHAR-GREATERP (char &rest chars)
  (compare-characters #'> #'char-upcase-code char chars))

(defun CHAR-NOT-GREATERP (char &rest chars)
  (compare-characters #'<= #'char-upcase-code char chars))

(defun CHAR-NOT-LESSP (char &rest chars)
  (compare-characters #'>= #'char-upcase-code char chars))

(defun CHARACTER (x)
  (cond
    ((CHARACTERP x)			x)
    ((and (STRINGP x) (= (LENGTH x) 1))	(AREF x 0))
    ((and (SYMBOLP x) (= (LENGTH (SYMBOL-NAME x)) 1))
     (AREF (SYMBOL-NAME x) 0))
    (t
     (type-error x '(OR CHARACTER (STRING 1) SYMBOL)))))

(if use-character-type-p
    (fset 'CHARACTERP (symbol-function 'characterp))
    (defun CHARACTERP (char)
      (vector-and-typep char 'CHARACTER)))

(defun ALPHA-CHAR-P (char)
  (let ((code (CHAR-CODE char)))
    (if (if (< code 128)
	    (or (<= 65 code 90) (<= 97 code 122))
	    (memq (get-char-code-property code 'general-category)
		  '(Lu Ll Lt Lm Lo)))
	'T nil)))

(defun ALPHANUMERICP (char)
  (let ((code (CHAR-CODE char)))
    (if (or (<= 48 code 57)
	    (and (>= code 128)
		 (memq (get-char-code-property code 'general-category)
		       '(Nd Nl No))))
	'T
	(ALPHA-CHAR-P char))))

(defun check-radix (radix)
  (unless (and (integerp radix) (<= 2 radix 36))
    (type-error radix '(INTEGER 2 36))))

(defun DIGIT-CHAR (weight &optional radix)
  (setq radix (or radix 10))
  (check-radix radix)
  (unless (and (integerp weight) (>= weight 0))
    (type-error weight '(INTEGER 0)))
  (when (< weight radix)
    (CODE-CHAR (if (< weight 10)
		   (+ 48 weight)
		   (+ 65 weight -10)))))

(defun DIGIT-CHAR-P (char &optional radix)
  (setq radix (or radix 10))
  (check-radix radix)
  (let* ((code (CHAR-CODE char))
	 (n (cond
	      ((<= 48 code 57) (- code 48))
	      ((<= 65 code 90) (- code 65 -10))
	      ((<= 97 code 122) (- code 97 -10))
	      (t 99))))
    (if (< n radix) n nil)))

(defun graphic-code-p (code)
  (if (< code 128)
      (<= 32 code 126)
      (not (memq (get-char-code-property code 'general-category)
		 '(Cc Cf Cs Co Cn Zl Zp nil)))))

(defun GRAPHIC-CHAR-P (char)
  (if (graphic-code-p (CHAR-CODE char)) 'T nil))

(defun STANDARD-CHAR-P (char)
  (let ((code (CHAR-CODE char)))
    (if (or (<= 32 code 126) (eq code 10)) 'T nil)))

;;; A character has case only if it's half of a pair of characters.  Emacs
;;; Lisp also maps, say, both k and the Kelvin sign to K or k.

(defun upcase-code (code)
  (cond
    ((<= 97 code 122)	(- code 32))
    ((< code 128)	code)
    (t
     (let ((up (upcase code)))
       (if (eq (downcase up) code) up code)))))

(defun downcase-code (code)
  (cond
    ((<= 65 code 90)	(+ code 32))
    ((< code 128)	code)
    (t
     (let ((down (downcase code)))
       (if (eq (upcase down) code) down code)))))

(defun CHAR-UPCASE (char)
  (let* ((code (CHAR-CODE char))
	 (up (upcase-code code)))
    (if (eq up code) char (CODE-CHAR up))))

(defun CHAR-DOWNCASE (char)
  (let* ((code (CHAR-CODE char))
	 (down (downcase-code code)))
    (if (eq down code) char (CODE-CHAR down))))

(defun UPPER-CASE-P (char)
  (let ((code (CHAR-CODE char)))
    (if (eq (downcase-code code) code) nil 'T)))

(defun LOWER-CASE-P (char)
  (let ((code (CHAR-CODE char)))
    (if (eq (upcase-code code) code) nil 'T)))

(defun BOTH-CASE-P (char)
  (or (UPPER-CASE-P char) (LOWER-CASE-P char)))

(if use-character-type-p
    (fset 'CHAR-CODE (symbol-function 'char-to-int))
    (defun CHAR-CODE (char)
      (if (vector-and-typep char 'CHARACTER)
	  (char-code char)
	  (type-error char 'CHARACTER))))

(fset 'CHAR-INT (symbol-function 'CHAR-CODE))

(if use-character-type-p
    (defun CODE-CHAR (code)
      (if (and (integerp code) (<= 0 code) (< code CHAR-CODE-LIMIT))
	  (int-char code)
	  nil))
    (defun CODE-CHAR (code)
      (if (and (integerp code) (<= 0 code) (< code CHAR-CODE-LIMIT))
	  (vector 'CHARACTER code)
	  nil)))

(DEFCONSTANT CHAR-CODE-LIMIT (1+ (max-char)))

(defconst char-names
  '((8 . "Backspace") (9 . "Tab") (10 . "Newline") (10 . "Linefeed")
    (12 . "Page") (13 . "Return") (32 . "Space") (127 . "Rubout")
    (0 . "Nul") (0 . "Null")))

(defun NAME-CHAR (name)
  (let* ((string (el-string (STRING name)))
	 (entry (rassoc* string char-names :test #'equalp))
	 (case-fold-search t))
    (cond
      (entry
       (CODE-CHAR (car entry)))
      ((string-match "\\`U\\([0-9A-F]+\\)\\'" string)
       (CODE-CHAR (string-to-number (match-string 1 string) 16))))))

(defun CHAR-NAME (char)
  (let ((code (CHAR-CODE char)))
    (or (cdr (assq code char-names))
	(if (graphic-code-p code)
	    nil
	    (format "U%04X" code)))))
