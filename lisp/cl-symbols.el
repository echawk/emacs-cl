;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 10, Symbols.

(IN-PACKAGE "EMACS-CL")

;;; Note that the Emacs Lisp symbol nil doubles as the Common Lisp
;;; symbol NIL.  This requires special attention in SYMBOL-NAME.

;;; The SYMBOL system class is built in.

(defun SYMBOLP (object)
  (if (symbolp object) 'T nil))

(defun KEYWORDP (sym)
  (if (and (symbolp sym)
	   (eq (SYMBOL-PACKAGE sym) *keyword-package*))
      'T
      nil))

(defun MAKE-SYMBOL (string)
  (unless (STRINGP string)
    (type-error string 'STRING))
  (make-symbol (el-string string)))

(defun COPY-SYMBOL (sym &optional copy-properties)
  (let ((new (make-symbol (SYMBOL-NAME sym))))
    (when copy-properties
      (when (boundp sym)
	(setf (symbol-value new) (symbol-value sym)))
      (when (fboundp sym)
	(setf (symbol-function new) (symbol-function sym)))
      (setf (symbol-plist new) (copy-list (symbol-plist sym))))
    new))

(cl:defun GENSYM (&OPTIONAL (x "G"))
  (multiple-value-bind (prefix suffix)
      (cond
	((STRINGP x)	(values x (prog1 *GENSYM-COUNTER*
				      (setq *GENSYM-COUNTER*
					    (binary+ *GENSYM-COUNTER* 1)))))
	((INTEGERP x)	(values "G" x))
	(t		(type-error x '(OR STRING INTEGER))))
    (MAKE-SYMBOL (concat (el-string prefix) (number-to-string suffix)))))

(DEFVAR *GENSYM-COUNTER* 1)

(defvar *gentemp-counter* 1)

(cl:defun GENTEMP (&OPTIONAL (prefix "T") (package *PACKAGE*))
  (unless (STRINGP prefix)
    (type-error prefix 'STRING))
  (catch 'GENTEMP
    (loop
      (MULTIPLE-VALUE-BIND (symbol found)
	  (INTERN (FORMAT nil "~A~D" prefix *gentemp-counter*) package)
	(unless found
	  (throw 'GENTEMP (cl:values symbol)))
	(incf *gentemp-counter*)))))

; (defun SYMBOL-FUNCTION (symbol)
;   (unless (symbolp symbol)
;     (type-error symbol 'SYMBOL))
;   (unless (fboundp symbol)
;     (ERROR 'UNDEFINED-FUNCTION (kw NAME) symbol))
;   (symbol-function symbol))

; (DEFSETF SYMBOL-FUNCTION (symbol) (fn)
;   `(fset ,symbol ,fn))

(defun SYMBOL-FUNCTION (symbol)
  (unless (symbolp symbol)
    (type-error symbol 'SYMBOL))
  (unless (FBOUNDP symbol)
    (ERROR 'UNDEFINED-FUNCTION (kw NAME) symbol))
  (let ((fn (and (fboundp symbol) (symbol-function symbol))))
    (cond
      ;; Macros and special operators.
      ((null fn)
       nil)
      ((and (consp fn)
	    (eq (car fn) 'macro))
       nil)
      (t
       (interpreted-function fn)))))

(defsetf SYMBOL-FUNCTION set-symbol-function)

(DEFSETF SYMBOL-FUNCTION set-symbol-function)

(defvar *interpreted-functions* (make-hash-table :test 'eq :weakness 'key)
  "Maps host functions to the interpreted functions that they call.")

(defun interpreted-function (fn)
  "The function that the host function FN stands for."
  (gethash fn *interpreted-functions* fn))

(defun el-function (fn)
  "A function that the host can call like FN."
  (if (INTERPRETED-FUNCTION-P fn)
      (MULTIPLE-VALUE-BIND (body declarations)
          (parse-body (cddr (interp-fn-lambda-exp fn)))
        (let* ((doc (interp-fn-doc fn))
               (command (or (assq 'INTERACTIVE declarations)
                            (and (memq 'INTERACTIVE declarations) '(INTERACTIVE))))
	       (caller (apply-partially #'apply-interpreted-function fn))
	       (function
		(if (or doc command)
		    (apply #'make-byte-code
			   (aref caller 0) (aref caller 1)
			   (aref caller 2) (aref caller 3)
			   doc
			   (when command
			     (list (if (stringp (second command))
				       (second command)
				     (when (cdr command)
				       `(eval-with-env
					 ',(second command)
					 ,(interp-fn-env fn)))))))
		  caller)))
	  (puthash function fn *interpreted-functions*)
	  function))
    fn))

(defun set-symbol-function (symbol fn)
  (remhash symbol *structure-accessors*)
  (fset symbol
	(cond
	  ((INTERPRETED-FUNCTION-P fn)	(el-function fn))
	  ((FUNCTIONP fn)		fn)
	  (t				(type-error fn 'FUNCTION)))))

(defun SYMBOL-NAME (symbol)
  (if symbol
      (symbol-name symbol)
      "NIL"))

(defvar *symbol-package-table* (make-hash-table :test 'eq :weakness t))

(defun SYMBOL-PACKAGE (sym)
  (unless (symbolp sym)
    (type-error sym 'SYMBOL))
  (or (gethash sym *symbol-package-table*)
      (when (interned-p sym) *emacs-lisp-package*)))

(defsetf SYMBOL-PACKAGE (sym) (package)
  `(if (null ,package)
       (progn (remhash ,sym *symbol-package-table*) ,package)
       (setf (gethash ,sym *symbol-package-table*) ,package)))

(fset 'SYMBOL-PLIST (symbol-function 'symbol-plist))

(DEFSETF SYMBOL-PLIST (symbol) (plist)
  `(setplist ,symbol ,plist))

(fset 'SYMBOL-VALUE (symbol-function 'symbol-value))

(defsetf SYMBOL-VALUE (symbol) (val)
  `(set ,symbol ,val))

(DEFSETF SYMBOL-VALUE (symbol) (val)
  `(SET ,symbol ,val))

(defun GET (symbol property &optional default)
  (GETF (symbol-plist symbol) property default))

(DEFSETF GET (symbol property &optional default) (val)
  `(put ,symbol ,property ,val))

(defun REMPROP (symbol indicator)
  (MULTIPLE-VALUE-BIND (plist found)
      (remove-property (symbol-plist symbol) indicator)
    (setplist symbol plist)
    (cl:values found)))

(defun BOUNDP (symbol)
  (unless (symbolp symbol)
    (type-error symbol 'SYMBOL))
  (if (boundp symbol) 'T nil))

(defun MAKUNBOUND (symbol)
  (unless (symbolp symbol)
    (type-error symbol 'SYMBOL))
  (makunbound symbol))

(fset 'SET (symbol-function 'set))

;;; UNBOUND-VARIABLE in cl-conditions.el.
