;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 5, Data and Control Flow.

(IN-PACKAGE "EMACS-CL")

(define-storage-layout interp-fn (lambda-exp env name doc code))

(defvar evaluator-compilation-threshold most-positive-fixnum
  "How often a function is called, or a loop repeats, before the evaluator
compiles it.  This changes when the compiler is ready.")

(defun call-interpreted-function (fn args)
  "Call FN, compiling it if it has been called often.  Its code is a count of
calls, a compiled function, or nil if it can't be compiled."
  (let ((code (interp-fn-code fn)))
    (when (integerp code)
      (setf (interp-fn-code fn)
	    (setq code (if (< code evaluator-compilation-threshold)
			   (1+ code)
			 (compile-for-evaluator (interp-fn-lambda-exp fn)
						(interp-fn-env fn))))))
    (if (or (null code) (integerp code))
	(eval-lambda-expr (interp-fn-lambda-exp fn) args (interp-fn-env fn))
      (apply code args))))

(defun apply-interpreted-function (fn &rest args)
  (setq nvals 1 mvals nil)
  (call-interpreted-function fn args))

(defvar *setf-definitions* (make-hash-table))

(defvar *setf-function-names* (make-hash-table)
  "Maps the symbol in a name like (SETF FOO) to an uninterned symbol.
The host can call the function through that symbol.")

(defun setf-function-name (accessor)
  (or (gethash accessor *setf-function-names*)
      (let ((name (make-symbol (concat "(SETF " (symbol-name accessor) ")"))))
	(put name 'setf-accessor accessor)
	(puthash accessor name *setf-function-names*)
	(fset-setf-function-name name (gethash accessor *setf-definitions*))
	name)))

(defun fset-setf-function-name (name fn)
  (fset name (if fn
		 (el-function fn)
	       ;; There may be a setf expander, now or later.
	       `(lambda (&rest args)
		  (APPLY (FDEFINITION '(SETF ,(get name 'setf-accessor)))
			 args)))))

(defun set-setf-definition (accessor fn)
  "Make FN the function (SETF ACCESSOR), or undefine it if FN is nil."
  (if fn
      (puthash accessor fn *setf-definitions*)
    (remhash accessor *setf-definitions*))
  (let ((name (gethash accessor *setf-function-names*)))
    (when name
      (fset-setf-function-name name fn)))
  fn)

(defvar *setf-expanders* (make-hash-table))

(unless (fboundp 'functionp)
  (defun functionp (object)
    (or (subrp object)
	(byte-code-function-p object)
	(and (consp object)
	     (eq (car object) 'lambda)))))

(defun APPLY (fn &rest args)
  (unless args
    (ERROR 'PROGRAM-ERROR))
  (setq nvals 1 mvals nil)
  (cond
    ((COMPILED-FUNCTION-P fn)
     (apply #'apply fn args))
    ((INTERPRETED-FUNCTION-P fn)
     (call-interpreted-function fn (append (butlast args) (car (last args)))))
    ((host-lambda-p fn)
     (apply #'apply fn args))
    (t
     (apply #'APPLY (designated-function fn) args))))

(defun designated-function (designator)
  "The function that a symbol or function name designates."
  (unless (or (symbolp designator) (setf-name-p designator))
    (type-error designator '(OR FUNCTION SYMBOL)))
  (or (FDEFINITION designator)
      ;; A macro or a special operator.
      (ERROR 'UNDEFINED-FUNCTION (kw NAME) designator)))

(defun function-block-name (name)
  (cond
    ((symbolp name)		name)
    ((setf-name-p name)		(second name))
    (t				(not-function-name-error name))))

(cl:defmacro DEFUN (name lambda-list &body forms)
  (MULTIPLE-VALUE-BIND (body decls doc) (parse-body forms t)
    `(EVAL-WHEN (,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
       (set-fun (QUOTE ,name) (LAMBDA ,lambda-list
				,@(when doc `(,doc))
				,@(when decls `((DECLARE ,@decls)))
				(BLOCK ,(function-block-name name)
				  ,@body))))))

(defvar *structure-accessors* (make-hash-table :test 'eq)
  "Maps the accessors of structures that aren't lists or arrays to the index of
the slot and the quoted name of the structure.")

(defun set-fun (name fn)
  (cond
    ((symbolp name)
     ;; The host can call any function through its name.
     (fset name (el-function fn))
     (remhash name *structure-accessors*))
    ((setf-name-p name)
     (set-setf-definition (second name) fn))
    (t
     (not-function-name-error name)))
  (when (fboundp 'set-function-name)
    (set-function-name fn name))
  (cl:values name))

(defun setf-name-p (name)
  (and (eq (car-safe name) 'SETF)
       (consp (cdr name))
       (symbolp (cadr name))
       (null (cddr name))))

(defun not-function-name-error (name)
  (type-error name '(OR SYMBOL (CONS (EQL SETF) (CONS SYMBOL NULL)))))

(defun FDEFINITION (name)
  (cond
    ;; The usual case.
    ((and (symbolp name)
	  (byte-code-function-p (symbol-function name))
	  (null (gethash name *macro-functions*))
	  (fboundp 'SYMBOL-FUNCTION))
     (interpreted-function (symbol-function name)))
    ((symbolp name)
     (unless (FBOUNDP name)
       (ERROR 'UNDEFINED-FUNCTION (kw NAME) name))
     (if (or (SPECIAL-OPERATOR-P name) (MACRO-FUNCTION name))
	 nil
	 (if (fboundp 'SYMBOL-FUNCTION)
	     (SYMBOL-FUNCTION name)
	     (symbol-function name))))
    ((setf-name-p name)
     (or (gethash (second name) *setf-definitions*)
	 (when (gethash (second name) *setf-expanders*)
	   (expander-setf-function (second name)))
	 (ERROR 'UNDEFINED-FUNCTION (kw NAME) name)))
    (t
     (not-function-name-error name))))

;;; #'(SETF FOO) also works for accessors with a setf expander.
(defun expander-setf-function (accessor)
  (apply-partially
   (lambda (accessor value &rest args)
     (EVAL `(SETF (,accessor ,@(mapcar (lambda (arg) `(QUOTE ,arg)) args))
		  (QUOTE ,value))))
   accessor))

(defsetf FDEFINITION (name) (fn)
  `(cond
    ((symbolp ,name)
     (remhash ,name *structure-accessors*)
     (fset ,name (el-function ,fn)))
    ((setf-name-p ,name)
     (set-setf-definition (second ,name) ,fn))
    (t
     (not-function-name-error ,name))))

(defun FBOUNDP (name)
  (cond
    ((symbolp name)
     (if (or (fboundp name) (SPECIAL-OPERATOR-P name)
	     (gethash name *macro-functions*))
	 'T
	 nil))
    ((setf-name-p name)
     (if (gethash (second name) *setf-definitions*) 'T nil))
    (t
     (not-function-name-error name))))
    
(defun FMAKUNBOUND (name)
  (cond
    ((symbolp name)
     (fmakunbound name)
     (remhash name *structure-accessors*)
     (remhash name *macro-functions*))
    ((setf-name-p name)
     (set-setf-definition (second name) nil))
    (t
     (not-function-name-error name)))
  name)
    
;;; Special operators: FLET, LABELS, MACROLET

(defun FUNCALL (fn &rest args)
  (setq nvals 1 mvals nil)
  (cond
    ((COMPILED-FUNCTION-P fn)
     (apply fn args))
    ((INTERPRETED-FUNCTION-P fn)
     (call-interpreted-function fn args))
    ((host-lambda-p fn)
     (apply fn args))
    (t
     (APPLY (designated-function fn) args))))

;;; Special operator: FUNCTION

(defun FUNCTION-LAMBDA-EXPRESSION (fn)
  (cond
    ((INTERPRETED-FUNCTION-P fn)	(cl:values (interp-fn-lambda-exp fn)
						   T nil))
    ((subrp fn)				(cl:values nil nil nil))
    ((byte-code-function-p fn)		(cl:values nil nil nil))
    ((FUNCTIONP fn)			(cl:values nil T nil))
    (t					(type-error fn 'FUNCTION))))

(defun host-lambda-p (object)
  (and (consp object) (functionp object)))

(defun FUNCTIONP (object)
  (if (or (byte-code-function-p object)
	  (subrp object)
	  (INTERPRETED-FUNCTION-P object)
	  (host-lambda-p object))
      'T
      nil))

(defun COMPILED-FUNCTION-P (object)
  (if (or (byte-code-function-p object)
	  (subrp object))
      'T
      nil))

(defvar *constants* '(nil T PI))

(defmacro* DEFCONSTANT (name initial-value &optional documentation)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (defconst ,name ,initial-value
       ,@(when documentation `(,documentation)))
     (pushnew ',name *constants*)
     ',name))

(defun document-variable (name documentation)
  (when documentation
    `((set-documentation (QUOTE ,name) (QUOTE VARIABLE) ,documentation))))

(cl:defmacro DEFCONSTANT (name initial-value &optional documentation)
  (with-gensyms (value)
    `(EVAL-WHEN (,(kw COMPILE-TOPLEVEL) ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
       (PUSHNEW (QUOTE ,name) *constants*)
       (LET ((,value ,initial-value))
	 (WHEN (AND (BOUNDP (QUOTE ,name))
		    (NOT (EQL ,name ,value)))
	   (WARN "Redefining constant ~S." (QUOTE ,name)))
	 ;; Using Emacs Lisp set lets of sneak by the access check
	 ;; that Common Lisp SETQ does for constants.
	 (set (QUOTE ,name) ,value))
       ,@(document-variable name documentation)
       (QUOTE ,name))))

(DEFCONSTANT CALL-ARGUMENTS-LIMIT 50)

(DEFCONSTANT LAMBDA-LIST-KEYWORDS
  '(&ALLOW-OTHER-KEYS &AUX &BODY &ENVIRONMENT &KEY &OPTIONAL &REST &WHOLE))

(DEFCONSTANT LAMBDA-PARAMETERS-LIMIT 50)

(defvar *specials* (list '*MACROEXPAND-HOOK*))

(defmacro DEFVAR (name &rest rest)
  `(progn
    (pushnew ',name *specials*)
    (defvar ,name ,@rest)))

(cl:defmacro DEFVAR (name &optional (initial-value nil valuep) documentation)
  (pushnew name *specials*)
  `(PROGN
     (EVAL-WHEN (,(kw COMPILE-TOPLEVEL) ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
       (DECLAIM (SPECIAL ,name)))
     (EVAL-WHEN (,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
       ,@(when valuep
	   `((UNLESS (BOUNDP (QUOTE ,name))
	       (SETQ ,name ,initial-value))))
       ,@(document-variable name documentation)
       (QUOTE ,name))))

(cl:defmacro DEFPARAMETER (name initial-value &optional documentation)
  `(PROGN
     (EVAL-WHEN (,(kw COMPILE-TOPLEVEL) ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
       (DECLAIM (SPECIAL ,name)))
     (EVAL-WHEN (,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
       (SETQ ,name ,initial-value)
       ,@(document-variable name documentation)
       (QUOTE ,name))))

(defun lambda-list-keyword-p (x)
  (member x LAMBDA-LIST-KEYWORDS))

(defun find-keyword-argument (key args)
  "The tail of the property list ARGS that starts with KEY."
  (while (and args (not (eq (car args) key)))
    (setq args (cddr args)))
  args)

(defun check-keyword-arguments (args keys)
  "Signal an error unless ARGS is a property list with only KEYS in it.
KEYS is t if any key is allowed."
  (let ((allow (or (eq keys t)
		   (cadr (find-keyword-argument (kw ALLOW-OTHER-KEYS) args)))))
    (while args
      (unless (and (consp (cdr-safe args))
		   (or allow (memq (car args) keys)
		       (eq (car args) (kw ALLOW-OTHER-KEYS))))
	(ERROR 'PROGRAM-ERROR))
      (setq args (cddr args)))))

(defun check-destructuring (ok)
  (unless ok
    (ERROR 'PROGRAM-ERROR)))

(defun destructuring-bindings (lambda-list list)
  "LET* bindings that destructure the value of the variable LIST."
  (let ((bindings nil)
	(rest-p nil)
	(allow (dotted-memq '&ALLOW-OTHER-KEYS lambda-list))
	(keys-p (dotted-memq '&KEY lambda-list))
	(checked nil))
    (cl-labels
	((bind (var form)
	   (if (and var (symbolp var))
	       (push (list var form) bindings)
	       (let ((sublist (gensym)))
		 (push (list sublist form) bindings)
		 (setq bindings (append (reverse (destructuring-bindings
						  var sublist))
					bindings)))))
	 (check (form)
	   (push (list (gensym) form) bindings))
	 (check-end ()
	   (unless checked
	     (setq checked t)
	     (cond
	       (keys-p
		(check `(check-keyword-arguments
			 ,list ,(if allow
				    't
				    `(QUOTE ,(lambda-list-keys lambda-list))))))
	       ((not rest-p)
		(check `(check-destructuring (NULL ,list))))))))
      (do-lambda-list (((key var) default supp) kind lambda-list)
	(case kind
	  (&WHOLE
	   ;; By itself, it takes any object.
	   (setq rest-p (null (cddr lambda-list)))
	   (bind var list))
	  (:required
	   (check `(check-destructuring (CONSP ,list)))
	   (bind var `(CAR ,list))
	   (push `(,list (CDR ,list)) bindings))
	  (&OPTIONAL
	   (bind var `(IF (CONSP ,list) (CAR ,list) ,default))
	   (when supp
	     (bind supp `(IF (CONSP ,list) T nil)))
	   (push `(,list (IF (CONSP ,list) (CDR ,list) ,list)) bindings))
	  ((&REST &BODY)
	   (setq rest-p t)
	   (bind var list))
	  (&KEY
	   (check-end)
	   (let ((tail (gensym)))
	     (push `(,tail (find-keyword-argument (QUOTE ,key) ,list)) bindings)
	     (bind var `(IF ,tail (CAR (CDR ,tail)) ,default))
	     (when supp
	       (bind supp `(IF ,tail T nil)))))
	  (&AUX
	   (check-end)
	   (bind var default))
	  (t
	   (ERROR "~S not allowed in destructuring." kind))))
      (check-end))
    (nreverse bindings)))

(defun dotted-memq (item list)
  (while (and (consp list) (not (eq (car list) item)))
    (setq list (cdr list)))
  (when (consp list)
    list))

(cl:defmacro DESTRUCTURING-BIND (lambda-list form &body forms)
  (with-gensyms (list)
    `(LET* ((,list ,form)
	    ,@(destructuring-bindings lambda-list list))
       ,@forms)))

;;; Special Operators: LET, LET*

;;; Special Operator: PROGV

;;; Special Operator: SETQ

(cl:defmacro PSETQ (&rest forms)
  `(PSETF ,@forms))

;;; Special Operator: BLOCK

;;; Special Operator: CATCH

;;; Special Operator: GO

;;; Special Operator: RETURN-FROM

(cl:defmacro RETURN (&optional form)
  `(RETURN-FROM nil ,form))

;;; Special Operator: TAGBODY

;;; Special Operator: THROW

;;; Special Operator: UNWIND-PROTECT

;;; Constant Variable: NIL

(defun NOT (x)
  (if x nil 'T))

(DEFCONSTANT T 'T)

(defun EQ (x y)
  (if (eq x y) 'T nil))

(defun EQL (x y)
  (when (or (eq x y)
            (cond
	     ;; These are the most common.
	     ((or (symbolp x) (symbolp y) (consp x) (consp y))
	      nil)
             ((and (CHARACTERP x) (CHARACTERP y))
              (eq (CHAR-CODE x) (CHAR-CODE y)))
             ((and (floatp x) (floatp y))
              (equal x y))
             ((and (integerp x) (integerp y))
              (= x y))
             ((and (ratiop x) (ratiop y))
              (and (EQL (NUMERATOR x) (NUMERATOR y))
                   (EQL (DENOMINATOR x) (DENOMINATOR y))))
             ((and (COMPLEXP x) (COMPLEXP y))
              (and (EQL (REALPART x) (REALPART y))
                   (EQL (IMAGPART x) (IMAGPART y))))))
    'T))

(defun host-strings-equal-p (x y)
  (or (string= x y)
      ;; The host tells apart strings of bytes and of characters.
      (and (= (length x) (length y))
	   (not (eq (multibyte-string-p x) (multibyte-string-p y)))
	   (let ((i 0)
		 (n (length x)))
	     (while (and (< i n) (eq (aref x i) (aref y i)))
	       (setq i (1+ i)))
	     (= i n)))))

(defun host-strings-equalp-p (x y)
  (let ((i 0)
	(n (length x)))
    (and (= n (length y))
	 (progn
	   (while (and (< i n)
		       (or (eq (aref x i) (aref y i))
			   (eq (upcase-code (aref x i))
			       (upcase-code (aref y i)))))
	     (setq i (1+ i)))
	   (= i n)))))

(defun EQUAL (x y)
  ;; Loop over the cdrs, since long lists would exhaust the stack.
  (while (and (consp x) (consp y) (not (eq x y)) (EQUAL (car x) (car y)))
    (setq x (cdr x)
	  y (cdr y)))
  (or (EQL x y)
      (cond
	((or (consp x) (consp y))
	 nil)
	((and (stringp x) (stringp y))
	 (if (host-strings-equal-p x y) T nil))
	((and (STRINGP x) (STRINGP y))
	 (and (eq (LENGTH x) (LENGTH y))
	      (EVERY #'CHAR= x y)))
	((and (BIT-VECTOR-P x) (BIT-VECTOR-P y))
	 (and (eq (LENGTH x) (LENGTH y))
	      (EVERY #'EQL x y)))
	((and (PATHNAMEP x) (PATHNAMEP y))
	 ;; TODO: pathnames
	 (and (EQUAL (pathname-host x) (pathname-host y))
	      (EQUAL (pathname-device x) (pathname-device y))
	      (EQUAL (pathname-directory x) (pathname-directory y))
	      (EQUAL (pathname-name x) (pathname-name y))
	      (EQUAL (pathname-type x) (pathname-type y))
	      (EQUAL (pathname-version x) (pathname-version y))))
	(t
	 nil))))

(defun equalp-hash-tables (x y)
  (and (eq (HASH-TABLE-COUNT x) (HASH-TABLE-COUNT y))
       (eq (HASH-TABLE-TEST x) (HASH-TABLE-TEST y))
       (catch 'equalp
	 (MAPHASH (lambda (key value)
		    (MULTIPLE-VALUE-BIND (other found) (GETHASH key y)
		      (unless (and found (EQUALP value other))
			(throw 'equalp nil))))
		  x)
	 T)))

(defun EQUALP (x y)
  (cond
    ((EQL x y)
     T)
    ((and (CHARACTERP x) (CHARACTERP y))
     (CHAR-EQUAL x y))
    ((and (NUMBERP x) (NUMBERP y))
     (if (cl:= x y) T nil))
    ((consp x)
     (and (consp y)
	  (EQUALP (car x) (car y))
	  (EQUALP (cdr x) (cdr y))))
    ((and (stringp x) (stringp y))
     (if (host-strings-equalp-p x y) T nil))
    ((or (clos-instance-p x) (clos-instance-p y))
     nil)
    ((and (VECTORP x) (VECTORP y))
     (let ((length (LENGTH x))
	   (i 0))
       (when (eq length (LENGTH y))
	 (while (and (< i length)
		     (EQUALP (AREF x i) (AREF y i)))
	   (incf i))
	 (if (eq i length) T nil))))
    ((and (ARRAYP x) (ARRAYP y))
     (and (equal (ARRAY-DIMENSIONS x) (ARRAY-DIMENSIONS y))
	  (let ((size (ARRAY-TOTAL-SIZE x))
		(i 0))
	    (while (and (< i size)
			(EQUALP (ROW-MAJOR-AREF x i) (ROW-MAJOR-AREF y i)))
	      (incf i))
	    (if (eq i size) T nil))))
    ((and (HASH-TABLE-P x) (HASH-TABLE-P y))
     (equalp-hash-tables x y))
    ((and (structurep x) (structurep y))
     (and (eq (aref x 0) (aref y 0))
	  (let ((i 1))
	    (while (and (< i (length x))
			(EQUALP (aref x i) (aref y i)))
	      (incf i))
	    (if (eq i (length x)) T nil))))
    (t
     (EQUAL x y))))

(cl:defun IDENTITY (object)
  object)

(defun COMPLEMENT (fn)
  (apply-partially (lambda (fn &rest args)
		     (cl:values (if (APPLY fn args) nil 'T)))
		   fn))

(defun CONSTANTLY (value)
  (apply-partially (lambda (value &rest args) value) value))

;;; EVERY and SOME are in cl-sequences.el.

(defun NOTEVERY (predicate &rest sequences)
  (not (apply #'EVERY predicate sequences)))

(defun NOTANY (predicate &rest sequences)
  (not (apply #'SOME predicate sequences)))

(cl:defmacro AND (&rest forms)
  (cond
    ((null forms)
     T)
    ((null (rest forms))
     (first forms))
    (t
     `(IF ,(first forms) (AND ,@(rest forms))))))

(cl:defmacro COND (&rest clauses)
  (if (null clauses)
      nil
      (let ((clause (first clauses)))
	(case (length clause)
	  (0	(ERROR 'PROGRAM-ERROR))
	  (1	`(OR ,(first clause) (COND ,@(rest clauses))))
	  (t	`(IF ,(first clause)
		     (PROGN ,@(rest clause))
		     (COND ,@(rest clauses))))))))

;;; Special Operator: IF

(cl:defmacro OR (&rest forms)
  (cond
    ((null forms)		nil)
    ((null (rest forms))	(first forms))
    (t				(with-gensyms (x)
				  `(LET ((,x ,(first forms)))
				    (IF ,x ,x (OR ,@(rest forms))))))))

(cl:defmacro WHEN (condition &body body)
  `(IF ,condition (PROGN ,@body)))

(cl:defmacro UNLESS (condition &body body)
  `(IF ,condition nil (PROGN ,@body)))

(cl:defmacro CASE (form &rest clauses)
  (let ((val (gensym))
	(seen-otherwise nil))
    `(LET ((,val ,form))
       (COND
	 ,@(mapcar (destructuring-lambda ((key &rest forms))
		     (when seen-otherwise
		       (ERROR 'PROGRAM-ERROR))
		     (setq seen-otherwise
			   (memq key '(T OTHERWISE)))
		     (cond
		       (seen-otherwise
			`(T (PROGN ,@forms)))
		       ((null key)
			'(nil))
		       ((atom key)
			`((EQL ,val (QUOTE ,key))
			  (PROGN ,@forms)))
		       (t
			`((MEMBER ,val (QUOTE ,key))
			  (PROGN ,@forms)))))
		   clauses)))))

(cl:defmacro CCASE (place &rest clauses)
  (with-gensyms (block loop)
    `(BLOCK ,block
       (TAGBODY
	 ,loop
	 (RESTART-BIND ((STORE-VALUE (LAMBDA (object)
				       (SETF ,place object)
				       (GO ,loop))))
	   (RETURN-FROM ,block (ECASE ,place ,@clauses)))))))

(cl:defmacro ECASE (form &rest clauses)
  (with-gensyms (val)
    `(LET ((,val ,form))
       (CASE ,val
	 ,@(mapcar (destructuring-lambda ((&whole clause key &rest forms))
		     (if (memq key  '(T OTHERWISE))
			 `((,key) ,@forms)
			 clause))
		   clauses)
	 (T (type-error ,val (QUOTE (MEMBER ,@(mappend
					       (lambda (x)
						 (ensure-list (first x)))
					       clauses)))))))))

(cl:defmacro TYPECASE (form &rest clauses)
  (let ((val (gensym)))
    `(LET ((,val ,form))
       (COND
	 ,@(cl-maplist
	    (lambda (tail)
	      (cl-destructuring-bind (key &rest forms) (car tail)
		(when (and (eq key 'OTHERWISE) (cdr tail))
		  (ERROR 'PROGRAM-ERROR))
		`(,(if (memq key '(T OTHERWISE))
		       T
		       `(TYPEP ,val (QUOTE ,key)))
		  (PROGN ,@forms))))
	    clauses)))))

(cl:defmacro CTYPECASE (place &rest clauses)
  (with-gensyms (block loop)
    `(BLOCK ,block
       (TAGBODY
	 ,loop
	 (RESTART-BIND ((STORE-VALUE (LAMBDA (object)
				       (SETF ,place object)
				       (GO ,loop))))
	   (RETURN-FROM ,block (ETYPECASE ,place ,@clauses)))))))

(cl:defmacro ETYPECASE (form &rest clauses)
  (with-gensyms (val)
    `(LET ((,val ,form))
       (TYPECASE ,val
	 ,@clauses
	 ,@(unless (some (lambda (clause) (eq (first clause) T)) clauses)
	    `((T (type-error ,val
		             (QUOTE (OR ,@(mapcar #'first clauses)))))))))))

(defmacro* MULTIPLE-VALUE-BIND (vars form &body body)
  (case (length vars)
    (0	`(progn ,form ,@body))
    (1	`(let ((,(first vars) ,form)) ,@body))
    (t	(let ((n -1))
	  `(let* ((,(first vars) ,form)
		  ,@(mapcar (lambda (var) `(,var (nth ,(incf n) mvals)))
			    (rest vars)))
	     ,@body)))))

(cl:defmacro MULTIPLE-VALUE-BIND (vars form &body body)
  (unless body
    (setq body '(nil)))
  (case (length vars)
    (0	`(PROGN ,form ,@body))
    (1	`(LET ((,(first vars) ,form)) ,@body))
    (t	(with-gensyms (ignore)
	  `(MULTIPLE-VALUE-CALL
	    (LAMBDA (&OPTIONAL ,@vars &REST ,ignore) ,@body) ,form)))))

;;; MULTIPLE-VALUE-CALL is a special operator.

(defmacro* MULTIPLE-VALUE-LIST (form)
  (let ((val (gensym)))
    `(let ((,val ,form))
       (if (zerop nvals)
	   nil
	   (cons ,val mvals)))))

(cl:defmacro MULTIPLE-VALUE-LIST (form)
  `(MULTIPLE-VALUE-CALL (FUNCTION LIST) ,form))

;;; MULTIPLE-VALUE-PROG1 is a special operator.

(defmacro* MULTIPLE-VALUE-SETQ (vars form)
  (if (null vars)
      form
      (let ((n -1))
	`(setq ,(first vars) ,form
	       ,@(mappend (lambda (var) `(,var (nth ,(incf n) mvals)))
			  (rest vars))))))

(cl:defmacro MULTIPLE-VALUE-SETQ (vars form)
  (if (null vars)
      `(VALUES ,form)
      `(VALUES (SETF (VALUES ,@vars) ,form))))

(defun VALUES (&rest vals)
  (VALUES-LIST vals))

(defun VALUES-LIST (list)
  (setq nvals (length list))
  (setq mvals (copy-sequence (cdr list)))
  (car list))

(DEFCONSTANT MULTIPLE-VALUES-LIMIT 20)

(defmacro* NTH-VALUE (n form)
  (cond
    ((eq n 0)		`(cl:values ,form))
    ((integerp n)	`(progn ,form (cl:values (nth ,(1- n) mvals))))
    (t			`(progn ,form (cl:values (nth (1- ,n) mvals))))))

(cl:defmacro NTH-VALUE (n form)
  `(NTH ,n (MULTIPLE-VALUE-LIST ,form)))

(defun expand-prog (let bindings body)
  (MULTIPLE-VALUE-BIND (body decl) (parse-body body)
    `(BLOCK nil
       (,let ,bindings
	 (DECLARE ,@decl)
	 (TAGBODY ,@body)))))

(cl:defmacro PROG (bindings &body body)
  (expand-prog 'LET bindings body))

(cl:defmacro PROG* (bindings &body body)
  (expand-prog 'LET* bindings body))

(cl:defmacro PROG1 (form1 &rest forms)
  (with-gensyms (val)
    `(LET ((,val ,form1))
       ,@forms
       ,val)))

(cl:defmacro PROG2 (form1 form2 &rest forms)
  (with-gensyms (val)
    `(PROGN
       ,form1
       (LET ((,val ,form2))
	 ,@forms
	 ,val))))

;;; Special Operator: PROGN

(cl:defmacro DEFINE-MODIFY-MACRO (name lambda-list fn &optional documentation)
  (with-gensyms (place env)
    (let ((args nil)
	  (rest nil))
      (do-lambda-list ((var) kind lambda-list)
	(case kind
	  ((:required &OPTIONAL)	(push var args))
	  (&REST			(setq rest var))
	  (t				(ERROR 'PROGRAM-ERROR))))
      `(DEFMACRO ,name (,place ,@lambda-list &ENVIRONMENT ,env)
	 ,@(when documentation `(,documentation))
	 (expand-modify-macro ,place (QUOTE ,fn)
			      (LIST* ,@(nreverse args) ,rest) ,env)))))

(defun expand-modify-macro (place function args env)
  (MULTIPLE-VALUE-BIND (temps values variables setter getter)
      (GET-SETF-EXPANSION place env)
    `(LET* (,@(MAPCAR #'list temps values)
	    (,(first variables) (,function ,getter ,@args)))
       ,setter)))

(defmacro* DEFSETF (access-fn &rest args)
  (case (length args)
    (0 (ERROR "Syntax error"))
    (1 (short-form-defsetf access-fn (first args)))
    (t (apply #'long-form-defsetf access-fn args))))

(defun short-form-defsetf (access-fn update-fn)
  `(DEFINE-SETF-EXPANDER ,access-fn (&rest args)
     (let ((var (gensym))
	   (temps (map-to-gensyms args)))
       (cl:values temps
		  args
		  (list var)
		  (append '(,update-fn) temps (list var))
		  (list* ',access-fn temps)))))

(defun* long-form-defsetf (access-fn lambda-list variables &body body)
  (let ((args (remove-if (lambda (x) (memq x '(&optional &rest &key)))
			 lambda-list)))
    `(DEFINE-SETF-EXPANDER ,access-fn ,lambda-list
       (let* ((var (gensym))
	     (temps (map-to-gensyms ',args))
	     (,(first variables) var))
	 (cl:values temps
		    (list ,@args)
		    (list var)
		    (apply (lambda ,lambda-list ,@body) temps)
		    (cons ',access-fn temps))))))

(cl:defmacro DEFSETF (access-fn &rest args)
  (case (length args)
    (0	(ERROR "Syntax error"))
    (1	(cl-short-form-defsetf access-fn (first args)))
    (2	(cond
	  ((stringp (second args))
	   (cl-short-form-defsetf access-fn (first args) (second args)))
	  ((listp (second args))
	   (apply #'cl-long-form-defsetf access-fn args))
	  (t
	   (type-error (second args) '(OR STRING LIST)))))
    (t	(apply #'cl-long-form-defsetf access-fn args))))

(defun cl-short-form-defsetf (access-fn update-fn &optional doc)
  (with-gensyms (args var temps)
    `(DEFINE-SETF-EXPANDER ,access-fn (&REST ,args)
      (LET ((,var (GENSYM))
	    (,temps (map-to-gensyms ,args)))
	(VALUES ,temps
		,args
		(LIST ,var)
		(BACKQUOTE (,update-fn (COMMA-AT ,temps) (COMMA ,var)))
		(BACKQUOTE (,access-fn (COMMA-AT ,temps))))))))

(defun* cl-long-form-defsetf (access-fn lambda-list variables &body body)
  (let* ((env (memq '&ENVIRONMENT lambda-list))
	 (evar (if env (second env) (gensym)))
	 (lambda-list (if env
			  (append (cl-ldiff lambda-list env) (cddr env))
			  lambda-list)))
    (MULTIPLE-VALUE-BIND (body decls doc) (parse-body body t)
      (with-gensyms (args stores)
	`(DEFINE-SETF-EXPANDER ,access-fn (&REST ,args &ENVIRONMENT ,evar)
	   ,@(when doc `(,doc))
	   (expand-long-defsetf
	    (QUOTE ,access-fn) ,args ,(length variables)
	    (LAMBDA (,stores ,args)
	      (DESTRUCTURING-BIND ,variables ,stores
		(APPLY (LAMBDA ,lambda-list
			 (DECLARE ,@decls)
			 (BLOCK ,access-fn ,@body))
		       ,args)))))))))

(defun expand-long-defsetf (access-fn args count function)
  "The setf expansion of ACCESS-FN applied to ARGS.  FUNCTION makes the
storing form from COUNT store variables and the arguments."
  (let* ((stores (cl-loop repeat count collect (gensym)))
	 (values nil)
	 (temps nil)
	 ;; Keywords have to be recognizable.
	 (args (mapcar (lambda (arg)
			 (if (KEYWORDP arg)
			     arg
			     (push arg values)
			     (car (push (gensym) temps))))
		       args)))
    (cl:values (nreverse temps)
	       (nreverse values)
	       stores
	       (FUNCALL function stores args)
	       (cons access-fn args))))

(defmacro* DEFINE-SETF-EXPANDER (access-fn lambda-list &body body)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (setf (gethash ',access-fn *setf-expanders*)
           ,(make-macro-el-function access-fn lambda-list body))
     ',access-fn))

(cl:defmacro DEFINE-SETF-EXPANDER (access-fn lambda-list &body body)
  `(EVAL-WHEN (,(kw COMPILE-TOPLEVEL) ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
      (puthash (QUOTE ,access-fn) 
               ,(make-macro-function access-fn lambda-list body)
	       *setf-expanders*)
      (QUOTE ,access-fn)))

(DEFINE-SETF-EXPANDER VALUES (&rest places &environment env)
  (let ((temporaries nil)
	(values nil)
	(vars nil)
	(setters nil)
	(getters nil))
    (dolist (place places)
      (MULTIPLE-VALUE-BIND (temps vals variables setter getter)
	  (GET-SETF-EXPANSION place env)
	(setq temporaries (append temporaries temps))
	(setq values (append values vals))
	(push (if variables (first variables) (gensym)) vars)
	;; A place gets one value.  Its other store variables are set to nil.
	(push (if (rest variables)
		  `(LET ,(rest variables) ,setter)
		  setter)
	      setters)
	(push getter getters)))
    (setq vars (nreverse vars))
    (cl:values temporaries
	       values
	       vars
	       `(PROGN ,@(nreverse setters) (VALUES ,@vars))
	       `(VALUES ,@(nreverse getters)))))

(DEFINE-SETF-EXPANDER APPLY (function &rest args &environment env)
  (unless (and (memq (car-safe function) '(FUNCTION QUOTE))
	       (symbolp (second function)))
    (ERROR 'PROGRAM-ERROR))
  (let ((temps (map-to-gensyms args))
	(var (gensym)))
    (cl:values temps
	       args
	       (list var)
	       `(APPLY (FUNCTION (SETF ,(second function))) ,var ,@temps)
	       `(APPLY ,function ,@temps))))

(DEFSETF FDEFINITION (name) (fn)
  `(COND
    ((SYMBOLP ,name)
     (SETF (SYMBOL-FUNCTION ,name) ,fn))
    ((setf-name-p ,name)
     (set-setf-definition (SECOND ,name) ,fn))
    (T
     (not-function-name-error ,name))))

(DEFSETF MACRO-FUNCTION (name &optional env) (fn)
  `(IF (NULL ,env)
       (puthash ,name ,fn *macro-functions*)
       (set-local-macro ,name ,fn ,env)))

(DEFSETF COMPILER-MACRO-FUNCTION (name &optional env) (fn)
  `(puthash ,name ,fn *compiler-macro-functions*))

(DEFINE-SETF-EXPANDER THE (type form &environment env)
  (MULTIPLE-VALUE-BIND (temps values variables setter getter)
      (GET-SETF-EXPANSION form env)
    (with-gensyms (val)
      (cl:values temps
		 values
		 (list val)
		 `(LET ((,(first variables) (THE ,type ,val))) ,setter)
		 `(THE ,type ,getter)))))

(defun GET-SETF-EXPANSION (place &optional env)
  (cond
   ((consp place)
    (let* ((name (car place))
	   (fn (gethash name *setf-expanders*)))
      (if fn
	  (FUNCALL fn place env)
	  (MULTIPLE-VALUE-BIND (place expandedp) (MACROEXPAND place env)
	    (if expandedp
		(GET-SETF-EXPANSION place env)
		(let ((temps (map-to-gensyms (rest place)))
		      (var (gensym)))
		  (cl:values temps
			     (rest place)
			     (list var)
			     `(FUNCALL (FUNCTION (SETF ,name)) ,var ,@temps)
			     `(,name ,@temps))))))))
   ((symbolp place)
    (if (eq (nth-value 0 (variable-information place env)) :symbol-macro)
	(GET-SETF-EXPANSION (MACROEXPAND place env) env)
	(let ((var (gensym)))
	  (cl:values nil nil (list var) `(SETQ ,place ,var) place))))
   (t
    (type-error place '(OR CONS SYMBOL)))))

(defmacro* SETF (place value &rest more &environment env)
  (MULTIPLE-VALUE-BIND (temps values variables setter getter)
      (GET-SETF-EXPANSION place env)
    `(let* (,@(MAPCAR #'list temps values)
	    (,(first variables) ,value))
       ,setter
       ,@(when more
	   `((SETF ,@more))))))

(defun standard-accessor-p (name)
  (and name
       (symbolp name)
       (eq (SYMBOL-PACKAGE name) *emacs-cl-package*)
       (gethash name *setf-expanders*)))

(cl:defmacro SETF (&rest forms &environment env)
  (when (oddp (length forms))
    (ERROR 'PROGRAM-ERROR))
  (when (not (null forms))
    (let ((place (first forms))
	  (value (second forms))
	  (more (cddr forms)))
      (MULTIPLE-VALUE-BIND (temps values variables setter getter)
	  (GET-SETF-EXPANSION place env)
	(let ((form `(LET* ,(MAPCAR #'list temps values)
		       (MULTIPLE-VALUE-BIND ,variables ,value
			 ,setter
			 ;; Not all of the standard setters return the new value.
			 ,@(when (standard-accessor-p (car-safe place))
			     `((VALUES ,@variables)))))))
	  (if more
	      `(PROGN ,form (SETF ,@more))
	      form))))))

(cl:defmacro PSETF (&rest forms &environment env)
  (when (oddp (length forms))
    (ERROR 'PROGRAM-ERROR))
  (when forms
    (let ((scopes nil)
	  (body '(nil)))
      (while forms
	(MULTIPLE-VALUE-BIND (temps values variables setter getter)
	    (GET-SETF-EXPANSION (pop forms) env)
	  (push (list (MAPCAR #'list temps values) variables (pop forms) setter)
		scopes)))
      (dolist (scope scopes)
	(push (fourth scope) body))
      ;; All subforms and values come before the first assignment.
      (dolist (scope scopes)
	(cl-destructuring-bind (bindings variables value setter) scope
	  (setq body `((LET* ,bindings
			 (MULTIPLE-VALUE-BIND ,variables ,value ,@body))))))
      (first body))))

(defun expand-shift (places env function)
  "Bind the subforms of PLACES, and then read the places.  FUNCTION maps the
store variables of each place, the getters and the setters to the body."
  (let ((bindings nil)
	(variables nil)
	(getters nil)
	(setters nil))
    (dolist (place places)
      (MULTIPLE-VALUE-BIND (temps values stores setter getter)
	  (GET-SETF-EXPANSION place env)
	(setq bindings (append bindings (MAPCAR #'list temps values)))
	(push stores variables)
	(push getter getters)
	(push setter setters)))
    `(LET* ,bindings
       ,(funcall function (nreverse variables) (nreverse getters)
		 (nreverse setters)))))

(defun expand-stores (variables forms body)
  "Bind each list of VARIABLES to the values of the form in FORMS."
  (if (null variables)
      `(PROGN ,@body)
      `(MULTIPLE-VALUE-BIND ,(first variables) ,(first forms)
	 ,(expand-stores (rest variables) (rest forms) body))))

(cl:defmacro SHIFTF (place x &rest more &environment env)
  (let* ((places (cons place (cons x more)))
	 (new (car (last places))))
    (expand-shift
     (butlast places) env
     (lambda (variables getters setters)
       `(MULTIPLE-VALUE-PROG1 ,(first getters)
	  ,(expand-stores variables (append (rest getters) (list new))
			  setters))))))

(cl:defmacro ROTATEF (&rest places &environment env)
  (if (or (null places) (null (rest places)))
      `(PROGN ,@places nil)
      (expand-shift
       places env
       (lambda (variables getters setters)
	 (expand-stores variables (append (rest getters) (list (first getters)))
			(append setters '(nil)))))))
    
;;; CONTROL-ERROR, PROGRAM-ERROR, and UNDEFINED-FUNCTION are defined
;;; in cl-conditions.el.
