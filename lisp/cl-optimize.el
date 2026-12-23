;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; This file improves the Emacs Lisp code that cl-compile.el generates.
;;;
;;; The compiler names lexical variables, local functions and temporaries by
;;; registers, each of which is bound in one place. So one look at a function
;;; tells which values a register can have, and where a local function is
;;; called. OPTIMIZE-CODE uses that to
;;;
;;; * leave out type tests whose outcome is known;
;;; * put the code of a local function that is called in one place there;
;;; * do without registers that only name a constant or another register; and
;;; * leave out assignments of NVALS and MVALS where they already say that
;;;   there is one value.
;;;
;;; The last relies on a convention. Whoever uses the number of values that a
;;; function returns sets NVALS to 1 before the call, since functions of the
;;; host don't. So a function only has to do so if it called something that
;;; may have left another number, or if it uses the number itself.

(IN-PACKAGE "EMACS-CL")

(defvar *register-types* nil
  "A table of the declared types of registers.")

(defun register-p (code)
  (and (symbolp code) code (get code 'register)))

(defun make-code-register (name)
  (let ((register (make-symbol name)))
    (put register 'register t)
    register))

;;; What is known of a register

(define-storage-layout register-info
  (codes				;what it's bound or set to
   type
   references				;how often it's mentioned
   calls				;the forms that call it
   inlined				;the function, if it goes there
   replacement))			;a list of what to use instead

(defvar *register-infos* nil
  "A table of what the code being optimized does with its registers.")

(defun register-info (register)
  (or (gethash register *register-infos*)
      (puthash register (vector 'register-info nil nil 0 nil nil nil)
	       *register-infos*)))

(defconst +unknown-code+ '(unknown))

(defun note-value (register code)
  (when (register-p register)
    (push code (register-info-codes (register-info register)))))

(defun collect-codes (codes)
  (while (consp codes)
    (collect-code (pop codes))))

(defun collect-code (code)
  "Record what CODE does with registers."
  (cond
    ((symbolp code)
     (when (register-p code)
       (cl-incf (register-info-references (register-info code)))))
    ((atom code))
    (t
     (pcase (car code)
       ('quote)
       ('function
	(when (eq (car-safe (cadr code)) 'lambda)
	  (dolist (parameter (cadr (cadr code)))
	    (note-value parameter +unknown-code+))
	  (collect-codes (cddr (cadr code)))))
       ((or 'let 'let*)
	(dolist (binding (cadr code))
	  (cond
	    ((consp binding)
	     (note-value (car binding) (cadr binding))
	     (collect-code (cadr binding)))
	    (t
	     (note-value binding nil))))
	(collect-codes (cddr code)))
       ('setq
	(cl-loop for (variable value) on (cdr code) by #'cddr
		 do (note-value variable value)
		    (collect-code value)))
       ('cond
	(mapc #'collect-codes (cdr code)))
       ('condition-case
	(note-value (cadr code) +unknown-code+)
	(collect-code (caddr code))
	(dolist (handler (cdddr code))
	  (collect-codes (cdr handler))))
       ('funcall
	(when (register-p (cadr code))
	  (push code (register-info-calls (register-info (cadr code)))))
	(collect-codes (cdr code)))
       (_
	(collect-codes (cdr code)))))))

;;; Types
;;;
;;; Generated code tests if values are of the types that are usual, and has
;;; something slow in case they aren't. A register whose values all come from
;;; the usual branches can't have others.
;;;
;;; NAT, INT, FLOAT and NUM are the types of natural numbers, integers, floats
;;; and all numbers of the host. VEC is SIMPLE-VECTOR. T is any type, and NIL
;;; is that of code that doesn't return.

(defun join-types (type1 type2)
  (cond
    ((or (eq type1 type2) (null type2))	type1)
    ((null type1)			type2)
    ((or (memq type1 '(t vec)) (memq type2 '(t vec))) t)
    ((or (memq type1 '(float num)) (memq type2 '(float num))) 'num)
    (t					'int)))

(defun number-type-p (type)
  (memq type '(nat int float num)))

(defun arithmetic-type (types naturalp)
  "The type of a sum of numbers of TYPES. If they are natural numbers it is one
too, if NATURALP."
  (cond
    ((memq nil types)						nil)
    ((and naturalp (every (lambda (type) (eq type 'nat)) types)) 'nat)
    ((every (lambda (type) (memq type '(nat int))) types)	'int)
    ((memq 'float types)					'float)
    (t								'num)))

(defun last-type (codes)
  (if codes (code-type (car (last codes))) t))

(defun join-code-types (codes)
  (let ((type nil))
    (dolist (code codes type)
      (setq type (join-types type (code-type code))))))

(defun code-type (code)
  "The type of what CODE evaluates to."
  (cond
    ((integerp code)
     (if (< code 0) 'int 'nat))
    ((floatp code)
     'float)
    ((symbolp code)
     (if (register-p code) (register-info-type (register-info code)) t))
    ((atom code)
     t)
    (t
     (pcase (car code)
       ((or '+ '*) (arithmetic-type (mapcar #'code-type (cdr code)) t))
       ('- (arithmetic-type (mapcar #'code-type (cdr code)) nil))
       ('1+ (arithmetic-type (list (code-type (cadr code))) t))
       ('1- (arithmetic-type (list (code-type (cadr code))) nil))
       ('mod (let ((types (mapcar #'code-type (cdr code))))
	       (if (eq (cadr types) 'nat)
		   (if (memq (car types) '(nat int)) 'nat 'num)
		 (arithmetic-type types nil))))
       ('% (arithmetic-type (mapcar #'code-type (cdr code)) t))
       ('logand (if (cl-some (lambda (code) (eq (code-type code) 'nat))
			     (cdr code))
		    'nat
		  'int))
       ((or 'logior 'logxor 'ash)
	(if (every (lambda (code) (eq (code-type code) 'nat))
		   (if (eq (car code) 'ash) (list (cadr code)) (cdr code)))
	    'nat
	  'int))
       ((or 'lognot 'floor 'truncate) 'int)
       ('abs (let ((type (code-type (cadr code))))
	       (cond ((memq type '(nat int)) 'nat)
		     ((number-type-p type) type)
		     (t 'num))))
       ((or 'length 'LENGTH 'logcount) 'nat)
       ('vector (if (equal (cadr code) ''SIMPLE-VECTOR) 'vec t))
       ('MAKE-ARRAY
	(if (and (memq (code-type (cadr code)) '(nat int))
		 (cl-loop for (key) on (cddr code) by #'cddr
			  always (and (eq (car-safe key) 'quote)
				      (member (symbol-name (cadr key))
					      '("INITIAL-ELEMENT"
						"INITIAL-CONTENTS")))))
	    'vec
	  t))
       ('if (if (assumed-true-p (cadr code))
		(code-type (caddr code))
	      (join-types (code-type (caddr code))
			  (last-type (cdddr code)))))
       ('cond (let ((type nil))
		(dolist (clause (cdr code) type)
		  (setq type (join-types type (last-type clause))))))
       ((or 'and 'or) (if (cdr code) (join-code-types (cdr code)) t))
       ((or 'progn 'let 'let*)
	(last-type (if (eq (car code) 'progn) (cdr code) (cddr code))))
       ('setq (last-type code))
       ('prog1 (code-type (cadr code)))
       ((or 'throw 'signal 'ERROR 'type-error) nil)
       (_ t)))))

(defun assumed-true-p (test)
  "Whether TEST is true if registers have the types found so far."
  (pcase test
    (`(and . ,tests) (cl-every #'assumed-true-p tests))
    (`(,(or 'numberp 'integerp 'vectorp) ,x)
     (or (constant-true-p (known-test test))
	 (and (register-p x) (null (code-type x)))))
    (`(,(or '<= 'not 'eq) . ,_)
     (constant-true-p (known-test test)))
    (_ (constant-true-p test))))

(defun infer-types ()
  "Find the types of all registers."
  (maphash (lambda (register info)
	     (setf (register-info-type info)
		   (gethash register *register-types*)))
	   *register-infos*)
  ;; Start with too narrow types, and widen them until they fit.
  (let ((changed t))
    (while changed
      (setq changed nil)
      (maphash (lambda (register info)
		 (unless (gethash register *register-types*)
		   (let* ((type (register-info-type info))
			  (codes (register-info-codes info)))
		     (while (and codes (not (eq type t)))
		       (setq type (join-types type (code-type (pop codes)))))
		     (unless (eq type (register-info-type info))
		       (setf (register-info-type info) type)
		       (setq changed t)))))
	       *register-infos*))))

(defun declared-register-type (type env)
  "The type here for one that a program declares, or nil."
  (pcase (condition-case nil
	     (cl:values (expand-type type env))
	   (error nil))
    ((or 'FIXNUM 'BIGNUM 'INTEGER 'SIGNED-BYTE) 'int)
    ((or 'UNSIGNED-BYTE 'BIT) 'nat)
    ((or 'FLOAT 'SHORT-FLOAT 'SINGLE-FLOAT 'DOUBLE-FLOAT 'LONG-FLOAT) 'float)
    ('SIMPLE-VECTOR 'vec)
    (`(INTEGER . ,bounds)
     (let ((low (if (consp (car bounds)) (caar bounds) (car bounds))))
       (if (and (integerp low) (>= low 0)) 'nat 'int)))
    (`(,(or 'FLOAT 'SHORT-FLOAT 'SINGLE-FLOAT 'DOUBLE-FLOAT 'LONG-FLOAT) . ,_)
     'float)))

;;; Values

(defvar *quiet-functions*
  (let ((table (make-hash-table :test 'eq)))
    (dolist (name '(+ - * / 1+ 1- < > <= >= = /= mod % abs floor truncate
		    logand logior logxor lognot ash logcount
		    eq null not consp atom listp symbolp numberp integerp floatp
		    stringp vectorp fixnump byte-code-function-p subrp
		    hash-table-p functionp boundp
		    car cdr car-safe cdr-safe cadr cddr cdar caar nth nthcdr
		    cons list append nconc nreverse reverse last memq assq length
		    setcar setcdr vector make-vector make-symbol
		    aref aset symbol-value set
		    binary+ binary- binary* binary= binary< binary<= not-equal
		    AREF ASET SVREF SET-SVREF CHAR SCHAR CHAR-CODE CODE-CHAR
		    CHAR= EQL EQ LENGTH ENDP MIN MAX ABS MAKE-ARRAY VECTOR
		    LOGAND LOGIOR LOGXOR ASH MOD REM EVENP ODDP ZEROP PLUSP MINUSP
		    LIST CONS CAR CDR structure-ref structure-set
		    ERROR type-error signal throw
		    check-keyword-arguments find-keyword-argument
		    symbol-function callable-function FDEFINITION)
		  table)
      (puthash name t table)))
  "Functions that leave NVALS and MVALS alone.")

(defun quiet-function-p (name)
  (gethash name *quiet-functions*))

;; The compiler puts this where a single value should be reported, and
(defconst +one-value+ '(report-one-value))
;; this before code whose number of values is used here.
(defconst +expect-one-value+ '(expect-one-value))

(defun loud-code-p (code)
  "Whether CODE may leave another number of values than one, if it is executed
only in part or more than once."
  (cond
    ((atom code) nil)
    (t
     (pcase (car code)
       ((or 'quote 'function 'report-one-value 'expect-one-value 'keep-values)
	nil)
       ((or 'let 'let*)
	(or (cl-some (lambda (binding) (and (consp binding)
					    (loud-code-p (cadr binding))))
		     (cadr code))
	    (cl-some #'loud-code-p (cddr code))))
       ('cond (cl-some (lambda (clause) (cl-some #'loud-code-p clause))
		       (cdr code)))
       ('setq
	(or (memq 'nvals code) (memq 'mvals code)
	    (cl-some #'loud-code-p (cdr code))))
       ((or 'progn 'prog1 'prog2 'if 'and 'or 'while 'catch 'unwind-protect)
	(cl-some #'loud-code-p (cdr code)))
       ('funcall t)
       (name
	(or (not (quiet-function-p name))
	    (cl-some #'loud-code-p (cdr code))))))))

(defvar *loud* nil
  "Whether NVALS may be other than 1 before the code being optimized.
It is `entry' if nothing has changed NVALS since the function was called.")

(defun join-loud (loud1 loud2)
  (if (or (eq loud1 t) (eq loud2 t)) t (or loud1 loud2)))

;;; Rewriting

(defun call-bindings (function arguments)
  "The bindings of the parameters of FUNCTION when it's called with ARGUMENTS,
or T if that isn't simple."
  (let ((parameters (cadr (cadr function)))
	(bindings nil))
    (catch 'bindings
      (while parameters
	(cond
	  ((eq (car parameters) '&optional)
	   (throw 'bindings t))
	  ((eq (car parameters) '&rest)
	   (push `(,(cadr parameters) ,(if arguments `(list ,@arguments) nil))
		 bindings)
	   (setq parameters nil arguments nil))
	  ((null arguments)
	   (throw 'bindings t))
	  (t
	   (push (list (pop parameters) (pop arguments)) bindings))))
      (if arguments t (nreverse bindings)))))

(defun choose-inlined-functions ()
  (maphash (lambda (_register info)
	     (let* ((codes (remq nil (register-info-codes info)))
		    (function (car codes))
		    (call (car (register-info-calls info)))
		    (bindings t))
	       (when (and codes (null (cdr codes))
			  (eq (car-safe function) 'function)
			  (eq (car-safe (cadr function)) 'lambda)
			  (or (eq (register-info-references info) 0)
			      (and (eq (register-info-references info) 1)
				   call
				   (not (eq (car-safe (caddr (cadr function)))
					    'interactive))
				   (listp (setq bindings
						(call-bindings function
							       (cddr call))))
				   (not (code-contains-p call function)))))
		 (setf (register-info-inlined info) function)
		 (when (listp bindings)
		   (dolist (binding bindings)
		     (let ((parameter (register-info (car binding))))
		       (setf (register-info-codes parameter)
			     (cons (cadr binding)
				   (remq +unknown-code+
					 (register-info-codes parameter))))))))))
	   *register-infos*))

(defun replace-register (register code)
  "Use CODE instead of REGISTER, which is bound to it, if that's the same."
  (let ((info (and (register-p register) (register-info register)))
	(type (gethash register *register-types*)))
    (when (and info (null (cdr (register-info-codes info)))
	       (cond
		 ((register-p code)
		  (let ((other (register-info code)))
		    (when (and (null (cdr (register-info-codes other)))
			       (or (null type)
				   (eq type (register-info-type other))))
		      (cl-incf (register-info-references other)
			       (register-info-references info))
		      t)))
		 ((atom code)
		  (or (memq code '(nil t)) (integerp code)))
		 ((eq (car code) 'quote)
		  (symbolp (cadr code)))))
      (setf (register-info-replacement info) (list code)))))

(defun code-contains-p (part code)
  (or (eq part code)
      (and (consp code)
	   (cl-loop for tail = code then (cdr tail)
		    while (consp tail)
		    thereis (code-contains-p part (car tail))))))

(defun inlined-function (register)
  (and (register-p register)
       (register-info-inlined (register-info register))))

(defun effect-free-p (code)
  (or (atom code) (memq (car code) '(quote function))))

(defun constant-true-p (code)
  (or (eq code t) (numberp code) (stringp code)
      (and (eq (car-safe code) 'quote) (cadr code))))

(defun optimize-body (codes)
  "Optimize CODES, of which only the last one's value matters."
  (let ((result nil))
    (while codes
      (let ((code (optimize-code-1 (pop codes))))
	(cond
	  ((eq (car-safe code) 'progn)
	   (let ((forms (cdr code)))
	     (while forms
	       (when (or (not (effect-free-p (car forms)))
			 (and (null codes) (null (cdr forms))))
		 (push (car forms) result))
	       (pop forms))))
	  ((or (null codes) (not (effect-free-p code)))
	   (push code result)))))
    (nreverse result)))

(defun make-progn (codes)
  (if (cdr codes) `(progn ,@codes) (car codes)))

(defun optimize-codes (codes)
  (mapcar #'optimize-code-1 codes))

(defmacro in-branches (&rest branches)
  "Evaluate BRANCHES, which optimize code of which only one is executed."
  (let ((before (make-symbol "before"))
	(after (make-symbol "after")))
    `(let ((,before *loud*)
	   (,after nil))
       (prog1 (list ,@(mapcar (lambda (branch)
				`(prog2 (setq *loud* ,before)
				     ,branch
				   (setq ,after (join-loud ,after *loud*))))
			      branches))
	 (setq *loud* ,after)))))

(defun known-test (code)
  "Replace CODE by t if the types of registers say that it's true."
  (let ((type (let ((x (car-safe (cdr-safe code))))
		(and (atom x) (code-type x)))))
    (pcase code
      ((and `(numberp ,x) (guard (and (atom x) (number-type-p type)))) t)
      ((and `(integerp ,x) (guard (and (atom x) (memq type '(nat int))))) t)
      ((and `(floatp ,x) (guard (and (atom x) (eq type 'float)))) t)
      ((and `(vectorp ,x) (guard (and (atom x) (eq type 'vec)))) t)
      ((and `(not (eq ,(and x (pred numberp)) 0)) (guard (/= x 0))) t)
      ((and `(<= 0 ,x) (guard (and (atom x) (eq (code-type x) 'nat)))) t)
      ((and `(eq (aref ,x 0) 'SIMPLE-VECTOR)
	    (guard (and (atom x) (eq (code-type x) 'vec))))
       t)
      (_ code))))

(defun make-let (bindings body)
  "A LET* form, or less if possible."
  (cond
    ((null bindings)
     (make-progn body))
    ;; (let* ((a x) (b y)) (f a b)) => (f x y)
    ((and (null (cdr body))
	  (consp (car body))
	  (or (quiet-function-p (caar body)) (eq (caar body) 'setq))
	  (let ((arguments (if (eq (caar body) 'setq)
			       (and (null (cdddr (car body)))
				    (cddr (car body)))
			     (cdar body)))
		(rest bindings))
	    (while (and arguments
			(or (and rest (consp (car rest))
				 (register-p (car arguments))
				 (eq (car arguments) (caar rest))
				 (not (code-contains-p (car arguments)
						       (cdr rest)))
				 (progn (pop rest) t))
			    (numberp (car arguments))))
	      (pop arguments))
	    (and (null rest) (null arguments))))
     (let ((form (car body)))
       `(,(car form)
	 ,@(mapcar (lambda (argument)
		     (let ((binding (assq argument bindings)))
		       (if (and binding (not (numberp argument)))
			   (cadr binding)
			 argument)))
		   (cdr form)))))
    ;; (let* ((a x)) (setq b a) ...) => (progn (setq b x) ...)
    ((and (null (cdr bindings)) (consp (car bindings))
	  (register-p (caar bindings))
	  (eq (register-info-references (register-info (caar bindings))) 1)
	  (eq (car-safe (car body)) 'setq)
	  (null (cdddr (car body)))
	  (eq (caddr (car body)) (caar bindings)))
     `(progn (setq ,(cadr (car body)) ,(cadar bindings)) ,@(cdr body)))
    ;; (let* ((a x)) (or a ...)) => (or x ...)
    ((let ((binding (car (last bindings))))
       (and (null (cdr body))
	    (memq (car-safe (car body)) '(or and if))
	    (register-p (car-safe binding))
	    (eq (register-info-references (register-info (car binding))) 1)
	    (eq (cadr (car body)) (car binding))))
     (make-let (butlast bindings)
	       `((,(caar body) ,(cadar (last bindings)) ,@(cddar body)))))
    ((and (null (cdr body)) (eq (car-safe (car body)) 'let*))
     `(let* (,@bindings ,@(cadar body)) ,@(cddar body)))
    (t
     `(let* ,bindings ,@body))))

(defun optimize-test (code)
  "Optimize CODE, of which only matters whether it's true."
  (simplify-test (optimize-code-1 code)))

(defun simplify-test (code)
  (pcase code
    (`(if ,test nil ,(pred constant-true-p))
     `(not ,(simplify-test test)))
    ((or `(if ,test ,(pred constant-true-p) nil)
	 `(if ,test ,(pred constant-true-p)))
     (simplify-test test))
    (`(,(and operator (or 'or 'and 'not)) . ,codes)
     `(,operator ,@(mapcar #'simplify-test codes)))
    (_ code)))

(defun optimize-bindings (bindings)
  (let ((result nil))
    (dolist (binding bindings (nreverse result))
      (let ((variable (if (consp binding) (car binding) binding)))
	(unless (inlined-function variable)
	  (let ((value (optimize-code-1 (car (cdr-safe binding)))))
	    (unless (replace-register variable value)
	      (push (if value (list variable value) variable) result))))))))

(defun optimize-code-1 (code)
  (cond
    ((atom code)
     (let ((replacement (and (register-p code)
			     (register-info-replacement (register-info code)))))
       (if replacement (car replacement) code)))
    (t
     (pcase (car code)
       ('quote
	code)
       ('function
	(if (eq (car-safe (cadr code)) 'lambda)
	    (let ((*loud* 'entry)
		  (parameters (cadr (cadr code)))
		  (body (cddr (cadr code)))
		  (header nil))
	      (while (and (cdr body)
			  (or (stringp (car body))
			      (eq (car-safe (car body)) 'interactive)))
		(push (pop body) header))
	      `(function (lambda ,parameters
			   ,@(nreverse header)
			   ,@(optimize-body body))))
	  code))
       ('progn
	(make-progn (optimize-body (cdr code))))
       ('prog1
	(let ((first (optimize-code-1 (cadr code)))
	      (rest (cl-remove-if #'effect-free-p (optimize-codes (cddr code)))))
	  (if rest `(prog1 ,first ,@rest) first)))
       ('if
	(let ((test (optimize-test (cadr code)))
	      (then (caddr code))
	      (else (cdddr code)))
	  (cond
	    ((constant-true-p test)
	     (optimize-code-1 then))
	    ((null test)
	     (make-progn (optimize-body else)))
	    (t
	     (cl-destructuring-bind (then else)
		 (in-branches (optimize-code-1 then) (optimize-body else))
	       `(if ,test ,then ,@(if (equal else '(nil)) nil else)))))))
       ('cond
	(optimize-cond (cdr code)))
       ('and
	(optimize-and (cdr code)))
       ('or
	(let ((result nil)
	      (codes (cdr code))
	      (after nil))
	  (while codes
	    (let ((code (optimize-code-1 (pop codes))))
	      (when (or code (null codes))
		(push code result))
	      (setq after (join-loud after *loud*))
	      (when (constant-true-p code)
		(setq codes nil))))
	  (setq *loud* after)
	  (if (cdr result) `(or ,@(nreverse result)) (car result))))
       ('while
	(when (cl-some #'loud-code-p (cdr code))
	  (setq *loud* t))
	(let* ((loud *loud*)
	       (test (optimize-test (cadr code)))
	       (after *loud*)
	       (body (optimize-body (cddr code))))
	  (setq *loud* (join-loud after loud))
	  `(while ,test ,@body)))
       ('let*
	(let ((bindings (optimize-bindings (cadr code))))
	  (make-let bindings (optimize-body (cddr code)))))
       ('let
	(let ((bindings (optimize-bindings (cadr code)))
	      (body nil))
	  (setq body (optimize-body (cddr code)))
	  ;; No other value refers to a register.
	  (if (every (lambda (binding)
		       (register-p (if (consp binding) (car binding) binding)))
		     bindings)
	      (make-let bindings body)
	    `(let ,bindings ,@body))))
       ('setq
	(cond
	  ((and (null (cdddr code)) (inlined-function (cadr code)))
	   nil)
	  (t
	   (let ((result nil))
	     (cl-loop for (variable value) on (cdr code) by #'cddr
		      unless (inlined-function variable)
		      do (push variable result)
			 (push (optimize-code-1 value) result)
			 (when (memq variable '(nvals mvals))
			   (setq *loud* t)))
	     `(setq ,@(nreverse result))))))
       ('report-one-value
	(when (eq *loud* t)
	  (setq *loud* nil)
	  '(setq nvals 1 mvals nil)))
       ('expect-one-value
	(when *loud*
	  (setq *loud* nil)
	  '(setq nvals 1 mvals nil)))
       ('catch
	(let ((loud (cl-some #'loud-code-p (cddr code)))
	      (tag (optimize-code-1 (cadr code)))
	      (body (optimize-body (cddr code))))
	  (when loud
	    (setq *loud* t))
	  `(catch ,tag ,@body)))
       ('unwind-protect
	(let ((form (optimize-code-1 (cadr code))))
	  `(unwind-protect ,form ,@(optimize-body (cddr code)))))
       ('keep-values
	(if (not (cl-some #'loud-code-p (cdr code)))
	    (make-progn (optimize-body (cdr code)))
	  (let ((loud *loud*)
		(old-nvals (make-symbol "nvals"))
		(old-mvals (make-symbol "mvals")))
	    (setq *loud* t)
	    (prog1 `(let ((,old-nvals nvals) (,old-mvals mvals))
		      ,@(optimize-body (cdr code))
		      (setq nvals ,old-nvals mvals ,old-mvals))
	      (setq *loud* loud)))))
       ('condition-case
	(setq *loud* t)
	(prog1 `(condition-case ,(cadr code) ,(optimize-code-1 (caddr code))
		  ,@(mapcar (lambda (handler)
			      (setq *loud* t)
			      (cons (car handler) (optimize-body (cdr handler))))
			    (cdddr code)))
	  (setq *loud* t)))
       ('throw
	(let ((tag (optimize-code-1 (cadr code))))
	  ;; NVALS may have changed since this function was called.
	  (setq *loud* t)
	  `(throw ,tag ,(optimize-code-1 (caddr code)))))
       ('funcall
	(let ((function (inlined-function (cadr code))))
	  (cond
	    (function
	     (let ((body (cddr (cadr function)))
		   (bindings (optimize-bindings
			      (call-bindings function (cddr code)))))
	       (when (and (stringp (car body)) (cdr body))
		 (pop body))
	       (make-let bindings (optimize-body body))))
	    (t
	     (prog1 `(funcall ,@(optimize-codes (cdr code)))
	       (setq *loud* t))))))
       (_
	(let ((new (cons (car code) (optimize-codes (cdr code)))))
	  (unless (quiet-function-p (car code))
	    (setq *loud* t))
	  (known-test new)))))))

(defun optimize-and (codes)
  (let ((result nil)
	(after nil))
    (while codes
      (let ((code (optimize-code-1 (pop codes))))
	(unless (and codes (constant-true-p code))
	  (push code result))
	(setq after (join-loud after *loud*))
	(when (null code)
	  (setq codes nil))))
    (setq *loud* after)
    (when (and (eq (car result) t)
	       (memq (car-safe (cadr result))
		     '(numberp integerp floatp vectorp eq <=)))
      (pop result))
    (if (cdr result) `(and ,@(nreverse result)) (car result))))

(defun optimize-cond (clauses)
  (let ((result nil)
	(after nil))
    (while clauses
      (let* ((clause (pop clauses))
	     (test (if (cdr clause)
		       (optimize-test (car clause))
		     (optimize-code-1 (car clause))))
	     (loud *loud*))
	(cond
	  (test
	   (push (cons test (optimize-body (cdr clause))) result)
	   (setq after (join-loud after *loud*)
		 *loud* loud)
	   (when (constant-true-p test)
	     (setq clauses nil))))))
    (setq *loud* (join-loud after *loud*))
    (cond
      ((null result)
       nil)
      ((and (null (cdr result)) (constant-true-p (caar result)))
       (make-progn (or (cdar result) (list (caar result)))))
      (t
       `(cond ,@(nreverse result))))))

(defun optimize-code (code)
  "Improve CODE, which must be all code that refers to its registers."
  (let ((code (let ((macroexp-inhibit-compiler-macros t))
		(macroexpand-all code)))
	(*register-infos* (make-hash-table :test 'eq))
	(*register-types* (or *register-types* (make-hash-table :test 'eq)))
	(*loud* t))
    (collect-code code)
    (choose-inlined-functions)
    (infer-types)
    (optimize-code-1 code)))
