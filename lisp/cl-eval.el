;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements EVAL and environment objects.

;;; Possible future implementation:
;;; (defun EVAL (form)
;;;   (funcall (cl:values (COMPILE nil `(LAMBDA () ,form)))))

(IN-PACKAGE "EMACS-CL")

(defvar *special-operator-evaluators* (make-hash-table))

(defmacro* define-special-operator (name (&rest args) env &body body)
  `(progn
     (unless (fboundp ',name)
       (fset ',name nil))
     (setf (gethash ',name *special-operator-evaluators*)
           (function* (lambda (,env ,@args) ,@body)))))

(defun eval-body (forms env)
  (let ((lastval nil))
    (cl:values nil)
    (dolist (form forms lastval)
      (setq lastval (eval-with-env form env)))))

;;; Definitions for all special operators follows.

(define-special-operator BLOCK (tag &rest forms) env
  (let* ((catch-tag (gensym))
	 (new-env (augment-environment env :block (cons tag catch-tag))))
    (catch catch-tag
      (eval-body forms new-env))))

(define-special-operator CATCH (tag &rest forms) env
  (catch (eval-with-env tag env)
    (eval-body forms env)))

(define-special-operator EVAL-WHEN (situations &body body) env
  (when (or (memq (kw EXECUTE) situations) (memq 'EVAL situations))
    (eval-body body env)))

(define-special-operator FLET (fns &rest forms) env
  (let ((new-env (augment-environment env :function (mapcar #'first fns))))
    (dolist (fn fns)
      (set-lexical-function
       (first fn) new-env
       (MULTIPLE-VALUE-BIND (body decls doc) (parse-body (cddr fn) t)
	 (enclose `(LAMBDA ,(second fn)
		     ,@(when decls `((DECLARE ,@decls)))
		     (BLOCK ,(function-block-name (first fn))
		       ,@body))
		  env (first fn) doc))))
    (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
      (eval-body body (augment-environment new-env :declare decls)))))

(defun lexical-or-global-function (name env)
  (multiple-value-bind (type localp decl) (function-information name env)
    (cond
      ((not (memq type '(:function nil)))
       (ERROR 'UNDEFINED-FUNCTION (kw NAME) name))
      (localp
       (lexical-function name env))
      (t
       (FDEFINITION name)))))

(define-special-operator FUNCTION (form) env
  (cl:values
    (cond
      ((SYMBOLP form)		(lexical-or-global-function form env))
      ((ATOM form)		(not-function-name-error form))
      ((case (first form)
	 (LAMBDA		(enclose form env form))
	 (SETF			(lexical-or-global-function form env))
	 (t			(not-function-name-error form)))))))

(define-special-operator GO (tag) env
  (let ((info (tagbody-information tag env)))
    (if info
	(throw (car info) tag)
	(ERROR 'PROGRAM-ERROR))))

(define-special-operator IF (condition then &optional else) env
  (if (eval-with-env condition env)
      (eval-with-env then env)
      (eval-with-env else env)))

(define-special-operator LABELS (fns &rest forms) env
  (let ((new-env (augment-environment env :function (mapcar #'first fns))))
    (dolist (fn fns)
      (set-lexical-function
       (first fn) new-env
       (MULTIPLE-VALUE-BIND (body decls doc) (parse-body (cddr fn) t)
	 (enclose `(LAMBDA ,(second fn)
		     ,@(when decls `((DECLARE ,@decls)))
		     (BLOCK ,(function-block-name (first fn))
		       ,@body))
		  new-env (first fn) doc))))
    (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
      (eval-body body (augment-environment new-env :declare decls)))))

(defun lexical-variable-p (var env)
  (eq (nth-value 0 (variable-information var env)) :lexical))

(defun cl-special-variable-p (var env)
  (not (lexical-variable-p var env)))

(defun binding-declarations (vars declarations)
  "The part of DECLARATIONS that affects how VARS are bound."
  (let ((specials nil))
    (dolist (decl declarations)
      (when (eq (car decl) 'SPECIAL)
        (dolist (var (cdr decl))
          (when (memq var vars)
            (push var specials)))))
    (when specials
      `((SPECIAL ,@specials)))))

(defun binding-variable (binding)
  (let ((var (first-or-identity binding)))
    (if (and (symbolp var) (not (CONSTANTP var))
	     (or (atom binding)
		 (and (listp (cdr binding)) (null (cddr binding)))))
	var
      (ERROR 'PROGRAM-ERROR))))

(defun eval-let-bindings (bindings forms env declarations sequential)
  (let* ((current (if sequential (list (car bindings)) bindings))
         (names (mapcar #'binding-variable current))
         (vars nil)
         (specials nil)
         (values nil)
         (new-env (augment-environment env
                    :variable names
                    :declare (binding-declarations names declarations))))
    (dolist (binding current)
      (let* ((var (binding-variable binding))
             (value (when (consp binding)
                      (eval-with-env (second binding) env))))
        (if (lexical-variable-p var new-env)
            (push (cons var value) vars)
          (push var specials)
          (push value values))))
    (dolist (pair vars)
      (set-lexical-value (car pair) new-env (cdr pair)))
    (cl-flet ((eval-scope ()
                (if (and sequential (cdr bindings))
                    (eval-let-bindings (cdr bindings) forms new-env declarations t)
                  (eval-body forms (augment-environment
                                    new-env :declare declarations)))))
      (if specials
          (cl-progv specials values (eval-scope))
        (eval-scope)))))

(define-special-operator LET (bindings &rest forms) env
  (MULTIPLE-VALUE-BIND (body declarations) (parse-body forms)
    (eval-let-bindings bindings body env declarations nil)))

(define-special-operator LET* (bindings &rest forms) env
  (MULTIPLE-VALUE-BIND (body declarations) (parse-body forms)
    (eval-let-bindings bindings body env declarations (consp bindings))))

(define-special-operator LOAD-TIME-VALUE (form &optional read-only-p) env
  (cl:values (eval-with-env form nil)))

(define-special-operator LOCALLY (&rest forms) env
  (MULTIPLE-VALUE-BIND (body declarations) (parse-body forms)
    (eval-body body (augment-environment env :declare declarations))))

(defun macro-body (lambda-list decls body fvar form)
  (if (eq (first lambda-list) '&WHOLE)
      (unless (eql (length lambda-list) 2)
	(push (gensym) (cddr lambda-list)))
      (setq form `(CDR ,fvar)))
  (unless (null lambda-list)
    (setq body `((DESTRUCTURING-BIND ,lambda-list ,form
		   ,@(when decls `((DECLARE ,@decls)))
		   ,@body))))
  (cl:values body form))

(defun compiler-macro-body (lambda-list decls body fvar form)
  (let ((wvar nil))
    (when (eq (first lambda-list) '&WHOLE)
      (setq wvar (second lambda-list))
      (setq lambda-list (cddr lambda-list)))
    (unless (null lambda-list)
      (setq body `((SETQ ,fvar
		         (IF (EQ (CAR ,fvar) (QUOTE FUNCALL))
			     (CDDR ,fvar)
			     (CDR ,fvar)))
		   (DESTRUCTURING-BIND ,lambda-list ,fvar
		     ,@(when decls `((DECLARE ,@decls)))
		     ,@body))))
    (when wvar
      (setq body `((LET ((,wvar ,fvar)) ,@body))))
    (cl:values body form)))

(defun* make-macro-function (name lambda-list forms &optional env
			     &key type)
  (with-gensyms (fvar evar)
    (let ((e (memq '&ENVIRONMENT lambda-list))
	  (form fvar))
      (when e
	(when (null (cdr e))
	  (ERROR 'PROGRAM-ERROR))
	(setq evar (second e))
	(setq lambda-list (append (cl-ldiff lambda-list e) (cddr e))))
      (MULTIPLE-VALUE-BIND (body decls doc) (parse-body forms t)
	(MULTIPLE-VALUE-SETQ (body form)
	  (if (eq type 'COMPILER-MACRO)
	      (compiler-macro-body lambda-list decls body fvar form)
	      (macro-body lambda-list decls body fvar form)))
	(setq body `(,@(when doc (list doc))
		     (BLOCK ,(function-block-name name) ,@body)))
	(let ((fn `(LAMBDA (,fvar ,evar) ,@body)))
	  (when env
	    (setq fn (enclose fn env name)))
	  fn)))))

(defun env-with-macros (env macros decls)
  (let ((new-env (augment-environment env :macro (mapcar #'first macros)
				      :declare decls)))
    (dolist (macro macros)
      (destructuring-bind (name lambda-list &rest body) macro
	(setf (MACRO-FUNCTION name new-env)
	      (make-macro-function name lambda-list body env))))
    new-env))

(define-special-operator MACROLET (macros &rest forms) env
  (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
    (let ((new-env (env-with-macros env macros decls)))
      (eval-body body new-env))))

(define-special-operator MULTIPLE-VALUE-CALL (fn &rest forms) env
  (let ((values nil))
    (dolist (form forms)
      (setq values (append values
			   (MULTIPLE-VALUE-LIST (eval-with-env form env)))))
    (APPLY (eval-with-env fn env) values)))

(define-special-operator MULTIPLE-VALUE-PROG1 (form &rest forms) env
  (let ((values (MULTIPLE-VALUE-LIST (eval-with-env form env))))
    (eval-body forms env)
    (VALUES-LIST values)))

(define-special-operator PROGN (&rest forms) env
  (eval-body forms env))

(defmacro defun-do-progv ()
  (with-gensyms (sym syms vals fn state)
  `(defun do-progv (,syms ,vals ,fn)
    (let ((,state nil))
      (unwind-protect
	   (progn
	     (dolist (,sym ,syms)
	       (push (cons ,sym (if (boundp ,sym) (symbol-value ,sym) unbound))
		     ,state)
	       (if (null ,vals)
		   (makunbound ,sym)
		   (set ,sym (pop ,vals))))
	     (FUNCALL ,fn))
	(dolist (,sym ,state)
	  (if (eq (cdr ,sym) unbound)
	      (makunbound (car ,sym))
	      (set (car ,sym) (cdr ,sym)))))))))

(defun-do-progv)

(define-special-operator PROGV (symbols values &rest forms) env
  (do-progv (eval-with-env symbols env)
            (eval-with-env values env)
	    (enclose `(LAMBDA () ,@forms) env)))

(define-special-operator QUOTE (form) env
  (cl:values form))

(define-special-operator RETURN-FROM (tag &optional form) env
  (let ((info (block-information tag env)))
    (if info
	(throw (cdr info) (eval-with-env form env))
	(ERROR 'PROGRAM-ERROR))))

(define-special-operator SETQ (&rest forms) env
  (when (oddp (length forms))
    (ERROR "Odd number of forms in SETQ"))
  (do ((lastval nil)
       (forms forms (cddr forms)))
      ((null forms)
       (cl:values lastval))
    (let* ((var (first forms))
	   (vals (MULTIPLE-VALUE-LIST (eval-with-env (second forms) env)))
	   (val (first vals)))
      (unless (symbolp var)
	(ERROR "Setting non-symbol ~S" var))
      (setq lastval
	    (ecase (nth-value 0 (variable-information var env))
	      (:lexical		(set-lexical-value var env val))
	      (:special		(set var val))
	      ((nil)		(WARN "Setting undefined variable ~S" var)
				(set var val))
	      (:symbol-macro	(eval-with-env
				 `(SETF ,(MACROEXPAND var env)
				        (VALUES-LIST (QUOTE ,vals)))
				 env))
	      (:constant	(ERROR "Setting constant ~S" var)))))))

(defun env-with-symbol-macros (env macros decls)
  (dolist (macro macros)
    (let ((name (first macro)))
      (when (or (CONSTANTP name) (memq name *specials*)
		(binding-declarations (list name) decls))
	(ERROR 'PROGRAM-ERROR))))
  (let ((new-env (augment-environment env :symbol-macro (mapcar #'first macros)
					  :declare decls)))
    (dolist (macro macros new-env)
      (set-lexical-value
       (first macro) new-env
       (enclose `(LAMBDA (form env) (QUOTE ,(second macro)))
		env (first macro))))))

(define-special-operator SYMBOL-MACROLET (macros &rest forms) env
  (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
    (eval-body body (env-with-symbol-macros env macros decls))))

(defun go-tag-p (object)
  (or (INTEGERP object) (symbolp object)))

(define-special-operator TAGBODY (&rest forms) env
  (let* ((catch-tag (gensym))
	 (new-env (augment-environment
		   env :tagbody
		   (cons catch-tag (remove-if-not #'go-tag-p forms))))
	 (exe forms)
	 (no-tag 0.0)
	 (jumps 0))
    (while exe
      (let ((form (first exe)))
	(cond
	  ((go-tag-p form)
	   (setq exe (rest exe)))
	  ((consp form)
	   (let ((tag (catch catch-tag
			(eval-with-env form new-env)
			no-tag)))
	     (when (and jumps (not (eq tag no-tag))
			(> (incf jumps) evaluator-compilation-threshold))
	       ;; Compile the loop, and enter it at the tag.  An interpreted
	       ;; closure can still leave it for a tag.
	       (setq jumps nil)
	       (let ((code (compile-for-evaluator
			    `(LAMBDA () (TAGBODY (GO ,tag) ,@forms)) env)))
		 (when code
		   (setq exe nil
			 tag (catch catch-tag (funcall code) no-tag)))))
	     (setq exe (if (eq tag no-tag)
			   (rest exe)
			 (member tag forms)))))
	  (t
	   (ERROR "Syntax error: ~S in tagbody is neither a go tag ~
		   nor a compound expression" form))))))
  (cl:values nil))

(define-special-operator THE (type form) env
  (eval-with-env form env))

(define-special-operator THROW (tag form) env
  (throw (eval-with-env tag env) (eval-with-env form env)))

(define-special-operator UNWIND-PROTECT (protected &rest cleanups) env
  (unwind-protect (eval-with-env protected env)
    ;; A THROW through here may carry several values.
    (let ((ntmp nvals)
	  (mtmp mvals))
      (eval-body cleanups env)
      (setq nvals ntmp mvals mtmp))))



(defun variable-information (var &optional env)
  (unless env
    (setq env *global-environment*))
  (values
    (let ((info (assq var (aref env 1))))
      (cond
	(info			(cdr info))
	((gethash var *symbol-macro-functions*) :symbol-macro)
	((boundp var)		(if (CONSTANTP var env) :constant :special))
	((memq var *constants*)	:constant)
	((memq var *specials*)	:special)))
    (memq var (aref env 2))
    nil))

(defun lexical-value (var env)
  (cdr (assq var (aref env 3))))

(defun set-lexical-value (var env val)
  (setcdr (assq var (aref env 3)) val)
  val)

(defsetf lexical-value (var env) (val)
  `(setf (cdr (assq ,var (aref ,env 3))) ,val))

(defun function-information (fn &optional env)
  (unless env
    (setq env *global-environment*))
  (values
   (let ((info (local-function-binding fn env)))
     (if info
	 (cdr info)
	 (cond
	   ((gethash fn *macro-functions*)	:macro)
	   ((FBOUNDP fn)			:function)
	   ((and (symbolp fn)
		 (SPECIAL-OPERATOR-P fn))	:special-operator))))
   (member fn (aref env 5))
   nil))

(defun notinline-p (name env)
  "Whether calls to the function NAME are declared NOTINLINE."
  (let ((declaration (assoc (list 'NOTINLINE name) (aref env 4))))
    (if declaration
	(cdr declaration)
      (member name *notinline-functions*))))

(defun lexical-function (name env)
  (cdr-safe (assoc name (aref env 6))))

(defun set-lexical-function (name env fn)
  (let ((cons (assoc name (aref env 6))))
    (if cons
	(setf (cdr cons) fn)
	(progn (aset env 6 (acons name fn (aref env 6)))
	       fn))))

(defsetf lexical-function (name env) (fn)
  `(set-lexical-function ,name ,env ,fn))

(defun block-information (tag env)
  (when env
    (assoc tag (aref env 7))))

(defun tagbody-information (tag env)
  (when env
    (find-if (lambda (x) (member tag (rest x))) (aref env 8))))

(defun* augment-environment (env &key variable symbol-macro function
				      macro declare block tagbody)
  (unless env
    (setq env *global-environment*))
  ;; The evaluator calls this for every binding form, so avoid the general
  ;; sequence functions.
  (let ((lexicals nil)
	(var-info (aref env 1))
	(var-local (aref env 2))
	(var-storage (aref env 3))
	(fn-info (aref env 4))
	(fn-local (aref env 5))
	(fn-storage (aref env 6))
	(block-info (aref env 7))
	(tagbody-info (aref env 8)))
    (dolist (var variable)
      (unless (memq var *specials*)
	(push var lexicals)))
    (setq lexicals (nreverse lexicals))
    (setq var-local (append lexicals symbol-macro var-local))
    (dolist (decl declare)
      (case (first decl)
	(SPECIAL
	 (dolist (var (rest decl))
	   (push (cons var :special) var-info)
	   (setq lexicals (remq var lexicals))))
	((INLINE NOTINLINE)
	 (dolist (name (rest decl))
	   (push (cons (list 'NOTINLINE name) (eq (first decl) 'NOTINLINE))
		 fn-info)))))
    (dolist (var lexicals)
      (push (cons var :lexical) var-info)
      (push (cons var nil) var-storage))
    (dolist (var symbol-macro)
      (push (cons var :symbol-macro) var-info)
      (push (cons var nil) var-storage))
    (setq fn-local (append function macro fn-local))
    (dolist (fn function)
      (push (cons fn :function) fn-info)
      (push (cons fn nil) fn-storage))
    (dolist (fn macro)
      (push (cons fn :macro) fn-info)
      (push (cons fn nil) fn-storage))
    (when block
      (push block block-info))
    (when tagbody
      (push tagbody tagbody-info))
  (vector 'environment var-info var-local var-storage
	               fn-info fn-local fn-storage
	               block-info tagbody-info)))

(cl:defun enclose (lambda-exp &OPTIONAL env (name "") documentation)
  (unless env
    (setq env *global-environment*))
  (MULTIPLE-VALUE-BIND (body decls doc) (parse-body (cddr lambda-exp) t)
    (vector 'INTERPRETED-FUNCTION
	    `(LAMBDA ,(second lambda-exp) (DECLARE ,@decls) ,@body)
	    env name (or documentation doc) 0)))

(defun INTERPRETED-FUNCTION-P (object)
  (vector-and-typep object 'INTERPRETED-FUNCTION))

(defun function-name (fn)
  (cond
    ((INTERPRETED-FUNCTION-P fn)
     (interp-fn-name fn))
    ((byte-code-function-p fn)
     "")
    ((subrp fn)
     (let ((string (prin1-to-string fn)))
       (substring string 7 (1- (length string)))))
    ((functionp fn)
     "")
    ((listp fn)
     "")
    (t
     (type-error fn 'FUNCTION))))

(defsetf function-name set-function-name)

(DEFSETF function-name set-function-name)

(defun set-function-name (fn name)
  (cond
    ((INTERPRETED-FUNCTION-P fn)
     (setf (interp-fn-name fn) name))
    ((byte-code-function-p fn)
     name)
    ((subrp fn)
     name)
    ((functionp fn)
     name)
    ((listp fn)
     name)
    (t
     (type-error fn 'FUNCTION))))



(defun* parse-body (forms &optional doc-allowed)
  (do ((decl nil)
       (doc nil)
       (body forms (rest body)))
      ((null forms)
       (cl:values nil decl doc))
    (flet ((done () (return-from parse-body (cl:values body decl doc))))
      (let ((form (first body)))
	(cond
	  ((STRINGP form)
	   (if (and doc-allowed (not doc) (rest body))
	       (setq doc form)
	       (done)))
	  ((and (consp form) (eq (first form) 'DECLARE))
	   (dolist (d (rest form))
	     (push d decl)))
	  (t
	   (done)))))))

(defun set-local-macro (name fn env)
  (augment-environment env :macro (list name))
  (set-lexical-function name env fn))

(defun eval-lambda-expr (lambda-expr args old-env)
  (MULTIPLE-VALUE-BIND (body declarations) (parse-body (cddr lambda-expr) t)
    (let* ((lambda-list (second lambda-expr))
           (param-env old-env)
           (saved-specials nil)
           (keyword-p (memq '&KEY lambda-list))
           (allow-other-keys-p (memq '&ALLOW-OTHER-KEYS lambda-list)))
      (cl-flet ((bind-param (var value)
                  (setq param-env
                        (augment-environment
                         param-env :variable (list var)
                         :declare (binding-declarations (list var) declarations)))
                  (if (lexical-variable-p var param-env)
                      (set-lexical-value var param-env value)
                    (push (cons var (if (boundp var) (symbol-value var) unbound))
                          saved-specials)
                    (set var value))))
        (unwind-protect
            (progn
              (do-lambda-list (((key var) default supplied) kind lambda-list)
                (case kind
                  (:required
                   (unless args
                     (ERROR 'PROGRAM-ERROR))
                   (bind-param var (pop args)))
                  (&OPTIONAL
                   (let ((present (consp args)))
                     (bind-param var (if present (pop args)
                                       (eval-with-env default param-env)))
                     (when supplied (bind-param supplied (if present T nil)))))
                  (&REST
                   (bind-param var (copy-list args))
                   (unless keyword-p
                     (setq args nil)))
                  (&KEY
                   (let ((arg (plist-member args key)))
                     (bind-param var (if arg (second arg)
                                       (eval-with-env default param-env)))
                     (when supplied (bind-param supplied (if arg T nil)))))
                  (&AUX
                   (bind-param var (eval-with-env default param-env)))))
              (if keyword-p
                  (let* ((allow (kw ALLOW-OTHER-KEYS))
                         (known (cons allow (lambda-list-keys lambda-list)))
                         (allow-unknown (or allow-other-keys-p (plist-get args allow)))
                         (tail args))
                    (while tail
                      (unless (and (consp (cdr tail))
                                   (symbolp (car tail))
                                   (or allow-unknown (memq (car tail) known)))
                        (ERROR 'PROGRAM-ERROR))
                      (setq tail (cddr tail))))
                (when args (ERROR 'PROGRAM-ERROR)))
              (eval-body body (augment-environment param-env :declare declarations)))
          (dolist (pair saved-specials)
            (if (eq (cdr pair) unbound)
                (makunbound (car pair))
              (set (car pair) (cdr pair)))))))))

(defun eval-forms (forms env)
  (mapcar (lambda (form) (eval-with-env form env))
	  forms))

(defvar *host-functions-of-functions*
  '(apply cl-mapcan funcall mapc mapcan mapcar mapconcat maphash sort)
  "Emacs Lisp functions that call a function, which must be the host's.")

(defun eval-with-env (form env)
  (unless env
    (setq env *global-environment*))
  (setq form (cl:values (MACROEXPAND form env)))
  (setq nvals 1 mvals nil)
  (cond
    ((SYMBOLP form)
     (ecase (nth-value 0 (variable-information form env))
       ((nil)		(ERROR 'UNBOUND-VARIABLE (kw NAME) form))
       (:special	(SYMBOL-VALUE form))
       (:lexical	(lexical-value form env))
       (:symbol-macro	(error "shouldn't happen"))
       (:constant	(SYMBOL-VALUE form))))
    ((ATOM form)
     form)
    ((consp (car form))
     (if (eq (caar form) 'LAMBDA)
	 (eval-lambda-expr (first form) (eval-forms (rest form) env) env)
	 (ERROR 'PROGRAM-ERROR)))
    (t
     (let* ((name (first form))
	    (fn (gethash name *special-operator-evaluators*)))
       (cond
	 (fn
	  (apply fn env (rest form)))
	 ((setq fn (lexical-or-global-function name env))
	  (let ((args (eval-forms (rest form) env)))
	    (when (memq name *host-functions-of-functions*)
	      (setq args (mapcar (lambda (arg)
				   (if (INTERPRETED-FUNCTION-P arg)
				       (callable-function arg)
				     arg))
				 args)))
	    (setq nvals 1 mvals nil)
	    (prog1 (if (listp fn)
		       ;; Special hack for interpreted Emacs Lisp function.
		       (apply fn args)
		     (APPLY fn args))
	      ;; Such a function may have left the values of another one.
	      (when (single-value-function-p name)
		(setq nvals 1 mvals nil))))))))))

(defun elisp-predicate-type (predicate)
  "The CL type an Elisp type predicate, as named in a wrong-type-argument
error, checks for; or the predicate itself when there's no obvious one."
  (case predicate
    ((listp)				'LIST)
    ((consp)				'CONS)
    ((symbolp)				'SYMBOL)
    ((stringp)				'STRING)
    ((arrayp)				'ARRAY)
    ((sequencep)			'SEQUENCE)
    ((characterp char-or-string-p)	'CHARACTER)
    ((integerp natnump fixnump wholenump integer-or-marker-p) 'INTEGER)
    ((numberp number-or-marker-p)	'NUMBER)
    ((floatp)				'FLOAT)
    ((functionp)			'FUNCTION)
    ((hash-table-p)			'HASH-TABLE)
    (t					predicate)))

(defun host-error-arguments (error-data)
  "The arguments for ERROR that describe a host error, or nil if it isn't
known as a CL condition."
  (let ((args (cdr error-data)))
    (case (car error-data)
      ((void-variable)
       (list 'UNBOUND-VARIABLE (kw NAME) (first args)))
      ((void-function invalid-function)
       (list 'UNDEFINED-FUNCTION (kw NAME) (first args)))
      ((wrong-type-argument)
       (let ((datum (second args)))
	 ;; The host complains about a whole dotted list, not its end.
	 (when (and (eq (first args) 'listp) (consp datum))
	   (setq datum (or (cdr (last datum)) datum)))
	 (list 'TYPE-ERROR (kw DATUM) datum
	       (kw EXPECTED-TYPE) (elisp-predicate-type (first args)))))
      ((circular-list)
       (list 'TYPE-ERROR (kw DATUM) (first args) (kw EXPECTED-TYPE) 'LIST))
      ((args-out-of-range)
       ;; Usually an array and an index into it.
       (list 'TYPE-ERROR (kw DATUM) (or (second args) (first args))
	     (kw EXPECTED-TYPE)
	     (if (arrayp (first args))
		 (list 'INTEGER 0 (list (length (first args))))
		 'INTEGER)))
      ((no-catch)
       '(CONTROL-ERROR))
      ((wrong-number-of-arguments)
       '(PROGRAM-ERROR))
      ((file-error file-missing file-already-exists permission-denied)
       (list 'FILE-ERROR (kw PATHNAME) (car (last args))))
      ((arith-error)
       '(DIVISION-BY-ZERO))
      ((error)
       (list "~A." (first args)))
      ((excessive-lisp-nesting excessive-variable-binding)
       '(STORAGE-CONDITION))
      ;; The runtime itself uses range errors.
      ((quit range-error)
       nil)
      (t
       (list "Error: ~A ~S" (car error-data) args)))))

(defvar *signalled-host-error* nil
  "The data of the last host error that was signalled as a CL condition.")

;;; Emacs calls this function where the error happens, so handlers run
;;; before the stack is unwound.
(defun signal-host-error (error data)
  (when (host-stack-exhausted-p error data)
    (setq error 'excessive-lisp-nesting))
  (let ((args (host-error-arguments (cons error data)))
	;; Leave room for the handlers when the stack is exhausted, and
	;; don't start over if they exhaust it as well.
	(signal-hook-function (if (eq error 'excessive-lisp-nesting)
				  nil
				  signal-hook-function))
	(max-lisp-eval-depth (if (eq error 'excessive-lisp-nesting)
				 (+ max-lisp-eval-depth 500)
				 max-lisp-eval-depth)))
    (when (and args *condition-handler-alist*)
      (setq *signalled-host-error* data)
      (SIGNAL (condition (car args) (cdr args) 'SIMPLE-ERROR)))
    nil))

(defun host-stack-exhausted-p (error data)
  "Byte code signals another error than the host's evaluator."
  (or (eq error 'excessive-lisp-nesting)
      (and (eq error 'error)
	   (stringp (car data))
	   (string-prefix-p "Lisp nesting exceeds" (car data)))))

(defun cl-debugger (error-data)
  "Handle a host error that has unwound the stack to EVAL."
  (when (host-stack-exhausted-p (car error-data) (cdr error-data))
    (setq error-data (cons 'excessive-lisp-nesting (cdr error-data))))
  (let ((args (host-error-arguments error-data)))
    (cond
      ((null args)
       nil)
      ((and (cdr error-data) (eq (cdr error-data) *signalled-host-error*))
       (INVOKE-DEBUGGER (condition (car args) (cdr args) 'SIMPLE-ERROR)))
      (t
       (apply #'ERROR args)))))

(defun EVAL (form)
  (let ((debug-on-error nil)
	(debug-on-quit nil)
	(debug-on-signal nil)
	(debug-ignored-errors nil)
	(byte-compile-warnings nil)
	(signal-hook-function #'signal-host-error))
    (condition-case error-data
	(eval-with-env form nil)
      (error (cl-debugger error-data)))))
