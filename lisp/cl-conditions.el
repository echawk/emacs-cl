;;;; -*- mode: emacs-lisp; lexical-binding: nil -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 9, Conditions.

(defvar *condition-constructors* (make-hash-table))

(defmacro DEFINE-CONDITION (name parents slots &rest options)
  ;(with-gensyms (constructor)
  (let ((constructor (symcat "condition-constructor-" name)))
    `(progn
      (DEFSTRUCT (,name
		   (:copier nil)
		   (:constructor ,constructor)
		   ,@(when parents
		       `((:include ,(first parents)))))
	,@slots)
      (puthash ',name #',constructor *condition-constructors*)
      ',name)))

;;; Conditions defined by Common Lisp code are CLOS classes; see cl-clos.el
;;; for how they fit in with the built-in, structure-based ones above.
(cl:defmacro DEFINE-CONDITION (name parents slots &rest options)
  (let ((report (second (assoc (kw REPORT) options)))
	(class-options (remove-if (lambda (option)
				    (memq (first option)
					  (list (kw REPORT) (kw DOCUMENTATION))))
				  options))
	(condition (gensym))
	(stream (gensym)))
    `(PROGN
       (DEFCLASS ,name ,(or parents '(CONDITION)) ,slots ,@class-options)
       ,@(when report
	   `((DEFMETHOD PRINT-OBJECT ((,condition ,name) ,stream)
	       (IF *PRINT-ESCAPE*
		   (CALL-NEXT-METHOD)
		   ,(if (STRINGP report)
			`(WRITE-STRING ,report ,stream)
			`(FUNCALL (FUNCTION ,report) ,condition ,stream))))))
       (QUOTE ,name))))

;; (defun ensure-condition (name parents slots options)
;;   (ENSURE-CLASS name
;; 		(kw DIRECT-SUPERCLASSES) parents
;; 		(kw DIRECT-SLOTS) slots)
;;   (let ((*PACKAGE* *emacs-cl-package*))
;;     (dolist (slot slots)
;;       (when (listp slot)
;; 	(setq slot (first slot)))
;;       (ensure-method (symcat name "-" slot)
;; 		     '(condition)
;; 		     `((SLOT-VALUE condition (QUOTE ,slot)))))))

(DEFINE-CONDITION CONDITION () ())

(DEFINE-CONDITION WARNING (CONDITION) ())

(DEFINE-CONDITION STYLE-WARNING (WARNING) ())

(DEFINE-CONDITION SERIOUS-CONDITION (CONDITION) ())

(DEFINE-CONDITION ERROR (SERIOUS-CONDITION) ())

(DEFINE-CONDITION CELL-ERROR (ERROR) (NAME))

(DEFINE-CONDITION PARSE-ERROR (ERROR) ())

(DEFINE-CONDITION STORAGE-CONDITION (SERIOUS-CONDITION) ())

(cl:defmacro ASSERT (form &optional places datum &rest args)
  (with-gensyms (continue)
    `(DO ()
         (,form)
       (RESTART-BIND ((CONTINUE (LAMBDA () (GO ,continue))))
	 (ERROR ,@(if datum `(,datum ,@args) '((QUOTE ERROR)))))
       ,continue
       (PRINC "\nFix the error already!"))))

(defun condition (datum args default-type)
  (cond
    ((TYPEP datum 'CONDITION)
     (when args
       (type-error args 'NULL))
     datum)
    ((or (symbolp datum) (classp datum))
     (apply #'MAKE-CONDITION datum args))
    ((or (STRINGP datum) (FUNCTIONP datum))
     (MAKE-CONDITION default-type (kw FORMAT-CONTROL) datum
		     (kw FORMAT-ARGUMENTS) args))
    (t
     (type-error datum '(OR CONDITION SYMBOL STRING FUNCTION)))))

(defun ERROR (datum &rest args)
  (let ((condition (condition datum args 'SIMPLE-ERROR)))
    (SIGNAL condition)
    (INVOKE-DEBUGGER condition)))

(defmacro* restart-bind (bindings &body body)
  `(let ((*active-restarts*
          (append (list ,@(mapcar (lambda (binding)
                                    `(make-restart ',(first binding)
                                                   ,(second binding)
                                                   ,@(cddr binding)))
                                  bindings))
                  *active-restarts*)))
     ,@body))

(defun* CERROR (format datum &rest args)
  (restart-bind ((CONTINUE (lambda () (return-from CERROR))))
    (apply #'ERROR datum args)))

(cl:defmacro CHECK-TYPE (place type &optional string)
  (with-gensyms (loop value)
    `(TAGBODY
	,loop
	(UNLESS (TYPEP ,place (QUOTE ,type))
	  (RESTART-CASE (type-error ,place (QUOTE ,type))
	    (STORE-VALUE (,value)
	      (SETF ,place ,value)
	      (GO ,loop)))))))

(DEFINE-CONDITION SIMPLE-ERROR (ERROR) (FORMAT-CONTROL FORMAT-ARGUMENTS))

(defun INVALID-METHOD-ERROR (method format &rest args)
  (apply #'ERROR format args))

(defun METHOD-COMBINATION-ERROR (format &rest args)
  (apply #'ERROR format args))

(DEFVAR *condition-handler-alist* nil)

(defun SIGNAL (datum &rest args)
  (let ((condition (condition datum args 'SIMPLE-CONDITION)))
    (when (TYPEP condition *BREAK-ON-SIGNALS*)
      (INVOKE-DEBUGGER condition))
    ;; A handler that returns declines to handle the condition.
    (let ((handlers *condition-handler-alist*))
      (while handlers
	(let ((handler (pop handlers)))
	  (when (TYPEP condition (car handler))
	    (let ((*condition-handler-alist* (cddr handler)))
	      (FUNCALL (cadr handler) condition))))))
    nil))

;; The accessors work for the other simple conditions, too.
(DEFINE-CONDITION SIMPLE-CONDITION (CONDITION) (FORMAT-CONTROL FORMAT-ARGUMENTS))

(defun simple-condition-slot (condition slot)
  (let ((slots (and (structurep condition)
		    (struct-slots (aref condition 0)))))
    (if (TYPEP condition 'SIMPLE-CONDITION)
	(aref condition (1+ (position slot slots :key #'slot-name)))
      (type-error condition 'SIMPLE-CONDITION))))

(defun SIMPLE-CONDITION-FORMAT-CONTROL (condition)
  (simple-condition-slot condition 'FORMAT-CONTROL))

(defun SIMPLE-CONDITION-FORMAT-ARGUMENTS (condition)
  (simple-condition-slot condition 'FORMAT-ARGUMENTS))

(defun* WARN (datum &rest args)
  (let ((condition (condition datum args 'SIMPLE-WARNING)))
    (unless (TYPEP condition 'WARNING)
      (type-error condition 'WARNING))
    (restart-bind ((MUFFLE-WARNING (lambda () (return-from WARN))))
      (SIGNAL condition))
    (if (TYPEP condition 'SIMPLE-WARNING)
	(progn
	  (FORMAT *ERROR-OUTPUT* "~&WARNING: ")
	  (apply #'FORMAT *ERROR-OUTPUT*
		 (SIMPLE-CONDITION-FORMAT-CONTROL condition)
		 (SIMPLE-CONDITION-FORMAT-ARGUMENTS condition)))
	(PRINT condition *ERROR-OUTPUT*))
    nil))

(DEFINE-CONDITION SIMPLE-WARNING (WARNING) (FORMAT-CONTROL FORMAT-ARGUMENTS))

(defun INVOKE-DEBUGGER (condition)
  (let* ((hook *DEBUGGER-HOOK*)
	 (*DEBUGGER-HOOK* nil))
    (when hook
      (FUNCALL hook condition hook))
    (when noninteractive
      (error "Unhandled Common Lisp condition: %s" (TYPE-OF condition)))
    (FORMAT T "~&~%Debugger invoked on condition ~A" condition)
    (when (eq (TYPE-OF condition) 'SIMPLE-ERROR)
      (FORMAT T ":~%  ")
      (apply #'FORMAT T (SIMPLE-CONDITION-FORMAT-CONTROL condition)
	     (SIMPLE-CONDITION-FORMAT-ARGUMENTS condition)))
    (FORMAT T "~&Available restarts:")
    (do ((restarts (COMPUTE-RESTARTS) (cdr restarts))
	 (i 0 (1+ i)))
	((null restarts))
      (FORMAT T "~&  ~D  ~A" i (RESTART-NAME (car restarts))))
    (FORMAT T "~&Type \"r <n>\" or just \"<n>\" to in invoke a restart,~@
                 and \"b\" to print a backtrace.~%")
    (let ((n -1) c)
      (while (minusp n)
	(message "Debugger command: ")
	(case (setq c (read-char-exclusive))
	  ((114 48 49 50 51 52 53 54 55 56 57)
	   (cond
	     ((eq c 114)
	      (setq n (read-minibuffer "Restart number: "))
	      (unless (integerp n)
		(setq n -1)))
	     (t
	      (setq n (- c 48)))))
	  (98
	   (FORMAT T "~&Backtrace: ~%~A~%"
		   (with-output-to-string (backtrace))))
	  (t
	   (message "Invalid debugger command.")
	   (sit-for 1))))
      (INVOKE-RESTART (nth n (COMPUTE-RESTARTS))))))

(defun* BREAK (&optional format &rest args)
  (restart-bind ((CONTINUE (lambda () (return-from BREAK))))
    (debug)))

(DEFVAR *DEBUGGER-HOOK* nil)

(DEFVAR *BREAK-ON-SIGNALS* nil)

(defmacro* HANDLER-BIND (bindings &body body)
  `(let ((*condition-handler-alist*
	  (append (list ,@(mapcar (lambda (binding)
				    `(list* ',(first binding)
				            ,(second binding)
					    *condition-handler-alist*))
				  bindings))
		  *condition-handler-alist*)))
     ,@body))

(cl:defmacro HANDLER-BIND (bindings &body body)
  `(LET ((*condition-handler-alist*
	  (APPEND (LIST ,@(mapcar (lambda (binding)
				    `(LIST* (QUOTE ,(first binding))
				            ,(second binding)
				            *condition-handler-alist*))
				  bindings))
		  *condition-handler-alist*)))
     ,@body))

(cl:defmacro HANDLER-CASE (form &rest clauses)
  (let ((no-error (assq (kw NO-ERROR) clauses)))
    (cond
      (no-error
       (with-gensyms (outer normal)
	 `(BLOCK ,outer
	    (MULTIPLE-VALUE-CALL (LAMBDA ,@(cdr no-error))
	      (BLOCK ,normal
		(RETURN-FROM ,outer
		  (HANDLER-CASE (RETURN-FROM ,normal ,form)
		    ,@(remq no-error clauses))))))))
      ((null clauses)
       form)
      (t
       ;; The clauses run after the stack is unwound.
       (with-gensyms (block condition)
	 (let ((tags (map-to-gensyms clauses)))
	   `(BLOCK ,block
	      (LET (,condition)
		(TAGBODY
		   (RETURN-FROM ,block
		     (HANDLER-BIND
			 ,(cl-mapcar (lambda (tag clause)
				       `(,(first clause)
					 (LAMBDA (c)
					   (SETQ ,condition c)
					   (GO ,tag))))
				     tags clauses)
		       ,form))
		   ,@(cl-mapcan
		      (lambda (tag clause)
			(cl-destructuring-bind (type (&optional var) &rest body)
			    clause
			  (list tag
				`(RETURN-FROM ,block
				   (LET ,(when var `((,var ,condition)))
				     ,@body)))))
		      tags clauses))))))))))

(cl:defmacro IGNORE-ERRORS (&rest forms)
  (with-gensyms (block)
    `(BLOCK ,block
       (HANDLER-BIND ((ERROR (LAMBDA (c) (RETURN-FROM ,block (VALUES nil c)))))
	 ,@forms))))

(defun MAKE-CONDITION (type &rest args)
  (let* ((name (condition-type-name type))
	 (fn (gethash name *condition-constructors*)))
    (if fn
	(APPLY fn args)
      ;; Defined with the CL DEFINE-CONDITION, which makes a CLOS class.
      (APPLY (clos-function "MAKE-INSTANCE") name args))))

(defun condition-type-name (type)
  "The name or class of a condition type that is a subtype of TYPE."
  (cond
    ((and (symbolp type) (or (gethash type *condition-constructors*)
			     (clos-find-class type)))
     type)
    ((classp type)
     (or (clos-proper-name type) type))
    ((and (consp type)
	  (let ((name nil))
	    (maphash (lambda (key _fn)
		       (when (and (null name) (cl:values (SUBTYPEP key type)))
			 (setq name key)))
		     *condition-constructors*)
	    name)))
    (t
     (ERROR 'SIMPLE-TYPE-ERROR
	    (kw DATUM) type
	    (kw EXPECTED-TYPE) '(SATISFIES condition-type-name)
	    (kw FORMAT-CONTROL) "~S is not a condition type."
	    (kw FORMAT-ARGUMENTS) (list type)))))

;; (defun MAKE-CONDITION (type &rest args)
;;   (apply #'MAKE-INSTANCE type args))

(DEFSTRUCT (RESTART
             (:constructor allocate-restart
                 (NAME handler report-function interactive-function test-function))
             (:predicate restartp))
  NAME handler report-function interactive-function test-function)

(cl:defun make-restart (name handler &KEY REPORT-FUNCTION INTERACTIVE-FUNCTION TEST-FUNCTION)
  (allocate-restart name handler REPORT-FUNCTION INTERACTIVE-FUNCTION TEST-FUNCTION))

(DEFVAR *active-restarts* nil)
(DEFVAR *condition-restarts* nil)

(defun restart-visible-p (restart condition)
  (and (or (null condition)
           (some (lambda (entry)
                   (and (eq (car entry) condition) (memq restart (cdr entry))))
                 *condition-restarts*)
           (not (some (lambda (entry) (memq restart (cdr entry)))
                      *condition-restarts*)))
       (let ((test (RESTART-test-function restart)))
         (or (null test) (FUNCALL test condition)))))

(defun COMPUTE-RESTARTS (&optional condition)
  (remove-if-not (lambda (restart) (restart-visible-p restart condition))
                 *active-restarts*))

(defun FIND-RESTART (designator &optional condition)
  (unless (or (symbolp designator) (restartp designator))
    (type-error designator '(OR RESTART SYMBOL)))
  (find-if (lambda (restart)
             (and (or (eq restart designator)
                      (and designator (eq (RESTART-NAME restart) designator)))
                  (restart-visible-p restart condition)))
           *active-restarts*))

(defun resolve-invoked-restart (designator)
  (if (restartp designator)
      (and (memq designator *active-restarts*) designator)
    (FIND-RESTART designator)))

(defun INVOKE-RESTART (designator &rest args)
  (let ((restart (resolve-invoked-restart designator)))
    (if restart
        (APPLY (RESTART-handler restart) args)
      (ERROR 'CONTROL-ERROR))))

(defun INVOKE-RESTART-INTERACTIVELY (designator)
  (let ((restart (resolve-invoked-restart designator)))
    (unless restart (ERROR 'CONTROL-ERROR))
    (let ((interactive (RESTART-interactive-function restart)))
      (APPLY (RESTART-handler restart) (when interactive (FUNCALL interactive))))))

(cl:defmacro RESTART-BIND (bindings &body forms)
  `(LET ((*active-restarts*
          (APPEND (LIST ,@(mapcar (lambda (binding)
                                    `(make-restart (QUOTE ,(first binding))
                                                   ,(second binding)
                                                   ,@(cddr binding)))
                                  bindings))
                  *active-restarts*)))
     ,@forms))

(cl:defmacro WITH-CONDITION-RESTARTS (condition restarts &body body)
  `(LET ((*condition-restarts* (ACONS ,condition ,restarts *condition-restarts*)))
     ,@body))

(cl:defmacro RESTART-CASE (form &rest clauses &environment env)
  (setq form (MACROEXPAND form env))
  (with-gensyms (done transfer arguments selected entries datum prompt)
    (let ((bindings nil)
          (handlers nil))
      (dolist (clause clauses)
        (destructuring-bind (name lambda-list &rest body) clause
          (let ((tag (gensym))
                (options nil))
            (while (memq (car body) (list (kw REPORT) (kw INTERACTIVE) (kw TEST)))
              (let ((option (pop body))
                    (value (pop body)))
                (setq options
                      (append options
                              (list (cond ((eq option (kw REPORT)) (kw REPORT-FUNCTION))
                                          ((eq option (kw INTERACTIVE)) (kw INTERACTIVE-FUNCTION))
                                          (t (kw TEST-FUNCTION)))
                                    (if (and (eq option (kw REPORT)) (stringp value))
                                        `(LAMBDA (stream) (WRITE-STRING ,value stream))
                                      `(FUNCTION ,value)))))))
            (push `(,name (LAMBDA (&REST ,arguments)
                            (THROW ,transfer (CONS (QUOTE ,tag) ,arguments)))
                          ,@options)
                  bindings)
            (push `(,tag (APPLY (LAMBDA ,lambda-list ,@body) (CDR ,selected))) handlers))))
      ;; Associate the newly established restarts with a condition directly
      ;; signaled by the protected form.
      (let* ((operator (and (consp form) (car form)))
             (type (cdr (assq operator '((SIGNAL . SIMPLE-CONDITION)
                                        (ERROR . SIMPLE-ERROR)
                                        (CERROR . SIMPLE-ERROR)
                                        (WARN . SIMPLE-WARNING)))))
             (protected
              (if type
                  (let* ((args (cdr form))
                         (cerrorp (eq operator 'CERROR))
                         (continue (when cerrorp (pop args))))
                    `(LET* (,@(when cerrorp `((,prompt ,continue)))
                             (,datum (condition ,(car args) (LIST ,@(cdr args))
                                                (QUOTE ,type))))
                       (WITH-CONDITION-RESTARTS ,datum
                           (LDIFF *active-restarts* ,entries)
                         (,operator ,@(when cerrorp (list prompt)) ,datum))))
                form)))
        `(BLOCK ,done
           (LET* ((,transfer (GENSYM))
                  ,@(when type `((,entries *active-restarts*)))
                  (,selected (CATCH ,transfer
                               (RETURN-FROM ,done
                                 (RESTART-BIND ,(nreverse bindings) ,protected)))))
             (CASE (CAR ,selected) ,@(nreverse handlers))))))))

(cl:defmacro WITH-SIMPLE-RESTART ((name format-control &rest args) &body body)
  `(RESTART-CASE (PROGN ,@body)
     (,name ()
       ,(kw REPORT) (LAMBDA (stream) (FORMAT stream ,format-control ,@args))
       (VALUES nil T))))

(defun ABORT (&optional condition)
  (let ((restart (FIND-RESTART 'ABORT condition)))
    (if restart (INVOKE-RESTART restart) (ERROR 'CONTROL-ERROR))))

(defun CONTINUE (&optional condition)
  (let ((restart (FIND-RESTART 'CONTINUE condition)))
    (when restart (INVOKE-RESTART restart))))

(defun MUFFLE-WARNING (&optional condition)
  (let ((restart (FIND-RESTART 'MUFFLE-WARNING condition)))
    (if restart (INVOKE-RESTART restart) (ERROR 'CONTROL-ERROR))))

(defun STORE-VALUE (value &optional condition)
  (let ((restart (FIND-RESTART 'STORE-VALUE condition)))
    (when restart (INVOKE-RESTART restart value))))

(defun USE-VALUE (value &optional condition)
  (let ((restart (FIND-RESTART 'USE-VALUE condition)))
    (when restart (INVOKE-RESTART restart value))))


(DEFINE-CONDITION PROGRAM-ERROR (ERROR) ())
(DEFINE-CONDITION CONTROL-ERROR (ERROR) ())

(DEFINE-CONDITION TYPE-ERROR (ERROR) (DATUM EXPECTED-TYPE))
(DEFINE-CONDITION SIMPLE-TYPE-ERROR (TYPE-ERROR)
  (FORMAT-CONTROL FORMAT-ARGUMENTS))

(DEFINE-CONDITION UNBOUND-VARIABLE (CELL-ERROR) ())
(DEFINE-CONDITION UNDEFINED-FUNCTION (CELL-ERROR) ())
(DEFINE-CONDITION UNBOUND-SLOT (CELL-ERROR) (INSTANCE))

(DEFINE-CONDITION PACKAGE-ERROR (ERROR) (PACKAGE))
(DEFINE-CONDITION SIMPLE-PACKAGE-ERROR (PACKAGE-ERROR)
  (FORMAT-CONTROL FORMAT-ARGUMENTS))

(DEFINE-CONDITION STREAM-ERROR (ERROR) (STREAM))
(DEFINE-CONDITION END-OF-FILE (STREAM-ERROR) ())
(DEFINE-CONDITION READER-ERROR (STREAM-ERROR) ()) ;Also PARSE-ERROR.
(DEFINE-CONDITION SIMPLE-READER-ERROR (READER-ERROR)
  (FORMAT-CONTROL FORMAT-ARGUMENTS))

;;; A structure includes one other, so these types enumerate the conditions
;;; that have them as a second parent.
(ensure-type 'SIMPLE-CONDITION
	     (lambda (object _env)
	       (some (lambda (name) (structure-instance-p object name))
		     '(SIMPLE-ERROR SIMPLE-WARNING SIMPLE-TYPE-ERROR
		       SIMPLE-PACKAGE-ERROR SIMPLE-READER-ERROR
		       SIMPLE-CONDITION))))
(ensure-type 'PARSE-ERROR
	     (lambda (object _env)
	       (or (structure-instance-p object 'PARSE-ERROR)
		   (structure-instance-p object 'READER-ERROR))))

;;; A structure includes one other, so these types enumerate the conditions
;;; that have them as a second parent.
(ensure-type 'SIMPLE-CONDITION
	     (lambda (object _env)
	       (some (lambda (name) (structure-instance-p object name))
		     '(SIMPLE-ERROR SIMPLE-WARNING SIMPLE-TYPE-ERROR
		       SIMPLE-CONDITION))))
(ensure-type 'PARSE-ERROR
	     (lambda (object _env)
	       (or (structure-instance-p object 'PARSE-ERROR)
		   (structure-instance-p object 'READER-ERROR))))

(DEFINE-CONDITION FILE-ERROR (ERROR) (PATHNAME))

(DEFINE-CONDITION ARITHMETIC-ERROR (ERROR) (OPERATION OPERANDS))
(DEFINE-CONDITION DIVISION-BY-ZERO (ARITHMETIC-ERROR) ())
(DEFINE-CONDITION FLOATING-POINT-INVALID-OPERATION (ARITHMETIC-ERROR) ())
(DEFINE-CONDITION FLOATING-POINT-INEXACT (ARITHMETIC-ERROR) ())
(DEFINE-CONDITION FLOATING-POINT-OVERFLOW (ARITHMETIC-ERROR) ())
(DEFINE-CONDITION FLOATING-POINT-UNDERFLOW (ARITHMETIC-ERROR) ())

(DEFINE-CONDITION PRINT-NOT-READABLE (ERROR) (OBJECT))
