;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements the compiler.

(IN-PACKAGE "EMACS-CL")

;;; TODO: `(QUOTE ,foo) -> `(LOAD-TIME-VALUE ,(MAKE-LOAD-FORM foo) T)

;;; (defun fac (n) (if (< n 2) 1 (* n (fac (1- n)))))
;;; (fac 100)
;;; 0.31 seconds

;;; (defun fib (n) (if (< n 2) 1 (+ (fib (1- n)) (fib (- n 2)))))
;;; (fib 22)
;;; 2.223 seconds

;;; (defun tak (x y z)
;;;   (if (not (< y x))
;;;       z
;;;       (tak (tak (1- x) y z) (tak (1- y) z x) (tak (1- z) x y))))
;;; (tak 18 12 6)
;;; 1.134 seconds

(defvar *compile-file-mode* nil
  "Indicates whether file compilation is in effect, and if so, which
   mode: :compile-time-too, :not-compile-time, or t (neither of the
   previous two, but still compiling a file).")

(defvar *compile-file-literals* nil
  "A table for literals found by COMPILE-FILE.")

(defvar *compile-file-forms* nil
  "Forms to evaluate before the one being compiled, in reverse.")

(defvar *compile-warnings* nil
  "Whether the compiler has seen a warning or an error.")
(defvar *compile-failure* nil
  "Whether one of them was more than a style warning.")

(defvar *literal-counter* 0)

;;; Literals in a compiled file are kept in global variables.  Their names
;;; must be unique across compiled files, including ones compiled in other
;;; Emacs sessions, or loading one file would clobber another's literals.
(defvar *compile-file-id* "")

(defvar *genreg-counter* 0)

(defvar *compile-memory-literals* nil
  "During COMPILE, a vector of the variable that will hold the vector of
literals, a list of the literals in reverse, and their number.")

(defun* COMPILE (name &optional definition
		     &aux *compile-warnings* *compile-failure*)
  (when (null definition)
    (setq definition (or (and (symbolp name) (MACRO-FUNCTION name))
			 (FDEFINITION name))))
  (cond
    ;; A generic function is dispatched through closette's own machinery;
    ;; recompiling its discriminating function would detach it from its
    ;; generic function object.
    ((generic-function-object-p definition)
     (cl:values (or name definition) nil nil))
    (t
     (let ((env nil))
       (when (INTERPRETED-FUNCTION-P definition)
	 (setq env (evaluator-environment (interp-fn-env definition))
	       definition (FUNCTION-LAMBDA-EXPRESSION definition)))
       (when (consp definition)
	 (setq definition (call-with-compiler-conditions
			   (lambda () (compile1 definition env))))))
     (when name
       (if (and (symbolp name) (MACRO-FUNCTION name))
	   (setf (MACRO-FUNCTION name) definition)
	 (setf (FDEFINITION name) definition)))
     (cl:values (or name definition) *compile-warnings* *compile-failure*))))

; .elc header for GNU Emacs 20.7:
;ELC^@^@^@
;;; Compiled by lars@nocrew.org on Sun Mar 21 10:33:13 2004
;;; from file /home/lars/src/emacs-cl/func.el
;;; in Emacs version 20.7.2
;;; with bytecomp version 2.56
;;; with all optimizations.

; .elc header for GNU Emacs 21.3:
;ELC^@^@^@
;;; Compiled by lars@nocrew.org on Sun Mar 21 10:01:44 2004
;;; from file /home/lars/src/emacs-cl/func.el
;;; in Emacs version 21.3.1
;;; with bytecomp version 2.85.4.1
;;; with all optimizations.

; .elc header for XEmacs 21.4:
;ELC^@^@^@
;;; compiled by lars@nocrew.org on Sun Mar 21 10:29:35 2004
;;; from file /home/lars/src/emacs-cl/func.el
;;; emacs version 21.4 (patch 6) "Common Lisp" XEmacs Lucid.
;;; bytecomp version 2.27 XEmacs; 2000-09-12.
;;; optimization is on.
;;; this file uses opcodes which do not exist in Emacs 19.

(cond
  ((eval-when-compile (eq (type-of (make-hash-table)) 'hash-table))
   (defmacro make-literal-table ()
     `(make-hash-table :test ',(if (featurep 'xemacs) 'equal 'EQUAL)))
   (defmacro get-literal (literal)
     `(gethash ,literal *compile-file-literals*))
   (defmacro put-literal (literal symbol)
     `(puthash ,literal ,symbol *compile-file-literals*))
   (defmacro remove-literal (literal)
     `(remhash ,literal *compile-file-literals*)))
  (t
   (defmacro make-literal-table ()
     `(list nil))
   (defmacro get-literal (literal)
     `(cdr (assq ,literal *compile-file-literals*)))
   (defmacro put-literal (literal symbol)
     `(push (cons ,literal ,symbol) *compile-file-literals*))
   (defmacro remove-literal (literal)
     `(setq *compile-file-literals*
            (assq-delete-all ,literal *compile-file-literals*)))))

(unless (fboundp 'assq-delete-all)
  (defun assq-delete-all (key alist)
    (delete* key alist :test 'eq :key 'car)))

(defun log-host-compiler-warning (string &optional position fill level)
  ;; Warnings would be about generated code.
  (when (eq level :error)
    (byte-compile--log-warning-for-byte-compile string position fill level)))

(defmacro with-host-compiler (&rest body)
  `(let ((byte-compile-warnings nil)
	 (byte-compile-log-warning-function #'log-host-compiler-warning))
     (with-host-errors ,@body)))

(defvar *condition-handler-alist*)

;;; COMPILE-FORM catches COMPILE-ERROR, so an error affects only the form in
;;; which it occurs.
(defun call-with-compiler-conditions (function)
  (cl-flet ((note-warning (condition)
	      (setq *compile-warnings* 'T)
	      (unless (TYPEP condition 'STYLE-WARNING)
		(setq *compile-failure* 'T)))
	    (note-error (condition)
	      (setq *compile-warnings* 'T
		    *compile-failure* 'T)
	      (let ((message (format "%s" (PRINC-TO-STRING condition))))
		(FORMAT *ERROR-OUTPUT* "~&; Error while compiling: ~A~%" message)
		(throw 'compile-error `(compiled-form-error ,message)))))
    (let ((*condition-handler-alist*
	   `((ERROR ,#'note-error ,@*condition-handler-alist*)
	     (WARNING ,#'note-warning ,@*condition-handler-alist*)
	     ,@*condition-handler-alist*)))
      (funcall function))))

(defun compiled-form-error (message)
  "The effect of a form that couldn't be compiled because of MESSAGE."
  (ERROR 'PROGRAM-ERROR))

(defun write-compile-file-body (in out print-p native-prefix)
  (let ((entry nil)
        (entry-index 0)
        (entry-forms 0)
        (eof (gensym)))
    (cl-labels
        ((finish-entry ()
           (WRITE-LINE (format ")\n(unwind-protect (%s) (fmakunbound '%s))" entry entry)
                       out)
           (setq entry nil entry-forms 0))
         (emit (form)
           ;; The native compiler goes through bytecode. Bound each load
           ;; function's body so large distributions fit that intermediate.
           (cond
            ((and native-prefix (eq (car-safe form) 'progn))
             (mapc #'emit (cdr form)))
            (t
             (when (and native-prefix (not entry))
               (setq entry (format "%s-%d" native-prefix (cl-incf entry-index)))
               (WRITE-LINE (format "(defun %s ()" entry) out))
             (WRITE-LINE (prin1-to-string form) out)
             (when (and entry (= (cl-incf entry-forms) 64))
               (finish-entry))))))
      (cl-do ((form (READ in nil eof) (READ in nil eof)))
          ((eq form eof))
        (when print-p
          (FORMAT T "~&;  ~S~%" (if (consp form) (car form) form)))
        (let* ((*compile-file-forms* nil)
               (compiled-form (call-with-compiler-conditions
			       (lambda () (compile2 form 0)))))
          (mapc #'emit (nreverse *compile-file-forms*))
          (emit compiled-form)))
      (when entry
        (finish-entry)))))

(cl:defun COMPILE-FILE (input-file
			&REST keys
			&KEY OUTPUT-FILE
			     (VERBOSE *COMPILE-VERBOSE*)
			     (PRINT *COMPILE-PRINT*)
			     EXTERNAL-FORMAT)
  (let* ((*PACKAGE* *PACKAGE*)
	 (*READTABLE* *READTABLE*)
	 (*COMPILE-FILE-PATHNAME* (MERGE-PATHNAMES input-file))
	 (*COMPILE-FILE-TRUENAME* (existing-file *COMPILE-FILE-PATHNAME*))
	 (output (apply #'COMPILE-FILE-PATHNAME input-file keys))
	 (*compile-warnings* nil)
	 (*compile-failure* nil)
	 (*compile-file-mode* :not-compile-time)
	 (*compile-file-literals* (make-literal-table))
	 (*compile-file-id* (new-compile-file-id))
         (work-directory (make-temp-file "emacs-cl-compile-" t))
         (work-source (expand-file-name "temp.el" work-directory))
         ;; Top-level lambdas need a native function body to be compiled.
         (native-prefix (when emacs-cl-native-compiler
                          (concat "--emacs-cl-load-" *compile-file-id*))))
    (unwind-protect
        (WITH-COMPILATION-UNIT ()
          (let ((coding-system-for-read 'no-conversion)
                (coding-system-for-write 'no-conversion)
                (print-escape-multibyte t))
            (WITH-OPEN-FILE (in *COMPILE-FILE-TRUENAME*)
              (when VERBOSE
                (FORMAT T "~&;Compiling ~A~%"
                        (NAMESTRING *COMPILE-FILE-PATHNAME*)))
              (WITH-OPEN-FILE (out work-source (kw DIRECTION) (kw OUTPUT))
                (WRITE-LINE ";;;; -*- mode: emacs-lisp; lexical-binding: t -*-"
                            out)
                (write-compile-file-body in out PRINT native-prefix)))
            (let ((compiled-file
                   (with-host-compiler
                    (cond
                      (emacs-cl-native-compiler
                       (emacs-cl-require-native-compiler)
                       (native-compile work-source
                                       (expand-file-name "temp.eln" work-directory)))
                      ((byte-compile-file work-source)
                       (byte-compile-dest-file work-source))))))
              (if compiled-file
                  (rename-file compiled-file
			       (NAMESTRING (physical-pathname output)) t)
                (setq *compile-failure* 'T)))))
      (delete-directory work-directory t))
    (cl:values (TRUENAME output) *compile-warnings* *compile-failure*)))



(defun genreg ()
  (prog1 (make-code-register (format "R%d" *genreg-counter*))
    (incf *genreg-counter*)))

;;; Lexical variables, local functions and temporaries of the compiled
;;; code all become Emacs Lisp lexical variables named by registers, so
;;; closures are the host's own.  Registers are unique within a top-level
;;; form.
(defvar *registers* (list (genreg)))
(defvar *next-register* nil)

(defvar *form-values* t
  "How many values the form being compiled should deliver: 0 when it's only
evaluated for effect, 1 when NVALS and MVALS don't matter, and t when they
must describe the values once the form is done.")

(defvar *tail-blocks* nil
  "Blocks for which the form being compiled is in a tail position, so that
returning from them takes no more than evaluating to the value.")

(defvar *function-id* nil
  "Identifies the function being compiled.")

(defun new-register ()
  (prog1
      (car *next-register*)
    (when (null (cdr *next-register*))
      (setf (cdr *next-register*) (list (genreg))))
    (setf *next-register* (cdr *next-register*))))

(defun lambda-expr-p (form)
  (and (consp form)
       (eq (car form) 'LAMBDA)))

(defmacro* with-fresh-context (&body body)
  `(let ((*next-register* *registers*)
	 (*tail-blocks* nil)
	 (*function-id* (list nil)))
     ,@body))

;; A variable or function of the evaluator, in place of a register.
(define-storage-layout evaluator-binding (cell))

(defun evaluator-binding-p (register)
  (vectorp register))

(defun compile1 (form &optional env)
  ;; Emacs may merge equal constants or copy them, so the code refers to its
  ;; literals through a variable.
  (let* ((native emacs-cl-native-compiler)
	 (variable (if native
		       (intern (format "--emacs-cl-literals-%d"
				       (incf *literal-counter*)))
		     (make-symbol "literals")))
	 (*compile-memory-literals* (vector variable nil 0))
         (code (compile2 form nil env))
	 (literals (vconcat (nreverse (aref *compile-memory-literals* 1))))
         (lexical-binding t))
    (cond
      (native
       ;; Emacs doesn't make native code of closures, so this variable can't
       ;; be lexical.
       (emacs-cl-require-native-compiler)
       (set variable literals)
       (with-host-compiler
	(if (eq (car-safe code) 'function)
	    (native-compile (second code))
	  (funcall (native-compile `(lambda () ,code))))))
      (t
       (funcall (with-host-compiler
		 (byte-compile `(lambda (,variable) ,code)))
		literals)))))

(defun emacs-cl-primitive-function-p (function)
  (and (subrp function)
       (not (and (fboundp 'subr-native-elisp-p)
                 (subr-native-elisp-p function)))))

(defun emacs-cl-host-call-target (name)
  (when (and (symbolp name) (fboundp name))
    (let ((function (symbol-function name)))
      (cond
       ((emacs-cl-primitive-function-p function)
        (intern (function-name function)))
       ((and (subrp function)
             (eq name (FIND-SYMBOL (symbol-name name) *cl-package*)))
        ;; A native function installed by COMPILE may have a generated
        ;; name with no global binding.  Standard host functions still
        ;; have their original Emacs Lisp definitions.
        (let ((host-name (intern-soft (subr-name function))))
          (when (and host-name (eq (symbol-function host-name) function))
            host-name)))))))

(defun compile2 (form &optional values env)
  (let ((*register-types* (make-hash-table :test 'eq)))
    (with-fresh-context
      (optimize-code (compile-form form (or env *global-environment*)
				   :values (or values 1))))))

(defconst +toplevel-forms+
  '(PROGN LOCALLY MACROLET SYMBOL-MACROLET EVAL-WHEN))

(defun set-single-value (code)
  "Make CODE, which delivers one value, say so in NVALS and MVALS."
  (cond
    ((null code)
     +one-value+)
    ((or (atom code) (eq (car code) 'quote))
     `(progn ,+one-value+ ,code))
    (t
     `(prog1 ,code ,+one-value+))))

(defun deliver-single-value (code)
  (if (eq *form-values* t) (set-single-value code) code))

(defun call-form-compiler (name args env)
  (let* ((entry (gethash name *form-compilers*))
	 (values *form-values*)
	 (*compile-file-mode*
	  (if (memq name +toplevel-forms+)
	      *compile-file-mode*
	    (when *compile-file-mode* t))))
    (if (car entry)
	(apply (cdr entry) env args)
      (let ((code (let ((*form-values* 1)
			(*tail-blocks* nil))
		    (apply (cdr entry) env args))))
	(if (eq values t) (set-single-value code) code)))))

(defun* compile-form (form &optional env &key (values 1) tail)
  (unless env
    (setq env *global-environment*))
  (let ((*form-values* values)
	(*tail-blocks* (when tail *tail-blocks*))
	(*body-next* nil))
    (catch 'compile-error
      (compile-form-1 form env))))

(defun arguments-match-p (args arity)
  "Whether a function with the given ARITY takes ARGS.  If it doesn't, the
error should happen at run time rather than in the host compiler."
  (and (<= (car arity) (length args))
       (or (eq (cdr arity) 'many) (<= (length args) (cdr arity)))))

(defun compile-form-1 (form env)
  (unless (and (consp form)
	       (symbolp (first form))
	       (gethash (first form) *form-compilers*))
    (setq form (cl:values (MACROEXPAND form env))))
  (cond
    ((atom form)
     (unless (eq *form-values* 0)
       (deliver-single-value
	(if (and (symbolp form) (not (KEYWORDP form)))
	    (compile-variable form env)
	  (compile-literal form env)))))
    ((lambda-expr-p (first form))
     (let* ((lexp (first form))
	    (vars (cadr lexp))
	    (args (rest form))
	    (*compile-file-mode* (when *compile-file-mode* t)))
       (if (and (listp (cdr (last vars)))
		(every #'symbolp vars)
		(notany #'lambda-list-keyword-p vars)
		(eq (length vars) (length args)))
	   (compile-form `(LET ,(MAPCAR #'list vars args) ,@(cddr lexp))
			 env :values *form-values* :tail t)
	 (let ((lambda (compile-lambda vars (cddr lexp) env))
	       (args (compile-forms args env)))
	   (if (arguments-match-p args (func-arity `(lambda ,(cadadr lambda))))
	       (call-code `(funcall ,lambda) args)
	     `(progn ,@args (ERROR 'PROGRAM-ERROR)))))))
    ((not (symbolp (first form)))
     (ERROR 'PROGRAM-ERROR))
    ((gethash (first form) *form-compilers*)
     (call-form-compiler (first form) (rest form) env))
    (t
     (let ((*compile-file-mode* (when *compile-file-mode* t)))
       (compile-funcall `(FUNCTION ,(first form)) (rest form) env form)))))

(defun compile-forms (args env)
  (mapcar (lambda (arg) (compile-form arg env)) args))

(defun* compile-body (forms env &key (values *form-values* values-p))
  "Compile FORMS to a list of forms, the last of which delivers VALUES.
Without VALUES, FORMS are the last thing to do in the form being compiled."
  (cond
    (*body-next*
     (let ((next (car *body-next*))
	   (*body-next* nil))
       (compile-segment forms next env)))
    ((null forms)
     (when (eq values t)
       (list (set-single-value nil))))
    (t
     (let ((result nil))
      (while (cdr forms)
	(let ((code (compile-form (pop forms) env :values 0)))
	  (when code
	    (push code result))))
      (push (compile-form (car forms) env :values values :tail (not values-p))
	    result)
      (nreverse result)))))

(defun host-symbol-p (symbol)
  "Whether the generated code can mention SYMBOL directly."
  (or (interned-p symbol)
      (not (or *compile-file-mode*
	       (and *compile-memory-literals* emacs-cl-native-compiler)))))

(defun compile-special-variable (var env)
  (if (host-symbol-p var)
      var
    `(symbol-value ,(compile-literal var env))))

(defun compile-variable (var env)
  (ecase (nth-value 0 (variable-information var env))
    ((:special nil)
     (compile-special-variable var env))
    (:lexical
     (let ((register (lexical-value var env)))
       (if (evaluator-binding-p register)
	   `(cdr ,(compile-literal (evaluator-binding-cell register) env))
	 register)))
    (:constant
     (let ((value (symbol-value var)))
       (if (or (numberp value) (symbolp value) (CHARACTERP value))
	   (compile-literal value env)
	 (compile-special-variable var env))))))



(defun new-compile-file-id ()
  (substring (md5 (format "%s %s %s" (emacs-pid) (float-time) (random))) 0 10))

(defun compile-load-time-value (form env &optional read-only-p)
  (if *compile-file-mode*
      (let ((symbol (intern (format "--emacs-cl-load-time-%s-%d" *compile-file-id*
				    (incf *literal-counter*)))))
	(push `(setq ,symbol ,(compile-form form nil)) *compile-file-forms*)
	symbol)
      (compile-literal (eval-with-env form nil) env)))

(defun compile-literal (literal env)
  (cond
    ((null literal)
     nil)
    (*compile-file-mode*
     (or (get-literal literal)
         (and (symbolp literal)
	      (interned-p literal)
	      `(quote ,literal))
	 (and (consp literal)
	      (dumpable-literal-tree-p literal)
	      `(quote ,literal))
         (and (consp literal) (make-file-list-literal literal env))
	 (make-file-literal literal env)))
    ((and *compile-memory-literals*
          (not (or (numberp literal)
                   (and (symbolp literal)
                        (or (not emacs-cl-native-compiler) (interned-p literal))))))
     (let ((index (aref *compile-memory-literals* 2)))
       (aset *compile-memory-literals* 1 (cons literal (aref *compile-memory-literals* 1)))
       (aset *compile-memory-literals* 2 (1+ index))
       `(aref ,(aref *compile-memory-literals* 0) ,index)))
    ((or (consp literal) (symbolp literal))
     `(quote ,literal))
    (t
     literal)))

;;; Such a tree can be written to the compiled file as a quoted constant
;;; directly; anything else goes through MAKE-LOAD-FORM, one cons at a time.
(defun dumpable-literal-tree-p (object)
  "Whether OBJECT is a tree, without circular or shared structure, whose
leaves all read back as equal objects."
  (let ((seen (make-hash-table :test 'eq))
	(todo (list object))
	(ok t))
    (while (and ok todo)
      (let ((x (pop todo)))
	(cond
	  ((consp x)
	   (if (gethash x seen)
	       (setq ok nil)
	     (puthash x t seen)
	     (push (car x) todo)
	     (push (cdr x) todo)))
	  ((or (null x) (numberp x) (stringp x) (CHARACTERP x)
	       (and (symbolp x) (interned-p x))))
	  (t
	   (setq ok nil)))))
    ok))

(defun dumpable-element-p (object)
  "Whether OBJECT, as an element of a vector, reads back as an equal object."
  (cond
    ((symbolp object)	(interned-p object))
    ((consp object)	(dumpable-literal-tree-p object))
    ((vectorp object)	(every #'dumpable-element-p object))
    (t			t)))

(defun make-file-list-literal (literal env)
  ;; DEFINE-PACKAGE expansions can contain long lists of symbols.
  ;; Emit cells from the tail up so compiling an initializer never
  ;; recurses down the entire spine. The literal table retains sharing.
  (let ((seen (make-hash-table :test 'eq))
        (tail literal)
        (cells nil))
    (while (and (consp tail)
                (let ((head (car tail)))
                  (or (symbolp head) (numberp head) (stringp head)))
                (not (get-literal tail))
                (not (gethash tail seen)))
      (puthash tail t seen)
      (push tail cells)
      (setq tail (cdr tail)))
    (when (and cells (or (atom tail) (get-literal tail)))
      (dolist (cell cells)
        (make-file-literal cell env))
      (get-literal literal))))

(defun make-file-literal (literal env)
  (let ((symbol (intern (format "--emacs-cl-literal-%s-%d" *compile-file-id*
				(incf *literal-counter*)))))
    (put-literal literal symbol)
    (MULTIPLE-VALUE-BIND (load-form init-form)
	;; There can be no user-defined methods for these.
	(if (or (symbolp literal) (consp literal) (stringp literal)
		(numberp literal))
	    (built-in-make-load-form literal env)
	  (MAKE-LOAD-FORM literal env))
      (cond
	((not (eq load-form literal))
	 (push `(setq ,symbol ,(compile-form load-form env))
	       *compile-file-forms*)
	 ;; An absent initializer has no load-time operation to emit.
	 (when init-form
	   (push (compile-form init-form env) *compile-file-forms*))
	 symbol)
	((and (vectorp literal)
	      (not (every #'dumpable-element-p literal)))
	 (push `(setq ,symbol
		      (vector ,@(mapcar (lambda (x) (compile-literal x env))
					literal)))
	       *compile-file-forms*)
	 symbol)
	(t
	 (remove-literal literal)
	 literal)))))

(defun built-in-make-load-form (form &optional env)
  (cl:values nil)
  (cond
    ((null form)
     nil)
    ((or (NUMBERP form) (CHARACTERP form) (SIMPLE-VECTOR-P form)  (subrp form)
	 (stringp form) (bit-vector-p form) (byte-code-function-p form))
     form)
    ((symbolp form)
     (cond
       ((get form 'setf-accessor)
	`(setf-function-name (QUOTE ,(get form 'setf-accessor))))
       ((SYMBOL-PACKAGE form)
	`(INTERN ,(SYMBOL-NAME form) ,(PACKAGE-NAME (SYMBOL-PACKAGE form))))
       (t
	`(MAKE-SYMBOL ,(SYMBOL-NAME form)))))
    ((PACKAGEP form)
     `(FIND-PACKAGE ,(PACKAGE-NAME form)))
    ;; TODO: RANDOM-STATE
    ((consp form)
     (if (and (ok-for-file-literal-p (car form))
	      (ok-for-file-literal-p (cdr form)))
         (cl:values `(cons (QUOTE ,(car form)) (QUOTE ,(cdr form))))
	 (cl:values
	  '(cons (QUOTE nil) (QUOTE nil))
	  `(LET ((form (QUOTE ,form)))
	    (setcar form (QUOTE ,(car form)))
	    (setcdr form (QUOTE ,(cdr form)))))))
;;     ((and (bit-vector-p form)
;; 	  (not (featurep 'xemacs)))
;;      ;; There's a bug in GNU Emacs (20.7 and 21.3).  Bit vectors
;;      ;; printed to a source file and then byte-compiled can make the
;;      ;; compiled file unloadable due to error in the #& syntax.
;;	;; RESOLVED: Bind coding-system-for-write and coding-system-for-read
;;	;; to 'no-conversion.
;;      `(READ-FROM-STRING ,(PRIN1-TO-STRING form)))
    ((VECTORP form)
     (COPY-SEQ form))
    ((ARRAYP form)
     ;; Just dump the raw vector.
     form)
    ((HASH-TABLE-P form)
     `(LET ((table (MAKE-HASH-TABLE ,(kw TEST)
				    (QUOTE ,(HASH-TABLE-TEST form)))))
        (DOLIST (cons (QUOTE
		       ,(let ((result nil))
			  (MAPHASH (lambda (k v) (push (cons k v) result))
				   form)
			  result)))
	  (SETF (GETHASH (CAR cons) table) (CDR cons)))
       table))
    ((PATHNAMEP form)
     ;; Just dump the raw vector.
     form)
    ((and (INTERPRETED-FUNCTION-P form)
	  (eq (interp-fn-env form) *global-environment*))
     (compile1 (interp-fn-lambda-exp form)))
    (t
     (ERROR "~S is not an exteralizable object." form))))

(defun ok-for-file-literal-p (object)
  (or (stringp object)
      (null object)))
;;    (and (symbolp object)
;; 	   (interned-p object))))

(defvar *form-compilers* (make-hash-table)
  "Maps operators to (MULTIPLE-VALUES-P . FUNCTION).")

(defmacro define-compiler (operator lambda-list env &rest body)
  "Define how to compile forms with OPERATOR, which delivers one value."
  `(define-compiler-1 nil ,operator ,lambda-list ,env ,@body))

(defmacro define-values-compiler (operator lambda-list env &rest body)
  "Like define-compiler, but BODY follows *FORM-VALUES* by itself."
  `(define-compiler-1 t ,operator ,lambda-list ,env ,@body))

(defvar *arithmetic-compilers* nil
  "Compilers for operators whose symbols POPULATE-PACKAGES provides.")

(defmacro define-compiler-1 (values-p operator lambda-list env &rest body)
  (let ((entry `(cons ,values-p
		      (function* (lambda (,env ,@lambda-list) ,@body)))))
    (if (stringp operator)
	`(push (cons ,operator ,entry) *arithmetic-compilers*)
      `(puthash ',operator ,entry *form-compilers*))))

(defun restore-binding (symbol value)
  (if (eq value unbound)
      (makunbound symbol)
    (set symbol value)))

(defmacro with-binding (symbol value &rest body)
  "Bind a dynamic variable that isn't known by name to the host compiler."
  (let ((old (make-symbol "old"))
	(new (make-symbol "new")))
    `(let ((,new ,value)
	   (,old (if (boundp ,symbol) (symbol-value ,symbol) unbound)))
       (unwind-protect
	   (progn (set ,symbol ,new) ,@body)
	 (restore-binding ,symbol ,old)))))

;;; A scope is compiled to a list of steps, each of which wraps the rest
;;; of the scope:
;;;   (:let REGISTER CODE)      bind a lexical variable
;;;   (:special SYMBOL CODE)    bind a dynamic variable
;;;   (:effect CODE)            evaluate CODE

(defun bind-variable (var env decls)
  "Add a binding of VAR to ENV.  Return the new environment and the register
for VAR, or nil if the binding is dynamic."
  (unless (and var (symbolp var))
    (ERROR 'PROGRAM-ERROR))
  (let ((new-env (augment-environment
		  env :variable (list var)
		  :declare (binding-declarations (list var) decls))))
    (cl:values new-env
	       (when (lexical-variable-p var new-env)
		 (let ((register (new-register))
		       (type (declared-variable-type var decls new-env)))
		   (when type
		     (puthash register type *register-types*))
		   (set-lexical-value var new-env register))))))

(defun declared-variable-type (var decls env)
  "The type of VAR in terms of cl-optimize.el, if DECLS tell."
  (cl-loop for (kind . arguments) in decls
	   for (type . vars) = (if (eq kind 'TYPE)
				   arguments
				 (cons kind arguments))
	   thereis (and (memq var vars)
			(not (memq kind '(SPECIAL IGNORE IGNORABLE DYNAMIC-EXTENT
					  OPTIMIZE FTYPE INLINE NOTINLINE)))
			(declared-register-type type env))))

(defun binding-step (var register code)
  (if register
      `(:let ,register ,code)
    `(:special ,var ,code)))

(defun wrap-steps (steps body env)
  "Wrap the list of forms BODY in STEPS, and return a list of forms."
  (dolist (step (reverse steps) body)
    (cl-destructuring-bind (kind arg &optional code) step
      (setq body
	    (cl-ecase kind
	      (:effect
	       (cons arg body))
	      (:let
	       (if (and (eq (car-safe (car body)) 'let*) (null (cdr body)))
		   `((let* ((,arg ,code) ,@(cadar body)) ,@(cddar body)))
		 `((let* ((,arg ,code)) ,@body))))
	      (:special
	       (cond
		 ((host-symbol-p arg)
		  ;; The host only has to know when it compiles this binding.
		  (internal--define-uninitialized-variable arg)
		  `((let ((,arg ,code)) ,@body)))
		 (t
		  `((with-binding ,(compile-literal arg env) ,code
		      ,@body))))))))))

(defun body-form (body)
  (if (null (cdr body))
      (car body)
      `(progn ,@body)))

(defun pure-code-p (code)
  "Whether CODE does the same whenever it's evaluated."
  (or (numberp code) (stringp code) (null code) (eq (car-safe code) 'quote)))

(defun simple-code-p (code)
  (or (atom code) (eq (car code) 'quote)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;;; Functions

(defun compile-lambda (lambda-list forms env)
  "Compile a lambda expression to a host lambda expression."
  (let ((*function-id* (list nil))
	(*form-values* t)
	(*tail-blocks* nil)
	(*body-next* nil)
	(allow-other-keys (memq '&ALLOW-OTHER-KEYS lambda-list))
	(key-p (memq '&KEY lambda-list))
	(arguments nil)			;host lambda list, reversed
	(optional-p nil)
	(rest nil)			;register for the remaining arguments
	(rest-p nil)
	(checked nil)
	(steps nil))
    (MULTIPLE-VALUE-BIND (body decls doc) (parse-body forms t)
      (cl-labels
	  ((bind (var code)
	     (MULTIPLE-VALUE-BIND (new-env register) (bind-variable var env decls)
	       (setq env new-env)
	       (push (binding-step var register code) steps)))
	   (bind-argument (var)
	     (MULTIPLE-VALUE-BIND (new-env register) (bind-variable var env decls)
	       (setq env new-env)
	       (unless register
		 (setq register (new-register))
		 (push (binding-step var nil register) steps))
	       (push register arguments)))
	   (need-rest ()
	     (unless rest
	       (setq rest (new-register))
	       (push '&rest arguments)
	       (push rest arguments)))
	   (check ()
	     ;; All arguments but keywords have been taken from REST.
	     (unless checked
	       (setq checked t)
	       (cond
		 (key-p
		  (need-rest)
		  (push `(:effect
			  (when ,rest
			    (check-keyword-arguments
			     ,rest
			     ,(if allow-other-keys
				  t
				(compile-literal (lambda-list-keys lambda-list)
						 env)))))
			steps))
		 ((and rest (not rest-p))
		  (push `(:effect (when ,rest (ERROR 'PROGRAM-ERROR))) steps))))))
	(do-lambda-list (((key var) default supp) kind lambda-list)
	  (cl-case kind
	    (:required
	     (bind-argument var))
	    (&OPTIONAL
	     (cond
	       ((or rest default supp)
		(need-rest)
		(let ((init (compile-form default env))
		      (supplied (when supp (new-register))))
		  (when supp
		    (push `(:let ,supplied (if ,rest 'T nil)) steps))
		  (bind var `(if ,rest (pop ,rest) ,init))
		  (when supp
		    (bind supp supplied))))
	       (t
		(unless optional-p
		  (setq optional-p t)
		  (push '&optional arguments))
		(bind-argument var))))
	    (&REST
	     (setq rest-p t)
	     (cond
	       (rest
		(bind var rest))
	       (key-p
		(need-rest)
		(bind var rest))
	       (t
		(push '&rest arguments)
		(bind-argument var))))
	    (&KEY
	     (check)
	     (let ((init (compile-form default env))
		   (tail (new-register)))
	       (push `(:let ,tail (find-keyword-argument
				   ,(compile-literal key env) ,rest))
		     steps)
	       (bind var `(if ,tail (cadr ,tail) ,init))
	       (when supp
		 (bind supp `(if ,tail 'T nil)))))
	    (&AUX
	     (check)
	     (bind var (compile-form default env)))
	    (t
	     (ERROR 'PROGRAM-ERROR))))
	(check)
	(setq env (augment-environment env :declare decls))
	(setq body (wrap-steps (nreverse steps) (compile-body body env) env)))
      `(function
	(lambda ,(nreverse arguments)
	  ,@(when doc `(,doc))
	  ,@(cl-loop for decl in decls
		     when (eq (first decl) 'INTERACTIVE)
		     collect `(interactive ,@(rest decl)))
	  ,@body)))))

(defun constant-function-name-p (object)
  (and (consp object)
       (memq (first object) '(QUOTE FUNCTION))
       (or (symbolp (second object))
	   (setf-name-p (second object)))))

(defvar *multiple-value-functions*
  '(APPLY APROPOS ARRAY-DISPLACEMENT BREAK CALL-METHOD CALL-NEXT-METHOD CERROR
    CEILING COMPILE COMPILE-FILE CONTINUE DECODE-FLOAT DECODE-UNIVERSAL-TIME
    DESCRIBE DESCRIBE-OBJECT DISASSEMBLE DRIBBLE ED ENSURE-DIRECTORIES-EXIST
    ERROR EVAL FCEILING FFLOOR
    FIND-SYMBOL FLOOR FROUND FTRUNCATE FUNCALL FUNCTION-LAMBDA-EXPRESSION
    GET-DECODED-TIME GET-MACRO-CHARACTER GET-PROPERTIES GET-SETF-EXPANSION
    GETHASH INSPECT INTEGER-DECODE-FLOAT INTERN INVOKE-DEBUGGER INVOKE-RESTART
    INVOKE-RESTART-INTERACTIVELY MACROEXPAND MACROEXPAND-1 MAKE-LOAD-FORM
    MAKE-LOAD-FORM-SAVING-SLOTS MUFFLE-WARNING NO-APPLICABLE-METHOD
    NO-NEXT-METHOD PARSE-INTEGER PARSE-NAMESTRING PPRINT PPRINT-DISPATCH
    READ-FROM-STRING READ-LINE RENAME-FILE ROOM ROUND SIGNAL SLOT-MISSING
    SLOT-UNBOUND STORE-VALUE SUBTYPEP TRUNCATE USE-VALUE VALUES VALUES-LIST WARN)
  "Standard functions that needn't return exactly one value.")

(defvar *single-value-functions* (make-hash-table :test 'eq)
  "The other standard functions.")

(defun prepare-compiler ()
  "Do what has to wait until POPULATE-PACKAGES is done."
  ;; Compiling a form takes about as long as evaluating it this many times.
  (setq evaluator-compilation-threshold 50)
  (cl-loop for (name . entry) in *arithmetic-compilers*
	   do (puthash (FIND-SYMBOL name *cl-package*) entry *form-compilers*))
  (dolist (symbol (package-external-symbols *cl-package*))
    (unless (memq symbol *multiple-value-functions*)
      (puthash symbol t *single-value-functions*))))

(defun single-value-function-p (name)
  (gethash name *single-value-functions*))

(defun call-code (operator args &optional single-value-p)
  "Code to call OPERATOR, a list of forms, with the compiled ARGS."
  (cond
    ((not (eq *form-values* t))
     `(,@operator ,@args))
    (single-value-p
     (set-single-value `(,@operator ,@args)))
    ;; A function that says nothing about its values returns one.
    ((every #'simple-code-p args)
     `(progn ,+one-value+ (,@operator ,@args)))
    (t
     `(,@operator ,@(butlast args)
		  ,(let ((last (car (last args))))
		     (if (simple-code-p last)
			 `(progn ,+one-value+ ,last)
		       `(prog1 ,last ,+one-value+)))))))

(defun compile-funcall (fn args env &optional form)
  "Compile a call to the function that FN evaluates to.  FORM is the
whole form, if compiler macros should see it."
  (let* ((name (when (constant-function-name-p fn) (second fn)))
	 (accessor (and name (= (length args) 1)
			(gethash name *structure-accessors*)))
	 (global-p (eq (car-safe fn) 'QUOTE))
	 (localp (and name (not global-p)
		      (nth-value 1 (function-information name env))))
	 (macro (when (and form name (not localp) (not (notinline-p name env)))
		  (COMPILER-MACRO-FUNCTION name env)))
	 (expansion (if macro
			(FUNCALL *MACROEXPAND-HOOK* macro form env)
		      form)))
    (cond
      ((not (eq form expansion))
       (compile-form expansion env :values *form-values* :tail t))
      ((and accessor form (not localp) (not (notinline-p name env)))
       (compile-form `(structure-ref ,@args ,@accessor) env
		     :values *form-values*))
      (t
       (let ((args (compile-forms args env))
	    target)
	(cond
	  ((null name)
	   (call-code `(funcall ,(compile-callable fn env)) args))
	  (localp
	   (let ((register (lexical-function name env)))
	     (if (evaluator-binding-p register)
		 `(FUNCALL (cdr ,(compile-literal
				  (evaluator-binding-cell register) env))
			   ,@args)
	       (call-code `(funcall ,register) args))))
	  ((setf-name-p name)
	   (call-code `(funcall ,(compile-literal
				  (setf-function-name (second name)) env))
		      args))
	  ((not (symbolp name))
	   (call-code `(funcall ,(compile-callable fn env)) args))
	  ((setq target (emacs-cl-host-call-target name))
	   (cond
	     ((not (arguments-match-p args (func-arity target)))
	      `(progn ,@args (ERROR 'PROGRAM-ERROR)))
	     ((emacs-cl-primitive-function-p (symbol-function target))
	      (deliver-single-value `(,target ,@args)))
	     ;; Standard functions are subrs too when the runtime is native
	     ;; code, and may have several values.
	     (t
	      (call-code `(,target) args (single-value-function-p name)))))
	  ((host-symbol-p name)
	   (call-code `(,name) args (single-value-function-p name)))
	  (t
	   (call-code `(funcall ,(compile-literal name env)) args))))))))

(defun callable-function (fn)
  "A function that the host can call like the function designator FN."
  (cond
    ((or (byte-code-function-p fn) (subrp fn))
     fn)
    ((INTERPRETED-FUNCTION-P fn)
     (let ((code (interp-fn-code fn)))
       (if (functionp code)
	   code
	 (lambda (&rest args)
	   (call-interpreted-function fn args)))))
    ((host-lambda-p fn)
     fn)
    (t
     (callable-function (designated-function fn)))))

(defun compile-callable (fn env)
  "Code for a function that the host can call."
  (let* ((name (and (constant-function-name-p fn) (second fn)))
	 (code (if (and name (symbolp name)
			(or (eq (first fn) 'QUOTE)
			    (not (nth-value 1 (function-information name env)))))
		   (compile-literal name env)
		 (compile-form fn env))))
    (cond
      ((and name (symbolp name))
       code)
      ((and (eq (car-safe code) 'function) (eq (car-safe (second code)) 'lambda))
       code)
      ((symbolp code)
       `(if (or (byte-code-function-p ,code) (subrp ,code))
	    ,code
	  (callable-function ,code)))
      ((eq (car code) 'quote)
       `(callable-function ,code))
      (t
       (let ((register (new-register)))
	 `(let ((,register ,code))
	    (if (or (byte-code-function-p ,register) (subrp ,register))
		,register
	      (callable-function ,register))))))))

(define-values-compiler FUNCALL (fn &rest args) env
  (when (and (eq (car-safe fn) 'FUNCTION) (lambda-expr-p (second fn)))
    (setq fn (second fn)))
  (cond
    ((lambda-expr-p fn)
     (compile-form `(,fn ,@args) env :values *form-values* :tail t))
    (t
     (compile-funcall fn args env
		      (when (constant-function-name-p fn)
			`(FUNCALL ,fn ,@args))))))

(define-values-compiler APPLY (fn &rest args) env
  (when (null args)
    (ERROR 'PROGRAM-ERROR))
  (let ((fn (compile-callable fn env)))
    (call-code `(apply ,fn) (compile-forms args env))))

(define-compiler FUNCTION (name) env
  (if (lambda-expr-p name)
      (compile-lambda (cadr name) (cddr name) env)
      (cond
	((nth-value 1 (function-information name env))
	 (let ((register (lexical-function name env)))
	   (if (evaluator-binding-p register)
	       `(cdr ,(compile-literal (evaluator-binding-cell register) env))
	     register)))
	((or (symbolp name) (setf-name-p name))
	 `(FDEFINITION ,(compile-literal name env)))
	(t
	 (not-function-name-error name)))))

(defun compile-local-function (fn env)
  (cl-destructuring-bind (name lambda-list &rest forms) fn
    (MULTIPLE-VALUE-BIND (body decls doc) (parse-body forms t)
      (compile-lambda lambda-list
		      `(,@(when doc `(,doc))
			(DECLARE ,@decls)
			(BLOCK ,(function-block-name name) ,@body))
		      env))))

(define-values-compiler FLET (fns &rest forms) env
  (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
    (let ((new-env (augment-environment env :function (mapcar #'first fns)
					:declare decls))
	  (bindings nil))
      (dolist (fn fns)
	(let ((reg (new-register)))
	  (set-lexical-function (first fn) new-env reg)
	  (push `(,reg ,(compile-local-function fn env)) bindings)))
      `(let ,(nreverse bindings) ,@(compile-body body new-env)))))

(define-values-compiler LABELS (fns &rest forms) env
  (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
    (let ((new-env (augment-environment env :function (mapcar #'first fns)))
	  (registers nil))
      (dolist (fn fns)
	(push (set-lexical-function (first fn) new-env (new-register))
	      registers))
      `(let ,registers
	 (setq ,@(mapcan (lambda (fn)
			   (list (lexical-function (first fn) new-env)
				 (compile-local-function fn new-env)))
			 fns))
	 ,@(compile-body body (augment-environment new-env :declare decls))))))


;;; Arithmetic

;;; Ratios and complex numbers are vectors.  For all other numbers the host
;;; operators do the right thing, so only the vectors need a generic function.
;;; cl-optimize.el removes the tests that it knows the outcome of.

(defun call-with-simple-codes (function codes)
  "Call FUNCTION with a list of CODES, or registers for those that aren't simple.
Return its value, code that may mention them more than once, in a scope for the
registers."
  (let ((bindings nil)
	(rest codes)
	(simple nil))
    (while rest
      (let ((code (pop rest)))
	(cond
	  ((or (pure-code-p code)
	       ;; The code that follows might change a variable.
	       (and (symbolp code) (cl-every #'simple-code-p rest)))
	   (push code simple))
	  (t
	   (let ((register (new-register)))
	     (push (list register code) bindings)
	     (push register simple))))))
    (let ((code (funcall function (nreverse simple))))
      (if bindings
	  `(let* ,(nreverse bindings) ,code)
	code))))

(defmacro with-simple-codes (names codes &rest body)
  "Bind NAMES to CODES, evaluated once.  BODY makes the code to use them."
  `(call-with-simple-codes
    (lambda (codes) (cl-destructuring-bind ,names codes ,@body))
    ,codes))

(defun test-codes (test codes)
  "Code to check if all of CODES pass TEST."
  (let ((tests (cl-loop for code in codes
			unless (and (numberp code) (funcall test code))
			collect (list test code))))
    (if (cdr tests) `(and ,@tests) (or (car tests) t))))

(defun compile-operation (host generic args env)
  (let ((codes (compile-forms args env)))
    (with-simple-codes (a b) codes
      `(if ,(test-codes 'numberp (list a b))
	   ,(cond
	      ((and (eq host '+) (eq b 1))  `(1+ ,a))
	      ((and (eq host '+) (eq b -1)) `(1- ,a))
	      ((and (eq host '-) (eq b 1))  `(1- ,a))
	      (t			    `(,host ,a ,b)))
	 (,generic ,a ,b)))))

(defmacro define-arithmetic-compiler (operator host generic)
  `(define-values-compiler ,operator (&rest args) env
     (cond
       ((= (length args) 2)
	(deliver-single-value
	 (compile-operation ',host ',generic args env)))
       ((> (length args) 2)
	(compile-form (list (INTERN ,operator *cl-package*)
			    (cons (INTERN ,operator *cl-package*)
				  (butlast args))
			    (car (last args)))
		      env :values *form-values*))
       (t
	(compile-funcall (list 'FUNCTION (INTERN ,operator *cl-package*))
			 args env)))))

(define-arithmetic-compiler "+" + binary+)
(define-arithmetic-compiler "*" * binary*)
(define-arithmetic-compiler "-" - binary-)

(define-compiler "1+" (arg) env
  (compile-operation '+ 'binary+ `(,arg 1) env))

(define-compiler "1-" (arg) env
  (compile-operation '+ 'binary+ `(,arg -1) env))

(defmacro greater-than (x y)
  `(binary< ,y ,x))

(defmacro greater-than-or-equal (x y)
  `(binary<= ,y ,x))

(defmacro not-equal (x y)
  `(not (binary= ,x ,y)))

(defmacro define-comparison-compiler (operator host generic)
  `(define-values-compiler ,operator (&rest args) env
     (cond
       ((= (length args) 2)
	(deliver-truth (compile-operation ',host ',generic args env)))
       (t
	(compile-funcall (list 'FUNCTION (INTERN ,operator *cl-package*))
			 args env)))))

(defmacro define-inline-compiler (operator arity lambda-list &rest body)
  "Compile calls to OPERATOR that have ARITY arguments inline.  BODY makes the
code for its value from simple codes for the arguments, bound to LAMBDA-LIST."
  `(define-values-compiler ,operator (&rest args) env
     (if (/= (length args) ,arity)
	 (compile-funcall '(FUNCTION ,operator) args env)
       (deliver-single-value
	(with-simple-codes ,lambda-list (compile-forms args env) ,@body)))))

(defmacro define-inline-predicate-compiler (operator arity lambda-list &rest body)
  "Like define-inline-compiler, but BODY's code has a truth value of the host."
  `(define-values-compiler ,operator (&rest args) env
     (if (/= (length args) ,arity)
	 (compile-funcall '(FUNCTION ,operator) args env)
       (deliver-truth
	(with-simple-codes ,lambda-list (compile-forms args env) ,@body)))))

(define-inline-predicate-compiler ZEROP 1 (x)
  `(if (numberp ,x) (= ,x 0) (ZEROP ,x)))
(define-inline-predicate-compiler PLUSP 1 (x)
  `(if (numberp ,x) (> ,x 0) (PLUSP ,x)))
(define-inline-predicate-compiler MINUSP 1 (x)
  `(if (numberp ,x) (< ,x 0) (MINUSP ,x)))
(define-inline-predicate-compiler EVENP 1 (x)
  `(if (integerp ,x) (eq (logand ,x 1) 0) (EVENP ,x)))
(define-inline-predicate-compiler ODDP 1 (x)
  `(if (integerp ,x) (eq (logand ,x 1) 1) (ODDP ,x)))

(define-inline-compiler LOGAND 2 (x y)
  `(if ,(test-codes 'integerp (list x y)) (logand ,x ,y) (LOGAND ,x ,y)))
(define-inline-compiler LOGIOR 2 (x y)
  `(if ,(test-codes 'integerp (list x y)) (logior ,x ,y) (LOGIOR ,x ,y)))
(define-inline-compiler LOGXOR 2 (x y)
  `(if ,(test-codes 'integerp (list x y)) (logxor ,x ,y) (LOGXOR ,x ,y)))
(define-inline-compiler ASH 2 (x y)
  `(if ,(test-codes 'integerp (list x y)) (ash ,x ,y) (ASH ,x ,y)))

(define-inline-compiler MAX 2 (x y)
  `(if ,(test-codes 'numberp (list x y)) (if (< ,x ,y) ,y ,x) (MAX ,x ,y)))
(define-inline-compiler MIN 2 (x y)
  `(if ,(test-codes 'numberp (list x y)) (if (< ,y ,x) ,y ,x) (MIN ,x ,y)))

(defun division-test-code (x y)
  "Code to check that X and Y are integers, and Y isn't zero."
  `(and ,(test-codes 'integerp (list x y))
	,@(unless (and (integerp y) (/= y 0)) `((not (eq ,y 0))))))

(define-inline-compiler MOD 2 (x y)
  `(if ,(division-test-code x y) (mod ,x ,y) (MOD ,x ,y)))
(define-inline-compiler REM 2 (x y)
  `(if ,(division-test-code x y) (% ,x ,y) (REM ,x ,y)))

(defun compile-division (name host remainder args env)
  "Compile a call to the function NAME.  For integers, the HOST function makes
the quotient, and the function REMAINDER the remainder."
  (if (/= (length args) 2)
      (compile-funcall `(FUNCTION ,name) args env)
    (with-simple-codes (x y) (compile-forms args env)
      `(if ,(division-test-code x y)
	   ,(if (eq *form-values* t)
		`(prog1 (,host ,x ,y)
		   (setq mvals (list (,remainder ,x ,y)) nvals 2))
	      `(,host ,x ,y))
	 (,name ,x ,y)))))

(define-values-compiler FLOOR (&rest args) env
  (compile-division 'FLOOR 'floor 'mod args env))
(define-values-compiler TRUNCATE (&rest args) env
  (compile-division 'TRUNCATE '/ '% args env))

;;; Arrays, structures and characters

(defun tag-test-code (x tag)
  "Code to check that X is a vector for the type that the code TAG names."
  `(and (vectorp ,x) (eq (aref ,x 0) ,tag)))

(defun after-tag-code (index)
  "Code for the place that the element at INDEX has in a host vector."
  (if (integerp index) (1+ index) `(1+ ,index)))

(defun natural-test-code (index)
  (if (and (integerp index) (>= index 0)) t `(<= 0 ,index)))

(define-inline-compiler AREF 2 (array index)
  `(if (and ,(tag-test-code array ''SIMPLE-VECTOR) ,(natural-test-code index))
       (aref ,array ,(after-tag-code index))
     (AREF ,array ,index)))
(define-inline-compiler ASET 3 (object array index)
  `(if (and ,(tag-test-code array ''SIMPLE-VECTOR) ,(natural-test-code index))
       (aset ,array ,(after-tag-code index) ,object)
     (ASET ,object ,array ,index)))
(define-inline-compiler SVREF 2 (vector index)
  `(if ,(natural-test-code index)
       (aref ,vector ,(after-tag-code index))
     (SVREF ,vector ,index)))
(define-inline-compiler SET-SVREF 3 (object vector index)
  `(if ,(natural-test-code index)
       (aset ,vector ,(after-tag-code index) ,object)
     (SET-SVREF ,object ,vector ,index)))
(define-inline-compiler LENGTH 1 (sequence)
  `(if (listp ,sequence) (length ,sequence) (LENGTH ,sequence)))

(define-inline-compiler structure-ref 3 (object index name)
  `(if ,(tag-test-code object name)
       (aref ,object ,index)
     (structure-ref ,object ,index ,name)))
(define-inline-compiler structure-set 4 (object index name value)
  `(if ,(tag-test-code object name)
       (aset ,object ,index ,value)
     (structure-set ,object ,index ,name ,value)))

(define-inline-compiler CHAR-CODE 1 (char)
  `(if ,(tag-test-code char ''CHARACTER) (aref ,char 1) (CHAR-CODE ,char)))
(define-inline-compiler CHAR 2 (string index)
  `(if (stringp ,string)
       (vector 'CHARACTER (aref ,string ,index))
     (CHAR ,string ,index)))
(define-inline-compiler SCHAR 2 (string index)
  `(if (stringp ,string)
       (vector 'CHARACTER (aref ,string ,index))
     (SCHAR ,string ,index)))

(defun constant-character-code (form)
  "The code of the character that FORM is or quotes, or nil."
  (when (eq (car-safe form) 'QUOTE)
    (setq form (second form)))
  (when (CHARACTERP form)
    (CHAR-CODE form)))

(defun compile-character-test (args otherwise env)
  "Compile a comparison of two arguments, one of which is a constant character.
The function OTHERWISE makes the code for an object that isn't a character."
  (let ((code (cl-some #'constant-character-code args))
	(other (if (constant-character-code (first args))
		   (second args)
		 (first args))))
    (with-simple-codes (x) (list (compile-form other env))
      `(if ,(tag-test-code x ''CHARACTER)
	   (eq (aref ,x 1) ,code)
	 ,(funcall otherwise x)))))

(define-values-compiler CHAR= (&rest args) env
  (cond
    ((/= (length args) 2)
     (compile-funcall '(FUNCTION CHAR=) args env))
    ((cl-some #'constant-character-code args)
     (deliver-truth
      (compile-character-test args (lambda (x) `(CHAR= ,x ,x)) env)))
    (t
     (deliver-truth
      (with-simple-codes (x y) (compile-forms args env)
	`(if (and ,(tag-test-code x ''CHARACTER) ,(tag-test-code y ''CHARACTER))
	     (eq (aref ,x 1) (aref ,y 1))
	   (CHAR= ,x ,y)))))))

(define-inline-predicate-compiler ENDP 1 (list)
  `(and (not (consp ,list)) (ENDP ,list)))

(define-values-compiler GETHASH (key table &rest default) env
  (if (or (eq *form-values* t) (cdr default))
      (compile-funcall '(FUNCTION GETHASH) `(,key ,table ,@default) env)
    `(gethash ,@(compile-forms `(,key ,table ,@default) env))))

(defmacro define-predicate-compiler (operator host arity)
  "Compile calls to OPERATOR inline, with T for the host's truth value."
  `(define-values-compiler ,operator (&rest args) env
     (if (/= (length args) ,arity)
	 (compile-funcall '(FUNCTION ,operator) args env)
       (let ((code (cons ',host (compile-forms args env))))
	 (if (eq *form-values* :test)
	     code
	   (deliver-single-value (list 'if code ''T nil)))))))

(define-predicate-compiler EQ eq 2)
(define-predicate-compiler ATOM atom 1)
(define-predicate-compiler CONSP consp 1)
(define-predicate-compiler LISTP listp 1)
(define-predicate-compiler SYMBOLP symbolp 1)

;;; Type tests

(defun eq-comparable-code-p (code)
  "Whether CODE is a constant that's EQL only to objects that are EQ to it."
  (or (null code)
      (fixnump code)
      (and (eq (car-safe code) 'quote) (symbolp (second code)))))

(defun type-test-code (type x env)
  "Host code to test whether the variable X is of TYPE.
Throw to type-test if it takes a call to TYPEP."
  (let ((test (and (symbolp type) (assq type *type-tests*))))
    (cond
      (test
       (cl-subst x 'x (second test)))
      ((and (symbolp type) (memq type '(T nil)))
       (and type t))
      ((not (equal type (setq type (cl:values (expand-type type env)))))
       (type-test-code type x env))
      ((atom type)
       (throw 'type-test nil))
      (t
       (cl-case (first type)
	 (OR
	  (type-tests-code 'or (rest type) x env))
	 (AND
	  (type-tests-code 'and (rest type) x env))
	 (NOT
	  (list 'not (type-test-code (second type) x env)))
	 (EQL
	  (let ((code (compile-literal (second type) env)))
	    (if (eq-comparable-code-p code)
		`(eq ,x ,code)
	      `(EQL ,x ,code))))
	 (INTEGER
	  `(and (integerp ,x) ,@(range-tests-code (rest type) x)))
	 (SINGLE-FLOAT
	  `(and (floatp ,x) ,@(range-tests-code (rest type) x)))
	 (t
	  (throw 'type-test nil)))))))

(defun type-tests-code (operator types x env)
  (cons operator
	(if (and (eq operator 'or)
		 (every (lambda (type)
			  (and (eq (car-safe type) 'EQL)
			       (or (symbolp (second type))
				   (fixnump (second type)))))
			types))
	    `((memq ,x ,(compile-literal (mapcar #'second types) env)))
	  (mapcar (lambda (type) (type-test-code type x env)) types))))

(defun range-tests-code (bounds x)
  (cl-loop for bound in bounds
	   for (operator . exclusive) in '((>= . >) (<= . <))
	   for number = (if (consp bound) (car bound) bound)
	   unless (or (null number) (eq number star))
	   collect (if (numberp number)
		       (list (if (consp bound) exclusive operator) x number)
		     (throw 'type-test nil))))

(defun deliver-truth (code)
  "Deliver T or NIL for the host's truth value of CODE."
  (cond
    ((eq *form-values* :test)
     code)
    (t
     (deliver-single-value `(if ,code 'T nil)))))

(define-values-compiler TYPEP (&rest args) env
  (let* ((type (second args))
	 (register (new-register))
	 (test (when (and (= (length args) 2)
			  (eq (car-safe type) 'QUOTE)
			  (consp (rest type)))
		 (catch 'type-test
		   (list (type-test-code (second type) register env))))))
    (if (null test)
	(compile-funcall '(FUNCTION TYPEP) args env)
      (let ((object (compile-form (first args) env)))
	(deliver-truth
	 (if (symbolp object)
	     (cl-subst object register (first test))
	   `(let ((,register ,object)) ,(first test))))))))

(define-values-compiler EQL (&rest args) env
  (let ((codes (compile-forms args env)))
    (cond
      ((/= (length args) 2)
       (compile-funcall '(FUNCTION EQL) args env))
      ((cl-some #'constant-character-code args)
       (deliver-truth (compile-character-test args #'ignore env)))
      ((some #'eq-comparable-code-p codes)
       (deliver-truth `(eq ,@codes)))
      ((every #'simple-code-p codes)
       (deliver-truth `(or (eq ,@codes) (EQL ,@codes))))
      (t
       (deliver-truth `(EQL ,@codes))))))

(define-values-compiler MEMBER (&rest args) env
  (let ((list (second args)))
    (if (and (= (length args) 2)
	     (eq (car-safe list) 'QUOTE)
	     (listp (car-safe (cdr list)))
	     (null (cdr (last (second list))))
	     (every (lambda (x) (or (symbolp x) (fixnump x))) (second list)))
	(deliver-single-value `(memq ,@(compile-forms args env)))
      (compile-funcall '(FUNCTION MEMBER) args env))))

(define-comparison-compiler "=" = binary=)
(define-comparison-compiler "/=" /= not-equal)
(define-comparison-compiler "<" < binary<)
(define-comparison-compiler "<=" <= binary<=)
(define-comparison-compiler ">" > greater-than)
(define-comparison-compiler ">=" >= greater-than-or-equal)

(defun compile-not (form env)
  (let ((code (compile-form form env :values :test)))
    (if (eq *form-values* :test)
	`(not ,code)
      (deliver-single-value `(if ,code nil 'T)))))

(define-values-compiler NOT (form) env
  (compile-not form env))

(define-values-compiler NULL (form) env
  (compile-not form env))


;;; Conditionals

(define-values-compiler IF (condition then &optional else) env
  (let ((test (compile-form condition env :values :test)))
    (cl-flet ((branch (form)
		(compile-form form env :values *form-values* :tail t)))
      (cond
	((null test)
	 (branch else))
	((or (numberp test) (stringp test)
	     (and (eq (car-safe test) 'quote) (second test)))
	 (branch then))
	(t
	 (let ((then (branch then))
	       (else (branch else)))
	   (if (and (symbolp test) (eq test then))
	       `(or ,test ,else)
	     `(if ,test ,then ,else))))))))

(define-values-compiler COND (&rest clauses) env
  (let ((code nil)
	(multiple (eq *form-values* t)))
    (while clauses
      (let ((clause (pop clauses)))
	(unless (consp clause)
	  (ERROR 'PROGRAM-ERROR))
	(cond
	  ((rest clause)
	   (push `(,(compile-form (first clause) env :values :test)
		   ,(body-form (compile-body (rest clause) env)))
		 code))
	  (multiple
	   (let ((value (new-register)))
	     (push `(t (let ((,value ,(compile-form (first clause) env)))
			 (if ,value
			     ,(set-single-value value)
			   ,(compile-form `(COND ,@clauses) env :values t :tail t))))
		   code)
	     (setq clauses nil
		   multiple nil)))
	  (t
	   (push `(,(compile-form (first clause) env)) code)))))
    (when multiple
      (push `(t ,(set-single-value nil)) code))
    `(cond ,@(nreverse code))))


;;; Control transfer

(define-storage-layout exit (register function values used crossed))

(defun new-exit ()
  (vector 'exit (new-register) *function-id* *form-values* nil nil))

(defun compile-throw (exit code)
  (setf (exit-used exit) t)
  (unless (eq (exit-function exit) *function-id*)
    (setf (exit-crossed exit) t))
  `(throw ,(exit-register exit) ,code))

(defun compile-exit-point (exit wrapper)
  "The code made by WRAPPER from a form for the catch tag of EXIT.  An exit
taken from another function needs a new tag for each activation."
  (let ((register (exit-register exit)))
    `(let ((,register ,(if (exit-crossed exit)
			   '(list nil)
			 `',(make-symbol (symbol-name register)))))
       ,(funcall wrapper register))))

(define-values-compiler BLOCK (tag &rest body) env
  (unless (symbolp tag)
    (ERROR 'PROGRAM-ERROR))
  (let* ((exit (new-exit))
	 (code (let ((*tail-blocks* (cons exit *tail-blocks*)))
		 (compile-body
		  body (augment-environment env :block (cons tag exit))))))
    (if (exit-used exit)
	(compile-exit-point exit (lambda (tag) `(catch ,tag ,@code)))
	(body-form code))))

(define-values-compiler RETURN-FROM (tag &optional form) env
  (let ((exit (cdr (block-information tag env))))
    (cond
      ((null exit)
       (ERROR 'PROGRAM-ERROR))
      ((memq exit *tail-blocks*)
       (compile-form form env :values (exit-values exit) :tail t))
      (t
       (compile-throw exit (compile-form form env :values (exit-values exit)))))))

(define-values-compiler CATCH (tag &rest body) env
  `(catch ,(compile-form tag env)
     ,@(compile-body body env)))

(define-values-compiler THROW (tag form) env
  `(throw ,(compile-form tag env) ,(compile-form form env :values t)))

(define-values-compiler UNWIND-PROTECT (protected &rest cleanups) env
  (let ((code (compile-form protected env :values *form-values*))
	(cleanups (compile-body cleanups env :values 0)))
    (if (null cleanups)
	code
      ;; Whatever leaves the protected form may carry several values.
      `(unwind-protect ,code (keep-values ,@cleanups)))))

(define-compiler GO (tag) env
  (let ((info (tagbody-information tag env)))
    (unless info
      (ERROR 'PROGRAM-ERROR))
    (compile-throw (car info)
		   (if (eq (exit-function (car info)) 'evaluator)
		       (compile-literal tag env)
		     (go-tag-index tag info)))))

;;; Tag information is a list of an exit and the go tags.  Each tag starts
;;; a segment, whose code evaluates to the index of the next segment to
;;; execute, or nil at the end of the TAGBODY.
;;;
;;; A GO or a RETURN-FROM needs no THROW if nothing is left to do in the
;;; TAGBODY's current statement.  So the code for a segment follows the
;;; branches of conditionals and the bodies of forms like LET.

(define-storage-layout statements
  (info					;of the TAGBODY
   blocks				;that end when it does
   value				;register for the value of such a block
   exited				;whether a RETURN-FROM set it
   jumps))				;indices that the current segment jumps to

(defvar *statements* nil
  "What the statement being compiled is part of.")

(defvar *body-next* nil
  "When a statement like LET is compiled, a list of the code to follow its
body.")

(defvar *jumped* nil
  "Whether there was a jump in the statement being compiled.")

(defconst +statement-done+ -1
  "What a statement evaluates to when the next one in the segment follows.")

(defun go-tag-index (tag info)
  (cl-position tag (cdr info) :test #'equal))

(defun jump-exit (form env)
  "If FORM needs no THROW to go to a tag or to return from a block, the exit."
  (let ((exit (cl-case (car-safe form)
		(GO
		 (car (tagbody-information (second form) env)))
		(RETURN-FROM
		 (cdr (block-information (second form) env))))))
    (and exit
	 (or (eq exit (car (statements-info *statements*)))
	     (memq exit (statements-blocks *statements*)))
	 exit)))

(defun jumps-p (form env)
  "Whether FORM, a branch of a conditional, always ends with a jump."
  (let ((form (expand-statement form env)))
    (if (eq (car-safe form) 'PROGN)
	(jumps-p (car (last form)) env)
      (jump-exit form env))))

(defun compile-jump (form exit env)
  (setq *jumped* t)
  (cl-case (first form)
    (GO
     (let ((index (go-tag-index (second form) (statements-info *statements*))))
       (push index (statements-jumps *statements*))
       (list index)))
    (RETURN-FROM
     (let ((code (compile-form (third form) env :values (exit-values exit))))
       (cond
	 ((eq (exit-values exit) 0)
	  (list code nil))
	 (t
	  (setf (statements-exited *statements*) t)
	  (list `(setq ,(statements-value *statements*) ,code) nil)))))))

(defun expand-statement (form env)
  (if (or (atom form)
	  (and (symbolp (car form))
	       (gethash (car form) *form-compilers*)
	       (not (eq (car form) 'COND))))
      form
    (cl:values (MACROEXPAND form env))))

(defun compile-segment (forms next env)
  "Compile the statements FORMS to a list of codes, the last of which evaluates
to what a jump says, or to what the code NEXT does."
  (let ((codes nil)
	(rest nil))
    (while (and forms (null rest))
      (let* ((form (expand-statement (pop forms) env))
	     (exit (jump-exit form env)))
	(cond
	  (exit
	   (setq rest (compile-jump form exit env)))
	  ((eq (car-safe form) 'PROGN)
	   (setq forms (append (cdr form) forms)))
	  ((or (and (eq (car-safe form) 'IF) (<= 3 (length form) 4))
	       (memq (car-safe form)
		     '(LET LET* LOCALLY MACROLET SYMBOL-MACROLET FLET LABELS)))
	   (setq rest (compile-statement form forms next env)))
	  (t
	   (push (compile-form form env :values 0) codes)))))
    (nconc (nreverse codes) (or rest (list next)))))

(defun compile-statement (form forms next env)
  "Compile FORM, which may have jumps inside, and the statements FORMS after it."
  (cond
    ((eq (car form) 'IF)
     (cl-destructuring-bind (test then &optional else) (cdr form)
       (let ((code (compile-form test env :values :test))
	     (then-jumps (jumps-p then env))
	     (else-jumps (jumps-p else env)))
	 (cl-flet ((branches (then else next)
		     `(if ,code
			  ,(body-form (compile-segment then next env))
			,(body-form (compile-segment else next env)))))
	   (cond
	     ((or (null forms) then-jumps else-jumps)
	      (list (branches (if then-jumps (list then) (cons then forms))
			      (if else-jumps
				  (list else)
				(cons else forms))
			      next)))
	     (t
	      (compile-nested-statement
	       (lambda () (branches (list then) (list else) +statement-done+))
	       forms next env)))))))
    (t
     (cl-flet ((statement (next)
		 (let ((*body-next* (list next))
		       (*form-values* 1)
		       (*tail-blocks* nil))
		   (apply (cdr (gethash (car form) *form-compilers*))
			  env (cdr form)))))
       (if (null forms)
	   (list (statement next))
	 (compile-nested-statement (lambda () (statement +statement-done+))
				   forms next env))))))

(defun compile-nested-statement (function forms next env)
  "Compile the statements FORMS after the code that FUNCTION makes, which
evaluates to +STATEMENT-DONE+ if it doesn't jump."
  (let ((code nil)
	(jumped nil))
    (let ((*jumped* nil))
      (setq code (funcall function)
	    jumped *jumped*))
    (let ((rest (compile-segment forms next env)))
      (cond
	(jumped
	 (setq *jumped* t)
	 (let ((result (new-register)))
	   `((let* ((,result ,code))
	       (if (eq ,result ,+statement-done+)
		   ,(body-form rest)
		 ,result)))))
	(t
	 (cons code rest))))))

(define-values-compiler TAGBODY (&rest forms) env
  (let* ((exit (new-exit))
	 (tags (remove-if-not #'go-tag-p forms))
	 (segments nil)
	 (current nil)
	 (end (when (eq *form-values* t) (set-single-value nil))))
    (if (null tags)
	`(progn ,@(compile-body forms env :values 0) ,end)
      ;; The statements before the first tag get a tag that can't be used.
      (unless (go-tag-p (first forms))
	(push (make-symbol "start") forms)
	(push (first forms) tags))
      (dolist (form forms)
	(cond
	  ((go-tag-p form)
	   (when current
	     (push (nreverse current) segments))
	   (setq current (list form)))
	  ((consp form)
	   (push form current))
	  (t
	   (ERROR 'PROGRAM-ERROR))))
      (push (nreverse current) segments)
      (setq segments (nreverse segments))
      (let* ((info (cons exit tags))
	     (*statements* (vector 'statements info *tail-blocks* (new-register)
				   nil nil))
	     (*tail-blocks* nil)
	     (env (augment-environment env :tagbody info))
	     (count (length segments))
	     (pc (new-register))
	     (index -1)
	     (clauses
	      (mapcar
	       (lambda (segment)
		 (cl-incf index)
		 (setf (statements-jumps *statements*) nil)
		 (let ((codes (compile-segment (cdr segment)
					       (if (< (1+ index) count)
						   (1+ index)
						 end)
					       env)))
		   `((eq ,pc ,index)
		     ,@(if (and (> count 1)
				(memq index (statements-jumps *statements*)))
			   ;; Stay here while the segment goes to itself.
			   `((while (eq (setq ,pc ,(body-form codes)) ,index))
			     ,pc)
			 codes))))
	       segments))
	     (step (if (= count 1)
		       (body-form (cdr (first clauses)))
		     `(cond ,@clauses)))
	     (loop (cl-flet ((wrap (step)
			       (if (= count 1)
				   `(while ,step)
				 `(let ((,pc 0))
				    (while (setq ,pc ,step))))))
		     (if (exit-used exit)
			 (compile-exit-point
			  exit (lambda (tag) (wrap `(catch ,tag ,step))))
		       (wrap step))))
	     (value (statements-value *statements*)))
	(if (statements-exited *statements*)
	    `(let ((,value nil)) ,loop ,value)
	  loop)))))


;;; Variables

(define-values-compiler LET (bindings &rest forms) env
  (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
    (let ((new-env env)
	  (inits nil)
	  (steps nil)
	  (single (null (cdr bindings))))
      (dolist (binding bindings)
	(let* ((var (binding-variable binding))
	       (code (when (consp binding) (compile-form (second binding) env))))
	  (MULTIPLE-VALUE-BIND (env register) (bind-variable var new-env decls)
	    (setq new-env env)
	    (cond
	      (register
	       (push (list register code) inits))
	      ((or single (pure-code-p code))
	       (push `(:special ,var ,code) steps))
	      (t
	       (let ((value (new-register)))
		 (push (list value code) inits)
		 (push `(:special ,var ,value) steps)))))))
      (setq new-env (augment-environment new-env :declare decls))
      (let ((code (wrap-steps (nreverse steps) (compile-body body new-env) env)))
	(if inits
	    `(let ,(nreverse inits) ,@code)
	    (body-form code))))))

(define-values-compiler LET* (bindings &rest forms) env
  (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
    (let ((steps nil))
      (dolist (binding bindings)
	(let* ((var (binding-variable binding))
	       (code (when (consp binding) (compile-form (second binding) env))))
	  (MULTIPLE-VALUE-BIND (new-env register) (bind-variable var env decls)
	    (setq env new-env)
	    (push (binding-step var register code) steps))))
      (setq env (augment-environment env :declare decls))
      (body-form (wrap-steps (nreverse steps) (compile-body body env) env)))))

(define-compiler SETQ (&rest forms) env
  (when (oddp (length forms))
    (ERROR 'PROGRAM-ERROR))
  (body-form
   (mapcar2
    (lambda (var val)
      (unless (symbolp var)
	(ERROR 'PROGRAM-ERROR))
      (let ((type (nth-value 0 (variable-information var env))))
	(ecase type
	  (:lexical
	   (let ((register (lexical-value var env)))
	     (if (evaluator-binding-p register)
		 `(setcdr ,(compile-literal (evaluator-binding-cell register) env)
			  ,(compile-form val env))
	       `(setq ,register ,(compile-form val env)))))
	  ((:special nil)
	   (when (null type)
	     (WARN "Setting undefined variable ~S." var))
	   (if (host-symbol-p var)
	       `(setq ,var ,(compile-form val env))
	       `(set ,(compile-literal var env) ,(compile-form val env))))
	  (:symbol-macro
	   (compile-form `(SETF ,(MACROEXPAND var env) ,val) env))
	  (:constant
	   (ERROR "Setting constant ~S." var)))))
    forms)))

(define-values-compiler PROGV (symbols values &body body) env
  `(do-progv ,(compile-form symbols env)
             ,(compile-form values env)
	     ,(compile-lambda () body env)))


;;; Multiple values

(define-values-compiler VALUES (&rest forms) env
  (cond
    ((null forms)
     (when (eq *form-values* t)
       `(setq nvals 0 mvals nil)))
    ((null (cdr forms))
     (deliver-single-value (compile-form (car forms) env)))
    ((eq *form-values* 0)
     (body-form (compile-body forms env)))
    (t
     (let ((codes (compile-forms forms env)))
       (cond
	 ((eq *form-values* t)
	  `(prog1 ,(car codes)
	     (setq mvals (list ,@(cdr codes)) nvals ,(length forms))))
	 ((every #'simple-code-p (cdr codes))
	  (car codes))
	 (t
	  `(prog1 ,@codes)))))))

(define-values-compiler MULTIPLE-VALUE-BIND (vars form &body forms) env
  (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
    (let ((code (if (cdr vars)
		    (compile-for-values form env)
		  (compile-form form env :values (length vars))))
	  (new-env env)
	  (inits nil)
	  (steps nil))
      (dolist (var vars)
	(MULTIPLE-VALUE-BIND (env register) (bind-variable var new-env decls)
	  (setq new-env env)
	  (unless register
	    (setq register (new-register))
	    (push `(:special ,var ,register) steps))
	  (push (list register (if (null inits) code '(pop mvals))) inits)))
      (setq new-env (augment-environment new-env :declare decls))
      (let ((body (wrap-steps (nreverse steps) (compile-body body new-env) env)))
	(if (null vars)
	    `(progn ,code ,@body)
	    `(let* ,(nreverse inits) ,@body))))))

(defun compile-for-values (form env)
  "Code for FORM, before code that uses NVALS or MVALS."
  `(progn ,+expect-one-value+ ,(compile-form form env :values t)))

(defun compile-values-list (form env)
  (let ((val (new-register)))
    `(let ((,val ,(compile-for-values form env)))
       (if (eq nvals 0)
	   nil
	 (cons ,val mvals)))))

(define-compiler MULTIPLE-VALUE-LIST (form) env
  (compile-values-list form env))

(define-values-compiler MULTIPLE-VALUE-CALL (fn &rest forms) env
  (if (null forms)
      (compile-form `(FUNCALL ,fn) env :values *form-values* :tail t)
      (call-code `(apply ,(compile-callable fn env))
		 `((append ,@(mapcar (lambda (form)
				       (compile-values-list form env))
				     forms))))))

(define-values-compiler MULTIPLE-VALUE-PROG1 (form &rest forms) env
  (let ((code (compile-form form env :values *form-values*))
	(body (compile-body forms env :values 0)))
    (cond
      ((null body)
       code)
      ((eq *form-values* t)
       (let ((val (new-register))
	     (ntmp (new-register))
	     (mtmp (new-register)))
	 `(let* ((,val ,code)
		 (,ntmp nvals)
		 (,mtmp mvals))
	    ,@body
	    (setq nvals ,ntmp mvals ,mtmp)
	    ,val)))
      (t
       `(prog1 ,code ,@body)))))


;;; Other special operators

(define-values-compiler EVAL-WHEN (situations &rest body) env
  (cond
    ((memq *compile-file-mode* '(:compile-time-too :not-compile-time))
     (compile-file-eval-when situations body env))
    ((or (memq (kw EXECUTE) situations)
	 (memq 'EVAL situations))
     (body-form (compile-body body env)))
    (t
     (deliver-single-value nil))))

(defun compile-file-eval-when (situations body env)
  (let* ((ex (or (memq (kw EXECUTE) situations)
		 (memq 'EVAL situations)))
	 (ct (or (memq (kw COMPILE-TOPLEVEL) situations)
		 (memq 'COMPILE situations)))
	 (lt (or (memq (kw LOAD-TOPLEVEL) situations)
		 (memq 'LOAD situations)))
	 (ctt (eq *compile-file-mode* :compile-time-too))
	 (nct (eq *compile-file-mode* :not-compile-time)))
    ;; Figure 3-7 from CLHS:
    ;;   CT   LT   EX   Mode  Action    New Mode
    ;;   -----------------------------------------------
    ;; 1 Yes  Yes  ---  ---   Process   compile-time-too
    ;; 2 No   Yes  Yes  CTT   Process   compile-time-too
    ;; 3 No   Yes  Yes  NCT   Process   not-compile-time
    ;; 4 No   Yes  No   ---   Process   not-compile-time
    ;; 5 Yes  No   ---  ---   Evaluate  ---
    ;; 6 No   No   Yes  CTT   Evaluate  ---
    ;; 7 No   No   Yes  NCT   Discard   ---
    ;; 8 No   No   No   ---   Discard   ---
    (cond
      ((or (and ct lt)				;1
	   (and (not ct) lt ex ctt))		;2
       (eval-with-env `(PROGN ,@body) env)
       (let ((*compile-file-mode* :compile-time-too))
	 (body-form (compile-body body env))))
      ((or (and (not ct) lt ex nct)		;3
	   (and (not ct) lt (not ex)))		;4
       (let ((*compile-file-mode* :not-compile-time))
	 (body-form (compile-body body env))))
      ((or (and ct (not lt))			;5
	   (and (not ct) (not lt) ex ctt))	;6
       (let ((*compile-file-mode* t))
	 (eval-with-env `(PROGN ,@body) env))
       (deliver-single-value nil))
      (t					;7, 8
       (deliver-single-value nil)))))

(define-compiler LOAD-TIME-VALUE (form &optional read-only-p) env
  (compile-load-time-value form env read-only-p))

(define-values-compiler LOCALLY (&rest forms) env
  (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
    (body-form (compile-body body (augment-environment env :declare decls)))))

(define-values-compiler MACROLET (macros &body forms) env
  (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
    (body-form (compile-body body (env-with-macros env macros decls)))))

(define-values-compiler SYMBOL-MACROLET (macros &rest forms) env
  (MULTIPLE-VALUE-BIND (body decls) (parse-body forms)
    (body-form
     (compile-body body (env-with-symbol-macros env macros decls)))))

(define-values-compiler PROGN (&rest body) env
  (body-form (compile-body body env)))

(define-compiler QUOTE (form) env
  (compile-literal form env))

(define-values-compiler THE (type form) env
  (compile-form form env :values *form-values* :tail t))

(defun first-or-identity (x)
  (if (atom x) x (car x)))


;;; Interpreted code that runs often

;;; The evaluator compiles functions and loops once they have run a number
;;; of times.  Their environment is the evaluator's, in which variables and
;;; functions are kept in the cells of alists.  The compiled code uses the
;;; same cells, so it can be mixed with interpreted code.

(defun evaluator-environment (env)
  "Convert an environment of the evaluator to one for the compiler."
  (cl-flet ((convert (storage type info)
	      (let ((names nil)
		    (result nil))
		;; Only the innermost binding of each name can be seen.
		(dolist (cell storage)
		  (unless (member (car cell) names)
		    (push (car cell) names)
		    (push (if (eq (cdr (assoc (car cell) info)) type)
			      (cons (car cell) (vector 'evaluator-binding cell))
			    cell)
			  result)))
		(nreverse result)))
	    (exit (tag)
	      (vector 'exit `',tag 'evaluator t nil nil)))
    (if (eq env *global-environment*)
	env
      (vector 'environment
	      (aref env 1) (aref env 2)
	      (convert (aref env 3) :lexical (aref env 1))
	      (aref env 4) (aref env 5)
	      (convert (aref env 6) :function (aref env 4))
	      (mapcar (lambda (block) (cons (car block) (exit (cdr block))))
		      (aref env 7))
	      (mapcar (lambda (tagbody) (cons (exit (car tagbody)) (cdr tagbody)))
		      (aref env 8))))))

(defun compile-for-evaluator (lambda-exp env)
  "A compiled function for LAMBDA-EXP in ENV, or nil if there's any problem.
The evaluator will find the problem if it gets there."
  (let* ((*compile-file-mode* nil)
	 (emacs-cl-native-compiler nil)
	 (*compile-warnings* nil)
	 (*compile-failure* nil)
	 (fail (lambda (_condition) (throw 'compile-for-evaluator nil)))
	 (*condition-handler-alist* `((ERROR ,fail) (WARNING ,fail))))
    (prog1 (catch 'compile-for-evaluator
	     (condition-case nil
		 (compile1 lambda-exp (evaluator-environment env))
	       (error nil)))
      ;; The compiled function may rely on it.
      (setq nvals 1 mvals nil))))
