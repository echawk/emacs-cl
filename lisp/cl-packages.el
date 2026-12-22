;;;; -*- mode: emacs-lisp; lexical-binding: t -*-
;;;
;;; Copyright (C) 2003, 2004 Lars Brinkhoff.
;;; This file implements operators in chapter 11, Packages.

(IN-PACKAGE "EMACS-CL")

;;; A note about the EMACS-LISP package: This package isn't
;;; implemented the same way all other packages are.  It doesn't have
;;; a hash table or a list of exported symbols.  Instead, symbols are
;;; searched with intern-soft, and all symbols are exported.

(defconst kw:EXTERNAL (keyword "EXTERNAL"))
(defconst kw:INTERNAL (keyword "INTERNAL"))
(defconst kw:INHERITED (keyword "INHERITED"))

;;; The PACKAGE system class is built in.  A package is a vector:
;;;
;;;	[PACKAGE <name> <nicknames> <shadowing symbols> <use list>
;;;	 <used-by list> <table of present symbols by name>
;;;	 <table whose keys are the external symbols>]

(defun package-table (package)
  (aref package 6))

(defun package-exported (package)
  (aref package 7))

(defun table-keys (table)
  (let ((keys nil))
    (maphash (lambda (key _) (push key keys)) table)
    (nreverse keys)))

(defun package-external-symbols (package)
  (table-keys (package-exported package)))

(defun package-uses-p (package used)
  (memq used (aref package 4)))

(defun PACKAGEP (package)
  (if (vector-and-typep package 'PACKAGE) 'T nil))

(DEFVAR *all-packages* nil)
(defvar *package-names* (make-hash-table :test 'equal)
  "Maps names and nicknames to packages.")
(defvar *package-local-nicknames* (make-hash-table :test 'eq))

(defun FIND-PACKAGE (name)
  (if (PACKAGEP name)
      name
      (let ((string (el-string (STRING name))))
        (or (when (boundp '*PACKAGE*)
              (cdr (assoc string (gethash *PACKAGE* *package-local-nicknames*))))
	    (cl:values (gethash string *package-names*))))))

(defun find-existing-package (designator)
  "The package that DESIGNATOR names.  Signal an error if there's none."
  (or (and (PACKAGEP designator) designator)
      (and (or (SYMBOLP designator) (STRINGP designator)
	       (CHARACTERP designator))
	   (or (FIND-PACKAGE designator)
	       (ERROR 'SIMPLE-PACKAGE-ERROR (kw PACKAGE) designator
		      (kw FORMAT-CONTROL) "There's no package named ~S."
		      (kw FORMAT-ARGUMENTS) (list designator))))
      (type-error designator '(OR PACKAGE STRING SYMBOL CHARACTER))))

(defun package-cerror (package report control &rest arguments)
  "Signal a package error with a CONTINUE restart, described by REPORT.
Return nil if the restart is invoked."
  (catch 'package-cerror
    (restart-bind ((CONTINUE (lambda () (throw 'package-cerror nil))
			     (kw REPORT-FUNCTION)
			     (lambda (stream) (WRITE-STRING report stream))))
      (ERROR 'SIMPLE-PACKAGE-ERROR (kw PACKAGE) package
	     (kw FORMAT-CONTROL) control (kw FORMAT-ARGUMENTS) arguments))))

(defun PACKAGE-NAME (package)
  (aref (find-existing-package package) 1))

(defun PACKAGE-NICKNAMES (package)
  (aref (find-existing-package package) 2))

(defun PACKAGE-SHADOWING-SYMBOLS (package)
  (aref (find-existing-package package) 3))

(defun PACKAGE-USE-LIST (package)
  (aref (find-existing-package package) 4))

(defun PACKAGE-USED-BY-LIST (package)
  (aref (find-existing-package package) 5))

;;; Each of the operators that make symbols accessible checks for name
;;; conflicts first.  Continuing from the error keeps the symbol that was
;;; accessible, by making it a shadowing symbol, except in IMPORT.

(defun* EXPORT (symbols &optional (package-designator *PACKAGE*))
  (let ((package (find-existing-package package-designator)))
    (do-list-designator (sym symbols (cl:values T))
      (let ((name (SYMBOL-NAME sym)))
	(MULTIPLE-VALUE-BIND (s status) (FIND-SYMBOL name package)
	  (unless (and status (eq s sym))
	    (package-cerror package "Import the symbol first."
			    "~S can't be exported from ~S, because it isn't accessible there."
			    sym package))
	  (unless (memq status (list kw:EXTERNAL kw:INTERNAL))
	    (IMPORT (list sym) package))
	  (unless (eq status kw:EXTERNAL)
	    (dolist (user (aref package 5))
	      (MULTIPLE-VALUE-BIND (other found) (FIND-SYMBOL name user)
		(when (and found (not (eq other sym))
			   (not (memq other (aref user 3))))
		  (package-cerror package "Shadow the symbol there."
				  "Exporting ~S from ~S conflicts with ~S in ~S."
				  sym package other user)
		  (SHADOWING-IMPORT (list other) user))))
	    (puthash sym t (package-exported package))))))))

(defun* PACKAGE-LOCAL-NICKNAMES (&optional (package *PACKAGE*))
  (copy-tree (gethash (FIND-PACKAGE package) *package-local-nicknames*)))

(defun PACKAGE-LOCALLY-NICKNAMED-BY-LIST (package)
  (let ((target (FIND-PACKAGE package))
        (users nil))
    (maphash (lambda (user nicknames)
               (when (rassq target nicknames)
                 (push user users)))
             *package-local-nicknames*)
    users))

(defun* ADD-PACKAGE-LOCAL-NICKNAME (nickname actual-package &optional (package *PACKAGE*))
  (let* ((owner (find-existing-package package))
         (target (find-existing-package actual-package))
         (name (el-string (STRING nickname)))
         (nicknames (gethash owner *package-local-nicknames*))
         (entry (assoc name nicknames)))
    (unless (and owner target (or (null entry) (eq (cdr entry) target)))
      (ERROR 'PACKAGE-ERROR (kw PACKAGE) (or owner package)))
    (unless entry
      (puthash owner (cons (cons name target) nicknames) *package-local-nicknames*))
    owner))

(defun* REMOVE-PACKAGE-LOCAL-NICKNAME (nickname &optional (package *PACKAGE*))
  (let* ((owner (FIND-PACKAGE package))
         (nicknames (gethash owner *package-local-nicknames*))
         (entry (assoc (el-string (STRING nickname)) nicknames)))
    (when entry
      (puthash owner (remq entry nicknames) *package-local-nicknames*)
      T)))

(defun install-package-local-nickname-api ()
  (let ((package (MAKE-PACKAGE "PACKAGE-LOCAL-NICKNAMES")))
    (dolist (function '(PACKAGE-LOCAL-NICKNAMES PACKAGE-LOCALLY-NICKNAMED-BY-LIST
                        ADD-PACKAGE-LOCAL-NICKNAME REMOVE-PACKAGE-LOCAL-NICKNAME))
      (let ((name (INTERN (symbol-name function) package)))
        (fset name (symbol-function function))
        (EXPORT name package)))))

(defun set-package-names (package name nicknames)
  "Give PACKAGE new names, and check that no other package has them."
  (let ((old-names (cons (aref package 1) (aref package 2)))
	(name (el-string (STRING name)))
	(nicknames (mapcar (lambda (nickname) (el-string (STRING nickname)))
			   nicknames)))
    (dolist (new (cons name nicknames))
      (let ((other (gethash new *package-names*)))
	(when (and other (not (eq other package)))
	  (package-cerror other "Take the name away from the old package."
			  "There already is a package named ~S." new)
	  (if (equal new (aref other 1))
	      (aset other 1 (cl:values (SYMBOL-NAME (GENSYM new))))
	      (aset other 2 (remove new (aref other 2)))))))
    (dolist (old old-names)
      (remhash old *package-names*))
    (dolist (new (cons name nicknames))
      (puthash new package *package-names*))
    (aset package 1 name)
    (aset package 2 nicknames)
    package))

(cl:defun MAKE-PACKAGE (name &KEY NICKNAMES USE)
  (let ((package (vector 'PACKAGE nil nil nil nil nil
			 (make-hash-table :test 'equal)
			 (make-hash-table :test 'eq)))
	(use-packages (mapcar #'find-existing-package USE)))
    (set-package-names package name NICKNAMES)
    (push package *all-packages*)
    (when use-packages
      (USE-PACKAGE use-packages package))
    package))

(defconst not-found (cons nil nil))

(defun find-present-symbol (name package)
  (if (eq package *emacs-lisp-package*)
      (let ((symbol (intern-soft name)))
        (if (or symbol (equal name "nil"))
            (progn
              (unless (SYMBOL-PACKAGE symbol)
                (setf (SYMBOL-PACKAGE symbol) package))
              (cl:values symbol kw:EXTERNAL))
          (cl:values nil nil)))
    (let ((symbol (gethash name (package-table package) not-found)))
      (if (eq symbol not-found)
          (cl:values nil nil)
        (cl:values symbol (if (gethash symbol (package-exported package))
                              kw:EXTERNAL
                            kw:INTERNAL))))))

(defun* FIND-SYMBOL (string &optional (package-designator *PACKAGE*))
  (let ((package (find-existing-package package-designator))
	(string (el-string string)))
    (MULTIPLE-VALUE-BIND (symbol status) (find-present-symbol string package)
      (when status
        (return-from FIND-SYMBOL (cl:values symbol status))))
    ;; Only symbols exported by a directly used package are inherited.
    (dolist (used (aref package 4) (cl:values nil nil))
      (MULTIPLE-VALUE-BIND (symbol status) (find-present-symbol string used)
        (when (eq status kw:EXTERNAL)
          (return-from FIND-SYMBOL (cl:values symbol kw:INHERITED)))))))

(defun FIND-ALL-SYMBOLS (name)
  (let ((string (el-string (STRING name)))
	(syms nil))
    (dolist (p *all-packages* (cl:values syms))
      (MULTIPLE-VALUE-BIND (sym status) (find-present-symbol string p)
	(when status
	  (pushnew sym syms))))))

(defun make-symbol-present (symbol package)
  (unless (eq package *emacs-lisp-package*)
    (puthash (SYMBOL-NAME symbol) symbol (package-table package)))
  (when (null (SYMBOL-PACKAGE symbol))
    (setf (SYMBOL-PACKAGE symbol) package)))

(defun* IMPORT (symbols &optional (package-designator *PACKAGE*))
  (let ((package (find-existing-package package-designator)))
    (do-list-designator (symbol symbols (cl:values T))
      (MULTIPLE-VALUE-BIND (sym found)
	  (FIND-SYMBOL (SYMBOL-NAME symbol) package)
	(cond
	  ((and found (not (eq sym symbol)))
	   (package-cerror package "Import it anyway, as a shadowing symbol."
			   "Importing ~S into ~S conflicts with ~S."
			   symbol package sym)
	   (SHADOWING-IMPORT (list symbol) package))
	  (t
	   (make-symbol-present symbol package)))))))

(defun LIST-ALL-PACKAGES ()
  (cl:values (copy-sequence *all-packages*)))

(defun RENAME-PACKAGE (package-designator name &optional new-nicknames)
  (let ((package (find-existing-package package-designator)))
    (set-package-names package
		       (if (PACKAGEP name) (PACKAGE-NAME name) name)
		       new-nicknames)))

(defun* SHADOW (symbol-names &optional (package-designator *PACKAGE*))
  (let ((package (find-existing-package package-designator)))
    (do-list-designator (name symbol-names (cl:values T))
      (setq name (el-string (STRING name)))
      (MULTIPLE-VALUE-BIND (sym status) (find-present-symbol name package)
	(unless status
	  (setq sym (create-symbol-in-package name package)))
	(pushnew sym (aref package 3))))))

(defun remove-present-symbol (symbol package)
  (remhash (SYMBOL-NAME symbol) (package-table package))
  (remhash symbol (package-exported package))
  (aset package 3 (delq symbol (aref package 3)))
  (when (eq (SYMBOL-PACKAGE symbol) package)
    (setf (SYMBOL-PACKAGE symbol) nil)))

(defun* SHADOWING-IMPORT (symbols &optional (package-designator *PACKAGE*))
  (let ((package (find-existing-package package-designator)))
    (do-list-designator (symbol symbols (cl:values T))
      (MULTIPLE-VALUE-BIND (sym found)
	  (find-present-symbol (SYMBOL-NAME symbol) package)
	(when (and found (not (eq sym symbol)))
	  (remove-present-symbol sym package)))
      (make-symbol-present symbol package)
      (pushnew symbol (aref package 3)))))

(defun DELETE-PACKAGE (package-designator)
  (let ((package (FIND-PACKAGE package-designator)))
    (cond
      ((null package)
       (package-cerror package-designator "Do nothing."
		       "There's no package named ~S." package-designator))
      ((null (aref package 1))
       nil)
      (t
       (when (aref package 5)
	 (package-cerror package "Make those packages stop using it."
			 "~S is used by ~S." package (aref package 5))
	 (dolist (user (copy-sequence (aref package 5)))
	   (UNUSE-PACKAGE (list package) user)))
       (UNUSE-PACKAGE (aref package 4) package)
       (remhash package *package-local-nicknames*)
       (maphash (lambda (owner nicknames)
		  (puthash owner (cl-remove package nicknames :key #'cdr :test #'eq)
			   *package-local-nicknames*))
		*package-local-nicknames*)
       (maphash (lambda (name symbol)
		  (when (eq (SYMBOL-PACKAGE symbol) package)
		    (setf (SYMBOL-PACKAGE symbol) nil)))
		(package-table package))
       (setq *all-packages* (delq package *all-packages*))
       (dolist (name (cons (aref package 1) (aref package 2)))
	 (remhash name *package-names*))
       (aset package 1 nil)
       (cl:values T)))))

(defun package-symbols (package types)
  "A list of (symbol . status) for the symbols accessible in PACKAGE whose
status is one of TYPES."
  (let ((result nil)
	(table (package-table package))
	(exported (package-exported package)))
    (when (or (memq kw:INTERNAL types) (memq kw:EXTERNAL types))
      (maphash (lambda (name symbol)
		 (let ((status (if (gethash symbol exported)
				   kw:EXTERNAL
				   kw:INTERNAL)))
		   (when (memq status types)
		     (push (cons symbol status) result))))
	       table))
    (when (memq kw:INHERITED types)
      (let ((seen (make-hash-table :test 'eq)))
	(dolist (p (aref package 4))
	  (maphash (lambda (symbol _)
		     (unless (or (gethash symbol seen)
				 (not (eq (gethash (SYMBOL-NAME symbol) table
						   not-found)
					  not-found)))
		       (puthash symbol t seen)
		       (push (cons symbol kw:INHERITED) result)))
		   (package-exported p)))))
    result))

(defun package-iterator-entries (designators types)
  "The values of each call to an iterator defined by WITH-PACKAGE-ITERATOR."
  (mappend (lambda (designator)
	     (let ((package (find-existing-package designator)))
	       (mapcar (lambda (entry)
			 (list T (car entry) (cdr entry) package))
		       (package-symbols package types))))
	   (if (listp designators) designators (list designators))))

(cl:defmacro WITH-PACKAGE-ITERATOR ((name packages &rest types) &body body)
  (unless (and types
	       (every (lambda (type)
			(memq type (list kw:EXTERNAL kw:INTERNAL kw:INHERITED)))
		      types))
    (ERROR 'PROGRAM-ERROR))
  (with-gensyms (list)
    `(LET ((,list (package-iterator-entries ,packages (QUOTE ,types))))
       (MACROLET ((,name ()
		    (QUOTE (IF (NULL ,list) nil (VALUES-LIST (POP ,list))))))
	 ,@body))))

(cl:defun UNEXPORT (symbols &OPTIONAL (package-designator *PACKAGE*))
  (let ((package (find-existing-package package-designator)))
    (do-list-designator (symbol symbols)
      (MULTIPLE-VALUE-BIND (sym found)
	  (FIND-SYMBOL (SYMBOL-NAME symbol) package)
	(if (and found (eq sym symbol))
	    (remhash symbol (package-exported package))
	    (package-cerror package "Do nothing."
			    "~S isn't accessible in ~S." symbol package)))))
  (cl:values T))

(defun inherited-symbols (name package)
  "The different symbols called NAME that packages used by PACKAGE export."
  (let ((symbols nil))
    (dolist (used (aref package 4) (nreverse symbols))
      (MULTIPLE-VALUE-BIND (symbol status) (find-present-symbol name used)
	(when (eq status kw:EXTERNAL)
	  (pushnew symbol symbols))))))

(cl:defun UNINTERN (symbol &OPTIONAL (package-designator *PACKAGE*))
  (let ((package (find-existing-package package-designator))
	(name (SYMBOL-NAME symbol)))
    (MULTIPLE-VALUE-BIND (sym found) (find-present-symbol name package)
      (cond
	((not (and found (eq sym symbol)))
	 (cl:values nil))
	(t
	 (let ((inherited (and (memq symbol (aref package 3))
			       (inherited-symbols name package))))
	   (when (rest inherited)
	     (package-cerror package "Shadow the others with the first one."
			     "Uninterning ~S from ~S causes a conflict among ~S."
			     symbol package inherited))
	   (remove-present-symbol symbol package)
	   (when (rest inherited)
	     (SHADOWING-IMPORT (list (first inherited)) package)))
	 (cl:values 'T))))))

;;; Emacs' load function doesn't restore *PACKAGE* after loading a file.
; (defmacro IN-PACKAGE (package)
;   `(eval-when (:compile-toplevel :load-toplevel :execute)
;     (setq *PACKAGE* (FIND-PACKAGE ,package))))

(cl:defmacro IN-PACKAGE (package)
  `(EVAL-WHEN (,(kw COMPILE-TOPLEVEL) ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
     (LET ((p (FIND-PACKAGE (QUOTE ,package))))
       (IF p
	   (SETQ *PACKAGE* p)
	   (ERROR (QUOTE PACKAGE-ERROR) ,(kw PACKAGE) (QUOTE ,package))))))

(cl:defun UNUSE-PACKAGE (packages-to-unuse &OPTIONAL (package *PACKAGE*))
  (let ((package (find-existing-package package)))
    (do-list-designator (p packages-to-unuse)
      (let ((p (find-existing-package p)))
	(aset package 4 (remq p (aref package 4)))
	(aset p 5 (remq package (aref p 5))))))
  (cl:values T))

(defun use-conflicts (used package)
  "The symbols accessible in PACKAGE that conflict with those USED exports."
  (let ((conflicts nil))
    (when (or (aref package 4)
	      (> (hash-table-count (package-table package)) 0))
      (maphash (lambda (symbol _)
		 (MULTIPLE-VALUE-BIND (other found)
		     (FIND-SYMBOL (SYMBOL-NAME symbol) package)
		   (when (and found (not (eq other symbol))
			      (not (memq other (aref package 3))))
		     (push other conflicts))))
	       (package-exported used)))
    conflicts))

(cl:defun USE-PACKAGE (packages-to-use &OPTIONAL (package *PACKAGE*))
  (let ((package (find-existing-package package)))
    (do-list-designator (p packages-to-use)
      (let ((p (find-existing-package p)))
	(unless (or (eq p package) (package-uses-p package p))
	  (let ((conflicts (use-conflicts p package)))
	    (when conflicts
	      (package-cerror package "Shadow the new symbols."
			      "Using ~S in ~S conflicts with the symbols ~S."
			      p package conflicts)
	      (SHADOWING-IMPORT conflicts package)))
	  (aset package 4 (append (aref package 4) (list p)))
	  (push package (aref p 5))))))
  (cl:values T))

(defun check-disjoint (&rest lists)
  "Signal a program error if a name appears in more than one of LISTS."
  (let ((seen nil))
    (dolist (list lists)
      (dolist (name list)
	(when (member name seen)
	  (ERROR 'PROGRAM-ERROR)))
      (setq seen (append list seen)))))

(cl:defmacro DEFPACKAGE (name &rest options)
  ;; The names given in each kind of option, or lists of a package name
  ;; and symbol names.
  (let ((names nil)
	(lists nil))
    (cl-flet ((strings (list)
		(mapcar (lambda (name) (el-string (STRING name))) list))
	      (names-in (key) (cdr (assq key names)))
	      (lists-in (key) (cdr (assq key lists))))
      (dolist (option options)
	(let ((key (and (consp option) (first option))))
	  (cond
	    ((memq key (list (kw NICKNAMES) (kw SHADOW) (kw USE) (kw INTERN)
			     (kw EXPORT)))
	     (push (cons key (append (cdr (assq key names))
				     (mapcar (lambda (x)
					       (if (PACKAGEP x)
						   (PACKAGE-NAME x)
						   (el-string (STRING x))))
					     (rest option))))
		   names))
	    ((memq key (list (kw SHADOWING-IMPORT-FROM) (kw IMPORT-FROM)
			     (kw LOCAL-NICKNAMES)))
	     (push (cons key (append (cdr (assq key lists))
				     (if (eq key (kw LOCAL-NICKNAMES))
					 (mapcar #'strings (rest option))
					 (list (strings (rest option))))))
		   lists))
	    ((and (memq key (list (kw SIZE) (kw DOCUMENTATION)))
		  (null (assq key names))
		  (consp (rest option)) (null (cddr option)))
	     (push option names))
	    (t
	     (ERROR 'PROGRAM-ERROR)))))
      (check-disjoint (names-in (kw SHADOW)) (names-in (kw INTERN))
		      (mappend #'rest (lists-in (kw IMPORT-FROM)))
		      (mappend #'rest (lists-in (kw SHADOWING-IMPORT-FROM))))
      (check-disjoint (names-in (kw INTERN)) (names-in (kw EXPORT)))
      `(EVAL-WHEN (,(kw COMPILE-TOPLEVEL) ,(kw LOAD-TOPLEVEL) ,(kw EXECUTE))
	(%defpackage
	 ,(el-string (STRING name))
	 (QUOTE ,(names-in (kw NICKNAMES)))
	 (QUOTE ,(names-in (kw SHADOW)))
	 (QUOTE ,(lists-in (kw SHADOWING-IMPORT-FROM)))
	 (QUOTE ,(names-in (kw USE)))
	 (QUOTE ,(lists-in (kw IMPORT-FROM)))
	 (QUOTE ,(names-in (kw INTERN)))
	 (QUOTE ,(names-in (kw EXPORT)))
	 (QUOTE ,(lists-in (kw LOCAL-NICKNAMES)))
	 (QUOTE ,(first (names-in (kw DOCUMENTATION)))))))))

(defun symbols-named-in (list)
  "The symbols of a DEFPACKAGE import option: a package and symbol names."
  (let ((package (find-existing-package (first list))))
    (mapcar (lambda (name)
	      (MULTIPLE-VALUE-BIND (symbol status) (FIND-SYMBOL name package)
		(cond
		  (status
		   symbol)
		  (t
		   (package-cerror package "Intern the symbol."
				   "There's no symbol named ~S in ~S."
				   name package)
		   (cl:values (INTERN name package))))))
	    (rest list))))

(defun %defpackage (name nicknames shadow-list shadowing-import
		    use-list import-list intern-list export-list
		    &optional local-nicknames documentation)
  (let ((package (gethash name *package-names*)))
    (if package
	(set-package-names package (aref package 1) nicknames)
	(setq package (MAKE-PACKAGE name (kw NICKNAMES) nicknames)))
    (SHADOW shadow-list package)
    (dolist (list shadowing-import)
      (SHADOWING-IMPORT (symbols-named-in list) package))
    (USE-PACKAGE use-list package)
    (dolist (list import-list)
      (IMPORT (symbols-named-in list) package))
    (dolist (x intern-list)
      (INTERN x package))
    (EXPORT (mapcar (lambda (name) (cl:values (INTERN name package)))
		    export-list)
	    package)
    (dolist (pair local-nicknames)
      (ADD-PACKAGE-LOCAL-NICKNAME (first pair) (second pair) package))
    (when documentation
      (set-documentation package T documentation))
    (cl:values package)))

(defun accessible-symbols (designator)
  (mapcar #'car (package-symbols (find-existing-package designator)
				 (list kw:EXTERNAL kw:INTERNAL kw:INHERITED))))

(defun all-packages-symbols ()
  "The symbols present in any package."
  (let ((symbols (make-hash-table :test 'eq)))
    (dolist (package *all-packages*)
      (maphash (lambda (name symbol) (puthash symbol t symbols))
	       (package-table package)))
    (table-keys symbols)))

(defmacro* DO-SYMBOLS ((var &optional (package '*PACKAGE*) result) &body body)
  `(dolist (,var (accessible-symbols ,package) ,result)
     ,@body))

(cl:defmacro DO-SYMBOLS ((var &optional (package '*PACKAGE*) result) &body body)
  `(DOLIST (,var (accessible-symbols ,package) ,result)
     ,@body))

(cl:defmacro DO-EXTERNAL-SYMBOLS ((var &optional (package '*PACKAGE*) result)
				  &body body)
  `(DOLIST (,var (package-external-symbols (find-existing-package ,package))
	    ,result)
     ,@body))

(cl:defmacro DO-ALL-SYMBOLS ((var &optional result) &body body)
  `(DOLIST (,var (all-packages-symbols) ,result)
     ,@body))

(defun create-symbol-in-package (name package)
  "Create a symbol called NAME that is present in PACKAGE."
  (let ((symbol (if (eq package *emacs-lisp-package*)
		    (intern name)
		  ;; The caller may modify the string.
		  (make-symbol (setq name (copy-sequence name))))))
    (setf (SYMBOL-PACKAGE symbol) package)
    (unless (eq package *emacs-lisp-package*)
      (setf (gethash name (package-table package)) symbol))
    (when (eq package *keyword-package*)
      (set symbol symbol)
      (puthash symbol t (package-exported package)))
    symbol))

(cl:defun INTERN (name &OPTIONAL (package-designator *PACKAGE*))
  (let ((package (find-existing-package package-designator))
	(name (el-string name)))
    (MULTIPLE-VALUE-BIND (symbol found) (FIND-SYMBOL name package)
      (if found
	  (cl:values symbol found)
	  (cl:values (create-symbol-in-package name package) nil)))))

(defvar *keyword-package*
  (MAKE-PACKAGE "KEYWORD"))
(defvar *emacs-lisp-package*
  (MAKE-PACKAGE "EMACS-LISP" (kw NICKNAMES) '("EL")))
(defvar *emacs-cl-package*
  (MAKE-PACKAGE "EMACS-COMMON-LISP" (kw NICKNAMES) '("EMACS-CL")))
(defvar *mop-package*
  (MAKE-PACKAGE "EMACS-COMMON-LISP-MOP" (kw NICKNAMES) '("MOP")))
(defvar *cl-package*
  (MAKE-PACKAGE "COMMON-LISP" (kw NICKNAMES) '("CL")))
(defvar *cl-user-package*
  (MAKE-PACKAGE "COMMON-LISP-USER"
		(kw NICKNAMES) '("CL-USER") (kw USE) '("CL" "EMACS-CL")))

(DEFVAR *PACKAGE* *cl-user-package*)

;;; PACKAGE-ERROR and PACKAGE-ERROR-PACKAGE are defined in cl-conditions.el.



;;; Bootstrap magic: take the list of symbols created by the old
;;; keyword function, and import them into the KEYWORD package.
(dolist (sym *initial-keywords*)
  (IMPORT sym *keyword-package*)
  (EXPORT sym *keyword-package*))

;;; Redefine the keyword function (initially defined in utils.el).
;;; Compiled functions with keyword parameters call this on every invocation.
(defun keyword (name)
  (or (gethash name *keyword-cache*)
      (puthash name (cl:values (INTERN name *keyword-package*)) *keyword-cache*)))
