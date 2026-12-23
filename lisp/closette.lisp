;;;-*-Mode:LISP; Package: (CLOSETTE :USE LISP); Base:10; Syntax:Common-lisp -*-
;;;
;;; Closette Version 1.0 (February 10, 1991)
;;;
;;; Minor revisions of September 27, 1991 by desRivieres@parc.xerox.com:
;;;   - remove spurious "&key" in header of initialize-instance method
;;;     for standard-class (bottom of pg.310 of AMOP)
;;;   - add recommendation about not compiling this file 
;;;   - change comment to reflect PARC ftp server name change  
;;;   - add a BOA constructor to std-instance to please AKCL
;;;   - by default, efunctuate methods rather than compile them
;;;   - also make minor changes to newcl.lisp
;;;
;;; Copyright (c) 1990, 1991 Xerox Corporation.
;;; All rights reserved.
;;;
;;; Use and copying of this software and preparation of derivative works
;;; based upon this software are permitted.  Any distribution of this
;;; software or derivative works must comply with all applicable United
;;; States export control laws.
;;; 
;;; This software is made available AS IS, and Xerox Corporation makes no
;;; warranty about the software, its performance or its conformity to any
;;; specification.
;;; 
;;;
;;; Closette is an implementation of a subset of CLOS with a metaobject
;;; protocol as described in "The Art of The Metaobject Protocol",
;;; MIT Press, 1991.
;;;
;;; This program is available by anonymous FTP, from the /pub/pcl/mop
;;; directory on parcftp.xerox.com.

;;; This is the file closette.lisp

;;; N.B. Load this source file directly, rather than trying to compile it.

;;; MG: Slightly modified to run under Emacs Common Lisp


(defpackage "CLOSETTE"
#-emacs-cl
  (:shadow "DEFCLASS" "SLOT-VALUE" "SLOT-BOUNDP" "SLOT-MAKUNBOUND" 
	   "SLOT-EXISTS-P" "CLASS-OF" "CLASS-NAME" "FIND-CLASS"
	   "METHOD-QUALIFIERS" "DEFGENERIC" "DEFMETHOD" "ADD-METHOD" 
	   "REMOVE-METHOD" "FIND-METHOD" "ENSURE-GENERIC-FUNCTION" 
	   "PRINT-OBJECT"
	   "ALLOCATE-INSTANCE" "MAKE-INSTANCE" 
	   "INITIALIZE-INSTANCE" "REINITIALIZE-INSTANCE" "SHARED-INITIALIZE"
	   "CHANGE-CLASS" "UPDATE-INSTANCE-FOR-DIFFERENT-CLASS" 
	   "DESCRIBE-OBJECT")
  (:use "COMMON-LISP"))

;;; The metaobject protocol's names belong to the package MOP.  Closette and
;;; Closer to MOP import them, so there's one symbol for each.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (let ((symbols
          (mapcar #'(lambda (name) (values (intern name "MOP")))
                  '("ACCESSOR-METHOD-SLOT-DEFINITION" "ADD-DEPENDENT"
                    "ADD-DIRECT-METHOD" "ADD-DIRECT-SUBCLASS"
                    "CLASS-DEFAULT-INITARGS" "CLASS-DIRECT-DEFAULT-INITARGS"
                    "CLASS-DIRECT-SLOTS" "CLASS-DIRECT-SUBCLASSES"
                    "CLASS-DIRECT-SUPERCLASSES" "CLASS-FINALIZED-P"
                    "CLASS-PRECEDENCE-LIST" "CLASS-PROTOTYPE" "CLASS-SLOTS"
                    "COMPUTE-APPLICABLE-METHODS-USING-CLASSES"
                    "COMPUTE-CLASS-PRECEDENCE-LIST" "COMPUTE-DEFAULT-INITARGS"
                    "COMPUTE-DISCRIMINATING-FUNCTION" "COMPUTE-EFFECTIVE-METHOD"
                    "COMPUTE-EFFECTIVE-SLOT-DEFINITION" "COMPUTE-SLOTS"
                    "DIRECT-SLOT-DEFINITION" "DIRECT-SLOT-DEFINITION-CLASS"
                    "EFFECTIVE-SLOT-DEFINITION" "EFFECTIVE-SLOT-DEFINITION-CLASS"
                    "ENSURE-CLASS" "ENSURE-CLASS-USING-CLASS"
                    "ENSURE-GENERIC-FUNCTION-USING-CLASS" "EQL-SPECIALIZER"
                    "EQL-SPECIALIZER-OBJECT" "EXTRACT-LAMBDA-LIST"
                    "EXTRACT-SPECIALIZER-NAMES" "FINALIZE-INHERITANCE"
                    "FIND-METHOD-COMBINATION" "FORWARD-REFERENCED-CLASS"
                    "FUNCALLABLE-STANDARD-CLASS"
                    "FUNCALLABLE-STANDARD-INSTANCE-ACCESS"
                    "FUNCALLABLE-STANDARD-OBJECT"
                    "GENERIC-FUNCTION-ARGUMENT-PRECEDENCE-ORDER"
                    "GENERIC-FUNCTION-DECLARATIONS"
                    "GENERIC-FUNCTION-LAMBDA-LIST"
                    "GENERIC-FUNCTION-METHOD-CLASS"
                    "GENERIC-FUNCTION-METHOD-COMBINATION"
                    "GENERIC-FUNCTION-METHODS" "GENERIC-FUNCTION-NAME"
                    "INTERN-EQL-SPECIALIZER" "MAKE-METHOD-LAMBDA"
                    "MAP-DEPENDENTS" "METAOBJECT" "METHOD-FUNCTION"
                    "METHOD-GENERIC-FUNCTION" "METHOD-LAMBDA-LIST"
                    "METHOD-SPECIALIZERS" "READER-METHOD-CLASS"
                    "REMOVE-DEPENDENT" "REMOVE-DIRECT-METHOD"
                    "REMOVE-DIRECT-SUBCLASS" "SET-FUNCALLABLE-INSTANCE-FUNCTION"
                    "SLOT-BOUNDP-USING-CLASS" "SLOT-DEFINITION"
                    "SLOT-DEFINITION-ALLOCATION" "SLOT-DEFINITION-INITARGS"
                    "SLOT-DEFINITION-INITFORM" "SLOT-DEFINITION-INITFUNCTION"
                    "SLOT-DEFINITION-LOCATION" "SLOT-DEFINITION-NAME"
                    "SLOT-DEFINITION-READERS" "SLOT-DEFINITION-TYPE"
                    "SLOT-DEFINITION-WRITERS" "SLOT-MAKUNBOUND-USING-CLASS"
                    "SLOT-VALUE-USING-CLASS" "SPECIALIZER"
                    "SPECIALIZER-DIRECT-GENERIC-FUNCTIONS"
                    "SPECIALIZER-DIRECT-METHODS" "STANDARD-ACCESSOR-METHOD"
                    "STANDARD-DIRECT-SLOT-DEFINITION"
                    "STANDARD-EFFECTIVE-SLOT-DEFINITION"
                    "STANDARD-INSTANCE-ACCESS" "STANDARD-READER-METHOD"
                    "STANDARD-SLOT-DEFINITION" "STANDARD-WRITER-METHOD"
                    "UPDATE-DEPENDENT" "VALIDATE-SUPERCLASS"
                    "WRITER-METHOD-CLASS"))))
    (export symbols "MOP")
    (import symbols "CLOSETTE")))

(in-package "CLOSETTE")

;;; When running in a Common Lisp that doesn't yet support function names like
;;; (setf foo), you should first load the file newcl.lisp.  This next little
;;; bit imports stuff from there as needed.

; #-Genera
; (import '(newcl:print-unreadable-object))

; #-Genera
; (shadowing-import '(newcl:defun newcl:fboundp newcl:fmakunbound
;                     newcl:fdefinition))

; #-Genera
; (export '(newcl:defun newcl:fboundp newcl:fmakunbound newcl:fdefinition))

; #+Genera
; (shadowing-import '(future-common-lisp:setf
;                     future-common-lisp:fboundp
;                     future-common-lisp:fmakunbound
;                     future-common-lisp:fdefinition
;                     future-common-lisp:print-unreadable-object))

; #+Genera
; (export '(future-common-lisp:setf
;           future-common-lisp:fboundp
;           future-common-lisp:fmakunbound
;           future-common-lisp:fdefinition
;           future-common-lisp:print-unreadable-object))


(defvar exports
        '(defclass defgeneric defmethod
          find-class class-of
          call-next-method next-method-p
          slot-value slot-boundp slot-exists-p slot-makunbound
          make-instance change-class
          initialize-instance reinitialize-instance shared-initialize
          update-instance-for-different-class
          print-object

          standard-object
          standard-class standard-generic-function standard-method
          class-name

          class-direct-superclasses class-direct-slots
          class-precedence-list class-slots class-direct-subclasses
          class-direct-methods class-finalized-p class-prototype
          class-default-initargs class-direct-default-initargs ensure-class
          specializer-direct-methods specializer-direct-generic-functions
          standard-instance-access eql-specializer-object intern-eql-specializer
          generic-function-name generic-function-lambda-list 
          generic-function-methods generic-function-discriminating-function
          generic-function-method-class generic-function-method-combination
          generic-function-argument-precedence-order
          generic-function-declarations
          extract-lambda-list extract-specializer-names
          accessor-method-slot-definition
          method-lambda-list method-qualifiers method-specializers method-body
          method-environment method-generic-function method-function
          slot-definition-name slot-definition-initfunction 
          slot-definition-initform slot-definition-initargs
          slot-definition-readers slot-definition-writers
          slot-definition-allocation slot-definition-type
          slot-definition-location
          ;;
          ;; Class-related metaobject protocol
          ;; 
          compute-class-precedence-list compute-slots
          compute-effective-slot-definition
          finalize-inheritance allocate-instance
          slot-value-using-class slot-boundp-using-class 
          slot-makunbound-using-class
          ;;
          ;; Generic function related metaobject protocol
          ;;
          compute-discriminating-function
          compute-applicable-methods-using-classes method-more-specific-p
          compute-effective-method-function compute-method-function
          apply-methods apply-method
          find-generic-function  ; Necessary artifact of this implementation
          ))

(export exports)

;;;
;;; Utilities 
;;;

;;; push-on-end is like push except it uses the other end:

(defmacro push-on-end (value location)
  `(setf ,location (nconc ,location (list ,value))))

;;; (setf getf*) is like (setf getf) except that it always changes the list,
;;;              which must be non-nil.

(defun (setf getf*) (new-value plist key)
  (block body
    (do ((x plist (cddr x)))
      ((null x))
      (when (eq (car x) key)
        (setf (car (cdr x)) new-value)
        (return-from body new-value)))
    (push-on-end key plist)
    (push-on-end new-value plist)
    new-value))

;;; mapappend is like mapcar except that the results are appended together:
 
(defun mapappend (fun &rest args)
  (if (some #'null args)
      ()
      (append (apply fun (mapcar #'car args))
              (apply #'mapappend fun (mapcar #'cdr args)))))

;;; mapplist is mapcar for property lists:

(defun mapplist (fun x)
  (if (null x)
      ()
      (cons (funcall fun (car x) (cadr x))
            (mapplist fun (cddr x)))))

;;;
;;; Standard instances
;;;

;;; This implementation uses structures for instances, because they're the only
;;; kind of Lisp object that can be easily made to print whatever way we want.


(defstruct (std-instance (:constructor allocate-std-instance (class slots layout))
                         (:predicate std-instance-p))
  class
  slots
  layout)

(setq el:|*std-instance-tag*| 'std-instance
      el:|*precedence-list-name*| 'class-precedence-list)

(defmacro instance-p (x)
  (let ((object (gensym "OBJECT")))
    `(let ((,object ,x))
       (and (el:|vectorp| ,object)
            (el:|>| (el:|length| ,object) 0)
            (el:|eq| (el:|aref| ,object 0) 'std-instance)))))

;;; The slots of an object that's known to be an instance, unchecked.
(defmacro instance-class (instance) `(el:|aref| ,instance 1))
(defmacro instance-slots (instance) `(el:|aref| ,instance 2))
(defmacro instance-layout (instance) `(el:|aref| ,instance 3))

;;; Standard instance allocation

(defparameter secret-unbound-value (list "slot unbound"))

(defun instance-slot-p (slot)
  (eq (slot-definition-allocation slot) ':instance))

(defun std-allocate-instance (class)
  (let ((layout (class-slot-layout class)))
    (allocate-std-instance class
                           (allocate-slot-storage (car layout)
                                                  secret-unbound-value)
                           layout)))

;;; Host vectors are used for slot storage.

(defun allocate-slot-storage (size initial-value)
  (el:|make-vector| size initial-value))

;;; Standard instance slot access

;;; A layout maps the names of a class's slots to the index of a local slot or
;;; the cell of a shared one.  Each instance keeps the layout that it was
;;; allocated with, so finding a slot needs no other slot references, not even
;;; in standard-class itself.  The car is the number of local slots, or NIL if
;;; the class was redefined and instances with this layout are obsolete.

(defvar the-slots-of-standard-class) ;standard-class's class-slots
(defvar the-class-standard-class)    ;standard-class's class metaobject

(defvar *standard-slot-metaclasses* ()
  "Other metaclasses whose instances have ordinary slot access.")

(defvar *slot-initializations*
  (el:|make-hash-table| 'el:|:test| 'el:|eq| 'el:|:weakness| 'el:|key|)
  "What SHARED-INITIALIZE needs to know of the slots of each class.")

(defvar *class-slot-layouts*
  (el:|make-hash-table| 'el:|:test| 'el:|eq| 'el:|:weakness| 'el:|key|))

(defun set-slot-locations (slots)
  (let ((size 0))
    (dolist (slot slots size)
      (setf (slot-definition-location slot)
            (case (slot-definition-allocation slot)
              (:instance (prog1 size (incf size)))
              (:class (or (slot-definition-shared-cell slot)
                          (setf (slot-definition-shared-cell slot)
                                (list secret-unbound-value)))))))))

(defun make-slot-layout (slots)
  (let ((locations (el:|make-hash-table| 'el:|:test| 'el:|eq|)))
    (dolist (slot slots)
      ;; Slots with an allocation that only a metaclass knows have none.
      (when (slot-definition-location slot)
        (el:|puthash| (slot-definition-name slot)
                      (slot-definition-location slot) locations)))
    (cons (count-if #'instance-slot-p slots) locations)))

(defun class-slot-layout (class)
  (or (el:|gethash| class *class-slot-layouts*)
      (el:|puthash| class (make-slot-layout (class-slots class))
                    *class-slot-layouts*)))

(defmacro current-layout (instance)
  `(let ((layout (instance-layout ,instance)))
     (if (car layout)
         layout
         (update-obsolete-instance ,instance))))

(defun slot-location (class slot-name)
  (el:|gethash| slot-name (cdr (class-slot-layout class))))

(defun slot-contents (slots location)
  (if (consp location)
      (car location)
      (el:|aref| slots location)))

(defun (setf slot-contents) (new-value slots location)
  (if (consp location)
      (setf (car location) new-value)
      (el:|aset| slots location new-value)))

;; emacs-cl: a funcallable instance is a host closure.  Its slots are in an
;; instance that the closure stands for; see cl-clos.el.  Only the closure is
;; visible to other code.
(defun funcallable-instance-of (x)
  (if (instance-p x)
      x
      (or (el:|clos-funcallable-object| x) x)))

(defun standard-slots-p (instance)
  "Whether INSTANCE is one whose slots don't need the -using-class functions."
  (and (instance-p instance)
       (let ((metaclass (instance-class (instance-class instance))))
         (or (eq metaclass the-class-standard-class)
             (el:|memq| metaclass *standard-slot-metaclasses*)))))

(defun std-slot-value (object slot-name)
  (let* ((instance (funcallable-instance-of object))
         (location (el:|gethash| slot-name (cdr (current-layout instance)))))
    (if location
        (let ((val (slot-contents (instance-slots instance) location)))
          (if (eq secret-unbound-value val)
              (values (slot-unbound (class-of object) object slot-name))
              val))
        (values (slot-missing (class-of object) object slot-name 'slot-value)))))

;;; The slots of a structure, including the built-in conditions, are elements
;;; of a host vector.  For other objects whose class isn't an ordinary one,
;;; the -using-class functions take the effective slot definition.
(defmacro with-slot-place ((object slot-name index slot) structure using missing)
  `(let* ((,index (and (not (instance-p instance))
                       (el:|structure-slot-index| ,object ,slot-name)))
          (,slot (if ,index
                     nil
                     (find-effective-slot (class-of ,object) ,slot-name))))
     (cond (,index ,structure)
           (,slot ,using)
           (t ,missing))))

(defvar *effective-slots*
  (el:|make-hash-table| 'el:|:test| 'el:|eq| 'el:|:weakness| 'el:|key|)
  "Maps a class to a table from slot names to effective slot definitions.")

(defun find-effective-slot (class slot-name)
  (let ((table (el:|gethash| class *effective-slots*)))
    (unless table
      (setq table (el:|make-hash-table| 'el:|:test| 'el:|eq|))
      (when (class-finalized-p class)
        (dolist (slot (class-slots class))
          (el:|puthash| (slot-definition-name slot) slot table))
        (el:|puthash| class table *effective-slots*)))
    (el:|gethash| slot-name table)))

(defun slot-value (object slot-name)
  (let ((instance (funcallable-instance-of object)))
    (if (standard-slots-p instance)
        (std-slot-value object slot-name)
        (with-slot-place (object slot-name index slot)
          (el:|aref| object index)
          (values (slot-value-using-class (class-of object) object slot))
          (values (slot-missing (class-of object) object slot-name
                                'slot-value))))))

(defun (setf std-slot-value) (new-value object slot-name)
  (let* ((instance (funcallable-instance-of object))
         (location (el:|gethash| slot-name (cdr (current-layout instance)))))
    (if location
        (setf (slot-contents (instance-slots instance) location) new-value)
        (slot-missing (class-of object) object slot-name 'setf new-value)))
  new-value)
(defun (setf slot-value) (new-value object slot-name)
  (let ((instance (funcallable-instance-of object)))
    (if (standard-slots-p instance)
        (setf (std-slot-value object slot-name) new-value)
        (with-slot-place (object slot-name index slot)
          (el:|aset| object index new-value)
          (set-slot-value-using-class new-value (class-of object) object slot)
          (slot-missing (class-of object) object slot-name 'setf new-value))))
  new-value)

(defun std-slot-boundp (object slot-name)
  (let* ((instance (funcallable-instance-of object))
         (location (el:|gethash| slot-name (cdr (current-layout instance)))))
    (if location
        (not (eq secret-unbound-value
                 (slot-contents (instance-slots instance) location)))
        (not (null (slot-missing (class-of object) object slot-name
                                 'slot-boundp))))))
(defun slot-boundp (object slot-name)
  (let ((instance (funcallable-instance-of object)))
    (if (standard-slots-p instance)
        (std-slot-boundp object slot-name)
        (with-slot-place (object slot-name index slot)
          t
          (values (slot-boundp-using-class (class-of object) object slot))
          (not (null (slot-missing (class-of object) object slot-name
                                   'slot-boundp)))))))

(defun std-slot-makunbound (object slot-name)
  (let* ((instance (funcallable-instance-of object))
         (location (el:|gethash| slot-name (cdr (current-layout instance)))))
    (if location
        (setf (slot-contents (instance-slots instance) location)
              secret-unbound-value)
        (slot-missing (class-of object) object slot-name 'slot-makunbound)))
  object)
(defun slot-makunbound (object slot-name)
  (let ((instance (funcallable-instance-of object)))
    (if (standard-slots-p instance)
        (std-slot-makunbound object slot-name)
        (with-slot-place (object slot-name index slot)
          (error "The slot ~S of ~S can't be unbound." slot-name object)
          (slot-makunbound-using-class (class-of object) object slot)
          (slot-missing (class-of object) object slot-name 'slot-makunbound))))
  object)

(defun std-slot-exists-p (object slot-name)
  (let ((instance (funcallable-instance-of object)))
    (not (null (el:|gethash| slot-name (cdr (current-layout instance)))))))
(defun slot-exists-p (object slot-name)
  (let ((instance (funcallable-instance-of object)))
    (if (standard-slots-p instance)
        (std-slot-exists-p object slot-name)
        (with-slot-place (object slot-name index slot) t t nil))))

;;; Redefined classes.  An instance gets its new slots when they are next
;;; needed.

(defun same-layout-p (layout1 layout2)
  (and (eql (car layout1) (car layout2))
       (= (el:|hash-table-count| (cdr layout1))
          (el:|hash-table-count| (cdr layout2)))
       (progn
         (el:|maphash| #'(lambda (name location)
                           (unless (eql location
                                        (el:|gethash| name (cdr layout2)))
                             (return-from same-layout-p nil)))
                       (cdr layout1))
         t)))

(defun update-class-layout (class &optional forcep)
  "Make the instances of CLASS obsolete if they have a different layout."
  (el:|remhash| class *effective-slots*)
  (el:|remhash| class *slot-initializations*)
  (let ((old (el:|gethash| class *class-slot-layouts*)))
    (when old
      (let ((new (make-slot-layout (class-slots class))))
        (when (or forcep (not (same-layout-p old new)))
          (setf (car old) nil)
          (el:|puthash| class new *class-slot-layouts*))))))

(defun update-obsolete-instance (instance)
  (let* ((class (std-instance-class instance))
         (old-locations (cdr (std-instance-layout instance)))
         (old-slots (std-instance-slots instance))
         (layout (class-slot-layout class))
         (slots (allocate-slot-storage (car layout) secret-unbound-value))
         (added ())
         (discarded ())
         (property-list ()))
    (el:|maphash| #'(lambda (name location)
                      (let ((old-location (el:|gethash| name old-locations)))
                        (cond ((consp location))
                              (old-location
                               (setf (slot-contents slots location)
                                     (slot-contents old-slots old-location)))
                              (t
                               (push name added)))))
                  (cdr layout))
    (el:|maphash| #'(lambda (name old-location)
                      (let ((location (el:|gethash| name (cdr layout))))
                        (unless (or location (consp old-location))
                          (push name discarded))
                        (unless (or (consp old-location) (integerp location))
                          (let ((value (slot-contents old-slots old-location)))
                            (unless (eq value secret-unbound-value)
                              (setq property-list
                                    (list* name value property-list)))))))
                  old-locations)
    (setf (std-instance-slots instance) slots
          (std-instance-layout instance) layout)
    (update-instance-for-redefined-class
      instance added discarded property-list)
    (std-instance-layout instance)))

;;; class-of

(defun class-of (x)
  (cond ((instance-p x)
         (instance-class x))
        ((or (symbolp x) (el:|numberp| x) (el:|stringp| x))
         (built-in-class-of x))
        (t
         (let ((instance (el:|clos-funcallable-object| x)))
           (if instance
               (instance-class instance)
               (built-in-class-of x))))))

;; emacs-cl: structure instances (including the built-in conditions) have
;; the class emacs-cl mirrors for each structure type; see cl-clos.el.
(defun built-in-class-of (x)
  (or (values (el:|gethash| (el:|built-in-class-name| x) el:|clos-classes|))
      (find-class (if (el:|structurep| x) 'structure-object 't))))

;;; subclassp and sub-specializer-p

(defun subclassp (c1 c2)
  (not (null (el:|clos-subclassp| c1 c2))))

(defun sub-specializer-p (c1 c2 c-arg)
  (cond ((eql-specializer-p c1) (not (eql-specializer-p c2)))
        ((eql-specializer-p c2) nil)
        (t
         (let ((cpl (class-precedence-list c-arg)))
           (not (null (find c2 (cdr (member c1 cpl)))))))))

;;; An EQL specializer is an instance, but isn't made with make-instance.

(defvar the-class-eql-specializer nil)

(defun eql-specializer-p (x)
  (and (instance-p x)
       (eq (std-instance-class x) the-class-eql-specializer)))

(defun eql-specializer-object (specializer)
  (std-slot-value specializer 'object))

(defvar *eql-specializers* (make-hash-table :test #'eql))

(defun intern-eql-specializer (object)
  (or (gethash object *eql-specializers*)
      (let ((specializer (std-allocate-instance the-class-eql-specializer)))
        (setf (std-slot-value specializer 'object) object
              (std-slot-value specializer 'direct-methods) ()
              (gethash object *eql-specializers*) specializer))))

(defun specializer-direct-generic-functions (specializer)
  (remove-duplicates (mapcar #'method-generic-function
                             (specializer-direct-methods specializer))))

(defun specializer-direct-methods (specializer)
  (slot-value specializer 'direct-methods))
(defun (setf specializer-direct-methods) (new-value specializer)
  (setf (slot-value specializer 'direct-methods) new-value))

;;; Dependents.  Clostrophilia supplies the generic functions that add, remove
;;; and update them, which nothing can use before they're loaded.  A dependent
;;; hears of the initialization arguments of a class or a generic function
;;; that's initialized again, and of the methods that come and go.

(defvar *dependents*
  (el:|make-hash-table| 'el:|:test| 'el:|eq| 'el:|:weakness| 'el:|key|))

(defun dependents (metaobject)
  (values (el:|gethash| metaobject *dependents*)))
(defun (setf dependents) (new-value metaobject)
  (if new-value
      (el:|puthash| metaobject new-value *dependents*)
      (el:|remhash| metaobject *dependents*))
  new-value)

(defun note-update (metaobject initargs)
  (when (or (dependents metaobject)
            (not (member (class-of metaobject)
                         (list the-class-standard-class
                               the-class-standard-gf
                               the-class-structure-class
                               the-class-funcallable-standard-class))))
    (when (fboundp 'map-dependents)
      (map-dependents metaobject
                      #'(lambda (dependent)
                          (apply #'update-dependent metaobject dependent
                                 initargs))))))

;;;
;;; Class metaobjects and standard-class
;;;

(defparameter the-defclass-class  ;class's defclass form
 '(defclass class (mop::specializer)
      ((name :initarg :name)              ; :accessor class-name
       (direct-superclasses               ; :accessor class-direct-superclasses
        :initform ())
       (direct-slots :initform ())        ; :accessor class-direct-slots
       (direct-default-initargs :initform ())
       (default-initargs :initform ())    ; :accessor class-default-initargs
       (class-precedence-list :initform ()) ; :accessor class-precedence-list
       (effective-slots)                  ; :accessor class-slots
       (direct-subclasses :initform ())   ; :accessor class-direct-subclasses
       (documentation :initform nil)
       (direct-methods :initform ()))))   ; :accessor class-direct-methods

;;; Defining the metaobject slot accessor function as regular functions 
;;; greatly simplifies the implementation without removing functionality.
 
(defun class-name (class) (std-slot-value class 'name))
(defun (setf class-name) (new-value class)
  (setf (slot-value class 'name) new-value))

(defun class-direct-superclasses (class)
  (slot-value class 'direct-superclasses))
(defun (setf class-direct-superclasses) (new-value class)
  (setf (slot-value class 'direct-superclasses) new-value))

(defun class-direct-slots (class)
  (slot-value class 'direct-slots))
(defun (setf class-direct-slots) (new-value class)
  (setf (slot-value class 'direct-slots) new-value))

(defun class-precedence-list (class)
  (slot-value class 'class-precedence-list))
(defun (setf class-precedence-list) (new-value class)
  (setf (slot-value class 'class-precedence-list) new-value))

(defun class-slots (class)
  (slot-value class 'effective-slots))
(defun (setf class-slots) (new-value class)
  (setf (slot-value class 'effective-slots) new-value))

(defun class-direct-default-initargs (class)
  (slot-value class 'direct-default-initargs))
(defun class-default-initargs (class)
  (slot-value class 'default-initargs))

(defun class-finalized-p (class)
  (not (null (class-precedence-list class))))

(defvar *class-prototypes*
  (el:|make-hash-table| 'el:|:test| 'el:|eq| 'el:|:weakness| 'el:|key|))

(defun class-prototype (class)
  (or (el:|gethash| class *class-prototypes*)
      (el:|puthash| class (allocate-instance class) *class-prototypes*)))

;;; The locations are those of slot-definition-location.
(defun standard-instance-access (instance location)
  (slot-contents (std-instance-slots (funcallable-instance-of instance))
                 location))
(defun (setf standard-instance-access) (new-value instance location)
  (setf (slot-contents (std-instance-slots (funcallable-instance-of instance))
                       location)
        new-value))

(defun funcallable-standard-instance-access (instance location)
  (standard-instance-access instance location))
(defun (setf funcallable-standard-instance-access) (new-value instance location)
  (setf (standard-instance-access instance location) new-value))

(defun class-direct-subclasses (class)
  (slot-value class 'direct-subclasses))
(defun (setf class-direct-subclasses) (new-value class)
  (setf (slot-value class 'direct-subclasses) new-value))

(defun class-direct-methods (class)
  (slot-value class 'direct-methods))
(defun (setf class-direct-methods) (new-value class)
  (setf (slot-value class 'direct-methods) new-value))

;;; defclass

(defmacro defclass (name direct-superclasses direct-slots
                    &rest options)
  (check-defclass-form direct-slots options)
  `(ensure-class ',name
     :direct-superclasses
       ,(canonicalize-direct-superclasses direct-superclasses)
     :direct-slots
       ,(canonicalize-direct-slots direct-slots)
     ,@(canonicalize-defclass-options options)))

(defun check-defclass-form (direct-slots options)
  (flet ((check-distinct (keys)
           (unless (= (length (remove-duplicates keys)) (length keys))
             (error 'program-error)))
         (keys (plist)
           (mapplist (lambda (key value) (declare (ignore value)) key) plist)))
    (check-distinct (mapcar (lambda (slot) (if (consp slot) (car slot) slot))
                            direct-slots))
    (dolist (slot direct-slots)
      (when (consp slot)
        (check-distinct (remove-if (lambda (key)
                                     (member key '(:initarg :reader :writer
                                                   :accessor)))
                                   (keys (cdr slot))))))
    (check-distinct (mapcar #'car options))
    (check-distinct (keys (cdr (assoc :default-initargs options))))))

(defun canonicalize-direct-slots (direct-slots)
   `(list ,@(mapcar #'canonicalize-direct-slot direct-slots)))

(defun canonicalize-direct-slot (spec)
  (if (symbolp spec)
      `(list :name ',spec)
      (let ((name (car spec))
            (initfunction nil)
            (initform nil)
            (initargs ())
            (readers ())
            (writers ())
            (other-options ()))
        (do ((olist (cdr spec) (cddr olist)))
            ((null olist))
          (case (car olist)
            (:initform
             (setq initfunction
                   `(function (lambda () ,(cadr olist))))
             (setq initform `',(cadr olist)))
            (:initarg 
             (push-on-end (cadr olist) initargs))
            (:reader 
             (push-on-end (cadr olist) readers))
            (:writer 
             (push-on-end (cadr olist) writers))
            (:accessor
             (push-on-end (cadr olist) readers)
             (push-on-end `(setf ,(cadr olist)) writers))
            (otherwise 
             (push-on-end `',(car olist) other-options)
             (push-on-end `',(cadr olist) other-options))))
        `(list
           :name ',name
           ,@(when initfunction
               `(:initform ,initform
                 :initfunction ,initfunction))
           ,@(when initargs `(:initargs ',initargs))
           ,@(when readers `(:readers ',readers))
           ,@(when writers `(:writers ',writers))
           ,@other-options))))

(defun canonicalize-direct-superclasses (direct-superclasses)
  `(list ,@(mapcar #'canonicalize-direct-superclass direct-superclasses)))

(defun canonicalize-direct-superclass (class-name)
  `',class-name)

(defun canonicalize-defclass-options (options)
  (mapappend #'canonicalize-defclass-option
             (if (assoc :default-initargs options)
                 options
                 (cons '(:default-initargs) options))))

(defun canonicalize-defclass-option (option)
  (case (car option)
    (:metaclass
      (list ':metaclass
       `(find-class ',(cadr option))))
    (:default-initargs
     (list :direct-default-initargs
           `(list ,@(mapplist
                     (lambda (key form)
                       `(list ',key ',form (lambda () ,form)))
                     (cdr option)))))
    (t (list `',(car option) `',(cadr option)))))

;;; find-class

(defun find-class (symbol &optional (errorp t) environment)
  (declare (ignore environment))
  (let ((class (el:|gethash| symbol el:|clos-classes|)))
    (if (and (null class) errorp)
        (error "No class named ~S." symbol)
        class)))

(defun (setf find-class) (new-value symbol &optional errorp environment)
  (declare (ignore errorp environment))
  (if new-value
      (el:|puthash| symbol new-value el:|clos-classes|)
      (el:|remhash| symbol el:|clos-classes|))
  new-value)

(defun forget-all-classes ()
  (el:|clrhash| el:|clos-classes|)
  (values))

;;; Ensure class

;; A class is redefined in place if its name and metaclass stay the same.
(defun ensure-class (name &rest all-keys)
  (let ((previous (find-class name nil)))
    (if (or (null previous) (standard-metaclass-p (class-of previous)))
        (apply #'std-ensure-class previous name all-keys)
        (values (apply #'ensure-class-using-class previous name all-keys)))))

(defun std-ensure-class (previous name
                         &rest all-keys
                         &key (metaclass nil metaclassp) direct-superclasses
                         &allow-other-keys)
  (let ((superclasses (mapcar #'ensure-superclass direct-superclasses)))
    (when (and previous (eq (class-of previous) the-class-built-in-class))
      (error 'program-error))
    ;; A class inherits the ability to be called.
    (cond ((not metaclassp)
           (setq metaclass
                 (if (and the-class-funcallable-standard-class
                          (find the-class-funcallable-standard-class
                                superclasses :key #'class-of))
                     the-class-funcallable-standard-class
                     the-class-standard-class)))
          ((symbolp metaclass)
           (setq metaclass (find-class metaclass))))
    (let* ((keys (list* :name name :direct-superclasses superclasses
                        (remove-keywords
                          '(:name :direct-superclasses :metaclass) all-keys)))
           (redefinep (and previous
                           (eq (std-slot-value previous 'name) name)
                           (eq (class-of previous) metaclass)
                           (not (eq metaclass the-class-structure-class))))
           (class
             (cond ((not (standard-metaclass-p metaclass))
                    (cond (redefinep
                           (apply #'reinitialize-instance previous keys)
                           previous)
                          (t (apply #'make-instance metaclass keys))))
                   (t
                    (check-class-keywords keys)
                    (cond (redefinep
                           (apply #'std-initialize-class previous t keys)
                           (note-update previous keys)
                           previous)
                          (t (apply #'make-instance-standard-class
                                    metaclass keys)))))))
      (unless redefinep
        (setf (find-class name) class)
        (resolve-forward-references name class))
      class)))

(defun check-class-keywords (keys)
  (flet ((check (plist allowed)
           (mapplist (lambda (key value)
                       (declare (ignore value))
                       (unless (member key allowed) (error 'program-error)))
                     plist)))
    (check keys '(:name :direct-superclasses :direct-slots
                  :direct-default-initargs :documentation))
    (dolist (slot (getf keys :direct-slots))
      (check slot '(:name :initform :initfunction :initargs :readers :writers
                    :allocation :type :documentation)))))

;;; Superclasses that aren't defined yet are instances of
;;; forward-referenced-class, which find-class doesn't find.

(defvar the-class-forward-referenced-class nil)
(defvar *forward-referenced-classes* (make-hash-table :test #'eq))

(defun ensure-superclass (designator)
  (cond ((not (symbolp designator)) designator)
        ((find-class designator (null the-class-forward-referenced-class)))
        ((gethash designator *forward-referenced-classes*))
        (t
         (let ((class (std-allocate-instance
                        the-class-forward-referenced-class)))
           (dolist (slot (class-slots (class-of class)))
             (setf (slot-value class (slot-definition-name slot)) ()))
           (setf (slot-value class 'name) designator
                 (gethash designator *forward-referenced-classes*) class)))))

(defun resolve-forward-references (name class)
  (let ((reference (gethash name *forward-referenced-classes*)))
    (when reference
      (remhash name *forward-referenced-classes*)
      (dolist (subclass (class-direct-subclasses reference))
        (setf (class-direct-superclasses subclass)
              (substitute class reference (class-direct-superclasses subclass)))
        (pushnew subclass (class-direct-subclasses class))
        (finalize-if-possible subclass)))))

;;; The metaclasses that need no generic functions to make a class.

(defvar the-class-built-in-class nil)
(defvar the-class-structure-class nil)
(defvar the-class-funcallable-standard-class nil)

(defun standard-metaclass-p (metaclass)
  (or (eq metaclass the-class-standard-class)
      (eq metaclass the-class-structure-class)
      (el:|memq| metaclass *standard-slot-metaclasses*)))

(defun default-direct-superclass (metaclass)
  (find-class (cond ((eq metaclass the-class-structure-class) 'structure-object)
                    ((eq metaclass the-class-funcallable-standard-class)
                     'mop:funcallable-standard-object)
                    (t 'standard-object))))

;;; make-instance-standard-class creates and initializes an instance of
;;; standard-class without falling into method lookup.  However, it cannot be
;;; called until standard-class itself exists.

(defun make-instance-standard-class 
       (metaclass &rest all-keys &key name &allow-other-keys)
  (let ((class (std-allocate-instance metaclass)))
    (setf (slot-value class 'name) name)
    (setf (class-direct-subclasses class) ())
    (setf (class-direct-methods class) ())
    (setf (class-direct-superclasses class) ())
    (setf (class-direct-slots class) ())
    (setf (class-precedence-list class) ())
    (apply #'std-initialize-class class t all-keys)
    class))

(defun std-initialize-class
       (class initializep
        &key (direct-superclasses nil superclassesp) (direct-slots nil slotsp)
             (direct-default-initargs nil default-initargsp)
             (documentation nil documentationp)
        &allow-other-keys)
  "Set the properties of CLASS that are given, or all if INITIALIZEP."
  (when (or initializep documentationp)
    (setf (slot-value class 'documentation) documentation))
  (when (or initializep default-initargsp)
    (setf (slot-value class 'direct-default-initargs) direct-default-initargs))
  (when (or initializep superclassesp)
    (let ((supers
            (or (mapcar #'ensure-superclass direct-superclasses)
                (list (default-direct-superclass (class-of class))))))
      (when (member class (mapappend #'collect-superclasses* supers))
        (error "~S can't be a superclass of itself." class))
      (dolist (superclass supers)
        (unless (or (and (standard-metaclass-p (class-of class))
                         (standard-metaclass-p (class-of superclass)))
                    (eq (class-of superclass)
                        the-class-forward-referenced-class)
                    (validate-superclass class superclass))
          (error "~S can't be a superclass of ~S, because their metaclasses ~
                  are incompatible." superclass class)))
      (dolist (superclass (class-direct-superclasses class))
        (if (standard-metaclass-p (class-of superclass))
            (std-remove-direct-subclass superclass class)
            (remove-direct-subclass superclass class)))
      (setf (class-direct-superclasses class) supers)
      (dolist (superclass supers)
        (if (standard-metaclass-p (class-of superclass))
            (std-add-direct-subclass superclass class)
            (add-direct-subclass superclass class)))))
  (when (or initializep slotsp)
    (let* ((old-slots (class-direct-slots class))
           (slots
             (mapcar #'(lambda (slot-properties)
                         (ensure-direct-slot-definition class old-slots
                                                        slot-properties))
                     direct-slots)))
      (dolist (slot old-slots)
        (dolist (reader (slot-definition-readers slot))
          (remove-accessor-method reader (list class)))
        (dolist (writer (slot-definition-writers slot))
          (remove-accessor-method writer (list (find-class 't) class))))
      (setf (class-direct-slots class) slots)
      (dolist (direct-slot slots)
        (dolist (reader (slot-definition-readers direct-slot))
          (add-reader-method 
            class reader direct-slot))
        (dolist (writer (slot-definition-writers direct-slot))
          (add-writer-method 
            class writer direct-slot)))))
  (finalize-if-possible class)
  (values))

(defun std-add-direct-subclass (superclass subclass)
  (pushnew subclass (class-direct-subclasses superclass)))

(defun std-remove-direct-subclass (superclass subclass)
  (setf (class-direct-subclasses superclass)
        (remove subclass (class-direct-subclasses superclass))))

(defun ensure-direct-slot-definition (class old-slots properties)
  "Shared slots keep their values when a class is redefined."
  (let ((slot (make-direct-slot-definition class properties)))
    (when (eq (slot-definition-allocation slot) :class)
      (let ((old (find (slot-definition-name slot) old-slots
                       :key #'slot-definition-name)))
        (setf (slot-definition-shared-cell slot)
              (or (and old (slot-definition-shared-cell old))
                  (list secret-unbound-value)))))
    slot))

(defun remove-accessor-method (name specializers)
  (let* ((gf (find-generic-function name nil))
         (method (and gf (std-find-method gf () specializers nil))))
    (when method (remove-method gf method))))

(defun finalize-if-possible (class)
  "Finalize CLASS and its subclasses unless a superclass isn't defined yet."
  (cond ((every #'class-finalized-p (class-direct-superclasses class))
         (funcall (if (standard-metaclass-p (class-of class))
                      #'std-finalize-inheritance
                      #'finalize-inheritance)
                  class))
        (t
         (setf (class-precedence-list class) ())))
  (mapc #'finalize-if-possible (class-direct-subclasses class)))

;;; Slot definition metaobjects

;;; Making the first classes takes slot definitions, before their classes can
;;; exist.  Until finish-slot-definitions gives them a class, they have all
;;; the slots of either kind, in this layout.

(defvar the-class-standard-direct-slot-definition nil)
(defvar the-class-standard-effective-slot-definition nil)

(defparameter *first-slot-definition-layout*
  (let ((names '(name initargs initform initfunction readers writers allocation
                 type documentation location shared-cell))
        (locations (el:|make-hash-table| 'el:|:test| 'el:|eq|))
        (size 0))
    (dolist (name names)
      (el:|puthash| name size locations)
      (incf size))
    (cons size locations)))

(defun allocate-slot-definition (class)
  (if class
      (std-allocate-instance class)
      (allocate-std-instance
        'tba
        (allocate-slot-storage (car *first-slot-definition-layout*)
                               secret-unbound-value)
        *first-slot-definition-layout*)))

(defun finish-slot-definition (slot class)
  (when (eq (std-instance-class slot) 'tba)
    (let ((new (std-allocate-instance class)))
      (dolist (definition (class-slots class))
        (let ((name (slot-definition-name definition)))
          (setf (std-slot-value new name)
                (if (std-slot-boundp slot name)
                    (std-slot-value slot name)
                    nil))))
      (setf (std-instance-slots slot) (std-instance-slots new)
            (std-instance-layout slot) (std-instance-layout new)
            (std-instance-class slot) class))))

(defun finish-slot-definitions ()
  "Give the slot definitions made so far a class."
  (el:|maphash|
    #'(lambda (name class)
        (declare (ignore name))
        (dolist (slot (class-direct-slots class))
          (finish-slot-definition slot the-class-standard-direct-slot-definition))
        (dolist (slot (class-slots class))
          (finish-slot-definition
            slot the-class-standard-effective-slot-definition)))
    el:|clos-classes|))

(defun make-standard-slot-definition
       (class &key name (initargs ()) (initform nil) (initfunction nil)
                   (readers ()) (writers ()) (allocation :instance) (type t)
                   (documentation nil))
  (let ((slot (allocate-slot-definition class)))
    (setf (std-slot-value slot 'name) name
          (std-slot-value slot 'initargs) initargs
          (std-slot-value slot 'initform) initform
          (std-slot-value slot 'initfunction) initfunction
          (std-slot-value slot 'allocation) allocation
          (std-slot-value slot 'type) type
          (std-slot-value slot 'documentation) documentation
          (std-slot-value slot 'shared-cell) nil)
    (when (std-slot-exists-p slot 'readers)
      (setf (std-slot-value slot 'readers) readers
            (std-slot-value slot 'writers) writers))
    (when (std-slot-exists-p slot 'location)
      (setf (std-slot-value slot 'location) nil))
    slot))

(defun make-direct-slot-definition (class properties)
  "Make a direct slot definition for CLASS."
  (note-slot-documentation
    (if (standard-metaclass-p (class-of class))
        (apply #'make-standard-slot-definition
               the-class-standard-direct-slot-definition properties)
        (apply #'make-instance
               (apply #'direct-slot-definition-class class properties)
               properties))))

(defun make-effective-slot-definition (class properties)
  (note-slot-documentation
    (if (standard-metaclass-p (class-of class))
        (apply #'make-standard-slot-definition
               the-class-standard-effective-slot-definition properties)
        (apply #'make-instance
               (apply #'effective-slot-definition-class class properties)
               properties))))

(defun note-slot-documentation (slot)
  (let ((string (std-slot-value slot 'documentation)))
    (when string
      (setf (documentation slot 't) string)))
  slot)

(defun slot-definition-name (slot) (std-slot-value slot 'name))
(defun slot-definition-initargs (slot) (std-slot-value slot 'initargs))
(defun slot-definition-initform (slot) (std-slot-value slot 'initform))
(defun slot-definition-initfunction (slot) (std-slot-value slot 'initfunction))
(defun slot-definition-allocation (slot) (std-slot-value slot 'allocation))
(defun slot-definition-type (slot) (std-slot-value slot 'type))
(defun slot-definition-readers (slot) (std-slot-value slot 'readers))
(defun slot-definition-writers (slot) (std-slot-value slot 'writers))

(defun slot-definition-location (slot) (std-slot-value slot 'location))
(defun (setf slot-definition-location) (new-value slot)
  (setf (std-slot-value slot 'location) new-value))

;;; The cell that holds the value of a slot with :CLASS allocation.
(defun slot-definition-shared-cell (slot) (std-slot-value slot 'shared-cell))
(defun (setf slot-definition-shared-cell) (new-value slot)
  (setf (std-slot-value slot 'shared-cell) new-value))

;;; finalize-inheritance

(defun std-finalize-inheritance (class) 
  (dolist (superclass (class-direct-superclasses class))
    (unless (class-finalized-p superclass)
      (if (eq (class-of superclass) the-class-forward-referenced-class)
          (error "The class ~S has the undefined superclass ~S."
                 (class-name class) (class-name superclass))
          (finalize-inheritance superclass))))
  (let ((old (class-precedence-list class))
        (new (funcall (if (standard-metaclass-p (class-of class))
                          #'std-compute-class-precedence-list
                          #'compute-class-precedence-list)
                      class)))
    (setf (class-precedence-list class) new)
    (when (and old (not (and (= (length old) (length new))
                             (every #'eq old new))))
      (forget-effective-methods)))
  (setf (class-slots class)
        (funcall (if (standard-metaclass-p (class-of class))
                     #'std-compute-slots
                     #'compute-slots)
                 class))
  (set-slot-locations (class-slots class))
  (update-class-layout class)
  (forget-valid-initargs)
  (setf (slot-value class 'default-initargs)
        (funcall (if (standard-metaclass-p (class-of class))
                     #'std-compute-default-initargs
                     #'compute-default-initargs)
                 class))
  ;; Only the class that introduces a shared slot initializes its cell.
  (dolist (direct (class-direct-slots class))
    (let ((cell (slot-definition-shared-cell direct)))
      (when cell
        (let* ((effective (find (slot-definition-name direct) (class-slots class)
                                :key #'slot-definition-name))
               (initfunction (slot-definition-initfunction effective)))
          (when (and initfunction (eq (car cell) secret-unbound-value))
            (setf (car cell) (funcall initfunction)))))))
  (values))

(defun std-compute-default-initargs (class)
  (let ((initargs ()))
    (dolist (superclass (class-precedence-list class) (nreverse initargs))
      (dolist (initarg (class-direct-default-initargs superclass))
        (unless (assoc (car initarg) initargs)
          (push initarg initargs))))))

;;; Class precedence lists

(defun std-compute-class-precedence-list (class)
  (let ((supers (class-direct-superclasses class)))
    (if (and supers (null (cdr supers)))
        ;; The general rule comes to this for single inheritance.
        (cons class (class-precedence-list (car supers)))
        (let ((classes-to-order (collect-superclasses* class)))
          (topological-sort classes-to-order
                            (remove-duplicates
                              (mapappend #'local-precedence-ordering
                                         classes-to-order))
                            #'std-tie-breaker-rule)))))

;;; topological-sort implements the standard algorithm for topologically
;;; sorting an arbitrary set of elements while honoring the precedence
;;; constraints given by a set of (X,Y) pairs that indicate that element
;;; X must precede element Y.  The tie-breaker procedure is called when it
;;; is necessary to choose from multiple minimal elements; both a list of 
;;; candidates and the ordering so far are provided as arguments.

(defun topological-sort (elements constraints tie-breaker)
  (let ((remaining-constraints constraints)
        (remaining-elements elements)
        (result ())) 
    (do () (nil)
     (let ((minimal-elements 
            (remove-if
             #'(lambda (class)
                 (member class remaining-constraints
                         :key #'cadr))
             remaining-elements)))
       (when (null minimal-elements)
             (if (null remaining-elements)
                 (return-from topological-sort result)
               (error "Inconsistent precedence graph.")))
       (let ((choice (if (null (cdr minimal-elements))
                         (car minimal-elements)
                       (funcall tie-breaker
                                minimal-elements
                                result))))
         (setq result (append result (list choice)))
         (setq remaining-elements
               (remove choice remaining-elements))
         (setq remaining-constraints
               (remove choice
                       remaining-constraints
                       :test #'member)))))))

;;; In the event of a tie while topologically sorting class precedence lists,
;;; the CLOS Specification says to "select the one that has a direct subclass
;;; rightmost in the class precedence list computed so far."  The same result
;;; is obtained by inspecting the partially constructed class precedence list
;;; from right to left, looking for the first minimal element to show up among
;;; the direct superclasses of the class precedence list constituent.  
;;; (There's a lemma that shows that this rule yields a unique result.)

(defun std-tie-breaker-rule (minimal-elements cpl-so-far)
  (dolist (cpl-constituent (reverse cpl-so-far))
    (let* ((supers (class-direct-superclasses cpl-constituent))
           (common (intersection minimal-elements supers)))
      (when (not (null common))
        (return-from std-tie-breaker-rule (car common))))))

;;; This version of collect-superclasses* isn't bothered by cycles in the class
;;; hierarchy, which sometimes happen by accident.

(defun collect-superclasses* (class)
  (labels ((all-superclasses-loop (seen superclasses)
              (let ((to-be-processed
                       (set-difference superclasses seen)))
                (if (null to-be-processed)
                    superclasses
                    (let ((class-to-process
                             (car to-be-processed)))
                      (all-superclasses-loop
                        (cons class-to-process seen)
                        (union (class-direct-superclasses
                                 class-to-process)
                               superclasses)))))))
    (all-superclasses-loop () (list class))))

;;; The local precedence ordering of a class C with direct superclasses C_1,
;;; C_2, ..., C_n is the set ((C C_1) (C_1 C_2) ...(C_n-1 C_n)).

(defun local-precedence-ordering (class)
  (mapcar #'list 
          (cons class
                (butlast (class-direct-superclasses class)))
          (class-direct-superclasses class)))

;;; Slot inheritance

;; MG: remove has some problems with :test-no
(defun not-my-eq (arg1 arg2)
  (not (eq arg1 arg2)))

(defun std-compute-slots (class)
  (let* ((all-slots (mapappend #'class-direct-slots
                               (class-precedence-list class)))
         (all-names (remove-duplicates 
		     (mapcar #'slot-definition-name all-slots))))
    (mapcar #'(lambda (name)
                (funcall
                 (if (standard-metaclass-p (class-of class))
                     #'std-compute-effective-slot-definition
                     #'compute-effective-slot-definition)
                 class
                 name
                 (remove name all-slots
                         :key #'slot-definition-name
                         :test #'not-my-eq)))
            all-names)))

(defun std-compute-effective-slot-definition (class name direct-slots)
  (let* ((initer (find-if-not #'null direct-slots
                              :key #'slot-definition-initfunction))
         (slot
           (make-effective-slot-definition
             class
             (list
               :name name
               :initform (if initer (slot-definition-initform initer) nil)
               :initfunction (if initer
                                 (slot-definition-initfunction initer)
                                 nil)
               :initargs (remove-duplicates
                           (mapappend #'slot-definition-initargs direct-slots))
               :type (let ((types (remove-duplicates
                                    (remove t (mapcar #'slot-definition-type
                                                      direct-slots))
                                    :test #'equal)))
                       (if (rest types) (cons 'and types) (or (first types) t)))
               :documentation (some #'(lambda (slot)
                                        (std-slot-value slot 'documentation))
                                    direct-slots)
               :allocation (slot-definition-allocation (car direct-slots))))))
    (setf (slot-definition-shared-cell slot)
          (slot-definition-shared-cell (car direct-slots)))
    slot))

;;;
;;; Generic function metaobjects and standard-generic-function
;;;

(defparameter the-defclass-standard-generic-function
 '(defclass standard-generic-function (generic-function)
      ((name :initarg :name)      ; :accessor generic-function-name
       (lambda-list               ; :accessor generic-function-lambda-list
          :initarg :lambda-list)          
       (argument-precedence-order :initarg :argument-precedence-order :initform nil)
       (methods :initform ())     ; :accessor generic-function-methods
       (method-class              ; :accessor generic-function-method-class
          :initarg :method-class)
       (method-combination :initarg :method-combination :initform '(standard))
       (dispatch-state)
       (declarations :initarg :declarations :initform nil)
       (initial-methods :initform ())     ; those of the defgeneric form
       (documentation :initarg :documentation :initform nil))
    (:metaclass mop:funcallable-standard-class)))

(defvar the-class-standard-gf) ;standard-generic-function's class metaobject

(defun generic-function-name (gf)
  (slot-value gf 'name))
(defun (setf generic-function-name) (new-value gf)
  (setf (slot-value gf 'name) new-value))

(defun generic-function-lambda-list (gf)
  (slot-value gf 'lambda-list))
(defun (setf generic-function-lambda-list) (new-value gf)
  (setf (slot-value gf 'lambda-list) new-value))

(defun generic-function-methods (gf)
  (slot-value gf 'methods))
(defun (setf generic-function-methods) (new-value gf)
  (setf (slot-value gf 'methods) new-value))

;; emacs-cl: a generic function is called directly.
(defun generic-function-discriminating-function (gf)
  gf)

(defun generic-function-method-class (gf)
  (slot-value gf 'method-class))
(defun (setf generic-function-method-class) (new-value gf)
  (setf (slot-value gf 'method-class) new-value))

(defun generic-function-method-combination (gf)
  (let ((combination (slot-value gf 'method-combination)))
    ;; DEFGENERIC gives its name and options.
    (if (listp combination)
        (setf (slot-value gf 'method-combination)
              (intern-method-combination combination))
        combination)))
(defun generic-function-declarations (gf)
  (slot-value gf 'declarations))
(defun generic-function-argument-precedence-order (gf)
  (or (slot-value gf 'argument-precedence-order)
      (getf (analyze-lambda-list (generic-function-lambda-list gf))
            ':required-names)))

(defvar the-class-generic-function nil)

(defun generic-function-p (x)
  (and (functionp x)
       (let ((instance (funcallable-instance-of x)))
         (and (instance-p instance)
              (subclassp (std-instance-class instance)
                         the-class-generic-function)))))

;;;
;;; Method metaobjects and standard-method
;;;

(defparameter the-defclass-standard-method
 '(defclass standard-method (method)
   ((lambda-list :initarg :lambda-list)     ; :accessor method-lambda-list
    (qualifiers :initarg :qualifiers)       ; :accessor method-qualifiers
    (specializers :initarg :specializers)   ; :accessor method-specializers
    (body :initarg :body)                   ; :accessor method-body
    (environment :initarg :environment)     ; :accessor method-environment
    (generic-function :initform nil)        ; :accessor method-generic-function
    (function :initarg :function))))        ; :accessor method-function

(defvar the-class-standard-method)    ;standard-method's class metaobject

(defun method-lambda-list (method) (slot-value method 'lambda-list))
(defun (setf method-lambda-list) (new-value method)
  (setf (slot-value method 'lambda-list) new-value))

(defun std-method-qualifiers (method) (slot-value method 'qualifiers))
(defun method-specializers (method) (slot-value method 'specializers))
(defun (setf method-specializers) (new-value method)
  (setf (slot-value method 'specializers) new-value))

(defun method-body (method) (slot-value method 'body))
(defun (setf method-body) (new-value method)
  (setf (slot-value method 'body) new-value))

(defun method-environment (method) (slot-value method 'environment))
(defun (setf method-environment) (new-value method)
  (setf (slot-value method 'environment) new-value))

(defun method-generic-function (method)
  (slot-value method 'generic-function))
(defun (setf method-generic-function) (new-value method)
  (setf (slot-value method 'generic-function) new-value))

(defun method-function (method) (slot-value method 'function))
(defun (setf method-function) (new-value method)
  (setf (slot-value method 'function) new-value))

;;; defgeneric

(defvar *short-method-combinations* (make-hash-table :test 'eq))
(defvar *long-method-combinations* (make-hash-table :test 'eq))
(defvar *long-method-combination-expander* nil)

(dolist (name '(+ append and list max min nconc or progn))
  (setf (gethash name *short-method-combinations*)
        (list name nil)))

(defmacro defgeneric (function-name lambda-list &rest options)
  (check-defgeneric-options options)
  (multiple-value-bind (opts methods)
      (canonicalize-defgeneric-options options)
    `(progn (ensure-defined-generic-function
	     ',function-name 
	     :lambda-list ',lambda-list
	     ,@opts)
	    ,@(mapcar #'(lambda (method)
			  `(note-initial-method
                             (defmethod ,function-name ,@method)))
		      methods)
            (fdefinition ',function-name))))

(defun check-defgeneric-options (options)
  (let ((keys (mapcar #'car options)))
    (dolist (key keys)
      (unless (or (member key '(:method declare))
                  (and (= (count key keys) 1)
                       (or (member key '(:argument-precedence-order
                                         :documentation :method-class
                                         :method-combination
                                         :generic-function-class))
                           ;; That class may have others.
                           (member :generic-function-class keys))))
        (error 'program-error)))))

;;; Evaluating a defgeneric form again replaces the methods it defined.

(defun ensure-defined-generic-function
       (function-name &rest all-keys
                      &key (method-combination '(standard)) &allow-other-keys)
  (let ((gf (find-generic-function function-name nil)))
    (when (and (null gf) (fboundp function-name))
      (error 'program-error))
    (when gf
      (dolist (method (slot-value gf 'initial-methods))
        (when (eq (method-generic-function method) gf)
          (remove-method gf method)))
      (setf (slot-value gf 'initial-methods) ()))
    (apply #'ensure-generic-function function-name
           :method-combination method-combination all-keys)))

(defun note-initial-method (method)
  (push method (slot-value (method-generic-function method) 'initial-methods))
  method)

(defun canonicalize-defgeneric-options (options)
  (let ((canon-opts (mapappend #'canonicalize-defgeneric-option options))
	(res-opts nil)
	(methods nil))
    (do ((opts canon-opts))
	((null opts))
      (let ((key (pop opts)))
	(if (eq key :method)
	    (push (pop opts) methods)
	    (progn (push key res-opts)
		   (push (pop opts) res-opts)))))
    (values (reverse res-opts) (reverse methods))))

(defun canonicalize-defgeneric-option (option)
  (case (car option)
    (:generic-function-class
     (list ':generic-function-class
	   `(find-class ',(cadr option))))
    (:method-class
     (list ':method-class
	   `(find-class ',(cadr option))))
    (:method
     (list ':method
	   `,(cdr option)))
    (:argument-precedence-order
     (list :argument-precedence-order `',(cdr option)))
    (:method-combination
     (list :method-combination `',(cdr option)))
    (declare
     (list :declarations `',(cdr option)))
    (t (list `',(car option) `',(cadr option)))))

(defmacro define-method-combination (name &rest options)
  (if (and options (listp (first options)))
      (if *long-method-combination-expander*
          (funcall *long-method-combination-expander*
                   name (first options) (second options) (cddr options))
          (error "The long method combination expander is unavailable."))
      (destructuring-bind (&key (operator name) identity-with-one-argument documentation)
          options
        (declare (ignore documentation))
        `(progn
           (setf (gethash ',name *short-method-combinations*)
                 '(,operator ,identity-with-one-argument))
           ',name))))

;;; A method combination metaobject stands for a name and options.

(defvar *method-combinations*
  (el:|make-hash-table| 'el:|:test| 'el:|equal|))

(defun intern-method-combination (name-and-options)
  (or (el:|gethash| name-and-options *method-combinations*)
      (let ((combination
              (std-allocate-instance
                (find-class 'standard-method-combination))))
        (setf (std-slot-value combination 'name) (first name-and-options)
              (std-slot-value combination 'options) (rest name-and-options))
        (el:|puthash| name-and-options combination *method-combinations*))))

(defun combination-name-and-options (combination)
  (if (listp combination)
      combination
      (cons (slot-value combination 'name) (slot-value combination 'options))))

;;; find-generic-function looks up a generic function by name.

(defun find-generic-function (name &optional (errorp t))
  (let ((function (and (fboundp name)
                       (not (and (symbolp name)
                                 (or (macro-function name)
                                     (special-operator-p name))))
                       (el:|untraced-fdefinition| name))))
    (cond ((generic-function-p function) function)
          (errorp (error "No generic function named ~S." name))
          (t nil))))

;;; ensure-generic-function

(defun ensure-generic-function (function-name &rest all-keys)
  (let ((gf (find-generic-function function-name nil)))
    (if (or (null gf) (eq (class-of gf) the-class-standard-gf))
        (apply #'std-ensure-generic-function gf function-name all-keys)
        (values (apply #'ensure-generic-function-using-class
                       gf function-name all-keys)))))

(defun std-ensure-generic-function
       (gf function-name
        &rest all-keys
        &key generic-function-class method-class method-combination
             (argument-precedence-order nil order-supplied-p)
             (lambda-list nil lambda-list-supplied-p)
             (documentation nil documentation-supplied-p)
        &allow-other-keys)
  (let ((keys (remove-keywords '(:generic-function-class :method-class
                                 :environment)
                               all-keys)))
    (when (and generic-function-class (symbolp generic-function-class))
      (setq generic-function-class (find-class generic-function-class)))
    (when (and method-class (symbolp method-class))
      (setq method-class (find-class method-class)))
    (when order-supplied-p
      (check-argument-precedence-order
        argument-precedence-order
        (if (or lambda-list-supplied-p (null gf))
            lambda-list
            (generic-function-lambda-list gf))))
    (cond
      (gf
       (when (and generic-function-class
                  (not (eq generic-function-class (class-of gf))))
         (change-class gf generic-function-class))
       (when lambda-list-supplied-p
         (dolist (method (generic-function-methods gf))
           (check-congruence lambda-list (method-lambda-list method)
                             function-name))
         (setf (generic-function-lambda-list gf) lambda-list
               (slot-value gf 'argument-precedence-order) nil))
       (when order-supplied-p
         (setf (slot-value gf 'argument-precedence-order)
               argument-precedence-order))
       (when method-combination
         (setf (slot-value gf 'method-combination) method-combination))
       (when method-class
         (setf (generic-function-method-class gf) method-class))
       (when documentation-supplied-p
         (setf (slot-value gf 'documentation) documentation))
       (finalize-generic-function gf)
       (note-update gf keys)
       gf)
      ((fboundp function-name)
       (error "~S already names a nongeneric function, macro, or special operator."
              function-name))
      (t
       (unless generic-function-class
         (setq generic-function-class the-class-standard-gf))
       (let ((gf (apply (if (eq generic-function-class the-class-standard-gf)
                            #'make-instance-standard-generic-function
                            #'make-instance)
                        generic-function-class
                        :name function-name
                        :method-class (or method-class the-class-standard-method)
                        keys)))
         (setf (fdefinition function-name) gf)
         gf)))))

(defun remove-keywords (keywords plist)
  (cond ((null plist) ())
        ((member (car plist) keywords) (remove-keywords keywords (cddr plist)))
        (t (list* (car plist) (cadr plist)
                  (remove-keywords keywords (cddr plist))))))

(defun check-argument-precedence-order (order lambda-list)
  (let ((required (getf (analyze-lambda-list lambda-list) :required-names)))
    (unless (and (= (length order) (length required))
                 (every (lambda (name) (= (count name order) 1)) required))
      (error 'program-error))))

;;; The generic function made for a method without one accepts keyword
;;; arguments if the method does, but leaves it to each method which ones.

(defun ensure-generic-function-for-method (function-name lambda-list)
  (or (find-generic-function function-name nil)
      (let* ((plist (analyze-lambda-list lambda-list))
             (optionals (getf plist :optional-args))
             (rest-var (getf plist :rest-var)))
        (ensure-generic-function
          function-name :lambda-list
          `(,@(getf plist :required-names)
            ,@(when optionals
                `(&optional ,@(mapcar (lambda (arg)
                                        (if (consp arg) (car arg) arg))
                                      optionals)))
            ,@(when rest-var `(&rest ,rest-var))
            ,@(when (member '&key lambda-list) '(&key)))))))

;;; Congruence of lambda lists

(defun check-congruence (gf-lambda-list method-lambda-list name)
  (let ((gf (analyze-lambda-list gf-lambda-list))
        (method (analyze-lambda-list method-lambda-list)))
    (flet ((same-length-p (key)
             (= (length (getf gf key)) (length (getf method key))))
           (accepts-more-p (plist)
             (or (getf plist :rest-var) (getf plist :key-p))))
      (unless (and (same-length-p :required-args)
                   (same-length-p :optional-args)
                   (eq (null (accepts-more-p gf)) (null (accepts-more-p method)))
                   (or (getf method :allow-other-keys)
                       (not (getf method :key-p))
                       (every (lambda (key) (member key (getf method :keywords)))
                              (getf gf :keywords))))
        (error "The lambda list ~S of a method isn't congruent with ~S, ~
                that of the generic function ~S."
               method-lambda-list gf-lambda-list name)))))

;;; finalize-generic-function

;;; N.B. Same basic idea as finalize-inheritance.  Takes care of recomputing
;;; the discriminating function, and forgetting the effective method functions.

(defun finalize-generic-function (gf)
  (let ((state (slot-value gf 'dispatch-state)))
    (setf (dispatch-kinds state) 'unknown
          (dispatch-minimum state) (length (gf-required-arglist gf))
          (dispatch-maximum state) (gf-maximum-arguments gf)
          (dispatch-cache state) nil))
  (forget-valid-initargs)
  (unless (eq (class-of gf) the-class-standard-gf)
    (mop:set-funcallable-instance-function
     gf (compute-discriminating-function gf)))
  (values))

;;; make-instance-standard-generic-function creates and initializes an
;;; instance of standard-generic-function without falling into method lookup.
;;; However, it cannot be called until standard-generic-function exists.

(defun make-instance-standard-generic-function
       (generic-function-class &key name lambda-list method-class documentation
                                    argument-precedence-order declarations
                                    (method-combination '(standard))
                                    &allow-other-keys)
  (declare (ignore generic-function-class))
  (let ((gf (allocate-generic-function the-class-standard-gf)))
    (setf (slot-value gf 'documentation) documentation)
    (setf (slot-value gf 'declarations) declarations)
    (setf (slot-value gf 'initial-methods) ())
    (setf (generic-function-name gf) name)
    (setf (generic-function-lambda-list gf) lambda-list)
    (setf (slot-value gf 'argument-precedence-order) argument-precedence-order)
    (setf (generic-function-methods gf) ()) 
    (setf (generic-function-method-class gf) method-class)
    (setf (slot-value gf 'method-combination) method-combination)
    (finalize-generic-function gf)
    gf))

;;; defmethod

(defmacro defmethod (&rest args &environment environment)
  (multiple-value-bind (function-name qualifiers
                        lambda-list specializers body)
        (parse-defmethod args)
    (multiple-value-bind (function initargs)
        (method-lambda function-name lambda-list body environment)
      `(ensure-method (ensure-generic-function-for-method ',function-name
                                                          ',lambda-list)
         :lambda-list ',lambda-list
         :qualifiers ',qualifiers
         :specializers ,(canonicalize-specializers specializers)
         :body ,function
         :environment (top-level-environment)
         ,@(mapcar #'(lambda (initarg) `',initarg) initargs)))))

(defun method-lambda (name lambda-list body environment)
  "The form for the function of a method, and more initialization arguments."
  (let ((gf (find-generic-function name nil)))
    (if (or (null gf)
            (and (eq (class-of gf) the-class-standard-gf)
                 (eq (generic-function-method-class gf)
                     the-class-standard-method)))
        (method-function-form name lambda-list body)
        (multiple-value-bind (lambda initargs)
            (make-method-lambda
              gf (class-prototype (generic-function-method-class gf))
              `(lambda ,lambda-list ,body) environment)
          (values `(function ,lambda) initargs)))))

(defun canonicalize-specializers (specializers)
  `(list ,@(mapcar #'canonicalize-specializer specializers)))

(defun canonicalize-specializer (specializer)
  (if (and (consp specializer) (eq (car specializer) 'eql))
      `(intern-eql-specializer ,(cadr specializer))
      `(find-class ',specializer)))

(defun parse-defmethod (args)
  (let ((fn-spec (car args))
        (qualifiers ())
        (specialized-lambda-list nil)
        (body ())
        (parse-state :qualifiers))
    (dolist (arg (cdr args))
       (ecase parse-state
         (:qualifiers
           (if (and (atom arg) (not (null arg)))
               (push-on-end arg qualifiers)
               (progn (setq specialized-lambda-list arg)
                      (setq parse-state :body))))
         (:body (push-on-end arg body))))
    (values fn-spec 
            qualifiers
            (extract-lambda-list specialized-lambda-list)
            (extract-specializers specialized-lambda-list)
            (list* 'block
                   (if (consp fn-spec)
                       (cadr fn-spec)
                       fn-spec)
                   body))))

;;; Several tedious functions for analyzing lambda lists

(defun required-portion (gf args &optional (number-required (length (gf-required-arglist gf))))
  (when (< (length args) number-required)
    (error "Too few arguments to generic function ~S." gf))
  (subseq args 0 number-required))

(defun gf-maximum-arguments (gf)
  "The number of arguments GF accepts, or NIL if there is no limit."
  (let ((lambda-list (generic-function-lambda-list gf)))
    (if (or (member '&rest lambda-list) (member '&key lambda-list))
        nil
        (length (remove '&optional lambda-list)))))

(defun gf-required-arglist (gf)
  (let ((plist
          (analyze-lambda-list 
            (generic-function-lambda-list gf))))
    (getf plist ':required-args)))

(defun extract-lambda-list (specialized-lambda-list)
  (let* ((plist (analyze-lambda-list specialized-lambda-list))
         (requireds (getf plist ':required-names))
         (rv (getf plist ':rest-var))
         (ks (getf plist ':key-args))
         (key-p (getf plist ':key-p))
         (aok (getf plist ':allow-other-keys))
         (opts (getf plist ':optional-args))
         (auxs (getf plist ':auxiliary-args)))
    `(,@requireds 
      ,@(if opts `(&optional ,@opts) ())
      ,@(if rv `(&rest ,rv) ())
      ,@(if key-p `(&key ,@ks) ())
      ,@(if aok '(&allow-other-keys) ())
      ,@(if auxs `(&aux ,@auxs) ()))))

(defun extract-specializer-names (specialized-lambda-list)
  (extract-specializers specialized-lambda-list))

(defun extract-specializers (specialized-lambda-list)
  (let ((plist (analyze-lambda-list specialized-lambda-list)))
    (getf plist ':specializers)))

;; A lambda list is analyzed whenever a method is added to its generic function.
(defvar *analyzed-lambda-lists*
  (el:|make-hash-table| 'el:|:test| 'el:|eq| 'el:|:weakness| 'el:|key|))

(defun analyze-lambda-list (lambda-list)
  (or (el:|gethash| lambda-list *analyzed-lambda-lists*)
      (el:|puthash| lambda-list (compute-lambda-list-analysis lambda-list)
                    *analyzed-lambda-lists*)))

(defun compute-lambda-list-analysis (lambda-list)
  (labels ((make-keyword (symbol)
              (intern (symbol-name symbol)
                      (find-package 'keyword)))
           (get-keyword-from-arg (arg)
              (if (listp arg)
                  (if (listp (car arg))
                      (caar arg)
                      (make-keyword (car arg)))
                  (make-keyword arg))))
    (let ((keys ())           ; Just the keywords
          (key-args ())       ; Keywords argument specs
          (required-names ()) ; Just the variable names
          (required-args ())  ; Variable names & specializers
          (specializers ())   ; Just the specializers
          (rest-var nil)
          (optionals ())
          (auxs ())
          (key-p nil)
          (allow-other-keys nil)
          (state :parsing-required))
      (dolist (arg lambda-list)
        (if (member arg lambda-list-keywords)
          (ecase arg
            (&optional
              (setq state :parsing-optional))
            (&rest
              (setq state :parsing-rest))
            (&key
              (setq key-p t
                    state :parsing-key))
            (&allow-other-keys
              (setq allow-other-keys 't))
            (&aux
              (setq state :parsing-aux)))
          (case state
            (:parsing-required 
             (push-on-end arg required-args)
             (if (listp arg)
                 (progn (push-on-end (car arg) required-names)
                        (push-on-end (cadr arg) specializers))
                 (progn (push-on-end arg required-names)
                        (push-on-end 't specializers))))
            (:parsing-optional (push-on-end arg optionals))
            (:parsing-rest (setq rest-var arg))
            (:parsing-key
             (push-on-end (get-keyword-from-arg arg) keys)
             (push-on-end arg key-args))
            (:parsing-aux (push-on-end arg auxs)))))
      (list  :required-names required-names
             :required-args required-args
             :specializers specializers
             :rest-var rest-var
             :key-p key-p
             :keywords keys
             :key-args key-args
             :auxiliary-args auxs
             :optional-args optionals
             :allow-other-keys allow-other-keys))))

;;; ensure method

(defvar the-class-standard-reader-method nil)
(defvar the-class-standard-writer-method nil)

(defun standard-method-class-p (class)
  (or (eq class the-class-standard-method)
      (eq class the-class-standard-reader-method)
      (eq class the-class-standard-writer-method)))

(defun ensure-method (gf &rest all-keys)
  (let ((new-method
           (apply
              (if (eq (generic-function-method-class gf)
                      the-class-standard-method)
                  #'make-instance-standard-method 
                  #'make-instance)
              (generic-function-method-class gf)
              all-keys)))
    (ensure-method-added gf new-method)))

(defun ensure-method-added (gf method)
  (if (and (eq (class-of gf) the-class-standard-gf)
           (standard-method-class-p (class-of method)))
      (std-add-method gf method)
      (add-method gf method))
  method)

;;; make-instance-standard-method creates and initializes an instance of
;;; standard-method without falling into method lookup.  However, it cannot
;;; be called until standard-method exists.

(defun make-instance-standard-method (method-class 
                                      &key lambda-list qualifiers 
                                           specializers body environment)
  (let ((method (std-allocate-instance method-class)))
    (setf (method-lambda-list method) lambda-list)
    (setf (slot-value method 'qualifiers) qualifiers)
    (setf (method-specializers method) specializers)
    (setf (method-body method) body)
    (setf (method-environment method) environment)
    (setf (method-generic-function method) nil)
    (setf (method-function method) 
          (std-compute-method-function method))
    method))

;;; add-method

;;; N.B. This version first removes any existing method on the generic function
;;; with the same qualifiers and specializers.  It's a pain to develop
;;; programs without this feature of full CLOS.

(defun std-add-method (gf method)
  (let ((old-gf (method-generic-function method)))
    (when (and old-gf (not (eq old-gf gf)))
      (error "~S is already a method of ~S." method old-gf)))
  (check-congruence (generic-function-lambda-list gf) (method-lambda-list method)
                    (generic-function-name gf))
  (let ((old-method
           (std-find-method gf (std-method-qualifiers method)
                               (method-specializers method) nil)))
    (when old-method (std-remove-method gf old-method)))
  (setf (method-generic-function method) gf)
  (push method (generic-function-methods gf))
  (dolist (specializer (method-specializers method))
    (if (standard-specializer-p specializer)
        (std-add-direct-method specializer method)
        (add-direct-method specializer method)))
  (finalize-generic-function gf)
  (note-update gf (list 'add-method method))
  gf)

(defun standard-specializer-p (specializer)
  (let ((class (class-of specializer)))
    (or (eq class the-class-eql-specializer) (standard-metaclass-p class))))

(defun std-add-direct-method (specializer method)
  (pushnew method (specializer-direct-methods specializer)))

(defun std-remove-direct-method (specializer method)
  (setf (specializer-direct-methods specializer)
        (remove method (specializer-direct-methods specializer))))

(defun std-remove-method (gf method)
  (when (eq (method-generic-function method) gf)
    (setf (generic-function-methods gf)
          (remove method (generic-function-methods gf)))
    (setf (method-generic-function method) nil)
    (dolist (specializer (method-specializers method))
      (if (standard-specializer-p specializer)
          (std-remove-direct-method specializer method)
          (remove-direct-method specializer method)))
    (finalize-generic-function gf)
    (note-update gf (list 'remove-method method)))
  gf)

(defun std-find-method (gf qualifiers specializers
                        &optional (errorp t))
  (setq specializers
        (mapcar (lambda (specializer)
                  (if (and (consp specializer) (eq (car specializer) 'eql))
                      (intern-eql-specializer (cadr specializer))
                      specializer))
                specializers))
  (unless (= (length specializers) (length (gf-required-arglist gf)))
    (error "~S has ~D required arguments, but there are ~D specializers."
           gf (length (gf-required-arglist gf)) (length specializers)))
  (let ((method
          (find-if #'(lambda (method)
                       (and (equal qualifiers
                                   (std-method-qualifiers method))
                            (every #'eq specializers
                                   (method-specializers method))))
                   (generic-function-methods gf))))
      (if (and (null method) errorp)
          (error "No such method for ~S." (generic-function-name gf))
          method)))

;;; Reader and write methods

(defun add-reader-method (class fn-name slot)
  (let ((slot-name (slot-definition-name slot)))
    (add-accessor-method
      the-class-standard-reader-method fn-name '(object) (list class) slot
      (let ((layout nil) (location nil))
        #'(lambda (args next-emfun)
            (declare (ignore next-emfun))
            (let ((object (car args)))
              (if (and layout
                       (instance-p object)
                       (eq (instance-layout object) layout)
                       (car layout))
                  (let ((value (el:|aref| (instance-slots object) location)))
                    (if (eq value secret-unbound-value)
                        (slot-value object slot-name)
                        value))
                  (let ((index (cached-location object slot-name)))
                    (when index
                      (setq location index
                            layout (instance-layout object)))
                    (slot-value object slot-name)))))))))

;;; Reader and writer methods remember where they last found the slot.
(defun cached-location (object slot-name)
  "The index of a local slot in the current layout of OBJECT, or NIL."
  (when (standard-slots-p object)
    (let ((location (el:|gethash| slot-name (cdr (current-layout object)))))
      (and (integerp location) location))))

(defun add-writer-method (class fn-name slot)
  (let ((slot-name (slot-definition-name slot)))
    (add-accessor-method
      the-class-standard-writer-method fn-name '(new-value object)
      (list (find-class 't) class) slot
      (let ((layout nil) (location nil))
        #'(lambda (args next-emfun)
            (declare (ignore next-emfun))
            (let ((object (cadr args)))
              (if (and layout
                       (instance-p object)
                       (eq (instance-layout object) layout)
                       (car layout))
                  (el:|aset| (instance-slots object) location (car args))
                  (let ((index (cached-location object slot-name)))
                    (when index
                      (setq location index
                            layout (instance-layout object)))
                    (setf (slot-value object slot-name) (car args))))))))))

(defun add-accessor-method
       (method-class fn-name lambda-list specializers slot function)
  (let* ((class (car (last specializers)))
         (keys (list :lambda-list lambda-list :qualifiers ()
                     :specializers specializers :body function
                     :environment (top-level-environment)))
         (method
           (if (standard-metaclass-p (class-of class))
               (apply #'make-instance-standard-method method-class keys)
               (let ((all-keys (list* :slot-definition slot keys)))
                 (apply #'make-instance
                        (apply (if (eq method-class
                                       the-class-standard-reader-method)
                                   #'reader-method-class
                                   #'writer-method-class)
                               class slot all-keys)
                        all-keys)))))
    (setf (slot-value method 'slot-definition) slot)
    (ensure-method-added
      (ensure-generic-function-for-method fn-name lambda-list) method)
    (values)))

(defun accessor-method-slot-definition (method)
  (slot-value method 'slot-definition))

;;;
;;; Generic function invocation
;;;

;;; apply-generic-function

(defun apply-generic-function (gf args)
  (apply gf args))

;;; The dispatch state of a generic function.  The cache is a tree of EQ hash
;;; tables that map the classes of the arguments to an effective method
;;; function.  It has a level for each required argument that some method
;;; specializes, and, if there are EQL specializers for the argument, another
;;; for the specializer that it matches or NIL.

(defsetf el:|aref| el:|aset|)

(defmacro dispatch-generic-function (state) `(el:|aref| ,state 0))
(defmacro dispatch-cache (state) `(el:|aref| ,state 1))
;; For each required argument, NIL if no method specializes it, a hash table
;; from objects to EQL specializers, or T.  Trailing NILs are left out.  While
;; the cache is empty, this may be UNKNOWN; see dispatch-argument-kinds.
(defmacro dispatch-kinds (state) `(el:|aref| ,state 2))
(defmacro dispatch-minimum (state) `(el:|aref| ,state 3))
(defmacro dispatch-maximum (state) `(el:|aref| ,state 4))

;; emacs-cl: calling the closure calls the function installed with
;; SET-FUNCALLABLE-INSTANCE-FUNCTION, if any.
(defun allocate-raw-instance (class)
  "The instance that holds the slots of an instance of CLASS."
  (unless (class-finalized-p class)
    (finalize-inheritance class))
  (std-allocate-instance class))

(defun allocate-generic-function (class)
  (let* ((entry (cons (std-allocate-instance class) nil))
         (state (el:|make-vector| 5 nil))
         (gf #'(lambda (&rest args)
                 (if (cdr entry)
                     (apply (cdr entry) args)
                     (dispatch state args)))))
    (el:|puthash| gf entry el:|clos-funcallable-objects|)
    (setf (dispatch-generic-function state) gf
          (std-slot-value gf 'dispatch-state) state)
    gf))

(defun allocate-callable-instance (class)
  "An instance of CLASS that calls the function it's given."
  (let* ((entry (cons (allocate-raw-instance class) nil))
         (callable #'(lambda (&rest args)
                       (unless (cdr entry)
                         (error "The funcallable instance has no function installed."))
                       (apply (cdr entry) args))))
    (el:|puthash| callable entry el:|clos-funcallable-objects|)
    callable))

(defun mop:set-funcallable-instance-function (instance function)
  (let ((entry (values (el:|gethash| instance
                                     el:|clos-funcallable-objects|))))
    (unless entry
      (error 'type-error :datum instance
                         :expected-type 'mop:funcallable-standard-object))
    (unless (functionp function)
      (error 'type-error :datum function :expected-type 'function))
    (setf (cdr entry) function)))

(defun dispatch-argument-kinds (state)
  (if (eq (dispatch-kinds state) 'unknown)
      (setf (dispatch-kinds state)
            (compute-argument-kinds (dispatch-generic-function state)))
      (dispatch-kinds state)))

(defun compute-argument-kinds (gf)
  (let ((kinds (make-list (length (gf-required-arglist gf))))
        (the-class-t (find-class 't)))
    (dolist (method (generic-function-methods gf))
      (mapl (lambda (rest specializers)
              (let ((specializer (car specializers)))
                (cond ((eql-specializer-p specializer)
                       (unless (hash-table-p (car rest))
                         (setf (car rest) (make-hash-table :test #'eql)))
                       (setf (gethash (eql-specializer-object specializer)
                                      (car rest))
                             specializer))
                      ((not (or (car rest) (eq specializer the-class-t)))
                       (setf (car rest) t)))))
            kinds (method-specializers method)))
    (let ((last (position nil kinds :test-not #'eq :from-end t)))
      (subseq kinds 0 (if last (1+ last) 0)))))

(defun dispatch (state args)
  (let ((count (el:|length| args))
        (maximum (dispatch-maximum state)))
    (when (and (not (el:|eq| count maximum))
               (or (el:|<| count (dispatch-minimum state))
                   (and maximum (el:|>| count maximum))))
      (error 'program-error)))
  (let ((node (dispatch-cache state))
        (kinds (dispatch-kinds state))
        (rest args))
    (do ()
        ((or (null kinds) (null node)))
      (let ((kind (el:|car| kinds))
            (arg (el:|car| rest)))
        (when kind
          (setq node (el:|gethash| (if (instance-p arg)
                                       (instance-class arg)
                                       (class-of arg))
                                   node))
          (unless (or (eq kind t) (null node))
            (setq node (el:|gethash| (values (gethash arg kind)) node)))))
      (setq kinds (el:|cdr| kinds)
            rest (el:|cdr| rest)))
    (funcall (or node (dispatch-miss state args)) args)))

(defun forget-effective-methods ()
  "Forget what depends on the superclasses of a class."
  (el:|maphash| #'(lambda (function entry)
                    (declare (ignore entry))
                    (when (generic-function-p function)
                      (setf (dispatch-cache
                              (slot-value function 'dispatch-state))
                            nil)))
                el:|clos-funcallable-objects|))

;;; A program that customizes one of the two generic functions for a class of
;;; generic functions should customize the other to match, but often doesn't.
(defun applicable-methods (gf args)
  (if (eq (class-of gf) the-class-standard-gf)
      (std-compute-applicable-methods gf args)
      (multiple-value-bind (methods definitive-p)
          (compute-applicable-methods-using-classes
            gf (mapcar #'class-of (required-portion gf args)))
        (if (and definitive-p
                 (null (cdr (std-compute-applicable-methods
                              #'compute-applicable-methods (list gf args)))))
            methods
            (compute-applicable-methods gf args)))))

(defun dispatch-miss (state args)
  (let* ((gf (dispatch-generic-function state))
         (path (mapcan (lambda (kind arg)
                         (cond ((null kind) '())
                               ((eq kind t) (list (class-of arg)))
                               (t (list (class-of arg)
                                        (values (gethash arg kind))))))
                       (dispatch-argument-kinds state) args))
         (emfun (effective-method-function gf (applicable-methods gf args))))
    (flet ((new-table ()
             (el:|make-hash-table| 'el:|:test| 'el:|eq|)))
      (if (null path)
          (setf (dispatch-cache state) emfun)
          (let ((node (or (dispatch-cache state)
                          (setf (dispatch-cache state) (new-table)))))
            (do ()
                ((null (cdr path)))
              (setq node (or (el:|gethash| (car path) node)
                             (el:|puthash| (car path) (new-table) node))
                    path (cdr path)))
            (el:|puthash| (car path) emfun node))))
    emfun))

;;; compute-discriminating-function

(defun std-compute-discriminating-function (gf)
  (let ((state (slot-value gf 'dispatch-state)))
    #'(lambda (&rest args)
        (dispatch state args))))

(defun effective-method-function (gf methods)
  (if (null methods)
      #'(lambda (args) (apply #'no-applicable-method gf args))
      (check-keywords-first
        gf methods
        (funcall (if (eq (class-of gf) the-class-standard-gf)
                     #'std-compute-effective-method-function
                     #'compute-effective-method-function)
                 gf methods))))

;;; The generic function checks the names of keyword arguments, because each
;;; method must accept those that another applicable method accepts.

(defun check-keywords-first (gf methods emfun)
  (let ((plist (analyze-lambda-list (generic-function-lambda-list gf))))
    (if (getf plist :key-p)
        (let ((positional (+ (length (getf plist :required-args))
                             (length (getf plist :optional-args))))
              (keywords (accepted-keywords
                          (cons (generic-function-lambda-list gf)
                                (mapcar #'method-lambda-list methods)))))
          #'(lambda (args)
              (el:|check-generic-function-keywords| (el:|nthcdr| positional args)
                                            keywords)
              (funcall emfun args)))
        emfun)))

(defun accepted-keywords (lambda-lists)
  "A list of keywords, or T if any are accepted."
  (let ((keywords ()))
    (dolist (lambda-list lambda-lists keywords)
      (let ((plist (analyze-lambda-list lambda-list)))
        (when (getf plist :allow-other-keys)
          (return t))
        (setq keywords (union keywords (getf plist :keywords)))))))

;;; compute-applicable-methods-using-classes

(defun sort-applicable-methods (gf methods required-classes)
  (sort (copy-list methods)
        #'(lambda (m1 m2)
            (funcall (if (eq (class-of gf) the-class-standard-gf)
                         #'std-method-more-specific-p
                         #'method-more-specific-p)
                     gf m1 m2 required-classes))))

(defun std-compute-applicable-methods (gf arguments)
  (let* ((required (required-portion gf arguments))
         (classes (mapcar #'class-of required)))
    (sort-applicable-methods
      gf
      (remove-if-not
        #'(lambda (method)
            (every #'(lambda (specializer argument class)
                       (if (eql-specializer-p specializer)
                           (eql argument (eql-specializer-object specializer))
                           (subclassp class specializer)))
                   (method-specializers method) required classes))
        (generic-function-methods gf))
      classes)))

(defun std-compute-applicable-methods-using-classes (gf classes)
  "The methods applicable to all arguments of CLASSES, and whether these are
the ones for each such argument, whatever EQL specializers there are."
  (let ((methods ()))
    (dolist (method (generic-function-methods gf))
      (let ((applicable t))
        (mapc #'(lambda (specializer class)
                  (cond ((not (eql-specializer-p specializer))
                         (unless (subclassp class specializer)
                           (setq applicable nil)))
                        ((not (eq (class-of (eql-specializer-object specializer))
                                  class))
                         (setq applicable nil))
                        (applicable
                         (setq applicable 'perhaps))))
              (method-specializers method) classes)
        (case applicable
          ((t) (push method methods))
          ((perhaps)
           (return-from std-compute-applicable-methods-using-classes
             (values () nil))))))
    (values (sort-applicable-methods gf methods classes) t)))

;;; method-more-specific-p

(defun std-method-more-specific-p (gf method1 method2 required-classes)
  (let ((first-specializers (method-specializers method1))
        (second-specializers (method-specializers method2))
        (order (slot-value gf 'argument-precedence-order)))
    (flet ((compare (spec1 spec2 arg-class)
             (unless (eq spec1 spec2)
               (return-from std-method-more-specific-p
                 (sub-specializer-p spec1 spec2 arg-class)))))
      (if order
          (let ((required (gf-required-arglist gf)))
            (dolist (name order)
              (let ((index (position name required)))
                (compare (nth index first-specializers)
                         (nth index second-specializers)
                         (nth index required-classes)))))
          (mapc #'compare first-specializers second-specializers required-classes))))
  nil)

;;; apply-methods and compute-effective-method-function

(defun apply-methods (gf args methods)
  (funcall (compute-effective-method-function gf methods)
           args))

(defun primary-method-p (method)
  (null (std-method-qualifiers method)))
(defun before-method-p (method)
  (equal '(:before) (std-method-qualifiers method)))
(defun after-method-p (method)
  (equal '(:after) (std-method-qualifiers method)))
(defun around-method-p (method)
  (equal '(:around) (std-method-qualifiers method)))

(defun short-combination-function (combination primaries)
  (destructuring-bind (name &optional order) combination
    (destructuring-bind (operator identity-p)
        (gethash name *short-method-combinations*)
      (when (eq order :most-specific-last)
        (setq primaries (reverse primaries)))
      (let* ((args (gensym))
             (calls (mapcar (lambda (method)
                              `(funcall (method-function ',method) ,args
                                        ',method))
                            primaries))
             (body (if (and identity-p (null (rest calls)))
                       (first calls)
                       (cons operator calls))))
        (compile-in-lexical-environment nil `(lambda (,args) ,body))))))

(defun std-compute-effective-method-function (gf methods)
  (let* ((combination (combination-name-and-options
                        (generic-function-method-combination gf)))
         (long (gethash (first combination) *long-method-combinations*))
         (short-p (not (eq (first combination) 'standard)))
         (around (find-if #'around-method-p methods))
         (primaries (if short-p
                        (remove-if #'around-method-p methods)
                        (remove-if-not #'primary-method-p methods))))
    (when long
      (return-from std-compute-effective-method-function
        (long-combination-function long (rest combination) methods)))
    (when (and short-p (not (gethash (first combination) *short-method-combinations*)))
      (error "Unknown method combination ~S." (first combination)))
    (when (and short-p (rest combination)
               (not (and (null (cddr combination))
                         (member (second combination) '(:most-specific-first :most-specific-last)))))
      (error "Invalid short method combination options ~S." (rest combination)))
    (when (null primaries)
      (error "No primary methods for the~@
             generic function ~S." gf))
    (when short-p
      (dolist (method primaries)
        (unless (equal (std-method-qualifiers method) (list (first combination)))
          (error "Invalid qualifiers ~S for method combination ~S."
                 (std-method-qualifiers method) (first combination)))))
    (if around
        (let ((next-emfun
                (funcall
                   (if (eq (class-of gf) the-class-standard-gf)
                       #'std-compute-effective-method-function
                       #'compute-effective-method-function)
                   gf (remove around methods)))
              (function (method-function around)))
          #'(lambda (args) (funcall function args next-emfun)))
        (if short-p
            (short-combination-function combination primaries)
            (let ((primary (compute-primary-emfun primaries))
                  (befores (mapcar #'method-function
                                   (remove-if-not #'before-method-p methods)))
                  (reverse-afters
                    (mapcar #'method-function
                            (reverse (remove-if-not #'after-method-p methods)))))
              (if (or befores reverse-afters)
                  #'(lambda (args)
                      (dolist (before befores)
                        (funcall before args nil))
                      (multiple-value-prog1
                        (funcall primary args)
                        (dolist (after reverse-afters)
                          (funcall after args nil))))
                  primary))))))

;;; The form that the protocol wants COMPUTE-EFFECTIVE-METHOD to return.
(defun std-compute-effective-method (gf combination methods)
  (declare (ignore gf))
  (destructuring-bind (name . options) (combination-name-and-options combination)
    (let ((long (gethash name *long-method-combinations*))
          (short (gethash name *short-method-combinations*))
          (arounds (remove-if-not #'around-method-p methods)))
      (flet ((around (form)
               (if arounds
                   `(call-method ,(first arounds)
                                 (,@(rest arounds) (make-method ,form)))
                   form)))
        (cond
          (long
           (apply (cdr long)
                  (mapcar #'(lambda (method)
                              (cons method (std-method-qualifiers method)))
                          methods)
                  (apply (car long) options)))
          (short
           (let* ((primaries (remove-if #'around-method-p methods))
                  (calls (mapcar #'(lambda (method) `(call-method ,method))
                                 (if (eq (first options) :most-specific-last)
                                     (reverse primaries)
                                     primaries))))
             (around (if (and (second short) (null (rest calls)))
                         (first calls)
                         (cons (first short) calls)))))
          ((not (eq name 'standard))
           (error "Unknown method combination ~S." name))
          (t
           (let ((primaries (remove-if-not #'primary-method-p methods))
                 (befores (remove-if-not #'before-method-p methods))
                 (afters (reverse (remove-if-not #'after-method-p methods))))
             (flet ((calls (methods)
                      (mapcar #'(lambda (method) `(call-method ,method))
                              methods)))
               (around
                 (let ((primary `(call-method ,(first primaries)
                                              ,(rest primaries))))
                   (if (or befores afters)
                       `(multiple-value-prog1
                          (progn ,@(calls befores) ,primary)
                          ,@(calls afters))
                       primary)))))))))))

(defun effective-method-form-function (form)
  "A function of a list of arguments that does what the effective method FORM
says."
  (let ((args (gensym "ARGS")))
    (compile-in-lexical-environment
      nil `(lambda (,args) ,(combination-body form args)))))

(defun emit-combination-method (method next-methods args)
  (if (and (consp method) (eq (first method) 'make-method))
      (combination-body (second method) args)
      (let ((next-args (gensym "NEXT-ARGS")))
        `(funcall (method-function ',method) ,args
                  ,(if next-methods
                       `(lambda (,next-args)
                          ,(emit-combination-method (first next-methods)
                                                    (rest next-methods)
                                                    next-args))
                       `',method)))))

(defun combination-body (body args)
  `(macrolet ((call-method (method &optional next-methods)
                (emit-combination-method method next-methods ',args)))
     ,body))

(defun long-combination-function (definition options methods)
  (destructuring-bind (bind-options . expand) definition
    (let* ((args (gensym "ARGS"))
           (qualified-methods (mapcar (lambda (method)
                                       (cons method (std-method-qualifiers method)))
                                     methods))
           (body (apply expand qualified-methods (apply bind-options options))))
      (compile-in-lexical-environment
       nil `(lambda (,args)
              ,(combination-body body args))))))

;;; compute an effective method function from a list of primary methods.
;;; The second argument of a method function is a function that calls the next
;;; method, or else the method itself.

(defun compute-primary-emfun (methods)
  (let ((function (method-function (car methods)))
        (next-emfun (if (cdr methods)
                        (compute-primary-emfun (cdr methods))
                        (car methods))))
    #'(lambda (args) (funcall function args next-emfun))))

;;; apply-method and compute-method-function

(defun apply-method (method args next-methods)
  (funcall (method-function method)
           args
           (if (null next-methods)
               method
               (compute-effective-method-function
                 (method-generic-function method) next-methods))))

;;; DEFMETHOD supplies the body as a function, so it is compiled in the lexical
;;; environment of the DEFMETHOD form. Other callers may pass a form.
;;; The protocol has it that a method function takes the arguments and a list
;;; of the next methods.  Ours can take that list too, and foreign-method-function
;;; makes a program's function work like ours.
(defun next-method-function (next-methods)
  (if (consp next-methods)
      #'(lambda (args)
          (funcall (method-function (car next-methods))
                   args (cdr next-methods)))
      next-methods))

(defun foreign-method-function (function)
  #'(lambda (args next-emfun)
      (funcall function args
               (cond ((consp next-emfun) next-emfun)
                     ((functionp next-emfun)
                      (list (make-next-method next-emfun)))
                     (t ())))))

(defun make-next-method (emfun)
  (let ((method (std-allocate-instance the-class-standard-method)))
    (setf (method-function method)
          #'(lambda (args next-methods)
              (declare (ignore next-methods))
              (funcall emfun args)))
    method))

(defun std-compute-method-function (method)
  (let ((body (method-body method)))
    (if (functionp body)
        body
        (compile-in-lexical-environment
          (method-environment method)
          (cadr (method-function-form
                  (let ((gf (method-generic-function method)))
                    (and gf (generic-function-name gf)))
                  (method-lambda-list method) body))))))

(defun method-function-form (name lambda-list form)
  (let ((prefix nil))
    ;; DEFMETHOD stores its implicit block in the method body. The lambda
    ;; must see the declarations before that block so they bind parameters.
    (when (and (consp form) (eq (car form) 'block))
      (let ((body (cddr form))
            (doc-p nil))
        (do () (nil)
          (cond ((and (consp (car body)) (eq (caar body) 'declare))
                 (push (pop body) prefix))
                ((and (not doc-p) (stringp (car body)) (cdr body))
                 (setq doc-p t)
                 (push (pop body) prefix))
                (t (return))))
        (setq form (list* 'block (cadr form) body))))
    `(function
       (lambda (args next-emfun)
         (let ((next-emfun (if (listp next-emfun)
                               (next-method-function next-emfun)
                               next-emfun)))
           (flet ((call-next-method (&rest cnm-args)
                    (cond ((not (functionp next-emfun))
                           (call-no-next-method next-emfun (or cnm-args args)))
                          (cnm-args
                           (check-next-arguments ',name args cnm-args)
                           (funcall next-emfun cnm-args))
                          (t
                           (funcall next-emfun args))))
                  (next-method-p ()
                    (functionp next-emfun)))
             ,(if (intersection lambda-list lambda-list-keywords)
                  `(apply #'(lambda ,(kludge-arglist lambda-list)
                              ,@(nreverse prefix) ,form)
                          args)
                  (bind-required-arguments lambda-list (nreverse prefix)
                                           form))))))))

(defun bind-required-arguments (parameters declarations form)
  "Bind the PARAMETERS of a method that only has required ones.
The generic function has checked how many arguments there are."
  (labels ((bindings (parameters rest)
             (when parameters
               `((,(first parameters) (el:|car| ,rest))
                 ,@(bindings (rest parameters) `(el:|cdr| ,rest))))))
    `(let ,(bindings parameters 'args)
       ,@(remove-if #'stringp declarations)
       ,form)))

(defun call-no-next-method (method args)
  (unless method
    (error "There is no next method."))
  (apply #'no-next-method (method-generic-function method) method args))

(defun check-next-arguments (name args new-args)
  "Check that NEW-ARGS have the same applicable methods as ARGS."
  (let ((gf (find-generic-function name nil)))
    (when gf
      (do ((kinds (dispatch-argument-kinds (slot-value gf 'dispatch-state))
                  (cdr kinds))
           (old args (cdr old))
           (new new-args (cdr new)))
          ((or (null kinds) (null new)))
        (when (and (car kinds)
                   (not (eq (car old) (car new)))
                   (not (and (eq (car kinds) t)
                             (eq (class-of (car old)) (class-of (car new))))))
          (let ((methods (compute-applicable-methods gf args))
                (new-methods (compute-applicable-methods gf new-args)))
            (unless (and (= (length methods) (length new-methods))
                         (every #'eq methods new-methods))
              (error "CALL-NEXT-METHOD can't call ~S with arguments that have ~
                      other applicable methods." name)))
          (return))))))

;;; N.B. The function kludge-arglist is used to pave over the differences
;;; between argument keyword compatibility for regular functions versus 
;;; generic functions.

(defun kludge-arglist (lambda-list)
  (let* ((aux (member '&aux lambda-list))
         (main (ldiff lambda-list aux))
         (key (member '&key main))
         (positional (ldiff main key))
         (rest (if (member '&rest positional)
                   ()
                   (list '&rest (make-symbol "REST")))))
    (append positional
            (cond ((or (null (cdr key)) (eq (cadr key) '&allow-other-keys))
                   rest)
                  ((member '&allow-other-keys key) key)
                  (t (append key '(&allow-other-keys))))
            aux)))

;;; Validity of initialization arguments.  For each class, a table has the
;;; keywords that are valid in an operation, or T if any are.

(defun make-initarg-table ()
  (el:|make-hash-table| 'el:|:test| 'el:|eq|))
(defvar *make-instance-initargs* (make-initarg-table))
(defvar *reinitialize-instance-initargs* (make-initarg-table))
(defvar *change-class-initargs* (make-initarg-table))
(defvar *redefined-class-initargs* (make-initarg-table))

(defun forget-valid-initargs ()
  (el:|clrhash| *make-instance-initargs*)
  (el:|clrhash| *reinitialize-instance-initargs*)
  (el:|clrhash| *change-class-initargs*)
  (el:|clrhash| *redefined-class-initargs*))

(defun check-initargs (class initargs table &rest generic-functions)
  "Check INITARGS for an instance of CLASS.
Besides the slots, the methods of GENERIC-FUNCTIONS make initargs valid."
  (when initargs
    (let ((valid (or (el:|gethash| class table)
                     (el:|puthash| class (valid-initargs class generic-functions)
                                   table))))
      (unless (eq valid t)
        (do ((tail initargs (cddr tail)))
            ((null tail))
          (unless (or (el:|memq| (car tail) valid)
                      (getf initargs :allow-other-keys))
            (error "Invalid initialization argument ~S for ~S."
                   (car tail) class)))))))

(defun applicable-to-class-p (gf method class)
  "Whether METHOD may be applicable when GF initializes an instance of CLASS."
  (let ((specializers (method-specializers method)))
    (cond ((eq gf #'allocate-instance)
           (setq class (class-of class)))
          ((eq gf #'update-instance-for-different-class)
           (setq specializers (cdr specializers))))
    (or (eql-specializer-p (car specializers))
        (subclassp class (car specializers)))))

(defun valid-initargs (class generic-functions)
  (let ((keywords (cons :allow-other-keys
                        (mapappend #'slot-definition-initargs
                                   (class-slots class)))))
    (dolist (gf generic-functions keywords)
      (dolist (method (generic-function-methods gf))
        (when (applicable-to-class-p gf method class)
          (let ((plist (analyze-lambda-list (method-lambda-list method))))
            (when (getf plist :allow-other-keys)
              (return-from valid-initargs t))
            (setq keywords (append (getf plist :keywords) keywords))))))))

;;; Run-time environment hacking (Common Lisp ain't got 'em).

(defun top-level-environment ()
  nil) ; Bogus top level lexical environment

(defvar compile-methods nil)      ; by default, run everything interpreted

(defun compile-in-lexical-environment (env lambda-expr)
;   (declare (ignore env))
  (if compile-methods
      (compile nil lambda-expr)
      (eval `(function ,lambda-expr))))

;;;
;;; Bootstrap
;;;

(progn  ; Extends to end-of-file (to avoid printing intermediate results).
(format t "Beginning to bootstrap Closette...")
(forget-all-classes)
;; How to create the class hierarchy in 10 easy steps:
;; 1. Figure out standard-class's slots.
(setq the-slots-of-standard-class
      (mapcar #'(lambda (slotd)
                  (make-standard-slot-definition nil
                    :name (car slotd)
                    :initargs
                      (let ((a (getf (cdr slotd) ':initarg)))
                        (if a (list a) ()))
                    :initform (getf (cdr slotd) ':initform)
                    :initfunction
                      (let ((a (getf (cdr slotd) ':initform)))
                        (if a #'(lambda () (eval a)) nil))
                    :allocation ':instance))
              (nth 3 the-defclass-class)))
;; 2. Create the standard-class metaobject by hand.
(setq the-class-standard-class
      (allocate-std-instance
         'tba
         (allocate-slot-storage (length the-slots-of-standard-class)
                                secret-unbound-value)
         (progn (set-slot-locations the-slots-of-standard-class)
                (make-slot-layout the-slots-of-standard-class))))

;; 3. Install standard-class's (circular) class-of link. 
(setf (std-instance-class the-class-standard-class) 
      the-class-standard-class)
;; (It's now okay to use class-... accessor).
;; 4. Fill in standard-class's class-slots.
(setf (class-slots the-class-standard-class) the-slots-of-standard-class)
;; (Skeleton built; it's now okay to call make-instance-standard-class.)
;; 5. Hand build the class t so that it has no direct superclasses.
(setf (find-class 't) 
  (let ((class (std-allocate-instance the-class-standard-class)))
    (setf (class-name class) 't)
    (setf (class-direct-subclasses class) ())
    (setf (class-direct-superclasses class) ())
    (setf (class-direct-methods class) ())
    (setf (class-direct-slots class) ())
    (setf (slot-value class 'direct-default-initargs) nil)
    (setf (slot-value class 'default-initargs) nil)
    (setf (slot-value class 'documentation) nil)
    (setf (class-precedence-list class) (list class))
    (setf (class-slots class) ())
    class))
;; (It's now okay to define subclasses of t.)
;; 6. Create the superclasses of standard-class.
(defclass standard-object (t) ())
(defclass mop::metaobject (standard-object) ())
(defclass mop::specializer (mop::metaobject)
  ((direct-methods :initform ())))        ; :accessor class-direct-methods
(eval the-defclass-class)
;; 7. Define the full-blown version of standard-class.
(setq the-class-standard-class (defclass standard-class (class) ()))
;; 8. Replace the existing pointers to the skeleton with the real class.
(dolist (name '(t standard-object mop::metaobject mop::specializer class
                standard-class))
  (setf (std-instance-class (find-class name)) the-class-standard-class))
;; (Clear sailing from here on in).
;; 9. Define the other built-in classes.
(defclass symbol (t) ())
(defclass sequence (t) ())
(defclass array (t) ())
(defclass number (t) ())
(defclass character (t) ())
(defclass function (t) ())
(defclass hash-table (t) ())
(defclass package (t) ())
(defclass pathname (t) ())
(defclass readtable (t) ())
(defclass stream (t) ())
(defclass list (sequence) ())
(defclass null (symbol list) ())
(defclass cons (list) ())
(defclass vector (array sequence) ())
(defclass bit-vector (vector) ())
(defclass string (vector) ())
(defclass complex (number) ())
(defclass real (number) ())
(defclass rational (real) ())
(defclass integer (rational) ())
(defclass ratio (rational) ())
(defclass float (real) ())
(defclass random-state (t) ())
(defclass logical-pathname (pathname) ())
(defclass broadcast-stream (stream) ())
(defclass concatenated-stream (stream) ())
(defclass echo-stream (stream) ())
(defclass file-stream (stream) ())
(defclass string-stream (stream) ())
(defclass synonym-stream (stream) ())
(defclass two-way-stream (stream) ())
(dolist (name '(short-float single-float double-float long-float))
  (setf (find-class name) (find-class 'float)))
(defclass structure-object (t) ())
;; 10. Define the other standard metaobject classes.
(defclass mop:slot-definition (mop:metaobject)
  ((name :initarg :name)
   (initform :initarg :initform :initform nil)
   (initfunction :initarg :initfunction :initform nil)
   (initargs :initarg :initargs :initform ())
   (type :initarg :type :initform t)
   (allocation :initarg :allocation :initform :instance)
   (documentation :initarg :documentation :initform nil)
   (shared-cell :initform nil)))
(defclass mop:direct-slot-definition (mop:slot-definition)
  ((readers :initarg :readers :initform ())
   (writers :initarg :writers :initform ())))
(defclass mop:effective-slot-definition (mop:slot-definition)
  ((location :initarg :location :initform nil)))
(defclass mop:standard-slot-definition (mop:slot-definition) ())
(setq the-class-standard-direct-slot-definition
      (defclass mop:standard-direct-slot-definition
                (mop:standard-slot-definition mop:direct-slot-definition) ()))
(setq the-class-standard-effective-slot-definition
      (defclass mop:standard-effective-slot-definition
                (mop:standard-slot-definition mop:effective-slot-definition) ()))
(finish-slot-definitions)
(setq the-class-eql-specializer
      (defclass mop:eql-specializer (mop::specializer) (object)))
(setq the-class-built-in-class (defclass built-in-class (class) ()))
(setq the-class-structure-class (defclass structure-class (class) ()))
(setq the-class-funcallable-standard-class
      (defclass mop:funcallable-standard-class (standard-class) ()))
(setq *standard-slot-metaclasses*
      (list the-class-built-in-class the-class-funcallable-standard-class))
(setq the-class-forward-referenced-class
      (defclass mop::forward-referenced-class (class) ()))
(dolist (name '(t symbol sequence array number character function hash-table package pathname readtable stream list null cons vector bit-vector string complex real rational integer ratio float random-state logical-pathname broadcast-stream concatenated-stream echo-stream file-stream string-stream synonym-stream two-way-stream))
  (setf (std-instance-class (find-class name)) the-class-built-in-class))
(setf (std-instance-class (find-class 'structure-object))
      the-class-structure-class)
(defclass mop:funcallable-standard-object (standard-object function) ()
  (:metaclass mop:funcallable-standard-class))
(setq the-class-generic-function
      (defclass generic-function (mop::metaobject mop:funcallable-standard-object)
        ()
        (:metaclass mop:funcallable-standard-class)))
(defclass method (mop::metaobject) ())
(defclass method-combination (mop::metaobject) ())
(defclass standard-method-combination (method-combination)
  ((name :initarg :name) (options :initarg :options :initform ())))
(setq the-class-standard-gf (eval the-defclass-standard-generic-function))
(setq the-class-standard-method (eval the-defclass-standard-method))
(defclass mop::standard-accessor-method (standard-method)
  ((slot-definition :initarg :slot-definition)))
(setq the-class-standard-reader-method
      (defclass mop::standard-reader-method (mop::standard-accessor-method) ()))
(setq the-class-standard-writer-method
      (defclass mop::standard-writer-method (mop::standard-accessor-method) ()))
;; Voila! The class hierarchy is in place.
(format t "Class hierarchy created.")
;; (It's now okay to define generic functions and methods.)

;; MG
(defvar *print-object-old* #'cl:print-object)

#+emacs-cl (fmakunbound 'print-object)
(defgeneric print-object (instance stream))

;; MG
(defmethod print-object ((obj t) stream)
  (funcall *print-object-old* obj stream))

(defmethod print-object ((instance standard-object) stream)
  (print-unreadable-object (instance stream :identity t)
     (format stream "~S"
                    (class-name (class-of instance))))
  instance)

;;; Slot access

(defun standard-instance-p (object)
  (instance-p (funcallable-instance-of object)))

;; The standard slot protocol generic functions must exist before client
;; code can specialize them, even though the standard-class accessors below
;; still perform their own fast-path lookup.
(defgeneric no-applicable-method (generic-function &rest arguments))
(defmethod no-applicable-method ((gf t) &rest arguments)
  (error "No applicable methods for the generic function ~S with the arguments ~S."
         gf arguments))

(defgeneric no-next-method (generic-function method &rest arguments))
(defmethod no-next-method ((gf standard-generic-function)
                           (method standard-method) &rest arguments)
  (error "No next method after ~S with the arguments ~S." method arguments))

(defgeneric slot-missing (class instance slot-name operation &optional new-value))
(defmethod slot-missing ((class t) instance slot-name operation
                         &optional new-value)
  (error "The slot ~S is missing in the object ~S." slot-name instance))

(defgeneric slot-unbound (class instance slot-name))
(defmethod slot-unbound ((class t) instance slot-name)
  (error 'unbound-slot :name slot-name :instance instance))

;;; These take the effective slot definition.  SLOT-VALUE and its like call
;;; them only for the instances of classes whose metaclass isn't one of ours.

(defmacro with-instance-slot ((instance slot slots location) &body body)
  `(let ((instance (funcallable-instance-of ,instance)))
     (unless (instance-p instance)
       (error "~S isn't a standard object." ,instance))
     (current-layout instance)
     (let ((,slots (instance-slots instance))
           (,location (slot-definition-location ,slot)))
       (unless ,location
         (error "The ~S slot ~S of ~S has no location."
                (slot-definition-allocation ,slot) (slot-definition-name ,slot)
                ,instance))
       ,@body)))

(defgeneric slot-value-using-class (class instance slot))
(defmethod slot-value-using-class ((class class) instance slot)
  (with-instance-slot (instance slot slots location)
    (let ((value (slot-contents slots location)))
      (if (eq value secret-unbound-value)
          (values (slot-unbound class instance (slot-definition-name slot)))
          value))))

(defgeneric (setf slot-value-using-class) (new-value class instance slot))
(defmethod (setf slot-value-using-class) (new-value (class class) instance slot)
  (with-instance-slot (instance slot slots location)
    (setf (slot-contents slots location) new-value)))
;;; N.B. To avoid making a forward reference to a (setf xxx) generic function:
(defun set-slot-value-using-class (new-value class object slot)
  (setf (slot-value-using-class class object slot) new-value))

(defgeneric slot-boundp-using-class (class instance slot))
(defmethod slot-boundp-using-class ((class class) instance slot)
  (with-instance-slot (instance slot slots location)
    (not (eq (slot-contents slots location) secret-unbound-value))))

(defgeneric slot-makunbound-using-class (class instance slot))
(defmethod slot-makunbound-using-class ((class class) instance slot)
  (with-instance-slot (instance slot slots location)
    (setf (slot-contents slots location) secret-unbound-value))
  instance)

;;; Instance creation and initialization

(defgeneric allocate-instance (class &rest initargs &key &allow-other-keys))
(defmethod allocate-instance ((class standard-class) &rest initargs)
  (allocate-raw-instance class))
(defmethod allocate-instance ((class mop:funcallable-standard-class)
                              &rest initargs)
  (if (subclassp class the-class-generic-function)
      (allocate-generic-function class)
      (allocate-callable-instance class)))
(defmethod allocate-instance ((class structure-class) &rest initargs)
  (el:|allocate-structure| (class-name class)))

(defun defaulted-initargs (class initargs)
  (let ((defaults nil))
    (dolist (entry (class-default-initargs class))
      (unless (get-properties initargs (list (first entry)))
        (push (first entry) defaults)
        (push (funcall (third entry)) defaults)))
    (if defaults (append initargs (nreverse defaults)) initargs)))

(defgeneric make-instance (class &rest initargs &key &allow-other-keys))
(defmethod make-instance ((class standard-class) &rest initargs)
  (unless (class-finalized-p class)
    (finalize-inheritance class))
  (let ((initargs (defaulted-initargs class initargs)))
    (check-initargs class initargs *make-instance-initargs*
                    #'allocate-instance #'initialize-instance
                    #'shared-initialize)
    (let ((instance (apply #'allocate-instance class initargs)))
      (apply #'initialize-instance instance initargs)
      instance)))
(defmethod make-instance ((class symbol) &rest initargs)
  (apply #'make-instance (find-class class) initargs))

(defgeneric initialize-instance (instance &rest initargs
                                 &key &allow-other-keys))
(defmethod initialize-instance ((instance standard-object) &rest initargs)
  (apply #'shared-initialize instance t initargs))

(defgeneric reinitialize-instance (instance &rest initargs
                                   &key &allow-other-keys))
(defmethod reinitialize-instance
           ((instance standard-object) &rest initargs)
  (check-initargs (class-of instance) initargs *reinitialize-instance-initargs*
                  #'reinitialize-instance #'shared-initialize)
  (apply #'shared-initialize instance () initargs))

(defgeneric shared-initialize (instance slot-names &rest initargs
                               &key &allow-other-keys))

;;; For a class whose slots are accessed the usual way, the names, initargs,
;;; functions for the initial value and locations of its slots.
(defun slot-initializations (class)
  (or (el:|gethash| class *slot-initializations*)
      (el:|puthash| class
                    (mapcar #'(lambda (slot)
                                (list (slot-definition-name slot)
                                      (slot-definition-initargs slot)
                                      (slot-definition-initfunction slot)
                                      (slot-definition-location slot)))
                            (class-slots class))
                    *slot-initializations*)))

(defmethod shared-initialize ((instance standard-object)
                              slot-names &rest all-keys)
  (let ((object (funcallable-instance-of instance))
        (class (class-of instance)))
    (if (standard-slots-p object)
        (progn
          (current-layout object)
          (let ((slots (instance-slots object)))
            (dolist (slot (slot-initializations class))
              (destructuring-bind (name initargs initfunction location) slot
                (let ((tail all-keys))
                  (do ()
                      ((or (null tail) (el:|memq| (car tail) initargs)))
                    (setq tail (cddr tail)))
                  (cond
                    (tail
                     (setf (slot-contents slots location) (cadr tail)))
                    ((and initfunction
                          (eq (slot-contents slots location)
                              secret-unbound-value)
                          (or (eq slot-names t) (el:|memq| name slot-names)))
                     (setf (slot-contents slots location)
                           (funcall initfunction)))))))))
        (dolist (slot (class-slots class))
          (let ((name (slot-definition-name slot)))
            (multiple-value-bind (key value foundp)
                (get-properties all-keys (slot-definition-initargs slot))
              (declare (ignore key))
              (cond
                (foundp
                 (setf (slot-value instance name) value))
                ((and (slot-definition-initfunction slot)
                      (or (eq slot-names t) (member name slot-names))
                      (not (slot-boundp instance name)))
                 (setf (slot-value instance name)
                       (funcall (slot-definition-initfunction slot))))))))))
  instance)

;;; change-class

(defgeneric change-class (instance new-class &rest initargs
                          &key &allow-other-keys))
(defmethod change-class
           ((old-instance standard-object)
            (new-class standard-class)
            &rest initargs)
  (unless (standard-instance-p old-instance)
    (error "Can't change the class of ~S." old-instance))
  (check-initargs new-class initargs *change-class-initargs*
                  #'update-instance-for-different-class #'shared-initialize)
  (let ((instance (funcallable-instance-of old-instance))
        (new-instance (allocate-raw-instance new-class)))
    (current-layout instance)
    (dolist (slot (class-slots new-class))
      (let ((slot-name (slot-definition-name slot)))
        (when (and (instance-slot-p slot)
                   (slot-exists-p instance slot-name)
                   (slot-boundp instance slot-name))
          (setf (slot-value new-instance slot-name)
                (slot-value instance slot-name)))))
    (rotatef (std-instance-slots new-instance)
             (std-instance-slots instance))
    (rotatef (std-instance-class new-instance)
             (std-instance-class instance))
    (rotatef (std-instance-layout new-instance)
             (std-instance-layout instance))
    (apply #'update-instance-for-different-class
           new-instance old-instance initargs)
    old-instance))

(defmethod change-class
           ((instance standard-object) (new-class symbol) &rest initargs)
  (apply #'change-class instance (find-class new-class) initargs))

(defgeneric update-instance-for-different-class (old new &rest initargs
                                                 &key &allow-other-keys))
(defmethod update-instance-for-different-class 
           ((old standard-object) (new standard-object) &rest initargs)
  (let ((added-slots 
          (remove-if #'(lambda (slot-name)
                         (slot-exists-p old slot-name))
                     (mapcar #'slot-definition-name
                             (class-slots (class-of new))))))
    (check-initargs (class-of new) initargs *change-class-initargs*
                    #'update-instance-for-different-class #'shared-initialize)
    (apply #'shared-initialize new added-slots initargs)))

;;; Redefined classes

(defgeneric update-instance-for-redefined-class
            (instance added-slots discarded-slots property-list &rest initargs
             &key &allow-other-keys))
(defmethod update-instance-for-redefined-class
           ((instance standard-object) added-slots discarded-slots property-list
            &rest initargs)
  (check-initargs (class-of instance) initargs *redefined-class-initargs*
                  #'update-instance-for-redefined-class #'shared-initialize)
  (apply #'shared-initialize instance added-slots initargs))

(defgeneric make-instances-obsolete (class))
(defmethod make-instances-obsolete ((class standard-class))
  (update-class-layout class t)
  class)
(defmethod make-instances-obsolete ((class symbol))
  (make-instances-obsolete (find-class class))
  class)

;;; make-load-form-saving-slots

(defun make-load-form-saving-slots
       (object &key (slot-names nil slot-names-p) environment)
  (declare (ignore environment))
  (let ((class (class-of object)))
    (values
      `(allocate-instance (find-class ',(class-name class)))
      `(progn
         ,@(mapcan (lambda (name)
                     (when (slot-boundp object name)
                       `((setf (slot-value ',object ',name)
                               ',(slot-value object name)))))
                   (cond (slot-names-p slot-names)
                         ((standard-instance-p object)
                          (mapcar #'slot-definition-name (class-slots class)))
                         (t
                          (mapcar #'car
                                  (el:|struct-slots| (class-name class))))))))))

;;;
;;;  Methods having to do with class metaobjects.
;;;

(fmakunbound 'class-name)
(defgeneric class-name (class))
(defmethod class-name ((class class))
  (std-slot-value class 'name))

(fmakunbound '(setf class-name))
(defgeneric (setf class-name) (new-value class))
(defmethod (setf class-name) (new-value (class class))
  (setf (std-slot-value class 'name) new-value))
(defmethod (setf class-name) (new-value (class standard-class))
  (reinitialize-instance class :name new-value)
  new-value)

(defmethod print-object ((class class) stream)
  (print-unreadable-object (class stream :identity t)
    (format stream "~S ~S"
            (class-name (class-of class))
            (class-name class)))
  class)

(defgeneric validate-superclass (class superclass))
(defmethod validate-superclass ((class class) (superclass class))
  (let ((metaclass (class-of class))
        (super-metaclass (class-of superclass)))
    (or (eq superclass (find-class 't))
        (eq metaclass super-metaclass)
        (and (standard-metaclass-p metaclass)
             (standard-metaclass-p super-metaclass)))))

(defgeneric add-direct-subclass (superclass subclass))
(defmethod add-direct-subclass ((superclass class) (subclass class))
  (std-add-direct-subclass superclass subclass))

(defgeneric remove-direct-subclass (superclass subclass))
(defmethod remove-direct-subclass ((superclass class) (subclass class))
  (std-remove-direct-subclass superclass subclass))

(defgeneric direct-slot-definition-class (class &rest initargs))
(defmethod direct-slot-definition-class ((class class) &rest initargs)
  (declare (ignore initargs))
  the-class-standard-direct-slot-definition)

(defgeneric effective-slot-definition-class (class &rest initargs))
(defmethod effective-slot-definition-class ((class class) &rest initargs)
  (declare (ignore initargs))
  the-class-standard-effective-slot-definition)

(defgeneric reader-method-class (class slot &rest initargs))
(defmethod reader-method-class ((class class) slot &rest initargs)
  (declare (ignore slot initargs))
  the-class-standard-reader-method)

(defgeneric writer-method-class (class slot &rest initargs))
(defmethod writer-method-class ((class class) slot &rest initargs)
  (declare (ignore slot initargs))
  the-class-standard-writer-method)

(defgeneric ensure-class-using-class (class name &key &allow-other-keys))
(defmethod ensure-class-using-class ((class class) name &rest keys)
  (apply #'std-ensure-class class name keys))
(defmethod ensure-class-using-class ((class null) name &rest keys)
  (apply #'std-ensure-class nil name keys))

(defmethod print-object ((slot mop:slot-definition) stream)
  (print-unreadable-object (slot stream :identity t :type t)
    (when (slot-boundp slot 'name)
      (prin1 (slot-definition-name slot) stream)))
  slot)

(defmethod initialize-instance :after
           ((class standard-class) &rest args
            &key direct-superclasses direct-slots direct-default-initargs
                 documentation)
  (declare (ignore direct-superclasses direct-slots direct-default-initargs
                   documentation))
  (apply #'std-initialize-class class t args))

(defmethod reinitialize-instance :after
           ((class standard-class) &rest args
            &key direct-superclasses direct-slots direct-default-initargs
                 documentation)
  (declare (ignore direct-superclasses direct-slots direct-default-initargs
                   documentation))
  (apply #'std-initialize-class class nil args)
  (note-update class args))

;;; Finalize inheritance

(defgeneric finalize-inheritance (class))
(defmethod finalize-inheritance ((class standard-class)) 
  (std-finalize-inheritance class)
  (values))

;;; Class precedence lists

(defgeneric compute-class-precedence-list (class))
(defmethod compute-class-precedence-list ((class standard-class))
  (std-compute-class-precedence-list class))

;;; Slot inheritance

(defgeneric compute-slots (class))
(defmethod compute-slots ((class standard-class)) 
  (std-compute-slots class))

(defgeneric compute-effective-slot-definition (class name direct-slots))
(defmethod compute-effective-slot-definition
           ((class standard-class) name direct-slots)
  (std-compute-effective-slot-definition class name direct-slots))

(defgeneric compute-default-initargs (class))
(defmethod compute-default-initargs ((class standard-class))
  (std-compute-default-initargs class))

;;;
;;; Methods having to do with generic function metaobjects.
;;;

(defgeneric add-method (gf method))
(defmethod add-method ((gf standard-generic-function) (method method))
  (std-add-method gf method))

(defgeneric remove-method (gf method))
(defmethod remove-method ((gf standard-generic-function) (method method))
  (std-remove-method gf method))

(defgeneric add-direct-method (specializer method))
(defmethod add-direct-method ((specializer mop:specializer) (method method))
  (std-add-direct-method specializer method))

(defgeneric remove-direct-method (specializer method))
(defmethod remove-direct-method ((specializer mop:specializer) (method method))
  (std-remove-direct-method specializer method))

(defgeneric ensure-generic-function-using-class
            (gf function-name &key &allow-other-keys))
(defmethod ensure-generic-function-using-class
           ((gf generic-function) function-name &rest keys)
  (apply #'std-ensure-generic-function gf function-name keys))
(defmethod ensure-generic-function-using-class
           ((gf null) function-name &rest keys)
  (apply #'std-ensure-generic-function nil function-name keys))

(defgeneric find-method-combination (gf name options))
(defmethod find-method-combination ((gf generic-function) name options)
  (unless (or (eq name 'standard)
              (nth-value 1 (gethash name *short-method-combinations*))
              (nth-value 1 (gethash name *long-method-combinations*)))
    (error "Unknown method combination ~S." name))
  (intern-method-combination (cons name options)))

(defmethod print-object ((combination standard-method-combination) stream)
  (print-unreadable-object (combination stream :identity t :type t)
    (format stream "~{~S~^ ~}" (combination-name-and-options combination)))
  combination)

(defgeneric find-method (gf qualifiers specializers &optional errorp))
(defmethod find-method ((gf standard-generic-function) qualifiers specializers
                        &optional (errorp t))
  (std-find-method gf qualifiers specializers errorp))

(defmethod print-object ((specializer mop:eql-specializer) stream)
  (print-unreadable-object (specializer stream :identity t :type t)
    (prin1 (eql-specializer-object specializer) stream))
  specializer)

(defmethod print-object ((gf standard-generic-function) stream)
  (print-unreadable-object (gf stream :identity t)
     (format stream "~S ~S"
             (class-name (class-of gf)) 
             (and (slot-boundp gf 'name) (generic-function-name gf))))
  gf)

(defmethod initialize-instance :after ((gf standard-generic-function) &key)
  (finalize-generic-function gf))

(defmethod reinitialize-instance :after
           ((gf standard-generic-function) &rest args)
  (finalize-generic-function gf)
  (note-update gf args))

;;;
;;; Methods having to do with method metaobjects.
;;;

(defgeneric method-qualifiers (method))
(defmethod method-qualifiers ((method standard-method))
  (std-method-qualifiers method))

(defgeneric function-keywords (method))
(defmethod function-keywords ((method standard-method))
  (let ((plist (analyze-lambda-list (method-lambda-list method))))
    (values (getf plist :keywords) (getf plist :allow-other-keys))))

(defmethod print-object ((method standard-method) stream)
  (print-unreadable-object (method stream :identity t)
     (format stream "~S ~S~{ ~S~} ~S"
                    (class-name (class-of method))
                    (let ((gf (method-generic-function method)))
                      (and gf (generic-function-name gf)))
                    (method-qualifiers method)
                    (mapcar (lambda (specializer)
                              (if (eql-specializer-p specializer)
                                  (list 'eql (eql-specializer-object specializer))
                                  (class-name specializer)))
                            (method-specializers method))))
  method)

(defmethod initialize-instance :after ((method standard-method)
                                       &key (function nil functionp))
  (setf (method-function method)
        (if functionp
            (foreign-method-function function)
            (compute-method-function method))))

;;;
;;; Methods having to do with generic function invocation.
;;;

(defgeneric compute-applicable-methods (gf arguments))
(defmethod compute-applicable-methods ((gf standard-generic-function) arguments)
  (std-compute-applicable-methods gf arguments))

(defgeneric compute-applicable-methods-using-classes (gf classes))
(defmethod compute-applicable-methods-using-classes
           ((gf standard-generic-function) classes)
  (std-compute-applicable-methods-using-classes gf classes))

(defgeneric compute-effective-method (gf combination methods))
(defmethod compute-effective-method
           ((gf standard-generic-function) combination methods)
  (std-compute-effective-method gf combination methods))

;;; LAMBDA has the parameters of the method.  The result has the arguments and
;;; the next method instead.
(defgeneric make-method-lambda (gf method lambda environment))
(defmethod make-method-lambda
           ((gf standard-generic-function) (method standard-method)
            lambda environment)
  (declare (ignore environment))
  (values (second (method-function-form (generic-function-name gf)
                                        (second lambda)
                                        (if (rest (cddr lambda))
                                            `(progn ,@(cddr lambda))
                                            (third lambda))))
          ()))

(defgeneric compute-discriminating-function (gf))
(defmethod compute-discriminating-function ((gf standard-generic-function))
  (std-compute-discriminating-function gf))

(defgeneric method-more-specific-p (gf method1 method2 required-classes))
(defmethod method-more-specific-p 
           ((gf standard-generic-function) method1 method2 required-classes)
  (std-method-more-specific-p gf method1 method2 required-classes))

(defgeneric compute-effective-method-function (gf methods))
(defmethod compute-effective-method-function
           ((gf standard-generic-function) methods)
  ;; Interpreting the form of an effective method is slower, so only do it for
  ;; a class of generic functions that has its own.
  (if (cdr (std-compute-applicable-methods
             #'compute-effective-method (list gf nil methods)))
      (effective-method-form-function
        (values (compute-effective-method
                  gf (generic-function-method-combination gf) methods)))
      (std-compute-effective-method-function gf methods)))

(defgeneric compute-method-function (method))
(defmethod compute-method-function ((method standard-method))
  (std-compute-method-function method))

;;; describe-object is a handy tool for enquiring minds:

#+emacs-cl (fmakunbound 'describe-object)
(defgeneric describe-object (object stream))
(defmethod describe-object ((object standard-object) stream)
  ;; Conditions and structures aren't Closette's own instances.
  #+emacs-cl
  (unless (el:|clos-instance-p| object)
    (el:|built-in-describe-object| object stream)
    (return-from describe-object (values)))
  (format stream "A Closette object~
             ~%Printed representation: ~S~
             ~%Class: ~S~
             ~%Structure "
          object 
          (class-of object))
  (dolist (sn (mapcar #'slot-definition-name
                      (class-slots (class-of object))))
    (format stream "~%    ~S <- ~:[not bound~;~S~]"
            sn 
            (slot-boundp object sn)
            (and (slot-boundp object sn)
                 (slot-value object sn))))
  (values))
(defmethod describe-object ((object t) stream)
  #+emacs-cl (el:|built-in-describe-object| object stream)
  #-emacs-cl (describe object)
  (values))

(format t "~%Closette is a Knights of the Lambda Calculus production.")

(values))				;end progn
