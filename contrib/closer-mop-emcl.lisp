(in-package #:cl-user)

(defpackage #:closer-mop
  (:nicknames #:c2mop)
  (:use #:common-lisp)
  (:import-from #:mop
   #:eql-specializer #:eql-specializer-object #:generic-function-methods
   #:intern-eql-specializer #:method-specializers
   #:funcallable-standard-class #:funcallable-standard-object
   #:set-funcallable-instance-function)
  (:import-from #:closette
   #:class-direct-slots #:class-direct-subclasses #:class-direct-superclasses
   #:class-precedence-list #:class-slots #:finalize-inheritance
   #:compute-applicable-methods-using-classes #:compute-class-precedence-list
   #:compute-discriminating-function #:compute-effective-slot-definition #:compute-slots
   #:generic-function-name #:generic-function-method-class
   #:method-function #:method-generic-function #:method-lambda-list
   #:slot-definition-name #:slot-definition-allocation #:slot-definition-initargs
   #:slot-definition-initform #:slot-definition-initfunction
   #:slot-definition-readers #:slot-definition-writers
   #:slot-boundp-using-class #:slot-makunbound-using-class #:slot-value-using-class)
  (:export
   #:eql-specializer #:eql-specializer-object #:generic-function-methods
   #:intern-eql-specializer #:method-specializers
   #:funcallable-standard-class #:funcallable-standard-object
   #:set-funcallable-instance-function
   #:class-direct-slots #:class-direct-subclasses #:class-direct-superclasses
   #:class-precedence-list #:class-slots #:finalize-inheritance
   #:compute-applicable-methods-using-classes #:compute-class-precedence-list
   #:compute-discriminating-function #:compute-effective-slot-definition #:compute-slots
   #:generic-function-name #:generic-function-method-class
   #:method-function #:method-generic-function #:method-lambda-list
   #:slot-definition-name #:slot-definition-allocation #:slot-definition-initargs
   #:slot-definition-initform #:slot-definition-initfunction
   #:slot-definition-readers #:slot-definition-writers
   #:slot-boundp-using-class #:slot-makunbound-using-class #:slot-value-using-class))
