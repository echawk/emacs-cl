(in-package #:cl-user)

(defpackage #:closer-mop
  (:nicknames #:c2mop)
  (:use #:common-lisp)
  (:import-from #:mop
   #:eql-specializer #:forward-referenced-class #:funcallable-standard-class
   #:funcallable-standard-object #:metaobject #:set-funcallable-instance-function
   #:specializer #:standard-accessor-method #:standard-reader-method
   #:standard-writer-method)
  (:import-from #:closette
   #:accessor-method-slot-definition #:class-default-initargs
   #:class-direct-default-initargs #:class-direct-slots
   #:class-direct-subclasses #:class-direct-superclasses #:class-finalized-p
   #:class-precedence-list #:class-prototype #:class-slots
   #:compute-applicable-methods-using-classes #:compute-class-precedence-list
   #:compute-discriminating-function #:compute-effective-slot-definition
   #:compute-slots #:ensure-class #:eql-specializer-object #:extract-lambda-list
   #:extract-specializer-names #:finalize-inheritance
   #:generic-function-argument-precedence-order #:generic-function-declarations
   #:generic-function-lambda-list #:generic-function-method-class
   #:generic-function-method-combination #:generic-function-methods
   #:generic-function-name #:intern-eql-specializer #:method-function
   #:method-generic-function #:method-lambda-list #:method-specializers
   #:slot-boundp-using-class #:slot-definition-allocation
   #:slot-definition-initargs #:slot-definition-initform
   #:slot-definition-initfunction #:slot-definition-location
   #:slot-definition-name #:slot-definition-readers #:slot-definition-type
   #:slot-definition-writers #:slot-makunbound-using-class
   #:slot-value-using-class #:specializer-direct-generic-functions
   #:specializer-direct-methods #:standard-instance-access))

;; Everything that was imported is part of the interface.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (do-symbols (symbol '#:closer-mop)
    (when (member (symbol-package symbol)
                  (list (find-package '#:mop) (find-package '#:closette)))
      (export symbol '#:closer-mop))))
