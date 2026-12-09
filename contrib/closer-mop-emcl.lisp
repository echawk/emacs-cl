(in-package #:cl-user)

(defpackage #:closer-mop
  (:nicknames #:c2mop)
  (:use #:common-lisp)
  (:import-from #:mop
   #:eql-specializer #:eql-specializer-object #:generic-function-methods
   #:intern-eql-specializer #:method-specializers)
  (:import-from #:closette #:class-direct-superclasses #:finalize-inheritance
                #:class-slots #:slot-definition-name)
  (:export
   #:eql-specializer #:eql-specializer-object #:generic-function-methods
   #:intern-eql-specializer #:method-specializers
   #:class-slots #:slot-definition-name))
