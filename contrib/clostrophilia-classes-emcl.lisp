(in-package #:clostrophilia)

;;; What Clostrophilia's code for dependents needs of Closette's classes.
(setf (find-class 'funcallable-standard-class)
      (find-class 'mop:funcallable-standard-class))

(defun dependents (metaobject)
  (closette::dependents metaobject))
(defun (setf dependents) (new-dependents metaobject)
  (setf (closette::dependents metaobject) new-dependents))
