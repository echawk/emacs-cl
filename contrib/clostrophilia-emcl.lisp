(in-package #:clostrophilia)

;; Clostrophilia supplies the expander. Its output registers a template for
;; use by the current runtime's effective method dispatcher.
(defun ensure-method-combination-template (name bind-options expand &key documentation)
  (declare (ignore documentation))
  (setf (gethash name closette::*long-method-combinations*)
        (cons bind-options expand)))

;; PARSE-METHOD-GROUP-SPECIFIER passes the symbol QUALIFIERS to a predicate in
;; a method group specifier, where it should pass the variable.
(defun parse-method-group-specifiers (method-group-specifiers qualifiers-var)
  (loop for specifier in method-group-specifiers
        for (name test options)
          = (parse-method-group-specifier specifier qualifiers-var)
        collect (list name
                      (if (equal (rest test) '(qualifiers))
                          (list (first test) qualifiers-var)
                          test)
                      options)))

(setf closette::*long-method-combination-expander* #'long-form-expander)
(pushnew :clostrophilia-method-combination-expander *features*)

;; It also has the protocol for dependents of classes and generic functions.
;; Closette keeps them, and reports what happens to a metaobject.
(setf (fdefinition 'mop:add-dependent) #'add-dependent
      (fdefinition 'mop:remove-dependent) #'remove-dependent
      (fdefinition 'mop:map-dependents) #'map-dependents
      (fdefinition 'mop:update-dependent) #'update-dependent)
