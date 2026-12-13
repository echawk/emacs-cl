(in-package #:clostrophilia)

;; Clostrophilia supplies the expander. Its output registers a template for
;; use by the current runtime's effective method dispatcher.
(defun ensure-method-combination-template (name bind-options expand &key documentation)
  (declare (ignore documentation))
  (setf (gethash name closette::*long-method-combinations*)
        (cons bind-options expand)))

(setf closette::*long-method-combination-expander* #'long-form-expander)
(pushnew :clostrophilia-method-combination-expander *features*)
