(in-package #:cl-user)

(defpackage #:closer-mop
  (:nicknames #:c2mop)
  (:use #:common-lisp))

;; The runtime's MOP package has the names of the protocol, and Closer to MOP
;; exports them all.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (do-external-symbols (symbol '#:mop)
    (import symbol '#:closer-mop)
    (export symbol '#:closer-mop)))
