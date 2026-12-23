;;; Upstream defines the data of its tests along with the package, and has none
;;; for implementations that it doesn't know.

(defpackage #:trivial-package-local-nicknames
  (:use #:cl #:package-local-nicknames)
  (:export
   #:package-local-nicknames
   #:package-locally-nicknamed-by-list
   #:add-package-local-nickname
   #:remove-package-local-nickname))
