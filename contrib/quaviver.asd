(asdf:defsystem "quaviver"
  :description "Quaviver with the emacs-cl binary64 float interface"
  :pathname "../"
  :depends-on ("alexandria")
  :serial t
  :components
  ((:module "base" :pathname "lib/quaviver/code/" :serial t
    :components ((:file "packages")
                 (:file "condition/utility")
                 (:file "condition/parse-error")
                 (:file "interface")
                 (:file "traits")
                 (:file "external-traits")
                 (:file "math/log-expt")
                 (:file "math/utility")
                 (:file "math/count-digits")
                 (:file "math/implementation")
                 (:file "math/expt")
                 (:file "math/round-to-odd")
                 (:file "bits-primitive-triple-form")
                 (:file "bits-primitive-triple")
                 (:file "primitive-triple-bits-form")
                 (:file "primitive-triple-bits")
                 (:file "bits-float-form")
                 (:file "float-bits-form")))
   (:file "contrib/quaviver-emcl")
   (:module "conversions" :pathname "lib/quaviver/code/" :serial t
    :components ((:file "bits-float")
                 (:file "float-bits")
                 (:file "primitive-triple-float-form")
                 (:file "triple-float")
                 (:file "bits-float-late")
                 (:file "float-primitive-triple-form")
                 (:file "float-triple")
                 (:file "float-bits-late")
                 (:file "parse-digits")
                 (:file "compose-digits")
                 (:file "read-digits")
                 (:file "write-digits")
                 (:file "number-parser")))))

(asdf:defsystem "quaviver/trailing-zeros"
  :pathname "../lib/quaviver/code/trailing-zeros/"
  :depends-on ("quaviver")
  :serial t
  :components ((:file "packages") (:file "implementation")))

(asdf:defsystem "quaviver/schubfach"
  :pathname "../lib/quaviver/code/schubfach/"
  :depends-on ("quaviver/trailing-zeros")
  :serial t
  :components ((:file "packages") (:file "implementation")))
