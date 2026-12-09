(asdf:defsystem "closer-mop"
  :description "Closer to MOP with the emacs-cl MOP bindings"
  :pathname "../"
  :serial t
  :components ((:file "contrib/closer-mop-emcl")
               (:file "lib/closer-mop/closer-mop-shared")))
