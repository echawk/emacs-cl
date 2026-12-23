(asdf:defsystem "clostrophilia-environment"
  :description "Clostrophilia in environments of its own"
  :depends-on ("clostrophilia-package" "clostrum-basic" "clostrum-trucler"
               "ecclesia" "extrinsicl" "extrinsicl/maclina" "maclina/compile"
               "maclina/vm-cross")
  :serial t
  :components ((:file "clostrophilia-environment-emcl")
               (:file "clostrophilia-clos-emcl")))
