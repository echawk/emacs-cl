(asdf:defsystem "clostrophilia-environment"
  :description "Clostrophilia's class hierarchy in an environment of its own"
  :depends-on ("clostrophilia-package" "clostrum-basic" "clostrum-trucler"
               "ecclesia" "extrinsicl" "extrinsicl/maclina" "maclina/compile"
               "maclina/vm-cross")
  :components ((:file "clostrophilia-environment-emcl")))
