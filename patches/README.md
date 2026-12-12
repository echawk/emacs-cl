# Upstream compatibility patches

Keep each patch with its upstream project. Apply patches to generated files
or a separate checkout so the pinned submodule stays at its upstream commit.

- `asdf/emacs-cl.patch` applies to the ASDF submodule's generated
  `build/asdf.lisp`. `make asdf-emcl` writes the patched distribution to
  `build/asdf-emcl.lisp`.
