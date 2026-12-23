# Copyright (C) 2003, 2004 Lars Brinkhoff.

EMACS = emacs
COMPILER ?= auto

# The build recompiles every file.  Compiled files from an older checkout may
# contain expansions of macros that have changed, so don't load them.
all:
	rm -f *.elc
	EMACS_CL_COMPILER=$(COMPILER) $(EMACS) -Q -batch \
	  --eval '(setq load-prefer-newer t emacs-cl-native-compiler nil emacs-cl-building-libraries t)' \
	  -l load-cl.el -f compile-cl

libraries:
	EMACS_CL_COMPILER=$(COMPILER) $(EMACS) -Q -batch \
	  --eval '(setq emacs-cl-native-compiler nil emacs-cl-building-libraries t byte-compile-warnings nil)' \
	  -l load-cl.el -f emacs-cl-build-libraries -f emacs-cl-build-asdf
	env -u EMACS_CL_COMPILER $(EMACS) -Q -batch -l emcl-image.el

.PHONY: all libraries check clean

check:
	./test

clean:
	rm -f *.elc
	rm -rf .eln
