COMPILER ?= auto

all: libraries

check clean:
	$(MAKE) -C lisp $@ COMPILER=$(COMPILER)

runtime:
	$(MAKE) -C lisp all COMPILER=$(COMPILER)

libraries: runtime
	$(MAKE) -C lisp libraries COMPILER=$(COMPILER)

ifneq ($(wildcard asdf/Makefile),)
libraries: asdf-emcl
endif

.PHONY: all runtime libraries check clean check-ansi check-sicl asdf-emcl
check-ansi:
	./bin/emcl-ansi $(ANSI_TEST_FILES)

check-sicl:
	./bin/emcl --non-interactive --load contrib/check-sicl.lisp

asdf-emcl:
	$(MAKE) -C asdf build/asdf.lisp
	@set -e; output=$$(mktemp asdf/build/asdf-emcl.XXXXXX); \
	  trap 'rm -f "$$output"' EXIT; \
	  patch -F 0 -s -o "$$output" asdf/build/asdf.lisp < patches/asdf/emacs-cl.patch; \
	  if ! cmp -s "$$output" asdf/build/asdf-emcl.lisp; then \
	    mv "$$output" asdf/build/asdf-emcl.lisp; \
	  fi
