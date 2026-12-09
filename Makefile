COMPILER ?= byte

all check clean:
	$(MAKE) -C lisp $@ COMPILER=$(COMPILER)

ifneq ($(wildcard asdf/Makefile),)
all: asdf-emcl
endif

.PHONY: all check clean check-ansi asdf-emcl
check-ansi:
	./bin/emcl-ansi $(ANSI_TEST_FILES)

asdf-emcl:
	$(MAKE) -C asdf build/asdf.lisp
	@set -e; output=$$(mktemp asdf/build/asdf-emcl.XXXXXX); \
	  trap 'rm -f "$$output"' EXIT; \
	  patch -F 0 -s -o "$$output" asdf/build/asdf.lisp < contrib/asdf-emacs-cl.patch; \
	  mv "$$output" asdf/build/asdf-emcl.lisp
