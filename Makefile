COMPILER ?= auto

all: libraries

check clean:
	$(MAKE) -C lisp $@ COMPILER=$(COMPILER)

runtime:
	$(MAKE) -C lisp all COMPILER=$(COMPILER)

libraries: runtime trivial-gray-streams
	$(MAKE) -C lisp libraries COMPILER=$(COMPILER)

ifneq ($(wildcard asdf/Makefile),)
libraries: asdf-emcl
endif

.PHONY: all runtime libraries check clean check-ansi check-sicl check-clostrophilia asdf-emcl trivial-gray-streams
check-ansi:
	./bin/emcl-ansi $(ANSI_TEST_FILES)

check-sicl:
	./bin/emcl --non-interactive --load contrib/check-sicl.lisp

check-clostrophilia:
	./bin/emcl --non-interactive --load contrib/check-clostrophilia.lisp

trivial-gray-streams:
	@set -e; source=lib/trivial-gray-streams; target=build/trivial-gray-streams; \
	  mkdir -p "$$target"; output=$$(mktemp -d "$$target/staging.XXXXXX"); \
	  trap 'rm -rf "$$output"' EXIT; \
	  for file in package.lisp streams.lisp trivial-gray-streams.asd; do \
	    cp "$$source/$$file" "$$output/$$file"; \
	  done; \
	  patch -F 0 -s -d "$$output" -p1 < patches/trivial-gray-streams/emacs-cl.patch; \
	  for file in package.lisp streams.lisp trivial-gray-streams.asd; do \
	    if ! cmp -s "$$output/$$file" "$$target/$$file"; then \
	      mv "$$output/$$file" "$$target/$$file"; \
	    fi; \
	  done

asdf-emcl:
	$(MAKE) -C asdf build/asdf.lisp
	@set -e; output=$$(mktemp asdf/build/asdf-emcl.XXXXXX); \
	  trap 'rm -f "$$output"' EXIT; \
	  patch -F 0 -s -o "$$output" asdf/build/asdf.lisp < patches/asdf/emacs-cl.patch; \
	  if ! cmp -s "$$output" asdf/build/asdf-emcl.lisp; then \
	    mv "$$output" asdf/build/asdf-emcl.lisp; \
	  fi
