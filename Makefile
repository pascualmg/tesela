EMACS ?= emacs
EL := tesela.el tesela-honeycomb.el tesela-kpi.el
TEST := $(sort $(wildcard test/*-test.el))
## Seconds one test file may take before it is given up on.
DEADLINE ?= 300
## macOS brings no timeout; without it (nor gtimeout, of coreutils) there is no deadline.
TIMEOUT := $(or $(shell command -v timeout 2>/dev/null),$(shell command -v gtimeout 2>/dev/null))
LIMIT := $(if $(TIMEOUT),$(TIMEOUT) -k 5 $(DEADLINE))
## A list of words that must never be in the repository, one on each line.  It is
## kept outside it; without one the guard is skipped and says so.
PRIVATE_WORDS ?= $(HOME)/.config/tesela/private-words

.PHONY: check test lint guard mutate gui pictures clean

check: lint guard test

## Each test file runs on its own, in an empty Emacs (no user config).  One that
## passes says one line; one that fails says it all.
test:
	@failed=0; for file in $(TEST); do \
	  if out=$$($(LIMIT) $(EMACS) -Q --batch -L . -L test \
	             -l $$file -f ert-run-tests-batch-and-exit < /dev/null 2>&1); then \
	    echo "$$file: $$(printf '%s\n' "$$out" | grep '^Ran ' | tail -1)"; \
	  else \
	    printf '%s\n' "$$out"; echo "$$file: FAILED"; failed=1; \
	  fi; \
	done; exit $$failed

## Byte-compile with every warning an error, and load each file by itself.
lint:
	@$(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(EL); status=$$?; rm -f *.elc; exit $$status
	@for file in $(EL); do $(EMACS) -Q --batch -L . -l $$file || exit 1; done

guard:
	@if [ -r "$(PRIVATE_WORDS)" ]; then \
	  if grep -rniIwFf "$(PRIVATE_WORDS)" --exclude-dir=.git --exclude=.git . \
	     | grep -vE ":[0-9]+:(;; )?(Copyright|Author|Maintainer)" ; then \
	    echo "guard: private words in the repository"; exit 1; \
	  else echo "guard: clean"; fi; \
	else echo "guard: skipped, there is no word list at $(PRIVATE_WORDS)"; fi

## Break the rules, one at a time, and see that a test notices.  VERBOSE=1 names
## every mutation.
mutate:
	@EMACS="$(EMACS)" test/mutate

## The examples of the README in a graphical Emacs, in a virtual screen, with a
## real pointer.  It needs Xvfb and xdotool; without them it is skipped.
gui:
	@EMACS="$(EMACS)" test/gui

## Draw the pictures of the README again, from its own examples.  It needs Xvfb.
pictures:
	@EMACS="$(EMACS)" doc/pictures

clean:
	rm -f *.elc test/*.elc
