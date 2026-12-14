EMACS ?= emacs

# -Q skips init files; package-initialize still loads installed
# dependencies such as reformatter.
BATCH = $(EMACS) -Q -batch --eval "(package-initialize)" -L .

.PHONY: test

test:
	$(BATCH) -l test/uiua-repl-tests.el -f ert-run-tests-batch-and-exit
