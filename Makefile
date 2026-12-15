EMACS ?= emacs
# Prefer source over a stale .elc, so `make test' never runs old code.
BATCH  = $(EMACS) -Q --batch -L . --eval "(setq load-prefer-newer t)"

SRC  = move-it.el
TEST = test/move-it-test.el

.PHONY: all compile checkdoc test clean

all: compile checkdoc test

# Byte-compile with warnings promoted to errors.
compile:
	@$(BATCH) --eval "(progn \
	  (require 'bytecomp) \
	  (setq byte-compile-error-on-warn t) \
	  (unless (byte-compile-file \"$(SRC)\") (kill-emacs 1)))"

# checkdoc has no exit status of its own, so fail if it warned about anything.
checkdoc:
	@$(BATCH) --eval "(progn \
	  (require 'checkdoc) \
	  (checkdoc-file \"$(SRC)\") \
	  (checkdoc-file \"$(TEST)\") \
	  (kill-emacs (if (get-buffer \"*Warnings*\") 1 0)))"

test:
	@$(BATCH) -l ert -l $(TEST) -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc
