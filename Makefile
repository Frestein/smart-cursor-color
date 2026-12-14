# SPDX-License-Identifier: GPL-3.0-or-later
EMACS ?= emacs
BATCH := $(EMACS) -batch -q -no-site-file -L . -L test

SOURCES := smart-cursor-color.el
TEST := test/smart-cursor-color-test.el

all: $(SOURCES:.el=.elc)

clean:
	$(RM) *.elc $(TEST:.el=.elc)

%.elc: %.el
	$(BATCH) --eval '(progn (require (quote bytecomp)) (setq byte-compile-error-on-warn t) (byte-compile-file "$<"))'

check: all
	$(BATCH) -l .ci/deps.el "$(SOURCES)" -l .ci/check.el
	CHECK_NO_PACKAGE_LINT=1 $(BATCH) -l .ci/deps.el "$(TEST)" -l .ci/check.el

test: clean
	$(BATCH) -l "$(TEST)" -f ert-run-tests-batch-and-exit

.PHONY: all clean check test
