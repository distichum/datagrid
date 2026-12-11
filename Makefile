# Run the ERT tests in batch Emacs.
#
#   make test                   run every test
#   make test SELECTOR=csv      run tests whose names match a regexp
#   make test EMACS=emacs-30    use another Emacs
#
# Installed packages are loaded, so the CSV tests can find csv-mode
# and pcsv. Tests whose package is missing are skipped.

EMACS ?= emacs
SELECTOR ?=
TESTS := $(wildcard test/*-test.el)

export SELECTOR

.PHONY: test
test:
	$(EMACS) -Q --batch --eval '(package-initialize)' -L . -L test \
	  $(addprefix -l ,$(TESTS)) \
	  --eval '(ert-run-tests-batch-and-exit (let ((s (getenv "SELECTOR"))) (if (member s (list nil "")) t s)))'
