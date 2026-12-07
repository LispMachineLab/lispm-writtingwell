EMACS ?= emacs
LISPM_UI ?= ../lispm-ui
LISPM_AUTH ?= ../lispm-auth
LISPM_AGENT ?= ../lispm-agent/lisp
LOAD_PATH = -L . -L $(LISPM_UI) -L $(LISPM_AUTH) -L $(LISPM_AGENT) -L test
SRCS = lispm-writtingwell-model.el \
       lispm-writtingwell-ai.el \
       lispm-writtingwell-render.el \
       lispm-writtingwell-ui.el \
       lispm-writtingwell.el

.PHONY: test compile checkdoc check

test:
	$(EMACS) -Q --batch $(LOAD_PATH) \
	  -l test/lispm-writtingwell-test.el \
	  -f ert-run-tests-batch-and-exit

compile:
	$(EMACS) -Q --batch $(LOAD_PATH) \
	  --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile $(SRCS); \
	status=$$?; rm -f *.elc; exit $$status

checkdoc:
	$(EMACS) -Q --batch $(LOAD_PATH) \
	  --eval '(require (quote checkdoc))' \
	  --eval '(dolist (f command-line-args-left) (checkdoc-file f))' \
	  $(SRCS)

check: compile test
