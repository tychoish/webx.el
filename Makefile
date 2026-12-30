EMACS ?= emacs
NODE ?= node

.PHONY: test lint build-frontend check-frontend lint-frontend test-frontend clean

test:
	$(EMACS) -Q --batch -L . -l test/test-helper.el \
	  $$(for f in test/test-*.el; do printf -- "-l %s " "$$f"; done) \
	  -f ert-run-tests-batch-and-exit

lint:
	$(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile webx*.el && rm -f *.elc

build-frontend:
	$(EMACS) -Q --batch -L . --eval "(progn (require 'webx-build) (princ (webx-build-frontend default-directory)) (terpri))"

check-frontend:
	$(EMACS) -Q --batch -L . --eval "(progn (require 'webx-build) (princ (webx-check-frontend default-directory)))"

lint-frontend:
	$(EMACS) -Q --batch -L . --eval "(progn (require 'webx-build) (princ (webx-lint-frontend default-directory)))"

test-frontend:
	$(EMACS) -Q --batch -L . --eval "(progn (require 'webx-build) (princ (webx-test-frontend default-directory)))"

clean:
	rm -rf *.elc assets/raw assets/test-raw assets/test-dist assets/dist/eliscript-project.json coverage
