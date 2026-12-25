EMACS ?= emacs
BUN ?= bun

.PHONY: test lint build-frontend test-frontend clean

test:
	$(EMACS) -Q --batch -L . -l test/test-helper.el \
	  $$(for f in test/test-*.el; do printf -- "-l %s " "$$f"; done) \
	  -f ert-run-tests-batch-and-exit

lint:
	$(EMACS) -Q --batch -L . --eval '(setq byte-compile-error-on-warn t)' \
	  -f batch-byte-compile webx*.el && rm -f *.elc

build-frontend:
	$(BUN) run build:eli

test-frontend:
	$(BUN) test test/frontend

clean:
	rm -rf *.elc assets/raw assets/dist/eliscript-project.json coverage
