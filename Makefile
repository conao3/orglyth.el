EMACS ?= emacs
KEG ?= keg

.PHONY: build lint test check clean

build:
	$(KEG) build

lint:
	$(KEG) lint

test: build
	$(KEG) exec $(EMACS) -Q --batch -L . -l test/orglyth-tests.el -f cort-test-run

check: lint test

clean:
	$(KEG) clean
