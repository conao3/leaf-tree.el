## Makefile

all:

REPO_USER    := conao3
PACKAGE_NAME := leaf-tree
REPO_NAME    := leaf-tree.el

export EMACS ?= emacs
ELS          := $(PACKAGE_NAME).el

GIT_HOOKS    := pre-commit

##################################################

.PHONY: all git-hook help build lint test check clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make build    # Compile Elisp files)
	$(info   - make test     # Compile Elisp files and test $(PACKAGE_NAME))
	$(info   - make check    # Run lint and tests)
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files)
	$(info )
	$(info This Makefile required `cask`)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

%.elc: %.el .cask
	cask exec $(EMACS) -Q --batch --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<

.cask: Cask
	cask install
	touch $@

##############################

build: $(ELS:%.el=%.elc)

lint: .cask
	LEAF_TREE_PACKAGE_DIR="$$(cask package-directory)" cask exec $(EMACS) -Q --batch -l package-lint \
	  --eval '(setq package-user-dir (getenv "LEAF_TREE_PACKAGE_DIR"))' \
	  -f package-lint-batch-and-exit $(ELS)
	cask exec $(EMACS) -Q --batch -l checkdoc \
	  --eval '(let ((checkdoc-diagnostic-buffer " *leaf-tree-checkdoc*")) (with-current-buffer (find-file-noselect "$(ELS)") (checkdoc-current-buffer t)) (with-current-buffer checkdoc-diagnostic-buffer (goto-char (point-min)) (when (re-search-forward (concat "^" (regexp-quote "$(ELS)") ":[0-9]+:") nil t) (princ (buffer-string)) (kill-emacs 1))))'

test: build
	cask exec $(EMACS) -Q --batch -l $(PACKAGE_NAME)-tests.el -f cort-test-run

check: lint test

clean:
	rm -rf $(ELS:%.el=%.elc) .cask
