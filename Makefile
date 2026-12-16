## Makefile

# Copyright (C) 2019  Naoya Yamashita

# This program is free software; you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.

# This program is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
# GNU General Public License for more details.

# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <https://www.gnu.org/licenses/>.

all:

REPO_USER    := conao3
PACKAGE_NAME := liskk
REPO_NAME    := liskk.el

EMACS        ?= emacs
CASK         ?= cask
export EMACS
ELS          := liskk-polyfill.el liskk-rule.el liskk.el

GIT_HOOKS    := pre-commit
ifneq ($(strip $(CASK)),)
DEV_DEPS     := .cask
CASK_EXEC    := $(CASK) exec
endif
EMACS_LOAD_PATH_ARGS ?=
BATCH_EMACS  = $(EMACS) -Q --batch -L . $(EMACS_LOAD_PATH_ARGS)
DEV_EMACS    = $(CASK_EXEC) $(BATCH_EMACS)

##################################################

.PHONY: all build lint test clean

all: git-hook help

git-hook: $(GIT_HOOKS:%=.git/hooks/%)

.git/hooks/%: git-hooks/%
	cp -a $< $@

help:
	$(info )
	$(info Commands)
	$(info ========)
	$(info   - make          # Install git-hook to your local .git folder)
	$(info   - make build    # Byte-compile $(PACKAGE_NAME))
	$(info   - make lint     # Check packaging and docstrings)
	$(info   - make test     # Test $(PACKAGE_NAME))
	$(info )
	$(info Cleaning)
	$(info ========)
	$(info   - make clean    # Clean compiled files, docker conf files)
	$(info )
	$(info Set CASK= and EMACS_LOAD_PATH_ARGS to use cached dependencies offline)
	$(info See https://github.com/$(REPO_USER)/$(REPO_NAME)#contribution)
	$(info )

##############################

build:
	$(BATCH_EMACS) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(ELS)

.cask: Cask
	$(CASK) install
	touch $@

CHECKDOC = (progn \
  (dolist (file command-line-args-left) \
    (with-current-buffer (find-file-noselect file) \
      (let ((checkdoc-pending-errors nil) (checkdoc--batch-flag t)) \
        (checkdoc-current-buffer t) \
        (when checkdoc-pending-errors \
          (with-current-buffer checkdoc-diagnostic-buffer (princ (buffer-string))) \
          (kill-emacs 1))))) \
  (setq command-line-args-left nil))

lint: $(DEV_DEPS)
	$(DEV_EMACS) -l package-lint \
	  --eval '(setq package-user-dir (format ".cask/%d.%d/elpa" emacs-major-version emacs-minor-version) package-lint-main-file (expand-file-name "liskk.el"))' \
	  -f package-lint-batch-and-exit $(ELS)
	$(DEV_EMACS) -l checkdoc \
	  --eval '$(CHECKDOC)' \
	  $(ELS) tests/liskk-test.el

test: build $(DEV_DEPS)
	$(DEV_EMACS) -l tests/liskk-test.el -f cort-test-run

clean:
	rm -rf $(ELS:%.el=%.elc) .cask
