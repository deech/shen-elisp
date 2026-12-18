# MAKEFILE FILE: Makefile
#
# Purpose   : Build shen-elisp control.
# Created   : Thursday, December 17 2026.
# Author    : Pierre Rouleau <prouleau001@gmail.com>
# Time-stamp: <2026-12-17 18:27:31 EST, updated by Pierre Rouleau>
# ----------------------------------------------------------------------------
# Description
# -----------
#
#


# ----------------------------------------------------------------------------
# Dependencies
# ------------
#
#


# ----------------------------------------------------------------------------
# Code
# ----
#
#
# Portable makefile
.POSIX:

# Allow overriding the Emacs binary at the command line.
EMACS ?= emacs
BATCH = $(EMACS) -Q --batch -L .

# Files: listed in strict dependency order.
EL_FILES = shen-primitives.el install.el shen-elisp.el shen-overlays.el shen-repl.el
ELC_FILES = $(EL_FILES:.el=.elc)

KL_FILES = \
	KLambda/toplevel.kl \
	KLambda/core.kl \
	KLambda/sys.kl \
	KLambda/dict.kl \
	KLambda/sequent.kl \
	KLambda/yacc.kl \
	KLambda/reader.kl \
	KLambda/prolog.kl \
	KLambda/track.kl \
	KLambda/load.kl \
	KLambda/writer.kl \
	KLambda/macros.kl \
	KLambda/declarations.kl \
	KLambda/t-star.kl \
	KLambda/types.kl

# ----------------------------------------------------------------------------
# Define Emacs capabilities - native compilation
# ----------------------------------------------

HAVE_NATIVE_COMP := $(shell $(EMACS) --batch --eval '(when \
                                                      (and (fboundp (quote native-comp-available-p)) \
                                                           (native-comp-available-p)) \
                                                        (princ "yes"))' 2>/dev/null)

# ----------------------------------------------------------------------------
# Rules

# Single .el file byte-compile to .elc rule
.SUFFIXES: .el .elc

ifeq ($(EMACS_NATIVE_COMP_AVAILABLE), yes)
.el.elc:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-native-compile $<
else
.el.elc:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $<
endif

# ----------------------------------------------------------------------------
# Targets

.PHONY: all compile clean distclean help

all: compile   ## Default target: byte-compile (and native-compile if supported) all .el files

# Byte/native-compile the committed runtime files in strict dependency order
compile: $(ELC_FILES)  ## Byte-compile (and native-compile) all .el files in dependency order

# Explicit dependency chain so make compiles prerequisites before dependents
install.elc: shen-primitives.elc
shen-elisp.el: shen-primitives.elc install.elc $(KL_FILES)
	$(BATCH) \
		-l install.elc \
		--eval "(let ((*temp-shen-buffer* (find-file-noselect \"shen-elisp.el\"))) \
		          (eval-klambda-files *klambda-files*))"
shen-elisp.elc: shen-primitives.elc shen-elisp.el
shen-overlays.elc: shen-primitives.elc shen-elisp.elc
shen-repl.elc: shen-primitives.elc shen-elisp.elc shen-overlays.elc

clean: ## Remove all compiled .elc and .eln files
	rm -f $(ELC_FILES) *.eln

distclean: clean ## Remove compiled files and generated shen-elisp.el
	rm -f shen-elisp.el

help: ## Display this help message
	@printf "Usage: make [TARGET] [EMACS=/path/to/emacs]\n\n"
	@printf "Detected Emacs: %s (native-comp: %s)\n\n" "$(EMACS)" "$(EMACS_NATIVE_COMP_AVAILABLE)"
	@printf "Targets:\n"
	@awk 'BEGIN {FS = ":.*## "} /^[a-zA-Z0-9_-]+:.*## / {printf "  %-20s %s\n", $$1, $$2}' $(MAKEFILE_LIST)

# ----------------------------------------------------------------------------
