# Every emacs invocation sandboxes user-emacs-directory: neither -Q nor
# --batch relocates it, so stray runs would write into the real ~/.emacs.d
SANDBOX = $(CURDIR)/.sandbox
ELPA_DIR = $(CURDIR)/.elpa
MELPAZOID ?= $(HOME)/GitHub/riscy/melpazoid/melpazoid/melpazoid.el
TEST_CHECK_URL = https://github.com/agzam/test-check.el

SRCS = spec.el spec-core.el spec-ops.el spec-keys.el spec-regex.el spec-fn.el spec-test.el
TESTS = $(wildcard test/*-tests.el)
BUTTERCUP_TESTS = test/spec-buttercup.el
SHORTHANDS = '((\"s/\" . \"spec-\") (\"stest/\" . \"spec-test-\") (\"gen/\" . \"test-check-gen-\") (\"prop/\" . \"test-check-prop-\") (\"tc/\" . \"test-check-\"))

EMACS_BATCH = emacs -Q --batch --init-directory $(SANDBOX) \
	--eval "(when (and (featurep 'native-compile) (fboundp 'startup-redirect-eln-cache)) (startup-redirect-eln-cache \"$(SANDBOX)/eln-cache/\"))" \
	--eval "(setq load-prefer-newer t)" \
	--eval "(setq package-user-dir \"$(ELPA_DIR)\")" \
	--eval "(require 'package)" \
	--eval "(add-to-list 'package-archives '(\"melpa\" . \"https://melpa.org/packages/\"))" \
	--eval "(package-initialize)"

EMACS_SANDBOX = emacs -Q --init-directory $(SANDBOX) \
	--eval "(setq package-user-dir \"$(ELPA_DIR)\")" \
	--eval "(require 'package)" \
	--eval "(package-initialize)"

.PHONY: help deps sandbox test lint check-autoloads check-compile compile melpazoid clean

help:
	@echo "Available commands:"
	@echo "  make deps              Install dependencies (package-lint, pkg-info, buttercup, test-check)"
	@echo "  make sandbox           Launch emacs -Q with spec loaded and the shorthands on in *scratch*"
	@echo "  make test              Run the ERT suite, then the buttercup specs"
	@echo "  make lint              package-lint and checkdoc the package files"
	@echo "  make compile           Byte-compile the package"
	@echo "  make check-autoloads   Generate and load autoloads"
	@echo "  make check-compile     Check for clean byte-compilation"
	@echo "  make melpazoid         Run melpazoid, the checks a MELPA reviewer runs"
	@echo "  make clean             Remove compiled files and the sandbox"

$(SANDBOX):
	@mkdir -p $(SANDBOX)

# Order-only: every batch run touches the sandbox, which must not make .elpa stale.
# test-check is not on MELPA yet, so it comes from its repository.
$(ELPA_DIR): | $(SANDBOX)
	@echo "Installing dependencies..."
	$(EMACS_BATCH) \
	--eval "(package-refresh-contents)" \
	--eval "(package-install 'package-lint)" \
	--eval "(package-install 'pkg-info)" \
	--eval "(package-install 'buttercup)" \
	--eval "(package-vc-install \"$(TEST_CHECK_URL)\")"

deps: $(ELPA_DIR)

sandbox: $(ELPA_DIR)
	$(EMACS_SANDBOX) --directory . \
	--eval "(require 'spec-test)" \
	--eval "(require 'test-check-ert)" \
	--eval "(with-current-buffer \"*scratch*\" (setq-local read-symbol-shorthands $(SHORTHANDS)) (goto-char (point-max)) (insert \"(s/def :num/big-even (s/and integerp cl-evenp (lambda (n) (< 1000 n))))\n(s/explain :num/big-even 1001)\n(gen/sample (s/gen :num/big-even))\n\"))" \
	--eval "(message \"spec sandbox: C-x C-e after a form in *scratch*; s/, stest/, gen/, prop/ and tc/ work there\")"

test: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . --directory test \
	$(foreach t,$(TESTS),-l $(t)) \
	-f ert-run-tests-batch-and-exit
	$(EMACS_BATCH) --directory . --directory test \
	$(foreach t,$(BUTTERCUP_TESTS),-l $(t)) \
	-f buttercup-run

lint: $(ELPA_DIR)
	$(EMACS_BATCH) --directory . \
	--eval "(require 'package-lint)" \
	--eval "(setq package-lint-main-file \"spec.el\")" \
	-f package-lint-batch-and-exit $(SRCS)
	@# Emacs 31 turned the verb check off by default; 29 and 30, and MELPA's
	@# reviewers, still run it
	@out=$$($(EMACS_BATCH) \
	--eval "(require 'checkdoc)" \
	--eval "(setq checkdoc-verb-check-experimental-flag t)" \
	--eval "(dolist (f '($(foreach f,$(SRCS),\"$(f)\"))) (with-current-buffer (find-file-noselect f) (check-parens)) (checkdoc-file f))" 2>&1); \
	if [ -n "$$out" ]; then echo "$$out"; exit 1; else echo "checkdoc: clean"; fi

check-autoloads: | $(SANDBOX)
	@echo "Generating and loading autoloads..."
	rm -f spec-autoloads.el
	$(EMACS_BATCH) \
	--eval "(require 'loaddefs-gen)" \
	--eval "(loaddefs-generate \"$(CURDIR)\" (expand-file-name \"spec-autoloads.el\" \"$(CURDIR)\"))" \
	--eval "(load (expand-file-name \"spec-autoloads.el\" \"$(CURDIR)\") nil 'nomessage)"

# A check, not a build: stale .elc files would shadow the sources in `make test`.
check-compile: check-autoloads $(ELPA_DIR)
	@echo "Checking byte-compilation..."
	@rm -f *.elc test/*.elc
	$(EMACS_BATCH) --directory . --directory test \
	--eval "(setq byte-compile-error-on-warn t)" \
	-f batch-byte-compile $(SRCS) $(TESTS) $(BUTTERCUP_TESTS); \
	status=$$?; rm -f *.elc test/*.elc; exit $$status

compile: | $(SANDBOX)
	@echo "Byte-compiling package files..."
	$(EMACS_BATCH) --directory . -f batch-byte-compile $(SRCS)

melpazoid: $(ELPA_DIR)
	@test -f "$(MELPAZOID)" || { echo "no melpazoid at $(MELPAZOID)"; exit 1; }
	@# melpazoid resolves dependencies against (locate-user-emacs-file "elpa")
	@ln -sfn "$(ELPA_DIR)" "$(SANDBOX)/elpa"
	@# it checks every .el file beside the one it is pointed at: stage only the shipped ones
	@stage=$$(mktemp -d) && cp $(SRCS) $$stage/ && \
	out=$$(cd $$stage && PACKAGE_MAIN=spec.el $(EMACS_BATCH) \
	--load="$(MELPAZOID)" 2>&1); \
	rm -rf $$stage; \
	if [ -n "$$out" ]; then echo "$$out"; exit 1; else echo "melpazoid: clean"; fi

clean:
	@echo "Cleaning compiled files..."
	rm -f *.elc test/*.elc spec-autoloads.el
	rm -rf $(ELPA_DIR) $(SANDBOX)
