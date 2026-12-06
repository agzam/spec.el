# AGENTS.md

Notes for coding agents that work on spec.el itself. To use spec in another project, read `skills/spec-el/SKILL.md`.

## Commands

- `make deps` installs package-lint, pkg-info and buttercup into `.elpa/`, and test-check from its repository.
- `make test` runs the ERT suite (`test/*-tests.el`), then the buttercup specs (`test/spec-buttercup.el`).
- `make lint` runs package-lint and checkdoc, `make check-compile` byte-compiles with warnings as errors, and `make melpazoid` runs the checks a MELPA reviewer runs.
- Every target starts Emacs with `--init-directory .sandbox`. Do the same for any Emacs you start: `-Q` and `--batch` alone still write into `~/.emacs.d`.

## Rules

- Behavior follows spec2 at clojure/spec-alpha2 efbeb200, learned from its wiki and from runs of the clojure CLI; where the wiki and the code differ, the code wins. Never translate the source of spec: it is EPL-1.0, which is not compatible with the GPL.
- Names and behavior stay spec2's. An Elisp addition is opt-in, or named after a library Clojure users know. README.org lists every deliberate difference from spec2; add a new one there.
- spec loads test-check on first use, never at load time. Compiled spec code must not call test-check's macros, such as `gen/one-of` and `gen/frequency`: without test-check at compile time they compile as function calls.
- melpazoid flags `(eq x :spec/nil)` as a comparison with nil, `'(lambda ...)` data, and hooks added at load time. The constant `spec--nothing`, backquoted forms and the hook that `spec-fdef` adds on first use avoid them.
- A test that asserts over random values uses a fixed seed, unless its failure odds are below 1e-12.
- Catch an expected ERT failure outside `should`. On Emacs 29, an `ert-test-failed` raised while a `should` evaluates its arguments fails the test, even inside `condition-case`.
- CI runs Emacs 29.4 and 31.1. `make lint` turns on checkdoc's verb check, which Emacs 29 and 30 run by default and 31 does not.
- The examples in README.org come from real runs. Rerun an example when a change alters what it shows.
- Every change gets a test and an entry under Unreleased in changelog.org.
