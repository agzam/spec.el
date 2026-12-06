---
name: spec-el
description: Write data specs and function contracts for Emacs Lisp with spec.el, which has the names and behavior of Clojure's spec2 - validate and explain data, conform it, generate test data, check functions against s/fdef with stest/checking, and instrument calls, in ERT and buttercup. Use when Elisp code handles structured data (plists from JSON APIs, configuration, parsed documents), when adding a contract to a function, or when a project already uses spec.el.
license: GPL-3.0-or-later
---

# Specs for Emacs Lisp with spec

spec has the names and behavior of Clojure's spec2 (clojure/spec-alpha2), including spec1's `s/keys`. Generating data and checking functions also need test-check.el; its skill, test-check-el in <https://github.com/agzam/test-check.el>, covers properties.

## When to write a spec

- Data that crosses a boundary, such as JSON from an API, user configuration or parsed text: spec it, validate it where it enters, and check recorded fixtures in the tests.
- A function from data to data: an `s/fdef` with `:args` and `:ret`, and `stest/checking` in the suite. The fdef alone finds crashes on edge inputs such as `""`, `0` or `nil`, and wrong return types. A wrong answer needs `:fn` or a property.
- An existing test suite: run it under `stest/instrument`, so every call of a specced function checks its arguments.

## Set up

Install both packages for tests only, in the Makefile or the CI step:

```elisp
(package-vc-install "https://github.com/agzam/test-check.el")
(package-vc-install "https://github.com/agzam/spec.el")
```

`package-vc-install` records the clone in `projects.eld` in `user-emacs-directory`. In a batch Emacs started with `--init-directory DIR`, create DIR first. Otherwise the install fails after the clone, and `package-initialize` ignores the half-installed package:

```make
$(SANDBOX):
	mkdir -p $(SANDBOX)

$(ELPA_DIR): | $(SANDBOX)
	$(EMACS_BATCH) --eval "(package-vc-install \"https://github.com/agzam/test-check.el\")" \
	--eval "(package-vc-install \"https://github.com/agzam/spec.el\")"
```

In the test file:

```elisp
(require 'spec-test)   ; loads spec as well
(require 'test-check)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
```

## Write specs

```elisp
(s/def :gh/login stringp)
(s/def :gh/user (s/keys :req-un [:gh/login]))
(s/def :gh/number natnump)
(s/def :gh/title stringp)
(s/def :gh/state '(:open :closed))
(s/def :gh/issue (s/keys :req-un [:gh/number :gh/title :gh/user] :opt-un [:gh/state]))

(s/fdef my-issue-line :args (s/cat :issue :gh/issue) :ret stringp)
```

- A predicate is an Elisp function symbol, such as `integerp`, `stringp` or `natnump`, or a lambda: `(lambda (%) (< 0 %))`.
- An enumeration is a quoted list: `'(:open :closed)`.
- `s/and` generates from its first predicate and filters with the rest. Put the generating predicate first, use `(s/int-in LO HI)` for integer ranges, and `s/with-gen` when filtering rejects most values.
- Collections: `(s/coll-of integerp :kind vectorp :min-count 1)`, `(s/map-of keywordp stringp)`, `(s/tuple stringp integerp)`.
- Maps: `s/keys` with `:req`, `:opt`, `:req-un` and `:opt-un`; `s/schema` and `s/select`.
- Sequences: `s/cat`, `s/alt`, `s/*`, `s/+`, `s/?`, and `s/nest` for a nested list.
- `:fn` receives `(:args CONFORMED-ARGS :ret RET)`: `(lambda (%) (<= (plist-get % :ret) (map-nested-elt % '(:args :n))))`.
- To inspect: `(s/explain-str SPEC X)`, `(s/conform SPEC X)`, `(s/exercise SPEC 5)`, `(s/describe SPEC)`.

## Use them in tests

```elisp
;; ERT: a failed should shows the explanation
(should (s/valid? :gh/issue issue))

;; buttercup; :not negates, and a third argument passes settings such as :closed
(expect issue :to-conform-to :gh/issue)

;; both frameworks: check a function against its fdef
(stest/checking 'my-issue-line)
(stest/checking 'my-issue-line '(:spec-test-check/opts (:num-tests 100 :seed 42)))

;; buttercup: check every call of specced functions in a suite
(before-all (stest/instrument))
(after-all (stest/unstrument))
```

- `stest/checking` makes 1000 calls unless told otherwise; 100 keep a suite fast.
- It also fails when a function has no fdef, so a typo cannot pass silently.
- Do not wrap it in `should`. On Emacs 29, ERT fails the test at the first failed assertion inside a `should`'s arguments.
- Properties draw from specs: `(tc/checking "renders" 100 [issue (s/gen :gh/issue)] ...)`.

## Read a failure

`stest/checking` in buttercup:

```text
FAILED: my-issue-line failed its spec after 1 tests, seed 1796514298846
smallest arguments: ((:number 0 :title "" :user (:login "")))
Args out of range: "", 0, 40
```

The same in ERT:

```text
(ert-test-failed
 (:checking my-issue-line :smallest ((:number 0 :title "" :user (:login "")))
  :seed 1796514304162 :result (args-out-of-range "" 0 40)))
```

An explanation line reads `VALUE - failed: PREDICATE in: PATH-IN-DATA at: PATH-IN-SPEC spec: NAME`:

```text
:null - failed: stringp in: [:title] at: [:title] spec: :gh/title
```

## Elisp is not Clojure

- Maps are plists. spec looks up unqualified keys (`:req-un`, plist schemas) as keywords, so parse JSON with `:object-type 'plist`. Alists with symbol keys and hash tables with string keys do not match, and an open schema then checks nothing.
- `json-parse-string` turns `null` into `:null` and `false` into `:false`. Spec those values, or pass `:null-object nil :false-object nil`.
- nil is the empty list and the empty map.
- `s/or` and `s/alt` conform to `[TAG VALUE]` vectors; `s/cat` conforms to a plist.
- Names keep Clojure's question marks: `s/valid?`, `s/spec?`, `s/invalid?`.
- In a fresh Emacs, `(require 'test-check)` before calling `gen/` functions. `s/gen` loads test-check, but Emacs looks up a `gen/` function around it first.
- When a generator rejects too many values, the error names the spec and the predicate. Fix it with `s/int-in` or `s/with-gen`.
