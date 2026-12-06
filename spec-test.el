;;; spec-test.el --- Generative checks and instrumentation of specced functions -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Homepage: https://github.com/agzam/spec.el
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;; Code:

(require 'ert)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'spec)

(declare-function test-check-gen-fmap "test-check-gen")
(declare-function test-check-gen-generate "test-check-gen")
(declare-function test-check-prop-for-all* "test-check-prop")
(declare-function test-check-quick-check "test-check")

(defcustom spec-test-orchestra nil
  "Non-nil means instrumented functions also check :ret and :fn.
jeaye/orchestra does so in Clojure; plain instrument checks only :args."
  :type 'boolean
  :group 'spec)

(define-error 'spec-test-check-failed "Specification-based check failed")

(define-error 'spec-test-instrument-failed "Call did not conform to spec")

(defvar spec-test--disabled nil
  "Non-nil means instrumented functions skip their checks.")

(defmacro spec-test-with-instrument-disabled (&rest body)
  "Run BODY without the argument checking of instrumented functions."
  (declare (indent 0) (debug t))
  `(let ((spec-test--disabled t)) ,@body))

(defun spec-test--fspec (sym &optional opts)
  "Return the fspec of SYM from the :spec of OPTS or the registry, or nil."
  (when-let* ((spec (or (map-elt (plist-get opts :spec) sym) (spec-get-spec sym)))
              (fspec (spec--specize spec)))
    (and (spec--spec-parts fspec) fspec)))

(defun spec-test--fdef-syms ()
  "Return the symbols with an fspec in the registry."
  (seq-filter (lambda (k) (and (not (keywordp k)) (spec-test--fspec k)))
              (hash-table-keys spec--registry-table)))

(defun spec-test--syms (sym-or-syms)
  "Return SYM-OR-SYMS, a symbol or a sequence, as a list; nil means all."
  (cond ((null sym-or-syms) (spec-test--fdef-syms))
        ((symbolp sym-or-syms) (list sym-or-syms))
        (t (append sym-or-syms nil))))

(defun spec-test--ret-problems (parts arglist ret)
  "Return (VALUE . PROBLEMS) of RET for ARGLIST against :ret and :fn of PARTS.
Return nil when both accept it."
  (let* ((args (plist-get parts :args))
         (ret-spec (plist-get parts :ret))
         (fn (plist-get parts :fn))
         (cret (if ret-spec (spec--conform* ret-spec ret nil) ret)))
    (cond ((eq cret :spec/invalid)
           (cons ret (spec--explain* ret-spec ret nil [:ret] [] [])))
          ((and fn ret-spec args)
           (let ((data (list :args (spec--conform* args arglist nil) :ret cret)))
             (unless (spec--valid-p fn data nil)
               (cons data (spec--explain* fn data nil [:fn] [] []))))))))

;;;; check

(defun spec-test--check-call (sym parts arglist)
  "Call SYM with ARGLIST; return t, or signal `spec-test-check-failed'.
PARTS is the plist of :args, :ret and :fn specs."
  (let* ((ret (spec-test-with-instrument-disabled (apply sym arglist)))
         (failure (spec-test--ret-problems parts arglist ret)))
    (when failure
      (signal 'spec-test-check-failed
              (list (list :spec/problems (cdr failure) :spec/value (car failure)
                          :spec-test/args arglist :spec-test/val (car failure)
                          :spec/failure :check-failed))))
    t))

(defun spec-test--check-1 (sym fspec opts)
  "Return the result plist of checking SYM against FSPEC with OPTS."
  (let* ((parts (spec--spec-parts fspec))
         (qc-opts (plist-get opts :spec-test-check/opts)))
    (if (null (plist-get parts :args))
        (list :spec fspec :sym sym
              :failure (list 'spec-test-check-failed (list :spec/failure :no-args-spec)))
      (let* ((args-gen (test-check-gen-fmap (lambda (a) (append a nil))
                                            (spec-gen (plist-get parts :args) (plist-get opts :gen))))
             (result (apply #'test-check-quick-check
                            (or (plist-get qc-opts :num-tests) 1000)
                            (test-check-prop-for-all*
                             (list args-gen)
                             (lambda (arglist) (spec-test--check-call sym parts arglist)))
                            (seq-mapcat (lambda (key) (and (plist-member qc-opts key)
                                                           (list key (plist-get qc-opts key))))
                                        '(:seed :max-size :reporter-fn)))))
        (append (list :spec fspec :spec-test-check/ret result :sym sym)
                (unless (plist-get result :pass?)
                  (list :failure (plist-get (plist-get result :shrunk) :result))))))))

(defun spec-test-check (&optional sym-or-syms opts)
  "Check the functions SYM-OR-SYMS name against their fdefs; return results.
SYM-OR-SYMS is a symbol, a list, or nil for all.  OPTS: :gen, overrides as
in `spec-gen'; :spec-test-check/opts, a plist of :num-tests (1000), :seed,
:max-size and :reporter-fn for `test-check-quick-check'."
  (spec--require-test-check)
  (seq-keep (lambda (sym)
              (when-let* ((fspec (spec-test--fspec sym)))
                (spec-test--check-1 sym fspec opts)))
            (spec-test--syms sym-or-syms)))

;;;; checking in tests

(defun spec-test--problem-lines (failure)
  "Return the explanation lines of FAILURE, a `spec-test-check-failed' condition.
Return nil for other conditions and for failures without problems."
  (when-let* (((eq (car-safe failure) 'spec-test-check-failed))
              (problems (plist-get (cadr failure) :spec/problems)))
    (split-string (with-output-to-string
                    (spec-explain-printer (list :spec/problems problems)))
                  "\n" t)))

(defun spec-test--report (result)
  "Return (DATA . TEXT), the report of RESULT, a failed `spec-test-check' result."
  (let* ((sym (plist-get result :sym))
         (failure (plist-get result :failure))
         (ret (plist-get result :spec-test-check/ret))
         (problems (spec-test--problem-lines failure))
         (explanation (if problems (string-join problems "\n") (error-message-string failure))))
    (if (null ret)
        (cons (list :checking sym :result failure) (format "%s: %s" sym explanation))
      (let ((args (aref (plist-get (plist-get ret :shrunk) :smallest) 0))
            (seed (plist-get ret :seed)))
        (cons (append (list :checking sym :smallest args :seed seed)
                      (if problems (list :problems problems) (list :result failure)))
              (format "%s failed its spec after %d tests, seed %d\nsmallest arguments: %s\n%s"
                      sym (plist-get ret :num-tests) seed (spec--print-str args) explanation))))))

(defun spec-test--fail (data text)
  "Fail the running ERT test with DATA, or the buttercup spec with TEXT.
Outside both, signal `spec-test-check-failed' with DATA."
  (cond ((ert-running-test) (ert-fail data))
        ((get 'buttercup-failed 'error-conditions) (signal 'buttercup-failed text))
        (t (signal 'spec-test-check-failed (list data)))))

(defun spec-test-checking (&optional sym-or-syms opts)
  "Run `spec-test-check' on SYM-OR-SYMS and fail the running test on a failure.
Works in ERT tests and buttercup specs; a function without an fdef fails
too.  OPTS as in `spec-test-check'.  Return the results."
  (let* ((syms (spec-test--syms sym-or-syms))
         (missing (seq-remove #'spec-test--fspec syms)))
    (when (or missing (null syms))
      (spec-test--fail (list :checking sym-or-syms :no-fdef missing)
                       (format "No fdef for %s"
                               (if missing (mapconcat #'symbol-name missing ", ") "any function"))))
    (let ((results (spec-test-check syms opts)))
      (when-let* ((failed (seq-find (lambda (r) (plist-get r :failure)) results)))
        (pcase-let ((`(,data . ,text) (spec-test--report failed)))
          (spec-test--fail data text)))
      results)))

;;;; instrument

(defun spec-test--signal (sym failure arglist)
  "Signal that a call of SYM with ARGLIST failed.
FAILURE is (VALUE . PROBLEMS)."
  (signal 'spec-test-instrument-failed
          (list sym (list :spec/problems (cdr failure) :spec/value (car failure)
                          :spec/fn sym :spec/args arglist :spec/failure :instrument))))

(defun spec-test--instrument-1 (sym parts opts)
  "Advise SYM to check each call against PARTS, given the instrument OPTS."
  (let ((args (plist-get parts :args))
        (replacement (map-elt (plist-get opts :replace) sym))
        (stub (memq sym (append (plist-get opts :stub) nil))))
    (when stub (spec--require-test-check))
    (advice-remove sym 'spec-test-instrument)
    (advice-add sym :around
                (lambda (orig &rest arglist)
                  (if spec-test--disabled
                      (apply orig arglist)
                    (when-let* ((problems (spec-test-with-instrument-disabled
                                            (spec--explain* args arglist nil [] [] []))))
                      (spec-test--signal sym (cons arglist problems) arglist))
                    (let ((ret (cond (replacement (apply replacement arglist))
                                     (stub (test-check-gen-generate
                                            (spec-gen (plist-get parts :ret) (plist-get opts :gen))))
                                     (t (apply orig arglist)))))
                      (when-let* ((failure (and spec-test-orchestra
                                                (spec-test-with-instrument-disabled
                                                  (spec-test--ret-problems parts arglist ret)))))
                        (spec-test--signal sym failure arglist))
                      ret)))
                '((name . spec-test-instrument)))))

(defun spec-test-instrument (&optional sym-or-syms opts)
  "Make the functions named SYM-OR-SYMS check every call against their fdefs.
SYM-OR-SYMS is a symbol, a list, or nil for all.  OPTS: :spec maps symbols
to fspecs, :stub lists symbols to stub, :gen holds overrides for stubs,
:replace maps symbols to functions.  Return the symbols instrumented."
  (seq-keep (lambda (sym)
              (when-let* ((fspec (spec-test--fspec sym opts))
                          (parts (spec--spec-parts fspec))
                          ((plist-get parts :args))
                          ((fboundp sym)))
                (spec-test--instrument-1 sym parts opts)
                sym))
            (spec-test--syms sym-or-syms)))

(defun spec-test--instrumented-p (sym)
  "Return non-nil if `spec-test-instrument' advised SYM."
  (and (fboundp sym) (advice-member-p 'spec-test-instrument sym)))

(defun spec-test-unstrument (&optional sym-or-syms)
  "Undo `spec-test-instrument' on SYM-OR-SYMS, a symbol, a list or nil for all.
Return the symbols that were instrumented."
  (seq-keep (lambda (sym)
              (when (spec-test--instrumented-p sym)
                (advice-remove sym 'spec-test-instrument)
                sym))
            (spec-test--syms sym-or-syms)))

(provide 'spec-test)
;;; spec-test.el ends here
