;;; spec-fn.el --- Function specs: fspec and fdef -*- lexical-binding: t; -*-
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

(require 'cl-lib)
(require 'spec-core)
(require 'spec-regex)

(declare-function test-check-gen-fmap "test-check-gen")
(declare-function test-check-gen-generate "test-check-gen")
(declare-function test-check-gen-return "test-check-gen")
(declare-function test-check-prop-for-all* "test-check-prop")
(declare-function test-check-quick-check "test-check")

(defcustom spec-fspec-iterations 0
  "How many generated calls check a function that an fspec conforms.
0 checks only `functionp' and `func-arity' against :args.  Clojure's
`*fspec-iterations*' is 21."
  :type 'natnum
  :group 'spec)

(define-error 'spec--fspec-failed "Function failed its fspec")

(defun spec--count-text (low high)
  "Return the argument counts from LOW to HIGH, nil meaning unbounded, as text."
  (cond ((null high) (format "%d or more" low))
        ((= low high) (format "%d" low))
        (t (format "%d to %d" low high))))

(defun spec--arity-problems (args f path via in)
  "Return a problem when the arity of F rejects an argument count of ARGS.
PATH, VIA and IN locate F; ARGS is a regex op or names one."
  (when-let* ((node (spec--spec-regex (spec--specize args))))
    (pcase-let ((`(,low . ,high) (spec--re-counts node))
                (`(,fmin . ,fmax) (func-arity f)))
      (unless (and (<= fmin low) (or (eq fmax 'many) (and high (<= high fmax))))
        (list (spec--problem path 'func-arity f via in
                             (format "Wrong number of arguments: %S, :args takes %s"
                                     (func-arity f) (spec--count-text low high))))))))

(defun spec--fspec-call-problems (parts f arglist settings path via in)
  "Return the problems of calling F with ARGLIST against PARTS, or nil.
PARTS is the plist of :args, :ret and :fn specs; PATH, VIA, IN locate F."
  (let ((args (plist-get parts :args))
        (ret (plist-get parts :ret))
        (fn (plist-get parts :fn)))
    (condition-case err
        (let* ((v (apply f arglist))
               (cret (if ret (spec--conform* ret v settings) v)))
          (cond ((eq cret :spec/invalid)
                 (spec--explain* ret v settings (spec--conj path :ret) via in))
                ((and fn ret)
                 (let ((data (list :args (spec--conform* args arglist settings) :ret cret)))
                   (unless (spec--valid-p fn data settings)
                     (spec--explain* fn data settings (spec--conj path :fn) via in))))))
      (error (list (spec--problem path '(apply fn) arglist via in (error-message-string err)))))))

(defun spec--fspec-check (parts f settings path via in)
  "Return the problems of F over `spec-fspec-iterations' generated arguments.
PARTS is the plist of :args, :ret and :fn specs; PATH, VIA, IN locate F."
  (spec--require-test-check)
  (let* ((args-gen (test-check-gen-fmap (lambda (a) (append a nil))
                                        (spec--gensub (plist-get parts :args) nil [] nil [])))
         (result (test-check-quick-check
                  spec-fspec-iterations
                  (test-check-prop-for-all*
                   (list args-gen)
                   (lambda (arglist)
                     (if-let* ((problems (spec--fspec-call-problems parts f arglist settings path via in)))
                         (signal 'spec--fspec-failed (list problems))
                       t))))))
    (unless (plist-get result :pass?)
      (let ((condition (plist-get (plist-get result :shrunk) :result)))
        (if (eq 'spec--fspec-failed (car-safe condition))
            (cadr condition)
          (signal (car condition) (cdr condition)))))))

(defun spec--fspec-problems (form parts f settings path via in)
  "Return the problems of the function F against the fspec FORM and PARTS.
SETTINGS is the plist of `spec-valid?'; PATH, VIA and IN locate F."
  (cond ((not (functionp f)) (list (spec--problem path 'functionp f via in)))
        ((null (plist-get parts :args))
         ;; Through %s, so `format-message' keeps the apostrophe straight.
         (error "%s" (concat "Can't conform fspec without args spec: "
                             (spec--print-str (spec--abbrev form)))))
        ((zerop spec-fspec-iterations) (spec--arity-problems (plist-get parts :args) f path via in))
        (t (spec--fspec-check parts f settings path via in))))

(defun spec--fspec-gen (parts)
  "Return a generator of functions that check their arguments against PARTS.
They return values generated for :ret."
  (let ((args (plist-get parts :args))
        (ret-gen (if-let* ((ret (plist-get parts :ret)))
                     (spec--gensub ret nil [:ret] nil [])
                   (spec--pred-gen 'always))))
    (test-check-gen-return
     (lambda (&rest arglist)
       (when (and args (not (spec--valid-p args arglist nil)))
         (signal 'spec-assertion-failed (list (spec--failure-data args arglist :assertion-failed))))
       (test-check-gen-generate ret-gen)))))

(defun spec--fspec (args ret fn gen-fn)
  "Return the spec of `spec-fspec' for the specs ARGS, RET, FN and GEN-FN."
  (let* ((parts (append (and args (list :args args)) (and ret (list :ret ret)) (and fn (list :fn fn))))
         (form (cons 'spec-fspec (cl-mapcan (lambda (pair) (list (car pair) (spec--sub-form (cadr pair))))
                                            (seq-partition parts 2)))))
    (spec--make
     :form form
     :conform (lambda (f settings)
                (if (spec--fspec-problems form parts f settings [] [] []) :spec/invalid f))
     :unform #'identity
     :explain (lambda (f settings path via in)
                (spec--fspec-problems form parts f settings path via in))
     :gen (lambda (&rest _) (if gen-fn (funcall gen-fn) (spec--fspec-gen parts)))
     :parts parts)))

(defmacro spec-fspec (&rest opts)
  "Return a spec of functions; it conforms a function to itself.
OPTS: :args, a regex op of the argument list; :ret, of the return value;
:fn, of the plist (:args CONFORMED :ret CONFORMED); :gen.  See
`spec-fspec-iterations'."
  (unless (cl-evenp (length opts)) (error "Odd number of arguments to spec-fspec: %S" opts))
  (cl-flet ((part (key) (and (plist-member opts key) (spec--sub-expand (plist-get opts key)))))
    `(spec--fspec ,(part :args) ,(part :ret) ,(part :fn) ,(plist-get opts :gen))))

(defun spec--describe-function-spec (function)
  "Insert the fdef of FUNCTION into its help buffer, if it has one.
Runs from `help-fns-describe-function-functions'."
  (when-let* ((fspec (and (symbolp function) (spec-get-spec function)))
              (form (spec--spec-form fspec))
              ((eq 'spec-fspec (car-safe form))))
    (insert "  Spec:\n")
    (mapc (lambda (key)
            (when-let* ((part (plist-member (cdr form) key)))
              (insert (format "    %s %s\n" key (spec--print-str (spec--abbrev (cadr part)))))))
          '(:args :ret :fn))
    (insert "\n")))

(defun spec--fdef (sym fspec)
  "Register FSPEC under SYM and show it in the help of SYM; return SYM."
  ;; Here, not at load time: requiring spec changes nothing until a function gets a spec.
  (add-hook 'help-fns-describe-function-functions #'spec--describe-function-spec)
  (spec-register sym fspec))

(defmacro spec-fdef (fn-sym &rest specs)
  "Register an fspec of SPECS under the symbol FN-SYM; return FN-SYM.
SPECS are the :args, :ret and :fn of `spec-fspec'.  `spec-test-check'
tests FN-SYM against it; `spec-test-instrument' checks its calls."
  (declare (indent 1))
  `(spec--fdef ',fn-sym (spec-fspec ,@specs)))

(provide 'spec-fn)
;;; spec-fn.el ends here
