;;; spec.el --- Data specifications after Clojure's spec -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: December 04, 2026
;; Version: 0.1.0
;; Keywords: lisp tools
;; Homepage: https://github.com/agzam/spec.el
;; Package-Requires: ((emacs "29.1"))
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Specs with the names and behavior of Clojure's spec2: validate, conform
;; and explain data, generate it with the test-check package, and check
;; functions against `spec-fdef'.  Shorthands such as ("s/" . "spec-") let
;; Clojure spec code read the same.
;;
;;; Code:

(require 'subr-x)
(require 'spec-core)
(require 'spec-ops)
(require 'spec-keys)
(require 'spec-regex)
(require 'spec-fn)

(defun spec--read-name (prompt)
  "Read the name of a registered spec with PROMPT."
  (intern (completing-read prompt
                           (sort (mapcar #'prin1-to-string (hash-table-keys spec--registry-table))
                                 #'string<)
                           nil t)))

(defun spec--describe-buffer (spec interactive)
  "Show SPEC's docstring, form and samples in a help buffer.
INTERACTIVE non-nil means a command asked for it."
  (help-setup-xref (list #'spec-describe spec t) interactive)
  (with-help-window (help-buffer)
    (princ (format "%s is a spec.\n\n" (spec--print-str spec)))
    (when-let* ((doc (and (spec--name-p spec) (gethash spec spec--doc-table))))
      (princ (concat doc "\n\n")))
    (princ (concat "Form:\n\n" (pp-to-string (spec-form spec)) "\nSamples:\n\n"))
    (princ (condition-case err
               (mapconcat (lambda (pair)
                            (format "  %s => %s" (spec--print-str (aref pair 0))
                                    (spec--print-str (aref pair 1))))
                          (spec-exercise spec 5)
                          "\n")
             (error (concat "  " (error-message-string err)))))
    (princ "\n")))

;;;###autoload
(defun spec-describe (spec &optional interactive)
  "Return the abbreviated form of SPEC, a spec object or a registered name.
Interactively, or with INTERACTIVE non-nil, show SPEC's docstring, form
and generated samples in a help buffer instead."
  (interactive (list (spec--read-name "Describe spec: ") t))
  (if interactive
      (spec--describe-buffer spec interactive)
    (spec--abbrev (spec-form spec))))

;;;; ERT and buttercup

(defun spec--explain-lines (spec x &optional settings)
  "Return the lines that explain why X is not valid for SPEC, or nil.
SETTINGS as in `spec-valid?'.  A failed (should (spec-valid? ...)) shows
them, as the `ert-explainer' of `spec-valid?'."
  (unless (spec-valid? spec x settings)
    (split-string (spec-explain-str spec x settings) "\n" t)))

(put 'spec-valid? 'ert-explainer #'spec--explain-lines)

(defun spec--conform-to-matcher (value spec &optional settings)
  "Match VALUE against SPEC for (expect VALUE :to-conform-to SPEC [SETTINGS]).
Each argument is a function that returns it, as buttercup passes them.
Return (MATCHED . MESSAGE); MESSAGE explains why VALUE fails SPEC."
  (let* ((x (funcall value))
         (s (funcall spec))
         (opts (and settings (funcall settings)))
         (name (spec--print-str (if (spec--name-p s) s (spec-describe s)))))
    (if (spec-valid? s x opts)
        (cons t (format "Expected %s not to conform to %s" (spec--print-str x) name))
      (cons nil (format "Expected %s to conform to %s:\n%s" (spec--print-str x) name
                        (string-trim-right (spec-explain-str s x opts)))))))

(put :to-conform-to 'buttercup-matcher #'spec--conform-to-matcher)

(provide 'spec)
;;; spec.el ends here
