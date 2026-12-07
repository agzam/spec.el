;;; spec-keys.el --- keys, schema and select specs of maps -*- lexical-binding: t; -*-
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
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'spec-core)

(declare-function test-check-gen-bind "test-check-gen")
(declare-function test-check-gen-choose "test-check-gen")
(declare-function test-check-gen-fmap "test-check-gen")
(declare-function test-check-gen-tuple "test-check-gen")
(defvar test-check-gen-boolean)

;;;; Shared helpers

(defun spec--qualified-p (k)
  "Return non-nil if K is a keyword with a namespace, like :ns/name."
  (and (keywordp k) (string-search "/" (symbol-name k))))

(defun spec--unqualify (k)
  "Return the keyword K without its namespace: :ns/name becomes :name."
  (if-let* ((slash (string-search "/" (symbol-name k))))
      (intern (concat ":" (substring (symbol-name k) (1+ slash))))
    k))

(defun spec--loose-p (x)
  "Return non-nil if the map X matches unqualified keys by name.
Alists and hash tables do: JSON parsers give them symbol and string keys."
  (or (hash-table-p x) (spec--alist-p x)))

(defun spec--key-variants (k loose)
  "Return the map keys that the keyword K matches, K first.
With LOOSE, an unqualified K also matches its name as a symbol and a string."
  (if (and loose (not (spec--qualified-p k)))
      (let ((name (substring (symbol-name k) 1)))
        (list k (intern name) name))
    (list k)))

(defun spec--map-key (x k)
  "Return a list whose car is the key of the map X that the keyword K matches.
Return nil when X has no such key."
  (thread-last (spec--loose-p x)
               (spec--key-variants k)
               (seq-drop-while (lambda (key) (not (map-contains-key x key))))))

(defun spec--key-keyword (k loose)
  "Return the keyword that the map key K stands for.
With LOOSE, a symbol or a string without a slash stands for the unqualified
keyword of its name, as in `spec--key-variants'; any other K stands for itself."
  (let ((name (cond ((stringp k) k)
                    ((and (symbolp k) (not (keywordp k))) (symbol-name k)))))
    (if (and loose name (not (string-search "/" name)))
        (intern (concat ":" name))
      k)))

(defun spec--key-keywords (x)
  "Return the keywords that the keys of the map X stand for."
  (let ((loose (spec--loose-p x)))
    (mapcar (lambda (k) (spec--key-keyword k loose)) (map-keys x))))

(defun spec--map-values-conform (value-spec x settings)
  "Return the map X with its values conformed, or :spec/invalid.
VALUE-SPEC returns the spec for a key keyword, or nil to keep its value."
  (let* ((loose (spec--loose-p x))
         (pairs (mapcar (pcase-lambda (`(,key . ,v))
                          (if-let* ((spec (funcall value-spec (spec--key-keyword key loose))))
                              (let ((c (spec--conform* spec v settings)))
                                (if (eq c :spec/invalid) :spec/invalid (cons key c)))
                            (cons key v)))
                        (map-pairs x))))
    (if (memq :spec/invalid pairs) :spec/invalid (spec--map-rebuild x pairs))))

(defun spec--map-values-explain (value-spec x settings path via in)
  "Return the problems of the values of the map X, in the order of X.
VALUE-SPEC is as in `spec--map-values-conform'; PATH, VIA and IN locate X.
PATH grows by the key keyword, IN by the key as X holds it."
  (let ((loose (spec--loose-p x)))
    (seq-mapcat (lambda (p)
                  (let ((k (spec--key-keyword (car p) loose)))
                    (when-let* ((spec (funcall value-spec k)))
                      (spec--explain* spec (cdr p) settings (spec--conj path k) via
                                      (spec--conj in (car p))))))
                (map-pairs x))))

(defun spec--map-values-unform (value-spec y)
  "Return the map Y with its values unformed; VALUE-SPEC as above."
  (let ((loose (spec--loose-p y)))
    (spec--map-rebuild y (mapcar (pcase-lambda (`(,key . ,v))
                                   (cons key (if-let* ((spec (funcall value-spec
                                                                      (spec--key-keyword key loose))))
                                                 (spec--unform* spec v)
                                               v)))
                                 (map-pairs y)))))

(defun spec--plist-gen (required optional)
  "Return a generator of plists with all keys of REQUIRED and some of OPTIONAL.
Both are lists of (KEY . GENERATOR); optional keys shrink away."
  (test-check-gen-fmap
   (lambda (parts)
     (append (cl-mapcan (lambda (entry v) (list (car entry) v))
                        required (append (aref parts 0) nil))
             (cl-mapcan (lambda (entry pick) (and (aref pick 0) (list (car entry) (aref pick 1))))
                        optional (append (aref parts 1) nil))))
   (test-check-gen-tuple
    (apply #'test-check-gen-tuple (mapcar #'cdr required))
    (apply #'test-check-gen-tuple
           (mapcar (lambda (entry) (test-check-gen-tuple test-check-gen-boolean (cdr entry)))
                   optional)))))

(defun spec--key-gens (entries overrides path rmap via)
  "Return (KEY . GENERATOR) for ENTRIES, a list of (KEY . SPEC).
Entries whose generator is pruned drop out.  OVERRIDES, PATH, RMAP and
VIA are as in `spec--gensub'."
  (seq-keep (lambda (entry)
              (when-let* ((gen (spec--gensub (cdr entry) overrides (spec--conj path (car entry))
                                             rmap via)))
                (cons (car entry) gen)))
            entries))

;;;; keys

(defun spec--req-ok (entry x un)
  "Return non-nil if the map X meets ENTRY of :req; UN means unqualified keys."
  (pcase entry
    ((pred keywordp) (spec--map-key x (if un (spec--unqualify entry) entry)))
    (`(or . ,entries) (seq-some (lambda (e) (spec--req-ok e x un)) entries))
    (`(and . ,entries) (seq-every-p (lambda (e) (spec--req-ok e x un)) entries))
    (_ (error "Not a key, or, and group: %S" entry))))

(defun spec--req-form (entry un)
  "Return the predicate form of ENTRY of :req; UN means unqualified keys."
  (pcase entry
    ((pred keywordp) `(map-contains-key % ,(if un (spec--unqualify entry) entry)))
    (`(,op . ,entries) (cons op (mapcar (lambda (e) (spec--req-form e un)) entries)))))

(defun spec--req-keys (entry)
  "Return the keywords in ENTRY of :req."
  (if (keywordp entry) (list entry) (mapcan #'spec--req-keys (cdr entry))))

(defun spec--req-choices (entry)
  "Return the key lists that each meet ENTRY of :req."
  (pcase entry
    ((pred keywordp) (list (list entry)))
    (`(or . ,entries) (mapcan #'spec--req-choices entries))
    (`(and . ,entries)
     (seq-reduce (lambda (acc e)
                   (mapcan (lambda (keys) (mapcar (lambda (more) (append keys more)) (spec--req-choices e)))
                           acc))
                 entries (list nil)))))

(defun spec--keys-gen (reqs opts overrides path rmap via)
  "Return the generator of `spec-keys'.
REQS lists (ENTRY . UN), OPTS (KEY . SPEC-NAME); OVERRIDES, PATH, RMAP and
VIA are as in `spec--gensub'."
  (let* ((choices (mapcar (lambda (req)
                            (mapcar (lambda (keys)
                                      (mapcar (lambda (k) (cons (if (cdr req) (spec--unqualify k) k) k)) keys))
                                    (spec--req-choices (car req))))
                          reqs))
         (required-candidates (seq-uniq (apply #'append (apply #'append choices))))
         (entries (seq-uniq (append required-candidates opts)))
         (gens (spec--key-gens entries overrides path rmap via))
         (gens-of (lambda (es) (seq-keep (lambda (e) (assq (car e) gens)) es))))
    (when (= (length (funcall gens-of required-candidates)) (length required-candidates))
      (test-check-gen-bind
       (apply #'test-check-gen-tuple
              (mapcar (lambda (c) (test-check-gen-choose 0 (1- (length c)))) choices))
       (lambda (picks)
         (let ((required (seq-uniq (cl-mapcan (lambda (c i) (copy-sequence (nth i c)))
                                              choices (append picks nil)))))
           (spec--plist-gen (funcall gens-of required)
                            (funcall gens-of (seq-remove (lambda (e) (assq (car e) required))
                                                         entries)))))))))

(defun spec--keys (args gen-fn)
  "Return the spec of `spec-keys' for the plist ARGS and the function GEN-FN."
  (let* ((arg (lambda (k) (append (plist-get args k) nil)))
         (reqs (append (mapcar (lambda (e) (cons e nil)) (funcall arg :req))
                       (mapcar (lambda (e) (cons e t)) (funcall arg :req-un))))
         (opts (append (mapcar (lambda (k) (cons k k)) (funcall arg :opt))
                       (mapcar (lambda (k) (cons (spec--unqualify k) k)) (funcall arg :opt-un))))
         (value-specs (append (mapcar (lambda (k) (cons k k))
                                      (mapcan #'spec--req-keys (funcall arg :req)))
                              (mapcar (lambda (k) (cons (spec--unqualify k) k))
                                      (mapcan #'spec--req-keys (funcall arg :req-un)))
                              opts))
         (value-spec (lambda (k)
                       (when-let* ((name (alist-get k value-specs)))
                         (and (gethash name spec--registry-table) name))))
         (missing (lambda (x) (seq-remove (lambda (req) (spec--req-ok (car req) x (cdr req))) reqs))))
    (spec--make
     :form (cons 'spec-keys (spec--opts-form args))
     :conform (lambda (x settings)
                (if (or (not (spec-map? x)) (funcall missing x))
                    :spec/invalid
                  (spec--map-values-conform value-spec x settings)))
     :unform (lambda (y) (spec--map-values-unform value-spec y))
     :explain (lambda (x settings path via in)
                (if (not (spec-map? x))
                    (list (spec--problem path 'spec-map? x via in))
                  (append (mapcar (lambda (req)
                                    (spec--problem path `(lambda (%) ,(spec--req-form (car req) (cdr req)))
                                                   x via in))
                                  (funcall missing x))
                          (spec--map-values-explain value-spec x settings path via in))))
     :gen (lambda (overrides path rmap via)
            (if gen-fn
                (funcall gen-fn)
              (spec--keys-gen reqs opts overrides path rmap via))))))

(defmacro spec-keys (&rest args)
  "Return a spec of maps that have the keys ARGS requires.
ARGS: :req and :opt, vectors of qualified keywords, :req taking (or ...)
and (and ...) groups; :req-un and :opt-un, whose keys drop the namespace and
match :k, k or \"k\" in alists and hash tables; :gen, which returns a generator."
  (unless (cl-evenp (length args)) (error "Odd number of arguments to spec-keys: %S" args))
  `(spec--keys ',(map-into (map-filter (lambda (k _) (not (eq k :gen))) args) 'plist)
               ,(plist-get args :gen)))

;;;; schema

(defun spec--schema-value-spec (info)
  "Return a function from a key to its spec under the schema INFO."
  (lambda (k)
    (or (alist-get k (plist-get info :unqualified))
        (and (spec--qualified-p k) (gethash k spec--registry-table) k))))

(defun spec--schema-allowed (info)
  "Return the keys of the schema INFO for its closed check."
  (append (plist-get info :keys) (mapcar #'car (plist-get info :unqualified))))

(defun spec--schema-make (form info closed)
  "Return a schema spec of FORM and INFO, checking extra keys when CLOSED."
  (let* ((value-spec (spec--schema-value-spec info))
         (allowed (spec--schema-allowed info))
         (closed-form `(lambda (%) (cl-subsetp (map-keys %) ',allowed)))
         (extra-p (lambda (x) (and closed (seq-difference (spec--key-keywords x) allowed)))))
    (spec--make
     :form form
     :conform (lambda (x settings)
                (if (or (not (spec-map? x)) (funcall extra-p x))
                    :spec/invalid
                  (spec--map-values-conform value-spec x settings)))
     :unform (lambda (y) (spec--map-values-unform value-spec y))
     :explain (lambda (x settings path via in)
                (cond ((not (spec-map? x)) (list (spec--problem path 'spec-map? x via in)))
                      ((funcall extra-p x) (list (spec--problem path closed-form x via in)))
                      (t (spec--map-values-explain value-spec x settings path via in))))
     :gen (lambda (overrides path rmap via)
            (spec--plist-gen nil (spec--key-gens
                                  (append (mapcar (lambda (k) (cons k k)) (plist-get info :keys))
                                          (plist-get info :unqualified))
                                  overrides path rmap via)))
     :schema (append info (list :close (lambda () (spec--schema-make form info t)))))))

(defun spec--schema (keys unqualified)
  "Return the spec of `spec-schema' for KEYS and UNQUALIFIED.
UNQUALIFIED is a list of (KEY . SPEC)."
  (spec--schema-make
   (list 'spec-schema
         (vconcat keys (and unqualified
                            (list (mapcan (lambda (p) (list (car p) (spec--sub-form (cdr p))))
                                          unqualified)))))
   (list :keys keys :unqualified unqualified)
   nil))

(eval-and-compile
  (defun spec--schema-expand (literal)
    "Return code for the schema LITERAL: a vector of keywords and plists, or a plist."
    (let* ((items (if (vectorp literal) (append literal nil) (list literal)))
           (keys (seq-filter #'keywordp items))
           (pairs (mapcan (lambda (item)
                            (and (consp item) (spec--key-pred-pairs item "spec-schema")))
                          items)))
      (unless (seq-every-p (lambda (item) (or (keywordp item) (consp item))) items)
        (error "A schema holds keywords and plists of keys and specs: %S" literal))
      `(spec--schema ',keys
                     (list ,@(mapcar (lambda (p) `(cons ,(car p) ,(spec--sub-expand (cdr p))))
                                     pairs))))))

(defmacro spec-schema (&rest coll)
  "Return a schema: a spec of maps whose keys are all optional.
COLL is a vector of qualified keywords and plists of unqualified keys and
spec forms, or one such plist; unqualified keys match as in `spec-keys'.
Registered qualified keys are checked too; the :closed setting rejects others."
  (pcase coll
    (`(,literal) (spec--schema-expand literal))
    (_ (error "Expected (spec-schema [KEY ... (KEY SPEC ...)]): %S" coll))))

;;;; select

(defun spec--schema-info (schema)
  "Return the key plist of SCHEMA, a schema object or name, or signal."
  (or (spec--spec-schema (spec--specize schema))
      (error "Not a schema: %S" (spec--sub-form schema))))

(defun spec--selection (selection)
  "Return (WILDCARD KEYS NESTED) of SELECTION.
SELECTION holds *, keywords and plists of keys and subselections."
  (let ((items (append selection nil)))
    (list (and (memq '* items) t)
          (seq-filter #'keywordp items)
          (mapcan (lambda (item)
                    (and (consp item)
                         (mapcar (lambda (pair) (cons (car pair) (cadr pair))) (seq-partition item 2))))
                  items))))

(defun spec--select-required (info wildcard keys)
  "Return the keys a selection requires: KEYS, plus all of INFO when WILDCARD."
  (seq-uniq (append (and wildcard (spec--schema-allowed info)) keys)))

(defun spec--select-key-schema (info k)
  "Return the schema for a subselection of the key K under INFO."
  (or (alist-get k (plist-get info :unqualified)) k))

(defun spec--select-problems (schema selection x settings path via in)
  "Return the problems of the map X against SCHEMA and SELECTION."
  (pcase-let* ((info (spec--schema-info schema))
               (`(,wildcard ,keys ,nested) (spec--selection selection)))
    (if (not (spec-map? x))
        (list (spec--problem path 'spec-map? x via in))
      (append
       (mapcar (lambda (k) (spec--problem path `(lambda (m) (map-contains-key m ,k)) x via in))
               (seq-remove (lambda (k) (spec--map-key x k))
                           (spec--select-required info wildcard keys)))
       (seq-mapcat (lambda (sub)
                     (when-let* ((found (spec--map-key x (car sub))))
                       (spec--select-problems (spec--select-key-schema info (car sub)) (cdr sub)
                                              (map-elt x (car found)) settings
                                              (spec--conj path (car sub)) via
                                              (spec--conj in (car found)))))
                   nested)
       (spec--map-values-explain (spec--schema-value-spec info) x settings path via in)))))

(defun spec--select-gen (schema selection overrides path rmap via)
  "Return a generator of maps that SCHEMA and SELECTION accept.
OVERRIDES, PATH, RMAP and VIA are as in `spec--gensub'."
  (pcase-let* ((info (spec--schema-info schema))
               (`(,wildcard ,keys ,nested) (spec--selection selection))
               (required (spec--select-required info wildcard keys))
               (spec-of (lambda (k)
                          (let ((s (alist-get k (plist-get info :unqualified))))
                            (if-let* ((sub (alist-get k nested)))
                                (spec--select-spec (or s k) (list 'spec-select (or s k) sub) sub)
                              (or s k)))))
               (required-gens (spec--key-gens (mapcar (lambda (k) (cons k (funcall spec-of k))) required)
                                              overrides path rmap via))
               (optional (seq-remove (lambda (k) (memq k required)) (spec--schema-allowed info))))
    (when (= (length required-gens) (length required))
      (spec--plist-gen required-gens
                       (spec--key-gens (mapcar (lambda (k) (cons k (funcall spec-of k))) optional)
                                       overrides path rmap via)))))

(defun spec--select-spec (schema form selection)
  "Return a select spec of SCHEMA, a schema object or name, and SELECTION.
FORM is the spec's form."
  (spec--make
   :form form
   :conform (lambda (x settings)
              (if (spec--select-problems schema selection x settings [] [] [])
                  :spec/invalid
                (spec--map-values-conform (spec--schema-value-spec (spec--schema-info schema)) x settings)))
   :unform (lambda (y)
             (spec--map-values-unform (spec--schema-value-spec (spec--schema-info schema)) y))
   :explain (lambda (x settings path via in)
              (spec--select-problems schema selection x settings path via in))
   :gen (lambda (overrides path rmap via)
          (spec--select-gen schema selection overrides path rmap via))))

(defmacro spec-select (schema selection)
  "Return a spec of maps with the keys SELECTION requires from SCHEMA.
SCHEMA is a schema name, a schema literal or a schema form.  SELECTION is
a vector of keywords, * for every key of SCHEMA, and plists that map a key
to the selection its map value needs."
  (let ((literal (or (vectorp schema) (keywordp (car-safe schema))))
        (s (make-symbol "schema")))
    `(let ((,s ,(if literal (spec--schema-expand schema) schema)))
       (spec--select-spec ,s
                          (list 'spec-select
                                ,(if (or literal (keywordp schema)) `',schema `(spec--sub-form ,s))
                                ',selection)
                          ',selection))))

(provide 'spec-keys)
;;; spec-keys.el ends here
