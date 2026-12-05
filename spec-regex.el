;;; spec-regex.el --- Regex specs of sequences: cat, alt, *, +, ? and nest -*- lexical-binding: t; -*-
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
;; A regex op matches a list or vector by derivatives: each element turns
;; the node into the node that matches the rest.  Nodes are lists: (accept
;; VALUE), (elem SPEC), (spliced REGEX-SPEC), (cat KEYS NODES FORMS ACC),
;; (alt KEYS NODES FORMS TAGGED), (rep CURRENT ELEM ACC MIN), (choice NODES).
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'spec-core)

(declare-function test-check-gen-bind "test-check-gen")
(declare-function test-check-gen-fmap "test-check-gen")
(declare-function test-check-gen-list "test-check-gen")
(declare-function test-check-gen-return "test-check-gen")
(declare-function test-check-gen-tuple "test-check-gen")
(defvar test-check-gen-boolean)

;;;; Nodes

(defconst spec--nothing :spec/nil
  "What a `spec-?' that matched no element conforms to, as in spec2.")

(defun spec--re-wrap (spec)
  "Return the node of SPEC, a spec object or name, inside a regex op."
  (if (and (spec--spec-p spec) (spec--spec-regex spec))
      (list 'spliced spec)
    (list 'elem spec)))

(defun spec--re-resolve (node)
  "Return NODE with a spliced regex, or the name of one, replaced by its node."
  (pcase node
    (`(spliced ,s) (spec--re-resolve (spec--spec-regex s)))
    (`(elem ,(and s (pred spec--name-p)))
     (let ((resolved (spec--resolve-name s)))
       (if (spec--spec-regex resolved) (spec--re-resolve (spec--spec-regex resolved)) node)))
    (_ node)))

(defun spec--re-choice (nodes)
  "Return the alternatives NODES, in order of preference, as one node or nil."
  (let ((live (seq-mapcat (lambda (n) (pcase n ('nil nil) (`(choice ,ns) ns) (_ (list n)))) nodes)))
    (if (cdr live) (list 'choice live) (car live))))

(defun spec--re-cat-value (acc)
  "Return ACC, a reversed alist of a cat's matches, as a plist."
  (mapcan (lambda (kv) (list (car kv) (cdr kv))) (reverse acc)))

(defun spec--re-cat-node (keys nodes forms acc)
  "Return a cat node of KEYS, NODES, FORMS and ACC.
With no NODES left, return an accept node of the matches."
  (if nodes
      (list 'cat keys nodes forms acc)
    (list 'accept (spec--re-cat-value acc))))

(defun spec--re-alt-node (keys nodes forms tagged)
  "Return an alt node of the live branches KEYS, NODES and FORMS, or nil.
A single finished branch becomes an accept; TAGGED alts return [KEY VALUE]."
  (cond ((null nodes) nil)
        ((and (null (cdr nodes)) (eq 'accept (caar nodes)))
         (let ((v (cadar nodes)))
           (list 'accept (if tagged (vector (car keys) v) v))))
        (t (list 'alt keys nodes forms tagged))))

(defun spec--re-rep-step (derived elem acc min)
  "Return the rep node after an element derived to DERIVED, or nil.
ELEM, ACC and MIN are the rep's element node, matches and minimum count."
  (pcase derived
    ('nil nil)
    (`(accept ,v) (list 'rep nil elem (cons v acc) min))
    (_ (list 'rep derived elem acc min))))

(defun spec--re-nullable (node)
  "Return non-nil if NODE can finish without more elements."
  (pcase (spec--re-resolve node)
    (`(accept ,_) t)
    (`(elem ,_) nil)
    (`(cat ,_ ,nodes . ,_) (seq-every-p #'spec--re-nullable nodes))
    (`(alt ,_ ,nodes . ,_) (seq-some #'spec--re-nullable nodes))
    (`(rep ,current ,_ ,acc ,min)
     (if current
         (and (spec--re-nullable current) (<= min (1+ (length acc))))
       (<= min (length acc))))
    (`(choice ,nodes) (seq-some #'spec--re-nullable nodes))))

(defun spec--re-omit-p (node value)
  "Return non-nil for a VALUE of NODE on no more elements that a cat must omit."
  (pcase (spec--re-resolve node)
    (`(,(or 'cat 'rep) . ,_) (or (null value) (equal value [])))
    (`(choice ,nodes) (spec--re-omit-p (seq-find #'spec--re-nullable nodes) value))
    (_ (eq value spec--nothing))))

(defun spec--re-push (acc key node)
  "Return ACC with KEY and NODE's value when NODE finishes on no more elements."
  (let ((v (spec--re-return node)))
    (if (spec--re-omit-p node v) acc (cons (cons key v) acc))))

(defun spec--re-return (node)
  "Return the value of NODE, a nullable node, finishing now."
  (pcase (spec--re-resolve node)
    (`(accept ,v) v)
    (`(cat ,keys ,nodes ,_ ,acc)
     (spec--re-cat-value
      (seq-reduce (lambda (acc pair) (spec--re-push acc (car pair) (cdr pair)))
                  (cl-mapcar #'cons keys nodes) acc)))
    (`(alt ,keys ,nodes ,_ ,tagged)
     (let* ((i (seq-position nodes nil (lambda (n _) (spec--re-nullable n))))
            (v (spec--re-return (nth i nodes))))
       (if tagged (vector (nth i keys) v) v)))
    (`(rep ,current ,_ ,acc ,_)
     (vconcat (reverse (if current (cons (spec--re-return current) acc) acc))))
    (`(choice ,nodes) (spec--re-return (seq-find #'spec--re-nullable nodes)))))

;;;; Derivatives

(defun spec--re-deriv-cat (keys nodes forms acc x settings)
  "Return the cat of KEYS, NODES, FORMS and ACC after it consumes X, or nil.
SETTINGS is the plist of `spec-valid?'."
  (when nodes
    (let ((first (car nodes)))
      (spec--re-choice
       (list (when-let* ((d (spec--re-deriv first x settings)))
               (if (eq 'accept (car d))
                   (spec--re-cat-node (cdr keys) (cdr nodes) (cdr forms)
                                      (cons (cons (car keys) (cadr d)) acc))
                 (list 'cat keys (cons d (cdr nodes)) forms acc)))
             (and (spec--re-nullable first)
                  (spec--re-deriv-cat (cdr keys) (cdr nodes) (cdr forms)
                                      (spec--re-push acc (car keys) first) x settings)))))))

(defun spec--re-deriv (node x settings)
  "Return NODE after it consumes the element X, or nil if X does not fit.
SETTINGS is the plist of `spec-valid?'."
  (pcase (spec--re-resolve node)
    (`(accept ,_) nil)
    (`(elem ,s) (let ((c (spec--conform* s x settings)))
                  (unless (eq c :spec/invalid) (list 'accept c))))
    (`(cat ,keys ,nodes ,forms ,acc) (spec--re-deriv-cat keys nodes forms acc x settings))
    (`(alt ,keys ,nodes ,forms ,tagged)
     (let ((live (seq-filter #'cadr (cl-mapcar (lambda (k n f) (list k (spec--re-deriv n x settings) f))
                                               keys nodes forms))))
       (spec--re-alt-node (mapcar #'car live) (mapcar #'cadr live) (mapcar #'caddr live) tagged)))
    (`(rep ,current ,elem ,acc ,min)
     (spec--re-choice
      (list (spec--re-rep-step (spec--re-deriv (or current elem) x settings) elem acc min)
            (and current (spec--re-nullable current)
                 (spec--re-rep-step (spec--re-deriv elem x settings) elem
                                    (cons (spec--re-return current) acc) min)))))
    (`(choice ,nodes) (spec--re-choice (mapcar (lambda (n) (spec--re-deriv n x settings)) nodes)))))

(defun spec--re-conform (node x settings)
  "Return the list or vector X conformed by the regex NODE, or :spec/invalid."
  (if (not (spec--sequential-p x))
      :spec/invalid
    (named-let walk ((node node) (items (append x nil)))
      (if (null items)
          (if (spec--re-nullable node)
              (let ((v (spec--re-return node))) (unless (eq v spec--nothing) v))
            :spec/invalid)
        (if-let* ((d (spec--re-deriv node (car items) settings)))
            (walk d (cdr items))
          :spec/invalid)))))

;;;; Explain

(defun spec--re-path (path key)
  "Return PATH with KEY appended, PATH itself for a nil KEY."
  (if key (spec--conj path key) path))

(defun spec--re-cat-pick (keys nodes forms)
  "Return (KEY NODE FORM) of the cat part to explain from KEYS, NODES and FORMS.
That is the only part, or the first that cannot finish without elements;
nil when there is none."
  (let ((parts (cl-mapcar #'list keys nodes forms)))
    (if (cdr parts)
        (seq-find (lambda (part) (not (spec--re-nullable (nth 1 part)))) parts)
      (car parts))))

(defun spec--re-explain-node (node path via in i x settings)
  "Return the problems of NODE with the element X at index I, or nil.
PATH, VIA and IN locate NODE; SETTINGS is the plist of `spec-valid?'."
  (pcase (spec--re-resolve node)
    (`(accept ,_) nil)
    (`(elem ,s) (spec--explain* s x settings path via (spec--conj in i)))
    (`(cat ,keys ,nodes ,forms ,_)
     (pcase (spec--re-cat-pick keys nodes forms)
       (`(,k ,n ,_) (spec--re-explain-node n (spec--re-path path k) via in i x settings))))
    (`(alt ,keys ,nodes ,_ ,_)
     (seq-mapcat (lambda (part)
                   (spec--re-explain-node (cdr part) (spec--re-path path (car part)) via in i x settings))
                 (cl-mapcar #'cons keys nodes)))
    (`(rep ,current ,elem . ,_) (spec--re-explain-node (or current elem) path via in i x settings))
    (`(choice ,nodes)
     (seq-mapcat (lambda (n) (spec--re-explain-node n path via in i x settings)) nodes))))

(defun spec--re-insufficient (node path via in)
  "Return the problems of NODE running out of elements.
PATH, VIA and IN locate NODE."
  (pcase (spec--re-resolve node)
    (`(accept ,_) nil)
    (`(elem ,s)
     (list (spec--problem path (spec--sub-form s) nil (if (spec--name-p s) (spec--conj via s) via) in
                          "Insufficient input")))
    (`(cat ,keys ,nodes ,forms ,_)
     (pcase (spec--re-cat-pick keys nodes forms)
       (`(,k ,n ,_) (spec--re-insufficient n (spec--re-path path k) via in))))
    (`(alt ,keys ,nodes ,forms ,tagged)
     (if tagged
         (list (spec--problem path (cons 'spec-alt (cl-mapcan #'list keys forms)) nil via in
                              "Insufficient input"))
       (seq-mapcat (lambda (n) (spec--re-insufficient n path via in)) nodes)))
    (`(rep ,current ,elem . ,_) (spec--re-insufficient (or current elem) path via in))
    (`(choice ,nodes) (seq-mapcat (lambda (n) (spec--re-insufficient n path via in)) nodes))))

(defun spec--re-explain (node form x settings path via in)
  "Return the problems of X against the regex NODE whose form is FORM.
PATH, VIA and IN locate X; SETTINGS is the plist of `spec-valid?'."
  (if (not (spec--sequential-p x))
      (list (spec--problem path spec--sequential-form x via in))
    (named-let walk ((node node) (items (append x nil)) (i 0))
      (if (null items)
          (unless (spec--re-nullable node) (spec--re-insufficient node path via in))
        (if-let* ((d (spec--re-deriv node (car items) settings)))
            (walk d (cdr items) (1+ i))
          (or (spec--re-explain-node node path via in i (car items) settings)
              (list (spec--problem path form items via (spec--conj in i) "Extra input"))))))))

;;;; Unform and generators

(defun spec--re-unform-part (spec v)
  "Return the elements that SPEC unforms the value V to; regexes splice."
  (if (spec--spec-regex (spec--specize spec))
      (spec--unform* spec v)
    (list (spec--unform* spec v))))

(defun spec--re-part-gen (spec overrides path rmap via)
  "Return a generator of SPEC's elements in a sequence, or nil if pruned.
OVERRIDES, PATH, RMAP and VIA are as in `spec--gensub'."
  (when-let* ((g (spec--gensub spec overrides path rmap via)))
    (if (spec--spec-regex (spec--specize spec))
        (test-check-gen-fmap (lambda (s) (append s nil)) g)
      (test-check-gen-fmap #'list g))))

(defun spec--re-make (form node unform seq-gen)
  "Return a regex op spec of FORM and NODE.
UNFORM returns a list; SEQ-GEN takes the arguments of a gen function and
returns a generator of lists, or nil."
  (spec--make
   :form form
   :conform (lambda (x settings) (spec--re-conform node x settings))
   :unform unform
   :explain (lambda (x settings path via in) (spec--re-explain node form x settings path via in))
   :gen (lambda (overrides path rmap via)
          (when-let* ((g (funcall seq-gen overrides path rmap via)))
            (test-check-gen-bind test-check-gen-boolean
                                 (lambda (vec) (test-check-gen-fmap (if vec #'vconcat #'identity) g)))))
   :regex node))

;;;; Ops

(defun spec--cat (keys specs)
  "Return the spec of `spec-cat' for KEYS and SPECS."
  (let ((pairs (cl-mapcar #'cons keys specs)))
    (spec--re-make
     (cons 'spec-cat (cl-mapcan (lambda (k s) (list k (spec--sub-form s))) keys specs))
     ;; Not `spec--re-cat-node': an empty cat stays a cat, so a parent cat omits it.
     (list 'cat keys (mapcar #'spec--re-wrap specs) (mapcar #'spec--sub-form specs) nil)
     (lambda (y)
       (seq-mapcat (lambda (pair)
                     (when (plist-member y (car pair))
                       (spec--re-unform-part (cdr pair) (plist-get y (car pair)))))
                   pairs))
     (lambda (overrides path rmap via)
       (let ((parts (mapcar (lambda (pair)
                              (spec--re-part-gen (cdr pair) overrides (spec--conj path (car pair)) rmap via))
                            pairs)))
         (unless (memq nil parts)
           (test-check-gen-fmap (lambda (v) (apply #'append (append v nil)))
                                (apply #'test-check-gen-tuple parts))))))))

(defmacro spec-cat (&rest key-pred-forms)
  "Return a regex op that matches its parts in sequence.
KEY-PRED-FORMS alternates keyword tags and spec forms; it conforms to a
plist of the tags that matched.  Nested regex ops splice in."
  (let ((pairs (spec--key-pred-pairs key-pred-forms "spec-cat")))
    `(spec--cat ',(mapcar #'car pairs) (list ,@(mapcar (lambda (p) (spec--sub-expand (cdr p))) pairs)))))

(defun spec--alt (keys specs)
  "Return the spec of `spec-alt' for KEYS and SPECS."
  (let ((pairs (cl-mapcar #'cons keys specs)))
    (spec--re-make
     (cons 'spec-alt (cl-mapcan (lambda (k s) (list k (spec--sub-form s))) keys specs))
     (spec--re-alt-node keys (mapcar #'spec--re-wrap specs) (mapcar #'spec--sub-form specs) t)
     (lambda (y)
       (if-let* ((spec (and (vectorp y) (= 2 (length y)) (alist-get (aref y 0) pairs))))
           (spec--re-unform-part spec (aref y 1))
         (error "No branch of %S matches %S" keys y)))
     (lambda (overrides path rmap via)
       (when-let* ((parts (seq-keep (lambda (pair)
                                      (spec--re-part-gen (cdr pair) overrides
                                                         (spec--conj path (car pair)) rmap via))
                                    pairs)))
         (spec--one-of parts))))))

(defmacro spec-alt (&rest key-pred-forms)
  "Return a regex op that matches the first of its alternatives that fits.
KEY-PRED-FORMS alternates keyword tags and spec forms; it conforms to
[TAG VALUE]."
  (let ((pairs (spec--key-pred-pairs key-pred-forms "spec-alt")))
    `(spec--alt ',(mapcar #'car pairs) (list ,@(mapcar (lambda (p) (spec--sub-expand (cdr p))) pairs)))))

(defun spec--rep (op spec min)
  "Return the spec of OP, `spec-*' or `spec-+', for SPEC and the count MIN."
  (spec--re-make
   (list op (spec--sub-form spec))
   (list 'rep nil (spec--re-wrap spec) nil min)
   (lambda (y) (seq-mapcat (lambda (v) (spec--re-unform-part spec v)) y))
   (lambda (overrides path rmap via)
     (let ((part (spec--re-part-gen spec overrides path rmap via)))
       (cond ((null part) (and (zerop min) (test-check-gen-return nil)))
             ((zerop min) (test-check-gen-fmap (lambda (parts) (apply #'append parts))
                                               (test-check-gen-list part)))
             (t (test-check-gen-fmap (lambda (v) (apply #'append (aref v 0) (aref v 1)))
                                     (test-check-gen-tuple part (test-check-gen-list part)))))))))

(defmacro spec-* (pred-form)
  "Return a regex op that matches zero or more elements of PRED-FORM.
It conforms to a vector of the matches."
  `(spec--rep 'spec-* ,(spec--sub-expand pred-form) 0))

(defmacro spec-+ (pred-form)
  "Return a regex op that matches one or more elements of PRED-FORM.
It conforms to a vector of the matches."
  `(spec--rep 'spec-+ ,(spec--sub-expand pred-form) 1))

(defun spec--opt (spec)
  "Return the spec of `spec-?' for SPEC."
  (spec--re-make
   (list 'spec-? (spec--sub-form spec))
   (list 'alt (list nil nil) (list (spec--re-wrap spec) (list 'accept spec--nothing))
         (list (spec--sub-form spec) nil) nil)
   (lambda (y) (unless (or (null y) (eq y spec--nothing)) (spec--re-unform-part spec y)))
   (lambda (overrides path rmap via)
     (if-let* ((part (spec--re-part-gen spec overrides path rmap via)))
         (spec--one-of (list (test-check-gen-return nil) part))
       (test-check-gen-return nil)))))

(defmacro spec-? (pred-form)
  "Return a regex op that matches zero or one element of PRED-FORM.
It conforms to the match itself."
  `(spec--opt ,(spec--sub-expand pred-form)))

(defun spec--nest (spec)
  "Return the spec of `spec-nest' for SPEC, a regex op or its name."
  (spec--make
   :form (list 'spec-nest (spec--sub-form spec))
   :conform (lambda (x settings) (spec--conform* spec x settings))
   :unform (lambda (y) (spec--unform* spec y))
   :explain (lambda (x settings path via in) (spec--explain* spec x settings path via in))
   :gen (lambda (overrides path rmap via) (spec--gensub spec overrides path rmap via))))

(defmacro spec-nest (regex)
  "Return a spec of one element that is a sequence REGEX matches.
Inside another regex op, REGEX then matches a nested list or vector
instead of splicing in."
  `(spec--nest ,(spec--sub-expand regex)))

(defun spec--re-counts (node)
  "Return (MIN . MAX), how many elements NODE matches; a nil MAX is unbounded."
  (pcase (spec--re-resolve node)
    (`(accept ,_) (cons 0 0))
    (`(elem ,_) (cons 1 1))
    (`(cat ,_ ,nodes . ,_)
     (seq-reduce (lambda (acc n)
                   (let ((c (spec--re-counts n)))
                     (cons (+ (car acc) (car c)) (and (cdr acc) (cdr c) (+ (cdr acc) (cdr c))))))
                 nodes (cons 0 0)))
    ((or `(alt ,_ ,nodes . ,_) `(choice ,nodes))
     (let ((counts (mapcar #'spec--re-counts nodes)))
       (cons (apply #'min (mapcar #'car counts))
             (and (seq-every-p #'cdr counts) (apply #'max (mapcar #'cdr counts))))))
    (`(rep ,_ ,elem ,_ ,min)
     (let ((c (spec--re-counts elem)))
       (cons (* min (car c)) (and (eql 0 (cdr c)) 0))))))

(provide 'spec-regex)
;;; spec-regex.el ends here
