;;; spec-ops.el --- and, or, nilable and collection specs -*- lexical-binding: t; -*-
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
(require 'spec-core)

(declare-function test-check-gen-bind "test-check-gen")
(declare-function test-check-gen-choose "test-check-gen")
(declare-function test-check-gen-fmap "test-check-gen")
(declare-function test-check-gen-large-integer* "test-check-gen")
(declare-function test-check-gen-map "test-check-gen")
(declare-function test-check-gen-return "test-check-gen")
(declare-function test-check-gen-tuple "test-check-gen")
(declare-function test-check-gen-vector "test-check-gen")
(declare-function test-check-gen-vector-distinct "test-check-gen")
(defvar test-check-gen-any)

;;;; and, and-

(defun spec--and (specs)
  "Return the spec of `spec-and' for the list SPECS."
  (spec--make
   :form (cons 'spec-and (mapcar #'spec--sub-form specs))
   :conform (lambda (x settings)
              (named-let next ((v x) (specs specs))
                (if (or (null specs) (eq v :spec/invalid))
                    v
                  (next (spec--conform* (car specs) v settings) (cdr specs)))))
   :unform (lambda (y) (seq-reduce (lambda (v s) (spec--unform* s v)) (reverse specs) y))
   :explain (lambda (x settings path via in)
              (named-let next ((v x) (specs specs))
                (when specs
                  (let ((c (spec--conform* (car specs) v settings)))
                    (if (eq c :spec/invalid)
                        (spec--explain* (car specs) v settings path via in)
                      (next c (cdr specs)))))))
   :gen (lambda (overrides path rmap via)
          (if specs
              (spec--gensub (car specs) overrides path rmap via)
            test-check-gen-any))))

(defmacro spec-and (&rest pred-forms)
  "Return a spec that conforms a value with each of PRED-FORMS in turn.
Each spec gets the value the previous one conformed to.  It generates
from the first spec and keeps the values valid for all of them."
  `(spec--and (list ,@(mapcar #'spec--sub-expand pred-forms))))

(defun spec--and- (specs)
  "Return the spec of `spec-and-' for the non-empty list SPECS."
  (spec--make
   :form (cons 'spec-and- (mapcar #'spec--sub-form specs))
   :conform (lambda (x settings)
              (let ((c (spec--conform* (car specs) x settings)))
                (if (or (eq c :spec/invalid)
                        (seq-some (lambda (s) (not (spec--valid-p s x settings))) (cdr specs)))
                    :spec/invalid
                  c)))
   :unform (lambda (y) (spec--unform* (car specs) y))
   :explain (lambda (x settings path via in)
              (seq-some (lambda (s) (spec--explain* s x settings path via in)) specs))
   :gen (lambda (overrides path rmap via) (spec--gensub (car specs) overrides path rmap via))))

(defmacro spec-and- (&rest pred-forms)
  "Return a spec valid when all PRED-FORMS accept the original value.
It conforms, unforms and generates with the first spec only."
  (unless pred-forms (error "No specs given to spec-and-"))
  `(spec--and- (list ,@(mapcar #'spec--sub-expand pred-forms))))

;;;; or, nilable

(defun spec--or (keys specs)
  "Return the spec of `spec-or' for the tags KEYS and the specs SPECS."
  (let ((pairs (cl-mapcar #'cons keys specs)))
    (spec--make
     :form (cons 'spec-or (mapcan (lambda (pair) (list (car pair) (spec--sub-form (cdr pair)))) pairs))
     :conform (lambda (x settings)
                (named-let next ((pairs pairs))
                  (if (null pairs)
                      :spec/invalid
                    (let ((c (spec--conform* (cdar pairs) x settings)))
                      (if (eq c :spec/invalid)
                          (next (cdr pairs))
                        (vector (caar pairs) c))))))
     :unform (lambda (y)
               (if-let* ((spec (and (vectorp y) (= 2 (length y)) (alist-get (aref y 0) pairs))))
                   (spec--unform* spec (aref y 1))
                 (error "No branch of %S matches %S" keys y)))
     :explain (lambda (x settings path via in)
                (unless (seq-some (lambda (pair) (spec--valid-p (cdr pair) x settings)) pairs)
                  (seq-mapcat (lambda (pair)
                                (spec--explain* (cdr pair) x settings (spec--conj path (car pair)) via in))
                              pairs)))
     :gen (lambda (overrides path rmap via)
            (when-let* ((gens (seq-keep (lambda (pair)
                                          (spec--gensub (cdr pair) overrides
                                                        (spec--conj path (car pair)) rmap via))
                                        pairs)))
              (spec--one-of gens))))))

(defmacro spec-or (&rest key-pred-forms)
  "Return a spec that conforms a value to [KEY CONFORMED] of its first match.
KEY-PRED-FORMS alternates keyword tags and spec forms."
  (let ((pairs (spec--key-pred-pairs key-pred-forms "spec-or")))
    `(spec--or ',(mapcar #'car pairs) (list ,@(mapcar (lambda (p) (spec--sub-expand (cdr p))) pairs)))))

(defun spec--nilable (pred)
  "Return the spec of `spec-nilable' for the spec PRED."
  (spec--make
   :form (list 'spec-nilable (spec--sub-form pred))
   :conform (lambda (x settings) (if (null x) nil (spec--conform* pred x settings)))
   :unform (lambda (y) (and y (spec--unform* pred y)))
   :explain (lambda (x settings path via in)
              (unless (or (null x) (spec--valid-p pred x settings))
                (append (spec--explain* pred x settings (spec--conj path :spec/pred) via in)
                        (list (spec--problem (spec--conj path :spec/nil) 'null x via in)))))
   :gen (lambda (overrides path rmap via)
          (if-let* ((inner (spec--gensub pred overrides (spec--conj path :spec/pred) rmap via)))
              (test-check-gen-bind (test-check-gen-choose 0 9)
                                   (lambda (i) (if (zerop i) (test-check-gen-return nil) inner)))
            (test-check-gen-return nil)))))

(defmacro spec-nilable (pred)
  "Return a spec that accepts nil and the values the spec form PRED accepts."
  `(spec--nilable ,(spec--sub-expand pred)))

;;;; int-in, tuple

(defun spec-int-in-range? (start end val)
  "Return t if VAL is an integer with START <= VAL < END."
  (and (integerp val) (<= start val) (< val end)))

(defun spec-int-in (start end)
  "Return a spec of the integers from START, inclusive, to END, exclusive."
  (let ((range `(lambda (%) (spec-int-in-range? ,start ,end %))))
    (spec--make
     :form (list 'spec-int-in start end)
     :conform (lambda (x _settings) (if (spec-int-in-range? start end x) x :spec/invalid))
     :unform #'identity
     :explain (lambda (x _settings path via in)
                (cond ((not (integerp x)) (list (spec--problem path 'integerp x via in)))
                      ((not (spec-int-in-range? start end x)) (list (spec--problem path range x via in)))))
     :gen (lambda (&rest _) (test-check-gen-large-integer* (list :min start :max (1- end)))))))

(defun spec--tuple (specs)
  "Return the spec of `spec-tuple' for the list SPECS."
  (let ((n (length specs)))
    (spec--make
     :form (cons 'spec-tuple (mapcar #'spec--sub-form specs))
     :conform (lambda (x settings)
                (if (not (and (vectorp x) (= n (length x))))
                    :spec/invalid
                  (let ((items (cl-mapcar (lambda (s e) (spec--conform* s e settings)) specs x)))
                    (if (memq :spec/invalid items) :spec/invalid (vconcat items)))))
     :unform (lambda (y) (vconcat (cl-mapcar #'spec--unform* specs y)))
     :explain (lambda (x settings path via in)
                (cond ((not (vectorp x)) (list (spec--problem path 'vectorp x via in)))
                      ((/= n (length x)) (list (spec--problem path `(= (length %) ,n) x via in)))
                      (t (seq-mapcat (lambda (i)
                                       (spec--explain* (nth i specs) (aref x i) settings
                                                       (spec--conj path i) via (spec--conj in i)))
                                     (number-sequence 0 (1- n))))))
     :gen (lambda (overrides path rmap via)
            (let ((gens (seq-map-indexed (lambda (s i) (spec--gensub s overrides (spec--conj path i) rmap via))
                                         specs)))
              (unless (memq nil gens) (apply #'test-check-gen-tuple gens)))))))

(defmacro spec-tuple (&rest preds)
  "Return a spec of vectors whose elements satisfy PREDS, one spec each."
  (unless preds (error "No specs given to spec-tuple"))
  `(spec--tuple (list ,@(mapcar #'spec--sub-expand preds))))

;;;; coll-of, map-of

(defconst spec--distinct-form `(lambda (%) (= (length %) (length (seq-uniq %))))
  "Form of the predicate of collections without repeated elements.")

(defun spec--count-check (opts count-fn)
  "Return (FORM . TEST) for the count options in OPTS, nil without them.
COUNT-FN names the function that counts the collection; TEST takes the count."
  (let ((count (plist-get opts :count))
        (low (plist-get opts :min-count))
        (high (plist-get opts :max-count)))
    (cond (count (cons `(= ,count (,count-fn %)) (lambda (n) (= n count))))
          ((or low high)
           (cons `(<= ,(or low 0) (,count-fn %) ,(or high 'most-positive-fixnum))
                 (lambda (n) (<= (or low 0) n (or high most-positive-fixnum))))))))

(defun spec--count-range (opts)
  "Return (MIN . MAX), the generated counts for the options OPTS."
  (let* ((count (plist-get opts :count))
         (low (or count (plist-get opts :min-count) 0)))
    (cons low (or count (plist-get opts :max-count)
                  (max (or (plist-get opts :gen-max) 20) (* 2 low))))))

(defun spec--coll-check (x opts count-check kind)
  "Return the form of the first collection check X fails, or nil.
OPTS holds :distinct; COUNT-CHECK and KIND are (FORM . TEST) or nil."
  (cond ((not (spec--sequential-p x)) spec--sequential-form)
        ((and kind (not (funcall (cdr kind) x))) (car kind))
        ((and count-check (not (funcall (cdr count-check) (length x)))) (car count-check))
        ((and (plist-get opts :distinct) (/= (length x) (length (seq-uniq x))))
         spec--distinct-form)))

(defun spec--coll-into (x opts items)
  "Return the list ITEMS as a collection of the kind of X, or of :into in OPTS."
  (let ((into (if (plist-member opts :into) (plist-get opts :into) x)))
    (if (vectorp into) (vconcat items) items)))

(defun spec--coll-gen (pred opts overrides path rmap via)
  "Return the generator of `spec-coll-of' for PRED and the plist OPTS.
OVERRIDES, PATH, RMAP and VIA are as in `spec--gensub'."
  (if-let* ((custom (plist-get opts :gen)))
      (funcall custom)
    (pcase-let* ((`(,low . ,high) (spec--count-range opts))
                 (into (cond ((plist-member opts :into) (plist-get opts :into))
                             ((memq (car (plist-get opts :kind)) '(listp proper-list-p consp)) nil)
                             (t [])))
                 (build (if (vectorp into) #'vconcat (lambda (v) (append v nil))))
                 (element (spec--gensub pred overrides path rmap via)))
      (cond ((null element) (and (zerop low) (test-check-gen-return (funcall build []))))
            ((plist-get opts :distinct)
             (test-check-gen-fmap build (test-check-gen-vector-distinct
                                         element (list :min-elements low :max-elements high))))
            (t (test-check-gen-fmap build (test-check-gen-vector element low high)))))))

(defun spec--coll-of (pred opts)
  "Return the spec of `spec-coll-of' for PRED, a spec, and the plist OPTS."
  (let ((kind (plist-get opts :kind))
        (count-check (spec--count-check opts 'length)))
    (spec--make
     :form `(spec-coll-of ,(spec--sub-form pred) ,@(spec--opts-form opts))
     :conform (lambda (x settings)
                (if (spec--coll-check x opts count-check kind)
                    :spec/invalid
                  (let ((items (mapcar (lambda (e) (spec--conform* pred e settings)) x)))
                    (if (memq :spec/invalid items) :spec/invalid (spec--coll-into x opts items)))))
     :unform (lambda (y) (spec--coll-into y nil (mapcar (lambda (e) (spec--unform* pred e)) y)))
     :explain (lambda (x settings path via in)
                (if-let* ((failed (spec--coll-check x opts count-check kind)))
                    (list (spec--problem path failed x via in))
                  (seq-mapcat (lambda (e-i)
                                (spec--explain* pred (car e-i) settings path via (spec--conj in (cdr e-i))))
                              (seq-map-indexed #'cons x))))
     :gen (lambda (overrides path rmap via) (spec--coll-gen pred opts overrides path rmap via)))))

(defmacro spec-coll-of (pred &rest opts)
  "Return a spec of lists or vectors whose elements all satisfy PRED.
OPTS: :kind, a predicate of the collection; :count, :min-count, :max-count;
:distinct; :into, [] or nil; :gen-max (20); :gen, a function of no
arguments that returns a generator.  nil is the empty list."
  `(spec--coll-of ,(spec--sub-expand pred) ,(spec--opts-expand opts)))

(defun spec--map-check (x count-check kind)
  "Return the form of the first map check X fails, or nil.
COUNT-CHECK and KIND are (FORM . TEST) or nil."
  (cond ((not (spec-map? x)) 'spec-map?)
        ((and kind (not (funcall (cdr kind) x))) (car kind))
        ((and count-check (not (funcall (cdr count-check) (map-length x)))) (car count-check))))

(defun spec--map-of (kpred vpred opts)
  "Return the spec of `spec-map-of' for KPRED, VPRED and the plist OPTS."
  (let ((kind (plist-get opts :kind))
        (count-check (spec--count-check opts 'map-length))
        (conform-keys (plist-get opts :conform-keys)))
    (spec--make
     :form `(spec-map-of ,(spec--sub-form kpred) ,(spec--sub-form vpred) ,@(spec--opts-form opts))
     :conform (lambda (x settings)
                (if (spec--map-check x count-check kind)
                    :spec/invalid
                  (let ((pairs (mapcar (lambda (p)
                                         (let ((k (spec--conform* kpred (car p) settings))
                                               (v (spec--conform* vpred (cdr p) settings)))
                                           (if (or (eq k :spec/invalid) (eq v :spec/invalid))
                                               :spec/invalid
                                             (cons (if conform-keys k (car p)) v))))
                                       (map-pairs x))))
                    (if (memq :spec/invalid pairs) :spec/invalid (spec--map-rebuild x pairs)))))
     :unform (lambda (y)
               (spec--map-rebuild y (mapcar (lambda (p)
                                              (cons (if conform-keys (spec--unform* kpred (car p)) (car p))
                                                    (spec--unform* vpred (cdr p))))
                                            (map-pairs y))))
     :explain (lambda (x settings path via in)
                (if-let* ((failed (spec--map-check x count-check kind)))
                    (list (spec--problem path failed x via in))
                  (seq-mapcat (lambda (p)
                                (append (spec--explain* kpred (car p) settings (spec--conj path 0)
                                                        via (vconcat in (vector (car p) 0)))
                                        (spec--explain* vpred (cdr p) settings (spec--conj path 1)
                                                        via (vconcat in (vector (car p) 1)))))
                              (map-pairs x))))
     :gen (lambda (overrides path rmap via)
            (if-let* ((custom (plist-get opts :gen)))
                (funcall custom)
              (pcase-let ((`(,low . ,high) (spec--count-range opts))
                          (kgen (spec--gensub kpred overrides (spec--conj path 0) rmap via))
                          (vgen (spec--gensub vpred overrides (spec--conj path 1) rmap via)))
                (if (and kgen vgen)
                    (test-check-gen-map kgen vgen (list :min-elements low :max-elements high))
                  (and (zerop low) (test-check-gen-return (make-hash-table :test #'equal))))))))))

(defmacro spec-map-of (kpred vpred &rest opts)
  "Return a spec of maps whose keys satisfy KPRED and values satisfy VPRED.
OPTS: :conform-keys, :count, :min-count, :max-count, :kind, :gen-max (20)
and :gen, as in `spec-coll-of'.  It generates `equal' hash tables."
  `(spec--map-of ,(spec--sub-expand kpred) ,(spec--sub-expand vpred) ,(spec--opts-expand opts)))

(provide 'spec-ops)
;;; spec-ops.el ends here
