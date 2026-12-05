;;; spec-core.el --- Spec objects, registry and dispatch for spec -*- lexical-binding: t; -*-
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

;; test-check is optional: generators load it on first use.
(declare-function test-check-gen-bind "test-check-gen")
(declare-function test-check-gen-choose "test-check-gen")
(declare-function test-check-gen-elements "test-check-gen")
(declare-function test-check-gen-large-integer* "test-check-gen")
(declare-function test-check-gen-list "test-check-gen")
(declare-function test-check-gen-map "test-check-gen")
(declare-function test-check-gen-not-empty "test-check-gen")
(declare-function test-check-gen-return "test-check-gen")
(declare-function test-check-gen-sample "test-check-gen")
(declare-function test-check-gen-such-that "test-check-gen")
(declare-function test-check-gen-vector "test-check-gen")
(defvar test-check-gen-any)
(defvar test-check-gen-boolean)
(defvar test-check-gen-char)
(defvar test-check-gen-double)
(defvar test-check-gen-keyword-ns)
(defvar test-check-gen-large-integer)
(defvar test-check-gen-simple-type)
(defvar test-check-gen-string-alphanumeric)
(defvar test-check-gen-symbol-ns)

(defgroup spec nil
  "Data specifications after Clojure's spec."
  :group 'lisp
  :prefix "spec-")

(defcustom spec-recursion-limit 4
  "How many times a generator may enter one spec name on a path.
Past it, branching specs drop the branches that enter it again, as
`*recursion-limit*' does in Clojure."
  :type 'natnum
  :group 'spec)

;;;; Spec objects and the registry

(cl-defstruct (spec--spec
               (:constructor spec--make)
               (:copier nil)
               (:predicate spec--spec-p))
  "A spec: its form and the functions that conform, explain and generate."
  (form nil :documentation "The spec as data.")
  (conform nil :documentation "Function of a value and settings to the conformed value.")
  (unform nil :documentation "Function of a conformed value to the original value.")
  (explain nil :documentation "Function of value, settings, path, via and in to problems.")
  (gen nil :documentation "Function of overrides, path, rmap and via to a generator.")
  (regex nil :documentation "The regex node of a regex op.")
  (schema nil :documentation "Plist describing the keys of a schema.")
  (parts nil :documentation "Plist of the :args, :ret and :fn specs of an fspec."))

(defvar spec--registry-table (make-hash-table :test #'eq)
  "Spec names mapped to spec objects or to other names.")

(defvar spec--doc-table (make-hash-table :test #'eq)
  "Spec names mapped to the docstrings given to `spec-def'.")

(eval-and-compile
  (defun spec--name-p (x)
    "Return non-nil if X can name a spec: a keyword or a symbol but nil and t."
    (and x (symbolp x) (not (eq x t)))))

(defun spec--resolve-name (name)
  "Return the spec object registered under NAME, following aliases."
  (named-let chase ((k name) (seen nil))
    (let ((v (gethash k spec--registry-table)))
      (cond ((spec--spec-p v) v)
            ((null v) (error "Unable to resolve spec: %S" name))
            ((memq v seen) (error "Spec aliases loop at %S" name))
            (t (chase v (cons k seen)))))))

(defun spec--specize (spec)
  "Return SPEC, a spec object or name, as a spec object."
  (if (spec--spec-p spec) spec (spec--resolve-name spec)))

(defun spec--sub-form (spec)
  "Return the form of SPEC, a spec object or name, inside other forms."
  (if (spec--spec-p spec) (spec--spec-form spec) spec))

(defun spec--api-spec (spec)
  "Return SPEC if it is a spec object or a registered name; signal otherwise."
  (cond ((spec--spec-p spec) spec)
        ((and (spec--name-p spec) (gethash spec spec--registry-table)) spec)
        ((spec--name-p spec) (error "Unable to resolve spec: %S" spec))
        (t (error "Not a spec object or a spec name: %S" spec))))

;;;; Conform, unform and explain

(defun spec--closed-p (name settings)
  "Return non-nil if SETTINGS closes the schema named NAME."
  (seq-contains-p (map-elt settings :closed) name #'eq))

(defun spec--named (name settings)
  "Return the spec registered under NAME, closed when SETTINGS closes NAME."
  (let ((spec (spec--resolve-name name)))
    (if-let* ((close (and (spec--closed-p name settings)
                          (plist-get (spec--spec-schema spec) :close))))
        (funcall close)
      spec)))

(defun spec--conform* (spec x settings)
  "Return X conformed by SPEC, a spec object or name, or :spec/invalid.
SETTINGS is the plist of `spec-valid?'."
  (if (spec--spec-p spec)
      (funcall (spec--spec-conform spec) x settings)
    (spec--conform* (spec--named spec settings) x settings)))

(defun spec--valid-p (spec x settings)
  "Return non-nil if X conforms to SPEC under SETTINGS."
  (not (eq :spec/invalid (spec--conform* spec x settings))))

(defun spec--unform* (spec y)
  "Return the value that SPEC, a spec object or name, conformed to Y."
  (funcall (spec--spec-unform (spec--specize spec)) y))

(defun spec--explain* (spec x settings path via in)
  "Return the problems of X against SPEC, a spec object or name, or nil.
PATH, VIA and IN are vectors: keys into SPEC, names entered, keys into X.
SETTINGS is the plist of `spec-valid?'."
  (if (spec--spec-p spec)
      (funcall (spec--spec-explain spec) x settings path via in)
    (spec--explain* (spec--named spec settings) x settings path (spec--conj via spec) in)))

(defun spec--conj (v x)
  "Return the vector V with X appended."
  (vconcat v (vector x)))

(defun spec--problem (path pred val via in &optional reason)
  "Return a problem plist of PATH, PRED, VAL, VIA, IN and REASON.
REASON, when given, replaces PRED in printed explanations."
  (append (list :path path)
          (and reason (list :reason reason))
          (list :pred pred :val val :via via :in in)))

;;;; Maps

(defun spec--plist-p (x)
  "Return non-nil if X is a proper list of even length with symbol keys."
  (and (proper-list-p x)
       (cl-evenp (length x))
       (seq-every-p (lambda (pair) (symbolp (car pair))) (seq-partition x 2))))

(defun spec--alist-p (x)
  "Return non-nil if X is a non-empty list of conses."
  (and (consp x) (proper-list-p x) (seq-every-p #'consp x)))

(defun spec-map? (x)
  "Return non-nil if X is a map: a hash table, an alist or a plist.
The keys of a plist are symbols.  nil is the empty map."
  (or (hash-table-p x) (spec--alist-p x) (spec--plist-p x)))

(defun spec--map-rebuild (m pairs)
  "Return PAIRS, a list of (KEY . VALUE), as a map of the kind of M."
  (cond ((hash-table-p m) (map-into pairs (list 'hash-table :test (hash-table-test m))))
        ((spec--alist-p m) pairs)
        (t (mapcan (lambda (pair) (list (car pair) (cdr pair))) pairs))))

;;;; Forms

(defun spec--abbrev (form)
  "Return FORM without spec- prefixes, with (lambda (%) BODY) as BODY."
  (pcase form
    ((pred keywordp) form)
    ((and (pred symbolp) (guard (string-prefix-p "spec-" (symbol-name form))))
     (intern (substring (symbol-name form) 5)))
    (`(lambda (%) ,body) (spec--abbrev body))
    (`(quote ,_) form)
    ((pred proper-list-p) (mapcar #'spec--abbrev form))
    ((pred vectorp) (vconcat (mapcar #'spec--abbrev form)))
    (_ form)))

(eval-and-compile
  (defun spec--normalize (form)
    "Return the spec form FORM with `function' or `quote' around a symbol removed."
    (pcase form
      (`(function ,f) f)
      (`(quote ,(and s (pred symbolp) (guard (not (keywordp s))))) s)
      (_ form)))

  (defun spec--sub-expand (form)
    "Return code that evaluates the spec form FORM to a spec object or name.
A lambda in FORM compiles where FORM appears and sees its locals."
    (let ((form (spec--normalize form)))
      (cond ((keywordp form) form)
            ((spec--name-p form) `(spec--pred-spec ',form #',form))
            ((eq (car-safe form) 'quote) `(spec--set-spec ',form ,form))
            ((eq (car-safe form) 'lambda) `(spec--pred-spec ',form ,form))
            ((consp form) `(spec--from-value ',form ,form))
            (t (error "Not a spec form: %S" form))))))

(eval-and-compile
  (defun spec--key-pred-pairs (args op)
    "Return ARGS, alternating keywords and spec forms, as (KEY . FORM) pairs.
OP names the macro in the error for malformed ARGS."
    (unless (cl-evenp (length args))
      (error "%s needs key and predicate pairs: %S" op args))
    (let ((pairs (mapcar (lambda (pair) (cons (car pair) (cadr pair)))
                         (seq-partition args 2))))
      (unless (seq-every-p (lambda (pair) (keywordp (car pair))) pairs)
        (error "%s needs keyword keys: %S" op args))
      pairs))

  (defun spec--fn-expand (form)
    "Return code for (FORM . FUNCTION), FORM a function symbol or a lambda."
    (let ((form (spec--normalize form)))
      `(cons ',form ,(if (symbolp form) `#',form form))))

  (defun spec--opts-expand (opts)
    "Return code for the option plist OPTS; :kind becomes (FORM . FUNCTION)."
    (unless (cl-evenp (length opts))
      (error "Options need key and value pairs: %S" opts))
    `(list ,@(mapcan (lambda (pair)
                       (list (car pair)
                             (if (eq (car pair) :kind) (spec--fn-expand (cadr pair)) (cadr pair))))
                     (seq-partition opts 2)))))

(defun spec--opts-form (opts)
  "Return the option plist OPTS as it appears in a form, without :gen."
  (mapcan (lambda (pair)
            (unless (eq (car pair) :gen)
              (list (car pair) (if (eq (car pair) :kind) (car (cadr pair)) (cadr pair)))))
          (seq-partition opts 2)))

(defconst spec--sequential-form `(lambda (%) (or (proper-list-p %) (vectorp %)))
  "Form of the predicate of lists and vectors.")

(defun spec--sequential-p (x)
  "Return non-nil if X is a proper list or a vector."
  (or (proper-list-p x) (vectorp x)))

(defun spec--pred-spec (form fn)
  "Return a spec of the values that FN accepts, with FORM as its form."
  (spec--make
   :form form
   :conform (lambda (x _settings) (if (funcall fn x) x :spec/invalid))
   :unform #'identity
   :explain (lambda (x _settings path via in)
              (unless (funcall fn x) (list (spec--problem path form x via in))))
   :gen (lambda (_overrides _path _rmap _via) (spec--pred-gen form))))

(defun spec--set-spec (form values)
  "Return a spec of the members of the list VALUES, with FORM as its form."
  (unless (proper-list-p values)
    (error "Spec %S needs a list of values, not %S" form values))
  (spec--make
   :form form
   :conform (lambda (x _settings) (if (member x values) x :spec/invalid))
   :unform #'identity
   :explain (lambda (x _settings path via in)
              (unless (member x values) (list (spec--problem path form x via in))))
   :gen (lambda (&rest _) (test-check-gen-elements values))))

(defun spec--from-value (form value)
  "Return a spec object or name for VALUE, the value of the spec form FORM."
  (cond ((spec--spec-p value) value)
        ((keywordp value) value)
        ((and value (symbolp value)) (spec--pred-spec value value))
        ((functionp value) (spec--pred-spec form value))
        ((consp value) (spec--set-spec form value))
        (t (error "Spec form %S evaluated to %S, which is not a spec" form value))))

(defmacro spec-spec (form)
  "Return the spec object for the spec form FORM.
FORM is a predicate, a quoted list of values, a lambda or a spec op.  A
regex op stays a regex: `spec-nest' nests one in another."
  `(spec--specize ,(spec--sub-expand form)))

(defun spec-resolve-spec (form)
  "Return the spec object for FORM, a spec form given as data.
Lambdas in FORM see no local variables, as in Clojure."
  (spec--specize (eval (spec--sub-expand form) t)))

;;;; Registry API

(defun spec-register (k spec)
  "Register SPEC, a spec object or name, under K, a keyword or symbol.
A nil SPEC removes K.  Return K."
  (unless (spec--name-p k)
    (error "Spec names are keywords or symbols, not %S" k))
  (cond ((null spec) (remhash k spec--registry-table) (remhash k spec--doc-table))
        ((or (spec--spec-p spec) (spec--name-p spec)) (puthash k spec spec--registry-table))
        (t (error "Not a spec object or a spec name: %S" spec)))
  k)

(defun spec--def (k doc spec)
  "Register SPEC under K with the docstring DOC; return K."
  (spec-register k spec)
  (if (and doc spec)
      (puthash k doc spec--doc-table)
    (remhash k spec--doc-table))
  k)

(defmacro spec-def (k &rest args)
  "Register a spec under K, a keyword or symbol, and return K.
ARGS is [DOCSTRING] FORM, FORM a spec form.  A nil FORM removes K."
  (declare (indent 1) (doc-string 2))
  (pcase-let ((`(,doc ,form)
               (pcase args
                 (`(,form) (list nil form))
                 (`(,(and doc (pred stringp)) ,form) (list doc form))
                 (_ (error "Expected (spec-def K [DOCSTRING] FORM)")))))
    `(spec--def ',k ,doc ,(and form (spec--sub-expand form)))))

(defun spec-get-spec (k)
  "Return the spec object registered under K, or nil."
  (and (spec--name-p k) (gethash k spec--registry-table) (spec--resolve-name k)))

(defun spec-registry ()
  "Return a copy of the registry, a hash table from names to specs."
  (copy-hash-table spec--registry-table))

(defun spec-spec? (x)
  "Return X if it is a spec object, else nil."
  (and (spec--spec-p x) x))

(defun spec-regex? (x)
  "Return X if it is a regex op, else nil."
  (and (spec--spec-p x) (spec--spec-regex x) x))

(defun spec-invalid? (ret)
  "Return non-nil if RET, a value of `spec-conform', means invalid."
  (eq ret :spec/invalid))

;;;; Validation API

(defun spec-valid? (spec x &optional settings)
  "Return t if X is valid for SPEC, a spec object or a registered name.
SETTINGS is a plist; its :closed lists the names of schemas to check closed."
  (and (spec--valid-p (spec--api-spec spec) x settings) t))

(defun spec-conform (spec x &optional settings)
  "Return X as SPEC destructures it, or :spec/invalid if X does not match.
SPEC is a spec object or a registered name; SETTINGS as in `spec-valid?'."
  (spec--conform* (spec--api-spec spec) x settings))

(defun spec-unform (spec y)
  "Return the value that SPEC conformed to Y, with the destructuring undone."
  (spec--unform* (spec--api-spec spec) y))

(defun spec-explain-data (spec x &optional settings)
  "Return nil if X is valid for SPEC, else a plist that explains why not.
:spec/problems holds plists of :path, :pred, :val, :via and :in; then come
:spec/spec and :spec/value.  SETTINGS as in `spec-valid?'."
  (let* ((s (spec--api-spec spec))
         (problems (spec--explain* s x settings [] [] [])))
    (and problems (list :spec/problems problems :spec/spec s :spec/value x))))

(defun spec--print-str (x)
  "Return X printed readably, newlines escaped."
  (let ((print-escape-newlines t)
        (print-length nil)
        (print-level nil))
    (prin1-to-string x)))

(defun spec--problem-line (problem)
  "Return the line of an explanation that describes PROBLEM."
  (let ((in (plist-get problem :in))
        (path (plist-get problem :path))
        (via (plist-get problem :via)))
    (concat (spec--print-str (plist-get problem :val))
            " - failed: "
            (or (plist-get problem :reason)
                (spec--print-str (spec--abbrev (plist-get problem :pred))))
            (if (seq-empty-p in) "" (concat " in: " (spec--print-str in)))
            (if (seq-empty-p path) "" (concat " at: " (spec--print-str path)))
            (if (seq-empty-p via) "" (concat " spec: " (spec--print-str (seq-elt via (1- (length via))))))
            "\n")))

(defun spec-explain-printer (data)
  "Print DATA, a value of `spec-explain-data', to `standard-output'.
nil prints Success!.  Problems deepest in the value come first."
  (if (null data)
      (princ "Success!\n")
    (mapc (lambda (p) (princ (spec--problem-line p)))
          (thread-last (plist-get data :spec/problems)
                       (seq-sort-by (lambda (p) (length (plist-get p :in))) #'>)
                       (seq-sort-by (lambda (p) (length (plist-get p :path))) #'>))))
  nil)

(defun spec-explain-str (spec x &optional settings)
  "Return why X is not valid for SPEC as a string, Success! if it is.
SETTINGS as in `spec-valid?'."
  (with-output-to-string (spec-explain-printer (spec-explain-data spec x settings))))

(defun spec-explain (spec x &optional settings)
  "Print why X is not valid for SPEC to `standard-output'.
SETTINGS as in `spec-valid?'."
  (spec-explain-printer (spec-explain-data spec x settings)))

(defun spec-form (spec)
  "Return SPEC, a spec object or a registered name, as data."
  (spec--spec-form (spec--specize (spec--api-spec spec))))

;;;; Assertions

(define-error 'spec-assertion-failed "Spec assertion failed")

(defvar spec--check-asserts nil
  "Non-nil means `spec-assert' checks its value.")

(defun spec-check-asserts (flag)
  "Make `spec-assert' check values when FLAG is non-nil; return FLAG."
  (setq spec--check-asserts (and flag t)))

(defun spec-check-asserts? ()
  "Return non-nil when `spec-assert' is on."
  spec--check-asserts)

(defun spec--failure-data (spec x failure)
  "Return the explain plist of X against SPEC, without the spec, plus FAILURE."
  (let ((data (spec-explain-data spec x)))
    (list :spec/problems (plist-get data :spec/problems)
          :spec/value x
          :spec/failure failure)))

(defun spec--assert (spec x)
  "Return X; when assertions are on, signal unless X is valid for SPEC."
  (if (or (not spec--check-asserts) (spec-valid? spec x))
      x
    (signal 'spec-assertion-failed (list (spec--failure-data spec x :assertion-failed)))))

(defmacro spec-assert (spec x)
  "Return X if it is valid for SPEC or assertions are off; signal otherwise.
SPEC evaluates to a spec object or name.  `spec-check-asserts' turns the
check on; the error data is a plist of :spec/problems and :spec/value."
  `(spec--assert ,spec ,x))

;;;; Generators

(defun spec--require-test-check ()
  "Load test-check, or signal an error with the place to get it."
  (unless (require 'test-check nil t)
    (error "Spec generators need test-check: https://github.com/agzam/test-check.el")))

(defun spec--one-of (generators)
  "Return a generator that picks one of GENERATORS, a non-empty list."
  (test-check-gen-bind (test-check-gen-choose 0 (1- (length generators)))
                       (lambda (i) (nth i generators))))

(defun spec--pred-gen (form)
  "Return the generator for the predicate FORM names, or nil if none."
  (pcase form
    ('always (spec--one-of (list (test-check-gen-return nil) test-check-gen-any)))
    ('integerp test-check-gen-large-integer)
    ('fixnump (test-check-gen-large-integer*
               (list :min most-negative-fixnum :max most-positive-fixnum)))
    ((or 'natnump 'wholenump) (test-check-gen-large-integer* (list :min 0)))
    ('numberp (spec--one-of (list test-check-gen-large-integer test-check-gen-double)))
    ('floatp test-check-gen-double)
    ('booleanp test-check-gen-boolean)
    ('stringp test-check-gen-string-alphanumeric)
    ('string-or-null-p (spec--one-of (list (test-check-gen-return nil)
                                           test-check-gen-string-alphanumeric)))
    ('keywordp test-check-gen-keyword-ns)
    ('symbolp test-check-gen-symbol-ns)
    ('characterp test-check-gen-char)
    ('null (test-check-gen-return nil))
    ('zerop (test-check-gen-return 0))
    ('atom test-check-gen-simple-type)
    ('vectorp (test-check-gen-vector test-check-gen-simple-type))
    ((or 'listp 'proper-list-p) (test-check-gen-list test-check-gen-simple-type))
    ('consp (test-check-gen-not-empty (test-check-gen-list test-check-gen-simple-type)))
    ((or 'hash-table-p 'spec-map?)
     (test-check-gen-map test-check-gen-simple-type test-check-gen-simple-type))
    ('sequencep (spec--one-of (list (test-check-gen-list test-check-gen-simple-type)
                                    (test-check-gen-vector test-check-gen-simple-type)
                                    test-check-gen-string-alphanumeric)))))

(defun spec--override (overrides key)
  "Return the function in OVERRIDES for KEY, a spec name or a path vector."
  (cond ((null overrides) nil)
        ((hash-table-p overrides) (gethash key overrides))
        ((spec--alist-p overrides) (alist-get key overrides nil nil #'equal))
        (t (plist-get overrides key #'equal))))

(defun spec--such-that-message (spec name generator max-tries)
  "Return the error for SPEC rejecting MAX-TRIES values of GENERATOR.
It names the spec, NAME or its form, and the predicate that rejects most
of 100 fresh samples."
  (let* ((preds (seq-keep (lambda (x)
                            (when-let* ((p (car (spec--explain* spec x nil [] [] []))))
                              (list (or (plist-get p :reason) (spec--abbrev (plist-get p :pred))))))
                          (test-check-gen-sample generator 100)))
         (top (car (seq-sort-by (lambda (group) (length (cdr group))) #'>
                                (seq-group-by #'car preds)))))
    (format "Couldn't satisfy such-that predicate after %d tries.  %s: %s; %s"
            max-tries
            (spec--print-str (or name (spec--abbrev (spec--spec-form spec))))
            (if top
                (format "%s rejected %d of 100 samples" (spec--print-str (car top)) (length (cdr top)))
              "no predicate rejected 100 fresh samples")
            "spec-int-in bounds integers, spec-with-gen gives a spec its own generator")))

(defun spec--such-that-valid (spec name generator)
  "Return GENERATOR filtered to the values valid for SPEC, retrying 100 times.
The error after 100 rejections names NAME, or SPEC's form."
  (test-check-gen-such-that
   (lambda (x) (spec--valid-p spec x nil))
   generator
   (list :max-tries 100
         :ex-fn (lambda (data)
                  (list 'error (spec--such-that-message
                                spec name generator (plist-get data :max-tries)))))))

(defun spec--gensub (spec overrides path rmap via)
  "Return the generator of SPEC, a spec object or name, at PATH.
Return nil when SPEC is a name entered more than `spec-recursion-limit'
times, as RMAP counts.  OVERRIDES is as in `spec-gen'; VIA lists names."
  (let* ((name (and (spec--name-p spec) spec))
         (depth (if name (alist-get name rmap 0) 0)))
    (unless (< spec-recursion-limit depth)
      (let* ((object (spec--specize spec))
             (rmap (if name (cons (cons name (1+ depth)) rmap) rmap))
             (via (if name (spec--conj via name) via))
             (override (or (and name (spec--override overrides name))
                           (spec--override overrides path)))
             (generator (if override
                            (funcall override)
                          (and-let* ((gen (spec--spec-gen object)))
                            (funcall gen overrides path rmap via)))))
        (unless generator
          (error "Unable to construct gen at: %s for: %s"
                 (spec--print-str path)
                 (spec--print-str (or name (spec--abbrev (spec--spec-form object))))))
        (spec--such-that-valid object name generator)))))

(defun spec-gen (spec &optional overrides)
  "Return a test-check generator of values valid for SPEC, a spec or a name.
OVERRIDES maps spec names or paths, vectors of keys, to functions of no
arguments that return generators; it is a plist, an alist or a hash table."
  (spec--require-test-check)
  (spec--gensub (spec--api-spec spec) overrides [] nil []))

(defun spec-exercise (spec &optional n overrides)
  "Return N (10) vectors [VALUE CONFORMED] of values generated for SPEC.
OVERRIDES is as in `spec-gen'."
  (let ((generator (spec-gen spec overrides)))
    (mapcar (lambda (x) (vector x (spec-conform spec x)))
            (test-check-gen-sample generator (or n 10)))))

(defun spec--with-gen (spec gen-fn)
  "Return a copy of SPEC, a spec object or name, generating with GEN-FN."
  (let ((s (spec--specize spec)))
    (spec--make :form (spec--spec-form s)
                :conform (spec--spec-conform s)
                :unform (spec--spec-unform s)
                :explain (spec--spec-explain s)
                :gen (lambda (&rest _) (funcall gen-fn))
                :regex (spec--spec-regex s)
                :schema (spec--spec-schema s)
                :parts (spec--spec-parts s))))

(defmacro spec-with-gen (spec gen-fn)
  "Return the spec form SPEC with the generator from GEN-FN.
GEN-FN is a function of no arguments that returns a test-check generator."
  `(spec--with-gen ,(spec--sub-expand spec) ,gen-fn))

(provide 'spec-core)
;;; spec-core.el ends here
