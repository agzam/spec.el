;;; spec-gen-tests.el --- Tests for spec generators, with-gen and exercise -*- lexical-binding: t; -*-

;;; Commentary:

;; Written with the shorthands a user file would have.  Assertions about
;; particular random values draw from fixed seeds.

;;; Code:

(require 'ert)
(require 'spec)
(require 'test-check-ert)

(s/def :gt/i integerp)
(s/def :gt/s stringp)
(s/def :gt/big-even (s/and integerp cl-evenp (lambda (n) (< 1000 n))))
(s/def :gt/never (s/and integerp (lambda (%) (= % 12345))))
(s/def :gt/user (s/schema [:gt/i :gt/s]))
(s/def :gt/addr (s/schema [:gt/s :gt/i]))
(s/def :gt/person (s/schema [:gt/i :gt/addr]))
(s/def :gt/tree (s/or :leaf integerp :node (s/coll-of :gt/tree :kind vectorp :gen-max 2)))

(defun spec-gen-tests--values (spec n &optional overrides)
  "Return N values of SPEC's generator at sizes 0 to N-1, seeds 1 to N."
  (let ((generator (s/gen spec overrides)))
    (mapcar (lambda (i) (gen/generate generator i (1+ i))) (number-sequence 0 (1- n)))))

(ert-deftest spec-gen-needs-test-check ()
  (let ((require (symbol-function 'require)))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest args)
                 (unless (eq feature 'test-check) (apply require feature args)))))
      (should (equal '(error "Spec generators need test-check: https://github.com/agzam/test-check.el")
                     (should-error (s/gen :gt/i)))))))

(ert-deftest spec-gen-values-are-valid ()
  (dolist (spec (list :gt/i :gt/big-even :gt/user :gt/person :gt/tree
                      (s/spec '(:a :b)) (s/and- (s/cat :a integerp :b integerp) (lambda (%) (/= (seq-first %) (seq-elt % 1))))
                      (s/or :i integerp :s stringp) (s/nilable stringp) (s/int-in 0 3)
                      (s/tuple integerp stringp) (s/coll-of integerp :min-count 2 :max-count 3)
                      (s/coll-of (s/int-in 0 5) :distinct t :count 3) (s/map-of keywordp integerp)
                      (s/keys :req [:gt/i (or :gt/s (and :gt/big-even :gt/i))] :opt-un [:gt/s])
                      (s/select :gt/person [:gt/i (:gt/addr [*])]) (s/schema (:id natnump))
                      (s/cat :a integerp :b (s/? stringp) :c (s/* keywordp) :d (s/+ booleanp))
                      (s/alt :i integerp :s stringp) (s/cat :a integerp :n (s/nest (s/* integerp)))))
    (dolist (x (gen/sample (s/gen spec) 30))
      (should (s/valid? spec x)))))

(ert-deftest spec-gen-shapes ()
  (should (seq-every-p #'vectorp (spec-gen-tests--values (s/coll-of integerp) 20)))
  (should (seq-every-p #'listp (spec-gen-tests--values (s/coll-of integerp :kind listp) 20)))
  (should (seq-every-p #'listp (spec-gen-tests--values (s/coll-of integerp :into ()) 20)))
  (should (seq-every-p (lambda (v) (<= 2 (length v) 3))
                       (spec-gen-tests--values (s/coll-of integerp :min-count 2 :max-count 3) 30)))
  (should (seq-every-p (lambda (v) (<= (length v) 20)) (spec-gen-tests--values (s/coll-of integerp) 50)))
  (should (seq-every-p (lambda (v) (<= (length v) 3)) (spec-gen-tests--values (s/coll-of integerp :gen-max 3) 50)))
  (should (seq-every-p (lambda (m) (and (hash-table-p m) (<= (hash-table-count m) 20)))
                       (spec-gen-tests--values (s/map-of keywordp integerp) 30)))
  (should (seq-every-p (lambda (m) (plist-member m :gt/i))
                       (spec-gen-tests--values (s/keys :req [:gt/i] :opt [:gt/s]) 30)))
  (should (seq-some (lambda (m) (plist-member m :gt/s))
                    (spec-gen-tests--values (s/keys :req [:gt/i] :opt [:gt/s]) 30)))
  (should (seq-some (lambda (m) (plist-member m :s))
                    (spec-gen-tests--values (s/keys :opt-un [:gt/s]) 30)))
  (let ((seqs (spec-gen-tests--values (s/cat :a integerp :b stringp) 30)))
    (should (seq-some #'vectorp seqs))
    (should (seq-some #'listp seqs)))
  (let ((values (spec-gen-tests--values (s/nilable integerp) 40)))
    (should (memq nil values))
    (should (seq-some #'integerp values)))
  (should (seq-every-p (lambda (n) (<= 0 n 2)) (spec-gen-tests--values (s/int-in 0 3) 30)))
  (should (seq-every-p (lambda (x) (memq x '(:a :b))) (spec-gen-tests--values (s/spec '(:a :b)) 20)))
  (should (seq-every-p #'functionp (spec-gen-tests--values (s/fspec :args (s/cat :x integerp) :ret integerp) 3))))

(ert-deftest spec-gen-functions-check-arguments ()
  (let ((f (gen/generate (s/gen (s/fspec :args (s/cat :x integerp) :ret integerp)) 10 1)))
    (should (integerp (funcall f 1)))
    (should (equal '(spec-assertion-failed
                     (:spec/problems ((:path [:x] :pred integerp :val "x" :via [] :in [0]))
                                     :spec/value ("x") :spec/failure :assertion-failed))
                   (should-error (funcall f "x") :type 'spec-assertion-failed)))))

(ert-deftest spec-with-gen ()
  (let ((spec (s/with-gen integerp (lambda () (gen/return 7)))))
    (should (eq 'integerp (s/form spec)))
    (should (equal '(7 7 7) (gen/sample (s/gen spec) 3)))
    (should-not (s/valid? spec "x")))
  (s/def :gt/seven (s/with-gen :gt/i (lambda () (gen/return 7))))
  (should (eq 'integerp (s/form :gt/seven)))
  (should (equal '(7 7) (gen/sample (s/gen :gt/seven) 2)))
  (should (equal '(5 5) (gen/sample (s/gen (s/with-gen (s/spec (lambda (%) (< 1 %))) (lambda () (gen/return 5)))) 2)))
  (should (equal '((:gt/i 99) (:gt/i 99))
                 (gen/sample (s/gen (s/keys :req [:gt/i] :gen (lambda () (gen/return '(:gt/i 99))))) 2)))
  (should (equal '([4] [4]) (gen/sample (s/gen (s/coll-of integerp :gen (lambda () (gen/return [4])))) 2)))
  ;; A regex with its own generator still splices into the cat.
  (should (equal '((1 2) (1 2))
                 (mapcar (lambda (v) (append v nil))
                         (gen/sample (s/gen (s/cat :a integerp
                                                   :rest (s/with-gen (s/* integerp) (lambda () (gen/return '(2)))))
                                            (list [:a] (lambda () (gen/return 1))))
                                     2))))
  (should (string-match-p "\\`Couldn't satisfy such-that predicate after 100 tries\\."
                          (cadr (should-error (gen/sample (s/gen (s/with-gen integerp (lambda () (gen/return "x")))) 1))))))

(ert-deftest spec-gen-overrides ()
  (should (equal '((:gt/i 0) (:gt/i 0))
                 (gen/sample (s/gen (s/keys :req [:gt/i]) (list :gt/i (lambda () (gen/return 0)))) 2)))
  (should (seq-every-p (lambda (v) (equal "B" (seq-elt v 1)))
                       (gen/sample (s/gen (s/cat :a integerp :b stringp) (list [:b] (lambda () (gen/return "B")))) 5)))
  (should (seq-every-p (lambda (x) (member x '(1 "S")))
                       (gen/sample (s/gen (s/or :i integerp :s stringp)
                                          `(([:s] . ,(lambda () (gen/return "S")))
                                            ([:i] . ,(lambda () (gen/return 1)))))
                                   10)))
  (let ((overrides (make-hash-table :test #'equal)))
    (puthash :gt/i (lambda () (gen/return 3)) overrides)
    (should (equal '(3 3) (gen/sample (s/gen :gt/i overrides) 2)))))

(ert-deftest spec-exercise ()
  (let ((pairs (s/exercise (s/or :i integerp :s stringp) 5)))
    (should (= 5 (length pairs)))
    (should (seq-every-p (lambda (p) (and (vectorp p) (equal (s/conform (s/or :i integerp :s stringp) (aref p 0))
                                                              (aref p 1))))
                         pairs)))
  (should (= 10 (length (s/exercise :gt/i))))
  (should (equal '([(:gt/i 5) (:gt/i 5)] [(:gt/i 5) (:gt/i 5)])
                 (s/exercise (s/keys :req [:gt/i]) 2 (list :gt/i (lambda () (gen/return 5)))))))

(ert-deftest spec-gen-errors ()
  (should (equal '(error "Unable to construct gen at: [] for: (< 1 %)")
                 (should-error (s/gen (s/spec (lambda (%) (< 1 %)))))))
  (should (equal '(error "Unable to construct gen at: [:b] for: (< 1 %)")
                 (should-error (s/gen (s/cat :a integerp :b (lambda (%) (< 1 %)))))))
  (should (equal '(error "Unable to construct gen at: [:b] for: (< 1 %)")
                 (should-error (s/gen (s/or :a integerp :b (lambda (%) (< 1 %)))))))
  (s/def :gt/f (lambda (_) t))
  (should (equal '(error "Unable to construct gen at: [:gt/f] for: :gt/f")
                 (should-error (s/gen (s/keys :req [:gt/f])))))
  (should (equal '(error "Unable to resolve spec: :gt/none") (should-error (s/gen (s/keys :req [:gt/none]))))))

(ert-deftest spec-such-that-error-names-the-spec ()
  (let ((rx "\\`Couldn't satisfy such-that predicate after 100 tries\\.  %s: (= %% 12345) rejected [0-9]+ of 100 samples; spec-int-in bounds integers, spec-with-gen gives a spec its own generator\\'"))
    (should (string-match-p (format rx ":gt/never")
                            (cadr (should-error (gen/sample (s/gen :gt/never) 2)))))
    (should (string-match-p (format rx (regexp-quote "(and integerp (= % 12345))"))
                            (cadr (should-error (gen/sample (s/gen (s/and integerp (lambda (%) (= % 12345)))) 2)))))
    (should (string-match-p (format rx ":gt/never")
                            (cadr (should-error (gen/sample (s/gen (s/keys :req [:gt/never])) 2)))))))

(ert-deftest spec-gen-recursion ()
  (let ((trees (spec-gen-tests--values :gt/tree 30)))
    (should (seq-every-p (lambda (x) (s/valid? :gt/tree x)) trees))
    (should (seq-some #'vectorp trees))))

(tc/defspec spec-gen-tests-big-even-property '(:num-tests 50 :seed 4)
  (prop/for-all [n (s/gen :gt/big-even)]
    (and (cl-evenp n) (< 1000 n))))

(provide 'spec-gen-tests)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; spec-gen-tests.el ends here
