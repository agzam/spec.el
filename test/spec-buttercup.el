;;; spec-buttercup.el --- buttercup specs for :to-conform-to and spec-test-checking -*- lexical-binding: t; -*-

;;; Commentary:

;; `make test' runs these under buttercup after the ERT suite; the name
;; keeps them out of the ERT run.

;;; Code:

(require 'buttercup)
(require 'spec-test)

(s/def :spec-buttercup/big-even (s/and integerp cl-evenp (lambda (n) (< 1000 n))))
(s/def :spec-buttercup/user (s/schema (:id integerp)))

(defun spec-buttercup--half (n)
  "Return half of N, rounded toward zero."
  (/ n 2))

(defun spec-buttercup--bad (n)
  "Return N, or a string when N exceeds 10."
  (if (< 10 n) "big" n))

(s/fdef spec-buttercup--half :args (s/cat :n natnump) :ret natnump)
(s/fdef spec-buttercup--bad :args (s/cat :n integerp) :ret integerp)

(defmacro spec-buttercup--message (&rest body)
  "Return the message of the `buttercup-failed' that BODY signals, or nil."
  `(condition-case err
       (progn ,@body nil)
     (buttercup-failed (cdr err))))

(describe ":to-conform-to"
  (it "passes for a valid value and, negated, for an invalid one"
    (expect 1002 :to-conform-to :spec-buttercup/big-even)
    (expect 1001 :not :to-conform-to :spec-buttercup/big-even))

  (it "fails with the explanation"
    (expect (spec-buttercup--message (expect 1001 :to-conform-to :spec-buttercup/big-even))
            :to-equal
            "Expected 1001 to conform to :spec-buttercup/big-even:
1001 - failed: cl-evenp spec: :spec-buttercup/big-even"))

  (it "takes spec objects and settings"
    (expect [1 2] :to-conform-to (s/coll-of integerp))
    (expect '(:id 1 :extra t) :to-conform-to :spec-buttercup/user)
    (expect '(:id 1 :extra t) :not :to-conform-to :spec-buttercup/user
            '(:closed (:spec-buttercup/user)))))

(describe "stest/checking"
  (it "returns the results of a passing check"
    (expect (mapcar (lambda (r) (plist-get r :sym))
                    (stest/checking 'spec-buttercup--half
                                    '(:spec-test-check/opts (:num-tests 20 :seed 1))))
            :to-equal '(spec-buttercup--half)))

  (it "fails with the smallest arguments and the problems"
    (expect (spec-buttercup--message
             (stest/checking 'spec-buttercup--bad '(:spec-test-check/opts (:num-tests 100 :seed 1))))
            :to-match
            "\\`spec-buttercup--bad failed its spec after [0-9]+ tests, seed 1
smallest arguments: (11)
\"big\" - failed: integerp at: \\[:ret\\]\\'"))

  (it "fails for a function without an fdef"
    (expect (spec-buttercup--message (stest/checking 'identity))
            :to-equal "No fdef for identity")))

(provide 'spec-buttercup)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-"))
;; End:
;;; spec-buttercup.el ends here
