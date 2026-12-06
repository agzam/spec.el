;;; spec-fn-tests.el --- Tests for fspec, fdef, spec-test and help -*- lexical-binding: t; -*-

;;; Commentary:

;; Written with the shorthands a user file would have.  Expected values
;; mirror spec2 (clojure/spec-alpha2 efbeb200) under the Elisp type mapping.

;;; Code:

(require 'ert)
(require 'help-fns)
(require 'spec-test)
(require 'test-check-ert)

(defun spec-fn-tests--problems (spec x)
  "Return the :spec/problems of X against SPEC."
  (plist-get (s/explain-data spec x) :spec/problems))

(defun spec-fn-tests--half (n)
  "Return half of N, rounded toward zero."
  (/ n 2))

(defun spec-fn-tests--bad (n)
  "Return N, or a string when N exceeds 10."
  (if (< 10 n) "big" n))

(defun spec-fn-tests--boom (n)
  "Return N; signal for N above 5."
  (if (< 5 n) (error "Boom %d" n) n))

(defun spec-fn-tests--inc (x)
  "Return X plus one."
  (1+ x))

(defun spec-fn-tests--two (a b)
  "Return A plus B."
  (+ a b))

(s/def :ft/n natnump)

(s/fdef spec-fn-tests--half
  :args (s/cat :n :ft/n)
  :ret integerp
  :fn (lambda (%) (<= (* 2 (plist-get % :ret)) (plist-get (plist-get % :args) :n))))
(s/fdef spec-fn-tests--bad :args (s/cat :n integerp) :ret integerp)
(s/fdef spec-fn-tests--boom :args (s/cat :n integerp) :ret integerp)
(s/fdef spec-fn-tests--inc
  :args (s/cat :x integerp) :ret integerp :fn (lambda (%) (< (plist-get % :ret) 0)))
(s/fdef spec-fn-tests--two :args (s/cat :a integerp :b integerp) :ret stringp)

(defun spec-fn-tests--opts (n &optional seed)
  "Return check options for N trials from SEED (1)."
  (list :spec-test-check/opts (list :num-tests n :seed (or seed 1))))

;;;; fspec and fdef

(ert-deftest spec-fdef-registers ()
  (should (eq 'spec-fn-tests--tmp (s/fdef spec-fn-tests--tmp :args (s/cat :x integerp))))
  (should (equal '(spec-fspec :args (spec-cat :x integerp)) (s/form 'spec-fn-tests--tmp)))
  (should (equal '(fspec :args (cat :x integerp) :ret integerp :fn (< (plist-get % :ret) 0))
                 (s/describe 'spec-fn-tests--inc)))
  (should (equal '(spec-fspec :args (spec-cat :x integerp) :ret integerp)
                 (s/form (s/fspec :ret integerp :args (s/cat :x integerp) :gen (lambda () nil))))))

(ert-deftest spec-fspec-static ()
  (let ((spec (s/fspec :args (s/cat :x integerp) :ret integerp)))
    (should (s/valid? spec #'1+))
    (should (eq #'1+ (s/conform spec #'1+)))
    (should (eq #'1+ (s/unform spec #'1+)))
    (should (equal '((:path [] :pred functionp :val 5 :via [] :in [])) (spec-fn-tests--problems spec 5)))
    (should (equal "5 - failed: functionp\n" (s/explain-str spec 5)))
    (should (equal '((:path [] :reason "Wrong number of arguments: (2 . 2), :args takes 1" :pred func-arity
                            :val spec-fn-tests--two :via [] :in []))
                   (spec-fn-tests--problems spec 'spec-fn-tests--two))))
  ;; With no generated calls a wrong :ret goes unnoticed, as with *fspec-iterations* 0.
  (should (s/valid? (s/fspec :args (s/cat :x integerp) :ret stringp) #'1+))
  (should (s/valid? (s/fspec :args (s/cat :a integerp :b (s/? integerp))) (lambda (a &optional b) (list a b))))
  (should (equal "Wrong number of arguments: (1 . 2), :args takes 0 or more"
                 (plist-get (car (spec-fn-tests--problems (s/fspec :args (s/* integerp)) (lambda (a &optional b) (list a b))))
                            :reason)))
  (should (s/valid? (s/fspec :args (s/* integerp)) (lambda (&rest xs) xs)))
  (should (equal '(error "Can't conform fspec without args spec: (fspec :ret integerp)")
                 (should-error (s/valid? (s/fspec :ret integerp) #'1+))))
  (s/def :ft/cb (s/fspec :args (s/cat :x integerp) :ret integerp))
  (should (s/valid? (s/keys :req [:ft/cb]) (list :ft/cb #'1+)))
  (should-not (s/valid? (s/keys :req [:ft/cb]) (list :ft/cb #'cons))))

(ert-deftest spec-fspec-generative ()
  (let ((spec-fspec-iterations 21))
    (should (s/valid? (s/fspec :args (s/cat :x integerp) :ret integerp) #'1+))
    (let ((problems (spec-fn-tests--problems (s/fspec :args (s/cat :x integerp) :ret stringp) #'1+)))
      (should (equal '(:path [:ret] :pred stringp) (seq-take (car problems) 4)))
      (should (integerp (plist-get (car problems) :val))))
    (should (equal '((:path [:fn] :pred (lambda (%) (< (plist-get % :ret) 0)) :val (:args (:x 0) :ret 1)
                            :via [] :in []))
                   (spec-fn-tests--problems
                    (s/fspec :args (s/cat :x integerp) :ret integerp :fn (lambda (%) (< (plist-get % :ret) 0)))
                    #'1+)))
    ;; 200 calls: 21 calls sometimes draw no argument above 5.
    (let ((spec-fspec-iterations 200))
      (should (equal '((:path [] :reason "Boom 6" :pred (apply fn) :val (6) :via [] :in []))
                     (spec-fn-tests--problems (s/fspec :args (s/cat :n integerp) :ret integerp)
                                              #'spec-fn-tests--boom))))))

;;;; check

(ert-deftest spec-test-check-passes ()
  (let ((result (car (stest/check 'spec-fn-tests--half (spec-fn-tests--opts 50)))))
    (should (eq 'spec-fn-tests--half (plist-get result :sym)))
    (should (s/spec? (plist-get result :spec)))
    (should-not (plist-member result :failure))
    (should (equal '(:num-tests 50 :pass? t :result t :seed 1)
                   (seq-take (plist-get result :spec-test-check/ret) 8)))))

(ert-deftest spec-test-check-shrinks-failures ()
  (let* ((result (car (stest/check 'spec-fn-tests--bad (spec-fn-tests--opts 100))))
         (ret (plist-get result :spec-test-check/ret)))
    (should-not (plist-get ret :pass?))
    (should (equal [(11)] (plist-get (plist-get ret :shrunk) :smallest)))
    (should (equal '(spec-test-check-failed
                     (:spec/problems ((:path [:ret] :pred integerp :val "big" :via [] :in []))
                                     :spec/value "big" :spec-test/args (11) :spec-test/val "big"
                                     :spec/failure :check-failed))
                   (plist-get result :failure))))
  (let ((result (car (stest/check 'spec-fn-tests--boom (spec-fn-tests--opts 100)))))
    (should (equal '(error "Boom 6") (plist-get result :failure)))
    (should (equal [(6)] (plist-get (plist-get (plist-get result :spec-test-check/ret) :shrunk) :smallest))))
  (let ((result (car (stest/check 'spec-fn-tests--inc (spec-fn-tests--opts 20)))))
    (should (equal [(0)] (plist-get (plist-get (plist-get result :spec-test-check/ret) :shrunk) :smallest)))
    (should (equal '((:path [:fn] :pred (lambda (%) (< (plist-get % :ret) 0)) :val (:args (:x 0) :ret 1)
                            :via [] :in []))
                   (plist-get (cadr (plist-get result :failure)) :spec/problems)))))

(ert-deftest spec-test-check-options ()
  (should-not (stest/check 'identity))
  (should (= 1000 (plist-get (plist-get (car (stest/check 'spec-fn-tests--half)) :spec-test-check/ret)
                             :num-tests)))
  (should (equal '(spec-fn-tests--half spec-fn-tests--bad)
                 (mapcar (lambda (r) (plist-get r :sym))
                         (stest/check '(spec-fn-tests--half spec-fn-tests--bad) (spec-fn-tests--opts 5)))))
  (should (plist-get (plist-get (car (stest/check 'spec-fn-tests--bad
                                                  (append (spec-fn-tests--opts 30)
                                                          (list :gen (list :ft/none nil
                                                                           [:n] (lambda () (gen/return 4)))))))
                                :spec-test-check/ret)
                     :pass?)))

;;;; checking

(defmacro spec-fn-tests--condition (&rest body)
  "Return the condition that BODY signals, or nil.
Call it outside `should': on Emacs 29, an ERT signal raised while a
`should' evaluates its arguments fails the test at once."
  `(condition-case err
       (progn ,@body nil)
     (error err)))

(ert-deftest spec-test-checking-fails-the-ert-test ()
  (should (equal '(spec-fn-tests--half)
                 (mapcar (lambda (r) (plist-get r :sym))
                         (stest/checking 'spec-fn-tests--half (spec-fn-tests--opts 20)))))
  (let ((bad (spec-fn-tests--condition
              (stest/checking 'spec-fn-tests--bad (spec-fn-tests--opts 100))))
        (boom (spec-fn-tests--condition
               (stest/checking 'spec-fn-tests--boom (spec-fn-tests--opts 100))))
        (missing (spec-fn-tests--condition
                  (stest/checking '(spec-fn-tests--half identity)))))
    (should (equal '(ert-test-failed
                     (:checking spec-fn-tests--bad :smallest (11) :seed 1
                                :problems ("\"big\" - failed: integerp at: [:ret]")))
                   bad))
    (should (equal '(ert-test-failed
                     (:checking spec-fn-tests--boom :smallest (6) :seed 1 :result (error "Boom 6")))
                   boom))
    (should (equal '(ert-test-failed
                     (:checking (spec-fn-tests--half identity) :no-fdef (identity)))
                   missing))))

(ert-deftest spec-test-checking-outside-ert ()
  (cl-letf (((symbol-function 'ert-running-test) #'ignore)
            ((get 'buttercup-failed 'error-conditions) nil))
    (should (equal '(spec-test-check-failed
                     (:checking spec-fn-tests--bad :smallest (11) :seed 1
                                :problems ("\"big\" - failed: integerp at: [:ret]")))
                   (should-error (stest/checking 'spec-fn-tests--bad (spec-fn-tests--opts 100))
                                 :type 'spec-test-check-failed))))
  ;; As buttercup defines it: the data is the message string, which
  ;; `should-error' rejects on Emacs 31 and later.
  (cl-letf (((symbol-function 'ert-running-test) #'ignore)
            ((get 'buttercup-failed 'error-conditions) '(buttercup-failed error)))
    (should (string-match-p
             "\\`spec-fn-tests--bad failed its spec after [0-9]+ tests, seed 1
smallest arguments: (11)
\"big\" - failed: integerp at: \\[:ret\\]\\'"
             (condition-case err
                 (progn (stest/checking 'spec-fn-tests--bad (spec-fn-tests--opts 100)) nil)
               (buttercup-failed (cdr err)))))))

;;;; instrument

(ert-deftest spec-test-instrument ()
  (unwind-protect
      (progn
        (should (equal '(spec-fn-tests--two) (stest/instrument 'spec-fn-tests--two)))
        (should (= 3 (spec-fn-tests--two 1 2)))
        (should (equal '(spec-test-instrument-failed
                         spec-fn-tests--two
                         (:spec/problems ((:path [:b] :pred integerp :val "x" :via [] :in [1]))
                                         :spec/value (1 "x") :spec/fn spec-fn-tests--two :spec/args (1 "x")
                                         :spec/failure :instrument))
                       (should-error (spec-fn-tests--two 1 "x") :type 'spec-test-instrument-failed)))
        (should (equal '(spec-fn-tests--two) (stest/instrument 'spec-fn-tests--two)))
        (should (= 3 (stest/with-instrument-disabled (spec-fn-tests--two 1 2))))
        (should (s/valid? (s/fspec :args (s/cat :a integerp :b integerp)) 'spec-fn-tests--two))
        (should (plist-get (plist-get (car (stest/check 'spec-fn-tests--half (spec-fn-tests--opts 10)))
                                      :spec-test-check/ret)
                           :pass?))
        (should (equal '(spec-fn-tests--two) (stest/unstrument 'spec-fn-tests--two)))
        (should-not (stest/unstrument 'spec-fn-tests--two))
        (should-error (spec-fn-tests--two 1 "x") :type 'wrong-type-argument)
        (should-not (stest/instrument 'identity))
        (let ((all (stest/instrument)))
          (should (memq 'spec-fn-tests--two all))
          (should (memq 'spec-fn-tests--half all))
          (should (seq-set-equal-p all (stest/unstrument)))))
    (stest/unstrument)))

(ert-deftest spec-test-instrument-options ()
  (unwind-protect
      (progn
        (stest/instrument 'spec-fn-tests--two (list :replace (list 'spec-fn-tests--two (lambda (_a _b) "replaced"))))
        (should (equal "replaced" (spec-fn-tests--two 1 2)))
        (should-error (spec-fn-tests--two 1 "x") :type 'spec-test-instrument-failed)
        (stest/instrument 'spec-fn-tests--two '(:stub (spec-fn-tests--two)))
        (should (stringp (spec-fn-tests--two 1 2)))
        (stest/instrument 'spec-fn-tests--two
                          (list :spec (list 'spec-fn-tests--two (s/fspec :args (s/cat :a integerp :b stringp)))))
        (should-error (spec-fn-tests--two 1 "x") :type 'wrong-type-argument)
        (stest/instrument 'spec-fn-tests--two)
        (should (= 3 (spec-fn-tests--two 1 2)))
        (let ((spec-test-orchestra t))
          (should (equal '(spec-test-instrument-failed
                           spec-fn-tests--two
                           (:spec/problems ((:path [:ret] :pred stringp :val 3 :via [] :in []))
                                           :spec/value 3 :spec/fn spec-fn-tests--two :spec/args (1 2)
                                           :spec/failure :instrument))
                         (should-error (spec-fn-tests--two 1 2) :type 'spec-test-instrument-failed)))))
    (stest/unstrument 'spec-fn-tests--two)))

;;;; Help

(ert-deftest spec-describe-command ()
  (should (equal '(and integerp cl-evenp) (s/describe (s/and integerp cl-evenp))))
  (s/def :ft/doc "Natural numbers below ten." (s/int-in 0 10))
  (unwind-protect
      (let ((inhibit-message t))
        (spec-describe :ft/doc t)
        (with-current-buffer (help-buffer)
          (should (string-match-p "\\`:ft/doc is a spec\\.\n\nNatural numbers below ten\\.\n\nForm:\n\n(spec-int-in 0 10)\n\nSamples:\n\n  [0-9] => [0-9]\n"
                                  (buffer-string)))))
    (kill-buffer (help-buffer))))

(ert-deftest spec-describe-function-shows-fdef ()
  (unwind-protect
      (let ((inhibit-message t))
        (describe-function 'spec-fn-tests--two)
        (with-current-buffer (help-buffer)
          (should (string-search "  Spec:\n    :args (cat :a integerp :b integerp)\n    :ret stringp\n"
                                 (buffer-string))))
        (describe-function 'spec-fn-tests--opts)
        (with-current-buffer (help-buffer)
          (should-not (string-search "Spec:" (buffer-string)))))
    (kill-buffer (help-buffer))))

(provide 'spec-fn-tests)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-"))
;; End:
;;; spec-fn-tests.el ends here
