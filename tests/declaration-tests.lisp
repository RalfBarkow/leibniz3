;;;; Declaration tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.declarations.tests
  (:use #:cl
        #:leibniz.names
        #:leibniz.declarations
        #:leibniz.parser
        #:fiveam)
  (:shadowing-import-from #:fiveam #:!)
  (:import-from #:esrap
                #:parse)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>))

(in-package :leibniz.declarations.tests)

(def-suite declarations :in leibniz.tests:all-tests)

(in-suite declarations)

;;
;; Normalization
;;

(defun normalized-rule (expected actual)
  (equalp (->> actual
            (parse 'rule-declaration)
            leibniz.declarations::normalize)
          (->> expected
            (parse 'rule-declaration))))

(test rule-normalization
  ;; extraction of var declarations
  (is (normalized-rule
       "x_:a, y_:b, x_ + y_ ⇒ f(x_, y_)"
       "x_:a + y_:b ⇒ f(x_, y_)"))
  (is (normalized-rule
       "x_:a, y_:b, x_ + y_ ⇒ f(x_, y_)  | x_ > 0"
       "x_:a + y_:b ⇒ f(x_, y_) | x_ > 0"))
  (is (normalized-rule
       "x_:a, y_:b, x_ + y_ ⇒ f(x_, y_)"
       "x_:a + y_ ⇒ f(x_, y_:b)"))
  (is (normalized-rule
       "x_:a, y_:b, x_ + y_ ⇒ f(x_, y_)  | x_ > 0"
       "x_ + y_ ⇒ f(x_, y_:b) | x_:a > 0"))
  ;; sorted var declaration list
  (is (normalized-rule
       "x_:a, y_:b, x_ + y_ ⇒ f(x_, y_)"
       "y_:b, x_:a, x_ + y_ ⇒ f(x_, y_)"))
  (is (normalized-rule
       "x_:a, y_:b, x_ + y_ ⇒ f(x_, y_) | y_ == 0"
       "y_:b, x_:a, x_ + y_ ⇒ f(x_, y_) | y_ == 0"))
  ;; deduplication of var declarations
  (is (normalized-rule
       "x_:a, y_:b, x_ + y_ ⇒ f(x_, y_)"
       "y_:b, x_:a, x_:a, x_ + y_ ⇒ f(x_, y_)"))
  (is (normalized-rule
       "x_:a, y_:b, x_ + y_ ⇒ f(x_, y_) | y_ == 0"
       "y_:b, x_:a, x_:a, x_ + y_ ⇒ f(x_, y_) | y_ == 0")))

(defun normalized-axiom (expected actual)
  (equalp (->> actual
            (parse 'axiom-declaration)
            leibniz.declarations::normalize)
          (->> expected
            (parse 'axiom-declaration))))

(test axiom-normalization
  ;; extraction of var declarations
  (is (normalized-axiom
       "x_:a, y_:b, x_ + y_ = f(x_, y_)"
       "x_:a + y_:b = f(x_, y_)"))
  (is (normalized-axiom
       "x_:a, y_:b, x_ + y_ = f(x_, y_)  | x_ > 0"
       "x_:a + y_:b = f(x_, y_) | x_ > 0"))
  (is (normalized-axiom
       "x_:a, y_:b, x_ + y_ = f(x_, y_)"
       "x_:a + y_ = f(x_, y_:b)"))
  (is (normalized-axiom
       "x_:a, y_:b, x_ + y_ = f(x_, y_)  | x_ > 0"
       "x_ + y_ = f(x_, y_:b) | x_:a > 0"))
  ;; sorted var declaration list
  (is (normalized-axiom
       "x_:a, y_:b, x_ + y_ = f(x_, y_)"
       "y_:b, x_:a, x_ + y_ = f(x_, y_)"))
  (is (normalized-axiom
       "x_:a, y_:b, x_ + y_ = f(x_, y_) | y_ == 0"
       "y_:b, x_:a, x_ + y_ = f(x_, y_) | y_ == 0"))
  ;; deduplication of var declarations
  (is (normalized-axiom
       "x_:a, y_:b, x_ + y_ = f(x_, y_)"
       "y_:b, x_:a, x_:a, x_ + y_ = f(x_, y_)"))
  (is (normalized-axiom
       "x_:a, y_:b, x_ + y_ = f(x_, y_) | y_ == 0"
       "y_:b, x_:a, x_:a, x_ + y_ = f(x_, y_) | y_ == 0")))

(defun rule-with-bad-var-declarations? (rule)
  (-<> rule
    (parse 'rule-declaration <>)
    leibniz.declarations::normalize
    (typep <> 'leibniz.declarations::erroneous-declaration)))

(defun axiom-with-bad-var-declarations? (axiom)
  (-<> axiom
    (parse 'axiom-declaration <>)
    leibniz.declarations::normalize
    (typep <> 'leibniz.declarations::erroneous-declaration)))

(test inconsistent-var-declarations
  (is (rule-with-bad-var-declarations?
       "x_:a + y_:b ⇒ f(x_:b, y_:a)"))
  (is (axiom-with-bad-var-declarations?
       "x_:a + y_:b = f(x_:b, y_:a)")))

(test missing-var-declarations
  (is (rule-with-bad-var-declarations?
       "x_:a + y_ ⇒ f(x_, y_)"))
  (is (axiom-with-bad-var-declarations?
       "x_:a + y_ = f(x_, y_)")))
