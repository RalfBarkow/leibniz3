;;;; Declaration tests
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.declarations.tests
  (:use #:cl
        #:leibniz.infrastructure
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
  (equal? (->> actual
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
       "x_:a, y_:b, x_ + y_ ⇒ Lisp:(f x_ y_)"
       "x_:a + y_:b ⇒ Lisp:(f x_ y_)"))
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

(defun normalized-equation (expected actual)
  (equal? (->> actual
            (parse 'equation-declaration)
            leibniz.declarations::normalize)
          (->> expected
            (parse 'equation-declaration))))

(test equation-normalization
  ;; extraction of var declarations
  (is (normalized-equation
       "x_:a, y_:b, x_ + y_ = f(x_, y_)"
       "x_:a + y_:b = f(x_, y_)"))
  (is (normalized-equation
       "x_:a, y_:b, x_ + y_ = f(x_, y_)  | x_ > 0"
       "x_:a + y_:b = f(x_, y_) | x_ > 0"))
  (is (normalized-equation
       "x_:a, y_:b, x_ + y_ = f(x_, y_)"
       "x_:a + y_ = f(x_, y_:b)"))
  (is (normalized-equation
       "x_:a, y_:b, x_ + y_ = f(x_, y_)  | x_ > 0"
       "x_ + y_ = f(x_, y_:b) | x_:a > 0"))
  ;; sorted var declaration list
  (is (normalized-equation
       "x_:a, y_:b, x_ + y_ = f(x_, y_)"
       "y_:b, x_:a, x_ + y_ = f(x_, y_)"))
  (is (normalized-equation
       "x_:a, y_:b, x_ + y_ = f(x_, y_) | y_ == 0"
       "y_:b, x_:a, x_ + y_ = f(x_, y_) | y_ == 0"))
  ;; deduplication of var declarations
  (is (normalized-equation
       "x_:a, y_:b, x_ + y_ = f(x_, y_)"
       "y_:b, x_:a, x_:a, x_ + y_ = f(x_, y_)"))
  (is (normalized-equation
       "x_:a, y_:b, x_ + y_ = f(x_, y_) | y_ == 0"
       "y_:b, x_:a, x_:a, x_ + y_ = f(x_, y_) | y_ == 0")))

(defun rule-with-bad-var-declarations? (rule)
  (-<> rule
    (parse 'rule-declaration <>)
    leibniz.declarations::normalize
    (typep <> 'leibniz.declarations::erroneous-declaration)))

(defun equation-with-bad-var-declarations? (equation)
  (-<> equation
    (parse 'equation-declaration <>)
    leibniz.declarations::normalize
    (typep <> 'leibniz.declarations::erroneous-declaration)))

(test inconsistent-var-declarations
  (signals normalization-error
    (normalize
     (parse 'rule-declaration
            "x_:a + y_:b ⇒ f(x_:b, y_:a)")))
  (signals normalization-error
    (normalize
     (parse 'equation-declaration
            "x_:a + y_:b = f(x_:b, y_:a)"))))

(test missing-var-declarations
  (signals normalization-error
    (normalize
     (parse 'rule-declaration
            "x_:a + y_ ⇒ f(x_, y_)")))
  (signals normalization-error
    (normalize
     (parse 'equation-declaration
            "x_:a + y_ = f(x_, y_)"))))

(test condition-with-undefined-vars
  (signals normalization-error
    (normalize
     (parse 'rule-declaration
      "x_:a + y_ ⇒ f(x_, y_) | z_:a > 0")))
  (signals normalization-error
    (normalize
     (parse 'equation-declaration
      "x_:a + y_ = f(x_, y_) | z_:a > 0"))))

(test replacement-term-with-undefined-vars
  (signals normalization-error
    (normalize
     (parse 'rule-declaration
            "x_:a + y_ ⇒ f(x_, y_, z_:b)")))
  (signals normalization-error
    (normalize
     (parse 'rule-declaration
            "x_:a + y_ ⇒ Lisp:(f x_ y_ z_)"))))

;;
;; Equality
;;

(test declaration-equality
  (is (equal? (parse-sort-declaration "a")
              (parse-sort-declaration "a")))
  (is (not (equal? (parse-sort-declaration "a")
                   (parse-sort-declaration "b"))))
  (is (equal? (parse-subsort-declaration "A ⊆ B")
              (parse-subsort-declaration "A  ⊆  B")))
  (is (not (equal? (parse-subsort-declaration "A ⊆ B")
                   (parse-subsort-declaration "B ⊆ A"))))
  (is (not (equal? (parse-subsort-declaration "A ⊆ B")
                   (parse-sort-declaration "B"))))
  (is (equal? (parse-op-declaration "op(A, B) : X:Y")
              (parse-op-declaration "op(A , B) : X : Y")))
  (is (not (equal? (parse-op-declaration "op(A, B) : X : Y")
                   (parse-op-declaration "op(A, B) : X"))))
  (is (not (equal? (parse-rule-declaration "x_:a + y_:a ⇒ y_")
                   (parse-rule-declaration "x_:a, y_:a, x_ + y_ ⇒ y_"))))
  (is (equal? (normalize (parse-rule-declaration "x_:a + y_:a ⇒ y_"))
              (normalize (parse-rule-declaration "x_:a, y_:a, x_ + y_ ⇒ y_")))))
