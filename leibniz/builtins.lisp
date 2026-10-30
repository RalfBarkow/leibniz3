;;;; Builtin terms
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.operators)

;;
;; Given a Lisp value for use in a literal term,
;; find its sorts and raise an error if this value
;; is not admitted by the signature.
;;

(defun lookup-literal-sorts (signature value)
  (declare (type signature signature))
  (loop for builtin in (builtins-of signature)
        for sorts = (literal-sorts signature value (name-of builtin))
        when sorts
          return sorts
        finally
           (error 'not-a-known-builtin
                  :value value)))

(defgeneric literal-sorts (signature value builtin)
  (:method (signature (value t) (builtin t))
    nil))

(defgeneric random-value (builtin-name sort))

(define-condition not-a-known-builtin (error)
  ((value :reader value-of :initarg :value)))

;;
;; Integers
;;

(defvar *integers* (name :noarg "integers"))

(defmethod literal-sorts (signature (value integer)
                                    (builtin-name (eql *integers*)))
  (list (sort signature
              (cond
                ((zerop value) "zero")
                ((= 1 value) "one")
                ((> value 0) "ℕ.nz")
                (t "ℤ.nz")))))

(defmethod sorts-of-literals (signature (builtin (eql *integers*)))
  (list (sort signature "zero")
        (sort signature "one")
        (sort signature "ℕ.nz")
        (sort signature "ℤ.nz")))

(defmethod random-value ((builtin-name (eql *integers*)) sort)
  (let ((context (context-of sort)))
    (cond
      ((eq sort (sort context "zero")) 0)
      ((eq sort (sort context "one")) 1)
      ((is-subsort? (sort context "ℤ") sort)
       (- (random 201) 100))
      ((is-subsort? (sort context "ℤ.nz") sort)
       (if (zerop (random 2))
           (1+ (random 100))
           (- (1+ (random 100)))))
      ((is-subsort? (sort context "ℕ") sort)
       (random 101))
      ((is-subsort? (sort context "ℕ.nz") sort)
       (1+ (random 100)))
      (t (error 'illegal-sort-for-random-value
                :builtin builtin-name
                :sort sort)))))

(define-condition illegal-sort-for-random-value (error)
  ((builtin :reader builtin-of :initarg :builtin :type op-name)
   (sort :reader sort-of :initarg :sort :type sort-name)))

;;
;; Rationals
;;

(defvar *rationals* (name :noarg "rationals"))

(defmethod literal-sorts (signature (value ratio)
                                    (builtin-name (eql *rationals*)))
  (list (sort signature
              (cond
                ((> value 0) "ℚ.p")
                ;; Zeros are never of type ratio
                (t "ℚ.nz")))))

(defmethod sorts-of-literals (signature (builtin (eql *rationals*)))
  (list (sort signature "ℚ.p")
        (sort signature "ℚ.nz")))

(defmethod random-value ((builtin-name (eql *rationals*)) sort)
  (let ((context (context-of sort)))
    (cond
      ;; ((is-subsort? sort (sort context "ℤ"))
      ;;  nil)
      ((is-subsort? (sort context "ℚ") sort)
       (/ (- (random 19) 9)
          (1+ (random 9))))
      ((is-subsort? (sort context "ℚ.nz") sort)
       (/ (if (zerop (random 2))
              (1+ (random 9))
              (- (1+ (random 9))))
          (1+ (random 9))))
      ((is-subsort? (sort context "ℚ.nn") sort)
       (/ (random 10) (1+ (random 9))))
      ((is-subsort? (sort context "ℚ.p") sort)
       (/ (1+ (random 9)) (1+ (random 9))))
      (t (error 'illegal-sort-for-random-value
                :builtin builtin-name
                :sort sort)))))

;;
;; Floats
;;

(defvar *floats* (name :noarg "floats"))

(defmethod sorts-of-literals (signature (builtin (eql *floats*)))
  (list (sort signature "FP64.number")
        (sort signature "FP64.p")
        (sort signature "FP64.NaN")
        (sort signature "FP64.inf")))

(defmethod literal-sorts (signature (value double-float)
                                    (builtin-name (eql *floats*)))
  (list (sort signature
              (cond
                ((float-features:float-nan-p value) "FP64.NaN")
                ((float-features:float-infinity-p value) "FP64.inf")
                ((> value 0.0d0) "FP64.p")
                (t "FP64.number")))))

(defmethod random-value ((builtin-name (eql *floats*)) sort)
  (let ((context (context-of sort)))
    (cond
      ((eq sort (sort context "FP64.NaN")) float-features:double-float-nan)
      ((eq sort (sort context "FP64.inf"))
       (if (zerop (random 2))
           float-features:double-float-positive-infinity
           float-features:double-float-negative-infinity))
      ((eq sort (sort context "FP64.p")) (+ (random 9.9d0) 0.1d0))
      ((eq sort (sort context "FP64.number")) (- (random 10.0d0) 10.0d0))
      ((eq sort (sort context "FP64"))
       (let ((choice (random 100)))
         (case choice
           (0 float-features:double-float-positive-infinity)
           (1 float-features:double-float-negative-infinity)
           (2 float-features:double-float-nan)
           (otherwise (- (random 10.0d0) 10.0d0)))))
      (t (error 'illegal-sort-for-random-value
                :builtin builtin-name
                :sort sort)))))
