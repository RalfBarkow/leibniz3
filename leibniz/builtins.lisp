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
           (error 'not-a-known-builtin :value value)))

(defgeneric literal-sorts (signature value builtin)
  (:method (signature (value t) (builtin t))
    nil))

(defgeneric random-value (signature builtin sort))

(define-condition not-a-known-builtin (error)
  ((value :reader value-of :initarg value)))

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

(defmethod random-value (signature (builtin (eql *integers*)) sort)
  (cond
    ((eq sort (sort signature "zero")) 0)
    ((eq sort (sort signature "one")) 1)
    ((is-subsort? (sort signature "ℤ") sort)
     (- (random 201) 100))
    ((is-subsort? (sort signature "ℤ.nz") sort)
     (if (zerop (random 2))
         (1+ (random 100))
         (- (1+ (random 100)))))
    ((is-subsort? (sort signature "ℕ") sort)
     (random 101))
    ((is-subsort? (sort signature "ℕ.nz") sort)
     (1+ (random 100)))
    (t (error 'illegal-sort-for-random-value
              :context signature
              :builtin builtin
              :sort sort))))

(define-condition illegal-sort-for-random-value (error)
  ((context :reader context-of :initarg :context :type signature)
   (builtin :reader builtin-of :initarg :builtin :type op-name)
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

(defmethod random-value (signature (builtin (eql *rationals*)) sort)
  (cond
    ((is-subsort? sort (sort signature "ℤ"))
     (random-value signature *integers* sort))
    ((is-subsort? (sort signature "ℚ") sort)
     (/ (- (random 19) 9)
        (1+ (random 9))))
    ((is-subsort? (sort signature "ℚ.nz") sort)
     (/ (if (zerop (random 2))
            (1+ (random 9))
            (- (1+ (random 9))))
        (1+ (random 9))))
    ((is-subsort? (sort signature "ℚ.nn") sort)
     (/ (random 10) (1+ (random 9))))
    ((is-subsort? (sort signature "ℚ.p") sort)
     (/ (1+ (random 9)) (1+ (random 9))))
    (t (error 'illegal-sort-for-random-value
              :context signature
              :builtin builtin
              :sort sort))))

;;
;; Floats
;;

(defvar *floats* (name :noarg "floats"))

(defmethod sorts-of-literals (signature (builtin (eql *floats*)))
  (list (sort signature "FP64")
        (sort signature "FP64.NaN")
        (sort signature "FP64.inf")))

(defmethod literal-sorts (signature (value double-float)
                                    (builtin-name (eql *floats*)))
  (list (sort signature
              (cond
                ((float-features:float-nan-p value) "FP64.NaN")
                ((float-features:float-infinity-p value) "FP64.inf")
                (t "FP64")))))
