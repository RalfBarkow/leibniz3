;;;; Builtin terms
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.operators)

;;
;; Builtins are internally represented by interned names in order to
;; allow eql specializers.
;;

(defun builtin (name)
  (declare (type string name))
  (leibniz.names:name :noarg name))

;;
;; Given a Lisp value for use in a literal term,
;; find its sorts and raise an error if this value
;; is not admitted by the signature.
;;

(defun lookup-literal-sorts (signature value)
  (check-if-allowed value (builtins-of signature))
  (literal-sorts value))

(defgeneric check-if-allowed (value builtins)
  (:method ((value t) builtins)
    (error 'unknown-builtin :value value)))

(defgeneric literal-sorts (value))

(defun undeclared-builtin-error (name)
  (error 'undeclared-builtin :name name))

(define-condition undeclared-builtin (error)
  ((name :reader name-of :initarg :name :type noarg-op-name)))

(define-condition unknown-builtin (error)
  ((value :reader value-of :initarg value)))

(defgeneric random-value (signature builtin sort))

;;
;; Integers
;;

(defvar *integers* (builtin "integers"))

;; (defvar *integer-sort-graph* nil)

;; (defun integer-sort-graph ()
;;   (or *integer-sort-graph*
;;       (setf *integer-sort-graph*
;;             (-> (leibniz.contexts:find-context "leibniz" "Integers")
;;               sort-graph-of))))

(defmethod check-if-allowed ((value integer) builtins)
  (declare (ignore value))
  (unless (member *integers* builtins :test #'equal?)
    (undeclared-builtin-error *integers*)))

(defmethod sorts-of ((builtin (eql *integers*)))
  (list (name :sort "zero")
        (name :sort "one")
        (name :sort "ℕ.nz")
        (name :sort "ℤ.nz")))

(defmethod literal-sorts ((value integer))
  (cond
    ((zerop value) (list (name :sort "zero")))
    ((= 1 value) (list (name :sort "one")))
    ((> value 0) (list (name :sort "ℕ.nz")))
    (t (list (name :sort "ℤ.nz")))))

(defmethod random-value (signature (builtin (eql *integers*)) sort)
  (let ((sg (sort-graph-of signature)))
    (cond
      ((eq sort (name :sort "zero")) 0)
      ((eq sort (name :sort "one")) 1)
      ((is-subsort? sg (name :sort "ℤ") sort)
       (- (random 201) 100))
      ((is-subsort? sg (name :sort "ℤ.nz") sort)
       (if (zerop (random 2))
           (1+ (random 100))
           (- (1+ (random 100)))))
      ((is-subsort? sg (name :sort "ℕ") sort)
       (random 101))
      ((is-subsort? sg (name :sort "ℕ.nz") sort)
       (1+ (random 100)))
      (t (error 'illegal-sort-for-random-value
                :signature signature
                :builtin builtin
                :sort sort)))))

(define-condition illegal-sort-for-random-value (error)
  ((signature :reader signature-of :initarg :signature :type signature)
   (builtin :reader builtin-of :initarg :builtin :type op-name)
   (sort :reader sort-of :initarg :sort :type sort-name)))
;;
;; Rationals
;;

(defvar *rationals* (builtin "rationals"))

;; (defvar *rational-sort-graph* nil)

;; (defun rational-sort-graph ()
;;   (or *rational-sort-graph*
;;       (setf *rational-sort-graph*
;;             (-> (leibniz.contexts:find-context "leibniz" "Rational numbers")
;;               sort-graph-of))))

(defmethod check-if-allowed ((value ratio) builtins)
  (declare (ignore value))
  (unless (member *rationals* builtins :test #'equal?)
    (undeclared-builtin-error *rationals*)))

(defmethod sorts-of ((builtin (eql *rationals*)))
  (list (name :sort "ℚ.p")
        (name :sort "ℚ.nz")))

(defmethod literal-sorts ((value ratio))
  (cond
    ((> value 0) (list (name :sort "ℚ.p")))
    ;; Zeros are never of type ratio
    (t (list (name :sort "ℚ.nz")))))

(defmethod random-value (signature (builtin (eql *rationals*)) sort)
  (let ((sg (sort-graph-of signature)))
    (cond
      ((is-subsort? sg sort (name :sort "ℤ"))
       (random-value signature *integers* sort))
      ((is-subsort? sg (name :sort "ℚ") sort)
       (/ (- (random 19) 9)
          (1+ (random 9))))
      ((is-subsort? sg (name :sort "ℚ.nz") sort)
       (/ (if (zerop (random 2))
              (1+ (random 9))
              (- (1+ (random 9))))
          (1+ (random 9))))
      ((is-subsort? sg (name :sort "ℚ.nn") sort)
       (/ (random 10) (1+ (random 9))))
      ((is-subsort? sg (name :sort "ℚ.p") sort)
       (/ (1+ (random 9)) (1+ (random 9))))
      (t (error 'illegal-sort-for-random-value
                :signature signature
                :builtin builtin
                :sort sort)))))

;;
;; Floats
;;

(defvar *floats* (builtin "floats"))

(defmethod check-if-allowed ((value double-float) builtins)
  (declare (ignore value))
  (unless (member *floats* builtins :test #'equal?)
    (undeclared-builtin-error *floats*)))

(defmethod sorts-of ((builtin (eql *floats*)))
  (list (name :sort "FP64")
        (name :sort "FP64.NaN")
        (name :sort "FP64.inf")))

(defmethod literal-sorts ((value double-float))
  (cond
    ((float-features:float-nan-p value) (list (name :sort "FP64.NaN")))
    ((float-features:float-infinity-p value) (list (name :sort "FP64.inf")))
    (t (list (name :sort "FP64")))))
