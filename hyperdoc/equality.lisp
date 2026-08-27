;;;; Equality
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.infrastructure)

;;
;; A generic function for testing equality on any Leibniz data structure
;;

(defgeneric equal? (a b)
  (:documentation "Test if A and B are equal. Performs an EQ test for
objects for which no specific method is defined."))

;; The default is eq

(defmethod equal? ((a t) (b t))
  (eq a b))

;; For lists, compare elementwise

(defmethod equal? ((a cons) (b cons))
  (and (equal? (car a) (car b))
       (equal? (cdr a) (cdr b))))

;; Literals: equal for string, = for number

(defmethod equal? ((a string) (b string))
  (equal a b))

(defmethod equal? ((a number) (b number))
  (= a b))

;; Class instances: compare slotwise

(defmethod equal? ((a standard-object) (b standard-object))
  (and (eq (class-of a) (class-of b))
       (loop for slot in (c2mop:class-slots (class-of a))
             for slot-name = (c2mop:slot-definition-name slot)
             unless (equal? (slot-value a slot-name)
                            (slot-value b slot-name))
               do (return nil)
             finally (return t))))
