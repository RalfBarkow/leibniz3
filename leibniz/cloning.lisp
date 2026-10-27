;;;; Cloning
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.infrastructure)

;;
;; A generic function for cloning any Leibniz data structure
;;

(defgeneric clone-instance (object &rest initargs &key &allow-other-keys)
  (:method ((object t) &rest initargs &key &allow-other-keys)
    (declare (ignore initargs))
    (error "No clone-instance method defined for ~A" (class-of object)))
  (:method ((object standard-object) &rest initargs &key &allow-other-keys)
    (let* ((class (class-of object))
           (clone (allocate-instance class)))
      (loop for slot in (c2mop:class-slots class)
            for slot-name = (c2mop:slot-definition-name slot)
            when (slot-boundp object slot-name)
            do (setf (slot-value clone slot-name)
                     (slot-value object slot-name)))
      (apply #'reinitialize-instance clone initargs)
      clone)))
