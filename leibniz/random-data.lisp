;;;; Random generators for Leibniz data
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.random)

(defvar *var-number* nil)

(defun random-term (signature sort &key (max-depth 3))
  (let ((*var-number* 1))
    (random-term* signature nil sort max-depth)))

(defgeneric random-term* (signature source sort depth))

(defmethod random-term* (signature (_ null) sort depth)
  (declare (ignore _))
  (let* ((ranks* (ranks-yielding-sort signature sort))
         (ranks (if (zerop depth)
                    (remove-if-not #'(lambda (rank)
                                       (-> rank arity-of length zerop))
                                   ranks*)
                    ranks*))
         (builtins (builtins-yielding-sort signature sort))
         (n-sources (+ (length ranks) (length builtins))))
    (if (zerop n-sources)
        (make-var-term signature sort)
        (let* ((source-index (random n-sources))
               (source (if (< source-index (length builtins))
                           (nth source-index builtins)
                           (nth (- source-index (length builtins)) ranks))))
          (random-term* signature source sort depth)))))

(defmethod random-term* (signature (rank rank) sort depth)
  (let* ((op-name (-> rank op-of name-of))
         (arg-sorts (-> rank arity-of))
         (args (mapcar #'(lambda (s)
                           (random-term* signature nil s (1- depth)))
                       arg-sorts)))
    (make-term* signature op-name args)))

(defmethod random-term* (signature (builtin op-name) sort depth)
  (declare (ignore depth))
  (make-literal-term signature (random-value builtin sort)))

;; (defun make-var-terms (signature sorts first-number)
;;   (loop for sort in sorts
;;         for var-number from first-number
;;         for var-name = (leibniz.names:name :var (format nil "v~d" var-number))
;;         for var-term-decl = (make-instance 'leibniz.declarations:var-term%
;;                                            :var-name var-name
;;                                            :sorts (list sort))
;;         collect (make-term signature var-term-decl)))

(defun make-var-term (signature sort)
  (let* ((var-name (leibniz.names:name :var (format nil "v~d" *var-number*)))
         (var-term-decl (make-instance 'leibniz.declarations:var-term%
                                       :var-name var-name
                                       :sorts (list sort)))
         (var-term (make-term signature var-term-decl)))
    (incf *var-number*)
    var-term))

(define-condition no-op-yielding-sort ()
  ((signature :reader signature-of :initarg :signature :type signature)
   (sort :reader sort-of :initarg :sort :type sort-name)))
