;;;; Random generators for Leibniz data
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.random)

(defvar *var-number* nil)

(defun random-term (sort &key (max-depth 3))
  (let ((*var-number* 1))
    (random-term* sort max-depth)))

(defun random-term* (sort depth)
  (let* ((ranks* (ranks-yielding-sort sort))
         (ranks (if (zerop depth)
                    (remove-if-not #'(lambda (rank)
                                       (-> rank arity-of length zerop))
                                   ranks*)
                    ranks*))
         (builtins (builtins-yielding-sort sort))
         (n-sources (+ (length ranks) (length builtins))))
    (if (zerop n-sources)
        (make-var-term sort)
        (let ((source-index (random n-sources)))
          (if (< source-index (length builtins))
              (random-literal-term (nth source-index builtins) sort)
              (standard-term (nth (- source-index (length builtins)) ranks)
                             depth))))))

(defun standard-term (rank depth)
  (let* ((op-name (-> rank op-of name-of))
         (arg-sorts (-> rank arity-of))
         (args (mapcar #'(lambda (s)
                           (random-term* s (1- depth)))
                       arg-sorts)))
    (make-op-term (context-of rank) op-name args)))

(defun random-literal-term (builtin sort)
  (make-literal-term (context-of builtin)
                     (random-value (name-of builtin) sort)))

(defun make-var-term (sort)
  (let* ((var-name (leibniz.names:name :var (format nil "v~d" *var-number*)))
         (var-term-decl (make-instance 'leibniz.declarations:var-term#
                                       :var-name var-name
                                       :sorts (mapcar #'name-of sort)))
         (var-term (make-term (context-of sort) var-term-decl)))
    (incf *var-number*)
    var-term))

