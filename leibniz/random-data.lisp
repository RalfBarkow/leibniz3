;;;; Random generators for Leibniz data
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.random)

(defvar *var-number* nil)

(defun random-term (signature sort &key (max-depth 3))
  (let ((*var-number* 1))
    (random-term* signature sort max-depth)))

(defun random-term* (signature sort depth)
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
        (let ((source-index (random n-sources)))
          (if (< source-index (length builtins))
              (random-literal-term signature
                                   (nth source-index builtins)
                                   sort)
              (standard-term signature
                                  (nth (- source-index (length builtins)) ranks)
                                  depth))))))

(defun standard-term (signature rank depth)
  (let* ((op-name (-> rank op-of name-of))
         (arg-sorts (-> rank arity-of))
         (args (mapcar #'(lambda (s)
                           (random-term* signature s (1- depth)))
                       arg-sorts)))
    (make-op-term% signature op-name args)))

(defun random-literal-term (signature builtin sort)
  (make-literal-term signature (random-value signature builtin sort)))

(defun make-var-term (signature sort)
  (let* ((var-name (leibniz.names:name :var (format nil "v~d" *var-number*)))
         (var-term-decl (make-instance 'leibniz.declarations:var-term%
                                       :var-name var-name
                                       :sorts (list sort)))
         (var-term (make-term signature var-term-decl)))
    (incf *var-number*)
    var-term))

