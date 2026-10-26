;;;; Embedded DSL for constructing contexts from Lisp code
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.dsl)

(defun sort-graph (&rest declarations)
  (let (sort-declarations subsort-declarations)
    (loop for s in declarations
          for decl = (parse-sort-or-subsort-declaration s)
          if (typep decl 'sort-declaration)
            do (push decl sort-declarations)
          else
            do (push decl subsort-declarations))
    (make-sort-graph sort-declarations subsort-declarations)))

(defun builtins (&rest declarations)
  (mapcar #'(lambda (n)
              (make-instance 'builtin-declaration :name n))
          declarations))

(defun ops (&rest declarations)
  (mapcar #'parse-op-declaration declarations))

(defun signature (sort-graph op-declarations &optional builtin-declarations)
  (extend-to-signature (clone-instance sort-graph)
                       op-declarations
                       builtin-declarations))

;; (defun term (signature-or-context string)
;;   (make-term (signature-of signature-or-context) (parse-term string)))

;; (defun literal (signature-or-context value)
;;   (make-term (signature-of signature-or-context)
;;              (make-instance 'literal-term% :value value)))

;; (defun rule (signature string)
;;   (make-rule signature
;;              (parse-rule-declaration string)))

;; (defun rules (signature &rest strings)
;;   (make-rules signature
;;               (mapcar #'parse-rule-declaration strings)))

;; (defun equation (signature string)
;;   (make-equation signature
;;               (parse-equation-declaration string)))

;; (defun equations (signature &rest strings)
;;   (make-equations signature
;;                   (mapcar #'parse-equation-declaration strings)))

;; (defun context (&key (hyperbook "") page
;;                      imports builtins
;;                      sorts subsorts ops rules equations)
;;   (forget-context hyperbook page)
;;   (let* ((origin (make-instance 'origin
;;                                 :hyperbook hyperbook
;;                                 :page page))
;;          (cdecls (make-instance 'context-declarations)))
;;     (loop for import in imports
;;           do (push (make-instance 'import-declaration
;;                                   :origin origin
;;                                   :hyperbook (car import)
;;                                   :page (cdr import))
;;                    (imports-of cdecls)))
;;     (setf (builtins-of cdecls)
;;           (mapcar #'parse-builtin-declaration builtins))
;;     (setf (sorts-of cdecls)
;;           (mapcar #'parse-sort-declaration sorts))
;;     (setf (subsorts-of cdecls)
;;           (mapcar #'parse-subsort-declaration subsorts))
;;     (setf (ops-of cdecls)
;;           (mapcar #'parse-op-declaration ops))
;;     (setf (rules-of cdecls)
;;           (mapcar #'parse-rule-declaration rules))
;;     (setf (equations-of cdecls)
;;           (mapcar #'parse-equation-declaration equations))
;;     (make-context hyperbook page cdecls)))
