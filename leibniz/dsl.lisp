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

(defun expr-for-list-of-strings (args)
  (if (= 1 (length args))
      (let ((arg (first args)))
        (if (typep arg 'string)
            `(list ,arg)
            arg))
      (progn
        (assert (every #'(lambda (a) (typep a 'string)) args ))
        `(list ,@args))))

(defmacro signature (sort-graph &body declarations)
  (let (op-strings builtin-strings)
    (match declarations
      ((list* (list* 'ops strings) _)
       (setf op-strings (expr-for-list-of-strings strings))
       (setf declarations (rest declarations)))
      (_ (error "second subform must be 'ops")))
    (match declarations
      ((list* (list* 'builtins strings) _)
       (setf builtin-strings (expr-for-list-of-strings strings))
       (setf declarations (rest declarations))))
    (let ((sg-symbol (gensym)))
      `(let ((,sg-symbol (copy-sort-graph ,sort-graph)))
         (extend-to-signature ,sg-symbol
                              (mapcar #'parse-op-declaration
                                      ,op-strings)
                              (mapcar #'(lambda (n)
                                          (make-instance 'builtin-declaration
                                                         :name n))
                                      ,builtin-strings))
         ,sg-symbol))))

;;
;; Construct terms, rules, and equations from strings,
;; for an explicitly given signature or for the current signature.
;;

(defvar *current-signature* nil)

(defmacro with-signature (signature &body body)
  `(let ((*current-signature* ,signature))
     ,@body))

(defmacro with-context (context &body body)
  `(with-signature ,context
     ,@body))

(defmacro with-current-context (&body body)
  `(with-signature (find-context hb:*current-page*)
     ,@body))

(defun term* (signature string)
  (make-term signature (parse-term string)))

(defun literal* (signature value)
  (make-term signature
             (make-instance 'literal-term# :value value)))

(defun rule* (signature string)
  (make-rule signature
             (parse-rule-declaration string)))

(defun equation* (signature string)
  (make-equation signature
                 (parse-equation-declaration string)))

(defmacro def-optional-signature (macro-name fn-name)
  `(defmacro ,macro-name (&rest args)
     (let ((fn-name ',fn-name))
       (match args
         ((list signature arg)
          `(,fn-name ,signature ,arg))
         ((list arg)
          `(,fn-name *current-signature* ,arg))))))

(def-optional-signature term term*)
(def-optional-signature literal literal*)
(def-optional-signature rule rule*)
(def-optional-signature equation equation*)

;;
;; Lists of rules or equations, for use in context definitions
;;

(defun rules (signature &rest strings)
  (make-rules signature
              (mapcar #'parse-rule-declaration strings)))

(defun equations (signature &rest strings)
  (make-equations signature
                  (mapcar #'parse-equation-declaration strings)))

;;
;; Plain contexts and page contexts
;;

(defmacro context (sort-graph-or-signature-or-context &body declarations)
  (let (op-strings builtin-strings rule-strings equation-strings)
    (match declarations
      ((list* (list* 'ops strings) _)
       (setf op-strings (expr-for-list-of-strings strings))
       (setf declarations (rest declarations))))
    (match declarations
      ((list* (list* 'builtins strings) _)
       (setf builtin-strings (expr-for-list-of-strings strings))
       (setf declarations (rest declarations))))
    (match declarations
      ((list* (list* 'rules strings) _)
       (setf rule-strings (expr-for-list-of-strings strings))
       (setf declarations (rest declarations))))
    (match declarations
      ((list* (list* 'equations strings) _)
       (setf equation-strings (expr-for-list-of-strings strings))
       (setf declarations (rest declarations))))
    (let ((sg-symbol (gensym)))
      `(let ((,sg-symbol
               (cond
                 ((typep ,sort-graph-or-signature-or-context 'context)
                  (copy-context ,sort-graph-or-signature-or-context))
                 ((typep ,sort-graph-or-signature-or-context 'signature)
                  (copy-signature ,sort-graph-or-signature-or-context))
                 ((typep ,sort-graph-or-signature-or-context 'sort-graph)
                  (copy-sort-graph ,sort-graph-or-signature-or-context)))))
         (when (and (typep ,sg-symbol 'signature)
                    (or ,op-strings ,builtin-strings))
           (error "cannot add to input signature"))
         (unless (or (typep ,sg-symbol 'signature)
                     (typep ,sg-symbol 'context))
           (extend-to-signature ,sg-symbol
                                (mapcar #'parse-op-declaration
                                        (list ,@op-strings))
                                (mapcar #'(lambda (n)
                                            (make-instance 'builtin-declaration :name n))
                                        (list ,@builtin-strings))))
         (let ((rules (mapcar #'parse-rule-declaration
                              ,rule-strings))
               (equations (mapcar #'parse-equation-declaration
                                  ,equation-strings)))
           (if (typep ,sg-symbol 'context)
               (progn
                 (add-rules ,sg-symbol rules)
                 (add-equations ,sg-symbol equations))
               (extend-to-context ,sg-symbol rules equations)))
         ,sg-symbol))))

(defun page-context (&key (hyperbook "") page
                       imports builtins
                       sorts subsorts ops rules equations)
  (let* ((page-ref (hb:make-page-ref :hyperbook-id hyperbook :page-id page))
         (origin (make-instance 'origin :page-ref page-ref))
         (cdecls (make-instance 'context-declarations)))
    (forget-context page-ref)
    (loop for import in imports
          do (push (make-instance 'import-declaration
                                  :origin origin
                                  :page-ref (hb:make-page-ref :hyperbook-id (car import)
                                                              :page-id (cdr import)))
                   (imports-of cdecls)))
    (setf (builtins-of cdecls)
          (mapcar #'parse-builtin-declaration builtins))
    (setf (sorts-of cdecls)
          (mapcar #'parse-sort-declaration sorts))
    (setf (subsorts-of cdecls)
          (mapcar #'parse-subsort-declaration subsorts))
    (setf (ops-of cdecls)
          (mapcar #'parse-op-declaration ops))
    (setf (rules-of cdecls)
          (mapcar #'parse-rule-declaration rules))
    (setf (equations-of cdecls)
          (mapcar #'parse-equation-declaration equations))
    (leibniz.pages::normalize-declarations cdecls)
    (leibniz.pages::process-imports cdecls)
    (let ((context (make-context cdecls)))
      (change-class context 'page-context
                    :page-ref page-ref
                    :declarations cdecls)
      (leibniz.pages::update-dependency-graph context)
      (setf (gethash page-ref leibniz.pages:*page-contexts*)
            context)
      context)))
