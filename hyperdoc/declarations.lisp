;;;; Declarations used in context definitions
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.declarations)

;;
;; Structures for representing declarations
;;

(defclass term () ())

(defclass op-term (term)
  ((op :reader op-of :initarg :op :type op-name)
   (args :reader args-of :initarg :args :initform nil :type list)))

(defmethod equal? ((a op-term) (b op-term))
  (and (eq (op-of a) (op-of b))
       (equal? (args-of a) (args-of b))))

(defclass var-term (term)
  ((name :reader name-of :initarg :name :type var-name)
   (sort :reader sort-of :initarg :sort :initform nil :type (or null op-name))))

(defmethod equal? ((a var-term) (b var-term))
  (and (eq (name-of a) (name-of b))
       (eq (sort-of a) (sort-of b))))

(defclass literal-term (term)
  ((value :reader value-of :initarg :value :type (or number string))))

(defmethod equal? ((a literal-term) (b literal-term))
  (equal? (value-of a) (value-of b)))

(defstruct origin
  (hyperbook nil :read-only t :type string)
  (page nil :read-only t :type string)
  (origin nil :read-only t :type (or null origin)))

;; Can't use "declaration" because the symbol is in package CL
(defstruct leibniz-declaration
  (origin nil :type (or null origin))
  (source nil :type (or null string)))

(defstruct (erroneous-declaration (:include leibniz-declaration))
  (condition nil :read-only t :type condition))

(defstruct (import-declaration (:include leibniz-declaration))
  (hyperbook nil :read-only t :type string)
  (page nil :read-only t :type string))

(defstruct (builtin-declaration (:include leibniz-declaration))
  (name nil :read-only t :type string))

(defstruct (sort-declaration (:include leibniz-declaration))
  (name nil :read-only t :type op-name))

(defstruct (subsort-declaration (:include leibniz-declaration))
  (subsort-name nil :read-only t :type op-name)
  (supersort-name nil :read-only t :type op-name))

(defstruct (op-declaration (:include leibniz-declaration))
  (name nil :read-only t :type op-name)
  (arg-sort-names nil :read-only t :type list)
  (sort-names nil :read-only t :type list))

(defstruct (rule-declaration (:include leibniz-declaration))
  (label nil :read-only t)
  (var-declarations nil :read-only t :type list)
  (pattern nil :read-only t :type term)
  (condition nil :read-only t :type (or null term))
  (replacement nil :read-only t :type term))

(defstruct (axiom-declaration (:include leibniz-declaration))
  (var-declarations nil :read-only t :type list)
  (left-pattern nil :read-only t :type term)
  (right-pattern nil :read-only t :type term)
  (condition nil :read-only t :type (or null term)))

;;
;; Compare two declarations irrespective of the
;; slots "origin" and "source".
;;

(defmethod equal? ((a leibniz-declaration) (b leibniz-declaration))
  (and (eq (class-of a) (class-of b))
       (loop for slot in (-> a class-of c2mop:class-slots)
             for slot-name = (c2mop:slot-definition-name slot)
             unless (or (member slot-name '(origin source))
                        (equal? (slot-value a slot-name)
                                (slot-value b slot-name)))
                 do (return nil)
             finally (return t))))

;;
;; Context declarations are collections of all the declarations
;; retrieved from a HyperDoc page that defines a context.
;;

(defstruct context-declarations
  (origin nil :type (or null origin context-declarations))
  (imports nil :type list)
  (builtins nil :type list)
  (sorts nil :type list)
  (subsorts nil :type list)
  (ops nil :type list)
  (rules nil :type list)
  (axioms nil :type list))

(defun assign-code-objects-from-declarations (cdecls code-objects)
  (loop for decls in (list (context-declarations-sorts cdecls)
                           (context-declarations-subsorts cdecls)
                           (context-declarations-ops cdecls)
                           (context-declarations-rules cdecls)
                           (context-declarations-axioms cdecls))
        do (loop for decl in decls
                 for source = (leibniz-declaration-source decl)
                 do  (setf (gethash source code-objects) decl))))

;;
;; Text representations for declarations
;;

(defmethod op-name ((term op-term))
  (op-of term))

(defmethod op-name ((term var-term))
  (declare (ignore term))
  nil)

(defmethod op-name ((term literal-term))
  (declare (ignore term))
  nil)

(defmethod op-name ((sort-name op-name))
  nil)

(defmethod print-object ((term op-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term op-term) stream)
  (loop for item in (syntax-items (op-of term) (args-of term))
        do (print-leibniz-syntax item stream)))

(defmethod print-object ((term var-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term var-term) stream)
  (print-leibniz-syntax (name-of term) stream)
  (when-let (sort (sort-of term))
    (write-string ":" stream)
    (print-leibniz-syntax sort stream)))

(defmethod print-object ((term literal-term) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term literal-term) stream)
  (print-object (value-of term) stream))

(defmethod print-object ((decl erroneous-declaration) stream)
  (format stream "<~S: ~S>"
          (leibniz-declaration-source decl)
          (erroneous-declaration-condition decl)))

(defmethod print-leibniz-syntax ((decl sort-declaration) stream)
  (princ (sort-declaration-name decl) stream))

(defmethod print-leibniz-syntax ((decl subsort-declaration) stream)
  (princ (subsort-declaration-subsort-name decl) stream)
  (write-string " ⊆ " stream)
  (princ (subsort-declaration-supersort-name decl) stream))

(defmethod print-leibniz-syntax ((decl op-declaration) stream)
  (loop for item in (syntax-items (op-declaration-name decl)
                                  (op-declaration-arg-sort-names decl))
        do (print-leibniz-syntax item stream))
  (write-string " : " stream)
  (loop for item in (insert-commas (op-declaration-sort-names decl))
        do (print-leibniz-syntax item stream)))

(defmethod print-leibniz-syntax ((decl rule-declaration) stream)
  (when-let (label (rule-declaration-label decl))
    (print-object (first label) stream)
    (when-let (index (second label))
      (write-string "[" stream)
      (print-object (second label) stream)
      (write-string "]" stream))
    (write-string ": " stream))
  (loop for var in (rule-declaration-var-declarations decl)
        do (print-leibniz-syntax var stream)
           (write-string ", " stream))
  (print-leibniz-syntax (rule-declaration-pattern decl) stream)
  (write-string " ⇒ " stream)
  (print-leibniz-syntax (rule-declaration-replacement decl) stream)
  (when-let (condition (rule-declaration-condition decl))
    (write-string " | " stream)
    (print-leibniz-syntax condition stream)))

(defmethod print-leibniz-syntax ((decl axiom-declaration) stream)
  (loop for var in (axiom-declaration-var-declarations decl)
        do (print-leibniz-syntax var stream)
           (write-string ", " stream))
  (print-leibniz-syntax (axiom-declaration-left-pattern decl) stream)
  (write-string " = " stream)
  (print-leibniz-syntax (axiom-declaration-right-pattern decl) stream)
  (when-let (condition (axiom-declaration-condition decl))
    (write-string " | " stream)
    (print-leibniz-syntax condition stream)))

(defmethod print-object ((cdecls context-declarations) stream)
  (let ((origin (context-declarations-origin cdecls)))
    (format stream "#<context-declarations :hyperbook ~S :page ~S>"
            (origin-hyperbook origin)
            (origin-page origin))))

;;
;; print-object is print-leibniz-syntax for all declarations
;;

(defmethod print-object ((decl leibniz-declaration) stream)
  (print-leibniz-syntax decl stream))

;; except for "import" and "builtin", which have no syntax:

(defmethod print-object ((decl import-declaration) stream)
  (format stream "#<import :hyperbook ~s :page ~s>"
          (import-declaration-hyperbook decl)
          (import-declaration-page decl)))

;; nicer print representation for origin objects

(defmethod print-object ((origin origin) stream)
  (format stream "#<origin :hyperbook ~s :page ~s>"
          (origin-hyperbook origin)
          (origin-page origin)))

(defmethod print-object ((decl builtin-declaration) stream)
  (format stream "#<builtin ~s>" (builtin-declaration-name decl)))

;;
;; HTML representations for declarations
;;

(defmethod views:html-representation ((name op-name) &optional id)
  (declare (ignore id))
  (views:html
    (views:esc (identifier-of name))))

(defmethod views:html-representation ((term op-term) &optional id)
  (loop for item in (syntax-items (op-of term) (args-of term))
        do (if id
               (views:html
                 (:span :id id
                        (views:html-representation item)))
               (views:html
                 (views:html-representation item)))))

(defmethod views:html-representation ((term var-term) &optional id)
  (let ((name (-> term name-of identifier-of)))
    (views:html
      (:span :class "var" :id id (views:esc name))))
  (when-let (sort (some-> term sort-of identifier-of))
    (views:html
      (views:esc ":")
      (:span :class "sort" (views:esc sort)))))

(defmethod views:html-representation ((term literal-term) &optional id)
  (let ((value-str (-> term value-of princ-to-string)))
    (views:html
      (:span :class "literal" :id id (views:esc value-str)))))

(defmethod views:html-representation ((decl sort-declaration) &optional id)
  (let ((sort (-> decl sort-declaration-name identifier-of)))
    (views:html
      (:span :class "sort" :id id (views:esc sort)))))

(defmethod views:html-representation ((decl subsort-declaration) &optional id)
  (let ((subsort (-> decl subsort-declaration-subsort-name identifier-of))
        (supersort (-> decl subsort-declaration-supersort-name identifier-of)))
    (views:html
      (:span :class "subsort" :id id
             (:span :class "sort" (views:esc subsort))
             (views:esc " ⊆ ")
             (:span :class "sort" (views:esc supersort))))))

(defclass sort-wrapper ()
  ((op-name :initarg :op-name)))

(defmethod op-name ((sort sort-wrapper))
  (op-name (slot-value sort 'op-name)))

(defmethod print-leibniz-syntax ((sort sort-wrapper) stream)
  (print-leibniz-syntax (slot-value sort 'op-name) stream))

(defun wrap-sorts (op-names)
  (loop for op-name in op-names
        collect (make-instance 'sort-wrapper :op-name op-name)))

(defmethod views:html-representation ((sort sort-wrapper) &optional id)
  (assert (null id))
  (views:html
    (:span :class "sort"
           (views:esc (identifier-of (slot-value sort 'op-name))))))

(defmethod views:html-representation ((decl op-declaration) &optional id)
  (views:html
    (:span :id id
           (loop for item in (syntax-items (op-declaration-name decl)
                                           (wrap-sorts (op-declaration-arg-sort-names decl)))
                 do (views:html-representation item))
           (views:esc " : ")
           (loop for item in (-> decl op-declaration-sort-names
                               wrap-sorts
                               insert-commas)
                 do (views:html-representation item)))))

(defmethod views:html-representation ((decl rule-declaration) &optional id)
  (views:html
    (:span :class "rule" :id id
           (when-let (label (rule-declaration-label decl))
             (views:html
               (:span :class "rule-label"
                      (views:html-representation (first label))
                      (views:esc (first label))
                      (when-let (index (second label))
                        (views:esc "[")
                        (views:html-representation (second label))
                        (views:esc "]"))
                      (views:esc ": "))))
           (loop for var in (rule-declaration-var-declarations decl)
                 do (views:html
                      (:span :class "var-decl"
                             (views:html-representation var))
                      (views:esc ", ")))
           (views:html
             (:span :class "rule-pattern"
                    (views:html-representation (rule-declaration-pattern decl)))
             (views:esc " ⇒ ")
             (:span :class "rule-replacement"
                    (views:html-representation (rule-declaration-replacement decl))))
           (when-let (condition (rule-declaration-condition decl))
             (views:html
               (views:esc " | ")
               (:span :class "rule-condition"
                      (views:html-representation condition)))))))

(defmethod views:html-representation ((decl axiom-declaration) &optional id)
  (views:html
    (:span :class "axiom" :id id
           (loop for var in (axiom-declaration-var-declarations decl)
                 do (views:html
                      (:span :class "var-decl"
                             (views:html-representation var))
                      (views:esc ", ")))
           (views:html
             (:span :class "axiom-left-pattern"
                    (views:html-representation (axiom-declaration-left-pattern decl)))
             (views:esc " ⇒ ")
             (:span :class "axiom-right-pattern"
                    (views:html-representation (axiom-declaration-right-pattern decl))))
           (when-let (condition (axiom-declaration-condition decl))
             (views:html
               (views:esc " | ")
               (:span :class "axiom-condition"
                      (views:html-representation condition)))))))

(defmethod views:html-representation ((decl erroneous-declaration) &optional id)
  (views:html
    (:span :id id
           (views:fmt "Error in \"~a\": ~a"
                      (leibniz-declaration-source decl)
                      (erroneous-declaration-condition decl)))))

(defmethod views:html-representation ((cdecls context-declarations) &optional id)
  (let ((origin (context-declarations-origin cdecls)))
    (loop until (typep origin 'origin)
          do (setf origin (context-declarations-origin origin)))
    (views:html
      (:span :id id
             (views:fmt "Declarations from page ~S in hyperbook ~S"
                        (origin-page origin)
                        (origin-hyperbook origin))))))

;;
;; Add a "copy source to clipboard" button to views
;;

(defmethod views:title-bar-action-buttons ((decl leibniz-declaration))
  (let ((source (leibniz.declarations:leibniz-declaration-source decl)))
    (views:action-button views/standard:*icon-copy*
                         (views:thunk (trivial-clipboard:text source)
                           nil)
                         "Copy source to clipboard")))

;;
;; Error view on erroneous declarations
;;

(views:defview views/standard:👀error-message (decl erroneous-declaration)
  (views/standard:👀error-message (erroneous-declaration-condition decl)))

;;
;; Page view on origin and import objects
;;

(views:defview views:👀content (origin origin)
  (when-let (page (hb:find-page (origin-hyperbook origin)
                                (origin-page origin)))
    (-> (views:👀content page)
      (views:rename :title "Page content" :priority 1))))

(views:defview views:👀content (decl import-declaration)
  (when-let (page (hb:find-page (import-declaration-hyperbook decl)
                                (import-declaration-page decl)))
    (-> (views:👀content page)
      (views:rename :title "Page content" :priority 1))))

;;
;; Declaration view on page objects
;;

(views:defview 👀declarations (page leibniz:leibniz-html-page)
  (when-let (cdecls (leibniz:declarations-of page))
    (-> cdecls
        views/standard:👀slots
        (views:rename :title "Declarations" :priority 3))))
