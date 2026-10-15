;;;; Declarations used in context definitions
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.declarations)

;;
;; Structures for representing declarations
;;

;; Each declaration has a reference to its page of origin.
;; For an imported declaration, it points to the page
;; containing the import, and the origin slot points to
;; the origin of the imported declaration.

(defclass origin ()
  ((hyperbook :reader hyperbook-of :initarg :hyperbook
              :type string)
   (page :reader page-of :initarg :page
         :type string)
   (origin :reader origin-of :initarg :origin :initform nil
           :type (or null origin))))

(defmethod equal? ((a origin) (b origin))
  (and (equal (hyperbook-of a) (hyperbook-of b))
       (equal (page-of a) (page-of b))
       (equal? (origin-of a) (origin-of b))))

;; Can't use "declaration" because the symbol is in package CL
(defclass leibniz-declaration ()
  ((origin :accessor origin-of :initarg :origin :initform nil
           :type (or null origin))
   (source :accessor source-of :initarg :source :initform nil
           :type (or null string))))

;; Compare two declarations irrespective of the
;; slots "origin" and "source".

(defmethod equal? ((a leibniz-declaration) (b leibniz-declaration))
  (and (eq (class-of a) (class-of b))
       (loop for slot in (-> a class-of c2mop:class-slots)
             for slot-name = (c2mop:slot-definition-name slot)
             unless (or (member slot-name '(origin source))
                        (equal? (slot-value a slot-name)
                                (slot-value b slot-name)))
                 do (return nil)
             finally (return t))))

;; Add an origin object to the origin chain

(defun add-origin (declaration hyperbook-id page-id)
  (if (and hyperbook-id page-id)
    (let ((new-origin (make-instance 'origin
                                     :hyperbook hyperbook-id
                                     :page page-id
                                     :origin (origin-of declaration))))
      (clone-instance declaration :origin new-origin))
    declaration))

;; The concrete declaration classes

(defclass erroneous-declaration (leibniz-declaration)
  ((condition :reader condition-of :initarg :condition :type condition)))

(defclass import-declaration (leibniz-declaration)
  ((hyperbook :reader hyperbook-of :initarg :hyperbook :type string)
   (page :reader page-of :initarg :page :type string)))

(defclass builtin-declaration (leibniz-declaration)
  ((name :reader name-of :initarg :name :type string)))

(defclass sort-declaration (leibniz-declaration)
  ((name :reader name-of :initarg :name :type sort-name)))

(defclass subsort-declaration (leibniz-declaration)
  ((subsort :reader subsort-of :initarg :subsort :type sort-name)
   (supersort :reader supersort-of :initarg :supersort :type sort-name)))

(defclass op-declaration (leibniz-declaration)
  ((name :reader name-of :initarg :name :type op-name)
   (args :reader args-of :initarg :args :type list)
   (sorts :reader sorts-of :initarg :sorts :type list)))

;; Rules and equations can contain arbitrary terms.

(defclass term% () ())

(defclass op-term% (term%)
  ((op-name :reader op-name-of :initarg :op-name :type op-name)
   (args :reader args-of :initarg :args :initform nil :type list)))

(defmethod equal? ((a op-term%) (b op-term%))
  (and (eq (op-name-of a) (op-name-of b))
       (equal? (args-of a) (args-of b))))

(defclass var-term% (term%)
  ((var-name :reader var-name-of :initarg :var-name :type var-name)
   (sorts :reader sorts-of :initarg :sorts :initform nil :type list)))

(defmethod equal? ((a var-term%) (b var-term%))
  (and (eq (var-name-of a) (var-name-of b))
       (equal? (sorts-of a) (sorts-of b))))

(defclass literal-term% (term%)
  ((value :reader value-of :initarg :value :type (or number string))))

(defmethod equal? ((a literal-term%) (b literal-term%))
  (equal? (value-of a) (value-of b)))

(defclass function-term% (term%)
  ((symbol :reader symbol-of :initarg :symbol :type symbol)
   (var-names :reader var-names-of :initarg :var-names :type list)))

(defmethod equal? ((f1 function-term%) (f2 function-term%))
  (and (eq (symbol-of f1) (symbol-of f2))
       (equal? (var-names-of f1) (var-names-of f2))))

(defclass rule-declaration (leibniz-declaration)
  ((label :reader label-of :initarg :label
          :type list)
   (vars :reader vars-of :initarg :vars :initform nil
         :type list)
   (pattern :reader pattern-of :initarg :pattern 
            :type term%)
   (condition :reader condition-of :initarg :condition
              :type (or null term%))
   (replacement :reader replacement-of :initarg :replacement
                :type term%)))

(defclass equation-declaration (leibniz-declaration)
  ((label :reader label-of :initarg :label :initform nil :type (or null string))
   (vars :reader vars-of :initarg :vars :initform nil :type list)
   (left-pattern :reader left-pattern-of :initarg :left-pattern :type term%)
   (right-pattern :reader right-pattern-of :initarg :right-pattern :type term%)
   (condition :reader condition-of :initarg :condition :type (or null term%))))

;;
;; Context declarations are collections of all the declarations
;; retrieved from a HyperDoc page that defines a context.
;;

(defclass context-declarations ()
  ((origin :accessor origin-of :initarg :origin :initform nil
           :type list)
   (errors? :accessor errors?-of :initform nil :type boolean)
   (imports :accessor imports-of :initarg :imports :initform nil
            :type list)
   (builtins :accessor builtins-of :initarg :builtins :initform nil
             :type list)
   (sorts :accessor sorts-of :initarg :sorts :initform nil
          :type list)
   (subsorts :accessor subsorts-of :initarg :subsorts :initform nil
             :type list)
   (ops :accessor ops-of :initarg :ops :initform nil
        :type list)
   (rules :accessor rules-of :initarg :rules :initform nil
          :type list)
   (equations :accessor equations-of :initarg :equations :initform nil
              :type list)))

(defun assign-leibniz-objects-from-declarations (cdecls terms page-objects)
  (loop for decls in (list (sorts-of cdecls)
                           (subsorts-of cdecls)
                           (ops-of cdecls)
                           (rules-of cdecls)
                           (equations-of cdecls))
        do (loop for decl in decls
                 for source = (source-of decl)
                 do  (setf (gethash source page-objects) decl)))
  (loop for term in terms
        for source = (source-of term)
        do (setf (gethash source page-objects) term)))

;;
;; Terms in pages keep track of their origin, just like
;; a leibniz-declaration.
;;

(defclass term-with-origin (leibniz-declaration)
  ((term :reader term-of :initarg :term :type term%)))

;;
;; Text representations for declarations
;;

(defmethod op-name ((term op-term%))
  (op-name-of term))

(defmethod op-name ((term var-term%))
  (declare (ignore term))
  nil)

(defmethod op-name ((term literal-term%))
  (declare (ignore term))
  nil)

(defmethod op-name ((sort-name op-name))
  nil)

(defmethod print-object ((term op-term%) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term op-term%) stream)
  (loop for item in (syntax-items (op-name-of term) (args-of term))
        do (print-leibniz-syntax item stream)))

(defmethod print-object ((term var-term%) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term var-term%) stream)
  (print-leibniz-syntax (var-name-of term) stream)
  (loop for sort in (sorts-of term)
        do (write-string ":" stream)
           (print-leibniz-syntax sort stream)))

(defmethod print-object ((term literal-term%) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term literal-term%) stream)
  (print-leibniz-syntax (value-of term) stream))

(defmethod print-leibniz-syntax ((s string) stream)
  (print-object s stream))

(defmethod print-leibniz-syntax ((x number) stream)
  (print-object x stream))

(defmethod print-leibniz-syntax ((x double-float) stream)
  (write-string
   (cond
     ((float-features:float-nan-p x) "Nan")
     ((float-features:float-infinity-p x)
      (if (> 0 x)
          "Inf"
          "-Inf"))
     (t (str:replace-using
         (list "d" "e"
               "e0$" ""
               "\.0$" "."
               "\.0e" "e")
         (princ-to-string x)
         :regex t)))
   stream))

(defmethod print-object ((fn function-term%) stream)
  (print-leibniz-syntax fn stream))

(defmethod print-leibniz-syntax ((fn function-term%) stream)
  (format stream "Lisp:(~a ~{~a ~})"
          (str:downcase (symbol-name (symbol-of fn)))
          (var-names-of fn)))

(defmethod print-object ((decl erroneous-declaration) stream)
  (format stream "<~S: ~S>"
          (source-of decl)
          (condition-of decl)))

(defmethod print-leibniz-syntax ((decl sort-declaration) stream)
  (princ (name-of decl) stream))

(defmethod print-leibniz-syntax ((decl subsort-declaration) stream)
  (princ (subsort-of decl) stream)
  (write-string " ⊆ " stream)
  (princ (supersort-of decl) stream))

(defmethod print-leibniz-syntax ((decl op-declaration) stream)
  (loop for item in (syntax-items (name-of decl) (args-of decl))
        do (print-leibniz-syntax item stream))
  (loop for item in (sorts-of decl)
        do (write-string " : " stream)
           (print-leibniz-syntax item stream)))

(defmethod print-leibniz-syntax ((decl rule-declaration) stream)
  (when-let (label (label-of decl))
    (print-object (first label) stream)
    (when-let (index (second label))
      (write-string "[" stream)
      (print-object (second label) stream)
      (write-string "]" stream))
    (write-string ": " stream))
  (loop for var in (vars-of decl)
        do (print-leibniz-syntax var stream)
           (write-string ", " stream))
  (print-leibniz-syntax (pattern-of decl) stream)
  (write-string " ⇒ " stream)
  (print-leibniz-syntax (replacement-of decl) stream)
  (when-let (condition (condition-of decl))
    (write-string " | " stream)
    (print-leibniz-syntax condition stream)))

(defmethod print-leibniz-syntax ((decl equation-declaration) stream)
  (when-let (label (label-of decl))
    (print-object label stream)
    (write-string ": " stream))
  (loop for var in (vars-of decl)
        do (print-leibniz-syntax var stream)
           (write-string ", " stream))
  (print-leibniz-syntax (left-pattern-of decl) stream)
  (write-string " = " stream)
  (print-leibniz-syntax (right-pattern-of decl) stream)
  (when-let (condition (condition-of decl))
    (write-string " | " stream)
    (print-leibniz-syntax condition stream)))

(defmethod print-object ((cdecls context-declarations) stream)
  (let ((origin (alexandria:lastcar (origin-of cdecls))))
    (if (typep origin 'leibniz:leibniz-html-page)
        (format stream "#<context-declarations :hyperbook ~S :page ~S>"
                (-> origin hb:hyperbook-of hb:id-of)
                (-> origin hb:id-of))
        (write-string "#<context-declarations>" stream))))

(defmethod print-object ((term term-with-origin) stream)
  (print-leibniz-syntax term stream))

(defmethod print-leibniz-syntax ((term term-with-origin) stream)
  (print-leibniz-syntax (term-of term) stream))

;;
;; print-object is print-leibniz-syntax for all declarations
;;

(defmethod print-object ((decl leibniz-declaration) stream)
  (print-leibniz-syntax decl stream))

;; except for "import" and "builtin", which have no syntax:

(defmethod print-object ((decl import-declaration) stream)
  (format stream "#<import :hyperbook ~s :page ~s>"
          (hyperbook-of decl)
          (page-of decl)))

;; nicer print representation for origin objects

(defmethod print-object ((origin origin) stream)
  (format stream "#<origin :hyperbook ~s :page ~s>"
          (hyperbook-of origin)
          (page-of origin)))

(defmethod print-object ((decl builtin-declaration) stream)
  (format stream "#<builtin ~s>" (name-of decl)))

;;
;; HTML representations for declarations
;;

(defmethod views:html-representation ((name op-name) &optional id)
  (declare (ignore id))
  (views:html
    (views:esc (identifier-of name))))

(defmethod views:html-representation ((term op-term%) &optional id)
  (if id
      (views:html
        (:span :id id
               (raw-term-as-html term)))
      (raw-term-as-html term)))

(defun raw-term-as-html (term)
  (loop for item in (syntax-items (op-name-of term) (args-of term))
        do (views:html
             (views:html-representation item))))

(defmethod views:html-representation ((name var-name) &optional id)
  (views:html
    (:span :class "var" :id id (views:esc (identifier-of name)))))

(defmethod views:html-representation ((term var-term%) &optional id)
  (views:html
    (:span :id id
           (views:html-representation (var-name-of term))
           (loop for sort in (sorts-of term)
                 do (views:html
                      (views:esc ":")
                      (views:html-representation sort))))))

(defmethod views:html-representation ((term literal-term%) &optional id)
  (let ((value-str (-> term value-of princ-to-string)))
    (views:html
      (:span :class "literal" :id id (views:esc value-str)))))

(defmethod views:html-representation ((fn function-term%) &optional id)
  (views:html
    (:span :id id :class "function"
           (views:esc "Lisp:(")
           (views:esc (str:downcase (symbol-name (symbol-of fn))))
           (loop for v in (var-names-of fn)
                 do (views:esc " ")
                    (views:html
                      (:span :class "var" (views:esc (identifier-of v)))))
           (views:esc ")"))))

(defmethod views:html-representation ((name sort-name) &optional id)
  (views:html
    (:span :class "var" :id id (views:esc (identifier-of name)))))

(defmethod views:html-representation ((decl sort-declaration) &optional id)
  (views:html
    (:span :id id
           (views:html-representation (name-of decl)))))

(defmethod views:html-representation ((decl subsort-declaration) &optional id)
  (let ((subsort (-> decl subsort-of identifier-of))
        (supersort (-> decl supersort-of identifier-of)))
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
           (loop for item in (syntax-items (name-of decl)
                                           (wrap-sorts (args-of decl)))
                 do (views:html-representation item))
           (loop for item in (-> decl sorts-of wrap-sorts)
                 do (views:esc " : ")
                    (views:html-representation item)))))

(defmethod views:html-representation ((decl rule-declaration) &optional id)
  (views:html
    (:span :class "rule" :id id
           (when-let (label (label-of decl))
             (views:html
               (:span :class "rule-label"
                      (views:esc (first label))
                      (when-let (index (second label))
                        (views:esc "[")
                        (views:html-representation (second label))
                        (views:esc "]"))
                      (views:esc ": "))))
           (loop for var in (vars-of decl)
                 do (views:html
                      (:span :class "var-decl"
                             (views:html-representation var))
                      (views:esc ", ")))
           (views:html
             (:span :class "rule-pattern"
                    (views:html-representation (pattern-of decl)))
             (views:esc " ⇒ ")
             (:span :class "rule-replacement"
                    (views:html-representation (replacement-of decl))))
           (when-let (condition (condition-of decl))
             (views:html
               (views:esc " | ")
               (:span :class "rule-condition"
                      (views:html-representation condition)))))))

(defmethod views:html-representation ((decl equation-declaration) &optional id)
  (views:html
    (:span :class "equation" :id id
           (when-let (label (label-of decl))
             (views:html
               (:span :class "equation-label"
                      (views:esc label)
                      (views:esc ": "))))
           (loop for var in (vars-of decl)
                 do (views:html
                      (:span :class "var-decl"
                             (views:html-representation var))
                      (views:esc ", ")))
           (views:html
             (:span :class "equation-left-pattern"
                    (views:html-representation (left-pattern-of decl)))
             (views:esc " = ")
             (:span :class "equation-right-pattern"
                    (views:html-representation (right-pattern-of decl))))
           (when-let (condition (condition-of decl))
             (views:html
               (views:esc " | ")
               (:span :class "equation-condition"
                      (views:html-representation condition)))))))

(defmethod views:html-representation ((decl erroneous-declaration) &optional id)
  (views:html
    (:span :id id
           (views:fmt "Error in \"~a\": ~a"
                      (source-of decl)
                      (condition-of decl)))))

(defmethod views:html-representation ((cdecls context-declarations) &optional id)
  (let ((origin (alexandria:lastcar (origin-of cdecls))))
    (views:html
      (:span :id id
             (if (typep origin 'leibniz:leibniz-html-page)
                 (views:fmt "Declarations from page ~s"
                            (-> origin hb:title-of))
                 (views:fmt "Declarations"))))))

;;
;; Add a "copy source to clipboard" button to views
;;

(defmethod views:title-bar-action-buttons ((decl leibniz-declaration))
  (let ((source (leibniz.declarations:source-of decl)))
    (views:action-button views/standard:*icon-copy*
                         (views:thunk (trivial-clipboard:text source)
                           nil)
                         "Copy source to clipboard")))

;;
;; Error view on erroneous declarations
;;

(views:defview views/standard:👀error-message (decl erroneous-declaration)
  (views/standard:👀error-message (condition-of decl)))

;;
;; Page view on origin and import objects
;;

(views:defview views:👀content (origin origin)
  (when-let (page (hb:find-page (hyperbook-of origin)
                                (page-of origin)))
    (-> (views:👀content page)
      (views:rename :title "Page content" :priority 1))))

(views:defview views:👀content (decl import-declaration)
  (when-let (page (hb:find-page (hyperbook-of decl)
                                (page-of decl)))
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
