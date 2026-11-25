;;;; Unparser
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.unparser)

;;
;; Print as Leibniz syntax
;;

(defgeneric print-leibniz-syntax (object stream)
  (:method ((object t) stream)
    (print-object object stream)))

(defmethod print-leibniz-syntax ((name op-name) stream)
  (write-string (identifier-of name) stream))

;;
;; For serializing a parse tree as Leibniz syntax, implement
;; the following generic functions.
;;

(defgeneric op-name (arg)
  (:documentation "Return the operator name of the parse tree object ARG,
or NIL if the parse tree object is not an operator term. This is used
by the infix unparser to decide whether it needs to wrap the arguments
to an infix operator term in parentheses."))

(defgeneric syntax-items (op-name args)
  (:documentation "Return a list of syntax items for an operator
term, given its OP-NAME and ARGS. The returned list can contain:
 - the op-name
 - *comma*, *space*
 - *left-parenthesis*, *right-parenthesis*
 - *left-bracket*, *right-bracket*
 - *subscript*, *un-subscript*
 - *superscript*, *un-superscript*
 - any element of ARGS.
The variables listed above are exported; their values are singletons
on which print-leibniz-syntax is defined."))

;;
;; Convert term-like trees into sequences of syntax items
;;

(defclass syntax-item ()
  ((string :initarg :string :type string)
   (html :initarg :html :initform nil :type (or null string))))

(defmethod print-leibniz-syntax ((item syntax-item) stream)
  (write-string (slot-value item 'string) stream))

(defmethod print-object ((item syntax-item) stream)
  (write-string (slot-value item 'string) stream))

(defmethod views:html-representation ((item syntax-item) &optional id)
  (declare (ignore id))
  (if-let (html (slot-value item 'html))
    (views:html (views:str html))
    (views:html (views:esc (slot-value item 'string)))))

(defvar *comma* (make-instance 'syntax-item :string ", "))
(defvar *space* (make-instance 'syntax-item :string " "))
(defvar *left-parenthesis* (make-instance 'syntax-item
                                          :string "("
                                          :html "<span class=\"avoid-break\">("))
(defvar *right-parenthesis* (make-instance 'syntax-item
                                           :string ")"
                                           :html ")</span>"))
(defvar *left-bracket* (make-instance 'syntax-item :string "["))
(defvar *right-bracket* (make-instance 'syntax-item :string "]"))
(defvar *subscript* (make-instance 'syntax-item
                                   :string "\\("
                                   :html "<sub>"))
(defvar *un-subscript* (make-instance 'syntax-item
                                      :string ")"
                                      :html "</sub>"))
(defvar *superscript* (make-instance 'syntax-item
                                     :string "^("
                                     :html "<sup>"))
(defvar *un-superscript* (make-instance 'syntax-item
                                        :string ")"
                                        :html "</sup>"))

(defun insert-commas (items)
  (loop for rest on items
        collect (first rest)
        unless (null (cdr rest))
          collect *comma*))

(defmethod syntax-items ((name prefix-op-name) args)
  `(,name
    ,*left-parenthesis*
    ,@(insert-commas args)
    ,*right-parenthesis*))

(defmethod syntax-items ((name noarg-op-name) args )
  (assert (null args))
  (list name))

(defmethod syntax-items ((name infix-op-name) args)
  (assert (equal 2 (length args)))
  (let* ((left-op-name (op-name (first args)))
         (left-parenthesize (and (typep left-op-name 'infix-op-name)
                                 (not (equalp left-op-name name))))
         (right-op-name (op-name (second args)))
         (right-parenthesize (typep right-op-name 'infix-op-name)))
    `(,@(when left-parenthesize `(,*left-parenthesis*))
      ,(first args)
      ,@(when left-parenthesize `(,*right-parenthesis*))
      ,*space* ,name ,*space*
      ,@(when right-parenthesize `(,*left-parenthesis*))
      ,(second args)
      ,@(when right-parenthesize `(,*right-parenthesis*)))))

(defmethod syntax-items ((name bracket-op-name) args)
  (assert (< 1 (length args)))
  (if (typep (op-name (first args)) 'infix-op-name)
      `(,*left-parenthesis* ,(first args) ,*right-parenthesis*
          ,*left-bracket* ,@(insert-commas (rest args)) ,*right-bracket*)
      `(,(first args)
          ,*left-bracket* ,@(insert-commas (rest args)) ,*right-bracket*)))

(defmethod syntax-items ((name subscript-op-name) args)
  (assert (< 1 (length args)))
  (if (or (typep (op-name (first args)) 'infix-op-name)
          (typep (op-name (first args)) 'subscript-op-name))
      `(,*left-parenthesis* ,(first args) ,*right-parenthesis*
          ,*subscript* ,@(insert-commas (rest args)) ,*un-subscript*)
      `(,(first args)
          ,*subscript* ,@(insert-commas (rest args)) ,*un-subscript*)))

(defmethod syntax-items ((name superscript-op-name) args)
  (assert (< 1 (length args)))
  (if (or (typep (op-name (first args)) 'infix-op-name)
          (typep (op-name (first args)) 'superscript-op-name))
      `(,*left-parenthesis* ,(first args) ,*right-parenthesis*
          ,*superscript* ,@(insert-commas (rest args)) ,*un-superscript*)
      `(,(first args)
          ,*superscript* ,@(insert-commas (rest args)) ,*un-superscript*)))

(defmethod syntax-items ((name tuple-op-name) args)
  (assert (< 1 (length args)))
  `(,*left-parenthesis*
    ,@(insert-commas args)
    ,*right-parenthesis*))

;;
;; A dynamic variable holding a list of variables for which
;; sorts have already been declared in the currently rendered
;; Leibniz data item.
;;

(defvar *vars-declared* nil)
