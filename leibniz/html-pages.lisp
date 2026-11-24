;;;; Rendering HTML pages containing Leibniz code
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package :leibniz.pages)

;;
;; Extract declarations from the DOM of a HTML page
;;

(defun extract-declarations (page)
  (let* ((hb-id (-> page hb:hyperbook-of hb:id-of))
         (page-id (-> page hb:id-of))
         (package "CL")
         (origin (make-instance 'origin :hyperbook hb-id :page page-id))
         (cdecls (make-instance 'context-declarations :origin (list page))))
    (labels ((parse-node (source parser-fn)
               (handler-case
                   (let ((parsed (funcall parser-fn source origin)))
                     ;; Perform normalization only for the error
                     ;; checks it includes.
                     (normalize parsed)
                     parsed)
                 (esrap:esrap-parse-error (c)
                   (setf (errors?-of cdecls) t)
                   (make-instance 'erroneous-declaration
                                  :source source
                                  :origin origin
                                  :condition c))
                 (normalization-error (c)
                   (setf (errors?-of cdecls) t)
                   (make-instance 'erroneous-declaration
                                  :source source
                                  :origin origin
                                  :condition c))))
             (process (node)
               (let ((tag (-> node plump:tag-name))
                     (text (-> node plump:text str:trim)))
                 (cond
                   ((equal tag "in-package")
                    (setf package text))
                   ((equal tag "leibniz-import")
                    (let ((origin (make-instance 'origin
                                                 :hyperbook hb-id
                                                 :page page-id))
                          (page-id* (plump:get-attribute node "page"))
                          (hb-id* (or (plump:get-attribute node "hyperbook")
                                      hb-id)))
                      (push (make-instance 'import-declaration
                                           :origin origin
                                           :hyperbook hb-id*
                                           :page page-id*)
                            (imports-of cdecls))))
                   ((equal tag "leibniz-builtin")
                    (push (parse-node text #'parse-builtin-declaration)
                          (builtins-of cdecls)))
                   ((equal tag "leibniz-sort")
                    (push (parse-node text #'parse-sort-declaration)
                          (sorts-of cdecls)))
                   ((equal tag "leibniz-subsort")
                    (push (parse-node text #'parse-subsort-declaration)
                          (subsorts-of cdecls)))
                   ((equal tag "leibniz-operator")
                    (push (parse-node text #'parse-op-declaration)
                          (ops-of cdecls)))
                   ((equal tag "leibniz-rule")
                    (push (parse-node text #'parse-rule-declaration)
                          (rules-of cdecls)))
                   ((equal tag "leibniz-equation")
                    (push (parse-node text #'parse-equation-declaration)
                          (equations-of cdecls)))
                   ((equal tag "leibniz-term")
                    (push (parse-node text #'parse-term-with-origin)
                          (terms-of page)))
                   (t nil))))
             (walk (node)
               (loop for child across (plump:children node)
                     do (when (plump:element-p child)
                          (unless (process child)
                            (walk child))))))
      (walk (hb:dom-of page))
      (macrolet ((reverse-list (symbol)
                   `(setf (,symbol cdecls)
                          (nreverse (,symbol cdecls)))))
        (reverse-list imports-of)
        (reverse-list builtins-of)
        (reverse-list sorts-of)
        (reverse-list subsorts-of)
        (reverse-list ops-of)
        (reverse-list rules-of)
        (reverse-list equations-of)))
    ;; If there are no declarations at all, return nil
    (when (or (imports-of cdecls)
              (builtins-of cdecls)
              (sorts-of cdecls)
              (subsorts-of cdecls)
              (ops-of cdecls)
              (rules-of cdecls)
              (equations-of cdecls))
      cdecls)))

;;
;; Customize the content view on HTML pages
;;

(defvar *leibniz-tags* nil)

(defvar *leibniz-html-page-assets*
  (make-instance 'hyperbook:html-page-assets
                 :inherit hyperdoc:*hyperdoc-html-page-assets*
                 :paths (list (cons "/leibniz/"
                                    (asdf:system-relative-pathname
                                     :leibniz
                                     "assets/leibniz/")))
                 :css '("/leibniz/css/leibniz.css")
                 :tag-dispatchers '*leibniz-tags*))

(defmethod hyperbook:html-page-assets-of ((hd leibniz-hyperdoc))
  *leibniz-html-page-assets*)

(defun render-element (element)
  (let* ((source (-> element plump:text str:trim))
         (page hb:*current-page*)
         (page-object (gethash source (page-objects-of page) source))
         (error? (or (typep page-object 'leibniz.declarations:erroneous-declaration)
                     (typep page-object 'error)))
         (tag (-> element plump:tag-name))
         (classes (-> element (plump:get-attribute "class")))
         (classes (if error?
                      (str:concat classes " leibniz-error")
                      classes)))
    (views:html
      (views:fmt "<~a title=\"~a\"" tag source)
      (when classes
        (views:fmt " class=\"~a\"" classes))
      (views:fmt ">")
      (if error?
          (views:object-ref page-object :display source)
          (views:object-ref page-object))
      (views:fmt "</~a>" tag))))

(plump:define-tag-dispatcher (leibniz-sort-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-sort"))

(plump:define-tag-printer leibniz-sort-tag (element)
  (render-element element)
  t)

(plump:define-tag-dispatcher (leibniz-subsort-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-subsort"))

(plump:define-tag-printer leibniz-subsort-tag (element)
  (render-element element)
  t)

(plump:define-tag-dispatcher (leibniz-operator-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-operator"))

(plump:define-tag-printer leibniz-operator-tag (element)
  (render-element element)
  t)

(plump:define-tag-dispatcher (leibniz-rule-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-rule"))

(plump:define-tag-printer leibniz-rule-tag (element)
  (render-element element)
  t)

(plump:define-tag-dispatcher (leibniz-equation-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-equation"))

(plump:define-tag-printer leibniz-equation-tag (element)
  (render-element element)
  t)

(plump:define-tag-dispatcher (leibniz-import-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-import"))

(plump:define-tag-printer leibniz-import-tag (element)
  (let* ((current-hb-id (-> hb:*current-hyperbook* hb:id-of))
         (page-id (plump:get-attribute element "page"))
         (hb-id (or (plump:get-attribute element "hyperbook")
                    current-hb-id))
         (page (hb:find-page hb-id page-id))
         (label (format nil "Page ~S in hyperbook ~S" page-id hb-id)))
    (views:html
      (:leibniz-import :title label
                       (cond
                         ((not page)
                          (views:html
                            (:span :class "leibniz-error"
                                   (views:esc label)
                                   (views:esc " not found"))))
                         ((context-exists? hb-id page-id)
                          (views:object-ref page))
                         (t
                          (views:html
                            (:span :class "leibniz-error"
                                   (views:object-ref page)))))
                       (unless (equal hb-id current-hb-id)
                         (views:html
                           (:small
                            (views:esc " (")
                            (views:object-ref (hb:hyperbook-of page))
                            (views:esc ")")))))))
  t)

(plump:define-tag-dispatcher (leibniz-builtin-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-builtin"))

(plump:define-tag-printer leibniz-builtin-tag (element)
  (views:html
    (:leibniz-builtin (views:esc (-> element plump:text str:trim))))
  t)

(plump:define-tag-dispatcher (leibniz-term-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-term"))

(plump:define-tag-printer leibniz-term-tag (element)
  (let* ((source (-> element plump:text str:trim))
         (page hb:*current-page*)
         (term (gethash source (page-objects-of page) source))
         (classes (-> element (plump:get-attribute "class")))
         (reduce? (-> element (plump:get-attribute "reduce")))
         (with-normal-form? (-> element (plump:get-attribute "with-normal-form"))))
    (views:html
      (views:fmt "<leibniz-term title=\"~a\"" source)
      (when classes
        (views:fmt " class=\"~a\"" classes))
      (views:fmt ">"))
    (if (typep term 'term)
      (views:html
         (cond
           (reduce? (views:object-ref (views:result-or-condition
                                        (leibniz.rewriting:reduce-term term))))
           (with-normal-form?
               (views:html
                 ;; There must be only one element inside <leibniz-term>,
                 ;; to which CSS adds a ::before element in case of
                 ;; class "block".
                 (:span
                  (views:object-ref term)
                  (views:esc " ⇒ ")
                  (views:object-ref (views:result-or-condition
                                      (leibniz.rewriting:reduce-term term))))))
           (t (views:object-ref term))))
      (views:html
        (views:object-ref term)))
    (views:html
      (views:str "</leibniz-term>")))
  t)
