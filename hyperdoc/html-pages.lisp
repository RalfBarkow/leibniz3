;;;; HTML pages containing Leibniz code
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package :leibniz)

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

(plump:define-tag-dispatcher (leibniz-sort-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-sort"))

(plump:define-tag-printer leibniz-sort-tag (element)
  (let ((text (-> element plump:text)))
    (views:html
      (:leibniz-sort :title text
                     (views:esc text))))
  t)

(plump:define-tag-dispatcher (leibniz-operator-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-operator"))

(plump:define-tag-printer leibniz-operator-tag (element)
  (let ((text (-> element plump:text)))
    (views:html
      (:leibniz-operator :title text
                         (views:esc text))))
  t)

(plump:define-tag-dispatcher (leibniz-rule-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-rule"))

(plump:define-tag-printer leibniz-rule-tag (element)
  (let ((text (-> element plump:text)))
    (views:html
      (:leibniz-rule :title text
                     (views:esc text))))
  t)

(plump:define-tag-dispatcher (leibniz-axiom-tag *leibniz-tags*) (name)
  (string-equal name "leibniz-axiom"))

(plump:define-tag-printer leibniz-axiom-tag (element)
  (let ((text (-> element plump:text)))
    (views:html
      (:leibniz-axiom :title text
                      (views:esc text))))
  t)
