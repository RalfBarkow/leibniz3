;;;; Plot functions defined by Leibniz terms
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz.examples.function-plots
  (:use #:cl
        #:leibniz
        #:leibniz.infrastructure)
  (:import-from #:leibniz.dsl
                #:term)
  (:import-from #:hyperdoc
                #:see #:page)
  (:import-from #:arrow-macros
                #:->)
  (:import-from #:serapeum
                #:dict)
  (:local-nicknames (#:td #:tabular-data)
                    (#:hb #:hyperbook)
                    (#:views #:html-inspector-views)
                    (#:plotly :html-inspector-views/plotly))
  (:export #:tabulate))

(in-package #:leibniz.examples.function-plots)

;;
;; A trivial subclass of
   (see (find-class 'td:data-frame))
;; serves as an anchor to attach plots.
;;

(defclass tabulated-function (td:data-frame) ())

;; Plot the function

(views:defview 👀plot (data tabulated-function)
  (let ((x-name  (first (td:column-names-of data)))
        (y-name  (second (td:column-names-of data))))
    (plotly:plot-view
     (plotly:make-plot
      (list (plotly:scatter
              :x (td:column data x-name)
              :y (td:column data y-name)
              :mode "markers"))
      (plotly:layout
        :xaxis (:title (:text x-name))
        :yaxis (:title (:text y-name))))
     :priority 1)))

;;
;; Make a plottable table from a term
;;

(defun tabulate (term* x-label x-values)
  (declare (type string term* x-label)
           (type list x-values))
  (let* ((context (find-context hb:*current-page*))
         (term (term context term*))
         (y-values (mapcar (lambda (x)
                             (apply-function term x)) x-values)))
    (-> (td:make-data-frame
         (list x-label term*)
         (list (coerce x-values 'vector)
               (coerce y-values 'vector))
         :metadata (dict :function term))
      (change-class 'tabulated-function))))

(defun apply-function (fn-term value)
  (value-of
   (leibniz.rewriting:reduce-term
    (leibniz.terms:make-op-term
     (context-of fn-term)
     (leibniz.names:name :bracket)
     (list fn-term (leibniz.terms:make-literal-term
                    (context-of fn-term)
                    value))))))
