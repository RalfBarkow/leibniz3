;;;; Solve recurrence equations derived from the Lotka-Volterra equations
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz.examples.lv-recurrence-relations
  (:use #:cl
        #:leibniz
        #:leibniz.infrastructure
        #:leibniz.examples.recurrence-relations)
  (:import-from #:hyperdoc
                #:see #:page)
  (:import-from #:arrow-macros
                #:-> #:-<> #:<>)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:td #:tabular-data)
                    (#:views #:html-inspector-views)
                    (#:plotly :html-inspector-views/plotly))
  (:export #:solve-lv/euler
           #:solve-lv/symplectic))

(in-package #:leibniz.examples.lv-recurrence-relations)

;;
;; A trivial subclass of
   (see (find-class 'td:data-frame))
;; serves as an anchor to attach plots.
;;

(defclass lv-numerical-solution (td:data-frame) ())

;; Plot the two population time series

(views:defview 👀population-time-series (data lv-numerical-solution)
  (plotly:plot-view
   (plotly:make-plot
    (loop for var in '("x≅" "y≅")
          for label in '("Rabbits" "Foxes")
          collect (plotly:scatter
                    :x (td:column data "t")
                    :y (td:column data var)
                    :name label
                    :mode "lines"))
    (plotly:layout
      :xaxis (:title (:text "Time"))
      :yaxis (:title (:text "Populations"))))
   :title "Time series"
   :priority 1))

;; Phase space plot

(views:defview 👀population-phase-space (data lv-numerical-solution)
  (plotly:plot-view
   (plotly:make-plot
    (list (plotly:scatter
            :x (td:column data "x≅")
            :y (td:column data "y≅")
            :mode "lines"
            :line (:color "green")))
    (plotly:layout
      :xaxis (:title (:text "Rabbits"))
      :yaxis (:title (:text "Foxes"))))
   :title "Phase space"
   :priority 2))

;; View of the relations with the corresponding Lisp code

(views:defview 👀relations (data lv-numerical-solution)
  (-<> data
    td:metadata-of
    (gethash :recurrence-relations <>)
    👀code
    (views:rename :title "Relations" :priority 3)))

;;
;; The functions called from
   (see (page "The Lotka-Volterra equations"))
;;

(defun solve-lv/euler (time-step nsteps)
  (declare (type rational time-step))
  (let* ((rr (make-recurrence-relations
              :context (find-context (hb:make-page-ref
                                      :hyperbook-id "leibniz-examples"
                                      :page-id "The Lotka-Volterra equations"))
              :relations (list "x/euler" "y/euler" "time")
              :substitutions (list (format nil "Δt ⇒ ~a" time-step))))
         (solution (solve-recurrence-relations rr nsteps)))
    (change-class solution 'lv-numerical-solution)))

(defun solve-lv/symplectic (time-step nsteps)
  (declare (type rational time-step))
  (let* ((rr (make-recurrence-relations
              :context (find-context (hb:make-page-ref
                                      :hyperbook-id "leibniz-examples"
                                      :page-id "The Lotka-Volterra equations"))
              :relations (list "x/symplectic" "y/symplectic" "time")
              :substitutions (list (format nil "Δt ⇒ ~a" time-step))))
         (solution (solve-recurrence-relations rr nsteps)))
    (change-class solution 'lv-numerical-solution)))
