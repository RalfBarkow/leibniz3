;;;; Solve recurrence equations derived from the Lotka-Volterra equations
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz.examples.lv-recurrence-relations
  (:use #:cl
        #:leibniz
        #:leibniz.infrastructure
        #:leibniz.examples.recurrence-relations)
  (:import-from #:hyperdoc
                #:defexample)
  (:local-nicknames (#:td #:tabular-data)
                    (#:views #:html-inspector-views)
                    (#:plotly :html-inspector-views/plotly))
  (:export #:lv/euler-Δt-1/10
           #:lv/euler-Δt-1/20
           #:lv/euler-Δt-1/50))

(in-package #:leibniz.examples.lv-recurrence-relations)

(defclass lv-numerical-solution (td:data-frame) ())

(views:defview 👀population-time-series (data lv-numerical-solution)
  (plotly:plot-view
   (plotly:make-plot
    (loop for var in '("x≅e" "y≅e")
          collect (plotly:scatter
                    :x (td:column data "t")
                    :y (td:column data var)
                    :name var
                    :mode "lines")))
   :title "Time series"
   :priority 1))

(views:defview 👀population-phase-space (data lv-numerical-solution)
  (plotly:plot-view
   (plotly:make-plot
    (list (plotly:scatter
            :x (td:column data "x≅e")
            :y (td:column data "y≅e")
            :mode "lines")))
   :title "Phase space"
   :priority 2))

(defun solve-lv/euler (time-step nsteps)
  (declare (type rational time-step))
  (let* ((rr (make-recurrence-relations
              :context (find-context "leibniz-examples"
                                     "The Lotka-Volterra equations")
              :relations (list "lvx/euler" "lvy/euler" "time/euler")
              :substitutions (list (format nil "Δt ⇒ ~a" time-step))))
         (solution (solve-recurrence-relations rr nsteps)))
    (change-class solution 'lv-numerical-solution)))

(defexample lv/euler-Δt-1/10
  (solve-lv/euler 1/10 1000))

(defexample lv/euler-Δt-1/20
  (solve-lv/euler 1/20 2000))

(defexample lv/euler-Δt-1/50
  (solve-lv/euler 1/50 5000))
