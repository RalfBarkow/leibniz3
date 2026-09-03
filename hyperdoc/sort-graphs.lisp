;;;; Sorts and sort graphs
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.sorts)

;;
;; Sorts are represented by instances of leibniz.names:sort-name,
;; which are interned and can therefore be compared using #'eq.
;;
;; Kinds are sets of sorts that are the nodes of a connected
;; component of the sort graph.
;;
;; Sort graphs combine data precomputed from sort and subsort
;; declarations for efficient lookup.
;;

(defclass kind ()
  ((sort-graph :reader sort-graph-of :initarg :sort-graph)
   (elements :accessor elements-of :initarg :elements :type list)))

(defmethod equal? ((a kind) (b kind))
  ;; Two sets are equal if no element is a member of
  ;; only one of them.
  (null (set-exclusive-or (elements-of a)
                          (elements-of b)
                          :test #'eq)))

(defmethod print-object ((k kind) stream)
  (format stream "#<kind ~{~a~^, ~}>" (topsorts (sort-graph-of k) k)))

(defclass sort-graph ()
  ;; The two maps "subsorts" and "supersorts" are equivalent and
  ;; any one can be derived from the other. Both are stored for
  ;; lookup efficiency.
  ((subsorts :reader subsorts-of :initform (make-hash-table :test #'eq)
             :documentation "Maps sorts to their direct subsorts.")
   (supersorts :reader supersorts-of :initform (make-hash-table :test #'eq)
               :documentation "Maps sorts to their direct supersorts.")
   ;; The map "kinds" can be derived from "subsorts" or "supersorts"
   ;; as well.
   (kinds :reader kinds-of :initform (make-hash-table :test #'eq)
          :documentation "Maps sorts to their kinds.")))

(defmethod equal? ((a sort-graph) (b sort-graph))
  ;; Assuming the sort graph has been correctly constructed, comparing
  ;; "subsorts" is sufficient.
  (equalp (subsorts-of a) (subsorts-of b)))

;;
;; Sort graph construction
;;

(defun add-sort (sg sort)
  (declare (type sort-graph sg) (type sort-name sort))
  (unless (has-sort? sg sort)
    (setf (gethash sort (subsorts-of sg))
          nil)
    (setf (gethash sort (supersorts-of sg))
          nil)
    (setf (gethash sort (kinds-of sg))
          (make-instance 'kind :sort-graph sg :elements (list sort))))
  sg)

(defun merge-kinds (a b)
  (declare (type kind a b))
  (let ((el-a (elements-of a))
        (el-b (elements-of b))
        (sg-a (sort-graph-of a))
        (sg-b (sort-graph-of b)))
    (assert (eq sg-a sg-b))
    (make-instance 'kind :sort-graph sg-a
                         :elements (union el-a el-b :test #'eq))))

(defun add-subsort-relation (sg sub super)
  (declare (type sort-graph sg) (type sort-name sub super))
  (add-sort sg sub)
  (unless (eq sub super)
    (add-sort sg super)
    (when (is-subsort? sg super sub)
      (error 'cycle-in-subsort-relations :subsort sub :supersort super))
    (pushnew sub (gethash super (subsorts-of sg))
             :test #'eq)
    (pushnew super (gethash sub (supersorts-of sg))
             :test #'eq)
    (let ((merged-kind (merge-kinds (gethash sub (kinds-of sg))
                                    (gethash super (kinds-of sg)))))
      (loop for s in (elements-of merged-kind)
            do (setf (gethash s (kinds-of sg)) merged-kind))))
  sg)

(define-condition cycle-in-subsort-relations (error)
  ((subsort :reader subsort-of :initarg subsort :type sort-name)
   (supersort :reader supersort-of :initarg supersort :type sort-name)))

(defun make-sort-graph (sort-declarations subsort-declarations)
  (let ((sg (make-instance 'sort-graph)))
    (loop for sort-decl in sort-declarations
          for sort = (name-of sort-decl)
          do (add-sort sg sort))
    (loop for subsort-decl in subsort-declarations
          for subsort = (subsort-of subsort-decl)
          for supersort = (supersort-of subsort-decl)
          do (add-sort sg subsort)
             (add-sort sg supersort)
             (add-subsort-relation sg subsort supersort))
    sg))

;;
;; Lookup functions
;;

(defun sorts (sg)
  (alexandria:hash-table-keys (subsorts-of sg)))

(defun direct-subsorts (sg sort)
  (gethash sort (subsorts-of sg)))

(defun direct-supersorts (sg sort)
  (gethash sort (supersorts-of sg)))

(defun kind (sg sort)
  (gethash sort (kinds-of sg)))

(defun has-sort? (sg sort)
  (declare (type sort-graph sg) (type sort-name sort))
  (nth-value 1 (gethash sort (subsorts-of sg))))

(defun assert-has-sort (sg sort)
  (declare (type sort-graph sg) (type sort-name sort))
  (assert (has-sort? sg sort)))

;;
;; Graph traversal
;;

(defun traverse-subsorts-depth-first (sg sort fn)
  (let (done)
    (labels ((traverse (s)
               (loop for ss in (direct-subsorts sg s)
                     unless (member ss done)
                       do (funcall fn ss)
                          (push ss done)
                          (traverse ss))))
      (traverse sort))))

(defun traverse-subsorts-upwards (sg sort fn)
  (let (done)
    (labels ((traverse (s)
               (loop for ss in (direct-subsorts sg s)
                     do (traverse ss)
                        (unless (member ss done)
                          (funcall fn ss)
                          (push ss done)))))
      (traverse sort))))

(defun traverse-sorts-upwards (sg fn)
  (declare (type sort-graph sg))
  (let (done)
    (labels ((traverse (s)
               (loop for ss in (direct-subsorts sg s)
                     do (traverse ss)
                        (unless (member ss done)
                          (funcall fn ss)
                          (push ss done)))))
      (loop for s in (topsorts sg)
            do (traverse s)
               (unless (member s done)
                 (funcall fn s)
                 (push s done))))))

(defun is-subsort? (sg sub super)
  (declare (type sort-graph sg) (type sort-name sub super))
  (or (eq sub super)
      (let ((ss (gethash super (subsorts-of sg))))
        (or (member sub ss)
            (loop for s in ss
                  when (is-subsort? sg sub s)
                    return t
                  finally (return nil))))))

(defun subsorts (sg sort)
  (declare (type sort-graph sg) (type sort-name sort))
  (loop for ss in (direct-subsorts sg sort)
        append (cons ss (subsorts sg ss))))

(defun supersorts (sg sort)
  (declare (type sort-graph sg) (type sort-name sort))
  (loop for ss in (direct-supersorts sg sort)
        append (cons ss (supersorts sg ss))))

(defun topsorts (sg &optional kind)
  (declare (type sort-graph sg) (type (or null kind) kind))
  (let ((sorts (if kind
                   (elements-of kind)
                   (sorts sg))))
    (remove-if #'(lambda (s)
                   (direct-supersorts sg s))
               sorts)))

;;
;; Graphviz view
;;

(views:defview 👀sort-graph (sg sort-graph)
  (views:graphviz-view (views:thunk (dot-graph sg))
                       :engine "dot"
                       :title "Graph"
                       :priority 1))

(defun dot-graph (sg)
  (let* ((nodes (alexandria:hash-table-keys (subsorts-of sg)))
         (layers (dependency-layers nodes #'(lambda (node) (subsorts sg node)))))
    layers))

(defun dependency-layers (nodes subsort-fn)
  (let ((layers (fset:empty-map nil)))
    (labels ((find-layer (node)
               (or (fset:@ layers node)
                   (let ((layer (compute-layer node)))
                     (fset:includef layers node layer)
                     layer)))
             (compute-layer (node)
               (+ 1
                  (reduce #'max
                          (funcall subsort-fn node)
                          :key #'find-layer
                          :initial-value 0))))
      (dolist (node nodes)
        (find-layer node))
      layers)))

;; (defun dot-graph-from-edges (edges)
;;   (let* ((ids (node-ids edges))
;;          (layers (image-system-layer *image*))
;;          (used-layers (->> ids fset:domain (fset:image layers))))
;;     (flet ((subgraph (layer)
;;              (let ((cluster (fset:filter #'(lambda (s-i)
;;                                              (= layer (fset:lookup layers
;;                                                                    (car s-i))))
;;                                          (fset:convert 'fset:set ids))))
;;                `(:subgraph ,(format nil "cluster_~d" layer)
;;                            (= :color :white)
;;                            ,@(fset:convert 'list
;;                                            (fset:image #'(lambda (s-i)
;;                                                            `(,(cdr s-i)
;;                                                              (:label ,(component-name (car s-i)))
;;                                                              (:shape :box)))
;;                                                        cluster))))))
;;       `(:digraph nil
;;                  ,@(fset:convert 'list
;;                                  (fset:image #'subgraph used-layers))
;;                  ,@(fset:convert 'list
;;                                  (fset:image #'(lambda (e)
;;                                                  `(:-> ()
;;                                                       ,(fset:lookup ids (first e))
;;                                                       ,(fset:lookup ids (second e))))
;;                                              edges))))))
