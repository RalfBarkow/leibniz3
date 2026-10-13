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
  ;; Within a sort graph, there cannot be two kind objects
  ;; with the same elements, by construction.
  (eq a b))

(defmethod print-object ((k kind) stream)
  (format stream "[~{~a~^, ~}]" (topsorts (sort-graph-of k) k)))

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

(defmethod sort-graph-of ((sort-graph sort-graph))
  sort-graph)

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

(defun kinds (sg)
  (-> sg kinds-of alexandria:hash-table-values remove-duplicates))

(defun direct-subsorts (sg sort)
  (gethash sort (subsorts-of sg)))

(defun direct-supersorts (sg sort)
  (gethash sort (supersorts-of sg)))

(defun subsort-relations (sg)
  (loop for sub being the hash-keys 
          using (hash-value supers) of (supersorts-of sg)
        append (mapcar #'(lambda (s) (cons sub s)) supers)))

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
;; Print and HTML representations
;;

(defmethod print-object ((sort-graph sort-graph) stream)
  (format stream "#<sort-graph ~{~a~^ ~}>" (kinds sort-graph)))

;;
;; Sorts in the context of their sort graph
;;

(defclass sort-in-sort-graph ()
  ((sort :reader sort-of :initarg :sort :type sort-name)
   (sort-graph :reader sort-graph-of :initarg :sort-graph :type sort-graph)))

(defclass subsort-in-sort-graph ()
  ((subsort :reader subsort-of :initarg :subsort :type sort-name)
   (supersort :reader supersort-of :initarg :supersort :type sort-name)
   (sort-graph :reader sort-graph-of :initarg :sort-graph :type sort-graph)))

(defmethod print-object ((sort sort-in-sort-graph) stream)
  (print-object (sort-of sort) stream))

(defmethod print-object ((ss subsort-in-sort-graph) stream)
  (print-object (subsort-of ss) stream)
  (write-string " ⊆ " stream)
  (print-object (supersort-of ss) stream))

(defmethod views:html-representation ((sort sort-in-sort-graph) &optional id)
  (views:html-representation (sort-of sort) id))

(defmethod views:html-representation ((ss subsort-in-sort-graph) &optional id)
  (views:html-representation (subsort-of ss) id)
  (views:html (views:esc " ⊆ "))
  (views:html-representation (subsort-of ss) id))

;;
;; Graphviz views
;;

(views:defview 👀sort-graph (sg sort-graph)
  (views:graphviz-view (views:thunk (dot-graph sg))
                       :engine "dot"
                       :title "Graph"
                       :priority 1))

(views:defview 👀sort-graph (sort sort-in-sort-graph)
  (let ((sg (sort-graph-of sort))
        (s (sort-of sort)))
    (views:graphviz-view (views:thunk
                           (dot-graph sg
                                      :subset (elements-of (kind sg s))
                                      :highlight (list s)))
                         :engine "dot"
                         :title "Graph"
                         :priority 1)))

(views:defview 👀sort-graph (ss subsort-in-sort-graph)
  (let ((sg (sort-graph-of ss))
        (sub (subsort-of ss))
        (super (supersort-of ss)))
    (views:graphviz-view (views:thunk
                           (dot-graph sg
                                      :subset (elements-of (kind sg sub))
                                      :highlight (list sub super)))
                         :engine "dot"
                         :title "Graph"
                         :priority 1)))

(defun dot-graph (sg &key subset highlight)
  (let* ((nodes (or subset (sorts sg)))
         (edges (remove-if-not #'(lambda (pair)
                                   (and (member (car pair) nodes)
                                        (member (cdr pair) nodes)))
                               (subsort-relations sg)))
         (ids (html-id-table nodes sg))
         (layers (sort-layers sg))
         (n-layers (loop for n being the hash-key of layers
                         maximize n)))
    (flet ((subgraph (layer nodes)
             `(:subgraph ,(format nil "cluster_~d" layer)
                         (= :color :white)
                         ,@(loop for node in nodes
                                 for highlight-attr = (and (member node highlight)
                                                           '((:style :filled)
                                                             (:fillcolor :lightgrey)))
                                 collect `(,(gethash node ids)
                                           (:label ,(princ-to-string node))
                                           (:shape :box)
                                           ,@highlight-attr))))
           (edge (e)
             `(:-> ()
                ,(gethash (car e) ids)
                ,(gethash (cdr e) ids))))
      `(:digraph nil
                 (= :rankdir "BT")
                 ,@(loop for l from 1 to n-layers
                         collect (subgraph l (intersection (gethash l layers)
                                                           nodes)))
                 ,@(mapcar #'edge edges)))))

(defun sort-layers (sg)
  (let ((layer (make-hash-table :test #'eq))
        (nodes (make-hash-table :test #'eql)))
    (flet ((compute-layer (s)
             (setf (gethash s layer)
                   (1+ (loop for ss in (direct-subsorts sg s)
                             maximize (gethash ss layer))))))
      (traverse-sorts-upwards sg #'compute-layer))
    (loop for node in (sorts sg)
          do (let ((l (gethash node layer)))
               (push node (gethash l nodes))))
    nodes))

(defun html-id-table (nodes sort-graph)
  (let ((ids (make-hash-table :test #'eq)))
    (loop for node in nodes
          do (setf (gethash node ids)
                   (views:inspect-id (make-instance 'sort-in-sort-graph
                                                    :sort node
                                                    :sort-graph sort-graph))))
    ids))
