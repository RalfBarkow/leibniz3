;;;; Sorts and sort graphs
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.sorts)

;;
;; Sorts are named by instances of leibniz.names:sort-name,
;; which are interned and can therefore be compared using #'eq.
;; Outside of a sort graph, sorts are represented by a name
;; plus a reference to the sort graph.
;;
;; Kinds are sets of sorts that are the nodes of a connected
;; component of the sort graph.
;;
;; Sort graphs combine data precomputed from sort and subsort
;; declarations for efficient lookup.
;;

(defclass sort ()
  ((name :reader name-of :initarg :name :type sort-name)
   (context :reader context-of :initarg :context :type sort-graph)))

(defmethod equal? ((a sort) (b sort))
  ;; Within a sort graph, sorts are unique.
  (eq a b))

(defmethod print-object ((s sort) stream)
  (print-object (name-of s) stream))

(defmethod op-name ((s sort))
  nil)

(defclass kind ()
  ((sorts :accessor sorts-of :initarg :sorts :type list)
   (context :reader context-of :initarg :context :type sort-graph)))

(defmethod equal? ((a kind) (b kind))
  ;; Within a sort graph, there cannot be two kind objects
  ;; with the same elements, by construction.
  (eq a b))

(defmethod print-object ((k kind) stream)
  (format stream "[~{~a~^, ~}]" (topsorts k)))

(defclass sort-graph ()
  ((sorts :reader sorts-of :initform (make-hash-table :test #'eq))
   ;; The two maps "subsorts" and "supersorts" are equivalent and
   ;; any one can be derived from the other. Both are stored for
   ;; lookup efficiency.
   (subsorts :reader subsorts-of :initform (make-hash-table :test #'eq)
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

(defun add-sort (sg sort-name)
  (declare (type sort-graph sg) (type sort-name sort-name))
  (unless (gethash sort-name (sorts-of sg))
    (let ((sort (make-instance 'sort
                               :name sort-name
                               :context sg)))
      (setf (gethash sort-name (sorts-of sg))
            sort)
      (setf (gethash sort (subsorts-of sg))
            nil)
      (setf (gethash sort (supersorts-of sg))
            nil)
      (setf (gethash sort (kinds-of sg))
            (make-instance 'kind
                           :context sg
                           :sorts (list sort)))))
  sg)

(defun merge-kinds (a b)
  (declare (type kind a b))
  (let ((el-a (sorts-of a))
        (el-b (sorts-of b))
        (c-a (context-of a))
        (c-b (context-of b)))
    (assert (eq c-a c-b))
    (make-instance 'kind :context c-a
                         :sorts (union el-a el-b :test #'eq))))

(defun add-subsort-relation (sg sub super)
  (declare (type sort-graph sg) (type sort-name sub super))
  (add-sort sg sub)
  (unless (eq sub super)
    (add-sort sg super)
    (let ((sub (gethash sub (sorts-of sg)))
          (super (gethash super (sorts-of sg))))
      (when (is-subsort? super sub)
        (error 'cycle-in-subsort-relations :subsort sub :supersort super))
      (pushnew sub (gethash super (subsorts-of sg))
               :test #'eq)
      (pushnew super (gethash sub (supersorts-of sg))
               :test #'eq)
      (let ((merged-kind (merge-kinds (gethash sub (kinds-of sg))
                                      (gethash super (kinds-of sg)))))
        (loop for s in (sorts-of merged-kind)
              do (setf (gethash s (kinds-of sg)) merged-kind)))))
  sg)

(define-condition cycle-in-subsort-relations (error)
  ((subsort :reader subsort-of :initarg subsort :type sort)
   (supersort :reader supersort-of :initarg supersort :type sort)))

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
;; Make a deep copy of a sort graph
;;

(defun copy-sort-graph (sg)
  (declare (type sort-graph sg))
  (let ((new (make-instance 'sort-graph)))
    (loop for sort-name being the hash-keys of (sorts-of sg)
          do (add-sort new sort-name))
    (loop for subsort being the hash-keys of (supersorts-of sg)
          using (hash-value supersorts)
          do (loop for supersort in supersorts
                   do (add-subsort-relation new
                                            (name-of subsort)
                                            (name-of supersort))))
    new))

;;
;; Lookup functions
;;

(defun sorts (sg)
  (alexandria:hash-table-values (sorts-of sg)))

(defun kinds (sg)
  (-> sg kinds-of alexandria:hash-table-values remove-duplicates))

(defgeneric sort (sg name))

(defmethod sort (sg (name sort-name))
  (gethash name (sorts-of sg)))

(defmethod sort (sg (name string))
  (sort sg (name :sort name)))

(defun direct-subsorts (sort)
  (gethash sort (subsorts-of (context-of sort))))

(defun direct-supersorts (sort)
  (gethash sort (supersorts-of (context-of sort))))

(defun subsort-relations (sg)
  (loop for sub being the hash-keys 
          using (hash-value supers) of (supersorts-of sg)
        append (mapcar #'(lambda (s) (cons sub s)) supers)))

(defgeneric kind (sort-or-kind)
  (:method ((sort sort))
    (gethash sort (kinds-of (context-of sort))))
  (:method ((kind kind))
    kind))

;;
;; Graph traversal
;;

(defun traverse-subsorts-depth-first (sort fn)
  (declare (type sort sort))
  (let (done)
    (labels ((traverse (s)
               (loop for ss in (direct-subsorts s)
                     unless (member ss done)
                       do (funcall fn ss)
                          (push ss done)
                          (traverse ss))))
      (traverse sort))))

(defun traverse-subsorts-upwards (sort fn)
  (declare (type sort sort))
  (let (done)
    (labels ((traverse (s)
               (loop for ss in (direct-subsorts s)
                     do (traverse ss)
                        (unless (member ss done)
                          (funcall fn ss)
                          (push ss done)))))
      (traverse sort))))

(defun traverse-sorts-upwards (sg fn)
  (declare (type sort-graph sg))
  (let (done)
    (labels ((traverse (s)
               (loop for ss in (direct-subsorts s)
                     do (traverse ss)
                        (unless (member ss done)
                          (funcall fn ss)
                          (push ss done)))))
      (loop for s in (topsorts sg)
            do (traverse s)
               (unless (member s done)
                 (funcall fn s)
                 (push s done))))))

(defgeneric is-subsort? (sub super))

(defmethod is-subsort? ((sub sort) (super sort))
  (declare (type sort sub super))
  (let ((sg (context-of sub)))
    (assert (eq sg (context-of super)))
    (or (eq sub super)
        (let ((ss (gethash super (subsorts-of sg))))
          (or (member sub ss)
              (loop for s in ss
                    when (is-subsort? sub s)
                      return t
                    finally (return nil)))))))

(defmethod is-subsort? ((sub sort) (super kind))
  (eq (kind sub) super))

(defmethod is-subsort? ((sub kind) super)
  (eq sub super))

(defun subsorts (sort)
  (declare (type sort sort))
  (loop for ss in (direct-subsorts sort)
        append (cons ss (subsorts ss))))

(defun supersorts (sort)
  (declare (type sort sort))
  (loop for ss in (direct-supersorts sort)
        append (cons ss (supersorts ss))))

(defgeneric topsorts (item))

(defmethod topsorts ((sg sort-graph))
  (remove-if #'direct-supersorts (sorts sg)))

(defmethod topsorts ((kind kind))
  (remove-if #'direct-supersorts (sorts-of kind)))

;;
;; Print and HTML representations
;;

(defmethod print-object ((sort-graph sort-graph) stream)
  (format stream "#<sort-graph ~{~a~^ ~}>" (kinds sort-graph)))

;;
;; Subsort relation
;;

(defclass subsort ()
  ((subsort :reader subsort-of :initarg :subsort :type sort)
   (supersort :reader supersort-of :initarg :supersort :type sort)))

(defmethod print-object ((ss subsort) stream)
  (print-object (subsort-of ss) stream)
  (write-string " ⊆ " stream)
  (print-object (supersort-of ss) stream))

(defmethod views:html-representation ((ss subsort) &optional id)
  (views:html-representation (subsort-of ss) id)
  (views:html (views:esc " ⊆ "))
  (views:html-representation (subsort-of ss) id))

;;
;; Sort graph views
;;

(views:defview 👀sort-graph (sg sort-graph)
  (views:graphviz-view (views:thunk (dot-graph sg))
                       :engine "dot"
                       :title "Graph"
                       :priority 1))

(views:defview 👀sort-graph (sort sort)
  (views:graphviz-view (views:thunk
                         (dot-graph (context-of sort)
                                    :subset (sorts-of (kind sort))
                                    :highlight (list sort)))
                       :engine "dot"
                       :title "Graph"
                       :priority 1))

(views:defview 👀sort-graph (ss subsort)
  (let ((sub (subsort-of ss))
        (super (supersort-of ss)))
    (views:graphviz-view (views:thunk
                           (dot-graph (context-of sub)
                                      :subset (sorts-of (kind sub))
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
         (ids (html-id-table nodes))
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
                   (1+ (loop for ss in (direct-subsorts s)
                             maximize (gethash ss layer))))))
      (traverse-sorts-upwards sg #'compute-layer))
    (loop for node in (sorts sg)
          do (let ((l (gethash node layer)))
               (push node (gethash l nodes))))
    nodes))

(defun html-id-table (nodes)
  (let ((ids (make-hash-table :test #'eq)))
    (loop for node in nodes
          do (setf (gethash node ids)
                   (views:inspect-id node)))
    ids))

;;
;; Other views
;;

(views:defview 👀examples (sort sort)
  (views:list-view
   (views:thunk
     (loop repeat 20
           collect (leibniz.random:random-term sort)))
   :title "Example terms" :priority 10))
