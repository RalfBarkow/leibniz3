;;;; Operators and signatures
;;
;;;; Copyright (c) 2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:leibniz.operators)

;;
;; An operator is defined with respect to a sort graph.  It is
;; represented by a name and the list of ranks for which a declaration
;; has been made.
;;
;; The operator class stores a partially sorted rank list in which no
;; rank comes before a higher rank. In addition it stores the
;; kind-rank common to all its ranks.
;;

(defclass op ()
  ((context :reader context-of :initarg :context :type sort-graph)
   (name :reader name-of :initarg :name :type op-name)
   (k-rank :accessor k-rank-of :initarg :k-rank :type rank)
   (ranks :accessor ranks-of :initform nil :type list)))

(defmethod print-object ((op op) stream)
  (print-leibniz-syntax op stream))

(defmethod print-leibniz-syntax ((op op) stream)
  (loop for item in (syntax-items (name-of op) (-> op k-rank-of arity-of))
        do (print-leibniz-syntax item stream))
  (loop for item in (-> op k-rank-of sorts-of)
        do (write-string " : " stream)
           (print-leibniz-syntax item stream)))

(defmethod op-name ((kind kind))
  (declare (ignore kind))
  nil)

;;
;; A rank combines an arity (the list of argument sorts) and a list
;; of the value sorts of the operator.
;;

(defclass rank ()
  ((op :accessor op-of :type op)
   (arity :reader arity-of :initarg :arity :type list)
   (sorts :reader sorts-of :initarg :sorts :type list)))

(defmethod equal? ((a rank) (b rank))
  (and (eq (op-of a) (op-of b))
       (equal? (arity-of a) (arity-of b))
       (equal? (sorts-of a) (sorts-of b))))

(defmethod context-of ((rank rank))
  (-> rank op-of context-of))

(defmethod print-object ((rank rank) stream)
  (print-leibniz-syntax rank stream))

(defmethod print-leibniz-syntax ((rank rank) stream)
  (loop for item in (syntax-items (-> rank op-of name-of) (-> rank arity-of))
        do (print-leibniz-syntax item stream))
  (loop for item in (-> rank sorts-of)
        do (write-string " : " stream)
           (print-leibniz-syntax item stream)))

(defun arity-contains-kind? (arity)
  (some #'(lambda (s)
            (typep s 'kind))
        arity))

;;
;; Arities have an order that is derived from the subsort relations
;; in the sort graph. Ranks inherit that order, adding subsort relations
;; for their value sorts.
;;
;; The first value of rank<= is the full comparison covering both
;; arity and value sorts. Both parts are also returned as separate
;; values for use in error checking during signature construction.
;;

(defun rank<= (a b)
  (declare (type rank a b))
  (assert (eq (op-of a) (op-of b)))
  (let ((arity<= (arity<= (arity-of a) (arity-of b)))
        (sorts<= (arity<= (sorts-of a) (sorts-of b))))
    (values (and arity<= sorts<=) arity<= sorts<=)))

(defun arity<= (a b)
  (declare (type list a b))
  (assert (= (length a) (length b)))
  (loop for sa on a
        for sb on b
        unless (is-subsort? (car sa) (car sb))
          return nil
        finally (return t)))

;; Adding a rank to an operator requires scanning the rank list
;; until the right position for insertion is found.

(defun add-rank (op rank)
  (declare (type op op) (type rank rank))
  (setf (op-of rank) op)
  (multiple-value-bind (insert? before after)
      (find-rank-position op rank)
    (when insert?
      (setf (ranks-of op)
            (append (reverse before) (list rank) after))))
  op)

(defun find-rank-position (op new-rank)
  (let ((insert? t)
        (before nil)
        (after (ranks-of op)))
    (loop for rank in (ranks-of op)
          if (equal? rank new-rank)
            ;; the same rank is already present.
            do (setf insert? nil)
               (return)
          else do
            (let (rank-test arity-test sorts-test)
              ;; compare new to current, arity and sorts.
              ;; rank-test is (and arity-test sorts-test)
              (setf (values rank-test arity-test sorts-test) (rank<= new-rank rank))
              (when rank-test
                ;; we hit a higher rank, so we must insert the new
                ;; one before it.
                (return))
              (when (and arity-test (not sorts-test))
                ;; we hit a higher arity, but the sorts are not aligned,
                ;; so this is a monotonicity error.
                (error 'operator-not-monotonic
                       :added-rank new-rank
                       :conflicting-rank rank
                       :arity-test arity-test
                       :sorts-test sorts-test
                       :lower-or-unrelated-ranks (reverse before)))
              ;; compare current to new, arity and sorts.
              (setf (values rank-test arity-test sorts-test) (rank<= rank new-rank))
              (when (and arity-test (not sorts-test))
                ;; we found a lower arity, but the sorts are not aligned,
                ;; so this is another monotonicity error.
                (error 'operator-not-monotonic
                       :added-rank new-rank
                       :conflicting-rank rank
                       :arity-test arity-test
                       :sorts-test sorts-test
                       :lower-or-unrelated-ranks (reverse before)))
              ;; the loop continues in two cases:
              ;; 1) the new arity is unrelated to the current one.
              ;; 2) the new arity is higher than the current one
              ;;    and monotonicity has been verified.
              (setf before (cons rank before))
              (setf after (cdr after))))
    (values insert? before after)))

(define-condition operator-not-monotonic (error)
  ((added-rank :initarg :added-rank :type rank)
   (conflicting-rank :initarg :conflicting-rank :type rank)
   (arity-test :initarg :arity-test :type boolean) 
   (sorts-test :initarg :sorts-test :type boolean)
   (lower-or-unrelated-ranks :initarg :lower-or-unrelated-ranks :type list)))

;;
;; A builtin is defined by its name and its context/sort-graph.
;; Comparison is by eq (allowing for eql specializers).
;;

(defclass builtin ()
  ((context :reader context-of :initarg :context :type sort-graph)
   (name :reader name-of :initarg :name :type op-name)))

(defmethod equal? ((a builtin) (b builtin))
  (eq a b))

(defun builtin (sg name)
  (declare (type sort-graph sg) (type string name))
  (make-instance 'builtin
                 :name (leibniz.names:name :noarg name)
                 :context sg))

(defmethod print-object ((b builtin) stream)
  (format stream "#<builtin \"~S\">" (name-of b)))

(defgeneric sorts-of-literals (signature builtin))

(defmethod sorts-of ((builtin builtin))
  (sorts-of-literals (context-of builtin) (name-of builtin)))

;;
;; A signature includes a sort graph and adds operators and builtins.
;; Operators are stores as a map from names plus kind arities to ops.
;; Two ops with the same name but distinct kind arities are considered
;; fully distinct.
;;

(defclass signature (sort-graph)
  ((builtins :reader builtins-of :initarg :builtins :type list)
   (ops :reader ops-of :type hash-table :initform (make-hash-table :test #'equal))))

(defmethod print-object ((signature signature) stream)
  (format stream "#<signature ~{~a~^ ~} ~{~a~^ ~}>"
          (kinds signature)
          (mapcar #'name-of (ops signature))))

(defun extend-to-signature (sg &optional op-declarations builtin-declarations)
  (declare (type sort-graph sg) (type list op-declarations))
  (change-class sg 'signature
                :builtins (loop for decl in builtin-declarations
                                collect (builtin sg (name-of decl))))
  (loop for op-decl in op-declarations
        do (add-op sg op-decl))
  sg)

(defun add-op (signature op-decl)
  (declare (type signature signature) (type op-declaration op-decl))
  (let* ((name (name-of op-decl))
         (rank (make-instance 'rank
                              :arity (find-sorts signature (args-of op-decl))
                              :sorts (find-sorts signature (sorts-of op-decl))))
         (k-rank (lift-to-kinds rank))
         ;; The key that uniquely identifies an operator consists
         ;; of the name and the argument kinds.
         (key (cons name
                    (-> k-rank arity-of)))
         (op (or (gethash key (ops-of signature))
                 (setf (gethash key (ops-of signature))
                       (make-instance 'op
                                      :context signature
                                      :name name
                                      :k-rank k-rank)))))
    (setf (op-of k-rank) op)
    ;; If a declaration's kind arity matches an existing
    ;; operator, the value kinds must match as well.
    (unless (equal? k-rank (k-rank-of op))
      (error 'value-kind-mismatch
             :current-kinds (-> op k-rank-of sorts-of)
             :kinds-of-added-rank (-> k-rank sorts-of)))
    (add-rank op rank))
  signature)

(defun find-sorts (sort-graph sort-names)
  (loop for sn in sort-names
        for sort = (sort sort-graph sn)
        if (null sort)
          do (error 'undeclared-sort
             :context sort-graph
             :sort-name sn)
        else
          collect sort))

(defun lift-to-kinds (rank)
  (let ((k-rank
          (make-instance 'rank
                         :arity (mapcar #'kind (arity-of rank))
                         :sorts (mapcar #'kind (sorts-of rank)))))
    (when (< (-> k-rank sorts-of remove-duplicates length)
             (-> k-rank sorts-of length))
      (error 'sorts-in-same-kind
             :sorts (sorts-of rank)
             :kinds (sorts-of k-rank)))
    k-rank))

(defun ops (signature)
  (-> signature ops-of alexandria:hash-table-values))

(define-condition undeclared-sort (error)
  ((context :reader context-of :initarg :context :type sort-graph)
   (sort-name :reader sort-of :initarg :sort :type sort-name)))

(define-condition sorts-in-same-kind (error)
  ((sorts :reader sorts-of :initarg sorts :type list)
   (kinds :reader kinds-of :initarg kinds :type list)))

(define-condition value-kind-mismatch (error)
  ((current-kinds :initarg :current-kinds :type list)
   (kinds-of-added-rank :initarg :kinds-of-added-rank :type list)))

;;
;; Make a deep copy of a signature
;;

(defun copy-signature (signature)
  (declare (type signature signature))
  (let ((new (copy-sort-graph signature)))
    (change-class new 'signature
                  :builtins (loop for b in (builtins-of signature)
                                  collect (builtin new (-> b
                                                         name-of
                                                         identifier-of))))
    (loop for op being the hash-values of (ops-of signature)
          do (loop for rank in (ranks-of op)
                   for op-decl = (make-instance 'op-declaration
                                                :name (name-of op)
                                                :args (mapcar #'name-of
                                                              (arity-of rank))
                                                :sorts (mapcar #'name-of
                                                               (sorts-of rank)))
                   do (add-op new op-decl)))
    new))

;;
;; Find a rank for an op, given the arity it was defined for.
;;

(defun find-rank (signature op-name arity)
  (declare (type signature signature) (type op-name op-name))
  (let* ((k-arity (mapcar #'kind arity))
         (key (cons op-name k-arity))
         (op (gethash key (ops-of signature))))
    (and op
         (loop for r in (ranks-of op)
               when (equal? arity (arity-of r))
                 return r))))

;;
;; Lookup ranks and sorts for op terms, given the op-name and the
;; sorts (possibly multiple) of each argument.
;;

(defun lookup-rank (signature op-name arg-sorts)
  (declare (type signature signature) (type op-name op-name))
  ;; For now: restriction to a single sort for each arg
  (assert (every #'null (mapcar #'cdr arg-sorts)))
  (let* ((arity (mapcar #'car arg-sorts))
         (k-arity (mapcar #'kind arity))
         (key (cons op-name k-arity))
         (op (gethash key (ops-of signature))))
    (unless op
      (error 'no-matching-operator
             :context signature
             :op-name op-name
             :arity arity
             :k-arity k-arity))
    (if (arity-contains-kind? arity)
        (-> op k-rank-of)
        (loop for r in (ranks-of op)
              when (arity<= arity (arity-of r))
                return r
              finally (return (-> op k-rank-of))))))

(defun lookup-sorts (signature op-name arg-sorts)
  (sorts-of (lookup-rank signature op-name arg-sorts)))

(define-condition no-matching-operator (error)
  ((context :reader context-of :initarg :context :type signature)
   (op-name :reader op-name-of :initarg :op-name :type op-name)
   (arity :reader arity-of :initarg :arity :type list)
   (k-arity :reader k-arity-of :initarg :k-arity :type list)))

(define-condition no-matching-rank (error)
  ((arity :reader arity-of :initarg :arity :type list)
   (op :reader op-of :initarg :op :type rank)))

;;
;; Find operator ranks that yield a given sort
;;

(defun ranks-yielding-sort (sort)
  (let* ((kind (kind sort))
         (ops (remove-if-not #'(lambda (op)
                                 (member kind (-> op k-rank-of sorts-of)))
                             (-> sort context-of ops))))
    (loop for op in ops
          for rank = (highest-rank-for-sort op sort)
          when rank
            collect rank)))

(defun highest-rank-for-sort (op sort)
  (let (highest-rank)
    (loop for rank in (ranks-of op)
          when (some #'(lambda (s)
                         (is-subsort? s sort)) 
                     (sorts-of rank))
            do (setf highest-rank rank))
    highest-rank))

(defun builtins-yielding-sort (sort)
  (remove-if-not #'(lambda (b)
                     (some #'(lambda (s)
                               (is-subsort? s sort))
                           (sorts-of b)))
                 (-> sort context-of builtins-of)))

;;
;; HTML representations for operators
;;

(defmethod views:html-representation ((op op) &optional id)
  (views:html
    (:span :id id
           (loop for item in (syntax-items (name-of op) (-> op k-rank-of arity-of))
                 do (views:html-representation item))
           (loop for item in (-> op k-rank-of sorts-of)
                 do (views:esc " : ")
                    (views:html-representation item)))))

(defmethod views:html-representation ((rank rank) &optional id)
  (views:html
    (:span :id id :class "avoid-break"
           (loop for item in (syntax-items (-> rank op-of name-of)
                                           (-> rank arity-of))
                 do (views:html-representation item))
           (loop for item in (-> rank sorts-of)
                 do (views:esc " : ")
                    (views:html-representation item)))))

;;
;; Views on operators
;;

;; The ranks are shown as a graph with the sub-arity relations as
;; arrows.
;;
;; To remove clutter from this graph, only a minimal set of these
;; relations is shown. If A < B and B < C, it is not necessary
;; to have an additional arrow for A < C.
;;
;; This reduction of the graph is done using a representation by
;; adjacency matrices.
   (hd:see (hd:page "Adjacency matrix" :hyperbook "wikipedia:en"))

(defun rank-adjacency-matrix (ranks)
  (let* ((n (length ranks))
         (m (make-array (list n n)
                        :initial-element 0
                        :element-type 'fixnum)))
    (loop for i below n
          for ri on ranks
          ;; The ranks are already sorted, so we need to compute
          ;; only the upper-diagonal elements.
          do (loop for j from (1+ i) below n
                   for rj on (rest ri)
                   when (rank<= (car ri) (car rj))
                     do (setf (aref m i j) 1)))
    m))

;; The element (i, j) of the k-th power of an adjacency matrix
;; indicates the number of paths of length k between nodes i and j.
;; If any such path exists for k > 1, an edge from i to j can
;; be removed.

(defun minimal-adjacency-matrix (m)
  (declare (type (array fixnum 2) m))
  (let ((n (first (array-dimensions m)))
        (m-power m))
    ;; The longest possible path between n nodes has n-1 steps,
    ;; so that's the highest power we need to consider.
    (loop repeat (- n 2)
          do (setf m-power (m-mul m-power m))
             (loop for i below n
                   do (loop for j below n
                            when (> (aref m-power i j) 0)
                              do (setf (aref m i j) 0))))
    m))

;; Matrix multiplication for this use case could be specialized and
;; then optimized, but there is little to gain in this context.

(defun m-mul (m1 m2)
  (let* ((n (array-dimension m1 0))
         (m (make-array (list n n) :element-type (array-element-type m1))))
    (loop for i below n
          do (loop for j below n
                   do (setf (aref m i j)
                            (loop for k below n
                                  sum (* (aref m1 i k)
                                         (aref m2 k j))))))
    m))

;; Obtain edges represented as rank pairs from the adjacency matrix.

(defun edge-list (ranks adj-m)
  (let ((n (length ranks)))
    (loop for i below n
          for ri on ranks
          append (loop for j from (1+ i) below n
                       for rj on (rest ri)
                       when (= 1 (aref adj-m i j))
                         collect (cons (car ri) (car rj))))))

(defun dot-graph (ranks &key highlight)
  (let* ((nodes ranks)
         (adj-m (-> ranks rank-adjacency-matrix minimal-adjacency-matrix))
         (edges (edge-list ranks adj-m))
         (ids (html-id-table nodes)))
    (flet ((node (n)
             (let ((highlight-attrs (and (member n highlight)
                                         '((:style :filled)
                                           (:fillcolor :lightgrey)))))
               `(,(gethash n ids)
                 (:label ,(princ-to-string n))
                 (:shape :box)
                 ,@highlight-attrs)))
           (edge (e)
             `(:-> ()
                ,(gethash (car e) ids)
                ,(gethash (cdr e) ids))))
      `(:digraph nil
                 (= :rankdir "BT")
                 ,@(mapcar #'node nodes)
                 ,@(mapcar #'edge edges)))))

(defun html-id-table (nodes)
  (let ((ids (make-hash-table :test #'eq)))
    (loop for node in nodes
          do (setf (gethash node ids)
                   (views:inspect-id node)))
    ids))

(views:defview 👀op-graph (op op)
  (views:graphviz-view (views:thunk (dot-graph (ranks-of op)))
                       :engine "dot"
                       :title "Graph"
                       :priority 1))

(views:defview 👀ranks (op op)
  (views:list-view (ranks-of op)
                   :title "Ranks"
                   :priority 2))

(views:defview 👀op-graph (rank rank)
  (views:graphviz-view (views:thunk
                         (dot-graph (-> rank op-of ranks-of)
                                    :highlight (list rank)))
                       :engine "dot"
                       :title "Graph"
                       :priority 1))

;;
;; Views on signatures
;;

(views:defview 👀operators (s signature)
  (when-let (ops (-> s ops-of alexandria:hash-table-values))
    (-> ops
      (cl:sort #'op-name< :key #'name-of)
      views:thunk
      (views:list-view :title "Operators" :priority 2))))
