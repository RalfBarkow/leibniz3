;;;; Package definitions
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz.infrastructure
  (:use #:cl)
  (:export #:equal?
           #:clone-instance))

(defpackage #:leibniz.names
  (:use #:cl
        #:leibniz.infrastructure)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:export #:name
           #:op-name
           #:prefix-op-name #:infix-op-name #:noarg-op-name #:sort-name
           #:bracket-op-name #:subscript-op-name #:superscript-op-name
           #:tuple-op-name
           #:var-name
           #:identifier-of
           #:op-name<))

(defpackage #:leibniz.unparser
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:print-leibniz-syntax
           #:syntax-items
           #:*comma*
           #:*space*
           #:*left-parenthesis*
           #:*right-parenthesis*
           #:*left-bracket*
           #:*right-bracket*
           #:*subscript*
           #:*un-subscript*
           #:*superscript*
           #:*un-superscript*))

(defpackage #:leibniz.declarations
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.unparser)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:views #:html-inspector-views)
                    (#:views/standard #:html-inspector-views/standard))
  (:import-from #:trivia
                #:match #:defun-match)
  (:export ;; classes
           #:origin
           #:erroneous-declaration
           #:import-declaration
           #:builtin-declaration
           #:sort-declaration
           #:subsort-declaration
           #:op-declaration
           #:op-term%
           #:var-term%
           #:literal-term%
           #:function-term%
           #:rule-declaration
           #:equation-declaration
           #:context-declarations
           #:term-with-origin
          ;; accessors
          #:hyperbook-of #:page-of #:origin-of #:source-of
          #:condition-of #:name-of #:subsort-of #:supersort-of
          #:op-name-of #:args-of #:var-name-of
          #:sorts-of #:sort-of
          #:value-of #:symbol-of #:var-names-of
          #:label-of :vars-of #:pattern-of #:replacement-of
          #:left-pattern-of #:right-pattern-of
          #:imports-of #:builtins-of #:subsorts-of #:ops-of
          #:rules-of #:equations-of #:errors?-of
          #:term-of
          ;; functions
          #:add-origin
          #:assign-leibniz-objects-from-declarations
          #:normalize #:normalization-error))

(defpackage #:leibniz.parser
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.declarations
        #:esrap
        #:cl-unicode)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:hd #:hyperdoc))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:export #:parse-builtin-declaration
           #:parse-sort-declaration
           #:parse-subsort-declaration
           #:parse-sort-or-subsort-declaration
           #:parse-op-declaration
           #:parse-term
           #:parse-rule-declaration
           #:parse-equation-declaration
           #:extract-declarations #:terms-of))

(defpackage #:leibniz.sorts
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.declarations)
  (:shadow #:sort)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:sort #:name-of
           #:kind #:elements-of
           #:sort-graph #:subsorts-of #:supersorts-of #:kinds-of
           #:make-sort-graph
           #:add-sort #:add-subsort-relation
           #:sorts #:kinds #:direct-subsorts #:direct-supersorts
           #:subsort-relations
           #:has-sort? #:assert-has-sort
           #:traverse-subsorts-depth-first #:traverse-subsorts-upwards
           #:traverse-sorts-upwards
           #:subsorts #:supersorts #:is-subsort?
           #:cycle-in-subsort-relations
           #:topsorts
           #:sort-in-sort-graph #:subsort-in-sort-graph
           #:👀sort-graph))

(defpackage #:leibniz.operators
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.unparser
        #:leibniz.declarations
        #:leibniz.sorts)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:local-nicknames (#:hd #:hyperdoc)
                    (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:builtin
           #:signature
           #:make-signature
           #:sort-graph-of
           #:add-op
           #:ops
           #:op #:sort-graph-of #:name-of #:k-rank-of #:ranks-of
           #:rank  #:op-of #:arity-of #:sorts-of
           #:operator-not-monotonic
           #:sorts-in-same-kind
           #:value-kind-mismatch
           #:find-rank
           #:lookup-sorts #:lookup-literal-sorts
           #:no-matching-operator #:no-matching-rank
           #:ranks-yielding-sort #:builtins-yielding-sort
           #:random-value
           #:👀operators))

(defpackage #:leibniz.terms
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.unparser
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:import-from #:serapeum
                #:dict)
  (:export #:term #:op-term #:var-term #:literal-term
           #:make-term #:make-term*
           #:make-literal-term #:is-literal?
           #:match-term
           #:substitute-vars))

(defpackage #:leibniz.term-functions
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:term+
           #:term-
           #:term*
           #:term/ #:term-div #:term-rem
           #:term-exp
           #:term< #:term>
           #:term<= #:term>=))

(defpackage #:leibniz.rules-equations
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.unparser
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:rule #:make-rule #:make-rules
           #:term-function
           #:equation #:make-equation #:make-equations
           #:signature-of
           #:no-booleans-in-signature
           #:condition-not-boolean
           #:parts-of-rule-view))

(defpackage #:leibniz.contexts
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations)
  (:shadowing-import-from #:leibniz.sorts
                          #:sort)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:hd #:hyperdoc)
                    (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:context #:make-context #:make-context-from-page
           #:hyperbook-id-of #:page-id-of
           #:declarations-of
           #:dependencies-of #:dependees-of
           #:find-context #:context-exists?
           #:forget-context
           #:*contexts*
           #:term-in-context
           #:sort-in-context
           #:rule-in-context
           #:equation-in-context))

(defpackage #:leibniz.random
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations
        #:leibniz.contexts)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:random-term))

(defpackage #:leibniz.rewriting
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.names
        #:leibniz.unparser
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations
        #:leibniz.contexts)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:local-nicknames (#:views #:html-inspector-views))
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:reduce-term
           #:rewrite-term
           #:match-rule
           #:match-rule-and-check-condition
           #:apply-rule))

(defpackage #:leibniz.truth
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.parser
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations
        #:leibniz.contexts)
  (:shadowing-import-from #:leibniz.sorts
                          #:sort)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:export #:term-true #:term-false #:sort-boolean))

(defpackage #:leibniz.dsl
  (:use #:cl
        #:leibniz.infrastructure
        #:leibniz.parser
        #:leibniz.declarations
        #:leibniz.sorts
        #:leibniz.operators
        #:leibniz.terms
        #:leibniz.rules-equations
        #:leibniz.contexts)
  (:shadowing-import-from #:leibniz.sorts #:sort)
  (:export #:sort-graph
           #:sort
           #:signature
           #:term
           #:literal
           #:rule #:rules
           #:equation #:equations))

(defpackage #:leibniz
  (:use #:cl
        #:leibniz.infrastructure)
  (:local-nicknames (#:hb #:hyperbook)
                    (#:hd #:hyperdoc)
                    (#:views #:html-inspector-views)
                    (#:views/standard #:html-inspector-views/standard))
  (:import-from #:leibniz.parser
                #:extract-declarations)
  (:import-from #:leibniz.declarations
                #:errors?-of
                #:assign-leibniz-objects-from-declarations)
  (:import-from #:leibniz.sorts
                #:👀sort-graph)
  (:import-from #:leibniz.operators
                #:👀operators)
  (:import-from #:leibniz.rules-equations
                 #:signature-of)
  (:import-from #:leibniz.contexts
                #:context
                #:context-exists?
                #:find-context
                #:make-context-from-page
                #:forget-context
                #:sort-graph-of
                #:declarations-of)
  (:import-from #:arrow-macros
                #:-> #:-<> #:->> #:-<>> #:<> #:some-> #:some->>)
  (:import-from #:alexandria
                #:if-let #:when-let #:compose)
  (:export #:leibniz-hyperdoc #:defhyperdoc/leibniz
           #:leibniz-html-page #:declarations-of #:context-of
           #:page-objects-of #:terms-of
           #:*hyperdoc*))
