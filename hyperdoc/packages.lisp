;;;; Package definitions
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz
  (:use #:cl)
  (:import-from :alexandria
   :if-let :when-let :compose)
  (:import-from :arrow-macros
   :-> :-<> :->> :-<>> :<> :some-> :some->>)
  (:export #:name
           #:*hyperdoc*))

(defpackage #:leibniz.parser
  (:use #:cl #:esrap #:cl-unicode)
  (:export #:op-identifier
           #:var-identifier
           #:integer-number
           #:rational-number
           #:fp-number
           #:term))

;; The package in which Leibniz identifiers are
;; interned. Not used in any other way.

(defpackage #:leibniz.identifiers)
