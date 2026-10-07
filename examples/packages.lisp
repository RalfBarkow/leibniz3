;;;; Package definitions
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage #:leibniz.examples
  (:use #:cl
        #:leibniz)
  (:shadow #:*hyperdoc*)
  (:export #:*hyperdoc*))

