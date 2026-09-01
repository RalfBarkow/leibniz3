;;;; Equality tests
;;
;;;; Copyright (c) 2025-2026 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage leibniz.equality.tests
  (:use #:cl
        #:leibniz.infrastructure
        #:fiveam)
  (:shadowing-import-from #:fiveam #:!)
  (:import-from #:serapeum #:dict))

(in-package :leibniz.equality.tests)

(def-suite equality :in leibniz.tests:all-tests)

(in-suite equality)

(test atom-equality
  (is (equal? 42 42))
  (is (not (equal? 41 42)))
  (is (equal? "abc" "abc"))
  (is (not (equal? "abc" "xyz")))
  (is (equal? 'foo 'foo))
  (is (not (equal? 'foo 'bar))))

(test list-equality
  (is (equal? '(1 2 3) '(1 2 3)))
  (is (equal? '("a" "b" "c") '("a" "b" "c")))
  (is (not (equal? '(1 2 3) '(1 2))))
  (is (not (equal? '(1 2 3) '(2 3)))))

(defclass class1 ()
  ((slot1 :initarg :slot1)
   (slot2 :initarg :slot2)))

(defclass class2 ()
  ((slot1 :initarg :slot1)
   (slot2 :initarg :slot2)))

(test instance-equality
  (is (equal? (make-instance 'class1 :slot1 1 :slot2 2)
              (make-instance 'class1 :slot1 1 :slot2 2)))
  (is (equal? (make-instance 'class1 :slot1 '(1 2 3) :slot2 "abc")
              (make-instance 'class1 :slot1 '(1 2 3) :slot2 "abc")))
  (is (not (equal? (make-instance 'class1 :slot1 1 :slot2 2)
                   (make-instance 'class2 :slot1 1 :slot2 2))))
  (is (not (equal? (make-instance 'class1 :slot1 1 :slot2 2)
                   (make-instance 'class1 :slot1 2 :slot2 1)))))

(test hash-table-equality
  (is (equal? (dict :a 1 :b 2)
              (dict :a 1 :b 2)))
  (is (not (equal? (dict :a 1 :b 2)
                   (dict :a 1 :b 2 :c 3))))
  (is (not (equal? (dict :a 1 :b 2 :c 3)
                   (dict :a 1 :b 2))))
  (is (not (equal? (dict 'eq    :a 1 :b 2)
                   (dict 'equal :a 1 :b 2))))
  (is (not (equal? (dict :a 1 :b 2)
                   (dict :a 1 :b 3)))))
