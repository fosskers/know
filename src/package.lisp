(defpackage know
  (:use :cl)
  (:documentation "Simple unit testing."))

(in-package :know)

;; parachute
;;
;; (define-test "Collecting"
;;   :parent reduction
;;   (is equal '() (t:transduce #'t:pass #'t:cons '()))
;;   (is equalp #() (t:transduce #'t:pass #'t:vector #()))
;;   (is equal "hello" (t:transduce #'t:pass #'t:string "hello")))

;; clojure.test
;;
;; (deftest count-test
;;   (is (= 0 (transduce t/pass t/count [])))
;;   (is (= 4 (transduce t/pass t/count [1 2 3 4]))))

(defmacro is (statement)
  "Make some assertion about a Lisp expression."
  `(let ((res ,statement))
     (when (not res)
       (format t "FAIL~%")
       (format t "expected: ~a~%" (quote ,statement)))
     res))

#+nil
(is (= 4 (+ 2 2)))
#+nil
(is (= 5 (+ 2 2)))

(defmacro deftest (name &rest statements)
  "Define a set of unit tests."
  `())
