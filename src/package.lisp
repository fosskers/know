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
;;
;; (define-test "First and Last"
;;   :parent reduction
;;   (is = 7  (t:transduce (t:filter #'oddp) #'t:first '(2 4 6 7 10)))
;;   (fail    (t:transduce (t:filter #'oddp) #'t:first '(2 4 6 10)))
;;   (is = 10 (t:transduce #'t:pass #'t:last '(2 4 6 7 10)))
;;   (fail    (t:transduce #'t:pass #'t:last '())))

;; clojure.test
;;
;; (deftest count-test
;;   (is (= 0 (transduce t/pass t/count [])))
;;   (is (= 4 (transduce t/pass t/count [1 2 3 4]))))

;; TODO: Start here. Handle signals / conditions. Then consider whether
;; collecting the failures in a result structure and reporting them all at the
;; end like Parachut does is preferable to immediately printing the results
;; within `is` itself.
(defmacro is (statement)
  "Make some assertion about a Lisp expression."
  (let ((op   (car statement))
        (args (cdr statement)))
    `(handler-case (let* ((each (list ,@args))
                          (res  (apply #',op each)))
                     (when (not res)
                       (format t "FAIL~%")
                       (format t "expected: ~a~%" (quote ,statement))
                       (format t "  actual: (not (~a ~{~a~^ ~}))~%" ',op each))
                     res)
       (error (c)
         (format t "FAIL~%")
         (format t "expected: ~a~%" (quote ,statement))
         (format t "  actual: ~a~%" c)))))

#+nil
(is (= 4 (+ 2 2)))
#+nil
(is (= 5 (+ 2 2)))
#+nil
(is 1)
#+nil
(is (= 5 (/ 5 0)))

(defmacro deftest (name &rest statements)
  "Define a set of unit tests."
  `())
