(defpackage know
  (:use :cl)
  (:documentation "Simple unit testing."))

(in-package :know)

;; clojure.test
;;
;; (deftest count-test
;;   (is (= 0 (transduce t/pass t/count [])))
;;   (is (= 4 (transduce t/pass t/count [1 2 3 4]))))

(defmacro is (statement &key (stream *standard-output*))
  "Make some assertion about a Lisp expression."
  (let ((op   (car statement))
        (args (cdr statement)))
    `(handler-case (let* ((each (list ,@args))
                          (res  (apply #',op each)))
                     (when (not res)
                       (format ,stream "FAIL~%")
                       (format ,stream "expected: ~a~%" (quote ,statement))
                       (format ,stream "  actual: (not (~a ~{~a~^ ~}))~%" ',op each))
                     res)
       (error (c)
         (format ,stream "FAIL~%")
         (format ,stream "expected: ~a~%" (quote ,statement))
         (format ,stream "  actual: ~a~%" c)))))

#+nil
(is (= 4 (+ 2 2)))
#+nil
(is (= 5 (+ 2 2)))
#+nil
(is 1)
#+nil
(is (= 5 (/ 5 0)))

;; (defmacro deftest (name &rest statements)
;;   "Define a set of unit tests."
;;   `())
