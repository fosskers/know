(defpackage know
  (:use :cl)
  (:documentation "Simple unit testing."))

(in-package :know)

;; clojure.test
;;
;; (deftest count-test
;;   (is (= 0 (transduce t/pass t/count [])))
;;   (is (= 4 (transduce t/pass t/count [1 2 3 4]))))

(defstruct assertion-failure
  "A normal assertion failed."
  (expected nil :type list)
  results)

(defstruct condition-signaled
  "A condition was signaled during the execution of a test assertion."
  (expected  nil :type list)
  condition)

(defmacro fails? (statement)
  "True if its inner expression signals a condition, `values' of NIL and the
real result otherwise."
  `(handler-case (let ((res ,statement))
                   (values nil res))
     (error (c)
       (declare (ignore c))
       t)))

#+nil
(fails? (/ 5 0))
#+nil
(fails? (/ 5 1))
#+nil
(fails? (error "ah"))

;; TODO: Isn't robust to `and` and `or`, or any other macro in the function position.
(defmacro is (statement)
  "Make some assertion about a Lisp expression."
  (let ((op   (car statement))
        (args (cdr statement)))
    (case op
      (fails? `(let ((res ,statement))
                 (cond ((not res)
                        (values res (make-assertion-failure :expected (quote ,statement) :results res)))
                       (t res))))
      (t `(handler-case (let* ((each (list ,@args))
                               (res  (apply #',op each)))
                          (cond ((not res)
                                 (values res (make-assertion-failure :expected (quote ,statement)
                                                                     :results each)))
                                (t res)))
            (error (c)
              (values nil (make-condition-signaled :expected (quote ,statement) :condition c))))))))

;; (format t "  actual: (not (~a ~{~a~^ ~}))~%" ',op each)

#+nil
(is (= 4 (+ 2 2)))
#+nil
(is (= 5 (+ 2 2)))
#+nil
(is 1)
#+nil
(is (= 1 (/ 5 0)))
#+nil
(is (fails? (/ 5 0)))
#+nil
(is (fails? (/ 5 1)))

(defmacro deftest (name &rest statements)
  "Define a set of unit tests."
  `(progn
     ;; TODO: length of trailing - based on length of function name.
     (format t "--- ~a ----------~%" ,name)
     (with-output-to-string (stream)
       (let ((*standard-output* stream))
         ,@statements))))

#+nil
(deftest foo
    (is (= 5 (+ 2 2))))

#+nil
(multiple-value-bind (a b) (values 1)
  (format t "~a ~a~%" a b))
