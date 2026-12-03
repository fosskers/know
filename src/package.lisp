(defpackage know
  (:use :cl)
  (:documentation "Simple unit testing."))

(in-package :know)

(defstruct assertion-failure
  "A normal assertion failed."
  (expected nil :type list)
  results)

(defstruct condition-signaled
  "A condition was signaled during the execution of a test assertion."
  (expected nil :type list)
  condition)

(defun function? (x)
  "Does the given symbol reference a callable function?"
  (or (functionp x)
      (and (symbolp x)
           (fboundp x)
           (not (macro-function x))
           (not (special-operator-p x)))))

(defmacro fails? (statement &key on)
  "True if its inner expression signals a condition, `values' of NIL and the
real result otherwise. With `:on' you can specify a specific condition to match
against.

(fails? (/ 5 0) :on division-by-zero)
=> T"
  (cond ((not (null on))
         `(handler-case (let ((res ,statement))
                          (values nil res))
            (,on (c)
              (declare (ignore c))
              t)
            (error (c)
              (values nil c))))
        (t `(handler-case (let ((res ,statement))
                            (values nil res))
              (error (c)
                (declare (ignore c))
                t)))))

#+nil
(fails? (/ 5 0))
#+nil
(fails? (/ 5 1))
#+nil
(fails? (error "ah"))
#+nil
(fails? (error "ah") :on division-by-zero)

(defmacro is (statement)
  "Make some assertion about a Lisp expression."
  (when (not (listp statement))
    (error "~a is not an s-expression" statement))
  (let ((op   (car statement))
        (args (cdr statement)))
    (cond
      ;; Special handling for our `fails?' macro.
      ((eq 'fails? op)
       `(multiple-value-bind (failed? res) ,statement
          (cond (failed? t)
                (t (values nil (make-assertion-failure :expected (quote ,statement) :results res))))))
      ;; For ergonomics we want to be able to show the user what the arguments
      ;; of their comparison actually evaluated to, but we can only do that if
      ;; the operator is an actual function we can call after evaluating the
      ;; arguments separately.
      ((not (function? op)) (error "Macros are not allowed at the top-level of `is`."))
      ;; A regular function.
      (t `(handler-case (let* ((each (list ,@args))
                               (res  (apply #',op each)))
                          (cond ((not res)
                                 (values nil (make-assertion-failure :expected (quote ,statement)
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
#+nil
(is (and (= 1 1)))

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
