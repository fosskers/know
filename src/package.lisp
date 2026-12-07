(defpackage know
  (:use :cl)
  ;; Functions
  (:export #:run-tests)
  ;; Macros
  (:export #:deftest #:is #:fails?)
  (:documentation "Simple unit testing."))

(in-package :know)

;; --- Globals --- ;;

(defparameter *registered-tests* (make-hash-table)
  "All registered tests. Keyed on the name of the module (package) associated
  with the tests being registered.")

#+nil
*registered-tests*

;; --- Types --- ;;

(defstruct assertion-failure
  "A normal assertion failed."
  (expected nil :type list)
  results)

(defstruct condition-signaled
  "A condition was signaled during the execution of a test assertion."
  (expected nil :type list)
  condition)

(defstruct success
  "A successful test."
  (original nil :type list))

(defstruct test-results
  "The collected results of all `is' statements under a `deftest'."
  (fname ""    :type string)
  (results nil :type list))

;; --- Helpers --- ;;

(defun function? (x)
  "Does the given symbol reference a callable function?"
  (or (functionp x)
      (and (symbolp x)
           (fboundp x)
           (not (macro-function x))
           (not (special-operator-p x)))))

(defun into-keyword (s)
  "Turn anything stringy or symboly into a keyword."
  (etypecase s
    (keyword s)
    (string (intern (string-upcase s) "KEYWORD"))
    (symbol (intern (symbol-name s) "KEYWORD"))))

(defun report (failure)
  "Pretty-printing a failure case."
  (etypecase failure
    (condition-signaled
     (format t "original: ~a~%" (condition-signaled-expected failure))
     (format t "  result: ~a~%" (condition-signaled-condition failure)))
    (assertion-failure
     (format t "original: ~a~%" (assertion-failure-expected failure))
     (loop :for quoted :in (cdr (assertion-failure-expected failure))
           :for calculated :in (assertion-failure-results failure)
           :for i :from 0 :below (length (assertion-failure-results failure))
           :do (format t "[~a] ~a~%" i quoted)
               (format t "==> ~a~%" calculated)))))

;; --- Macros --- ;;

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
  (let ((name-str (symbol-name name)))
    `(progn
       (defun ,name ()
         (make-test-results
          :fname ,name-str
          :results (list ,@(loop :for statement :in statements
                                 :collect `(multiple-value-bind (passed? res) ,statement
                                             (cond (passed? (make-success :original (quote ,(cadr statement))))
                                                   (t res)))))))
       (let* ((pkg    (into-keyword (package-name *package*)))
              (namekw (into-keyword ,name-str)))
         (setf (getf (gethash pkg know::*registered-tests*) namekw) #',name)))))

#+nil
(deftest bar
    (is (= 1 1))
  (is (= 2 2)))

#+nil
(bar)

#+nil
(deftest foo
    (is (= 5 (+ 2 2)))
  (is (= 1 2))
  (is (= 1 1))
  (is (= 1 (/ 5 0))))

#+nil
(foo)

(defun run-tests (&rest packages)
  "Runs all all tests associated with given package names and prints their
results. If no package names are specified, uses the current package. Yields T
if everything passed, NIL otherwise."
  (let ((pkgs  (or packages (list (into-keyword (package-name *package*)))))
        (total  0)
        (passed 0)
        (fails  '()))
    (dolist (pkg pkgs)
      (let ((tests (gethash pkg *registered-tests*)))
        (loop :for (key fun) :on tests :by #'cddr
              :do (let* ((res (funcall fun))
                         (qualified-fname (format nil "~a::~a" pkg (test-results-fname res))))
                    (format t "--- ~a~%" qualified-fname)
                    (dolist (test (test-results-results res))
                      (incf total)
                      (etypecase test
                        (success
                         (format t "  OK : ~a~%" (success-original test))
                         (incf passed))
                        (assertion-failure
                         (format t "FAIL : ~a~%" (assertion-failure-expected test))
                         (push (cons qualified-fname test) fails))
                        (condition-signaled
                         (format t "FAIL : ~a~%" (condition-signaled-expected test))
                         (push (cons qualified-fname test) fails))))))))
    (when (not (null fails))
      (format t "~%")
      (format t "=== Failure Summary~%")
      (dolist (fail fails)
        (format t "--- ~a~%" (car fail))
        (report (cdr fail))))
    (format t "~%")
    (format t "Total: ~a | Passed: ~a | Failed: ~a~%" total passed (- total passed))
    (null fails)))

#+nil
(run-tests)
