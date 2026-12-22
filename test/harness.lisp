;;;; harness.lisp
;;;; A minimal test harness, without dependencies.
;;;;
;;;; Copyright (c) 2026 The EigenLisp Contributors. MIT License.

(defpackage #:eigl-metamachine-test
  (:use #:common-lisp #:eigl-metamachine)
  (:export #:run-tests)
  (:documentation "Tests of the EigenLisp Metamachine."))

(in-package #:eigl-metamachine-test)

(defvar *tests* '()
  "The test functions to run, in order of registration.")

(defvar *failures* 0
  "The number of failed checks in the current run.")

(defun register-test (function)
  "Add FUNCTION, a symbol naming a function of no arguments, to the tests."
  (setf *tests* (append (remove function *tests*) (list function))))

(defun check (description value)
  "Report whether VALUE is true under DESCRIPTION, counting a failure."
  (format t "~:[FAIL~;  ok~] ~A~%" value description)
  (unless value (incf *failures*))
  value)

(defun check-error (description function)
  "Report whether calling FUNCTION signals an error, as it should."
  (check description
         (handler-case (progn (funcall function) nil)
           (error () t))))

(defun run-tests ()
  "Run every registered test. Return true when no check failed."
  (setf *failures* 0)
  (dolist (test *tests*)
    (format t "~&~(~A~)~%" test)
    (handler-case (funcall test)
      (error (condition)
        (incf *failures*)
        (format t "FAIL ~A signalled: ~A~%" test condition))))
  (format t "~&~D failure~:P.~%" *failures*)
  (zerop *failures*))

(defun resource (name)
  "Return the pathname of the file NAME relative to the root of the system."
  (asdf:system-relative-pathname "eigl-metamachine" name))
