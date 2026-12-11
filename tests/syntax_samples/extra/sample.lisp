;;; Common Lisp sample
(defpackage :demo (:use :cl))
(in-package :demo)

(defun fact (n &optional (acc 1))
  "Factorial."
  (declare (type integer n))
  (if (<= n 1) acc (fact (1- n) (* n acc))))

(defclass point () ((x :initarg :x :accessor point-x)))
(let ((v (make-array 3 :initial-element 0.5)))
  (loop for i from 0 below 3 do (setf (aref v i) (* i 2)))
  (format t "~a~%" (list v #\a "s" 'sym #'car)))
(handler-case (error 'simple-error) (condition (c) c))
