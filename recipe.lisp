;;;;

(defpackage :xporter/recipe
  (:use :cl)
  (:import-from :executor #:*environment* #:$)
  (:import-from :trivial-indent #:define-indentation))

(in-package :xporter/recipe)



(defclass stage ()
  ((name :initarg :name :reader name)
   (body :initarg :body :reader body)))

(defmacro stage (name &body body)
  `(make-instance 'stage :name ',name :body (lambda () ,@body)))

(defmethod print-object ((stage stage) stream)
  (print-unreadable-object (stage stream :type t :identity t)
    (format stream "~a" (name stage))))

(defmethod execute ((stage stage) environment)
  (with-slots (body) stage
    (let ((*environment* environment))
      (funcall body))))



(defclass recipe ()
  ((stages :initarg :stages :reader stages)))

(defun recipe (&rest stages)
  (make-instance 'recipe :stages stages))

(define-indentation recipe (&body))

(defmethod print-object ((recipe recipe) stream)
  (print-unreadable-object (recipe stream :type t :identity t)
    (format stream "stages: ~{~a~^, ~}" (mapcar #'name (stages recipe)))))

(defmethod instantiate ((recipe recipe) resolver)
  (loop for stage in (stages recipe) do
    (execute stage (appropriate-environment-for stage resolver))))



#+nil
(recipe
  (stage :configure
    ($ "configure"))
  (stage :build
    ($ "make"))
  (stage :install
    ($ "make" "install")))
