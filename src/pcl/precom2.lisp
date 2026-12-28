;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

;;;; This software is derived from software originally released by Xerox
;;;; Corporation. Copyright and release statements follow. Later modifications
;;;; to the software are in the public domain and are provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for more
;;;; information.

;;;; copyright information from original PCL sources:
;;;;
;;;; Copyright (c) 1985, 1986, 1987, 1988, 1989, 1990 Xerox Corporation.
;;;; All rights reserved.
;;;;
;;;; Use and copying of this software and preparation of derivative works based
;;;; upon this software are permitted. Any distribution of this software or
;;;; derivative works must comply with all applicable United States export
;;;; control laws.
;;;;
;;;; This software is made available AS IS, and Xerox Corporation makes no
;;;; warranty about the software, its performance or its conformity to any
;;;; specification.

(in-package "SB-PCL")

;;; Call sample generic functions, for PRECOMPILE-FUNCTION-GENERATORS to
;;; find the code they needed.
(eval-when (:compile-toplevel)
  (defun call-sample-generic-functions ()
    (loop
     with object = (find-class 'standard-object)
     for nreq from 1 to 4
     for args = (make-dfun-required-args nreq)
     do (dolist (key '((&key a) (&key a b c) (&key &allow-other-keys)))
          (let ((name (gensym)))
            (eval `(defgeneric ,name (,@args &key)))
            (eval `(defmethod ,name (,@args ,@key)
                     (declare (ignore ,@args ,@(set-difference key lambda-list-keywords)))))
            (apply name (make-list nreq :initial-element object))
            (when (< nreq 3)
              (eval `(defmethod ,name :before (,@args &key)
                       (declare (ignore ,@args))))
              (apply name (make-list nreq :initial-element object)))))
        ;; two or three methods in a short form method combination; APPEND
        ;; is also called for a single one
        (when (< nreq 3)
          (dolist (operator '(append progn and or))
            (let ((name (gensym)))
              (eval `(defgeneric ,name ,args
                       (:method-combination ,operator)))
              (dolist (class '(t class standard-class))
                (eval `(defmethod ,name ,operator ((arg0 ,class) ,@(cdr args))
                         (declare (ignore arg0 ,@(cdr args)))))
                (apply name (make-list nreq :initial-element object))))))
        (dolist (rest (if (< nreq 4) '(() (&rest rest)) '(())))
          (labels ((call (&rest methods)
                     (let ((name (gensym)))
                       (eval `(defgeneric ,name (,@args ,@rest)))
                       (dolist (method methods)
                         (eval `(defmethod ,name ,@method
                                  (declare (ignore ,@args ,@(cdr rest))))))
                       (apply name (make-list nreq :initial-element object))))
                   (lambda-list (position specializer)
                     (append (substitute (list (nth position args) specializer)
                                         (nth position args)
                                         args)
                             rest)))
            ;; standard method combination with :BEFORE or :AFTER methods
            (call `(:before (,@args ,@rest)) `((,@args ,@rest)))
            ;; EQL specializers on one argument, without and with a cache
            ;; lookup first
            (dotimes (i nreq)
              (let ((methods (list (list (lambda-list i `(eql ,object)))
                                   (list (lambda-list i t)))))
                (apply #'call methods)
                (apply #'call (list (lambda-list i 'class))
                       (list (lambda-list i 'std-class))
                       (list (lambda-list i 'standard-class))
                       methods))))))))

(eval-when (:compile-toplevel)
  (update-dispatch-dfuns)
  (call-sample-generic-functions))
(precompile-function-generators)
(precompile-ctors)

(push '("SB-PCL" *built-in-classes*) *!removable-symbols*)

(defun !system-class-p (x) (typep x 'sb-pcl::system-class))

(let ((c (find-class 't)))
  (assert (not (slot-boundp c 'sb-pcl::prototype))))
(let ((class (find-class 'sequence)))
  ;; Give the prototype a concrete prototype. It's an extra step because
  ;; SEQUENCE was removed from *built-in-classes*
  (setf (slot-value class 'prototype) #()))
(dolist (c (sb-vm:list-allocated-objects :all :test #'!system-class-p))
  (when (slot-boundp c 'sb-pcl::prototype)
    (let ((val (slot-value c 'sb-pcl::prototype)))
      (assert (typep val c)))))
