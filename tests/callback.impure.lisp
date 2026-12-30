;;;; callback tests with side effects

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; While most of SBCL is derived from the CMU CL system, the test
;;;; files (like this one) were written from scratch after the fork
;;;; from CMU CL.
;;;;
;;;; This software is in the public domain and is provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for
;;;; more information.

(in-package :cl-user)

;;; simple callback for a function

(define-alien-callable thunk c-string ()
  (write-string "hi"))

(defvar *thunk*
  (alien-callable-function 'thunk))

(with-test (:name (:callback :c-string)
            ;; The whole file is broken, report one test
            ;; and skip the rest.
            :broken-on :interpreter)
  (assert (equal (with-output-to-string (*standard-output*)
                   (alien-funcall *thunk*))
                 "hi")))

;; WITH-ALIEN is broken when interpreted, e.g.
;; (with-alien ((x int 10)) x), see lp#992362, lp#1731556
(when (eq sb-ext:*evaluator-mode* :interpret)
  (invoke-restart 'run-tests::skip-file))

;;; simple callback for a symbol

(define-alien-callable add-two-ints int ((arg1 int) (arg2 int))
  (+ arg1 arg2))

(defvar *add-two-ints*
  (alien-callable-function 'add-two-ints))

(assert (= (alien-funcall *add-two-ints* 555 444444) 444999))

;;; actually using a callback with foreign code

#+win32 (sb-alien:load-shared-object "ntdll.dll")

(define-alien-routine qsort void
  (base (* t))
  (nmemb int)
  (size int)
  (compar (function int (* double) (* double))))

(define-alien-callable double*-cmp int ((arg1 (* double)) (arg2 (* double)))
  (let ((a1 (deref arg1))
        (a2 (deref arg2)))
    (cond ((= a1 a2) 0)
          ((< a1 a2) -1)
          (t 1))))

(let* ((vector (coerce '(0.1d0 0.5d0 0.2d0 1.2d0 1.5d0 2.5d0 0.0d0 0.1d0 0.2d0 0.3d0)
                       '(vector double-float)))
       (sorted (sort (copy-seq vector) #'<)))
  (gc :full t)
  (sb-sys:with-pinned-objects (vector)
    (qsort (sb-sys:vector-sap vector)
           (length vector)
           (alien-size double :bytes)
           (alien-callable-function 'double*-cmp)))
  (assert (equalp vector sorted)))

(compile-so "callback.c" "callback.so")

(define-alien-callable return-zero int () 0)
(sb-alien-internals:ensure-kcfi-callable 'return-zero "return_int")

#-win32
(with-test (:name (:callback :signal-after-return))
  (let ((handled 0))
    (sb-sys:enable-interrupt sb-unix:sigusr1
                             (lambda (&rest args)
                               (declare (ignore args))
                               (incf handled)))
    (assert (= (alien-funcall (extern-alien "raise_after_callback"
                                            (function int (function int) int))
                              (alien-callable-function 'return-zero) sb-unix:sigusr1)
               0))
    (sb-sys:enable-interrupt sb-unix:sigusr1 :default)
    (assert (= handled 1))))

;;; Signals can arrive anywhere between C and the callback.
#-win32
(with-test (:name (:callback :signals))
  (let ((handled 0))
    (flet ((start-timer ()
             (sb-unix:unix-setitimer :real 0 0 0 50)))
      (sb-sys:enable-interrupt sb-unix:sigalrm
                               (lambda (&rest args)
                                 (declare (ignore args))
                                 (when (< (incf handled) 5000)
                                   (start-timer))))
      (unwind-protect
           (progn
             (start-timer)
             (loop for i from 0
                   while (< handled 5000)
                   do (assert (= (alien-funcall *add-two-ints* i 444444)
                                 (+ i 444444)))))
        (sb-sys:enable-interrupt sb-unix:sigalrm #'sb-unix::sigalrm-handler)))))

;;; Have more doubles live at once than there are registers.
(define-alien-callable use-double-registers unsigned-int ()
  (macrolet ((compute (n)
               (let ((names (loop repeat n collect (gensym))))
                 `(let* ((x (opaque-identity 1d0))
                         ,@(loop for name in names
                                 for i from 1
                                 collect `(,name (* (the double-float x) ,(float i 1d0)))))
                    (truncate (+ (max ,@names) (min ,@names)))))))
    (values (compute 40))))
(sb-alien-internals:ensure-kcfi-callable 'use-double-registers "return_uint")

(with-test (:name (:callback :preserves-registers))
  (let ((callback (alien-callable-function 'use-double-registers)))
    (assert (= (alien-funcall callback) 41))
    (assert (= (alien-funcall (extern-alien "values_changed_by_callback"
                                            (function int (function unsigned-int)))
                              callback)
               0))))

;;; Each thread has to get an entry point of its own.
(with-test (:name (with-alien-callable :threads)
            :skipped-on (not :sb-thread))
  (flet ((test (n)
           (loop for i below 2000
                 always (with-alien-callable ((add int ((x int)) (+ x n)))
                          (= (alien-funcall add i) (+ i n))))))
    (assert (every #'sb-thread:join-thread
                   (loop for n below 8
                         collect (sb-thread:make-thread #'test :arguments n))))))

(define-alien-callable max-unsigned-int unsigned-int ()
  #xffffffff)
(sb-alien-internals:ensure-kcfi-callable 'max-unsigned-int "return_uint")

(define-alien-routine "unsigned_int_result_is_max" int
  (f (function unsigned-int)))

(with-test (:name (:callback :unsigned-int-result :foreign-caller))
  (assert (= (unsigned-int-result-is-max (alien-callable-function 'max-unsigned-int))
             1)))

(with-test (:name (:alien-funcall :unsigned-int-argument))
  (flet ((max-p (x)
           (alien-funcall (extern-alien "unsigned_int_is_max" (function int unsigned-int))
                          (the (unsigned-byte 32) x))))
    (assert (= (max-p (opaque-identity #xffffffff)) 1))
    (assert (= (max-p (opaque-identity #x7fffffff)) 0))
    (assert (= (alien-funcall (extern-alien "unsigned_int_is_max" (function int unsigned-int))
                              #xffffffff)
               1))))

(with-test (:name (:alien-funcall :double-and-integer-arguments))
  (assert (= (funcall (checked-compile
                       '(lambda (a b c d e)
                         (alien-funcall (extern-alien "wrong_double_and_ints"
                                                      (function int double int int int int))
                                        a b c d e)))
                      1.5d0 2 3 4 5)
             0)))

(macrolet
    ((test (&rest arguments)
       (let ((names (loop for nil in arguments collect (gensym)))
             (types (mapcar #'first arguments))
             (values (mapcar #'second arguments)))
         `(progn
            (with-test (:name (:alien-funcall :mixed-arguments))
              (assert (= (alien-funcall (extern-alien "wrong_mixed_args"
                                                      (function int ,@types))
                                        ,@values)
                         0)))
            (define-alien-callable mixed-arguments int ,(mapcar #'list names types)
              (if (equal (list ,@names) '(,@values)) 1 0))
            (sb-alien-internals:ensure-kcfi-callable 'mixed-arguments "wrong_mixed_args")
            (with-test (:name (:callback :mixed-arguments :foreign-caller))
              (assert (= (alien-funcall (extern-alien "call_with_mixed_args"
                                                      (function int system-area-pointer))
                                        (alien-sap (alien-callable-function 'mixed-arguments)))
                         1)))))))
  (test (int 1000) (int -1) (double 2.5d0) (long-long -3000000000003)
        (float 4.5) (int 5) (int -6) (long-long 7000000000007)
        (double 8.5d0) (double 9.5d0) (int -10) (double 11.5d0)
        (double 12.5d0) (double 13.5d0) (long-long 14000000000014)
        (double 15.5d0) (double 16.5d0) (double 17.5d0) (int 18)
        (double 19.5d0) (double 20.5d0) (double 21.5d0) (int -22)
        (long-long -23000000000023) (double 24.5d0) (int 25)))

;;; returning floats

(define-alien-callable redefined-fun int ()
  0)

(eval
 '(define-alien-callable redefined-fun int ()
   42))

(assert (= 42 (alien-funcall (alien-callable-function 'redefined-fun))))

(define-alien-callable return-single float ((x float))
  x)

(define-alien-callable return-double double ((x double))
  x)

(defconstant spi (coerce pi 'single-float))

(assert (= spi (alien-funcall (alien-callable-function 'return-single) spi)))
(assert (= pi (alien-funcall (alien-callable-function 'return-double) pi)))

;;; redefining and invalidating alien callables

(define-alien-callable foo int ()
  13)

(defvar *old-foo* (alien-callable-function 'foo))

(assert (= 13 (alien-funcall *old-foo*)))

(define-alien-callable foo int ()
  26)

;; Compatible redefinition just updates the underlying pointer.
(assert (eq *old-foo* (alien-callable-function 'foo)))

(assert (= 26 (alien-funcall *old-foo*)))
(assert (= 26 (alien-funcall (alien-callable-function 'foo))))

(handler-bind ((error (lambda (c)
                        (declare (ignore c))
                        (continue))))
  (define-alien-callable foo c-string ()
    "blah"))

(multiple-value-bind (res err)
    (ignore-errors (alien-funcall *old-foo*))
  (assert (and (not res) (typep err 'error))))

(assert (string= "blah" (alien-funcall (alien-callable-function 'foo))))

;;; callbacks with void return values

(with-test (:name :void-return)
  (with-alien-callable ((callback void () (values)))
    (alien-funcall callback)))

;;; tests for integer-width problems in callback result handling

(define-alien-callable add-two-shorts short ((arg1 short) (arg2 short))
  (+ arg1 arg2))
(defvar *add-two-shorts*
  (alien-callable-function 'add-two-shorts))

;;; The original test cases here were what are now (:int-result
;;; :sign-extension) and (:int-result :underflow-detection), the latter
;;; of which would fail on 64-bit platforms.  Upon further investigation,
;;; it turned out that the same tests with a SHORT return type instead of
;;; an INT return type would also fail on 32-bit platforms.

(with-test (:name (:short-result :sign-extension))
  (assert (= (alien-funcall *add-two-shorts* #x-8000 1) -32767)))

(with-test (:name (:short-result :underflow-detection))
  (assert-error (alien-funcall *add-two-shorts* #x-8000 -1)))

(with-test (:name (:int-result :sign-extension))
  (assert (= (alien-funcall *add-two-ints* #x-80000000 1) -2147483647)))

(with-test (:name (:int-result :underflow-detection))
  (assert-error (alien-funcall *add-two-ints* #x-80000000 -1)))

;;; tests for handling 64-bit arguments - this was causing problems on
;;; ppc - CLH, 2005-12-01

(define-alien-callable add-two-long-longs (integer 64)
    ((arg1 (integer 64)) (arg2 (integer 64)))
  (+ arg1 arg2))

(defvar *add-two-long-longs*
  (alien-callable-function 'add-two-long-longs))
(with-test (:name :long-long-callback-arg)
  (assert (= (alien-funcall *add-two-long-longs*
                            (ash 1 60)
                            (- (ash 1 59)))
             (ash 1 59))))

(define-alien-callable add-two-unsigned-long-longs (unsigned 64)
    ((arg1 (unsigned 64)) (arg2 (unsigned 64)))
  (+ arg1 arg2))

(defvar *add-two-unsigned-long-longs*
  (alien-callable-function 'add-two-unsigned-long-longs))
(with-test (:name :unsigned-long-long-callback-arg)
  (assert (= (alien-funcall *add-two-unsigned-long-longs*
                            (ash 1 62)
                            (ash 1 62))
             (ash 1 63))))

;;; test for callbacks of various arities
;;; CLH 2005-12-21

(defmacro alien-apply-form (f args)
  `(let ((a ,args))
     `(alien-funcall ,,f ,@a)))

(defmacro alien-apply (f &rest args)
  `(eval (alien-apply-form ,f ,@args)))

(defun iota (x) (if (equalp x 1) (list x) (cons x (iota (1- x)))))

(defparameter *type-abbreviations*
  '((sb-alien:char . "c")
    (sb-alien:unsigned-char . "uc")
    (sb-alien:short . "h")
    (sb-alien:unsigned-short . "uh")
    (sb-alien:int . "i")
    (sb-alien:unsigned-int . "ui")
    ((sb-alien:integer 64) . "l")
    ((sb-alien:unsigned 64) . "ul")
    (sb-alien:long-long . "ll")
    (sb-alien:unsigned-long-long . "ull")
    (sb-alien:float . "f")
    (sb-alien:double . "d")))

(defun parse-callback-arg-spec (spec)
  (let ((l (coerce spec 'list)))
    (loop for g in l by #'cddr
       collect (car (rassoc (string-downcase g) *type-abbreviations* :test #'equal)))))

(defmacro define-callback-adder (&rest types)
  (let* ((fname (format nil "*add-~{~A~^-~}*"
                        (mapcar
                         #'(lambda (x)
                             (cdr (assoc x *type-abbreviations*)))
                         (mapcar
                          #'(lambda (y) (find-symbol (string-upcase y) 'sb-alien))
                          (cdr types)))))
         (arg-types (cdr types))
         (args (sb-int:make-gensym-list (length arg-types)))
         (typed-lambda-list (mapcar (lambda (type arg)
                                      (list arg type))
                                    arg-types args))
         (name (gensym "CALLBACK-ADDER-")))
    `(progn
       (define-alien-callable ,name
           ,(car types) ,typed-lambda-list
         (+ ,@args))
       (defvar ,(intern (string-upcase fname))
         (alien-callable-function ',name)))))

(with-test (:name :define-2-int-callback)
  (define-callback-adder int int int))
(with-test (:name :call-2-int-callback)
  (assert (= (alien-apply *add-i-i* (iota 2)) 3)))

(with-test (:name :define-3-int-callback)
  (define-callback-adder int int int int))
(with-test (:name :call-3-int-callback)
  (assert (= (alien-apply *add-i-i-i* (iota 3)) 6)))

(with-test (:name :define-4-int-callback)
  (define-callback-adder int int int int int))
(with-test (:name :call-4-int-callback)
  (assert (= (alien-apply *add-i-i-i-i* (iota 4)) 10)))

(with-test (:name :define-5-int-callback)
  (define-callback-adder int int int int int int))
(with-test (:name :call-5-int-callback)
  (assert (= (alien-apply *add-i-i-i-i-i* (iota 5)) 15)))

(with-test (:name :define-6-int-callback)
  (define-callback-adder int int int int int int int))
(with-test (:name :call-6-int-callback)
  (assert (= (alien-apply *add-i-i-i-i-i-i* (iota 6)) 21)))

(with-test (:name :define-7-int-callback)
  (define-callback-adder int int int int int int int int))
(with-test (:name :call-7-int-callback)
  (assert (= (alien-apply *add-i-i-i-i-i-i-i* (iota 7)) 28)))

(with-test (:name :define-8-int-callback)
  (define-callback-adder int int int int int int int int int))
(with-test (:name :call-8-int-callback)
  (assert (= (alien-apply *add-i-i-i-i-i-i-i-i* (iota 8)) 36)))

(with-test (:name :define-9-int-callback)
  (define-callback-adder int int int int int int int int int int))
(with-test (:name :call-9-int-callback)
  (assert (= (alien-apply *add-i-i-i-i-i-i-i-i-i* (iota 9)) 45)))

(with-test (:name :define-10-int-callback)
  (define-callback-adder int int int int int int int int int int int))
(with-test (:name :call-10-int-callback)
  (assert (= (alien-apply *add-i-i-i-i-i-i-i-i-i-i* (iota 10)) 55)))

(with-test (:name :define-11-int-callback)
  (define-callback-adder int int int int int int int int int int int int))
(with-test (:name :call-11-int-callback)
  (assert (= (alien-apply *add-i-i-i-i-i-i-i-i-i-i-i* (iota 11)) 66)))

(with-test (:name :define-12-int-callback)
  (define-callback-adder int int int int int int int int int int int int int))
(with-test (:name :call-12-int-callback)
  (assert (= (alien-apply *add-i-i-i-i-i-i-i-i-i-i-i-i* (iota 12)) 78)))

(with-test (:name :define-2-float-callback)
  (define-callback-adder float float float))
(with-test (:name :call-2-float-callback)
  (assert (= (alien-apply *add-f-f* (iota 2.0s0)) 3.0s0)))

(with-test (:name :define-3-float-callback)
  (define-callback-adder float float float float))
(with-test (:name :call-3-float-callback)
  (assert (= (alien-apply *add-f-f-f* (iota 3.0s0)) 6.0s0)))

(with-test (:name :define-4-float-callback)
  (define-callback-adder float float float float float))
(with-test (:name :call-4-float-callback)
  (assert (= (alien-apply *add-f-f-f-f* (iota 4.0s0)) 10.0s0)))

(with-test (:name :define-5-float-callback)
  (define-callback-adder float float float float float float))
(with-test (:name :call-5-float-callback)
  (assert (= (alien-apply *add-f-f-f-f-f* (iota 5.0s0)) 15.0s0)))

(with-test (:name :define-6-float-callback)
  (define-callback-adder float float float float float float float))
(with-test (:name :call-6-float-callback)
  (assert (= (alien-apply *add-f-f-f-f-f-f* (iota 6.0s0)) 21.0s0)))

(with-test (:name :define-7-float-callback)
  (define-callback-adder float float float float float float float float))
(with-test (:name :call-7-float-callback)
  (assert (= (alien-apply *add-f-f-f-f-f-f-f* (iota 7.0s0)) 28.0s0)))

(with-test (:name :define-8-float-callback)
  (define-callback-adder float float float float float float float float float))
(with-test (:name :call-8-float-callback)
  (assert (= (alien-apply *add-f-f-f-f-f-f-f-f* (iota 8.0s0)) 36.0s0)))

(with-test (:name :define-9-float-callback)
  (define-callback-adder float float float float float float float float float float))
(with-test (:name :call-9-float-callback)
  (assert (= (alien-apply *add-f-f-f-f-f-f-f-f-f* (iota 9.0s0)) 45.0s0)))

(with-test (:name :define-10-float-callback)
  (define-callback-adder float float float float float float float float float float float))
(with-test (:name :call-10-float-callback)
  (assert (= (alien-apply *add-f-f-f-f-f-f-f-f-f-f* (iota 10.0s0)) 55.0s0)))

(with-test (:name :define-11-float-callback)
  (define-callback-adder float float float float float float float float float float float float))
(with-test (:name :call-11-float-callback)
  (assert (= (alien-apply *add-f-f-f-f-f-f-f-f-f-f-f* (iota 11.0s0)) 66.0s0)))

(with-test (:name :define-12-float-callback)
  (define-callback-adder float float float float float float float float float float float float float))
(with-test (:name :call-12-float-callback)
  (assert (= (alien-apply *add-f-f-f-f-f-f-f-f-f-f-f-f* (iota 12.0s0)) 78.0s0)))

(with-test (:name :define-2-double-callback)
  (define-callback-adder double double double))
(with-test (:name :call-2-double-callback)
  (assert (= (alien-apply *add-d-d* (iota 2.0d0)) 3.0d0)))

(with-test (:name :define-3-double-callback)
  (define-callback-adder double double double double))
(with-test (:name :call-3-double-callback)
  (assert (= (alien-apply *add-d-d-d* (iota 3.0d0)) 6.0d0)))

(with-test (:name :define-4-double-callback)
  (define-callback-adder double double double double double))
(with-test (:name :call-4-double-callback)
  (assert (= (alien-apply *add-d-d-d-d* (iota 4.0d0)) 10.0d0)))

(with-test (:name :define-5-double-callback)
  (define-callback-adder double double double double double double))
(with-test (:name :call-5-double-callback)
  (assert (= (alien-apply *add-d-d-d-d-d* (iota 5.0d0)) 15.0d0)))

(with-test (:name :define-6-double-callback)
  (define-callback-adder double double double double double double double))
(with-test (:name :call-6-double-callback)
  (assert (= (alien-apply *add-d-d-d-d-d-d* (iota 6.0d0)) 21.0d0)))

(with-test (:name :define-7-double-callback)
  (define-callback-adder double double double double double double double double))
(with-test (:name :call-7-double-callback)
  (assert (= (alien-apply *add-d-d-d-d-d-d-d* (iota 7.0d0)) 28.0d0)))

(with-test (:name :define-8-double-callback)
  (define-callback-adder double double double double double double double double double))
(with-test (:name :call-8-double-callback)
  (assert (= (alien-apply *add-d-d-d-d-d-d-d-d* (iota 8.0d0)) 36.0d0)))

(with-test (:name :define-9-double-callback)
  (define-callback-adder double double double double double double double double double double))
(with-test (:name :call-9-double-callback)
  (assert (= (alien-apply *add-d-d-d-d-d-d-d-d-d* (iota 9.0d0)) 45.0d0)))

(with-test (:name :define-10-double-callback)
  (define-callback-adder double double double double double double double double double double double))
(with-test (:name :call-10-double-callback)
  (assert (= (alien-apply *add-d-d-d-d-d-d-d-d-d-d* (iota 10.0d0)) 55.0d0)))

(with-test (:name :define-11-double-callback)
  (define-callback-adder double double double double double double double double double double double double))
(with-test (:name :call-11-double-callback)
  (assert (= (alien-apply *add-d-d-d-d-d-d-d-d-d-d-d* (iota 11.0d0)) 66.0d0)))

(with-test (:name :define-12-double-callback)
  (define-callback-adder double double double double double double double double double double double double double))
(with-test (:name :call-12-double-callback)
  (assert (= (alien-apply *add-d-d-d-d-d-d-d-d-d-d-d-d* (iota 12.0d0)) 78.0d0)))

(with-test (:name :define-int-float-callback)
  (define-callback-adder float int float))
(with-test (:name :call-int-float-callback)
  (assert (= (alien-funcall *add-i-f* 1 2.0s0) 3.0s0)))

(with-test (:name :define-float-int-callback)
  (define-callback-adder float float int))
(with-test (:name :call-float-int-callback)
  (assert (= (alien-funcall *add-f-i* 2.0s0 1) 3.0s0)))

(with-test (:name :define-int-double-callback)
  (define-callback-adder double int double))
(with-test (:name :call-int-double-callback)
  (assert (= (alien-funcall *add-i-d* 1 2.0d0) 3.0d0)))

(with-test (:name :define-double-int-callback)
  (define-callback-adder double double int))
(with-test (:name :call-double-int-callback)
  (assert (= (alien-funcall *add-d-i* 2.0d0 1) 3.0d0)))

(with-test (:name :define-double-float-callback)
  (define-callback-adder double double float))
(with-test (:name :call-double-float-callback)
  (assert (= (alien-funcall *add-d-f* 2.0d0 1.0s0) 3.0d0)))

(with-test (:name :define-float-double-callback)
  (define-callback-adder double float double))
(with-test (:name :call-float-double-callback)
  (assert (= (alien-funcall *add-f-d* 1.0s0 2.0d0) 3.0d0)))

(with-test (:name :define-double-float-int-callback)
  (define-callback-adder double double float int))
(with-test (:name :call-double-float-int-callback)
  (assert (= (alien-funcall *add-d-f-i* 2.0d0 1.0s0 1) 4.0d0)))

(with-test (:name :define-float-float-double-callback)
  (define-callback-adder double float float double))
(with-test (:name :call-float-float-double-callback)
  (assert (= (alien-funcall *add-f-f-d* 2.0s0 1.0s0 3.0d0) 6.0d0)))

(with-test (:name :define-int-float-double-callback)
  (define-callback-adder double int float double))
(with-test (:name :call-int-float-double-callback)
  (assert (= (alien-funcall *add-i-f-d* 1 1.0s0 2.0d0) 4.0d0)))

(with-test (:name :define-int-ulonglong-callback)
  (define-callback-adder unsigned-long-long int unsigned-long-long))
(with-test (:name :call-int-ulonglong-callback)
  (assert (= (alien-funcall *add-i-ull* 1 #x200000003) #x200000004)))

(with-test (:name :define-int-int-int-int-int-ulonglong-callback)
  (define-callback-adder unsigned-long-long int int int int int unsigned-long-long))
(with-test (:name :call-int-int-int-int-int-ulonglong-callback)
  (assert (= (alien-funcall *add-i-i-i-i-i-ull* 0 0 0 0 1 #x200000003) #x200000004)))

(with-test (:name :with-alien-callable)
  (with-alien-callable ((callable int ((x int) (y int))
                          (+ x y)))
    (assert (= (alien-funcall callable 1 2) 3))))

(with-test (:name :with-alien-callable-invalidated)
  (let (escape)
    (with-alien-callable ((callable int ((x int) (y int))
                            (+ x y)))
      (setq escape callable)
      (assert (= (alien-funcall callable 1 2) 3))
      (assert (= (alien-funcall escape 2 3) 5)))
    (multiple-value-bind (res err)
        (ignore-errors (alien-funcall escape 2 3))
      (assert (and (not res) (typep err 'error))))))

(with-test (:name :with-alien-callable.closure)
  ;; Ensure the same sap is reused.
  (let (sap)
    (dotimes (i 9)
      (with-alien-callable ((callable int ((x int) (y int))
                              (+ x y i)))
        (unless sap
          (setq sap (alien-sap callable)))
        (assert (sb-sys:sap= sap (alien-sap callable)))
        (assert (= (alien-funcall callable 1 2) (+ 3 i)))))))

#+(or (and linux arm64) x86-64)
(progn
(defvar *got-arg*)
(define-alien-callable intercepted-tan double ((x double))
  (setf *got-arg* x)
  ;; we'd have to do something to get the actual underlying function.
  ;; For purposes of this test, just return anything.
  42.0d0)
(with-test (:name :trace-foreign-call)
  (let (restorer result)
    (unwind-protect
         (progn
           (setq restorer
                 (sb-alien-internals:override-alien-linkage-entrypoint
                  "tan" 'intercepted-tan))
           (setq result (tan (opaque-identity 0d0))))
      (setf (sb-sys:sap-ref-word (car restorer) 0) (cdr restorer)))
    (assert (eql *got-arg* 0d0))
    (assert (= result 42.0d0))
    (assert (eql (tan (opaque-identity 0d0)) 0d0))))) ; back to normal

(with-test (:name :many-callbacks)
  (labels ((test (n callbacks)
             (if (= n 400)
                 (loop for callback in callbacks
                       for i downfrom (1- n)
                       do (assert (= (alien-funcall callback 1000) (+ 1000 i))))
                 (with-alien-callable ((add int ((x int)) (+ x n)))
                   (test (1+ n) (cons add callbacks))))))
    (test 0 '())))

;;; These pop their arguments.
#+x86
(with-test (:name :stdcall-callbacks)
  (with-alien-callable ((integer (:stdcall (signed 64)) ((x int) (y (signed 64)))
                          (- y x))
                        (float (:stdcall double) ((x double) (y float))
                          (- x y))
                        (none (:stdcall int) () 5))
    (dotimes (i 1000)
      (assert (= (alien-funcall integer i (ash 1 40)) (- (ash 1 40) i)))
      (assert (= (alien-funcall float 3d0 1f0) 2d0))
      (assert (= (alien-funcall none) 5)))))
