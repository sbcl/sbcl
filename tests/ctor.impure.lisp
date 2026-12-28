;;;; gray-box testing of the constructor optimization machinery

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

(load "compiler-test-util.lisp")

(defpackage "CTOR-TEST"
  (:use "CL" "TEST-UTIL" "COMPILER-TEST-UTIL"))

(in-package "CTOR-TEST")

(defclass no-slots () ())

(defun make-no-slots ()
  (make-instance 'no-slots))
(compile 'make-no-slots)

(defmethod update-instance-for-redefined-class
    ((object no-slots) added discarded plist &rest initargs)
  (declare (ignore initargs))
  (error "Called U-I-F-R-C on ~A" object))

(assert (typep (make-no-slots) 'no-slots))

(make-instances-obsolete 'no-slots)

(assert (typep (make-no-slots) 'no-slots))
(assert (typep (funcall (gethash '(sb-pcl::ctor no-slots nil) sb-pcl::*all-ctors*)) 'no-slots))

(defclass one-slot ()
  ((a :initarg :a)))

(defun make-one-slot-a (a)
  (make-instance 'one-slot :a a))
(compile 'make-one-slot-a)
(defun make-one-slot-noa ()
  (make-instance 'one-slot))
(compile 'make-one-slot-noa)

(defmethod update-instance-for-redefined-class
    ((object one-slot) added discarded plist &rest initargs)
  (declare (ignore initargs))
  (error "Called U-I-F-R-C on ~A" object))

(assert (= (slot-value (make-one-slot-a 3) 'a) 3))
(assert (not (slot-boundp (make-one-slot-noa) 'a)))

(make-instances-obsolete 'one-slot)

(assert (= (slot-value (make-one-slot-a 3) 'a) 3))
(assert (= (slot-value (funcall (gethash '(sb-pcl::ctor one-slot nil :a sb-pcl::\.p0.) sb-pcl::*all-ctors*)
                                4) 'a) 4))
(assert (not (slot-boundp (make-one-slot-noa) 'a)))
(assert (not (slot-boundp (funcall (gethash '(sb-pcl::ctor one-slot nil) sb-pcl::*all-ctors*)) 'a)))

(defclass one-slot-superclass ()
  ((b :initarg :b)))
(defclass one-slot-subclass (one-slot-superclass)
  ())

(defun make-one-slot-subclass (b)
  (make-instance 'one-slot-subclass :b b))
(compile 'make-one-slot-subclass)

(defmethod update-instance-for-redefined-class
    ((object one-slot-superclass) added discarded plist &rest initargs)
  (declare (ignore initargs))
  (error "Called U-I-F-R-C on ~A" object))

(assert (= (slot-value (make-one-slot-subclass 2) 'b) 2))

(make-instances-obsolete 'one-slot-subclass)

(assert (= (slot-value (make-one-slot-subclass 2) 'b) 2))
(assert (= (slot-value (funcall (gethash '(sb-pcl::ctor one-slot-subclass nil :b sb-pcl::\.p0.) sb-pcl::*all-ctors*)
                                3) 'b) 3))
(make-instances-obsolete 'one-slot-superclass)

(assert (= (slot-value (make-one-slot-subclass 2) 'b) 2))
(assert (= (slot-value (funcall (gethash '(sb-pcl::ctor one-slot-subclass nil :b sb-pcl::\.p0.) sb-pcl::*all-ctors*)
                                4) 'b) 4))

;;; Tests for CTOR optimization of non-constant class args and constant class object args
(defun find-ctor-caches (fun)
  (remove-if-not (lambda (value)
                   (and (consp value) (eq 'sb-pcl::ctor-cache (car value))))
                 (find-code-constants fun)))

(let* ((transform (sb-int:info :function :source-transform 'make-instance))
       (opt 0)
       (wrapper (lambda (form env)
                  (multiple-value-bind (res give-up) (funcall transform form env)
                    (unless give-up
                      (incf opt))
                    (values res give-up)))))
  (sb-ext:without-package-locks
    (unwind-protect
         (progn
           (setf (sb-int:info :function :source-transform 'make-instance) wrapper)
           (with-test (:name (make-instance :non-constant-class))
             (assert (= 0 opt))
             (let ((f (checked-compile `(lambda (class)
                                          (make-instance class :b t)))))
               (assert (= 1 (length (find-ctor-caches f))))
               (assert (= 1 opt))
               (assert (typep (funcall f 'one-slot-subclass) 'one-slot-subclass))))
           (with-test (:name (make-instance :constant-class-object))
             (let ((f (checked-compile `(lambda ()
                                          (make-instance ,(find-class 'one-slot-subclass) :b t)))))
               (assert (not (find-ctor-caches f)))
               (assert (= 2 opt))
               (assert (typep (funcall f) 'one-slot-subclass))))
           (with-test (:name (make-instance :constant-non-std-class-object))
             (let ((f (checked-compile `(lambda ()
                                          (make-instance ,(find-class 'structure-object))))))
               (assert (not (find-ctor-caches f)))
               (assert (= 3 opt))
               (assert (typep (funcall f) 'structure-object))))
           (with-test (:name (make-instance :constant-non-std-class-name))
             (let ((f (checked-compile `(lambda ()
                                          (make-instance 'structure-object)))))
               (assert (not (find-ctor-caches f)))
               (assert (= 4 opt))
               (assert (typep (funcall f) 'structure-object))))
           (with-test (:name (make-instance :transform-give-up))
             (let ((f (checked-compile `(lambda ()
                                          (make-instance 'one-slot-subclass :b 3 :allow-other-keys t)))))
               (assert (= 4 opt))
               (assert (= 3 (slot-value (funcall f) 'b))))))
      (setf (sb-int:info :function :source-transform 'make-instance) transform))))

(with-test (:name (make-instance :ctor-inline-cache-resize))
  (let* ((f (checked-compile `(lambda (name) (make-instance name))))
         (classes (loop repeat (* 2 sb-pcl:+ctor-table-max-size+)
                        collect (class-name (eval `(defclass ,(gentemp) () ())))))
         (count 0)
         (caches (find-ctor-caches f))
         (cache (pop caches)))
    (assert cache)
    (assert (not caches))
    (assert (not (cdr cache)))
    (dolist (class classes)
      (assert (typep (funcall f (if (oddp count) class (find-class class))) class))
      (incf count)
      (cond ((<= count sb-pcl:+ctor-list-max-size+)
             (unless (consp (cdr cache))
               (error "oops, wanted list cache, got: ~S" cache))
             (unless (= count (length (cdr cache)))
               (error "oops, wanted ~S elts in cache, got: ~S" count cache)))
            (t
             (assert (simple-vector-p (cdr cache))))))
    (dolist (class classes)
      (assert (typep (funcall f (if (oddp count) class (find-class class))) class))
      (incf count))))

;;; Make sure we get default initargs right with on the FAST-MAKE-INSTANCE path CTORs
(defclass some-class ()
  ((aroundp :initform nil :reader aroundp))
  (:default-initargs :x :success1))

(defmethod shared-initialize :around ((some-class some-class) slots &key (x :fail?))
  (unless (eq x :success1)
    (error "Default initarg lossage"))
  (setf (slot-value some-class 'aroundp) t)
  (when (next-method-p)
    (call-next-method)))

(with-test (:name (make-instance :ctor-default-initargs-1))
  (assert (aroundp (eval `(make-instance 'some-class))))
  (let ((fun (checked-compile `(lambda () (make-instance 'some-class)))))
    (assert (aroundp (funcall fun)))
    ;; make sure we tested what we think we tested...
    (let ((ctors (find-anonymous-callees fun :type 'sb-pcl::ctor)))
      (assert ctors)
      (assert (not (cdr ctors)))
      (assert (asm-search "FAST-MAKE-INSTANCE" (car ctors))))))

;;; Make sure we get default initargs right with on the FAST-MAKE-INSTANCE path CTORs
;;; in more interesting cases as well...
(defparameter *some-counter* 0)
(let* ((x 'success2))
  (defclass some-class2 ()
    ((aroundp :initform nil :reader aroundp))
    (:default-initargs :x (progn (incf *some-counter*) x))))

(defmethod shared-initialize :around ((some-class some-class2) slots &key (x :fail2?))
  (unless (eq x 'success2)
    (error "Default initarg lossage"))
  (setf (slot-value some-class 'aroundp) t)
  (when (next-method-p)
    (call-next-method)))

(with-test (:name (make-instance :ctor-default-initargs-2))
  (assert (= 0 *some-counter*))
  (assert (aroundp (eval `(make-instance 'some-class2))))
  (assert (= 1 *some-counter*))
  (let ((fun (checked-compile `(lambda () (make-instance 'some-class2)))))
    (assert (= 1 *some-counter*))
    (assert (aroundp (funcall fun)))
    (assert (= 2 *some-counter*))
    ;; make sure we tested what we think we tested...
    (let ((ctors (find-anonymous-callees fun :type 'sb-pcl::ctor)))
      (assert ctors)
      (assert (not (cdr ctors)))
      (assert (asm-search "FAST-MAKE-INSTANCE" (car ctors))))))

;;; No compiler notes, please
(locally (declare (optimize safety))
  (defclass type-check-thing ()
    ((slot :type (integer 0) :initarg :slot))))
(with-test (:name (make-instance :no-compile-note-at-runtime))
  (let ((fun (checked-compile `(lambda (x)
                                 (declare (optimize safety))
                                 (make-instance 'type-check-thing :slot x)))))
    (handler-bind ((sb-ext:compiler-note #'error))
      (funcall fun 41)
      (funcall fun 13))))

;;; NO-APPLICABLE-METHOD called
(defmethod no-applicable-method ((gf (eql #'make-instance)) &rest args)
  (cons :no-applicable-method args))
(with-test (:name :constant-invalid-class-arg)
  (checked-compile-and-assert ()
      `(lambda (x) (make-instance "FOO" :quux x))
    ((14) '(:no-applicable-method "FOO" :quux 14)))
  (checked-compile-and-assert ()
      `(lambda (x y) (make-instance ''abc 'zot x 'bar y))
    ((1 2) '(:no-applicable-method 'abc zot 1 bar 2))))

(with-test (:name :variable-invalid-class-arg)
  (checked-compile-and-assert ()
      `(lambda (c x) (make-instance c :quux x))
    (("FOO" 14) '(:no-applicable-method "FOO" :quux 14)))
  (checked-compile-and-assert ()
      `(lambda (c x y) (make-instance c 'zot x 'bar y))
    ((''abc 1 2) '(:no-applicable-method 'abc zot 1 bar 2))))

(defclass sneaky-class (standard-class)
  ())

(defmethod sb-mop:validate-superclass ((class sneaky-class) (super standard-class))
  t)

(defclass sneaky ()
  ((dirty :initform nil :accessor dirty-slots)
   (a :initarg :a :reader sneaky-a)
   (b :initform "b" :reader sneaky-b)
   (c :accessor sneaky-c))
  (:metaclass sneaky-class))

(defvar *supervising* nil)

(defmethod (setf sb-mop:slot-value-using-class)
    :before (value (class sneaky-class) (instance sneaky) slotd)
  (unless *supervising*
    (let ((name (sb-mop:slot-definition-name slotd))
          (*supervising* t))
      (when (slot-boundp instance 'dirty)
        (pushnew name (dirty-slots instance))))))

(with-test (:name (make-instance :setf-slot-value-using-class-hits-other-slots))
  (let ((fun (checked-compile `(lambda (a c)
                                 (let ((i (make-instance 'sneaky :a a)))
                                   (setf (sneaky-c i) c)
                                   i)))))
    (loop repeat 3
          do (let ((i (funcall fun "a" "c")))
               (assert (equal '(c b a) (dirty-slots i)))
               (assert (equal "a" (sneaky-a i)))
               (assert (equal "b" (sneaky-b i)))
               (assert (equal "c" (sneaky-c i)))))))

(defclass bug-728650-base ()
  ((value
    :initarg :value
    :initform nil)))

(defmethod initialize-instance :after ((instance bug-728650-base) &key)
  (with-slots (value) instance
    (unless value
      (error "Impossible! Value slot not initialized in ~S" instance))))

(defclass bug-728650-child-1 (bug-728650-base)
  ())

(defmethod initialize-instance :around ((instance bug-728650-child-1) &rest initargs &key)
  (apply #'call-next-method instance :value 'provided-by-child-1 initargs))

(defclass bug-728650-child-2 (bug-728650-base)
  ())

(defmethod initialize-instance :around ((instance bug-728650-child-2) &rest initargs &key)
  (let ((foo (make-instance 'bug-728650-child-1)))
    (apply #'call-next-method instance :value foo initargs)))

(with-test (:name :bug-728650)
  (let ((child1 (slot-value (make-instance 'bug-728650-child-2) 'value)))
    (assert (typep child1 'bug-728650-child-1))
    (assert (eq 'provided-by-child-1 (slot-value child1 'value)))))

(defclass test-fancy-cnm () ((a :initarg :a)))
(defmethod initialize-instance :around ((self test-fancy-cnm) &rest args)
  ;; WALK-METHOD-LAMBDA would get to the second form of CALL-NEXT-METHOD
  ;; and set the CALL-NEXT-METHOD-P flag to :SIMPLE
  ;; even though it had already been set to T by the earlier call.
  (if t
      (call-next-method self :a `(expect-this ,(getf args :a)))
      (call-next-method)))
(defun fancy-cnm-in-ii-test (x) (make-instance 'test-fancy-cnm :a x))
(with-test (:name :bug-1397454)
  (assert (equal (slot-value (fancy-cnm-in-ii-test 'hi) 'a)
                 '(expect-this hi))))

(with-test (:name (make-instance :ctor
                   :constant-initarg :constant-redefinition
                   :bug-1644944))
  (let ((class-name (gensym))
        (slot-name (gensym))
        (all-specs '()))
    (eval `(defclass ,class-name () ((,slot-name :initarg :s
                                                 :reader ,slot-name))))
    (flet ((define-constant (name value)
             (handler-bind ((sb-ext:defconstant-uneql #'continue))
               (eval `(defconstant ,name ',value))))
           (make (value)
             (checked-compile
              `(lambda ()
                 (make-instance ',class-name :s ,value))))
           (check (&rest specs)
             (setf all-specs (append all-specs specs))
             (loop :for (fun expected) :on all-specs :by #'cddr
                :do (assert (eql (funcall (symbol-function slot-name)
                                          (funcall fun))
                                 expected)))))
      ;; Test constructors using the constant symbol and the relevant
      ;; constant values.
      (let ((constant-name (gensym)))
        (define-constant constant-name 1)
        (destructuring-bind (f-1-c f-1-1 f-1-2)
            (mapcar #'make `(,constant-name 1 2))
          (check f-1-c 1 f-1-1 1 f-1-2 2))

        ;; Redefining the constant must not affect the existing
        ;; constructors. New constructors must use the new value.
        (define-constant constant-name 2)
        (destructuring-bind (f-2-c f-2-1 f-2-2)
            (mapcar #'make `(,constant-name 1 2))
          (check f-2-c 2 f-2-1 1 f-2-2 2))

        ;; Same for non-atom values, with the additional complication of
        ;; preserving (non-)same-ness.
        (let ((a1 '(:a)) (a2 '(:a)) (b '(:b)))
          (define-constant constant-name a1)
          (destructuring-bind (f-3-c f-3-a1 f-3-a2 f-3-b)
              (mapcar #'make (list constant-name `',a1 `',a2 `',b))
            (check f-3-c a1 f-3-a1 a1 f-3-a2 a2 f-3-b b))
          (define-constant constant-name b)
          (destructuring-bind (f-4-c f-4-a1 f-4-a2 f-4-b)
              (mapcar #'make (list constant-name `',a1 `',a2 `',b))
            (check f-4-c b f-4-a1 a1 f-4-a2 a2 f-4-b b))))

      ;; A different constant with the same value must not cause
      ;; aliasing.
      (let ((constant-name-1 (gensym))
            (constant-name-2 (gensym)))
        (define-constant constant-name-1 1)
        (define-constant constant-name-2 1)
        (destructuring-bind (f-5-d-c f-5-d-1 f-5-d-2)
            (mapcar #'make `(,constant-name-1 1 2))
          (check f-5-d-c 1 f-5-d-1 1 f-5-d-2 2))
        (destructuring-bind (f-5-e-c f-5-e-1 f-5-e-2)
            (mapcar #'make `(,constant-name-2 1 2))
          (check f-5-e-c 1 f-5-e-1 1 f-5-e-2 2))
        (define-constant constant-name-1 2)
        (destructuring-bind (f-6-d-c f-6-d-1 f-6-d-2)
            (mapcar #'make `(,constant-name-1 1 2))
          (check f-6-d-c 2 f-6-d-1 1 f-6-d-2 2))
        (destructuring-bind (f-6-e-c f-6-e-1 f-6-e-2)
            (mapcar #'make `(,constant-name-2 1 2))
          (check f-6-e-c 1 f-6-e-1 1 f-6-e-2 2))))))

(defvar *initialized*)
(defclass methods-1 () ((a :initarg :a :reader methods-a)
                        (b :initarg :b :initform (list 'b) :reader methods-b)
                        (c :initform 'c :reader methods-c)
                        (d)))
(defclass methods-2 (methods-1) () (:default-initargs :d 'default))
(defclass methods-3 (methods-2) () (:default-initargs :a (list 'a)))
(defclass methods-4 (methods-2) ())
(defclass methods-5 (methods-4) ())
(macrolet ((def (function qualifier class &rest lambda-list)
             `(defmethod ,function ,qualifier ((x ,class) ,@lambda-list)
                (push (list ',function ,qualifier ',class
                            ,@(remove '&rest lambda-list)
                            (when (slot-boundp x 'a) (slot-value x 'a))
                            (slot-boundp x 'c)
                            (slot-boundp x 'd))
                      *initialized*)
                ,@(when (eq qualifier :around) '((call-next-method))))))
  (def shared-initialize :after methods-1 slots &rest initargs)
  (def initialize-instance :after methods-2 &rest initargs)
  (def initialize-instance :before methods-4 &rest initargs)
  (def shared-initialize :before methods-4 slots &rest initargs)
  (def initialize-instance :around methods-4 &rest initargs)
  (def initialize-instance :around methods-5 &rest initargs))
(defmethod initialize-instance :after ((x methods-1) &key d) d)

(with-test (:name (make-instance :initialization-methods))
  (flet ((test (function a initargs befores)
           (dotimes (i 6000)
             (let* ((*initialized* nil)
                    (x (funcall function))
                    (class (type-of x)))
               (when (or (< i 3) (> i 5990))
                 (assert (equal (methods-a x) a))
                 (assert (equal (methods-b x) '(b)))
                 (assert (eq (methods-c x) 'c))
                 (assert (not (slot-boundp x 'd)))
                 (assert
                  (equal (reverse *initialized*)
                         `(,@befores
                           (shared-initialize :after methods-1 t ,initargs ,a t nil)
                           ,@(unless (eq class 'methods-1)
                               `((initialize-instance
                                  :after methods-2 ,initargs ,a t nil)))))))))))
    (test (lambda () (make-instance 'methods-1 :a 1 :d 2)) 1 '(:a 1 :d 2) '())
    (test (lambda () (make-instance 'methods-2 :a 1)) 1 '(:a 1 :d default) '())
    (test (lambda () (make-instance 'methods-3)) '(a) '(:a (a) :d default) '())
    (let ((initargs '(:d nil :a 1)))
      (test (lambda () (make-instance 'methods-5 :d nil :a (first '(1))))
            1 initargs
            `((initialize-instance :around methods-5 ,initargs nil nil nil)
              (initialize-instance :around methods-4 ,initargs nil nil nil)
              (initialize-instance :before methods-4 ,initargs nil nil nil)
              (shared-initialize :before methods-4 t ,initargs nil nil nil))))))

(defclass raw-method () ((a :initarg :a :accessor raw-method-a)))
(add-method #'initialize-instance
            (make-instance 'standard-method
                           :qualifiers '(:after)
                           :lambda-list '(x &key)
                           :specializers (list (find-class 'raw-method))
                           :function (lambda (args next)
                                       (assert (null next))
                                       (destructuring-bind (x &key a) args
                                         (setf (raw-method-a x) (list a))))))
(with-test (:name (make-instance :raw-method-function))
  (dotimes (i 3)
    (assert (equal (raw-method-a (make-instance 'raw-method :a i)) (list i)))))

;;; Constructors make instances with a valid layout after the class or a
;;; superclass has been changed.
(defclass obsolete-1 () ((a :initform 1 :accessor obsolete-a)))
(defclass obsolete-2 (obsolete-1) ((b :initarg :b :accessor obsolete-b)))
(defmethod update-instance-for-redefined-class :before
    ((x obsolete-1) added discarded plist &key)
  (declare (ignore added discarded plist))
  (error "~S is new" x))
(with-test (:name (make-instance :after-invalidation))
  (flet ((test ()
           (dolist (x (list (make-instance 'obsolete-1)
                            (make-instance 'obsolete-2 :b (first '(2)))
                            (allocate-instance (find-class 'obsolete-2))))
             (assert (not (sb-kernel:layout-invalid (sb-kernel:%instance-layout x))))
             (assert (eql (slot-boundp x 'a) (slot-boundp x 'a))))))
    (test)
    (make-instances-obsolete 'obsolete-2)
    (test)
    (make-instances-obsolete 'obsolete-1)
    (test)
    (eval '(defclass obsolete-1 () ((c :initform 3) (a :initform 1 :accessor obsolete-a))))
    (test)
    (assert (eql (slot-value (make-instance 'obsolete-2 :b 1) 'c) 3))))

;;; Also when the methods are called rather than a constructor.
(defclass obsolete-fin-1 (sb-mop:funcallable-standard-object) ()
  (:metaclass sb-mop:funcallable-standard-class))
(defclass obsolete-fin-2 (obsolete-fin-1) ()
  (:metaclass sb-mop:funcallable-standard-class))
(with-test (:name (allocate-instance :after-superclass-invalidation))
  (loop for (super sub) in '((obsolete-1 obsolete-2)
                             (obsolete-fin-1 obsolete-fin-2))
        do (funcall (opaque-identity #'allocate-instance) (find-class sub))
           (make-instances-obsolete super)
           (let ((x (funcall (opaque-identity #'allocate-instance)
                             (find-class sub))))
             (assert (not (sb-kernel:layout-invalid
                           (sb-kernel:layout-of x)))))
           (make-instances-obsolete super)
           ;; This used to call UPDATE-INSTANCE-FOR-REDEFINED-CLASS.
           (make-instance (opaque-identity (find-class sub)))))

;;; Common constructors are compiled only when they have been called often.
(defclass closure-1 () ((a :initarg :a) (b :initform nil) (c :initform (list 1)) (d)))
(defclass closure-2 (closure-1) ())
(defmethod initialize-instance :after ((x closure-2) &key a) (setf (slot-value x 'd) a))
(with-test (:name (make-instance :compile-when-called-often))
  (labels ((find-in (x tree)
             (or (eq x tree)
                 (and (consp tree)
                      (or (find-in x (car tree)) (find-in x (cdr tree)))))))
    (dolist (test (list (lambda (a) (values (make-instance 'closure-1 :a a) nil))
                        (lambda (a) (values (make-instance 'closure-2 :a a) t))))
      (let ((compiled 0) (calls 0))
        (sb-int:encapsulate 'sb-pcl::pcl-compile 'count
                            (lambda (compile form &rest args)
                              (when (find-in 'make-instance form)
                                (incf compiled))
                              (apply compile form args)))
        (unwind-protect
             (flet ((test (n)
                      (loop repeat n
                            do (multiple-value-bind (x d) (funcall test (incf calls))
                                 (assert (eql (slot-value x 'a) calls))
                                 (assert (null (slot-value x 'b)))
                                 (assert (equal (slot-value x 'c) '(1)))
                                 (if d
                                     (assert (eql (slot-value x 'd) calls))
                                     (assert (not (slot-boundp x 'd))))))))
               (test 100)
               (assert (= compiled 0))
               (test 10000)
               (assert (= compiled 1)))
          (sb-int:unencapsulate 'sb-pcl::pcl-compile 'count))))))

;;; A constructor that has been called before doesn't wait for other threads.
(defclass closure-3 () ((a :initarg :a)))
(with-test (:name (make-instance :compile-without-waiting) :skipped-on (not :sb-thread))
  (flet ((test (n)
           (loop for i below n
                 do (assert (eql (slot-value (make-instance 'closure-3 :a i) 'a) i)))))
    (test 1)
    (let* ((locked (sb-thread:make-semaphore))
           (done (sb-thread:make-semaphore))
           (thread (sb-thread:make-thread
                    (lambda ()
                      (sb-kernel::with-world-lock ()
                        (sb-thread:signal-semaphore locked)
                        (assert (sb-thread:wait-on-semaphore done :timeout 60)))))))
      (sb-thread:wait-on-semaphore locked)
      (test 20000)
      (sb-thread:signal-semaphore done)
      (sb-thread:join-thread thread))
    (test 20000)))

;;; Errors in initforms and methods show which constructor was running.
(defclass backtrace-1 () ((a :initform (error "initform"))))
(with-test (:name (make-instance :backtrace))
  (let ((backtrace nil))
    (handler-case
        (handler-bind ((error (lambda (c)
                                (declare (ignore c))
                                (setq backtrace (sb-debug:list-backtrace)))))
          (make-instance 'backtrace-1))
      (error ()))
    (assert (assoc '(make-instance backtrace-1) backtrace :test #'equal))))
