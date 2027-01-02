(defstruct root)
(defstruct (subtype1 (:include root)))
(defstruct (subtype2 (:include root)))

(defun swap-subtype (x)
  (declare (root x))
  (cond ((subtype1-p x)
         (setf (sb-kernel:%instance-layout x) #.(sb-kernel:find-layout 'subtype2)))
        ((subtype2-p x)
         (setf (sb-kernel:%instance-layout x) #.(sb-kernel:find-layout 'subtype1)))))

(defun way1 (a b) (and (root-p a) (root-p b) (eq (type-of a) (type-of b)))) ; transforms
(defun way2.1 (a b) (declare (root a)) (eq (type-of a) (type-of b))) ; transforms
(defun way2.2 (a b) (eq (type-of (the root a)) (type-of b))) ; transforms
(defun way2.3 (a b) (eq (class-of (the root a)) (class-of b))) ; transforms
(defun way3.1 (a b) (declare (root b)) (eq (type-of a) (type-of b))) ; transforms
(defun way3.2 (a b) (eq (type-of a) (type-of (the root b)))) ; does not transform but should
(defun way4 (a b) ; does not and should not transform
  (and (root-p a)
       (root-p b)
       (eq (prog1 (type-of a) (swap-subtype a)) (type-of b))))

(with-test (:name :eq-type-of-type-of.1)
  (compile 'way1)
  (assert (way1 (make-root) (make-root)))
  (assert (way1 (make-subtype1) (make-subtype1)))
  (assert (not (way1 (make-subtype2) (make-root))))
  (assert (not (way1 #p"a" #p"b"))))

(with-test (:name :eq-type-of-type-of.2)
  (macrolet ((try (way)
               `(progn
                  (compile ',way)
                  (assert (,way (make-root) (make-root)))
                  (assert (,way (make-subtype1) (make-subtype1)))
                  (assert (not (,way (make-subtype1) (make-root))))
                  (assert (not (,way (make-subtype1) #p"b"))) ; 2nd arg is arbitrary
                  (assert (not (,way (make-subtype1) #'car)))
                  (assert (not (,way (make-subtype1) 5))))))
    (try way2.1)
    (try way2.2)
    (try way2.3)))

(with-test (:name :eq-type-of-type-of.3)
  (macrolet ((try (way)
               `(progn (compile ',way)
                       (assert (,way (make-root) (make-root)))
                       (assert (,way (make-subtype1) (make-subtype1)))
                       (assert (not (,way (make-subtype1) (make-root))))
                       (assert (not (,way #p"a" (make-subtype1)))) ; 1st arg is arbitrary
                       (assert (not (,way #'car (make-subtype1))))
                       (assert (not (,way 5 (make-subtype1)))))))
    (try way3.1)
    ;; try (way3.2)
    ))

(with-test (:name :eq-type-of-type-of.4)
  (compile 'way4)
  (let ((x (make-subtype1))
        (y (make-subtype2)))
    ;; the funky function changes the layout of X which means that if the test of its layout
    ;; were delayed until the EQ as the vop would do, it would incorrectly get T as the answer.
    (assert (not (way4 x y)))
    (assert (eq (sb-kernel:layout-of x) (sb-kernel:layout-of y)))))

(with-test (:name :or-complex-members)
  (checked-compile-and-assert
      ()
      `(lambda (x)
         (typep x '(and number (not (eql #C(1 2d0))))))
    ((1) t)
    ((#C(1 2d0)) nil)
    ((#C(1 3d0)) t))
  (checked-compile-and-assert
      ()
      `(lambda (x)
         (typep x '(or real (complex single-float) (complex rational) (eql #C(1 2d0)))))
    ((1) t)
    ((#C(1 2)) t)
    ((#C(1 3d0)) nil)
    ((#C(1 2d0)) t)))

(with-test (:name :source-transform-union-typep)
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (x)
        (typep x '(or (and real (not fixnum)) (satisfies oddp))))
    ((3) t)
    ((2) nil)))

(defstruct sealed-struct a)
(declaim (freeze-type sealed-struct))

(with-test (:name :source-transform-intersection-typep)
  (let ((a (make-sealed-struct :a 1))
         (b (make-sealed-struct :a 2)))
    (checked-compile-and-assert
        (:optimize :default)
        `(lambda (x)
           (typep x '(and sealed-struct (not (eql ,a)))))
      ((a) nil)
      ((b) t)
      ((3) nil))))

(with-test (:name :grouped-array-types)
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (x)
         (typep x '(and (or (array t) (array fixnum)) (not simple-array))))
    (((make-array 1)) nil)
    (((make-array 1 :element-type 'fixnum)) nil)
    (((make-array 1 :adjustable t)) t)
    (((make-array 1 :element-type 'fixnum :adjustable t)) t)))

(with-test (:name :test-array-dimensions)
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (x)
         (declare ((or fixnum (simple-array t (* *))) x))
         (typep x '(simple-array t (1 2))))
    ((0) nil)
    ((#2A((0 0))) t)
    ((#2A((0))) nil)))

(with-test (:name :%other-pointer-subtype-p)
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (x)
         (declare ((array * (* *)) x))
         (typep x 'simple-array))
    (((make-array '(1 1))) t)
    (((make-array '(1 1) :adjustable t)) nil)))

(with-test (:name :delay-instance-typep)
  (assert-type
   (lambda (x y)
     (when (typep x 'fixnum)
       (let ((v x))
         (when (consp x) (setq v y))
         (streamp v))))
   null))
