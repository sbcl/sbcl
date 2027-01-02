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

;;;; This file of tests was added because the tests in 'compiler.pure.lisp'
;;;; are a total hodgepodge- there is often no hugely compelling reason for
;;;; their being tests of the compiler per se, such as whether
;;;; INPUT-ERROR-IN-COMPILED-FILE is a subclass of SERIOUS-CONDITION;
;;;; in addition to which it is near impossible to wade through the
;;;; ton of nameless, slow, and noisy tests.

#+sb-unicode
(with-test (:name :base-char-p)
  (assert
   (equal (sb-kernel:%simple-fun-type
           (checked-compile
            '(lambda (x)
              (if (sb-kernel:base-char-p x)
                  (characterp x)
                  t))))
          '(function (t) (values (member t) &optional)))))

(with-test (:name :setq-eql)
  (assert
   (equal (sb-kernel:%simple-fun-type
           (checked-compile
            '(lambda (x) (let (y) (setq y x) (eql y x)))))
          '(function (t) (values (member t) &optional)))))

(with-test (:name :setq-lvar-substition)
  (checked-compile-and-assert
      ()
      `(lambda (a b)
         (declare ((integer 0 10) a)
                  (fixnum b))
         (let ((c b))
           (setq b a)
           (eql c b)))
    ((0 2) nil)
    ((0 0) t)))

(with-test (:name :number-comparisons)
  (assert
   (equal (sb-kernel:%simple-fun-type
           (checked-compile
            '(lambda (a)
              (if (< a 0)
                  (typep a '(integer 0 10))
                  nil))))
          '(function (t) (values null &optional))))
  (assert
   (equal (sb-kernel:%simple-fun-type
           (checked-compile
            '(lambda (a)
              (if (= a 30)
                  (typep a '(integer 0 10))
                  nil))))
          '(function (t) (values null &optional)))))

(with-test (:name :=-constraint-complex-no-bounds)
  (checked-compile-and-assert
      ()
      `(lambda (p)
        (let ((x #c(1 2)))
          (when (= x p)
            x)))
    ((#c(1 2)) #c(1 2))
    ((#c(2 1)) nil)))

(with-test (:name :compare-both-operands)
  (checked-compile-and-assert
      ()
      `(lambda (a b)
         (declare (type real a b))
         (if (>= a a)
             (if (= b a)
                 1
                 2)
             t))
    ((0 1) 2)
    ((1 1) 1)))

(with-test (:name :eql-constant)
  (assert
   (equal (third (sb-kernel:%simple-fun-type
                  (checked-compile
                   '(lambda (i)
                     (declare ((integer 0) i))
                     (cond
                       ((= i 0) 3)
                       ((= i 1) 3)
                       (t i))))))
          '(values (integer 2) &optional))))

(with-test (:name :ir1-phases-delay)
  (assert
   (equal (third (sb-kernel:%simple-fun-type
                  (checked-compile
                   '(lambda (n z)
                     (when (typep n 'fixnum)
                       (let ((ar (if (integerp n)
                                     (make-array n)
                                     z)))
                         (declare (type vector ar))
                         (print ar)
                         (array-has-fill-pointer-p ar)))))))
          '(values null &optional))))

(with-test (:name :--sign)
  (assert
   (equal (third (sb-kernel:%simple-fun-type
                  (checked-compile
                   '(lambda (x y)
                     (declare (integer x y))
                     (if (<= x y)
                         (- x y)
                         -10)))))
          '(values (integer * 0) &optional))))

(with-test (:name :--type)
  (assert
   (equal (third (sb-kernel:%simple-fun-type
                  (checked-compile
                   '(lambda (x y)
                     (if (> x y)
                         (- x y)
                         1)))))
          '(values real &optional))))

(with-test (:name :remove-equivalent-blocks-clear-constraints)
  (checked-compile-and-assert
      ()
      `(lambda (a c)
         (declare ((and fixnum unsigned-byte) a)
                  (fixnum c))
         (eql c
              (if (eql a c)
                  c
                  a)))
    ((3 1) nil)
    ((3 3) t)))

(with-test (:name :type-constraint-joining)
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda ()
          (let ((x 'foo))
            (if (read)
                (setq x 3)
                (setq x 5))
            x)))))
    '(values (or (integer 5 5) (integer 3 3)) &optional))))

(with-test (:name :type-constraint-joining.2)
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (x)
          (etypecase x
            (integer (read))
            (float (read)))
          x))))
    '(values (or float integer) &optional))))

(with-test (:name :type-constraint-joining.3)
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (x)
          (if (read)
              (setq x (random 10))
              (setq x (random 10.0)))
          x))))
    '(values (or (single-float 0.0 (10.0)) (mod 10)) &optional))))

(with-test (:name :type-constraint-joining-terminates)
  (checked-compile
   `(lambda (name vop)
      (block foo
        (do* ((block (sb-c::vop-block vop) (sb-c::ir2-block-prev block))
              (last vop (sb-c::ir2-block-last-vop block)))
             (nil)
          (sb-c::aver (eq (sb-c::ir2-block-block block) (sb-c::ir2-block-block (sb-c::vop-block vop))))
          (do ((current last (sb-c::vop-prev current)))
              ((null current))
            (when (eq (sb-c::vop-name current) name)
              (return-from foo current))))))))

(with-test (:name :type-constraint-joining-conflicts)
  (assert (nth-value
           1
           (checked-compile
            '(lambda (y)
               (let ((x 'foo))
                 (ecase y
                   (1 (setq x (random 10)))
                   (2 (setq x (make-array 10)))
                   (3 (setq x (make-hash-table))))
                 (symbol-name x)))
            :allow-warnings t))))

(with-test (:name :type-constraint-joining.eql)
  (assert
   (equal (caddr
           (sb-kernel:%simple-fun-type
            (checked-compile
             `(lambda (x)
                (ecase x
                  (1 (read))
                  (2 (read)))
                x))))
          '(values (integer 1 2) &optional))))

(with-test (:name :type-constraint-joining.</=)
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (x)
                 (declare (integer x))
                 (cond ((= x 20))
                       ((< x 5))
                       ((< x 10))
                       (t (error ""))) x))))
           '(values (or
                     (integer * 9)
                     (integer 20 20))
             &optional))))

(with-test (:name :type-constraint-joining.</=.2)
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (x)
                 (if (typep x 'rational)
                     (cond ((= x 20))
                           ((< x 5))
                           ((< x 10))
                           (t (error "")))
                     (setf x :foo))
                 x))))
           '(values (or
                     (integer 20 20)
                     (rational * (10))
                     (member :foo))
             &optional))))

(with-test (:name :type-constraint-joining.</=.3)
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (x)
                 (cond ((< x 5))
                       ((< x 10))
                       (t (error "")))
                 x))))
           '(values (or
                     (double-float * (10.0d0))
                     (single-float * (10.0))
                     (rational * (10)))
             &optional))))

(with-test (:name :type-constraint-joining.>/=)
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (x)
                 (declare (integer x))
                 (cond ((= x 5))
                       ((> x 20))
                       ((> x 10))
                       (t (error ""))) x))))
           '(values (or
                     (integer 11)
                     (integer 5 5))
             &optional))))

(with-test (:name :type-constraint-joining.complement)
  (assert
   (equal (caddr
           (sb-kernel:%simple-fun-type
            (checked-compile
             `(lambda (x)
                (if (read)
                    (cond ((typep x 'integer)
                           (error ""))
                          (t (print "")))
                    (cond ((typep x 'float)
                           (print ""))
                          (t (error ""))))
                x))))
          '(values (not integer) &optional))))

(with-test (:name (:type-constraint-joining :infinities 1))
  (assert-type
   (lambda (number)
     (declare (type (or number null) number))
     (cond ((null number) nil)
           ((sb-ext:float-nan-p number) :nan)
           ((= number sb-ext:double-float-positive-infinity) :inf)
           ((= number sb-ext:double-float-negative-infinity) :-inf)
           (number)))
   (or (member nil :nan :inf :-inf)
       (and float (not (float #.single-float-negative-infinity #.single-float-negative-infinity))
            (not (float #.single-float-positive-infinity #.single-float-positive-infinity))))))

(with-test (:name (:type-constraint-joining :infinities 2))
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (number)
                 (declare (type (or number null) number))
                 (cond ((null number) nil)
                       ((sb-ext:float-nan-p number) :nan)
                       ((= number sb-ext:double-float-positive-infinity) number)
                       ((= number sb-ext:double-float-negative-infinity) number)
                       (t :number))))))
           `(values (or (single-float ,sb-ext:single-float-negative-infinity
                                      ,sb-ext:single-float-negative-infinity)
                        (double-float ,sb-ext:double-float-negative-infinity
                                      ,sb-ext:double-float-negative-infinity)
                        (single-float ,sb-ext:single-float-positive-infinity
                                      ,sb-ext:single-float-positive-infinity)
                        (double-float ,sb-ext:double-float-positive-infinity
                                      ,sb-ext:double-float-positive-infinity)
                        (member nil :nan :number))
                    &optional))))

(with-test (:name (:type-constraint-joining :infinities 3))
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (number)
                 (declare (type (or number null) number))
                 (cond ((null number) nil)
                       ((sb-ext:float-nan-p number) :nan)
                       ((eql number sb-ext:double-float-positive-infinity) number)
                       ((eql number sb-ext:double-float-negative-infinity) number)
                       (t :number))))))
           `(values (or (double-float ,sb-ext:double-float-negative-infinity
                                      ,sb-ext:double-float-negative-infinity)
                        (double-float ,sb-ext:double-float-positive-infinity
                                      ,sb-ext:double-float-positive-infinity)
                        (member nil :nan :number))
                    &optional))))

(with-test (:name :debug-vars)
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (a)
                 (declare (optimize (debug 2)))
                 (let ((x (eq a 30)))
                   (if x
                       a
                       (error "")))))))
           `(values (integer 30 30) &optional))))

(with-test (:name :vector-length-constraints)
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (x y)
                 (declare (simple-vector x))
                 (when (< (length x) y)
                   (> (length x) y))))))
           `(values null &optional)))
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (x y)
                 (declare (vector x))
                 (when (< (length x) y)
                   (> (length x) y))))))
           `(values boolean &optional))))

(with-test (:name :non-commutative-invert)
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (x y)
                 (if (< x y)
                     (> y x)
                     (error ""))))))
            `(values (member t) &optional)))
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (x y)
                 (if (< x y)
                     (< y x)
                     (error ""))))))
            `(values null &optional))))

(with-test (:name :=-real)
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (a b)
                 (declare ((real 10 20) b))
                 (if (= a b)
                     a
                     (error ""))))))
           `(values (or (real 10 20) (complex float)) &optional)))
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (a b)
                 (declare (integer a)
                          ((real 10 20) b))
                 (if (= a b)
                     a
                     (error ""))))))
           `(values (integer 10 20) &optional)))
  (assert
   (ctype= (caddr
            (sb-kernel:%simple-fun-type
             (checked-compile
              `(lambda (a b)
                 (declare ((real 10 20) b))
                 (if (> a b)
                     a
                     (error ""))))))
           `(values (real (10)) &optional))))

(with-test (:name :<=-constraints)
  (checked-compile-and-assert
      ()
      `(lambda (a)
         (if (/= a 0)
             (if (>= a 0)
                 t)))
    ((1) t)
    ((0) nil)))

(with-test (:name :vector-length-derive-type)
  (let ((s "X"))
    (checked-compile-and-assert
        ()
        `(lambda (x)
           (declare ((or (vector t 2) (member #\@ ,s)) x))
           (typep x '(string 1)))
      ((s) t))))

(with-test (:name :constant-refs)
  (checked-compile-and-assert
      ()
      `(lambda (a)
         (let ((m 2301453501242805283))
           (if (< m a)
               (< m a)
               (error ""))))
    (((expt 2 80)) t)
    (:return-type (values (member t) &optional))))

(with-test (:name :constant-refs.2)
  (checked-compile-and-assert
      ()
      `(lambda (v)
         (if (<= -3483114449144072 v)
             0
             (if (>= -3483114449144072 v)
                 1
                 40)))
    ((9) 0)
    ((-3483114449144073) 1)
    (:return-type (values bit &optional))))

(with-test (:name :array-has-fill-pointer-p-constraint)
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (s)
          (if (array-has-fill-pointer-p s)
              (error "")
              s)))))
    '(values array &optional))))

(with-test (:name :+integer-argument-constraint.var)
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (a x y)
          (declare (fixnum x))
          (let ((m (+ x y)))
            (aref a (+ m (aref a m)))
            y)))))
    `(values (integer ,(1+ most-negative-fixnum)
                      ,(+ most-positive-fixnum array-dimension-limit))
             &optional))))

(with-test (:name :+integer-argument-constraint.typep)
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (x)
          (let ((m (+ 1 x)))
            (if (integerp m)
                (+ m x)
                2))))))
    '(values integer &optional))))

(with-test (:name :truncate-zero-remainder)
  (assert-type
   (lambda (x y)
     (declare (integer x y))
     (multiple-value-bind (q r) (truncate x y)
       (if (zerop r)
           (error "~a" q)
           (values x y))))
   (values (or (integer * -1) (integer 1))
           (or (integer * -2) (integer 2)) &optional))
  (assert-type
   (lambda (x y)
     (declare (integer x y))
     (multiple-value-bind (q r) (truncate x y)
       (if (> r 0)
           (values x y)
           (error "~a" q))))
   (values (integer 1) (or (integer * -2) (integer 2)) &optional))
  (assert-type
   (lambda (x y)
     (declare (integer x y))
     (multiple-value-bind (q r) (truncate x y)
       (if (< r 0)
           (values x y)
           (error "~a" q))))
   (values (integer * -1) (or (integer * -2) (integer 2)) &optional))
  (assert-type
   (lambda (n d)
     (declare ((integer -10 10) n)
              (integer d))
     (multiple-value-bind (q r) (truncate n d)
       (declare (ignorable q r))
       (when (> r 0)
         q)))
   (or (integer -4 4) null))
  (assert-type
   (lambda (n d)
     (declare ((integer -11 10) n)
              (unsigned-byte d))
     (multiple-value-bind (q r) (truncate n d)
       (declare (ignorable q r))
       (when (/= r 0)
         q)))
   (or (integer -5 4) null))
  (assert-type
   (lambda (n d)
     (declare ((integer -11 10) n)
              (unsigned-byte d))
     (multiple-value-bind (q r) (truncate n d)
       (declare (ignorable q r))
       (when (< r 0)
         q)))
   (or (integer -5 0) null))
  (assert-type
   (lambda (n d)
     (declare ((integer -11 10) n)
              (unsigned-byte d))
     (multiple-value-bind (q r) (truncate n d)
       (declare (ignorable q r))
       (when (> r 0)
         q)))
   (or (integer 0 4) null))
  (assert-type
   (lambda (n d)
     (declare ((integer -25 25) n)
              ((or (integer * -5) (integer 5)) d)
              (optimize (debug 1)))
     (multiple-value-bind (q r) (truncate n d)
       (declare (ignorable q r))
       (when (> r 0)
         q)))
   (or null (integer -4 4))))

(with-test (:name :vector-length-var)
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (x)
          (declare (simple-vector x))
          (if (< 3 (length x) 5)
              (length x)
              (error ""))))))
    '(values (integer 4 4) &optional))))

(with-test (:name :ash)
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (x)
          (declare ((integer 1) x))
          (let ((d (ash x -1)))
            (< d x))))))
    '(values (member t) &optional)))
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (x)
          (declare ((integer 1) x))
          (let ((d (ash x -1)))
            (print d)
            (< d x))))))
    '(values (member t) &optional)))
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (x y)
          (declare (unsigned-byte x)
                   ((integer * 0) y))
          (let ((d (ash x y)))
            (> d x))))))
    '(values null &optional))))

(with-test (:name :/)
  (assert-type
   (lambda (x)
     (declare ((integer 1) x))
     (let ((d (truncate x 4)))
       (< d x)))
   (member t))
  (assert-type
   (lambda (x y)
     (declare ((integer 0) x y))
     (let ((d (/ x y)))
       (> d x)))
   null)
  (assert-type
   (lambda (a b)
     (declare ((integer 1) a b))
     (< (/ a b) a))
   boolean)
  (assert-type
   (lambda (x y)
     (declare (integer x y))
     (if (plusp (rem x y))
         x
         1))
   (integer 1)))

(with-test (:name :negate-<)
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (a b)
          (declare (type integer a)
                   ((integer 2 3) b))
          (if (< (- a) b)
              a
              (loop))))))
    '(values (integer -2) &optional))))

(with-test (:name :eq-vector-lengths)
  (assert
   (type-specifiers-equal
    (caddr
     (sb-kernel:%simple-fun-type
      (checked-compile
       `(lambda (a b j)
          (declare (simple-vector a b)
                   ((integer 10 20) j)
                   (optimize (debug 1)))
          (when (and (= (length a) (length b))
                     (= j (length a)))
            (length b))))))
    '(values (or null (integer 10 20)) &optional))))

(with-test (:name :+>)
  (assert-type
   (lambda (a j)
     (declare (integer a)
              ((integer 1) j))
     (> (+ a j) a))
   (member t))
  (assert-type
   (lambda (a j)
     (declare (integer a)
              ((integer 0) j))
     (> (+ j a) a))
   boolean)
  (assert-type
   (lambda (a b j)
     (declare (integer a b)
              ((integer 1) j))
     (if (= b a)
         (let ((d (+ b j)))
           (> a d))
         (loop)))
   null)
  (assert-type
   (lambda (a b j)
     (declare (integer a b)
              ((integer 0) j))
     (if (<= a b)
         (let ((d (+ b j)))
           (>= a d))
         (loop)))
   boolean)
  (assert-type
   (lambda (a b j)
     (declare (integer a b)
              ((integer 1) j))
     (if (<= a b)
         (let ((d (+ b j)))
           (>= a d))
         (loop)))
   null))

(with-test (:name :->)
  (assert-type
   (lambda (v)
     (declare (integer v)
              (optimize (debug 2)))
     (let ((l (1- v)))
       (< l v)))
   (member t))
  (assert-type
   (lambda (v)
     (declare (simple-vector v)
              (optimize (debug 2)))
     (let ((l (1- (length v))))
       (< l (length v))))
   (member t))
  (assert-type
   (lambda (v)
     (declare (integer v)
              (optimize (debug 1)))
     (let ((l (1- v)))
       (< l v)))
   (member t))
  ;; (assert-type
  ;;  (lambda (v)
  ;;    (declare (simple-vector v)
  ;;             (optimize (debug 1)))
  ;;    (let ((l (1- (length v))))
  ;;      (< l (length v))))
  ;;  (member t))
  )

(with-test (:name :sub-sign)
  (assert-type
   (lambda (x)
     (declare (unsigned-byte x))
     (- x (truncate x 2)))
   unsigned-byte))

(with-test (:name :equal)
  (assert-type
   (lambda (x y)
     (if (eql x y)
         (equalp x y)
         t))
   (member t))
  (assert-type
   (lambda (x y)
     (if (eq x y)
         (equal x y)
         t))
   (member t))
  (assert-type
   (lambda (x y)
     (if (eql x y)
         nil
         (equal x y)))
   boolean)
  (assert-type
   (lambda (x y)
     (if (equalp x y)
         (eql x y)
         t))
   boolean)
  (assert-type
   (lambda (y)
     (let ((ht #1=#.(make-hash-table)))
       (if (equalp (the (eql #1#) ht) y)
           (eql y ht)
           t)))
   boolean)
  (assert-type
   (lambda (x y)
     (declare ((or string simple-vector) x))
     (if (equalp x y)
         y
         (error "")))
   vector))

(with-test (:name :bounds-check-constants)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (declare (simple-vector v))
                        (setf (aref v 0) (aref v 1)))
                     nil))
             1)))

(with-test (:name :bounds-check-constants-svref)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (values (svref v 1)
                                (svref v 0)))
                     nil))
             1)))

(with-test (:name :bounds-check-variable-svref)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (x i)
                        (values (svref x i)
                                (svref x i)))
                     nil))
             1)))

(with-test (:name :bounds-check-length)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (x y)
                        (when (< x (length y))
                          (svref y x)))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (x y)
                        (unless (>= x (length y))
                          (svref y x)))
                     nil))
             0)))

(with-test (:name :bounds-check-length)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (declare (simple-vector v)
                                 (optimize (debug 2)))
                        (loop for i below (1- (length v))
                              sum (aref v i)))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (declare (simple-vector v)
                                 (optimize (debug 1)))
                        (loop for i below (1- (length v))
                              sum (aref v i)))
                     nil))
             0)))


(with-test (:name :bounds-check-min-length)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (x v)
                        (declare (integer x)
                                 (simple-vector v)
                                 (optimize (debug 2)))
                        (loop for i below (min x (1- (length v)))
                              sum (aref v i)))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (x v)
                        (declare (integer x)
                                 (simple-vector v))
                        (loop for i below (min x (length v))
                              sum (aref v i)))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (x v)
                        (declare (simple-vector v))
                        (loop for i below (min x (length v))
                              sum (aref v i)))
                     nil))
             0)))

(with-test (:name :bounds-check-make-array)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (length)
                        (declare (integer length))
                        (let ((array (make-array length)))
                          (loop for i below length
                                do (setf (aref array i) i))))
                     nil))
             0))
  #-sbcl
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (length)
                        (let ((array (make-array length)))
                          (loop for i below length
                                do (setf (aref array i) i))))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (type length)
                        (let ((array (make-sequence type length)))
                          (loop for i below length
                                do (setf (aref array i) i))))
                     nil))
             0)))

(with-test (:name :bounds-check-make-array.ssa)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (length)
                        (declare (integer length))
                        (let ((array (make-array length)))
                          (labels ((loop-fn (i)
                                     (when (< i length)
                                       (setf (aref array i) i)
                                       (loop-fn (1+ i)))))
                            (loop-fn 0))))
                     nil))
             0))
  #-sbcl
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (length)
                        (let ((array (make-array length)))
                          (labels ((loop-fn (i)
                                     (when (< i length)
                                       (setf (aref array i) i)
                                       (loop-fn (1+ i)))))
                            (loop-fn 0))))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (type length)
                        (let ((array (make-sequence type length)))
                          (labels ((loop-fn (i)
                                     (when (< i length)
                                       (setf (aref array i) i)
                                       (loop-fn (1+ i)))))
                            (loop-fn 0))))
                     nil))
             0)))

(with-test (:name :bounds-check-down)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (let ((end (1- (length v))))
                          (decf end)
                          (when (>= end 0)
                            (svref v end))))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (declare (optimize (debug 2)))
                        (let ((end (1- (length v))))
                          (decf end)
                          (when (>= end 0)
                            (svref v end))))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (loop for i from (1- (length v)) downto 0
                              collect (svref v i)))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (declare (optimize (debug 2)))
                        (loop for i from (1- (length v)) downto 0
                              collect (svref v i)))
                     nil))
             0)))

(with-test (:name :bounds-check-down.ssa)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (let ((end (1- (length v))))
                          (labels ((after-decf (end-1)
                                     (when (>= end-1 0)
                                       (svref v end-1))))
                            (after-decf (1- end)))))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (declare (optimize (debug 2)))
                        (let ((end (1- (length v))))
                          (labels ((after-decf (end-1)
                                     (when (>= end-1 0)
                                       (svref v end-1))))
                            (after-decf (1- end)))))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (labels ((loop-fn (i acc)
                                   (if (>= i 0)
                                       (loop-fn (1- i) (cons (svref v i) acc))
                                       acc)))
                          (loop-fn (1- (length v)) nil)))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (declare (optimize (debug 2)))
                        (labels ((loop-fn (i acc)
                                   (if (>= i 0)
                                       (loop-fn (1- i) (cons (svref v i) acc))
                                       acc)))
                          (loop-fn (1- (length v)) nil)))
                     nil))
             0)))

(with-test (:name :reoptimize)
  (assert-type
   (lambda ()
     (let ((m 0))
       (incf m)
       (incf m)
       m))
   (eql 2))
  (assert-type
   (lambda (n j)
     (declare (integer j)
              (optimize (debug 1)))
     (the (integer 5) n)
     (when (> j n)
       j))
   (or (integer 6) null)))

(with-test (:name :+back)
  (assert-type
   (lambda (x y)
     (when (> (+ x 1) y)
       x))
   (or real null))
  (assert-type
   (lambda (x y)
     (when (= (+ x 1) y)
       x))
   (or number null))
  (assert-type
   (lambda (x y)
     (when (integerp (+ x y))
       x))
   (or rational (complex rational) null))
  (assert-type
   (lambda (x y)
     (declare (real y))
     (when (integerp (+ x y))
       x))
   (or rational null))
  (assert-type
   (lambda (x)
     (when (integerp (+ x 1))
       x))
   (or integer null))
  (assert-type
   (lambda (x)
     (when (typep (+ x 3) '(integer 0 20))
       x))
   (or (integer -3 17) null))
  (assert-type
   (lambda (x m)
     (declare ((real 2 4) m)
              (fixnum x))
     (when (typep (+ m x) '(integer 2 4))
       x))
   (or (integer -2 2) null))
  (assert-type
   (lambda (m)
     (the (integer 0 30) (+ m m))
     m)
   rational))

(with-test (:name :-back)
  (assert-type
   (lambda (x)
     (when (typep (- x 4) '(integer 0 10))
       x))
   (or (integer 4 14) null))
  (assert-type
   (lambda (x)
     (when (typep (- 3 x) '(integer 0 10))
       x))
   (or (integer -7 3) null))
  (assert-type
   (lambda (x)
     (when (> (- 3 x) 10)
       x))
   (or real null))
  (assert-type
   (lambda (x)
     (when (floatp (- x))
       x))
   (or float null))
  (assert-type
   (lambda (x)
     (when (typep (- x) '(integer 1 2))
       x))
   (or (integer -2 -1) null))
  (assert-type
   (lambda (m)
     (the real (+ m m))
     m)
   real))

(with-test (:name :*back)
  (assert-type
   (lambda (x)
     (when (typep (* x 4) '(integer 0 10))
       x))
   (or (rational 0 5/2) null))
  (assert-type
   (lambda (x m)
     (declare ((real 0 3) m))
     (when (typep (* x m) '(integer 0 10))
       x))
   (or (or rational (complex rational) null) null))
  (assert-type
   (lambda (x)
     (when (> (* x 3) 10)
       x))
   (or real null))
  (assert-type
   (lambda (x m)
     (declare (real x)
              (integer m))
     (when (typep (* x m) 'integer)
       x))
   (or rational null))
  (assert-type
   (lambda (m)
     (the (integer 0 30) (* m m))
     m)
   integer)
  (assert-type
   (lambda (m)
     (when (typep (+ m 1) 'float)
       m))
   (or null float))
  (assert-type
   (lambda (i)
     (the (mod 16) (* i 3/4))
     i)
   (rational 0 20)))

(with-test (:name :ignore-hairy-types)
  (checked-compile
   '(lambda (a)
     (declare (optimize (debug 2)))
     (let ((v (the (satisfies eval) a)))
       (dotimes (i 3)
         (print (/= a 1))
         (the real a))
       v)))
  (checked-compile
   '(lambda (d)
     (values
      (let ((v9 d)
            (v1 (the (satisfies eval) (setf d 1))))
        (if (= v1 v9) 0 1))
      (loop sum (if (> (if (<= 220 d)
                           (if (and (< 220 d)
                                    (>= 1024 d))

                               7)
                           220) 0)
                    1 2))))))

(with-test (:name :set-constraint)
  (assert-type
   (lambda (x)
     (when (> (decf x 10) 10)
       x))
   (or (real (10)) null)))

(with-test (:name :set-constraint-inherit)
  (checked-compile-and-assert
   ()
   `(lambda (b c)
      (declare (type (integer 1 1625159256) b))
      ((lambda (v2 v6)
         (logorc1 (setf c 1448416540835)
                  (gcd
                   (if (>= b c)
                       (if (< b c)
                           0
                           -197521449755177454)
                       0)
                   (decf v2 (incf v2 (incf v6 (setq v2 (setq b 1044756040))))))))
       0 0))
   ((572837281 0) -1448416540836)))

(with-test (:name :float-eql-bits)
  (assert-type
   (lambda (number)
     (declare (type double-float number))
     (cond ((eql number 1d0) number)))
   (or (eql 1.0d0) null)))

(with-test (:name :constraint-amount)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (loop for i below (- (length v) 2) by 2
                              sum (svref v (1+ i))))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (loop for i from (- (length v) 2) downto 0
                              collect (svref v (1+ i))))
                     nil))
             0))
  (checked-compile-and-assert
      ()
      `(lambda (a)
         (declare (type fixnum a))
         (let ((j (+ a most-positive-fixnum)))
           (let ((bbb a))
             (dotimes (i a)
               (incf bbb))
             (< bbb j))))
    ((3) t)))

(with-test (:name :constraint-amount.ssa)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (labels ((loop-fn (i acc)
                                   (if (< i (- (length v) 2))
                                       (loop-fn (+ i 2) (+ acc (svref v (1+ i))))
                                       acc)))
                          (loop-fn 0 0)))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v)
                        (labels ((loop-fn (i acc)
                                   (if (>= i 0)
                                       (loop-fn (1- i) (cons (svref v (1+ i)) acc))
                                       acc)))
                          (loop-fn (- (length v) 2) nil)))
                     nil))
             0))
  (checked-compile-and-assert
      ()
      `(lambda (a)
         (declare (type fixnum a))
         (let ((j (+ a most-positive-fixnum)))
           (labels ((loop-fn (i bbb)
                      (if (< i a)
                          (loop-fn (1+ i) (1+ bbb))
                          (< bbb j))))
             (loop-fn 0 a))))
    ((3) t)))

(with-test (:name :constraint-multiple-eql-variables)
  (assert-type
   (lambda (x y)
     (declare (integer x y)
              (optimize (debug 2)))
     (assert (< x y))
     (< x y))
   (eql t)))

(with-test (:name :dead-blocks)
  (assert-type
   (lambda (c d)
     (declare ((integer -31307831194 26651266057) c))
     (let ((v5 (if d
                   -206316434836409151
                   17179869177)))
       (if (/= v5 c)
           1
           (if (> v5 c)
               (logior
                c
                (loop for lv2 below 1
                      sum
                      (rem lv2 128)))
               1))))
   (eql 1)))

(with-test (:name :dead-blocks.2)
  (checked-compile `(lambda (a b)
                      (declare (type (integer 0 171951449) a)
                               ((member -1965785401190741689 18014398509481983) b)
                               (optimize (debug 2)))
                      (let ((v3 b)
                            (v6 116510974941639))
                        (if (> v6 v3)
                            (if (> v3 v6)
                                (let ((v3 (logand a v3)))
                                  (loop for lv1 below 3
                                        count (let ((v8 (min lv1 v3)))
                                                (<= v8  576460752303423490))))))))))

(with-test (:name :multiple-equality-constraints)
  (checked-compile
   `(lambda (v)
      (declare (simple-vector v))
      (let* ((i (1- (length v))))
        (declare (fixnum i))
        (loop
         (decf i)
         (print (aref v i)))))))

(with-test (:name :min/max-constraints-set)
  (checked-compile-and-assert
   ()
   `(lambda (a b c)
      (let ((x
              (if (< a c)
                  c
                  a))
            (y (setq a (min most-positive-fixnum b))))
        (> y x)))
   ((1 5 3) t)
   ((2 4 6) nil)))

(with-test (:name :mod)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (v i)
                        (svref v (mod i (length v))))
                     nil))
             0)))

(with-test (:name :index-ranges)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (a)
                        (when (= (length a) 2)
                          (svref a 1)))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (a l i)
                        (declare ((integer 2 3) l)
                                 ((integer 0 1) i))
                        (when (= (length a) l)
                          (svref a i)))
                     nil))
             0)))

(with-test (:name :constant-vector)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (x)
                        (declare (fixnum x))
                        (and (<= x 2)
                             (aref #(1 2 3) x)))
                     nil))
             0)))

(with-test (:name :read-sequence-bounds)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (string stream)
                        (declare (simple-string string))
                        (loop for i below (read-sequence string stream)
                              count (char= (char string i) #\a)))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (string stream)
                        (declare (simple-string string))
                        (loop for p = (read-sequence string stream)
                              while (plusp p)
                              sum
                              (loop for i below p
                                    count (char= (char string i) #\a))))
                     nil))
             0)))

(with-test (:name :map-equality-constraints)
  (checked-compile-and-assert
   ()
   `(lambda (c d)
      (declare (notinline identity)
               (bit d))
      (dotimes (e 3 (identity (logior c 10 (- d -6 e))))))
   ((2 1) 14)
   ((9 0) 11)))

(with-test (:name :local-call)
  (assert-type
   (lambda (a)
     (flet ((b ()
              a))
       (declare (notinline b))
       (the integer a)
       (b)
       (b)))
   integer))

(with-test (:name :set-vars-equal)
  (assert-type
   (lambda (a)
     (incf a 10)
     (eq a (progn (loop repeat a do (print 20)) a)))
   (eql t))
  (checked-compile-and-assert
   ()
   `(lambda (a)
      (logxor (unwind-protect a (setq a 7)) a))
  ((0) 7)
  ((7) 0)))

(with-test (:name :set-vars-equal-leaf-change)
  (checked-compile-and-assert
   ()
   `(lambda (b)
      (declare (integer b))
      (let ((c 1))
        (decf c (shiftf b b))))
   ((3) -2)
   ((-4) 5)))

(with-test (:name :all-var-values)
  (checked-compile
   `(lambda (c)
      (declare (optimize (safety 0)))
      (loop for lv3 below 1
            do
            (loop for lv4 below 3
                  sum (progv nil nil
                        (setq c 1000)))
            (unless (eq  lv3 -1)
              (the integer (catch 'ct4 16385)))))))

(with-test (:name :cons-cells)
  (assert-type
   (lambda (x)
     (if (car x)
         (consp x)
         t))
   (eql t))
  (assert-type
   (lambda (x)
     (if (car x)
         nil
         (consp x)))
   boolean)
  (assert-type
   (lambda (x)
     (if (> (car x) 1)
         (consp x)
         t))
   (eql t))
  (assert-type
   (lambda (x)
     (if (> (car x) 1)
         t
         (consp x)))
   (eql t))
  (assert-type
   (lambda (x)
     (if (eql (car x) 10)
         x
         (error "")))
   cons)
  (assert-type
   (lambda (x y)
     (declare (integer y))
     (if (eql (car x) y)
         x
         (error "")))
   cons)
  (assert-type
   (lambda (x)
     (if (eq (car x) 10)
         x
         (error "")))
   cons)
  (assert-type
   (lambda (x y)
     (declare (integer y))
     (if (eq (car x) y)
         x
         (error "")))
   cons))

(with-test (:name :char-code)
  (assert-type
   (lambda (x)
     (let ((n (char-code x)))
       (when (or (< 31 n 127) (= n 10))
         x)))
   (or null standard-char))
  (assert-type
   (lambda (x)
     (declare (optimize (debug 2)))
     (when (standard-char-p x)
       x))
   (or null standard-char)))

(with-test (:name :vector-length-alias)
  (checked-compile-and-assert
      ()
      `(lambda (x)
         (or (typep x '(integer 3 3))
             (typep x '(simple-array character (3)))))
    ((3) t)
    (("000") t)
    ((6) nil)
    (("") nil)))

(with-test (:name :eql-var-replacement)
  (checked-compile-and-assert
      (:allow-notes nil)
      `(lambda (x y)
         (declare (float x)
                  ((simple-array double-float (*)) y))
         (let ((d (aref y 0)))
           (when (and (/= d 0)
                      (eql d x))
             x)))
    ((1d0 (make-array 1 :element-type 'double-float :initial-element 1d0)) 1d0 :test #'equal)
    ((1d0 (make-array 1 :element-type 'double-float :initial-element 0d0)) nil)
    ((0d0 (make-array 1 :element-type 'double-float :initial-element 1d0)) nil)
    ((0d0 (make-array 1 :element-type 'double-float :initial-element 0d0)) nil)))

(with-test (:name :eql-var-initial-unused)
  (checked-compile-and-assert
      ()
      `(lambda (p1 p2 p3)
         (declare (type (integer -5) p3))
         (let ((n (the (integer 0) p3)))
           (setq n (dpb p1 (byte p2 35) n))
           n))
    ((1 2 3) 34359738371)))

(with-test (:name :%in-bounds-constraint-not-eq)
  (checked-compile-and-assert
      ()
      `(lambda (sv key n)
         (declare (fixnum n) (simple-vector sv))
         (let ((found (find key sv :end n)))
           (if (< n (length sv))
               -1
               found)))
    ((#(1 2 3) 2 2) -1)
    ((#(1 2 3) 2 3) 2)
    ((#(1 2 3) 4 3) nil)))

(with-test (:name :characters)
  (assert-type
   (lambda (c)
     (cond ((eql c #\a) 1)
           ((eql c #\a) 2)
           (t 1)))
   (eql 1))
  (assert-type
   (lambda (c)
     (cond ((eql c #\a) 1)
           ((eql c #\b) 1)
           ((eql c #\a) 2)
           (t 1)))
   (eql 1))
  (assert-type
   (lambda (x)
     (and (char= x #\a) x))
   (or (eql #\a) null)))

(with-test (:name :multiply-by-one)
  (assert-type
   (lambda (x)
     (the (unsigned-byte 8) (* x 1))
     x)
   (unsigned-byte 8)))

(with-test (:name :multiply-by-zero)
  (assert-type
   (lambda (b c)
     (declare ((integer 0 2) b)
              ((integer 1 10) c))
     (if (typep (* b c) '(integer * 0))
         (values b c)
         (values nil nil)))
   (values (or null (integer 0 0))
           (or null (integer 1 10)) &optional))
  (assert-type
   (lambda (b c)
     (declare ((integer 0 2) b)
              ((integer -10 -2) c))
     (if (typep (* b c) '(integer 0 1))
         (values b c)
         (values nil nil)))
   (values (or null (integer 0 0))
           (or null (integer -10 -2)) &optional)))

(with-test (:name :length-back)
  (assert-type
   (lambda (x)
     (if (= (length x) 0)
         x
         (error "")))
   (and sequence (not cons)))
  (assert-type
   (lambda (x)
     (if (= (length x) 0)
         (error "")
         x))
   (and sequence (not null)))
  (assert-type
   (lambda (x)
     (if (> (length x) 0)
         x
         (error "")))
   (and sequence (not null)))
  (assert-type
   (lambda (x)
     (if (> (length x) 0)
         (error "")
         x))
   (and sequence (not cons)))
  (assert-type
   (lambda (x)
     (if (< (length x) 1)
         x
         (error "")))
   (and sequence (not cons)))
  (assert-type
   (lambda (x)
     (if (< (length x) 1)
         (error "")
         x))
   (and sequence (not null)))
  (assert-type
   (lambda (x)
     (if (< (length x) 10)
         x
         (error "")))
   sequence)
  (assert-type
   (lambda (x)
     (if (< (length x) 10)
         (error "")
         x))
   (and sequence (not null))))

(with-test (:name :find-item-type)
  (assert-type
   (lambda (x y)
     (declare (string y))
     (if (find x y)
         x
         (error "")))
   character)
  (assert-type
   (lambda (x y)
     (declare (string y))
     (if (position x y)
         x
         (error "")))
   character)
  (assert-type
   (lambda (x y)
     (if (position x y :test #'=)
         x
         (error "")))
   number)
  (assert-type
   (lambda (x y)
     (if (position x y :key #'1+)
         x
         (error "")))
   number)
  (assert-type
   (lambda (b v)
     (declare ((vector (unsigned-byte 8)) v))
     (if (find b v :test #'>)
         b
         (error "")))
   real)
  (assert-type
   (lambda (a v)
     (declare (fixnum a)
              ((vector (unsigned-byte 8)) v))
     (if (find a v :test #'=)
         a
         (error "")))
   (unsigned-byte 8))
  (assert-type
   (lambda (x y)
     (if (member x y :key #'1+)
         (values x y)
         (error "")))
   (values number cons &optional))
  (assert-type
   (lambda (x y)
     (if (member x y :test #'string=)
         (values x y)
         (error "")))
   (values (or string symbol character) cons &optional))
  (assert-type
   (lambda (x y)
     (if (position x y :key #'1+ :test-not #'eql)
         x
         (error "")))
   t)
  (assert-type
   (lambda (x y)
     (if (position x y :test-not #'=)
         x
         (error "")))
   number)
  (assert-type
   (lambda (x y)
     (if (find x y)
         x
         (error "")))
   (not null))
  (assert-type
   (lambda (x y)
     (declare (vector y))
     (if (find x y)
         x
         (error "")))
   (not null)))

(with-test (:name :member-list-type)
  (assert-type
   (lambda (x y)
     (if (member x y)
         y
         (error "")))
   cons))

(with-test (:name :string=)
  (assert-type
   (lambda (y end)
     (when (string= "ab" y :end1 end)
       y))
   (or string symbol character))
  (assert-type
   (lambda (y)
     (when (string= "ab" y)
       y))
   (or string symbol))
  (assert-type
   (lambda (x y)
     (when (string= x y :end1 2)
       y))
   (or string symbol))
  (assert-type
   (lambda (y)
     (when (string-equal "ab" y)
       y))
   (or string symbol))
  (assert-type
   (lambda (y)
     (when (string-equal y "ab")
       y))
   (or string symbol)))

(with-test (:name :find-sequence-type)
  (assert-type
   (lambda (y)
     (declare (simple-string y))
     (when (position #\a y)
       (length y)))
   (or null (integer 1 (#.array-dimension-limit))))
  (assert-type
   (lambda (y)
     (if (find 1 y)
         y
         (error "x")))
   (and sequence (not null)))
  (assert-type
   (lambda (y)
     (declare (array y))
     (if (find t y)
         y
         (error "")))
   (vector t))
  (assert-type
   (lambda (y)
     (if (position t y)
         y
         (error "")))
   (and sequence (not null) (or (not array) (vector t))))
  (assert-type
   (lambda (y)
     (if (position #\a y :test-not #'char=)
         y
         (error "")))
   (and sequence (not null)))
  (assert-type
   (lambda (x y)
     (declare (simple-array y))
     (if (find x y :key #'car)
         y
         (error "")))
   simple-vector))

(with-test (:name :equal-length)
  (assert-type
   (lambda (y x)
     (declare (simple-vector x y))
     (if (equalp y x)
         (= (length y) (length x))
         t))
   (eql t))
  (assert-type
   (lambda (x y)
     (declare (simple-vector y x)
              ((simple-vector 10) x))
     (if (equalp x y)
         (length y)
         (error "")))
   (eql 10))
  (assert-type
   (lambda (x y)
     (declare (simple-vector y x))
     (if (and (eql (length x) 9)
              (equalp x y))
         (length y)
         (error "")))
   (eql 9))
  (assert-type
   (lambda (x y)
     (declare (simple-vector y x))
     (if (and (> (length x) 5)
              (equalp x y))
         (length y)
         (error "")))
   (integer 6 (#.array-dimension-limit)))
  (assert-type
   (lambda (x)
     (declare (simple-string x))
     (if (string= x "abc")
         (length x)
         (error "")))
   (eql 3)))

(with-test (:name :search-length)
  (assert-type
   (lambda (x)
     (declare (simple-string x))
     (if (search "abc" x)
         (length x)
         (error "")))
   (integer 3 (#.array-dimension-limit)))
  (assert-type
   (lambda (a b)
     (declare (simple-array a b))
     (when (and (> (length a) 3)
                (search a b))
       (length b)))
   (or null (integer 4 (#.array-dimension-limit)))))

(with-test (:name :subseq)
  (assert-type
   (lambda (y s e)
     (declare (simple-vector y)
              ((integer 1 2) s)
              ((integer 7 8) e)
              (optimize (debug 2)))
     (let ((s (subseq y s e)))
       (length s)))
   (integer 5 7))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (y n)
                        (declare (simple-vector y)
                                 (integer n))
                        (let ((s (subseq y 0 n)))
                          (aref s (1- n))))
                     nil))
             0))
  (assert-type
   (lambda (y)
     (declare (simple-vector y)
              (optimize (debug 2)))
     (when (< (length y) 6)
       (let ((s (subseq y 1 nil)))
         (length s))))
   (or null (mod 5)))
  (assert-type
   (lambda (y)
          (declare ((simple-array * (*)) y)
                   (optimize (debug 2)))
          (let ((copy (copy-seq y)))
            (eq (length copy) (length y))))
   (eql t)))

(with-test (:name :remove)
  (assert-type
   (lambda (x)
     (declare ((simple-vector 9) x)
              (optimize (debug 2)))
     (let ((j (delete 5 x)))
       (length j)))
   (mod 10))
  (assert-type
   (lambda (x)
     (declare (simple-vector x)
              (optimize (debug 2)))
     (when (< (length x) 5)
       (let ((j (remove-if #'evenp x)))
         (length j))))
   (or null (mod 5))))

(with-test (:name :zero-length-check-bound)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (x)
                        (declare (simple-string x))
                        (unless (string= x "")
                          (aref x 0)))
                     nil))
             0)))

(with-test (:name :loop-row-major-aref-check-bound)
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (x)
                        (declare (type (simple-array t (* *)) x))
                        (loop for i below (array-total-size x)
                              do (print (row-major-aref x i))))
                     nil))
             0))
  (assert (= (count 'sb-kernel:%check-bound
                    (ctu:ir1-named-calls
                     `(lambda (x)
                        (declare (type (simple-array t (* *)) x))
                        (loop for i below (array-total-size x)
                              do (print (row-major-aref x (1+ i)))))
                     nil))
             1)))

(with-test (:name :concatenate-length)
  (assert-type
   (lambda (x y)
     (declare ((simple-vector 10) x)
              (optimize (debug 2)))
     (let ((x (concatenate 'vector x y)))
       (length x)))
   (integer 10 (#.array-dimension-limit)))
  (assert-type
   (lambda (x)
     (declare (optimize (debug 2)))
     (let ((x (concatenate 'vector '(1 2 3) (subseq x 1))))
       (length x)))
   (integer 3 (#.array-dimension-limit)))
  (assert-type
   (lambda (x)
     (declare ((simple-vector 3) x)
              (optimize (debug 2)))
     (let ((x (concatenate 'vector x (if * "abc" "abcd"))))
       (length x)))
   (integer 6 7))
  (assert-type
   (lambda (x)
     (declare (optimize (debug 2)))
     (let ((x (concatenate 'vector "00" (subseq x 0 2))))
       (length x)))
   (integer 4 4)))

(with-test (:name :inherit-length-var)
  (assert (not (find 'sb-int:sequence-bounding-indices-bad-error
                     (ctu:ir1-named-calls
                      `(lambda (x y n)
                         (declare (optimize (space 0))
                                  (fixnum n)
                                  (simple-base-string y))
                         (when (< n (length y))
                           (find x y :start n)))))))
  (assert-type
   (lambda (x y)
     (declare (simple-vector x))
     (if (< y (length x))
         (let ((m (length x)))
           (if (< y m)
               t
               m))
         t))
   (eql t)))

(with-test (:name :multiple-back)
  (assert-type
   (lambda (m)
     (the (integer 0 30) (+ (* m 2) 2))
     m)
   (rational -1 14)))

(with-test (:name :truncate-back)
  (assert-type
   (lambda (m d)
     (declare (integer m)
              ((integer 3 5) d))
     (if (typep (truncate m d) '(integer -5 10))
         m))
   (or (integer -29 54) null))
  (assert-type
   (lambda (m d)
     (declare (integer m)
              ((integer 3 5) d))
     (if (typep (truncate m d) '(integer 0 10))
         m))
   (or (integer -4 54) null))
  (assert-type
   (lambda (m d)
     (declare (integer m)
              ((integer 3 5) d))
     (if (typep (truncate m d) '(integer 1 10))
         m))
   (or (integer 3 54) null))
  (assert-type
   (lambda (m d)
     (declare (integer m)
              ((integer 3 5) d))
     (if (typep (truncate m d) '(integer -5 0))
         m))
   (or (integer -29 4) null))
  (assert-type
   (lambda (m d)
     (declare (integer m)
              ((integer 3 5) d))
     (if (typep (truncate m d) '(integer -5 -2))
         m))
   (or (integer -29 -6) null))
  (assert-type
   (lambda (m d)
     (declare (integer m)
              ((integer -4 3) d))
     (if (typep (truncate m d) '(integer -5 2))
         m))
   (or (integer -17 23) null))

  (assert-type
   (lambda (m)
     (if (typep (nth-value 1 (truncate m)) 'double-float)
         m))
   (or double-float null))
  (assert-type
   (lambda (m)
     (if (typep (truncate m) 'fixnum)
         m))
   (or real null))
  (assert-type
   (lambda (m)
     (if (typep (nth-value 1 (truncate m 2.0)) 'double-float)
         m))
   (or double-float null))
  (assert-type
   (lambda (x)
     (declare (integer x))
     (the (integer 3 83461337) (truncate x -74))
     x)
   (integer -6176139011 -222)))

(with-test (:name :ignore-delays
            :fails-on (or :riscv :loongarch64 :ppc :ppc64 :mips :sparc))
  (assert-type
   (lambda (x)
     (declare (optimize debug))
     (when (typep (nth-value 1 (truncate x 1)) 'float)
       x))
   (or null float)))

(with-test (:name :not-eq-eql)
  (assert-type
   (lambda (a b)
     (and (eql a b)
          (not (eq a b))))
   boolean))

(with-test (:name :equal-no-notes)
  (checked-compile
   `(lambda (a b)
      (if (eq a b)
          (equal a b)
          nil))
   :allow-notes nil))

(with-test (:name :contagion-alt)
  (assert-type
   (lambda (x y)
     (declare (real x y))
     (if (typep (+ x y) 'double-float)
         (error "")
         x))
   (or rational single-float))
  (assert-type
   (lambda (x)
     (declare (real x))
     (if (typep (+ x 1.0) 'single-float)
         (error "")
         x))
   double-float)
  (assert-type
   (lambda (x)
     (if (typep (+ x 1.0) 'single-float)
         (error "")
         x))
   (and number (not rational) (not single-float)))
  (assert-type
   (lambda (x)
     (declare (real x))
     (if (typep (+ x 1) 'single-float)
         (error "")
         x))
   (or double-float rational))
  (assert-type
   (lambda (x)
     (if (typep (+ x 1) 'single-float)
         (error "")
         x))
   (and number (not single-float)))
  (assert-type
   (lambda (x)
     (if (typep (+ x 1) 'double-float)
         (error "")
         x))
   (and number (not double-float)))
  (assert-type
   (lambda (x)
     (if (typep (+ x 1d0) 'double-float)
         (error "")
         x))
   complex)
  (assert-type
   (lambda (x)
     (if (typep (+ x 1.0) 'double-float)
         (error "")
         x))
   (and number (not double-float)))
  (assert-type
   (lambda (x)
     (if (typep (+ x 1.0) 'real)
         (error "")
         x))
   (and number (not real)))
  (assert-type
   (lambda (x)
     (if (typep (+ x 1.0) 'float)
         (error "")
         x))
   (and number (not real)))
  (assert-type
   (lambda (x)
     (if (typep (+ x 1) 'float)
         (error "")
         x))
   (and number (not float)))
  (assert-type
   (lambda (x)
     (if (typep (* x 3) 'integer)
         (error "")
         x))
   (and number (not integer))))

(with-test (:name :call-vars-with-setf)
  (assert-type
   (lambda (j)
     (labels ((foo (x)
                (when (symbolp j)
                  (setf x j))
                x))
       (foo 1)
       (foo 2)))
   (or (integer 1 2) symbol)))

(with-test (:name :back-through-casts)
  (assert-type
   (lambda (x)
     (when (typep (nth-value 1 (the (or float (integer 1)) (truncate x 1))) 'float) x))
   (or float null))
  (assert-type
   (lambda (x)
     (when (typep (the (or float (rational (-1/2) (1))) (nth-value 1 (truncate x 1))) 'float) x))
   (or float null)))

(with-test (:name :div-by-zero)
  (assert-type
   (lambda (x y)
     (declare (float y))
     (floor x y)
     y)
   float)
  (assert-type
   (lambda (x y)
     (declare (rational x y))
     (floor x y)
     y)
   (and rational (not (eql 0)))))

(with-test (:name :complex-into-real)
  (assert-type
   (lambda (c)
     (if (> (- c c) 10)
         c
         (error "")))
   number)
  (assert-type
   (lambda (c)
     (if (> (+ c c) 10)
         c
         (error "")))
   real)
  (assert-type
   (lambda (c)
     (if (> (* c c) 10)
         c
         (error "")))
   number)
  (assert-type
   (lambda (c n)
     (declare (integer n))
     (if (> (* c n) 10)
         c
         (error "")))
   number)
  (assert-type
   (lambda (c n)
     (declare ((integer 1) n))
     (if (> (* c n) 10)
         c
         (error "")))
   real)
  (assert-type
   (lambda (n c)
     (declare (integer n))
     (if (realp (/ n c))
         c
         (error "")))
   number)
  (assert-type
   (lambda (n c)
     (declare ((integer 1) n))
     (if (realp (/ n c))
         c
         (error "")))
   real)
  (assert-type
   (lambda (n)
     (the integer (* n n))
     n)
   (or integer (complex rational))))

(with-test (:name :growing-amounts-in-loops)
  (checked-compile `(lambda (n)
                      (declare (integer n)
                               (optimize (debug 3)))
                      (let ((v (- n most-positive-fixnum)))
                        (loop
                         (let ((new (+ v 1)))
                           (setf v new)))))))

(with-test (:name :join-equality-constraints-loop)
  (checked-compile
   `(lambda (data n d j)
      (declare (simple-string   data)
               (optimize (debug 3)))
      (let ((p773 0))
        (if n
            (setq p773 1))
        (let ((name (make-array p773)))
          (print name))

        (incf p773)
        (print (schar data p773))
        (incf p773)
        (block nil
          (tagbody
           g826
             (progn
               (if n
                   (return-from nil))
               (setq p773 (+ 1 p773))
               (aref data p773))
             (go g826)))

        (do ((index22 0 d)) ((or j index22)))))))

(with-test (:name :delete-redundant-set-delay)
  (checked-compile-and-assert
      ()
      `(lambda (a)
         (let ((b 0))
           (let ((c b))
             (if (eql a 0)
                 (setf b c))
             a)))
    ((0) 0)
    ((1) 1)
    ((2) 2)))


(with-test (:name :constraint-bounds-preserve-correct.ssa)
  (checked-compile-and-assert
      ()
      `(lambda (dst-start-word nwords)
         (declare (type (mod 50) dst-start-word nwords))
         (let ((count 0))
           (when (plusp nwords)
             (let ((dst-end-word (the (mod 100) (+ dst-start-word nwords))))
               (labels ((rec (dst-index)
                          (unless (>= dst-index dst-end-word)
                            (incf count 1)
                            (rec (the (mod 100) (1+ dst-index))))))
                 (rec dst-start-word))))
           count))
    ((0 7) 7)))

(with-test (:name :constraint-bounds-preserve-correct)
  (checked-compile-and-assert
   ()
   `(lambda (dst-start-word nwords)
      (declare (type (mod 50) dst-start-word nwords))
      (let ((count 0))
        (when (plusp nwords)
          (let ((dst-end-word (the (mod 100) (+ dst-start-word nwords))))
            (do ((dst-index dst-start-word (the (mod 100) (1+ dst-index))))
                ((>= dst-index dst-end-word))
              (declare (type (mod 100) dst-index))
              (incf count 1))))
        count))
   ((0 7) 7)))

(with-test (:name :join-types-in-loops)
  (assert-type
   (lambda (value seq)
     (declare (simple-vector seq) (fixnum value))
     (labels ((recurse (start end)
                (when (< start end)
                  (let ((i (+ start (truncate (- end start) 2))))
                    (cond ((< value (svref seq i)) (recurse start i))
                          ((> value (svref seq i)) (recurse (1+ i) end))
                          (t start))))))
       (recurse 0 (length seq))))
   (or null (mod #.(1- array-dimension-limit)))))

(with-test (:name (:loop-var-type :set-before-loop))
  (assert-type
   (lambda (n)
     (declare (fixnum n))
     (let ((i 42) (seen 0))
       (setq i 0)
       (loop (when (>= i n) (return seen))
             (setq seen i)
             (setq i (1+ i)))))
   (mod #.most-positive-fixnum)))

(with-test (:name (:loop-var-type :test-after-set))
  (assert-type
   (lambda (n)
     (declare (fixnum n))
     (let ((i 42) (seen 0))
       (setq i 0)
       (loop (setq seen i)
             (setq i (1+ i))
             (when (>= i n) (return seen)))))
   (mod #.most-positive-fixnum)))

(with-test (:name (:loop-var-type :reset-in-loop))
  (assert-type
   (lambda (n c)
     (declare (fixnum n))
     (let ((i 0) (seen 0))
       (loop (when (>= i n) (return seen))
             (setq seen i)
             (if c (setq i (1+ i)) (setq i 0)))))
   (mod #.most-positive-fixnum)))

(with-test (:name (:loop-var-type :initial-value))
  (assert-type
   (lambda (n)
     (declare (fixnum n))
     (let ((i 0) (seen 0))
       (loop (when (>= i n) (return seen))
             (setq seen i)
             (setq i (1+ i)))))
   (mod #.most-positive-fixnum))
  (assert-type
   (lambda (n)
     (declare (fixnum n))
     (labels ((f (i seen) (if (>= i n) seen (f (1+ i) i))))
       (f 0 0)))
   (mod #.most-positive-fixnum)))

(with-test (:name (:widening :float))
  ;; The type of F used to lose one more halving each round of
  ;; constraint propagation until the reoptimize limit.
  (assert-type
   (lambda (n m)
     (let ((f 1000.0))
       (declare (type (single-float 0.0 1000.0) f))
       (tagbody
        :next
          (unless (> f n)
            (go :end))
          (funcall m f)
          (setq f (/ f 2.0))
          (go :next)
        :end)
       f))
   (or (single-float 0.0 500.0) (single-float 1000.0 1000.0))))

(with-test (:name (:constraint-loop :lp2168862))
  (checked-compile-and-assert
   ()
   `(lambda (f)
      (prog ((lv4 0)
             (lv2 0))
       next-loop
         (if (> lv4 1)
             (return))
       next-loop2
         (if (> lv2 1)
             (go end-loop))
         (let ((v3 lv2))
           (if (< 1 v3)
               (block nil (funcall f (lambda () (return))))
               (let ((v3 lv4)
                     (v6 lv2))
                 (if (= v6 v3)
                     (let ((lv2 0))
                       (tagbody tag (incf lv2)))))))
         (incf lv2)
         (go next-loop2)
       end-loop
         (incf lv4)
         (go next-loop)))
   ((#'funcall) nil)))

(with-test (:name (:constraint-propagation :function-called-in-a-loop))
  ;; lp#2052697, lp#2052907: these looped when the functions were
  ;; propagated into before the calls to them.
  (checked-compile-and-assert
      (:allow-style-warnings t)
      `(lambda (a b c)
         (prog1
             (case a
               ((3188) c)
               (t 132240))
           (loop repeat 3
                 sum (progn
                       (tagbody
                          (flet ((%f7 (&optional (f7-2 0) (f7-3 81) &key (key1 (go 5)))
                                   (declare (ignore f7-2 f7-3 key1))
                                   675155407991333))
                            (declare (notinline %f7))
                            (%f7 a 18354665292)
                            228559833622833108)
                        5)
                       b))))
    ((1 2 3) 132240)
    ((3188 2 3) 3))
  (checked-compile-and-assert
      ()
      `(lambda (c)
         (declare (notinline identity funcall))
         (loop repeat 2
               do (tagbody
                     (labels ((%f (x &key (y (go out)))
                                (declare (ignore x y))
                                0))
                       (prog1
                           (identity (%f (%f 0)))
                         (funcall #'%f (go out))))
                   out)
               sum c))
    ((5) 10)))

(with-test (:name :local-call-without-callers)
  (checked-compile
   `(lambda (c)
      (declare (integer c))
      (loop for lv1 below 1
            sum (progn
                  (tagbody
                     (labels ((f ()
                                (and t (go n))))
                       (when (progn (f) 0)
                         (if (<= c 0)
                             (f))))
                   n)
                  c))))
  (assert (nth-value 1
                     (checked-compile
                      `(lambda (b)
                         (the list b)
                         (loop repeat 10
                               do
                               (block nil
                                 (flet ((r ()
                                          (return)))
                                   (declare (notinline r))
                                   (print (the integer b))
                                   (r)))))
                      :allow-warnings t)))
  (checked-compile
   `(lambda ()
      (let ((i15 4))
        (let (y16)
          (tagbody
           next-loop
             (setq y16
                   (let ((v29 i15))
                     (tagbody
                        (flet ((g30 ()
                                 (go l31)))
                          (if (>= y16 v29)
                              (progn (setq v29 y16) (g30))))
                      l31)
                     v29))
             (setq i15 (1+ i15))
             (go next-loop))))))
  (checked-compile
   `(lambda (n)
      (flet ((f (m)
               m
               (labels ((b (v)
                          (b *)))
                 (b n))))
        (declare (notinline f))
        (f (labels ((d (v)
                      (declare (optimize speed)
                               (list v))
                      (when n (d *))))
             (d 0)))))
   :allow-warnings t))

(with-test (:name :same-ref-reoptimization)
  (assert (nth-value 1
                     (checked-compile
                      `(lambda (a)
                         (values
                          (let ((b *))
                            (if (> a a)
                                (setq b a)
                                (setq b 5d0))
                            (the integer b))
                          (setf a 1)))
                      :allow-warnings t))))

(with-test (:name :join-equality-constraints-all-amounts)
  (checked-compile
   `(lambda (a b)
      (declare ((unsigned-byte 16) a))
      (labels ((f (j k)
                 (if b
                     (f k j))))
        (f (truncate (+ a 2) 2) a)))))

(with-test (:name :same-ref-multiple-uses)
  (checked-compile-and-assert
      ()
      `(lambda ()
         (let ((a 3))
           (+ a
              (if (< a 5)
                  (progn
                    (setq a (- a a))
                    a)
                  a))))
    (() 3)))

(with-test (:name :unreachable-locals)
  (assert-type
   (lambda () (labels ((r (n) (r 1) 2))
                (declare (notinline r))
                (r (error ""))))
   ;; Should be NIL, but it's not too important
   (eql 2)))

(with-test (:name :set-elimination)
  ;; The debugger wants frame variables to exist so incorrect values
  ;; do not get shown.
  (assert (not (ctu:ir1-named-calls
                `(lambda (x)
                   (declare (optimize (debug 0)))
                   (setf x (truncate x 3))
                   2))))
  (assert (not (ctu:ir1-named-calls
                `(lambda (x)
                   (let ((y x))
                     (setf y (truncate y 3))
                     2))))))

(with-test (:name :not-type-unions)
  (assert-type
   (lambda (a)
     (declare ((unsigned-byte 8) a))
     (cond ((= a 0) 1)
           ((= a 255) 1)
           (t a)))
   (integer 1 254))
  (assert-type
   (lambda (a)
     (declare (real a))
     (cond ((= a 32.0) 1)
           (t a)))
   (and real (not (real 32 32)))))

(with-test (:name :not-eq)
  (assert-type
   (lambda (a)
     (declare (integer a))
     (cond ((eq a (expt 2 68)) 1)
           (t a)))
   integer))

(with-test (:name :type-from-constraints-if-test)
  (checked-compile
   `(lambda (y)
     (declare (list y))
     (when y
       (check-type y cons)))))

(with-test (:name :char-code-back)
  (assert-type
   (lambda (c y)
     (let ((y (the (integer 4 9) y)))
       (if (eql (char-code c) y)
           nil
           (and (< 4 (char-code c)) (< (char-code c) 9)))))
   boolean))

(with-test (:name :inherit-equality-p-char-equal)
  (assert-type
   (lambda (x y z)
     (if (eq y z)
         (if (char-equal x y)
             (eq x z)
             t)
         t))
   boolean))

(with-test (:name :opaque-type-intersections)
 (assert-type
  (lambda ()
    (let ((v 9))
      (setq v (the (satisfies eval) 1d0))
      (max 6 v)))
  (eql 6)))

(with-test (:name :loop-number-five-thousand)
  (checked-compile
   `(lambda (w)
      (declare (optimize (debug 2)))
      (let ((v 4))
        (loop (if (> v 5)
                  (return))
              (loop
               (if *
                   (return))
               (tagbody
                  (flet ((g ()
                           (go l)))
                    (when w
                      (g))
                    (setq w v))
                l)
               (print 1))
              (incf v)))))
  (checked-compile
   `(lambda ()
      (declare (optimize (debug 2)))
      (labels ((f0 ())
               (f1 (a36)
                 (let ((acc41 (logand a36 1023)))
                   (loop for e39 in *
                         for i40 below 8
                         do (setq acc41
                                  (let (v43)
                                    (tagbody
                                       (flet ((g44 ()
                                                (go l45)))
                                         (when acc41 (g44))
                                         (setq v43 a36))
                                     l45)
                                    v43))))))
        (values (+
                 (f1
                  (let ((acc56 (rem * 4)))
                    acc56)))
                #'f0)))
   :allow-warnings t))

(with-test (:name :constrain-float-type-normalize-zero)
  (assert-type
   (lambda (x y z)
     (declare ((double-float -1.0d0 5.0d0) x)
              ((double-float -1.0d0 1.0d0) y)
              ((double-float -1.0d0 2.0d0) z))
     (if (and (typep x '(or (eql 0.0d0) (double-float 4.0d0 5.0d0)))
              (< x y)
              (< x z))
         (if (eql x -0.0d0)
             0
             1)
         1))
   (eql 1))
  (assert-type
   (lambda (x)
     (declare (double-float x))
     (min x -0d0))
   (double-float * 0d0))
  (assert-type
   (lambda (x)
     (declare (single-float x))
     (min -0f0 x))
   (or (member -0.0) (single-float * (0.0)))))

(with-test (:name :truncate-zerop)
  (assert-type
   (lambda (a b c)
     (declare (unsigned-byte a b c)
              (optimize (debug 2)))
     (multiple-value-bind (q) (floor (+ a c) b)
       (when (zerop q)
         (> a b))))
   null)
  (assert-type
   (lambda (a)
     (declare (unsigned-byte a)
              (optimize (debug 2)))
     (multiple-value-bind (q) (floor a 5)
       (if (zerop q)
           a
           (error ""))))
   (mod 5))
  (assert-type
   (lambda (a b)
     (declare (unsigned-byte a b)
              (optimize (debug 2)))
     (multiple-value-bind (q) (floor (+ a b) 9)
       (if (zerop q)
           (values a b)
           (error ""))))
   (values (mod 9) (mod 9) &optional))
  (assert-type
   (lambda (a)
     (declare (unsigned-byte a)
              (optimize (debug 2)))
     (multiple-value-bind (q) (floor a 9)
       (if (zerop q)
           (error "")
           a)))
   (integer 9)))

(with-test (:name :fill-item-type)
  (assert-type
   (lambda (x n)
     (declare ((or (vector double-float)
                   (vector single-float)) x))
     (fill x n)
     n)
   float)
  (assert-type
   (lambda (x n)
     (declare ((vector double-float) x))
     (fill x n)
     n)
   double-float)
  (assert-type
   (lambda (x n)
     (declare ((simple-array double-float (*)) x))
     (fill x n)
     n)
   double-float)
  (assert-type
   (lambda (x)
     (declare (vector x))
     (fill x 'y)
     x)
   (vector t))
  (assert-type
   (lambda (x)
     (fill x 'y)
     x)
   (or list (vector t))))

(with-test (:name :=-type)
  (assert-type
   (lambda (x y)
     (declare (integer y))
     (if (= x y)
         x
         (error "")))
   (and number (not ratio) (not (complex rational))))
  (assert-type
   (lambda (x y)
     (declare (real y))
     (if (equalp x y)
         x
         (error "")))
   (and number (not (complex rational))))
  (assert-type
   (lambda (x y)
     (declare ((integer 4 5) y))
     (if (equalp x y)
         x
         (error "")))
   (or (or (float 4.0 5.0) (integer 4 5)) (complex float)))
  (assert-type
   (lambda (x)
     (if (equalp x 10)
         (error "")
         x))
    (not (real 10 10))))

(with-test (:name :logcount-back)
  (assert-type
   (lambda (i)
     (if (= (logcount i) 1)
         i
         (error "")))
   (or (integer * -2) (integer 1)))
  (assert-type
   (lambda (i)
     (if (> (logcount i) 1)
         i
         (error "")))
   (or (integer * -4) (integer 3)))
  (assert-type
   (lambda (y)
     (declare ((unsigned-byte 64) y))
     (if (<= (logcount y) 1)
         y
         (error "")))
   (integer 0 #.(ash 1 63)))
  (assert-type
   (lambda (y)
     (declare ((unsigned-byte 32) y))
     (if (= (logcount y) 1)
         y
         (error "")))
   (integer 1 #.(ash 1 31))))

(with-test (:name :integer-length-back)
  (assert-type
   (lambda (i)
     (let ((l (integer-length i)))
       (if (= l 0)
           i
           (error "~a" i))))
   (integer -1 0))
  (assert-type
   (lambda (i)
     (let ((l (integer-length i)))
       (if (= l 3)
           i
           (error "~a" i))))
   (or (integer -8 -5) (integer 4 7)))
  (assert-type
   (lambda (i)
     (let ((l (integer-length i)))
       (if (> l 0)
           i
           (error "~a" i))))
   (or (integer * -2) (integer 1)))
  (assert-type
   (lambda (i)
     (let ((l (integer-length i)))
       (if (> l 10)
           i
           (error "~a" i))))
   (or (integer * -1025) (integer 1024)))
  (assert-type
   (lambda (i)
     (declare (fixnum i))
     (let ((l (integer-length i)))
       (if (< l 4)
           i
           (error "~a" i))))
   (integer -8 7))
  (assert-type
   (lambda (i)
     (let ((l (integer-length i)))
       (if (> l 3)
           (error "~a" i)
           i)))
   (integer -8 7))
  (assert-type
   (lambda (i)
     (let ((l (integer-length i)))
       (if (< l 4)
           (error "~a" i)
           i)))
   (or (integer * -9) (integer 8)))
  (assert-type
   (lambda (i)
     (let ((l (integer-length i)))
       (if (typep l '(integer 2 4))
           i
           (error "~a" i))))
   (or (integer -16 -3) (integer 2 15)))
  (assert-type
   (lambda (i)
     (let ((l (integer-length i)))
       (if (typep l '(real (1.0) (4.0)))
           i
           (error "~a" i))))
   (or (integer -8 -3) (integer 2 7)))
  (assert-type
   (lambda (i)
     (declare ((unsigned-byte 8) i))
     (let ((l (integer-length i)))
       (if (= l 3)
           i
           (error "~a" i))))
   (integer 4 7)))

(with-test (:name :contradictory-vector-length)
  (checked-compile-and-assert ()
      `(lambda (v)
         (if (> (length v) 1)
             (if (< (length v) 1)
                 (svref v (length v)))))
    ((#()) nil)
    ((#(1 2)) nil))
  (checked-compile-and-assert ()
      `(lambda (v)
         (if (> (length v) 1)
             (if (< (length v) 1)
                 (logand (- (length (the simple-vector v))) 15))))
    ((#()) nil)
    ((#(1 2)) nil))
  (checked-compile-and-assert ()
      `(lambda (v w n)
         (declare (simple-vector v w))
         (let ((a v)
               (r nil))
           (when (> (length a) 2)
             (dotimes (i n)
               (when (< (length a) 2)
                 (push (length a) r))
               (setq a w)))
           r))
    ((#(1 2 3) #(9) 3) '(1 1) :test #'equal)))

(with-test (:name :loop-de-loop)
  (checked-compile
   `(lambda (c)
      (declare (optimize (debug 2)))
      (let ((n 2))
        (print (1+ n))
        (loop
         (tagbody
            (flet ((out () (go end)))
              (when c (out))
              (incf n))
          end)
         (print c))))))

(with-test (:name :type-for-constraints)
  (checked-compile
   '(lambda (x c d)
     (when (typep x '(or (and symbol (not null)) integer))
       (loop
        (if c
            (progn
              (if d
                  (unless (keywordp x) (return))
                  (unless (null x) (return)))
              (unless x (return)))
            (unless (integerp x) (return)))
        (unless (print x) (return)))))))

(with-test (:name :calls-to-optionals)
  (macrolet ((test (lambda-list first late)
               `(checked-compile-and-assert (:allow-style-warnings t)
                    '(lambda (n x)
                      (flet ((g ,lambda-list
                               (if (member z '(nil 5)) :five (list z))))
                        (if (eql n 1) ,first ,late)))
                  ((1 7) :five)
                  ((2 5) :five)
                  ((2 7) '(7) :test #'equal)
                  ((2 'a) '(a) :test #'equal))))
    (test (z &rest r) (g 5) (funcall (if (eql n 1) #'list #'g) x))
    (test (z &key r) (g 5) (funcall (if (eql n 1) #'list #'g) x))
    (test (z &key r) (g 5)
          (flet ((call (fun arg)
                   (funcall fun arg)))
            (call #'g x)))
    (test (z &optional r) (g 5) (funcall (if (eql n 1) #'list #'g) x))
    (test (y z &key r) (g 1 5) (funcall (if (eql n 1) #'list #'g) 1 x))
    (test (y &optional z &key r) (g 1 5)
          (funcall (if (eql n 1) #'list #'g) 1 x)))
  (checked-compile-and-assert ()
      '(lambda (n x)
        (flet ((g (z &key (r 1))
                 (if (integerp z) (+ z r) (list z r))))
          (if (eql n 1)
              (g (length x))
              (let ((f #'g))
                (when (eql n 1)
                  (setq f #'g))
                (funcall f x)))))
    ((1 '(a)) 2)
    ((2 7) 8)
    ((2 'a) '(a 1) :test #'equal)))

(with-test (:name :opaque-types)
  (checked-compile
   '(lambda (x w c)
     (declare (type (satisfies compiled-function-p) w))
     (when (equal x w)
       (loop
        (if c
            (unless (keywordp x) (return))
            (when (symbolp x) (return)))
        (unless (typep x '(not (member :a))) (return))
        (unless (print x) (return))))))
  (checked-compile
   '(lambda (x c)
     (when (sb-kernel:closurep x)
       (loop
        (when (sb-kernel:closurep x)
          (unless (functionp x) (return)))
        (unless (sb-kernel:closurep x) (return))
        (if c (print 1))
        (print 2))))))

(with-test (:name :inherit-equality-constraints-excluding)
  (checked-compile
   `(lambda (s)
      (declare (simple-vector s))
      (labels ((lp (p q)
                 (lp (concatenate 'simple-vector q '#(1)) p)))
        (lp s (concatenate 'simple-vector s '#(1)))))))
