;;;; various compiler tests without side effects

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

;;;; This file strives to do better on all fronts:
;;;; the tests should be fast, named, and not noisy.

(enable-test-parallelism)

(with-test (:name :return-constant-reuse)
  (checked-compile-and-assert
      ()
      `(lambda ()
         #1=(values 0 1 2 3 :c1 :c2 :c3 :c4 :c5 :c6 :c6 :c7 :c7 :c8 :c5 :c4 :c3 :c2 :c1))
    (() #1#)))

(with-test (:name :reuse-move-coercion-scs)
  (checked-compile-and-assert
      ()
      `(lambda (a)
         (declare (fixnum a))
         (+ (let ((v
                    (if (< 0 a)
                        ,(ldb (byte sb-vm:n-word-bits 0) 13174327107650979063)
                        a)))
              (if (< v a)
                  a
                  v))
            3))
    (((logand most-positive-fixnum 12917690363219115))
     (ldb (byte sb-vm:n-word-bits 0) 13174327107650979066))
    ((-1) 2)))

(with-test (:name :node-conservative-type-list-uses)
  (assert-type
   (lambda (x y)
     (declare ((vector * 10) x)
              ((vector * 20) y))
     (length (the string (if *
                             x
                             y))))
   (mod 21))
  (checked-compile `(lambda (a)
                      (declare (optimize debug))
                      (nth 0
                           (handler-case 1
                             (error ()
                               (typecase a
                                 ((member -3) (list 3))
                                 (integer (list 1)))))))
                   :allow-style-warnings t))

(with-test (:name :unknown-keys-type-derivation)
  (assert-type
   (lambda (a)
     (make-array 1 a t))
   (vector))
  (assert-type
   (lambda (a)
     (make-array 1 :element-type t a 0))
   (vector t)))

(with-test (:name :ir1-final-unreachable-cast-uses)
  (checked-compile-and-assert
      ()
      `(lambda (a y)
         (declare ((or null (mod 5)) y))
         (let ((x (if y (1+ y))))
           (if a (+ x 3))))
    ((nil nil) nil)
    ((t 2) 6))
  (checked-compile-and-assert
      ()
      `(lambda (a y)
         (declare ((or null fixnum) y))
         (let ((x (if y
                      (+ y 2)
                      nil)))
           (when a
             (+ x 3))))
    ((nil nil) nil)
    ((t 2) 7))
  (checked-compile '(lambda ()
                     (declare (optimize (safety 0)))
                     (the integer (flet ((f () (catch 'x)))
                                    (f)))))
  (checked-compile '(lambda ()
                     (declare (optimize (safety 0)))
                     (throw 'x
                       (the integer
                            (flet ((f () (round 0)))
                              (block a
                                (values nil
                                        (block b
                                          (let ((* (lambda () (return-from b))))
                                            (return-from a (f)))))))))))
  (checked-compile '(lambda (v)
                     (declare (optimize (safety 0)))
                     (the integer (if v (funcall v))))))

(with-test (:name :throw-any-reg)
  (checked-compile `(lambda () (throw (the fixnum *) 1))
                   :allow-style-warnings t))

(with-test (:name :local-call-compute-old-nfp)
  (checked-compile-and-assert
   ()
   `(lambda (in)
      (declare (fixnum in))
      (flet ((f (im)
               (opaque-identity 1)
               (values (logand most-positive-word (* im 3))
                       (logand most-positive-word (* im 4))
                       (logand most-positive-word (* im 5))
                       (logand most-positive-word (* im 6))
                       (logand most-positive-word (* im 7))
                       (logand most-positive-word (* im 8))
                       (logand most-positive-word (* im 9))
                       (logand most-positive-word (* im 10))
                       (logand most-positive-word (* im 11))
                       (logand most-positive-word (* im 12))
                       (logand most-positive-word (* im 13))
                       (logand most-positive-word (* im 14)))))
        (declare (notinline f))
        (with-alien ((buf (array int 10)))
          (multiple-value-bind (a b c d e f g h i j k l) (f in)
            (values (logand #xFFFFFFF a)
                    (logand #xFFFFFFF b)
                    (logand #xFFFFFFF c)
                    (logand #xFFFFFFF d)
                    (logand #xFFFFFFF e)
                    (logand #xFFFFFFF f)
                    (logand #xFFFFFFF g)
                    (logand #xFFFFFFF h)
                    (logand #xFFFFFFF i)
                    (logand #xFFFFFFF j)
                    (logand #xFFFFFFF k)
                    (logand #xFFFFFFF l))))))
   ((1000) (values 3000 4000 5000 6000 7000 8000 9000 10000 11000 12000 13000 14000))))

(with-test (:name :recursive-calls-inherit-constraints)
  (checked-compile-and-assert
   ()
   `(lambda ()
      (labels ((m (i j)
                 (if (> i 5)
                     (values i j)
                     ((lambda (&optional jj)
                        (m (+ i 1) jj) )
                      i))))

        (m 0 0)))
   (() (values 6 5))))

(with-test (:name :eq-integer-word)
  (checked-compile
   `(lambda (n m)
      (declare (optimize speed)
               (integer m)
               (fixnum n))
      (eql m (logior (1+ n) 1)))
   :allow-notes nil))

(with-test (:name :select-tagging
            :implemented-on (or :arm64 :x86-64))
  (checked-compile
   `(lambda (x)
      (declare (optimize speed))
      (let ((digit (sb-bignum:%bignum-ref x 1)))
        (= (sb-c::mask-signed-field 16 digit)
           digit)))
   :allow-notes nil)
  (checked-compile
   `(lambda (x)
      (declare (optimize speed))
      (let ((digit (sb-c::mask-signed-field sb-vm:n-word-bits (sb-bignum:%bignum-ref x 1))))
        (= (sb-c::mask-signed-field 16 digit)
           digit)))
   :allow-notes nil)
  (checked-compile
   `(lambda (a n)
      (let ((v (- (ldb (byte 32 0) n))))
        (setq v 32768)
        (ldb (byte 32 0) (+ a v))))))

(with-test (:name :round-transform-too-early
            :fails-on :sparc)
  (checked-compile
   `(lambda (f)
      (declare (optimize speed))
      (when (typep f 'single-float)
        (values (round f))))
   :allow-notes nil))

(with-test (:name (:local-function-result-type :through-cast))
  (checked-compile-and-assert
   ()
   `(lambda (n v)
      (declare (type (integer 0 10) n) (simple-vector v))
      (labels ((f (n)
                 (if (zerop n)
                     0
                     (multiple-value-prog1 (f (1- n))
                       (setf (svref v n) n)))))
        (f n)))
   (:return-type (eql 0))
   ((3 (make-array 4 :initial-element nil)) 0))
  ;; F is in the tail set of the lambda.
  (checked-compile-and-assert
   ()
   `(lambda (x v)
      (declare (simple-vector v))
      (flet ((f (x) (if (consp x) 1 2)))
        (if (symbolp x)
            (f x)
            (multiple-value-prog1 (f x)
              (setf (svref v 0) x)))))
   (:return-type (integer 1 2))
   (('a (make-array 1)) 2)
   (('(a) (make-array 1)) 1)))

(with-test (:name (:recursive-local-function-result-type :count))
  (checked-compile-and-assert
   ()
   `(lambda (x)
      (declare (type (integer 0 100) x))
      (labels ((f (n) (if (zerop n) 0 (1+ (f (1- n))))))
        (f x)))
   (:return-type unsigned-byte)
   ((0) 0)
   ((100) 100)))

(with-test (:name (:recursive-local-function-result-type :fib))
  (checked-compile-and-assert
   ()
   `(lambda (x)
      (declare (type (integer 0 30) x))
      (labels ((fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))))
        (fib x)))
   (:return-type unsigned-byte)
   ((0) 0)
   ((1) 1)
   ((20) 6765)))

(with-test (:name (:recursive-local-function-result-type :tree-depth))
  (checked-compile-and-assert
   ()
   `(lambda (tree)
      (labels ((depth (x)
                 (if (consp x)
                     (1+ (max (depth (car x)) (depth (cdr x))))
                     0)))
        (depth tree)))
   (:return-type unsigned-byte)
   ((nil) 0)
   (('(1 (2 (3)))) 5)))

(with-test (:name (:recursive-local-function-result-type :count-leaves))
  (checked-compile-and-assert
   ()
   `(lambda (tree)
      (labels ((c (x)
                 (cond ((null x) 0)
                       ((atom x) 1)
                       (t (+ (c (car x)) (c (cdr x)))))))
        (c tree)))
   (:return-type unsigned-byte)
   ((nil) 0)
   (('(a (b c) d)) 4)))

(with-test (:name (:recursive-local-function-result-type :max))
  (checked-compile-and-assert
   ()
   `(lambda (l)
      (declare (list l))
      (labels ((f (l)
                 (if l
                     (max (the fixnum (car l)) (f (cdr l)))
                     0)))
        (f l)))
   ;; FIXME: Ideally this would be (AND FIXNUM UNSIGNED-BYTE).
   ;; MAX becomes (IF (> R A) R A), and knowing that A is not negative
   ;; in the second branch would take the relation between A and R.
   (:return-type fixnum)
   ((nil) 0)
   (('(-5 3 -2)) 3)))

(with-test (:name (:recursive-local-function-result-type :mutual))
  (assert-type
   (lambda (x)
     (declare (type (integer 0 100) x))
     (labels ((ev (n) (if (zerop n) t (od (1- n))))
              (od (n) (if (zerop n) nil (ev (1- n)))))
       (ev x)))
   boolean))

(with-test (:name (:recursive-local-function-result-type :list))
  (assert-type
   (lambda (x)
     (declare (type (integer 0 100) x))
     (labels ((f (n) (if (zerop n) nil (cons n (f (1- n))))))
       (f x)))
   list))

;;; Result types of recursive functions and optimistic parameter types
;;; depending on each other.
(with-test (:name (:recursive-local-function-result-type :parameter-from-result))
  (checked-compile-and-assert
   ()
   `(lambda (n)
      (declare (type (integer 0 100) n))
      (labels ((f (n) (if (zerop n) 0 (1+ (f (1- n)))))
               (g (x) (if (< x 10) (g (1+ x)) x)))
        (g (f n))))
   (:return-type (integer 10))
   ((3) 10)
   ((20) 20)))

(with-test (:name (:recursive-local-function-result-type :result-from-parameter))
  (checked-compile-and-assert
   ()
   `(lambda (n)
      (declare (type (integer 0 100) n))
      (labels ((f (n acc) (if (zerop n) acc (1+ (f (1- n) (1+ acc))))))
        (f n 0)))
   (:return-type unsigned-byte)
   ((0) 0)
   ((5) 10)))

(with-test (:name (:recursive-local-function-result-type :result-to-own-parameter))
  (checked-compile-and-assert
   ()
   `(lambda (n)
      (declare (type (integer 0 100) n))
      (labels ((f (n) (if (zerop n) 0 (1+ (f (min 100 (f (1- n))))))))
        (f n)))
   (:return-type unsigned-byte)
   ((0) 0)
   ((1) 1)
   ((2) 2)))

(with-test (:name (:recursive-local-function-result-type :parameter-result-cycle))
  (checked-compile-and-assert
   ()
   `(lambda (x)
      (declare (type (integer 0 5) x))
      (labels ((f (p n) (if (zerop n) p (1+ (f (f p (1- n)) (1- n))))))
        (f 0 x)))
   (:return-type unsigned-byte)
   ((0) 0)
   ((2) 3)))

;;; F and G are in different tail sets.
(with-test (:name (:recursive-local-function-result-type :mutual-tail-sets))
  (checked-compile-and-assert
   ()
   `(lambda (x)
      (declare (type (integer 0 100) x))
      (labels ((f (n) (if (zerop n) 0 (1+ (g (1- n)))))
               (g (n) (if (zerop n) 0 (* 2 (f (1- n))))))
        (+ (f x) (g x))))
   (:return-type unsigned-byte)
   ((0) 0)
   ((3) 5)))

(with-test (:name (:recursive-local-function-result-type :stored-into-array))
  (checked-compile-and-assert
   ()
   `(lambda (n v)
      (declare (type (integer 0 10) n) (type (vector fixnum) v))
      (labels ((f (n) (if (zerop n) 0 (setf (aref v 0) (1+ (f (1- n)))))))
        (f n)))
   ((3 (make-array 1 :element-type 'fixnum :adjustable t)) 3))
  (checked-compile-and-assert
   ()
   `(lambda (n v)
      (declare (type (integer 0 10) n) (type (simple-array fixnum (1)) v))
      (labels ((f (n) (if (zerop n) 0 (setf (aref v 0) (1+ (f (1- n)))))))
        (f n)))
   (:return-type (and fixnum unsigned-byte))
   ((3 (make-array 1 :element-type 'fixnum)) 3)))

(with-test (:name (:recursive-local-function-result-type :multiple-values))
  (checked-compile-and-assert
   ()
   `(lambda (n)
      (declare (type (integer 0 10) n))
      (labels ((f (n)
                 (if (zerop n)
                     (values 0 :x)
                     (let ((r (f (1- n))))
                       (values (1+ r) :y)))))
        (f n)))
   (:return-type (values number (member :x :y) &optional))
   ((0) (values 0 :x))
   ((3) (values 3 :y)))
  ;; BOTH is in the tail set of the lambda, and returns what SUBTYPEP does.
  (assert-type
   (lambda (x y)
     (flet ((both (type) (and (typep x type) (subtypep y type))))
       (or (both 'number) (both 'cons))))
   (values boolean &optional boolean)))

(with-test (:name (:recursive-local-function-result-type :stored-into-cons))
  (assert-type
   (lambda (n c)
     (declare (type (integer 0 10) n))
     (labels ((f (n) (if (zerop n) 0 (setf (car c) (1+ (f (1- n)))))))
       (f n)))
   unsigned-byte))

(with-test (:name (:optimistic-type :step-narrower-than-initial-value))
  (checked-compile-and-assert
   ()
   `(lambda (c n)
      (declare (fixnum n))
      (labels ((f (x n) (if (<= n 0) x (f (ash x -8) (1- n)))))
        (integerp (f (cdr c) n))))
   (((cons 1 :x) 0) nil)
   (((cons 1 256) 1) t)))

;;; FOUND is set to what G returns, which is only solved for once
;;; FOUND's type is first assumed.
(with-test (:name (:optimistic-type :set-to-recursive-result))
  (checked-compile-and-assert
   ()
   `(lambda (x)
      (let ((found nil))
        (labels ((g (y) (if (consp y) (list (g (car y))) y)))
          (setq found (g x)))
        (if found :yes :no)))
   ((5) :yes)
   ((nil) :no)))

(with-test (:name :ir1-optimize-return-unused-recursive-result-type)
  (checked-compile-and-assert
      (:allow-style-warnings t)
      `(lambda (a b c)
         (labels ((%f8 (f8-1) (declare (ignore f8-1)) 0))
           (flet ((%f14 (f14-1 &optional (f14-2 a) (f14-3 b) (f14-4 0))
                    (declare (ignore f14-1 f14-4))
                    (case f14-3
                      ((-992)
                       (multiple-value-bind (v3 v5)
                           (if (%f8 0) (values 0 (%f8 f14-3)) (values 0 f14-2))
                         (declare (ignore v3 v5))
                         0))
                      (t 1))))
             (case (multiple-value-bind (v5 v6)
                       (if (%f14 0 0 0) (values a (%f14 0 b 0 a)) (values c 0))
                     (declare (ignore v5))
                     (case (identity c) ((12) 0) ((12) (%f14 v6)) (t a)))
               ((-5024) (%f8 0))
               (t (multiple-value-call #'%f8 (values 0)))))))
    ((1 2 3) 0))
  (checked-compile-and-assert
      ()
      `(lambda (c)
         (labels ((f (n) n)
                  (g (&optional k l)
                    (declare (ignore l))
                    (if k
                        (values 0 (f k))
                        t)))
           (unless c
             (if c
                 (the integer (g))))
           (g 0)
           (g 0 0)
           (f 0)))
    ((t) 0)
    ((nil) 0)))

(with-test (:name :*-rational-by-zero-type)
  (assert-type
   (lambda (n)
     (declare (rational n))
     (* n 0))
   (eql 0))
  (assert-type
   (lambda (n)
     (declare ((rational 4 9) n))
     (* n 0))
   (eql 0))
  (assert-type
   (lambda (n)
     (declare (integer n))
     (* n 8))
   (or (integer * -8) (integer 0 0) (integer 8)))
  (assert-type
   (lambda (n)
     (declare ((or float integer) n))
     (* n 7))
   (or float (integer * -7) (integer 0 0) (integer 7)))
  (assert-type
   (lambda (n)
     (declare (real n))
     (* n 0))
   (or float (eql 0)))
  (assert-type
   (lambda (n)
     (* n 0))
   (or (eql 0) float (complex float))))

(with-test (:name :/zero-type)
  (assert-type
   (lambda (n)
     (declare (rational n))
     (/ 0 n))
   (eql 0))
  (assert-type
   (lambda (n)
     (/ 0 n))
   (or (eql 0) float (complex float)))
  (assert-type
   (lambda (n)
     (truncate 0 n))
   (values (eql 0) (member 0.0d0 0.0 0) &optional))
  (assert-type
   (lambda (n)
     (truncate 0.0 n))
   (values (eql 0) (member 0.0d0 0.0) &optional))
  (assert-type
   (lambda (m n)
     (declare ((real 0 0) m))
     (truncate m n))
   (values (eql 0) (real 0 0) &optional))
  (assert-type
   (lambda (n)
     (floor 0 n))
   (values (eql 0) (member 0.0d0 0.0 0) &optional))
  (assert-type
   (lambda (n)
     (ceiling 0 n))
   (values (eql 0) (member 0.0d0 0.0 0) &optional))
  (assert-type
   (lambda (n)
     (ffloor 0 n))
   (values float (or float (integer 0 0)) &optional))
  (assert-type
   (lambda (n)
     (ffloor 0 (the rational n)))
   (values (single-float 0.0 0.0) (eql 0) &optional))
  (assert-type
   (lambda (n)
     (/ n 0))
   (or float (complex float)))
  (assert-type
   (lambda (n)
     (ftruncate 0 n))
   (values float (or float (eql 0)) &optional)))

(with-test (:name :-zero-type)
  (assert-type
   (lambda (n)
     (declare ((real 10 20) n))
     (- n n))
   (member 0.0d0 0.0 0))
  (assert-type
   (lambda (n)
     (declare (rational n))
     (- n n))
   (eql 0))
  (assert-type
   (lambda (n)
     (- n n))
   (or (eql 0) float (complex float))))

(with-test (:name :/-same-type)
  (assert-type
   (lambda (n)
     (declare ((real 1 20) n))
     (/ n n))
   (real 1 1))
  (assert-type
   (lambda (n)
     (declare ((real 1) n))
     (/ n n))
   (or (eql 1) float))
  (assert-type
   (lambda (n)
     (/ n n))
   (or (eql 1) float (complex float)))
  (assert-type
   (lambda (n)
     (truncate n n))
   (values (eql 1) (member 0 0d0 0f0) &optional))
  (assert-type
   (lambda (n)
     (declare (rational n))
     (truncate n n))
   (values (eql 1) (eql 0) &optional))
  (assert-type
   (lambda (n)
     (declare (rational n))
     (ffloor n n))
   (values (single-float 1.0 1.0) (integer 0 0) &optional))
  (assert-type
   (lambda (n)
     (ftruncate n n))
   (values float (or float (eql 0)) &optional))
  (assert (not (ctu:ir1-named-calls `(lambda (n)
                                       (declare ((integer 10 300) n))
                                       (ffloor n n))))))

(with-test (:name (:recursive-local-function-result-type :parameter-from-own-result :lp2168790))
  (checked-compile-and-assert
   ()
   `(lambda ()
      (flet ((f (n)
               (1+ n)))
        (f (f 0))))
   (() 2)))

(with-test (:name (:recursive-local-function-result-type :parameter-from-own-result :shrinking))
  (checked-compile-and-assert
   ()
   `(lambda ()
      (flet ((f (n)
               (* n n)))
        (f (f 2))))
   (() 16)))

(with-test (:name (:recursive-local-function-result-type :parameter-from-own-result :mixed-numbers))
  (checked-compile-and-assert
   ()
   `(lambda ()
      (flet ((f (n)
               (+ n 0.5)))
        (f (f 0))))
   (() 1.0)))

(with-test (:name (:recursive-local-function-result-type :parameter-from-own-result :characters))
  (checked-compile-and-assert
   ()
   `(lambda ()
      (flet ((f (c)
               (code-char (1+ (char-code c)))))
        (f (f #\a))))
   (() #\c)))

(with-test (:name (:setq-derive-type :declared-counter))
  (assert-type
   (lambda (l)
     (let ((c 0))
       (declare (fixnum c))
       (dolist (x l c)
         (when x
           (incf c)))))
   (and unsigned-byte fixnum)))

(macrolet ((def (name init step type)
             `(with-test (:name (:setq-derive-type ,name))
                (assert-type
                 (lambda (n)
                   (declare (fixnum n))
                   (let ((x ,init))
                     (dotimes (i n x)
                       (setq x ,step))))
                 ,type))))
  (def :guarded 0 (if (< x 50) (1+ x) x) (mod 51))
  (def :either-way 50 (cond ((< x 40) (+ x 3)) ((> x 60) (- x 3)) (t x))
    (integer 50 50))
  (def :min 0 (min 100 (+ x 3)) (or (integer 0 0) (integer 3 100)))
  (def :max 100 (max 0 (- x 3)) (or (mod 98) (integer 100 100)))
  (def :abs -5 (abs (1- x)) (or (integer -5 -5) (mod 7)))
  (def :logior 1 (logior x (ash x 1)) (integer 1))
  (def :square 2 (* x x) (or (integer 2 2) (integer 4)))
  (def :integer-to-float 0 (+ x 0.5)
    (or (integer 0 0) (single-float 0.5 0.5) (single-float 1.0)))
  (def :mixed 0 (if (> x 10) (/ x 2.0) (1+ x)) (or (mod 12) (single-float 5.0))))

(with-test (:name (:setq-derive-type :negated))
  (assert-type
   (lambda (n)
     (declare (fixnum n))
     (let ((x 1))
       (dotimes (i n x)
         (setq x (- x)))))
   (or (integer -1 -1) (integer 1 1))))

(with-test (:name (:setq-derive-type :value-of-each-set))
  (assert-type
   (lambda (y z)
     (let ((x nil))
       (if (and (typep y 'fixnum) (typep z 'fixnum))
           (values (setq x y) (setq x z) x)
           (values 0 0 0))))
   (values fixnum fixnum fixnum &optional)))

(macrolet ((def (name init step type)
             `(with-test (:name (:setq-derive-type :narrowed-later ,name))
                (assert-type
                 (lambda (notes)
                   (let ((x ,init))
                     (dolist (n notes x)
                       (let ((old (car n))
                             (new (cdr n)))
                         (declare ((unsigned-byte 8) old new))
                         (when (> new old)
                           (error "~S grew." n))
                         (let ((d (- old new)))
                           (setq x ,step))))))
                 ,type))))
  (def :+ 0 (+ x d) unsigned-byte)
  (def :- 0 (- x d) (integer * 0))
  (def :if 0 (if (evenp d) (+ x d) x) unsigned-byte)
  (def :nested 0 (+ (* 2 x) d) unsigned-byte)
  (def :1+ 0 (1+ (+ x d)) unsigned-byte)
  (def :* 1 (* x (1+ d)) (integer 1))
  (def :logior 0 (logior x d) (unsigned-byte 8))
  (def :ash 1 (ash x d) (integer 1)))

(with-test (:name (:optimistic-type :copy-of-recursive-result-through-optional))
  (flet ((check (form)
           (checked-compile-and-assert () form ((t) :ok))))
    (check '(lambda (x)
             (multiple-value-bind (a b)
                 (and x (labels ((f (n)
                                   (if (< n 0)
                                       3
                                       (f (- n 1)))))
                          (f 1)))
               (declare (ignore b))
               (let ((c a))
                 (if (eql c 3) :ok :bad)))))
    (check '(lambda (x)
             (multiple-value-bind (a b)
                 (and x (labels ((f (n)
                                   (if (< n 0)
                                       3
                                       (f (- n 1)))))
                          (f 1)))
               (declare (ignore b))
               (let* ((c a) (d c) (e d))
                 (if (eql e 3) :ok :bad)))))
    (check '(lambda (x)
             (funcall (lambda (&optional (a (and x (labels ((f (n)
                                                              (if (< n 0)
                                                                  3
                                                                  (f (- n 1)))))
                                                     (f 1)))))
                        (let ((c a))
                          (if (eql c 3) :ok :bad))))))))

(with-test (:name (:optimistic-type :copy-through-variable-of-unchanged-type))
  (checked-compile-and-assert ()
      '(lambda (a b)
        (let ((m (or (if a
                         (funcall ((lambda () (lambda (n) (max 6 n)))) b))
                     (error "")))
              (n (if 0 0)))
          (setq m m)
          (- m n)))
    ((5 5) 6)))

(with-test (:name (:optimistic-type :copy-through-set-variable))
  ;; lp#2174525
  (checked-compile-and-assert ()
      '(lambda (c d)
        (multiple-value-bind (v10 v9) (values 1 0)
          (declare (ignore v9))
          (multiple-value-bind (v10 v7 v9)
              (if (not (minusp (min 4323771237324570
                                    (max -667621502401930
                                         (shiftf v10 (ignore-errors (truncate c)))))))
                  (values (min 12 (max 0 v10)) 0 0)
                  (values 0 0 0))
            (declare (ignore v10 v7 v9))
            (handler-case d))))
    ((-204896145371609360573994998991770753794889708248227 7) 7)))

(with-test (:name (:optimistic-type :copies-between-local-functions))
  (assert-type
   (lambda (l)
     (labels ((head (l c)
                (declare (fixnum c))
                (if l
                    (if (car l)
                        (join (cdr l) (1+ c))
                        (join (cdr l) c))
                    c))
              (join (l c)
                (declare (fixnum c))
                (head l c)))
       (head l 0)))
   (and unsigned-byte fixnum))
  (assert-type
   (lambda (l)
     (labels ((head (l c)
                (declare (fixnum c))
                (if l
                    (if (car l)
                        (list (join (cdr l) (1+ c)))
                        (list (join (cdr l) c)))
                    c))
              (join (l c)
                (declare (fixnum c))
                (list (head l c))))
       (head l 0)))
   (or cons (and unsigned-byte fixnum))))

(with-test (:name (:recursive-local-function-result-type :merged-tail-set :lp2169497))
  (checked-compile-and-assert
   (:allow-style-warnings t)
   `(lambda (f)
      (labels ((a (&rest r)
                 (let ((x -33))
                   x))
               (b ()
                 (a (a))))
        (funcall f (apply #'a (b) nil))
        (+ (let ((min (let ((arg 5))
                        (let ((max (a)))
                          (if (< max arg)
                              max
                              arg)))))
             min)
           (if t 8 0))))
   ((#'identity) -25)))

(with-test (:name (:recursive-local-function-result-type :merged-into-bounded-tail-set :lp2169657))
  (let ((fun (checked-compile
              `(lambda (a f)
                 (declare (optimize (speed 0)))
                 (flet ((g (d)
                          (the double-float
                               (if d
                                   (let ((e 864.0d0))
                                     e)
                                   (labels ((i (n x)
                                              (declare (ignore x))
                                              (if *
                                                  (let ((r (j (1- n))))
                                                    (x)
                                                    r)
                                                  (labels ((k (p)
                                                             (l p 986567.0d0)
                                                             -973.0d0)
                                                           (l (u w)
                                                             (declare (ignore u w))
                                                             d))
                                                    (k 0))))
                                            (j (m)
                                              (declare ((integer 0 5) m))
                                              (if (plusp m)
                                                  (let ((r (i (1- m) 1)))
                                                    r)
                                                  651222.0d0)))
                                     (i 2 *))))))
                   (funcall f (g a))))
              :allow-style-warnings t)))
    (assert (= (funcall fun 255 #'identity) 864.0d0))))

(with-test (:name (:recursive-local-function-result-type :parameter-from-own-result :oscillating))
  (assert-type
   (lambda ()
     (flet ((f (n)
              (- 1 n)))
       (f (f (f 5)))))
   (or (integer -4 -4) (integer 5 5))))

(with-test (:name :the-lambda)
  (checked-compile
   `(lambda ()
      (declare (optimize speed))
      (the (function (fixnum))
           (lambda (n) (> n 1))))
   :allow-notes nil)
  (assert (nth-value 2
                     (checked-compile
                      `(lambda ()
                         (the (function * (values integer &optional))
                              (lambda (n) (+ n 1.0))))
                      :allow-warnings t)))
  (assert (nth-value 2
                     (checked-compile
                      `(lambda ()
                         (the (function * (values integer &optional))
                              (lambda (&optional (n 0)) (+ n 1.0))))
                      :allow-warnings t)))
  (assert (nth-value 2
                     (checked-compile
                      `(lambda ()
                         (the (function * (values integer &optional))
                              (lambda (&key (n 0)) (+ n 1.0))))
                      :allow-warnings t)))
  (assert (nth-value 2
                     (checked-compile
                      `(lambda ()
                         (let ((n (lambda (&optional (n 0)) (+ n 1.0))))
                           (values (the (function * (values integer &optional)) n)
                                   n)))
                      :allow-warnings t)))
  (checked-compile `(lambda () (the (function * list) (lambda (&rest r) r)))))

(with-test (:name :lvar-ref-recursion)
  (checked-compile `(lambda ()
                      (declare (optimize debug))
                      (labels ((m (z vars)
                                 (m z vars)))
                        (m 1 (error "x")))))
  (checked-compile `(lambda ()
                      (labels ((f (a)
                                 (if (plusp a)
                                     (f a)
                                     (catch 'a))))
                        (+ (f) (f *))))
                   :allow-warnings t)
  (checked-compile `(lambda (a)
                      (labels ((f (a b)
                                 (if (plusp a)
                                     (f (1- a) b)
                                     a)))
                        (+ (lognot a)
                           (f 1
                              (if (>= 5 a)
                                  8
                                  (mod a 8))))))))

(with-test (:name :mv-call-lambda-type)
  (assert-type
   (lambda (f)
     (multiple-value-call
         (lambda (&rest r) (1+ (car r)))
       (funcall f)))
   number))

(with-test (:name :local-call-coerce-tns)
  `(lambda ()
     (declare (optimize speed (safety 0)))
     (labels ((f0 ()
                (ldb (byte 32 0)
                     (let ((l (funcall *)))
                       (do () ((> * l) *)
                         (return *)))))
              (f1 (a)
                (funcall * (+ a (f0))))
              (f2 (a)
                (cond (*
                       (ldb (byte 11 1) a))
                      ((f1 a)
                       a)
                      (t (f0)))
                ))
       (values (f1 1)
               (f2 (f0))
               (f2 2))))
  (checked-compile
   `(lambda (n m)
      (declare (optimize (speed 0) (debug 2)))
      (labels ((f1 (a)
                 a
                 32)
               (f2 (a)
                 (block nil
                   (return
                     ((lambda (p)
                        (values
                         (ceiling p
                                  (let ((d a))
                                    (if (<= -1 d 5)
                                        d)))))
                      (let ((o (ash 1 (logand a 7))))
                        (loop while (funcall n (- a))
                              do (setq o (ldb (byte 32 0) (f1 a))))
                        o)))
                   (f1 1))))
        (or * * 4)
        (values (f2 (f2 (- (ldb (byte 32 0) m) 2))))))))

(with-test (:name :let-lvar-dest-single-use)
  (checked-compile-and-assert
      ()
      `(lambda (n)
         (declare (fixnum n))
         (flet ((f (a)
                  (eql a 0)))
           (values (f (rem n 3))
                   (f n))))
    ((0) (values t t))
    ((1) (values nil nil))
    ((3) (values t nil))))

(with-test (:name :bypass-if)
  (checked-compile-and-assert
      ()
      `(lambda (x n j)
         (let ((n (car (if x n nil))))
           (incf j)
           (if n
               1
               j)))
    ((1 nil 3) 4)
    ((1 '(a) 3) 1)
    ((nil '(a) 3) 4)))

(with-test (:name :ir1-optimize-mv-call-dead)
  (checked-compile
   `(lambda (n)
      (labels ((f1 (&key)
                 1)
               (f2 ()
                 (apply #'f1 nil)))
        (declare (inline f2))
        (+ (apply #'f2 n)
           (apply #'f2 nil)))))
  (checked-compile
   `(lambda ()
      (labels ((f0 (a))
               (f1 (b c))
               (f3 ()
                 (f1 (f1 (f0 127) 2))))
        (declare
         (inline f0)
         (inline f3))
        (+ #'f3 (apply #'f3 nil))))
   :allow-warnings t
   :allow-style-warnings t))

(with-test (:name :number-stack-unread-arg)
  (checked-compile-and-assert
      ()
      `(lambda (i n)
         (declare ((signed-byte 64) i))
         (labels ((f (a b)
                    (if (plusp a)
                        (f (1- a) b)
                        (catch 'a))))
           (values
            (if (< i -17592186044417)
                i
                1)
            (f n i))))
    ((5 3) (values 1 nil)))
  (checked-compile
   `(lambda ()
      (labels ((f (a)
                 (if (f 1.0d0)
                     (f a)
                     1)))
        (if (f 4.0d0)
            0)))))

(with-test (:name :default-values-constantp)
  (checked-compile
   `(lambda ()
      (flet ((f (b &key c (d (if nil b)))
               (values c d)))
        (f 1 :c 4))
      (flet ((f (b &key c (d (if 1 2 b)))
               (values c d)))
        (f 1 :c 4))
      (flet ((f (&key c (d (if nil c)))
               d))
        (f :c 4)))))

(with-test (:name :propagate-to-args-deleted-args)
  (checked-compile
   `(lambda ()
      (labels ((f (a b &key c (d (if nil b)))
                 (declare (ignore c a))
                 (f 1 2 :c (f 3 d :c 3))))
        (f 1 2 :c 4)))))

(with-test (:name :accumulate-optimistic-arg-types-delete-fun)
 (checked-compile
  `(lambda ()
     (declare (optimize speed))
     (labels ((f1 ()
                (if nil
                    (labels ((g12 (n14 x16)
                               (print (g13 2 (<= n14 x16))))
                             (g13 (n15 x17)
                               (let ((r19 (g12 1 2)))
                                 (error "~a" r19))))
                      (g12 0 1)))))
       (f1)))))

(with-test (:name :nlx-restore-nsp)
  (checked-compile-and-assert
      ()
      `(lambda (a b)
         (-
          (block nil
            (unwind-protect 9
              (return (- (ldb (byte 63 0) a) 4611686018427387905))))
          (- (ldb (byte 63 0) b) 4611686018427387904)))
    ((4611686018427387903 0) 4611686018427387902)))

(with-test (:name :erase-lvar-type-lambda-var-types)
  (checked-compile-and-assert
   ()
   `(lambda (l)
      (labels ((f (l)
                 (loop for e in (cdr l)
                       for i14 below 8
                       sum -12)))
        (f (cons 0 l))))
   ((nil) 0)
   (('(1)) -12))
  (checked-compile-and-assert
      ()
      `(lambda (i)
         (flet ((f1 (a &rest r)
                  (declare (integer a)
                           (ignore r))
                  (if (plusp a)
                      (progn
                        (check-type a integer)
                        -9))))
           (f1
            (mod
             (multiple-value-call #'min 0 (lognot i))
             6))))
    ((4) -9)))

(with-test (:name :same-ref-recompute-without-sets)
  (assert (nth-value 2
                     (checked-compile
                      `(lambda (a)
                         (declare ((integer -3 3) a))
                         (+
                          (let (b)
                            (if (eq a a)
                                (setq b 1d0)
                                (setq b a))
                            (the integer b))
                          (progn (check-type a integer) 0)))
                      :allow-warnings t)))
  (assert-type
   (lambda (x)
     (flet ((f (a n)
              n
              a))
       (f
        (let ((u 2d0))
          (if (> x x)
            (setq u 15))
          (typecase u
            (integer u)
            (double-float 10)))
        (if nil (setf x 2)))))
   (eql 10)))

(with-test (:name :optional-type-check-supplied-p)
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (&optional (a 1 p) (b 2) (c 3))
         (declare (type (integer 0 5) b))
         (values a b c p))
    ((1 2 9) (values 1 2 9 t))
    ((1 8 3) (condition 'type-error))))

(with-test (:name :check-type-faster-type-derivation)
  (assert-type
   (lambda (i)
     (declare (optimize (speed 0)))
     (check-type i cons)
     i)
   cons))

(with-test (:name :ppc64-environment-conflicts)
  (checked-compile-and-assert
      ()
      `(lambda (i f)
         (declare (fixnum i)
                  (single-float f))
         (+ (catch t (throw t 4))
            (+ f i)))
    ((1 1.0) 6.0)))

(with-test (:name :reuse-move-coercion-loop)
  (checked-compile-and-assert
      ()
      `(lambda (a b)
         (labels ((f0 (q)
                    (let ((m -170141183460469231731687303715884105600))
                      (loop for i from 0 below 7
                            do (setq m
                                     (let ((w
                                             (if (>= m i)
                                                 q
                                                 m)))
                                       (- (ldb (byte 128 0) (+ (ldb (byte 64 0) w)
                                                               170141183460469231731687303715884105728))
                                          170141183460469231731687303715884105728))))
                      m)))
           (declare (ftype (function ((signed-byte 128))) f0))
           (f0 (logeqv a b))))
    ((-170141183460469231731687303715884105728 170141183460469231731687303715884105727) 0)
    ((1 2) 18446744073709551612)))

(with-test (:name :reverse-values-list-immediately-used)
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (l)
         (let ((x (reverse l)))
           (setf (car l) 10)
           (values-list (the list x))))
    (((list 1 2 3)) (values 3 2 1))))

(with-test (:name :node-fun-type-no-returns)
  (checked-compile-and-assert
      ()
      `(lambda (x)
         (labels ((f (a &optional b)
                    (if (plusp a)
                        (apply #'f *)
                        (funcall x b))))
           (values (funcall x 3)
                   (f 0 6))))
    (((lambda (x) (+ x 2))) (values 5 8))))

(with-test (:name :constraint-pending-calls)
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (n)
        (flet ((f ()
                 (flet ((g (&key (l (return-from f))) (declare (ignore l))))
                   (declare (notinline g))
                   (flet ((h (&key (k (g)))
                            (error "~a" k)))
                     (declare (notinline h))
                     (h)))))
          (let ((i 0))
            (tagbody
               (go a)
             b
               (go c)
             d
               (f)
             c
               (if n
                   (go d))
               (incf i)
             a
               (if (> i 0)
                   (go b))))))
    ((nil) nil)
    ((t) nil)))

(with-test (:name :cast-externally-checkable-p-single-use)
  (checked-compile-and-assert
      ()
      `(lambda (b n)
         (declare ((rational (-1023) (1023)) b)
                  (fixnum n))
         (flet ((f (m)
                  (logand m 1023)))
           (values (f n)
                   (f (the integer (- b 77371252455336267181195265))))))
    ((-1 -3) (values 1021 1022))))

(with-test (:name :erase-lvar-type-nil)
  (checked-compile-and-assert
      ()
      `(lambda (n d)
         (declare ((integer -5 -1) d))
         (- (floor n (floor d 9))))
    ((10 -2) 10)))

(with-test (:name :ir1-finalize-delete-cast-update-tail-set-type)
  (checked-compile-and-assert
   ()
   `(lambda ()
      (LABELS ((F ()
                 -15)
               (G ()
                 (the (INTEGER -32768) (F))))
        (DECLARE (notinline f g))
        (+
         (FLET ((H ()
                  (CASE -40562343327224770087344708517377
                    (2 (f))
                    (T -40562343327224770087344708517377))))
           (DECLARE (notinline h))
           (H))
         (G))))
   (() -40562343327224770087344708517392)))

(with-test (:name :find-result-type-deleted-nodes)
 (assert (nth-value
          2
          (checked-compile
           `(lambda ()
              (declare (optimize debug))
              ((lambda nil) 1)
              (flet ((f (x)))
                (f (handler-case * (error nil)))))
           :allow-warnings t))))

(with-test (:name :publish-optimistic-types-reoptimize)
  (assert-type
   (lambda ()
     (declare (optimize (debug 2)))
     (flet ((g (b)
              b))
       (g (flet ((f (l m)
                   (min l m)))
            (f 0 (mod 28d0 4))))))
   (eql 0)))

(with-test (:name :erase-lvar-type-nil)
  (checked-compile-and-assert
      ()
      `(lambda (x)
         (declare (fixnum x))
         (multiple-value-bind (q r) (truncate (abs x) 100)
           (declare (ignore q))
           (opaque-identity (flet ((f ()
                                     (zerop r)))
                              (declare (notinline f))
                              (f)))))
    ((100) t)
    ((101) nil)))

(with-test (:name :local-ftype-multiple-uses)
  (assert-type
   (lambda (f x)
     (declare (type (or null (function (t) (mod 8))) f))
     (1+
      (if f
          (funcall f x))))
   (integer 1 8))
  (assert-type
   (lambda (f x)
     (declare (type (function (t) (values (mod 5) &optional)) f))
     (flet ((n () (funcall f x)))
       (+ (n) (n))))
   (mod 9)))

(with-test (:name :locally-no-references)
  (checked-compile-and-assert
      ()
      `(lambda ()
         (let (x)
           (locally (declare (float x))
             (setf x 1.0)
             x)))
    (() 1.0)))

(with-test (:name :local-call-bad-keywords)
  (assert (nth-value 2
                     (checked-compile
                      `(lambda (v)
                         (declare (optimize (debug 2)))
                         (labels ((f (&key k)
                                    (f)
                                    (values k v)))
                           (declare (inline f))
                           (f 1 2 :allow-other-keys t)))
                      :allow-warnings t))))

(with-test (:name :tail-call-deletion-notes)
 (checked-compile
  `(lambda (f) (set-difference (union f '(1)) nil))
  :allow-notes nil))

(with-test (:name :accumulate-optimistic-arg-types-deleted-calls)
  (checked-compile
   `(lambda ()
      (labels ((g (a b)
                 (f a)
                 (g a b))
               (f (a)
                 (f a)))
        (g 2 (error "x"))))))

(with-test (:name :closures-for-unread-set-vars)
  (checked-compile-and-assert
      ()
      `(lambda (i f)
         (multiple-value-call
             (lambda ()
               (setf i 0))
           (funcall f))
         1)
    ((1 (lambda () (values))) 1)))

;;; When PROPAGATE-FUN-CHANGE expanded a local INLINE function via
;;; CONVERT-CALL-IF-POSSIBLE -> MAYBE-EXPAND-LOCAL-INLINE, any global
;;; inline expansion inside it (with IR1-CONVERTING-NOT-OPTIMIZING-P = T)
;;; queued an OPTIONAL-DISPATCH and its &MORE-PROCESSOR on
;;; COMPONENT-NEW-FUNCTIONALS without running LOCALL-ANALYZE-COMPONENT.
;;; IR1-OPTIMIZE could then walk into the unanalyzed &MORE-PROCESSOR and
;;; transform (%NEGATE (- #:N-COUNT 1)): NEGATE-LVAR called TRANSFORM-CALL
;;; on (-) -> LOCALL-ANALYZE-COMPONENT, deleting the unused
;;; &MORE-PROCESSOR while IR1-TRANSFORM for %NEGATE in that same block
;;; was still on the stack, tripping (AVER (NOT (BLOCK-DELETE-P BLOCK))).
(declaim (inline local-inline-locall-callee local-inline-locall-caller))
(defun local-inline-locall-callee (&key k) k)
(defun local-inline-locall-caller (fn p)
  (declare (function fn))
  (if p (funcall fn) (funcall fn)))

(with-test (:name :local-inline-locall-analyze)
  (checked-compile-and-assert
      ()
      `(lambda (p)
         (flet ((body () (local-inline-locall-callee)))
           (declare (inline body))
           (local-inline-locall-caller #'body p)))
    ((t) nil)
    ((nil) nil)))

(with-test (:name :substitute-single-use-lvar-cast-exit)
  (checked-compile-and-assert
   ()
   `(lambda (a)
      (flet ((f (b)
               (block nil
                 (tagbody
                    (return (funcall (opaque-identity (lambda () (go l)))))
                  l
                    (return (the integer b))))))
        (- (f (* (the integer a) 3)))))
   ((1) -3)))

(with-test (:name :%constant-fold-call-multiple-uses-constant-refs)
  (checked-compile-and-assert
      ()
      `(lambda (n)
         (multiple-value-bind (a b)
             (if n
                 (values nil nil)
                 (values 1 1))
           (declare (ignore a))
           (if (eql b nil)
               1
               -1)))
    ((t) 1)
    ((nil) -1)))

(with-test (:name :intern-type)
  (assert-type
   (lambda ()
     (values (intern "A")))
   (and symbol (not null)))
  (assert-type
   (lambda ()
     (values (intern "A" :cl)))
   (and symbol (not null)))
  (assert-type
   (lambda (x)
     (values (intern x :keyword)))
   keyword))

(with-test (:name :find-class-type)
  (assert-type
   (lambda (a)
     (find-class a))
   class)
  (assert-type
   (lambda (a)
     (find-class a t))
   class)
  (assert-type
   (lambda (a)
     (find-class a nil))
   (or class null)))

(with-test (:name :parse-integer-type)
  (assert-type
   (lambda (a)
     (parse-integer a))
   (values integer (integer 1 (#.array-dimension-limit)) &optional))
  (assert-type
   (lambda (a)
     (parse-integer a :radix 8))
   (values integer (integer 1 (#.array-dimension-limit)) &optional))
  (assert-type
   (lambda (a)
     (parse-integer a :junk-allowed t))
   (values (or integer null) (integer 0 (#.array-dimension-limit)) &optional))
  (assert-type
   (lambda (a)
     (parse-integer a :junk-allowed nil))
   (values integer (integer 1 (#.array-dimension-limit)) &optional))
  (assert-type
   (lambda (a)
     (parse-integer a :start 2))
   (values integer (integer 3 (#.array-dimension-limit)) &optional))
  (assert-type
   (lambda (a)
     (parse-integer a :start 2 :junk-allowed t))
   (values (or integer null) (integer 2 (#.array-dimension-limit)) &optional))
  (assert-type
   (lambda (a j)
     (declare (boolean j))
     (parse-integer a :end 2 :junk-allowed j))
   (values (or (integer -9 99) null) (integer 0 2) &optional))

  (assert-type
   (lambda (a)
     (declare ((simple-string 1) a))
     (parse-integer a))
   (values (integer 0 9) (eql 1) &optional))
  (assert-type
   (lambda (a)
     (declare ((simple-string 3) a))
     (parse-integer a))
   (values (integer -99 999) (integer 1 3) &optional))
  (assert-type
   (lambda (a)
     (declare ((simple-string 4) a))
     (parse-integer a :radix 16))
   (values (integer -4095 65535) (integer 1 4) &optional))
  (assert-type
   (lambda (a)
     (declare ((simple-string 4) a))
     (parse-integer a :radix 2 :junk-allowed t))
   (values (or (integer -7 15) null) (integer 0 4) &optional))
  (assert-type
   (lambda (a)
     (declare ((or (simple-string 2) (simple-string 3)) a))
     (parse-integer a))
   (values (integer -99 999) (integer 1 3) &optional))
  (assert-type
   (lambda ()
     (parse-integer "123"))
   (values (eql 123) (eql 3) &optional))

  (assert-type
   (lambda (a)
     (declare ((vector character 3) a))
     (parse-integer a))
   (values integer (integer 1 (#.array-dimension-limit)) &optional))

  (assert-type
   (lambda (a)
     (parse-integer a :end 2))
   (values (integer -9 99) (integer 1 2) &optional))
  (assert-type
   (lambda (a)
     (parse-integer a :start 2 :end 5))
   (values (integer -99 999) (integer 3 5) &optional))
  (assert-type
   (lambda (a start end)
     (declare ((integer 1 3) start)
              ((integer 4 6) end))
     (parse-integer a :start start :end end :radix 16))
   (values (integer -65535 1048575) (integer 2 6) &optional))
  (assert-type
   (lambda (a)
     (parse-integer a :start 2 :end 5 :junk-allowed t))
   (values (or (integer -99 999) null) (integer 2 5) &optional))

  (assert-type
   (lambda (a)
     (declare ((simple-string 5) a))
     (parse-integer a :start 2 :end nil))
   (values (integer -99 999) (integer 3 5) &optional))
  (assert-type
   (lambda (a)
     (declare ((simple-string 5) a))
     (parse-integer a :start 2 :junk-allowed t))
   (values (or (integer -99 999) null) (integer 2 5) &optional))
  (assert-type
   (lambda (a end)
     (declare ((simple-string 5) a)
              ((or null (integer 0 2)) end))
     (parse-integer a :end end))
   (values (integer -9999 99999) (integer 1 5) &optional))
  (assert-type
   (lambda (a end)
     (declare ((simple-string 2) a)
              ((integer 0 10) end))
     (parse-integer a :end end))
   (values (integer -9 99) (integer 1 2) &optional))
  (assert-type
   (lambda (a end)
     (declare (string a)
              ((or null (integer 0 3)) end))
     (parse-integer a :end end))
   (values integer (integer 1 (#.array-dimension-limit)) &optional))

  (assert-type
   (lambda (a r)
     (declare ((integer 2 8) r))
     (parse-integer a :end 3 :radix r))
   (values (integer -63 511) (integer 1 3) &optional))
  (assert-type
   (lambda (a r)
     (declare ((member 10 16) r))
     (parse-integer a :end 2 :radix r))
   (values (integer -15 255) (integer 1 2) &optional)))

(with-test (:name :almost-immediately-used-p-unreachable-dest)
  (checked-compile
   `(lambda (a)
      (let ((b 4))
        (tagbody
         top
           (let ((c (+ b 1)))
             (1+ a)
             (if a
                 (go top))
             (loop
              (if *
                  (return))
              (setq a c)))
           (setq b a)
           (go top)))))
  (checked-compile
   `(lambda (a)
      (let ((b 4))
        (labels ((f ()
                   (let ((c (+ b 1)))
                     (1+ a)
                     (if a
                         (f)
                         (progn
                           (loop
                            (if *
                                (return))
                            (setq a c))
                           (setq b a)
                           (f))))))
          (f)))))
  ;; The walk doesn't come back to the node it started from.
  (checked-compile
   `(lambda (x)
      (let ((r (car x)))
        (labels ((f ()
                   (labels ((g () x))
                     (g))
                   (f)))
          (f))
        r))))

(with-test (:name :unused-initial-value-assignment)
  (checked-compile-and-assert
      ()
      `(lambda (n)
         (declare (type (unsigned-byte 64) n))
         (labels ((f (x)
                    (setq x (ash n -1)
                          n x)
                    (if (> x 2)
                        (f nil)
                        x)))
           (f nil)))
    ((1) 0)
    ((3) 1)
    ((9) 2))
  (checked-compile-and-assert
      ()
      `(lambda (n y)
         (declare (double-float n))
         (labels ((f (x)
                    (setq x (* n 2)
                          n (- x 10))
                    (if (> x 0)
                        (f y)
                        (- x))))
           (f nil)))
    ((6d0 #\a) 12d0)
    ((6d0 5) 12d0)))

(with-test (:name :erase-lvar-type-variable-values)
  (checked-compile
   `(lambda (x)
      (multiple-value-bind (a b d)
          (block nil
            (opaque-identity (lambda ()
                               (return x)))
            (values 1 2 3))
        (declare (ignore a))
        (list b d)))))

(with-test (:name :map-refs-same-variable-twice)
  (checked-compile-and-assert
   ()
   `(lambda ()
      (flet ((f (a b)
               (incf (car a))
               (car b)))
        (let ((l (list 1)))
          (f l l))))
   (() 2)))

(with-test (:name :map-refs-permuted-variables)
  (let ((fun (checked-compile
              `(lambda ()
                 (labels ((f (a b c n)
                            (if (= n 0)
                                (incf (car b))
                                (f b c a (1- n)))))
                   (declare (notinline f))
                   (f (list 1) (list 10) (list 100) 2))))))
    (assert (= (funcall fun) 2))
    (assert (= (funcall fun) 2))))

(with-test (:name :map-refs-recursion)
  (checked-compile
   `(lambda (x y z)
      (block nil
        (unless (listp x) (return))
        (unless (realp x) (return))
        (labels ((f (a b c)
                   (f c b (if c a (list a)))))
          (f y 1 z))))))

(with-test (:name :map-all-uses-recursion)
  (checked-compile
   `(lambda (x z)
      (block nil
        (unless (listp z) (return))
        (unless (realp z) (return))
        (labels ((m (x y z)
                   (setq y (car x))
                   (m z y x)))
          (m x z nil))))))

(with-test (:name :fold-list-accessors-join)
  (checked-compile-and-assert
   (:optimize nil)
   `(lambda (a b q)
      (declare (optimize (debug 2)))
      (let* ((v (list a b))
             (w v)
             (x (if q w (progn (opaque-identity 0) w))))
        (list (car x) v)))
   ((1 2 t) '(1 (1 2)) :test #'equal)))

(with-test (:name :node-walking-loops)
  (checked-compile
   `(lambda (n)
      (when (and n
                 (not n))
        (labels ((f (a)
                   (f (- a))))
          (f n)))))
  (checked-compile
   `(lambda (n)
      (when (and n
                 (not n))
        (labels ((f (a)
                   (f (* (ash a -2) 2))))
          (f n)))))
  (checked-compile
   `(lambda (n)
      (when (and (realp n) (< n 0) (> n 1))
        (labels ((f (a)
                   (f (floor (- a 3)))))
          (f n)))))
  (checked-compile
   `(lambda (n)
      (labels ((f (a)
                 (f (the (integer 1 100) (ash (ash a 7) -7)))))
        (when (and n (not n))
          (f n)))))
  (checked-compile
   `(lambda (n)
      (declare (optimize speed))
      (if (and (integerp n) (not n))
          (labels ((f (a)
                     (g (round a)))
                   (g (b)
                     (f
                      (ash
                       (if (zerop (random 2))
                           (ffloor (ash -1 7))
                           b)
                       5))))
            (f n)))))
  (checked-compile
   `(lambda (n)
      (declare (optimize speed))
      (if (and (integerp n) (not n))
          (labels ((f (a)
                     (g (round a)))
                   (g (b)
                     (f
                      (ash
                       (if (zerop (random 2))
                           (ffloor (ash -1 7))
                           b)
                       -5))))
            (f n)))))
  (checked-compile
   `(lambda ()
      (declare (optimize speed))
      (let (a b)
        (when a
          (labels ((c (d)
                     (e d))
                   (e (g)
                     (c (ash (if b 1 g) -5))))
            (c a)))))))

(with-test (:name :mv-bind-unused-values)
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda ()
         (declare (optimize (debug 1)))
         (multiple-value-bind (a b c)
             (block nil
               (eval (lambda () (return)))
               (values 2 3))
           (declare (ignore a))
           (values b c)))
    (() (values 3 nil))))

(with-test (:name :replace-chain-types)
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (p a)
         (values
          (aref (the (vector t) a) 0)
          (case (mod (logand 53 p) 4)
            ((0 1))
            (2 (print 20)))))
    ((3 #(1)) (values 1 nil))))

(with-test (:name :principal-lvar-ref-use-cast-cycle)
  (checked-compile
   `(lambda ()
      (declare (optimize (debug 2)))
      (labels ((f (l)
                 (cadr l)
                 (f (the list l))))
        (f (error "x")))))
  (checked-compile
   `(lambda ()
      (labels ((f (l) (cadr l) (g (the list l)))
               (g (m) (cadr m) (f (the list m))))
        (f (error "x")))))
  (checked-compile
   `(lambda (n)
      (declare (optimize (debug 2)))
      (labels ((f (l) (cadr l) (g (the list l)))
               (g (m) (cadr m) (f (the list m))))
        (let ((i 1))
          (declare (fixnum i))
          (when (zerop i)
            (f n)))))))

(with-test (:name (:mv-bind-to-let :exit))
  (checked-compile-and-assert
      ()
      `(lambda (x)
         (multiple-value-bind (a b)
             (block b
               (when (cdddr x)
                 (return-from b (every #'identity (cdr x))))
               (values 4 (cadr x) 1))
           (declare (ignore a))
           b))
    (('(7 8 9)) 8)
    (('(7 8 9 10)) nil))
  (checked-compile-and-assert
      ()
      `(lambda (x)
         (multiple-value-bind (a b c)
             (block b
               (when (cadr x)
                 (return-from b (every #'identity (cdr x))))
               (values 1 2 3 4))
           (declare (ignore a))
           (list b c)))
    (('(5 nil t)) '(2 3))
    (('(5 t t)) '(nil nil)))
  (checked-compile-and-assert
      (:optimize :safe)
      `(lambda (x)
         (nth-value 1
                    (block nil
                      (labels ((g (k)
                                 (if (zerop k)
                                     (return (the fixnum (car x)))
                                     (g (1- k)))))
                        (when (cadr x) (g 1))
                        (when (caddr x) (g 2)))
                      (values 1 2))))
    (('(5 t)) nil)
    (('(5 nil)) 2))
  (checked-compile
   `(lambda (f)
      (nth-value 1 (block b (funcall f (lambda () (return-from b 7))) (values)))))
  (checked-compile
   `(lambda (x d f)
      (multiple-value-call #'list
        (multiple-value-bind (p q)
            (multiple-value-bind (a b c)
                (block b
                  (unless x (return-from b (values 1 2)))
                  (block c (funcall f (lambda () (return-from b))) d))
              (declare (ignore a))
              (values c b))
          (declare (ignore p))
          q)
        (multiple-value-bind (a b)
            (block c (funcall f (lambda () (return-from c))) (values 1 2))
          (declare (ignore a))
          b)))))

(with-test (:name :optimistic-type-var-of-deleted-fun)
  (checked-compile
   `(lambda ()
      (labels ((f (p)
                 (labels ((g (q)
                            (some p p)
                            (opaque-identity (aref (the simple-vector q) q))
                            (setq q p)
                            (opaque-identity (g p))))
                   (g p))
                 (f p)))
        (f (error "x")))))
  (checked-compile
   `(lambda (x y)
      (labels ((f1 (p1 p2 p3)
                 (labels ((f2 (q1 q2 q3)
                            (some p3 p3)
                            (opaque-identity (aref (the simple-vector q2) q2))
                            (setq q2 (if (opaque-identity p1) p1 q1))
                            (opaque-identity (f2 q3 p2 p1))))
                   (f2 p1 p3 p2))
                 (f1 p1 p1 p1)))
        (f1 x y (error "x"))))))

(with-test (:name :constant-fold-arg-of-deleted-call)
  (checked-compile-and-assert
      ()
      `(lambda (x)
         (when (and (listp x) (numberp x))
           (labels ((f (p1 p2 p3 p4)
                      (declare (ignorable p1))
                      (if p4
                          (f p2 p4 1 x)
                          (f p4 p3 (list p3 p4) (if x p4 x)))))
             (f 1 2 3 4))))
    ((1) nil)
    ((nil) nil)))

(with-test (:name :assignment-last-call-from-another)
  (checked-compile-and-assert
      ()
      `(lambda (x n)
         (labels ((a (k) (f (cdr k)))
                  (g (k) (if k (a k) 1))
                  (f (k) (if (car k) (a k) (g k))))
           (if (and (listp x) (numberp x))
               (f n)
               (g n))))
    ((1 nil) 1)
    ((nil '(1 nil 2)) 1))
  (checked-compile
   `(lambda (n)
      (labels ((a (k) (g k))
               (g (k) (f k nil))
               (f (k l) (if l (g l) (a k))))
        (if (and (listp n) (numberp n))
            (f n nil)
            (a n)))))
  ;; Only a self call and a non-local exit
  (checked-compile
   `(lambda (n h)
      (when (and n (not n))
        (labels ((f (a)
                   (block b
                     (funcall h (lambda () (return-from b nil))))
                   (f (- a))))
          (f n))))))

(with-test (:name :assignment-with-one-call-becomes-let)
  (let ((fun (checked-compile
              `(lambda (x n)
                 (labels ((a (k) (f (cdr k) (lambda (l) (car l))))
                          (g (k) (if k (a k) 1))
                          (f (k h) (if (funcall h k) (a k) (g k))))
                   (if (and (listp x) (numberp x))
                       (f n #'cdr)
                       (g n)))))))
    (assert (= (funcall fun 1 '(1 nil 2)) 1))
    ;; H is inlined into F.
    (assert (= (sb-kernel:code-n-entries (sb-kernel:fun-code-header fun)) 1))))

(with-test (:name :assignment-calls-with-different-cleanups)
  (checked-compile-and-assert
   ()
   `(lambda ()
      (progv nil
          (handler-case
              (let (x n)
                (labels ((a (k)
                           (declare (ignore k)))
                         (g (k) (a k))
                         (f (k) (a k)))
                  (if x (f n) (g n))))
            (simple-condition nil))))
   (() nil)))

(with-test (:name :assignment-tail-calls-within-group)
  (checked-compile
   `(lambda (n)
      (labels ((f (a &optional b)
                 (declare (ignore a b))
                 (print n)
                 (f n)))
        (if nil (f n 1) (f n))))
   :allow-style-warnings t)
  (checked-compile-and-assert
   ()
   `(lambda (n)
      (labels ((f (a &optional b)
                 (declare (ignore a))
                 (if (opaque-identity b) (f n) 3)))
        (if (and n (not n))
            (f n 1)
            (f n))))
   ((nil) 3)
   ((1) 3)))

(with-test (:name :encode-internal-error-args-nil-relative)
  (let ((f (checked-compile `(lambda (x) (check-type x nil) x))))
    (handler-case (progn (funcall f 42) (error "No error"))
      (type-error (c)
        (assert (eql (type-error-datum c) 42))
        (assert (null (type-error-expected-type c)))
        (princ-to-string c))))
  (let ((f (checked-compile `(lambda (x) (check-type x integer "") x))))
    (handler-case (progn (funcall f 'a) (error "No error"))
      (type-error (c)
        (assert (eql (type-error-datum c) 'a))
        (assert (eq (type-error-expected-type c) 'integer))
        (princ-to-string c)))))

(with-test (:name (:local-calls-to-&rest :entry-point))
  (checked-compile-and-assert ()
      '(lambda (x y)
        (labels ((f1 (&rest a)
                   (if (eql (first a) 0)
                       (list* y a)
                       (f2 #'f1 (1- (first a)))))
                 (f2 (f &optional (n 3))
                   (if (plusp n)
                       (f2 f (1- n))
                       (list x y n))))
          (f1 x 5)))
    ((0 'a) '(a 0 5) :test #'equal)
    ((3 'a) '(3 a 0) :test #'equal)))

(with-test (:name (:local-calls-to-&rest :entry-point :dynamic-extent)
            :skipped-on :interpreter)
  (let ((f (checked-compile
            '(lambda (x y)
              (declare (fixnum x y))
              (labels ((f1 (&rest a)
                         (if (eql (first a) 0)
                             y
                             (f2 #'f1 (first a))))
                       (f2 (f &optional (n 3))
                         (declare (fixnum n))
                         (if (plusp n)
                             (f2 f (1- n))
                             (logxor x y n))))
                (declare (dynamic-extent #'f1))
                (f1 x 5))))))
    (assert (eql (funcall f 3 4) 7))
    (ctu:assert-no-consing (funcall f 3 4))))

(with-test (:name :supplied-p-changed-by-default-form)
  (checked-compile-and-assert ()
      '(lambda (&optional (x 0 p) (y (setq p 3)))
        (list x y p))
    (() '(0 3 3) :test #'equal)
    ((1) '(1 3 3) :test #'equal)
    ((1 2) '(1 2 t) :test #'equal))
  (checked-compile-and-assert ()
      '(lambda (&optional (x 0 p) (y 1) (z (funcall (lambda () (setq p 3)))))
        (list x y z p))
    ((5 6) '(5 6 3 3) :test #'equal)
    ((5 6 7) '(5 6 7 t) :test #'equal))
  (checked-compile-and-assert ()
      '(lambda (&optional (x 0 p) (y (setq p 3)))
        (declare (type (or symbol integer) p))
        (list x y (integerp p)))
    (() '(0 3 t) :test #'equal)
    ((1 2) '(1 2 nil) :test #'equal))
  (checked-compile-and-assert ()
      '(lambda (&optional (x 0 p) (y (setq p 3)))
        (declare (special p))
        (list x y p))
    (() '(0 3 3) :test #'equal)
    ((1 2) '(1 2 t) :test #'equal)))

(with-test (:name :optional-default-set-conflict)
  (assert-type
   (lambda (n)
     (apply (the (function (float &optional vector t))
                 (lambda (m &optional a
                                      (n (setf m 30)))
                   (values m a n)))
            n))
   (values (or float (integer 30 30)) (or null vector) t &optional)))

(with-test (:name :self-call-save-in-split-block)
  (dotimes (pad 24)
    (let ((f (checked-compile
              `(lambda (n x)
                 (declare (optimize (speed 0)))
                 (let (sink)
                   (declare (special sink))
                   (labels ((f (n a b c d e g)
                              (declare (type (mod 100) n))
                              (if (= n 0)
                                  0
                                  (let ((r (f (1- n) (list n) (car x) (cdr x)
                                              (list n) (list n) (list n))))
                                    (setq sink (lambda () (setq b 0)))
                                    ,@(loop for i below pad
                                            collect `(setq sink (+ n ,i)))
                                    (setq sink (list a b c d e g))
                                    (list r n a b c d e g)))))
                     (f n 1 2 3 4 5 6)))))))
      (assert (equal (funcall f 2 '(7 8))
                     '((0 1 (2) 7 (8) (2) (2) (2)) 2 1 2 3 4 5 6))))))
