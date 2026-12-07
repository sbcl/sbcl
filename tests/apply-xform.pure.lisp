;;;; tests for APPLY IR1 transforms

(with-test (:name :apply-append-basic)
  ;; Constant-stack helper is used for unknown-length lists, while known-length
  ;; (list ...) still folds to APPEND2 and NOTINLINE disables the transform.
  (assert (equal (ctu:ir1-named-calls '(lambda (xs) (apply #'append xs)))
                 '(sb-impl::append-lists)))
  (assert (equal (ctu:ir1-named-calls '(lambda (xs) (apply 'append xs)))
                 '(sb-impl::append-lists)))
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (xs) (let ((f #'append)) (apply f xs))))
                 '(sb-impl::append-lists)))
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (a b xs) (declare (optimize speed)) (apply #'append a b xs)))
                 '(sb-impl::append-lists)))
  (checked-compile '(lambda (a b xs) (declare (optimize speed)) (apply #'append a b xs))
                   :allow-notes nil)
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (xs) (declare (list xs)) (apply #'append (reverse xs))))
                 '(sb-impl::append-lists sb-impl::list-reverse)))
  (assert (equal (ctu:ir1-named-calls '(lambda (a b) (apply #'append (list a b))))
                 '(sb-impl::append2)))
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (a b) (let ((xs (list a b))) (apply #'append xs))))
                 '(sb-impl::append2)))
  (assert (not (member 'sb-impl::append-lists
                       (ctu:ir1-named-calls
                        '(lambda (xs) (declare (notinline append)) (apply #'append xs)))))))

(with-test (:name :apply-append-edge-cases)
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'append xs))
    ((nil) nil)
    (('(1)) 1)
    (('(nil nil)) nil)
    (('((1 . 2))) '(1 . 2) :test #'equal)
    (('((1 2) 3)) '(1 2 . 3) :test #'equal)
    (('((1 . 2) (3))) (condition 'type-error))
    ((42) (condition 'sb-kernel::values-list-argument-error))
    (('((1) . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  ;; CONTINUE restart on VALUES-LIST-ARGUMENT-ERROR ignores dotted tail
  (let ((f (checked-compile '(lambda (xs) (apply #'append xs)))))
    (assert (null (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                    (funcall f 42))))
    (assert (equal (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall f (list* '(1) '(2) :bad)))
                   '(1 2))))
  ;; Leading fixed args with improper tail
  (let ((f (checked-compile '(lambda (a xs) (apply #'append a xs)))))
    (assert (equal (funcall f '(1 2) '((3 4) 5)) '(1 2 3 4 . 5)))
    (assert-error (funcall f '(1) 42) sb-kernel::values-list-argument-error)
    (assert (equal (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall f '(1) 42))
                   '(1)))))

(with-test (:name :apply-append-tail-sharing)
  ;; Last element shares structure; earlier elements are copied.
  (let* ((f (checked-compile '(lambda (xs) (apply #'append xs))))
         (first (list 1 2))
         (tail (cons 3 4)))
    (assert (eq (funcall f (list nil tail)) tail))
    (let ((res (funcall f (list first tail))))
      (assert (equal res '(1 2 3 . 4)))
      (assert (not (eq res first)))
      (assert (eq (cddr res) tail))))
  (let* ((f (checked-compile '(lambda (a xs) (apply #'append a xs))))
         (tail (cons 1 2)))
    (assert (eq (funcall f tail nil) tail))))

(with-test (:name :apply-append-no-dx-contagion)
  ;; Leading fixed args wrapped in DX LIST* must not themselves become DX.
  (let* ((f (checked-compile '(lambda (x xs)
                                (declare (optimize (speed 3) (safety 0)))
                                (apply #'append (list 1 (cons 2 x)) xs))))
         (r (funcall f 3 nil)))
    (assert (equal r '(1 (2 . 3))))
    (assert (sb-ext:heap-allocated-p r))
    (assert (sb-ext:heap-allocated-p (cdr r)))
    (assert (sb-ext:heap-allocated-p (cadr r)))))

(with-test (:name :apply-append-single-result-only)
  ;; Multi-value / zero-value LISTS form: only primary value is used.
  (checked-compile-and-assert
      ()
      '(lambda (f) (apply #'append (funcall f)))
    (((lambda () (values '((1) (2)) :ignored))) '(1 2) :test #'equal)
    (((lambda () (values))) nil)))

(with-test (:name :apply-append-stress)
  ;; Would overflow control stack if all elements were pushed as arguments.
  (let* ((f (checked-compile '(lambda (xs) (apply #'append xs))))
         (n 200000)
         (res (funcall f (loop for i below n collect (list i)))))
    (assert (= (length res) n))
    (assert (= (first res) 0))))

(with-test (:name :apply-nconc-basic)
  ;; Constant-stack helper is used for unknown-length lists (unsafe variant
  ;; under (safety 0)), while known-length (list ...), NOTINLINE, and FLET
  ;; are preserved.
  (assert (equal (ctu:ir1-named-calls '(lambda (xs) (apply #'nconc xs)))
                 '(sb-impl::nconc-lists)))
  (assert (equal (ctu:ir1-named-calls '(lambda (xs) (apply 'nconc xs)))
                 '(sb-impl::nconc-lists)))
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (xs) (let ((f #'nconc)) (apply f xs))))
                 '(sb-impl::nconc-lists)))
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (a b xs) (declare (optimize speed)) (apply #'nconc a b xs)))
                 '(sb-impl::nconc-lists)))
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (xs) (declare (optimize (safety 0))) (apply #'nconc xs)))
                 '(sb-impl::nconc-lists/unsafe)))
  (checked-compile '(lambda (a b xs) (declare (optimize speed)) (apply #'nconc a b xs))
                   :allow-notes nil)
  (checked-compile '(lambda (a b xs) (declare (optimize speed (safety 0))) (apply #'nconc a b xs))
                   :allow-notes nil)
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (xs) (declare (list xs)) (apply #'nconc (reverse xs))))
                 '(sb-impl::nconc-lists sb-impl::list-reverse)))
  (assert (equal (ctu:ir1-named-calls '(lambda (a b) (apply #'nconc (list a b))))
                 '(nconc)))
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (a b) (let ((xs (list a b))) (apply #'nconc xs))))
                 '(nconc)))
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (a b)
                     (declare (optimize (safety 0)))
                     (let ((xs (list a b))) (apply #'nconc xs))))
                 '(nconc)))
  (assert (not (member 'sb-impl::nconc-lists
                       (ctu:ir1-named-calls
                        '(lambda (xs) (declare (notinline nconc)) (apply #'nconc xs))))))
  (assert (not (member 'sb-impl::nconc-lists
                       (ctu:ir1-named-calls
                        '(lambda (xs)
                           (declare (sb-ext:disable-package-locks nconc))
                           (flet ((nconc (&rest args) (length args)))
                             (apply #'nconc xs))))))))

(with-test (:name :apply-nconc-edge-cases)
  ;; Valid inputs run under both safe and safety 0 policies.
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'nconc xs))
    ((nil) nil)
    (('(1)) 1)
    (('(nil nil 1)) 1)
    (((list (cons 1 2))) '(1 . 2) :test #'equal)
    (((list (cons 1 2) nil)) '(1) :test #'equal)
    (((list (cons 1 2) nil nil)) '(1) :test #'equal)
    (((list (list 1) nil nil (list 2))) '(1 2) :test #'equal)
    (((list (list 1 2) 3)) '(1 2 . 3) :test #'equal))
  ;; Error cases require safe compilation (safety 0 uses nconc-lists/unsafe).
  (checked-compile-and-assert
      (:optimize :safe)
      '(lambda (xs) (apply #'nconc xs))
    (('(1 nil)) (condition 'type-error))
    (((list (list 1) 2 (list 3))) (condition 'type-error))
    ((42) (condition 'sb-kernel::values-list-argument-error))
    (((list* (list 1) (list 2) :bad)) (condition 'sb-kernel::values-list-argument-error)))
  ;; Improper outer list must signal before mutating earlier sublists, and
  ;; CONTINUE restart ignores the dotted tail.
  (let* ((f (checked-compile '(lambda (xs) (apply #'nconc xs))))
         (a (list 1))
         (b (list 2)))
    (assert-error (funcall f (list* a b :bad)) sb-kernel::values-list-argument-error)
    (assert (equal a '(1)))
    (assert (equal (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall f (list* a b :bad)))
                   '(1 2))))
  ;; Leading fixed args, including improper tail.
  (checked-compile-and-assert
      ()
      '(lambda (a xs) (apply #'nconc a xs))
    (((cons 1 2) nil) '(1 . 2) :test #'equal)
    (((list 1) (list (list 2))) '(1 2) :test #'equal)
    (((cons 1 2) (list nil)) '(1) :test #'equal))
  (checked-compile-and-assert
      ()
      '(lambda (a b xs) (apply #'nconc a b xs))
    (((cons 1 2) 3 nil) '(1 . 3) :test #'equal)
    (((list 1) (list 2) (list (list 3))) '(1 2 3) :test #'equal))
  (let ((f (checked-compile '(lambda (a xs) (apply #'nconc a xs)))))
    (assert-error (funcall f (list 1) 42) sb-kernel::values-list-argument-error)
    (assert (equal (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall f (list 1) 42))
                   '(1)))))

(with-test (:name :apply-nconc-aliasing)
  ;; Self-containing outer list must behave identically to APPLY (safe mode).
  (let* ((f (checked-compile '(lambda (xs) (apply #'nconc xs))))
         (ref (checked-compile '(lambda (xs) (declare (notinline nconc)) (apply #'nconc xs))))
         (x (list nil (list 2) (list 3)))
         (y (list nil (list 2) (list 3))))
    (setf (car x) x (car y) y)
    (let ((r (funcall f x))
          (r-ref (funcall ref y)))
      (assert (eq r x))
      (assert (eq (car r) x))
      (assert (equal (cdr r) (cdr r-ref)))
      (assert (equal (cdr r) '((2 3) (3) 2 3)))))
  ;; Aliased and circular-tail elements (both safe and safety 0).
  (dolist (policy '(((safety 1)) ((speed 3) (safety 0))))
    (let* ((f (checked-compile `(lambda (xs)
                                  (declare (optimize ,@policy))
                                  (apply #'nconc xs))))
           (x (list 1 2))
           (r (funcall f (list x x))))
      (assert (eq r x))
      (assert (eq (cddr r) r)))
    (let* ((f (checked-compile `(lambda (xs)
                                  (declare (optimize ,@policy))
                                  (apply #'nconc xs))))
           (c (list 3)))
      (rplacd c c)
      (let ((r (funcall f (list (list 1 2) c))))
        (assert (eql (first r) 1))
        (assert (eql (second r) 2))
        (assert (eq (cddr r) c))))))

(with-test (:name :apply-nconc-no-dx-contagion)
  ;; Leading fixed args wrapped in DX LIST* must not themselves become DX.
  (dolist (decls '(nil ((declare (optimize (speed 3) (safety 0))))))
    (let* ((f (checked-compile `(lambda (xs) ,@decls (apply #'nconc (list 1 2) xs))))
           (r (funcall f (list (list 3 4)))))
      (assert (equal r '(1 2 3 4)))
      (assert (sb-ext:heap-allocated-p r))
      (assert (sb-ext:heap-allocated-p (cdr r))))))

(with-test (:name :apply-nconc-single-result-only)
  ;; Multi-value / zero-value LISTS form: only primary value is used.
  (checked-compile-and-assert
      ()
      '(lambda (f) (apply #'nconc (funcall f)))
    (((lambda () (values (list (list 1) (list 2)) :ignored))) '(1 2) :test #'equal)
    (((lambda () (values))) nil)))

(with-test (:name :apply-nconc-stress)
  ;; Would overflow control stack if all elements were pushed as arguments.
  (dolist (decls '(nil ((declare (optimize (speed 3) (safety 0))))))
    (let* ((f (checked-compile `(lambda (xs) ,@decls (apply #'nconc xs))))
           (n 200000)
           (res (funcall f (loop for i below n collect (list i)))))
      (assert (= (length res) n))
      (assert (= (first res) 0)))))

(with-test (:name :apply-minmax-basic)
  (dolist (pair '((max . sb-kernel::max-list) (min . sb-kernel::min-list)))
    (destructuring-bind (op . helper) pair
      (assert (equal (ctu:ir1-named-calls `(lambda (xs) (apply #',op xs)))
                     (list helper)))
      (assert (equal (ctu:ir1-named-calls `(lambda (xs) (apply ',op xs)))
                     (list helper)))
      (assert (equal (ctu:ir1-named-calls
                      `(lambda (xs) (let ((f #',op)) (apply f xs))))
                     (list helper)))
      (assert (equal (ctu:ir1-named-calls
                      `(lambda (a b xs) (declare (optimize speed)) (apply #',op a b xs)))
                     (list helper)))
      (checked-compile `(lambda (a b xs) (declare (optimize speed)) (apply #',op a b xs))
                       :allow-notes nil)
      (assert (equal (ctu:ir1-named-calls
                      `(lambda (xs) (declare (list xs)) (apply #',op (reverse xs))))
                     (list helper 'sb-impl::list-reverse)))
      (assert (not (member helper
                           (ctu:ir1-named-calls `(lambda (a b) (apply #',op (list a b)))))))
      (assert (not (member helper
                           (ctu:ir1-named-calls
                            `(lambda (a b) (let ((xs (list a b))) (apply #',op xs)))))))
      (assert (not (member helper
                           (ctu:ir1-named-calls
                            `(lambda (xs) (declare (notinline ,op)) (apply #',op xs))))))
      (assert (not (member helper
                           (ctu:ir1-named-calls
                            `(lambda (xs)
                               (declare (sb-ext:disable-package-locks ,op))
                               (flet ((,op (&rest args) (length args)))
                                 (apply #',op xs))))))))))

(with-test (:name :apply-minmax-edge-cases)
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'max xs))
    ((nil) (condition 'program-error))
    (('(5)) 5)
    (('(-3 7 2 7/2)) 7)
    (('(1.0 1)) 1.0)
    (('(1 1.0)) 1)
    (('(#c(1 2))) (condition 'type-error))
    (('(1 #c(1 2))) (condition 'type-error))
    ((42) (condition 'sb-kernel::values-list-argument-error))
    (('(5 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(1 5 . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'min xs))
    ((nil) (condition 'program-error))
    (('(5)) 5)
    (('(3 -7 2 -7/2)) -7)
    (('(1.0 1)) 1.0)
    (('(1 1.0)) 1)
    (('(#c(1 2))) (condition 'type-error))
    (('(1 #c(1 2))) (condition 'type-error))
    ((42) (condition 'sb-kernel::values-list-argument-error))
    (('(5 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(5 1 . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  ;; CONTINUE restart on VALUES-LIST-ARGUMENT-ERROR
  (let ((fmax (checked-compile '(lambda (xs) (apply #'max xs))))
        (fmin (checked-compile '(lambda (xs) (apply #'min xs)))))
    (assert-error (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                    (funcall fmax 42))
                  program-error)
    (assert-error (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                    (funcall fmin 42))
                  program-error)
    (assert (eql 5 (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall fmax (list* 1 5 :bad)))))
    (assert (eql 1 (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall fmin (list* 5 1 :bad))))))
  ;; Leading fixed args, including improper tail
  (let ((fmax (checked-compile '(lambda (a b xs) (apply #'max a b xs))))
        (fmin (checked-compile '(lambda (a xs) (apply #'min a xs)))))
    (assert (eql 9 (funcall fmax 3 9 '(1 5))))
    (assert (eql 9 (funcall fmax 9 3 nil)))
    (assert (eql 2 (funcall fmin 10 '(4 2 8))))
    (assert (eql 10 (funcall fmin 10 nil)))
    (assert-error (funcall fmin 10 42) sb-kernel::values-list-argument-error)
    (assert (eql 10 (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                      (funcall fmin 10 42)))))
  ;; Multi-value / zero-value LISTS form: only primary value is used.
  (checked-compile-and-assert
      ()
      '(lambda (f) (apply #'max (funcall f)))
    (((lambda () (values '(3 9 4) :ignored))) 9)
    (((lambda () (values))) (condition 'program-error)))
  (checked-compile-and-assert
      ()
      '(lambda (f) (apply #'min (funcall f)))
    (((lambda () (values '(3 -2 4) :ignored))) -2)
    (((lambda () (values))) (condition 'program-error))))

(with-test (:name :apply-minmax-stress)
  (let* ((fmax (checked-compile '(lambda (xs) (apply #'max xs))))
         (fmin (checked-compile '(lambda (xs) (apply #'min xs))))
         (n 200000)
         (xs (loop for i below n collect i)))
    (assert (eql (funcall fmax xs) (1- n)))
    (assert (eql (funcall fmin xs) 0))))

(with-test (:name :apply-add-mul-basic)
  (dolist (pair '((+ . sb-kernel::+-list) (* . sb-kernel::*-list)))
    (destructuring-bind (op . helper) pair
      (assert (equal (ctu:ir1-named-calls `(lambda (xs) (apply #',op xs)))
                     (list helper)))
      (assert (equal (ctu:ir1-named-calls `(lambda (xs) (apply ',op xs)))
                     (list helper)))
      (assert (equal (ctu:ir1-named-calls
                      `(lambda (xs) (let ((f #',op)) (apply f xs))))
                     (list helper)))
      (assert (equal (ctu:ir1-named-calls
                      `(lambda (a b xs) (declare (optimize speed)) (apply #',op a b xs)))
                     (list helper)))
      (checked-compile `(lambda (a b xs) (declare (optimize speed)) (apply #',op a b xs))
                       :allow-notes nil)
      (assert (equal (ctu:ir1-named-calls
                      `(lambda (xs) (declare (list xs)) (apply #',op (reverse xs))))
                     (list helper 'sb-impl::list-reverse)))
      (assert (not (member helper
                           (ctu:ir1-named-calls `(lambda (a b) (apply #',op (list a b)))))))
      (assert (not (member helper
                           (ctu:ir1-named-calls
                            `(lambda (a b) (let ((xs (list a b))) (apply #',op xs)))))))
      (assert (not (member helper
                           (ctu:ir1-named-calls
                            `(lambda (xs) (declare (notinline ,op)) (apply #',op xs))))))
      (assert (not (member helper
                           (ctu:ir1-named-calls
                            `(lambda (xs)
                               (declare (sb-ext:disable-package-locks ,op))
                               (flet ((,op (&rest args) (length args)))
                                 (apply #',op xs))))))))))

(with-test (:name :apply-add-mul-edge-cases)
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'+ xs))
    ((nil) 0)
    (('(5)) 5)
    (('(1 2 3 4)) 10)
    (('(1/2 1.5 #c(2 3))) #c(4.0 3.0))
    (('(:bad)) (condition 'type-error))
    (('(1 :bad)) (condition 'type-error))
    ((42) (condition 'sb-kernel::values-list-argument-error))
    (('(5 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(2 3 . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'* xs))
    ((nil) 1)
    (('(5)) 5)
    (('(2 3 4)) 24)
    (('(1/2 4 #c(1 2))) #c(2 4))
    (('(:bad)) (condition 'type-error))
    (('(1 :bad)) (condition 'type-error))
    ((42) (condition 'sb-kernel::values-list-argument-error))
    (('(5 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(2 3 . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  ;; CONTINUE restart on VALUES-LIST-ARGUMENT-ERROR
  (let ((fadd (checked-compile '(lambda (xs) (apply #'+ xs))))
        (fmul (checked-compile '(lambda (xs) (apply #'* xs)))))
    (assert (eql 0 (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall fadd 42))))
    (assert (eql 1 (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall fmul 42))))
    (assert (eql 5 (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall fadd (list* 2 3 :bad)))))
    (assert (eql 6 (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall fmul (list* 2 3 :bad))))))
  ;; Leading fixed args, including improper tail
  (let ((fadd (checked-compile '(lambda (a b xs) (apply #'+ a b xs))))
        (fmul (checked-compile '(lambda (a xs) (apply #'* a xs)))))
    (assert (eql 15 (funcall fadd 1 2 '(3 4 5))))
    (assert (eql 3 (funcall fadd 1 2 nil)))
    (assert (eql 24 (funcall fmul 2 '(3 4))))
    (assert (eql 2 (funcall fmul 2 nil)))
    (assert-error (funcall fmul 7 42) sb-kernel::values-list-argument-error)
    (assert (eql 7 (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                     (funcall fmul 7 42)))))
  ;; Multi-value / zero-value LISTS form: only primary value is used.
  (checked-compile-and-assert
      ()
      '(lambda (f) (apply #'+ (funcall f)))
    (((lambda () (values '(2 3 4) :ignored))) 9)
    (((lambda () (values))) 0))
  (checked-compile-and-assert
      ()
      '(lambda (f) (apply #'* (funcall f)))
    (((lambda () (values '(2 3 4) :ignored))) 24)
    (((lambda () (values))) 1)))

(with-test (:name :apply-add-mul-stress)
  (let* ((fadd (checked-compile '(lambda (xs) (apply #'+ xs))))
         (fmul (checked-compile '(lambda (xs) (apply #'* xs))))
         (n 200000))
    (assert (eql (funcall fadd (loop for i below n collect i))
                 (/ (* n (1- n)) 2)))
    (assert (eql (funcall fmul
                          (cons 42
                                (locally (declare (optimize (sb-c::instrument-consing 0)))
                                  ; FIXME: unrecognized allocator
                                  (make-list (1- n) :initial-element 1))))
                 42))))

(with-test (:name :apply-cmp-basic)
  (dolist (pair '((= . sb-kernel::=-list)
                  (< . sb-kernel::<-list)
                  (> . sb-kernel::>-list)
                  (<= . sb-kernel::<=-list)
                  (>= . sb-kernel::>=-list)))
    (destructuring-bind (op . helper) pair
      (assert (equal (ctu:ir1-named-calls `(lambda (xs) (apply #',op xs)))
                     (list helper)))
      (assert (equal (ctu:ir1-named-calls `(lambda (xs) (apply ',op xs)))
                     (list helper)))
      (assert (equal (ctu:ir1-named-calls
                      `(lambda (xs) (let ((f #',op)) (apply f xs))))
                     (list helper)))
      (assert (equal (ctu:ir1-named-calls
                      `(lambda (a b xs) (declare (optimize speed)) (apply #',op a b xs)))
                     (list helper)))
      (checked-compile `(lambda (a b xs) (declare (optimize speed)) (apply #',op a b xs))
                       :allow-notes nil)
      (assert (equal (ctu:ir1-named-calls
                      `(lambda (xs) (declare (list xs)) (apply #',op (reverse xs))))
                     (list helper 'sb-impl::list-reverse)))
      (assert (not (member helper
                           (ctu:ir1-named-calls `(lambda (a b) (apply #',op (list a b)))))))
      (assert (not (member helper
                           (ctu:ir1-named-calls
                            `(lambda (a b) (let ((xs (list a b))) (apply #',op xs)))))))
      (assert (not (member helper
                           (ctu:ir1-named-calls
                            `(lambda (xs) (declare (notinline ,op)) (apply #',op xs))))))
      (assert (not (member helper
                           (ctu:ir1-named-calls
                            `(lambda (xs)
                               (declare (sb-ext:disable-package-locks ,op))
                               (flet ((,op (&rest args) (consp args)))
                                 (apply #',op xs))))))))))

(with-test (:name :apply-cmp-edge-cases)
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'= xs))
    ((nil) (condition 'program-error))
    (('(5)) t)
    (('(#c(1 2))) t)
    (('(1 1.0 2/2 #c(1 0))) t)
    (('(1 2 1)) nil)
    (('(1 2 #c(3 4))) nil)
    (('(:bad)) (condition 'type-error))
    (('(1 :bad)) (condition 'type-error))
    (('(1 2 :bad)) (condition 'type-error))
    (('(1 2 3 :bad)) (condition 'type-error))
    ((42) (condition 'sb-kernel::values-list-argument-error))
    (('(5 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(1 1 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(1 2 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(1 2 3 . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'< xs))
    ((nil) (condition 'program-error))
    (('(5)) t)
    (('(1 2 3/1 4.0)) t)
    (('(1 2 2)) nil)
    (('(3 2 1)) nil)
    (('(#c(1 2))) (condition 'type-error))
    (('(1 #c(1 2))) (condition 'type-error))
    (('(5 1 #c(1 2))) (condition 'type-error))
    (('(5 1 2 :bad)) (condition 'type-error))
    ((42) (condition 'sb-kernel::values-list-argument-error))
    (('(5 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(1 2 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(5 1 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(5 1 2 . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'> xs))
    ((nil) (condition 'program-error))
    (('(5)) t)
    (('(4.0 3 2/1 1)) t)
    (('(3 2 2)) nil)
    (('(1 2 3)) nil)
    (('(1 5 :bad)) (condition 'type-error))
    (('(1 5 . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'<= xs))
    ((nil) (condition 'program-error))
    (('(5)) t)
    (('(1 2 2.0 3)) t)
    (('(1 3 2)) nil)
    (('(3 1 :bad)) (condition 'type-error))
    (('(3 1 . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'>= xs))
    ((nil) (condition 'program-error))
    (('(5)) t)
    (('(3 2 2.0 1)) t)
    (('(3 1 2)) nil)
    (('(1 3 :bad)) (condition 'type-error))
    (('(1 3 . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  ;; CONTINUE restart on VALUES-LIST-ARGUMENT-ERROR
  (let ((feq (checked-compile '(lambda (xs) (apply #'= xs))))
        (flt (checked-compile '(lambda (xs) (apply #'< xs)))))
    (assert-error (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                    (funcall feq 42))
                  program-error)
    (assert-error (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                    (funcall flt 42))
                  program-error)
    (assert (eq t (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                    (funcall feq (list* 2 2.0 :bad)))))
    (assert (eq nil (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                      (funcall feq (list* 2 3 4 :bad)))))
    (assert (eq t (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                    (funcall flt (list* 1 2 3 :bad)))))
    (assert (eq nil (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                      (funcall flt (list* 5 1 :bad)))))
    (assert (eq nil (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                      (funcall flt (list* 5 1 2 :bad))))))
  ;; Leading fixed args, including improper tail
  (let ((flt (checked-compile '(lambda (a b xs) (apply #'< a b xs))))
        (feq (checked-compile '(lambda (a xs) (apply #'= a xs)))))
    (assert (eq t (funcall flt 1 2 '(3 4))))
    (assert (eq nil (funcall flt 2 1 '(3 4))))
    (assert (eq t (funcall flt 1 2 nil)))
    (assert (eq t (funcall feq 5 '(5 5.0))))
    (assert (eq t (funcall feq 5 nil)))
    (assert-error (funcall feq 5 42) sb-kernel::values-list-argument-error)
    (assert (eq t (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                    (funcall feq 5 42)))))
  ;; Multi-value / zero-value LISTS form: only primary value is used.
  (checked-compile-and-assert
      ()
      '(lambda (f) (apply #'< (funcall f)))
    (((lambda () (values '(1 2 3) :ignored))) t)
    (((lambda () (values '(3 2 1) :ignored))) nil)
    (((lambda () (values))) (condition 'program-error))))

(with-test (:name :apply-cmp-stress)
  (let* ((flt (checked-compile '(lambda (xs) (apply #'< xs))))
         (fge (checked-compile '(lambda (xs) (apply #'>= xs))))
         (feq (checked-compile '(lambda (xs) (apply #'= xs))))
         (n 200000)
         (inc (loop for i below n collect i))
         (ones (locally (declare (optimize (sb-c::instrument-consing 0)))
                 ; FIXME: unrecognized allocator
                 (make-list n :initial-element 1))))
    (assert (eq t (funcall flt inc)))
    (assert (eq nil (funcall flt (cons 5 inc))))
    (assert (eq t (funcall fge ones)))
    (assert (eq t (funcall feq ones)))
    (assert (eq nil (funcall feq (cons 2 ones))))))

(with-test (:name :apply-vector-basic)
  (assert (equal (ctu:ir1-named-calls '(lambda (xs) (apply #'vector xs)))
                 '(sb-vm::apply-vector)))
  (assert (equal (ctu:ir1-named-calls '(lambda (xs) (apply 'vector xs)))
                 '(sb-vm::apply-vector)))
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (xs) (let ((f #'vector)) (apply f xs))))
                 '(sb-vm::apply-vector)))
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (a b xs) (declare (optimize speed)) (apply #'vector a b xs)))
                 '(sb-vm::apply-vector)))
  (checked-compile '(lambda (a b xs) (declare (optimize speed)) (apply #'vector a b xs))
                   :allow-notes nil)
  (assert (equal (ctu:ir1-named-calls
                  '(lambda (xs) (declare (list xs)) (apply #'vector (reverse xs))))
                 '(sb-vm::apply-vector sb-impl::list-reverse)))
  (assert (null (ctu:ir1-named-calls '(lambda (a b) (apply #'vector (list a b))))))
  (assert (null (ctu:ir1-named-calls
                 '(lambda (a b) (let ((xs (list a b))) (apply #'vector xs))))))
  (assert (not (member 'sb-vm::apply-vector
                       (ctu:ir1-named-calls
                        '(lambda (xs) (declare (notinline vector)) (apply #'vector xs)))))))

(with-test (:name :apply-vector-edge-cases)
  (checked-compile-and-assert
      ()
      '(lambda (xs) (apply #'vector xs))
    ((nil) #() :test #'equalp)
    (('(1)) #(1) :test #'equalp)
    (('(1 :a "x" nil)) #(1 :a "x" nil) :test #'equalp)
    ((42) (condition 'sb-kernel::values-list-argument-error))
    (('(1 . :bad)) (condition 'sb-kernel::values-list-argument-error))
    (('(1 2 . :bad)) (condition 'sb-kernel::values-list-argument-error)))
  ;; Returns a fresh simple-vector even for NIL.
  (let* ((f (checked-compile '(lambda (xs) (apply #'vector xs))))
         (v1 (funcall f nil))
         (v2 (funcall f nil)))
    (assert (simple-vector-p v1))
    (assert (simple-vector-p v2))
    (assert (not (eq v1 v2)))
    (assert (simple-vector-p (funcall f '(1 2 3)))))
  ;; CONTINUE restart on VALUES-LIST-ARGUMENT-ERROR ignores dotted tail.
  (let ((f (checked-compile '(lambda (xs) (apply #'vector xs)))))
    (let ((v (handler-bind ((sb-kernel::values-list-argument-error #'continue))
               (funcall f 42))))
      (assert (simple-vector-p v))
      (assert (equalp v #())))
    (assert (equalp (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                      (funcall f (list* 1 2 :bad)))
                    #(1 2))))
  ;; Leading fixed args, including improper tail.
  (let ((f2 (checked-compile '(lambda (a b xs) (apply #'vector a b xs))))
        (f1 (checked-compile '(lambda (a xs) (apply #'vector a xs)))))
    (assert (equalp (funcall f2 1 2 '(3 4)) #(1 2 3 4)))
    (assert (equalp (funcall f2 1 2 nil) #(1 2)))
    (assert-error (funcall f1 1 42) sb-kernel::values-list-argument-error)
    (assert (equalp (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                      (funcall f1 1 42))
                    #(1)))
    (assert (equalp (handler-bind ((sb-kernel::values-list-argument-error #'continue))
                      (funcall f1 1 (list* 2 3 :bad)))
                    #(1 2 3))))
  ;; Leading fixed args wrapped in DX LIST* must not themselves become DX.
  (let* ((f (checked-compile '(lambda (x xs)
                                (declare (optimize (speed 3) (safety 0)))
                                (apply #'vector (cons 1 x) xs))))
         (r (funcall f 2 nil)))
    (assert (equalp r #((1 . 2))))
    (assert (sb-ext:heap-allocated-p r))
    (assert (sb-ext:heap-allocated-p (svref r 0))))
  ;; Multi-value / zero-value LISTS form: only primary value is used.
  (checked-compile-and-assert
      ()
      '(lambda (f) (apply #'vector (funcall f)))
    (((lambda () (values '(1 2 3) :ignored))) #(1 2 3) :test #'equalp)
    (((lambda () (values))) #() :test #'equalp)))

(with-test (:name :apply-vector-stress)
  (let* ((f (checked-compile '(lambda (xs) (apply #'vector xs))))
         (n 200000)
         (res (funcall f (loop for i below n collect i))))
    (assert (simple-vector-p res))
    (assert (= (length res) n))
    (assert (eql (svref res 0) 0))
    (assert (eql (svref res (1- n)) (1- n)))))
