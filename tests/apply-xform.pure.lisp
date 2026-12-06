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
