;;;; tests related to lists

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

(enable-test-parallelism)

;;; Since *another* BUTLAST problem was reported (anonymously!) on the
;;; SourceForge summary page magical bugs web interface 2001-09-01, it
;;; looks as though it's past time to start accumulating regression
;;; tests for these.
(with-test (:name (butlast nbutlast :structure-sharing))
  (dolist (testcase
            '((:args ((1 2 3 4 5))   :result (1 2 3 4))
              (:args ((1 2 3 4 5) 6) :result nil)
              (:args (nil)           :result nil)
              (:args ((1 2 3) 0)     :result (1 2 3))
              (:args ((1 2 3) 1)     :result (1 2))
              (:args ((1 2 3))       :result (1 2))
              (:args ((1 2 3) 2)     :result (1))
              (:args ((1 2 3) 3)     :result nil)
              (:args ((1 2 3) 4)     :result nil)
              (:args ((1 2 3 . 4) 0) :result (1 2 3 . 4))
              (:args ((1 2 3 . 4) 1) :result (1 2))
              (:args ((1 2 3 . 4))   :result (1 2))
              (:args ((1 2 3 . 4) 2) :result (1))
              (:args ((1 2 3 . 4) 3) :result nil)
              (:args ((1 2 3 . 4) 4) :result nil)))
    (destructuring-bind (&key args result) testcase
      (destructuring-bind (list &rest rest) args
        ;; Test with BUTLAST.
        (let ((actual-result (apply #'butlast args)))
          (when (and (consp list) (eq actual-result list))
            (error "not a copy in BUTLAST for ~S" args))
          (unless (equal actual-result result)
            (error "failed BUTLAST for ~S" args)))
        ;; Test with NBUTLAST.
        (let* ((copied-list (copy-list list))
               (actual-result (apply #'nbutlast copied-list rest)))
          (unless (equal actual-result result)
            (error "failed NBUTLAST for ~S" args)))))))

(with-test (:name (butlast type-error))
  (assert-error (apply #'butlast (list t)) type-error))

;;; reported by Paul Dietz on cmucl-imp: LDIFF does not check type of
;;; its first argument
(with-test (:name (ldiff type-error))
  (multiple-value-bind (fun failure-p warnings)
      (checked-compile '(lambda () (ldiff 1 2))
                       :allow-failure t :allow-warnings t)
    (assert failure-p)
    (assert (= 1 (length warnings)))
    (assert (typep (first warnings) 'sb-int:type-warning))
    (assert-error (funcall fun) type-error)))

;;; evaluation order in PUSH, PUSHNEW
(with-test (:name (push :evaluation-order.1))
  (let ((a (map 'vector #'list '(a b c)))
        (i 0))
    (pushnew (incf i) (aref a (incf i)))
    (assert (equalp a #((a) (b) (1 c))))))

(with-test (:name (push pushnew :evaluation-order.2))
  (symbol-macrolet ((s (aref a (incf i))))
    (let ((a (map 'vector #'list '(a b c)))
          (i 0))
      (push t s)
      (assert (equalp a #((a) (t b) (c))))
      (pushnew 1 s)
      (assert (equalp a #((a) (t b) (1 c))))
      (setq i 0)
      (assert (eql (pop s) 't))
      (assert (equalp a #((a) (b) (1 c)))))))

;;; Type checking in NCONC
(with-test (:name (nconc :improper-list))
 (let ((tests '((((1 . 2)) (1 . 2))
                (((1 . 2) (3 . 4)) (1 3 . 4))
                (((1 . 2) 3) (1 . 3))
                ((3) 3))))
   (loop for (args result) in tests
      do (assert (equal (apply 'nconc (copy-tree args)) result))
      do (let* ((exp `(nconc ,@ (mapcar (lambda (arg)
                                          `(copy-tree ',arg))
                                        args))))
           (checked-compile-and-assert ()
               `(lambda () ,exp)
             (() result))))))

(with-test (:name (nconc :improper-list type-error))
  (let ((tests '(((3 (1 . 2)) 3)
                 (((1 . 2) 3 (4 . 5)) 3))))
    (macrolet ((check-error (form failed-arg)
                 `(multiple-value-bind (.result. .error.)
                      (ignore-errors ,form)
                    (assert (null .result.))
                    (assert (typep .error. 'type-error))
                    (assert (eq (type-error-expected-type .error.) 'list))
                    (assert (equal (type-error-datum .error.) ,failed-arg)))))
      (loop for (args fail) in tests
         do (check-error (apply #'nconc (copy-tree args)) fail)
         do (let* ((exp `(nconc ,@(mapcar (lambda (arg)
                                            `(copy-tree ',arg))
                                          args)))
                   (fun (checked-compile `(lambda () ,exp))))
              (check-error (funcall fun) fail))))))

(with-test (:name (append nreverse nreverse nreconc copy-alist type-error))
  (dolist (test '((append 1 2)
                  (append (1 2) nil (3 . 4) nil)
                  (append nil (1 2) nil (3 . 4) nil)
                  (reverse (1 2 . 3))
                  (nreverse (1 2 . 3))
                  (nreconc (1 2 . 3) (4 5))
                  (copy-alist ((1 . 2) (3 . 4) . 5))))
    (assert-error (apply (first test) (copy-tree (rest test)))
                  type-error)))

;;; Bug reported by Paul Dietz: NSET-EXCLUSIVE-OR should not return
;;; extra elements, even when given "sets" contain duplications
(with-test (:name (nset-exclusive-or :duplicates))
  (assert (equal (remove-duplicates (sort (nset-exclusive-or (list 1 2 1 3)
                                                             (list 4 1 3 3))
                                          #'<))
                 '(2 4))))

;;; Bug reported by Adam Warner: valid list index designator is not
;;; necessarily a fixnum
(with-test (:name (nth bignum))
  (let ((s (read-from-string "(a . #1=(b c . #1#))")))
    (assert (eq (nth (* 1440 most-positive-fixnum) s) 'c))
    (setf (nth (* 1440 most-positive-fixnum) s) 14)
    (assert (eq (nth (* 1440 most-positive-fixnum) s) 14)))

  (let ((s (copy-list '(1 2 3))))
    (assert (eq s (last s (* 1440 most-positive-fixnum))))
    (assert (null (butlast s (* 1440 most-positive-fixnum))))
    (assert (null (nbutlast s (* 1440 most-positive-fixnum))))))

(assert (eq :atom (last (list* 1 2 3 :atom) (eval 0))))
(assert (eq :atom (last (list* 1 2 3 :atom) 0)))

;;; enforce lists in symbol-plist
(with-test (:name symbol-plist)
 (let ((s (gensym))
       (l (list 1 3 4)))
   (assert (not (symbol-plist s)))
   (assert (eq l (setf (symbol-plist s) l)))
   (assert-error (setf (symbol-plist s) (car l)) type-error)))

;;; member

(with-test (:name member)
  (macrolet ((test  (expected form)
               `(progn
                  (assert (equal ,expected (let ((numbers '(1 2)))
                                             (funcall fun ,@(cdr form)))))
                  (assert (equal ,expected (funcall (lambda ()
                                                      (declare (optimize speed))
                                                      (let ((numbers '(1 2)))
                                                        ,form)))))
                  (assert (equal ,expected (funcall (lambda ()
                                                      (declare (optimize space))
                                                      (let ((numbers '(1 2)))
                                                        ,form))))))))
    (let ((x-numbers '(1 2))
          (fun (car (list 'member))))
      (test x-numbers (member 1 numbers))
      (test x-numbers (member 1 numbers :key 'identity))
      (test x-numbers (member 1 numbers :key #'identity))
      (test (cdr x-numbers) (member 2 numbers))
      (test nil (member 1.0 numbers ))

      (test x-numbers (member 1.0 numbers :test #'=))
      (test x-numbers (member 1.0 numbers :test #'= :key nil))
      (test (cdr x-numbers) (member 2.0 numbers :test '=))
      (test nil (member 0 numbers :test '=))

      (test x-numbers (member 0 numbers :test-not #'>))
      (test (cdr x-numbers) (member 1 numbers :test-not 'eql))
      (test nil (member 0 numbers :test-not '<))

      (test x-numbers (member -1 numbers :key #'-))
      (test (cdr x-numbers) (member -2 numbers :key '-))
      (test nil (member -1.0 numbers :key #'-))

      (test x-numbers (member -1.0 numbers :key #'- :test '=))
      (test (cdr x-numbers) (member -2.0 numbers :key #'- :test '=))
      (test nil (member -1.0 numbers :key #'- :test 'eql)))))

(flet ((test (function needle haystack args expected)
         (checked-compile-and-assert ()
             `(lambda ()
                (let ((function (car (list ',function)))
                      (list ',haystack))
                  (funcall function ,needle list ,@args)))
           (() expected))
         (checked-compile-and-assert ()
             `(lambda ()
                (let ((list ',haystack))
                  (,function ,needle list ,@args)))
           (() expected))))

  (with-test (:name assoc :serial t)
    (let ((numbers '((1 a) (2 b)))
          (tricky '(nil (a . b) nil (nil . c) (c . d))))
      (test 'assoc 1    numbers '()                    '(1 a))
      (test 'assoc 2    numbers '()                    '(2 b))
      (test 'assoc 1    numbers '(:key 'identity)      '(1 a))
      (test 'assoc 2    numbers '(:key #'identity)     '(2 b))
      (test 'assoc 1.0  numbers '()                    nil)

      (test 'assoc 1.0  numbers '(:test #'=)           '(1 a))
      (test 'assoc 1.0  numbers '(:test #'= :key nil)  '(1 a))
      (test 'assoc 2.0  numbers '(:test '=)            '(2 b))
      (test 'assoc 0    numbers '(:test '=)            nil)

      (test 'assoc 0    numbers '(:test-not #'>)       '(1 a))
      (test 'assoc 1    numbers '(:test-not 'eql)      '(2 b))
      (test 'assoc 0    numbers '(:test-not '<)        nil)

      (test 'assoc -1   numbers '(:key #'-)            '(1 a))
      (test 'assoc -2   numbers '(:key '-)             '(2 b))
      (test 'assoc -1.0 numbers '(:key #'-)            nil)

      (test 'assoc -1.0 numbers '(:key #'- :test '=)   '(1 a))
      (test 'assoc -2.0 numbers '(:key #'- :test '=)   '(2 b))
      (test 'assoc -1.0 numbers '(:key #'- :test 'eql) nil)

      ;; Bug reported by Paul Dietz: ASSOC should ignore NIL elements
      ;; in a alist
      (test 'assoc nil tricky  '(:test #'eq)      '(nil . c))))

  (with-test (:name rassoc :serial t)
    (let ((numbers '((a . 1) (b . 2)))
          (tricky '(nil (b . a) nil (c . nil) (d . c))))
      (test 'rassoc 1    numbers '()                    '(a . 1))
      (test 'rassoc 2    numbers '()                    '(b . 2))
      (test 'rassoc 1    numbers '(:key 'identity)      '(a . 1))
      (test 'rassoc 2    numbers '(:key #'identity)     '(b . 2))
      (test 'rassoc 1.0  numbers '()                    nil)

      (test 'rassoc 1.0  numbers '(:test #'=)           '(a . 1))
      (test 'rassoc 1.0  numbers '(:test #'= :key nil)  '(a . 1))
      (test 'rassoc 2.0  numbers '(:test '=)            '(b . 2))
      (test 'rassoc 0    numbers '(:test '=)            nil)

      (test 'rassoc 0    numbers '(:test-not #'>)       '(a . 1))
      (test 'rassoc 1    numbers '(:test-not 'eql)      '(b . 2))
      (test 'rassoc 0    numbers '(:test-not '<)        nil)

      (test 'rassoc -1   numbers '(:key #'-)            '(a . 1))
      (test 'rassoc -2   numbers '(:key '-)             '(b . 2))
      (test 'rassoc -1.0 numbers '(:key #'-)            nil)

      (test 'rassoc -1.0 numbers '(:key #'- :test '=)   '(a . 1))
      (test 'rassoc -2.0 numbers '(:key #'- :test '=)   '(b . 2))
      (test 'rassoc -1.0 numbers '(:key #'- :test 'eql) nil)

      (test 'rassoc nil  tricky  '(:test #'eq)          '(c . nil)))))

(defun cdr-assoc-in-const-list (x)
  (cdr (assoc x '((:a . #\A) (:b . #\B) (:c . #\C) nil (nil . foo)
                  (:z . #\Z) (:y . #\Y) (:x . #\X) (:z . "dup")))))
(compile 'cdr-assoc-in-const-list)

(with-test (:name :cdr-assoc-hash-based)
  (dolist (input '(nil :a :b :c :x :y :z))
    (let ((result (cdr-assoc-in-const-list input))
          (expect (if (eq input nil) 'foo (char (string input) 0))))
      (assert (eq result expect))))
  (let ((constants (ctu:find-code-constants #'cdr-assoc-in-const-list)))
    ;; The ASSOC should have been compiled into a perfectly hashed
    ;; lookup into a key vector, and a parallel value vector.
    ;; There are no conses in the vectors. The order of items depends
    ;; on the symbol-hash, so we don't care what it is.
    (assert (= (length constants) 2))
    (dolist (vector constants)
      ;; Allow this to pass with either a minimal-perfect-hash
      ;; or a non-minimal perfect hash.
      (assert (or (typep vector '(simple-vector 7))
                  (typep vector '(simple-vector 8))))
      ;; The salient point is that the vector doesn't store cons cells
      ;; because we've unzipped the alist.
      (assert (every #'atom vector)))))

;;;; member-if & assoc-if & rassoc-if
(with-test (:name (member-if assoc-if rassoc-if) :slow t)
  (macrolet ((test (value form)
               `(let ((* ,value))
                  (assert (eval ,form))
                  (checked-compile-and-assert (:optimize :safe)
                      '(lambda () ,form)
                    (() t)))))
    (test 'evenp
          (equal '(2 3 4) (member-if * (list 1 2 3 4))))
    (test 'evenp
          (equal '(2 3 4) (locally (declare (optimize speed))
                            (member-if * '(1 2 3 4)))))
    (test 'evenp
          (equal '(3 4) (member-if * (list 1 2 3 4) :key (lambda (x) (if (= 3 x) 2 1)))))
    (test 'evenp
          (equal '(2 :two) (assoc-if * (list (list 1 :one) (list 3 :three) (list 2 :two) (list 4 :four)))))
    (test 'evenp
          (equal '(3 :three) (assoc-if * (list (list 1 :one) (list 3 :three) (list 2 :two) (list 4 :four))
                                       :key (lambda (x) (if (= 3 x) 2 1)))))
    (test 'evenp
          (equal '(:two . 2) (rassoc-if * (list '(:one . 1) '(:three . 3) '(:two . 2) '(:four . 4)))))
    (test (list 1 2 3 4)
          (equal '(2 3 4) (member-if 'evenp *)))
    (test (list (cons 1 'a) (cons 2 'b) (cons 3 'c))
          (equal (cons 2 'b) (assoc-if 'evenp *)))))

;;;; member-if-not & assoc-if-not
(with-test (:name (member-if-not assoc-if-not) :slow t)
  (macrolet ((test (value form)
               `(let ((* ,value))
                  (assert (eval ,form))
                  (checked-compile-and-assert ()
                      '(lambda () ,form)
                    (() t)))))
    (test 'oddp
          (equal '(2 3 4) (member-if-not * (list 1 2 3 4))))
    (test 'oddp
          (equal '(2 3 4) (locally (declare (optimize speed))
                            (member-if-not * '(1 2 3 4)))))
    (test 'oddp
          (equal '(3 4) (member-if-not * (list 1 2 3 4) :key (lambda (x) (if (= 3 x) 2 1)))))
    (test 'oddp
          (equal '(2 :two) (assoc-if-not * (list (list 1 :one) (list 3 :three) (list 2 :two) (list 4 :four)))))
    (test 'oddp
          (equal '(3 :three) (assoc-if-not * (list (list 1 :one) (list 3 :three) (list 2 :two) (list 4 :four))
                                           :key (lambda (x) (if (= 3 x) 2 1)))))
    (test (list 1 2 3 4)
          (equal '(2 3 4) (member-if-not 'oddp *)))
    (test (list (cons 1 'a) (cons 2 'b) (cons 3 'c))
          (equal (cons 2 'b) (assoc-if-not 'oddp *)))))

;;; bug reported by Dan Corkill: *PRINT-CASE* affected the compiler transforms
;;; for ASSOC & MEMBER
(with-test (:name (assoc member *print-case*))
  (let ((*print-case* :downcase))
    (checked-compile-and-assert ()
        `(lambda (i l) (assoc i l))
      ((:b '((:a . 1) (:b . 2))) '(:b . 2)))
    (checked-compile-and-assert ()
        `(lambda (i l) (member i l))
      ((3 '(1 2 3 4 5)) '(3 4 5)))))

;;; bad bounding index pair to SUBSEQ on a list
(with-test (:name (subseq sb-kernel:bounding-indices-bad-error))
  (multiple-value-bind (fun failure-p warnings)
      (checked-compile `(lambda ()
                          (let ((list (list 0 1 2 3 4 5)))
                            (subseq list 4 2)))
                       :allow-warnings t)
    (assert failure-p)
    (assert (= (length warnings) 1))
    (assert-error (funcall fun)  sb-kernel:bounding-indices-bad-error)))

;;; ADJOIN must apply key to item as well
(with-test (:name (adjoin :key))
  (checked-compile-and-assert ()
      `(lambda (x y)
         (adjoin x y :key #'car :test #'string=))
    (((list 'b) (list '(:b))) '((:b))))

  #+(or sb-eval sb-fasteval)
  (assert (equal '((:b))
                 (let ((sb-ext:*evaluator-mode* :interpret))
                   (eval '(adjoin (list 'b) (list '(:b))
                                  :key #'car :test #'string=))))))

;;; constant list argument to ADJOIN
(with-test (:name (adjoin :constant :list-argument))
  (flet ((test (form args expected)
           (let ((fun (checked-compile form)))
             (assert (equal expected (apply fun args))))))
    (test `(lambda (elt)
             (declare (optimize speed))
             (adjoin elt '(:x :y)))
          '(:x) '(:x :y))
    (test `(lambda (elt)
             (declare (optimize speed))
             (adjoin elt '(:y)))
          '(:x) '(:x :y))
    (test `(lambda () (adjoin 'a nil)) '() '(a))))

(with-test (:name union)
  (macrolet ((test (expected list-1 list-2 &rest args)
               `(progn
                  (assert (equal ,expected (funcall #'union ,list-1 ,list-2 ,@args)))
                  (assert (equal ,expected (funcall #'nunion
                                                    (copy-list ,list-1)
                                                    (copy-list ,list-2)
                                                    ,@args))))))
    (test nil nil nil)
    (test '(42) nil '(42))
    (test '(42) '(42) nil)
    (test '(42) '(42) '(42))
    (test '((42) (42)) '((42)) '((42)))
    (test '((42) (42)) '((42)) '((42)) :test-not #'equal)
    (test '((42)) '((42)) '((42)) :test #'equal)
    (test '((42)) '((42)) '((42)) :key #'car)
    (test '((42)) '((42)) '((42)) :key #'car :test-not #'<)))

;;; FIND on lists should not call key outside the specified
;;; subsequence.
(with-test (:name (find :start :end))
  (assert (not (find :a '(0 (:c) 1) :start 1 :end 2 :key #'car))))

(with-test (:name (adjoin :folding))
  (flet ((%f () (adjoin 'x '(a b))))
    (assert (not (eq (%f) (%f))))))

(with-test (:name (butlast :dotted))
  (assert (null (butlast '(1 2 . 3) 4)))
  (assert (null (nbutlast (list* 1 2 3) 4))))

(with-test (:name :tree-equal)
  (checked-compile-and-assert
      ()
      `(lambda (a)
         (tree-equal a '(a (b c) (3/4 (d))) :test #'eql))
    (('(a (b c) (3/4 (d)))) t)
    (('(a (b c) (3/4 (d) e))) nil)))

(with-test (:name :copy-list-derive-type)
  (assert-type
   (lambda (l)
     (declare (optimize space)
              (cons l))
     (copy-list l))
   cons)
  (assert-type
   (lambda (l)
     (declare (optimize space)
              (list l))
     (copy-list l))
   list)
  (assert-type
   (lambda (l)
     (declare (optimize speed (space 0))
              (cons l))
     (copy-list l))
   cons)
  (assert-type
   (lambda (l)
     (declare (optimize speed (space 0))
              (list l))
     (copy-list l))
   list))

(defun try-dx-acons (a b c expected)
  (sb-int:dx-let ((my-alist (acons a b c)))
    (equal expected my-alist)))
(compile 'try-dx-acons)
(with-test (:name :compiled-acons)
  (assert (try-dx-acons 1 2 3 '((1 . 2) . 3))))

(with-test (:name :sets-test-order)
  (flet ((test-fun (a b)
           (declare (integer a) (float b))
           (= a b)))
    (mapc (lambda (fun)
            (funcall (opaque-identity fun)
                     (list 1 2 3) (list 1.0 2.0 3.0 4.0)
                     :test #'test-fun)
            (funcall (opaque-identity fun)
                     (list 1 2 3 4) (list 1.0 2.0 3.0)
                     :test #'test-fun))
          '(union nunion intersection nintersection
            set-difference nset-difference
            set-exclusive-or nset-exclusive-or
            subsetp))))

(with-test (:name :set-exclusive-or-same-arg)
  (assert-type
   (lambda (x)
     (set-exclusive-or x x))
   null))

(with-test (:name :nsubst-key-once)
  (let (seen)
    (nsubst 4 5 (opaque-identity (list 1 2))
            :key (lambda (x) (assert (not (member x seen))) (push x seen) x)))
  (let (seen)
    (nsubst-if 4 (opaque-identity (constantly nil))
               (opaque-identity (list 1 2))
               :key (lambda (x) (assert (not (member x seen))) (push x seen) x)))
  (let (seen)
    (nsubst-if-not 4 (opaque-identity (constantly t))
                   (opaque-identity (list 1 2))
                   :key (lambda (x) (assert (not (member x seen))) (push x seen) x)))
  (let (seen)
    (nsublis '((4 . 5)) (opaque-identity (list 1 2))
             :key (lambda (x) (assert (not (member x seen))) (push x seen) x))))

(with-test (:name :nconc-lengths-and-dotted)
  ;; Exercise every length parity (1..7) for proper and dotted lists across
  ;; direct NCONC, safe NCONC-LISTS, and unsafe NCONC-LISTS/UNSAFE.
  (flet ((make-proper (len base)
           (loop for i below len collect (+ base i)))
         (make-dotted (len base tail)
           (let ((res tail))
             (loop for i downfrom (1- len) to 0 do (push (+ base i) res))
             res))
         (runners ()
           (list (checked-compile '(lambda (xs) (declare (notinline nconc)) (apply #'nconc xs)))
                 (checked-compile '(lambda (xs) (apply #'nconc xs)))
                 (checked-compile '(lambda (xs) (declare (optimize (safety 0))) (apply #'nconc xs))))))
    (dolist (run (runners))
      (loop for len from 1 to 7 do
        ;; Proper list followed by cons, nil(s), or final atom
        (assert (equal (funcall run (list (make-proper len 0) (list 99)))
                       (append (make-proper len 0) '(99))))
        (assert (equal (funcall run (list (make-proper len 0) nil nil (list 99)))
                       (append (make-proper len 0) '(99))))
        (assert (equal (funcall run (list (make-proper len 0) :end))
                       (make-dotted len 0 :end)))
        ;; Dotted list followed by cons, nil(s), or final atom
        (assert (equal (funcall run (list (make-dotted len 0 :dot) (list 99)))
                       (append (make-proper len 0) '(99))))
        (assert (equal (funcall run (list (make-dotted len 0 :dot) nil))
                       (make-proper len 0)))
        (assert (equal (funcall run (list (make-dotted len 0 :dot) nil nil))
                       (make-proper len 0)))
        (assert (equal (funcall run (list (make-dotted len 0 :dot) :end))
                       (make-dotted len 0 :end)))
        ;; Multiple lists of mixed lengths and dottedness
        (loop for len2 from 1 to 5 do
          (assert (equal (funcall run (list nil
                                            (make-dotted len 0 :d1)
                                            nil
                                            (make-dotted len2 100 :d2)
                                            nil
                                            (list 999)))
                         (append (make-proper len 0) (make-proper len2 100) '(999))))))))
  ;; Direct NCONC error cases (non-final atom must error before mutating)
  (let ((a (list 1 2 3)))
    (assert-error (nconc a (opaque-identity 42) (list 4)) type-error)
    (assert (equal a '(1 2 3))))
  (assert-error (nconc (opaque-identity 42) nil) type-error)
  (assert (eql (nconc nil nil (opaque-identity 42)) 42))
  ;; Self-splicing and circular final arg
  (let* ((x (list 1 2 3))
         (r (nconc x x)))
    (assert (eq r x))
    (assert (eq (cdddr r) r)))
  (let ((c (list 9)))
    (rplacd c c)
    (let ((r (nconc (list 1 2 3) nil c)))
      (assert (equal (subseq r 0 3) '(1 2 3)))
      (assert (eq (cdddr r) c)))))

(with-test (:name :list-length-comparison-transforms)
  (let ((lists (loop for len from 0 to 8
                     collect (loop for i below len collect i)))
        (length-vops (remove nil (list 'sb-vm::length/list
                                       (find-symbol "FAST-LENGTH/LIST" "SB-VM")))))
    (flet ((no-length-vop-p (lambda-expr)
             (not (intersection length-vops (ctu:ir2-vops lambda-expr)))))
      ;; Constant bounds (both argument orders, at both safety 0 and default safety 1)
      (dolist (safety '(0 1))
        (dolist (op '(< <= > >= = /= eql eq))
          (dolist (c (list (- (1+ most-positive-fixnum))
                           -1 0 1 2 3 4 6
                           (1+ most-positive-fixnum)))
            (let* ((f1-expr `(lambda (l)
                               (declare (optimize (speed 3) (safety ,safety))
                                        (type list l))
                               (,op (length l) ,c)))
                   (f2-expr `(lambda (l)
                               (declare (optimize (speed 3) (safety ,safety))
                                        (type list l))
                               (,op ,c (length l))))
                   (f1 (checked-compile f1-expr))
                   (f2 (checked-compile f2-expr)))
              (assert (no-length-vop-p f1-expr))
              (assert (no-length-vop-p f2-expr))
              (assert (null (ctu:ir1-named-calls f1-expr)))
              (assert (null (ctu:ir1-named-calls f2-expr)))
              (dolist (l lists)
                (let ((want1 (funcall op (length l) c))
                      (want2 (funcall op c (length l))))
                  (assert (eq (funcall f1 l) want1))
                  (assert (eq (funcall f2 l) want2))))))))

      ;; Policy-dependent open-code limits:
      ;; - default policy (speed 1 space 1 safety 1): inline up to 3 cdrs, keep length/list above
      ;; - (speed 3) or (safety 0): inline up to *default-nthcdr-open-code-limit* (6)
      ;; - (speed 3) (space 0): inline up to *extreme-nthcdr-open-code-limit* (20)
      ;; - never emit an out-of-line NTHCDR call.
      (let ((default-3 '(lambda (l)
                          (declare (optimize (speed 1) (space 1) (safety 1))
                                   (type list l))
                          (> (length l) 3)))
            (default-4 '(lambda (l)
                          (declare (optimize (speed 1) (space 1) (safety 1))
                                   (type list l))
                          (> (length l) 4)))
            (default-eq4 '(lambda (l)
                            (declare (optimize (speed 1) (space 1) (safety 1))
                                     (type list l))
                            (= (length l) 4)))
            (s0-6 '(lambda (l)
                     (declare (optimize (speed 1) (space 1) (safety 0))
                              (type list l))
                     (> (length l) 6)))
            (big-expr '(lambda (l)
                         (declare (optimize (speed 3) (safety 1))
                                  (type list l))
                         (> (length l) 10)))
            (extreme-expr '(lambda (l)
                             (declare (optimize (speed 3) (space 0) (safety 1))
                                      (type list l))
                             (> (length l) 10))))
        (assert (no-length-vop-p default-3))
        (assert (null (ctu:ir1-named-calls default-3)))
        (assert (not (no-length-vop-p default-4)))
        (assert (not (no-length-vop-p default-eq4)))
        (assert (no-length-vop-p s0-6))
        (assert (null (ctu:ir1-named-calls s0-6)))
        (assert (not (member 'nthcdr (ctu:ir1-named-calls big-expr))))
        (assert (not (no-length-vop-p big-expr)))
        (assert (no-length-vop-p extreme-expr))
        (assert (null (ctu:ir1-named-calls extreme-expr))))

      ;; Two-list comparisons + evaluation order
      (dolist (safety '(0 1))
        (dolist (op '(< <= > >= = /= eql eq))
          (let* ((fn-expr `(lambda (a b)
                             (declare (optimize (speed 3) (safety ,safety))
                                      (type list a b))
                             (,op (length a) (length b))))
                 (fn (checked-compile fn-expr)))
            (assert (no-length-vop-p fn-expr))
            (assert (null (ctu:ir1-named-calls fn-expr)))
            (dolist (l1 lists)
              (dolist (l2 lists)
                (assert (eq (funcall fn l1 l2)
                            (funcall op (length l1) (length l2)))))))))

      (let ((order nil)
            (fn (checked-compile
                 '(lambda (f g)
                    (declare (optimize (speed 3) (safety 1)))
                    (< (length (the list (funcall f)))
                       (length (the list (funcall g))))))))
        (assert (funcall fn
                         (lambda () (push 1 order) '(a))
                         (lambda () (push 2 order) '(a b))))
        (assert (equal order '(2 1))))

      ;; Short-circuit check: bounded comparisons at safety < 3 must not walk circular lists
      (let ((circ (list 1 2 3)))
        (setf (cdr (last circ)) circ)
        (dolist (safety '(0 1))
          (let ((gt2 (checked-compile `(lambda (l)
                                         (declare (optimize (speed 3) (safety ,safety))
                                                  (type list l))
                                         (> (length l) 2))))
                (lt2l (checked-compile `(lambda (a b)
                                          (declare (optimize (speed 3) (safety ,safety))
                                                   (type list a b))
                                          (< (length a) (length b))))))
            (assert (funcall gt2 circ))
            (assert (funcall lt2l '(a b) circ)))))

      ;; Multi-use (length l) must not be miscompiled
      (let ((multi (checked-compile '(lambda (l)
                                       (declare (optimize (speed 3) (safety 1))
                                                (type list l))
                                       (let ((len (length l)))
                                         (values (< len 3) len))))))
        (dolist (l lists)
          (multiple-value-bind (lt len) (funcall multi l)
            (assert (eq lt (< (length l) 3)))
            (assert (= len (length l))))))

      ;; Safety 1: improper lists dotted at/before the boundary must still signal TYPE-ERROR,
      ;; while dotted tails strictly past the boundary short-circuit without scanning.
      (let ((dot1 (cons 'a 'b))
            (dot2 (list* 'a 'b 'c))
            (dot3 (list* 'a 'b 'c 'd)))
        (dolist (pair (list (cons '(= (length l) 1) dot1)
                            (cons '(<= (length l) 1) dot1)
                            (cons '(> (length l) 1) dot1)
                            (cons '(< (length l) 2) dot1)
                            (cons '(> (length l) 2) dot1)
                            (cons '(> (length l) 2) dot2)
                            (cons '(= (length l) 2) dot2)
                            (cons '(= (length a) (length l)) dot1)
                            (cons '(<= (length a) (length l)) dot1)
                            (cons '(< (length a) (length l)) dot1)
                            (cons '(> (length a) (length l)) dot1)
                            (cons '(>= (length a) (length l)) dot1)))
          (let ((fn (checked-compile `(lambda (a l)
                                        (declare (optimize (speed 3) (safety 1))
                                                 (type list a l)
                                                 (ignorable a))
                                        ,(car pair)))))
            (assert-error (funcall fn '(a) (cdr pair)) type-error)))
        (dolist (spec (list (list '(> (length l) 2) dot3 t)
                            (list '(< (length l) 2) dot2 nil)
                            (list '(= (length l) 2) dot3 nil)
                            (list '(< (length a) (length l)) dot2 t)
                            (list '(<= (length a) (length l)) dot2 t)
                            (list '(> (length a) (length l)) dot2 nil)
                            (list '(= (length a) (length l)) dot2 nil)))
          (let ((fn (checked-compile `(lambda (a l)
                                        (declare (optimize (speed 3) (safety 1))
                                                 (type list a l)
                                                 (ignorable a))
                                        ,(first spec)))))
            (assert (eq (funcall fn '(a) (second spec)) (third spec)))))
        ;; Safety 3 must always check the entire list, even when dotted past the boundary.
        (dolist (pair (list (cons '(> (length l) 2) dot3)
                            (cons '(< (length l) 2) dot2)
                            (cons '(= (length l) 2) dot3)
                            (cons '(< (length a) (length l)) dot2)))
          (let ((fn (checked-compile `(lambda (a l)
                                        (declare (optimize (speed 3) (safety 3))
                                                 (type list a l)
                                                 (ignorable a))
                                        ,(car pair)))))
            (assert-error (funcall fn '(a) (cdr pair)) type-error)))))))

(defun length-transform-mutating-pred (x)
  (when (consp x) (setf (cdr x) nil))
  t)

(with-test (:name :length-transforms-immediately-used)
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (x y)
         (declare (list x y))
         (let ((l1 (length x))
               (l2 (length y)))
           (setf (cdr x) nil)
           (= l1 l2)))
    (((list 1 2) (list 1 2)) t)
    (((list 1 2) (list 1)) nil))
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (x f)
         (declare (list x) (function f))
         (= (length x) (the (eql 2) (funcall f x))))
    (((list 1 2) (lambda (l) (setf (cdr l) nil) 2)) t))
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (v f)
         (declare (type (or list vector) v) (function f))
         (= (length v) (the (eql 0) (funcall f v))))
    (((make-array 4 :fill-pointer 0) (lambda (a) (vector-push 1 a) 0)) t))
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (x)
         (declare (list x))
         (let ((n (length x)))
           (the (satisfies length-transform-mutating-pred) x)
           (= n 2)))
    (((list 1 2)) t))
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (x)
         (let* ((called nil)
                (r (remove-duplicates x :key (lambda (e) (setq called t) e)))
                (snap called))
           (values snap (length r))))
    (((list 1 2 1)) (values t 2)))
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (x)
         (let* ((log nil)
                (r (remove-duplicates x :key (lambda (e) (push e log) e)))
                (snap (copy-list log)))
           (values (not (null snap)) (length r))))
    (((list 1 2 1)) (values t 2)))
  (assert (equal (ctu:ir1-named-calls '(lambda (x k)
                                        (length (remove-duplicates x :key k))))
                 '(sb-impl::length-remove-duplicates)))
  (assert (equal (ctu:ir1-named-calls '(lambda (x) (length (delete-duplicates x))))
                 '(sb-impl::length-delete-duplicates)))
  (assert (equal (ctu:ir1-named-calls '(lambda (x) (copy-list (remove-if (lambda (e) (eql e 10)) x))))
                 '(sb-kernel:copy-remove-if)))
  (checked-compile-and-assert
   (:optimize :default)
   `(lambda (x)
      (declare (list x))
      (flet ((g (l) (setf (cdr l) nil) 2))
        (values (= (length x) (g x))
                (g (list 1 2)))))
   (((list 1 2)) (values t 2)))
  (checked-compile-and-assert
      (:optimize :default)
      `(lambda (v)
         (declare (type (or list vector) v))
         (flet ((g (a) (vector-push 1 a) 0))
           (values (= (length v) (g v))
                   (g (make-array 4 :fill-pointer 0)))))
    (((make-array 4 :fill-pointer 0)) (values t 0)))
  (let ((box (list nil)))
    (checked-compile-and-assert
        (:optimize :default)
        '(lambda (x box key)
          (let* ((r (remove-duplicates x :key key))
                 (snap (car box)))
            (values snap (length r))))
      (((list 1 2 1) box (lambda (e) (setf (car box) t) e))
       (values t 2))))
  (let ((f (checked-compile
            '(lambda (x z key)
              (let* ((r (remove-duplicates x :key key))
                     (y (the fixnum z)))
                (values y (length r)))))))
    (assert (eq (catch 'out
                  (funcall f (list 1 2 1) :not-a-fixnum
                           (lambda (e) (declare (ignore e)) (throw 'out :ok))))
                :ok)))
  (let ((f (checked-compile
            '(lambda (x z key)
              (let* ((r (remove-duplicates x :key key))
                     (y (car z)))
                (values y (length r)))))))
    (assert (eq (catch 'out
                  (funcall f (list 1 2 1) 42
                           (lambda (e) (declare (ignore e)) (throw 'out :ok))))
                :ok)))
  (let ((f (checked-compile
            '(lambda (x z key)
               (let* ((r (remove-duplicates x :key key))
                      (y (the fixnum z)))
                 (values y (length r))))))
        (called nil))
    (ignore-errors
      (funcall f (list 1 2 1) :not-a-fixnum (lambda (e) (setf called t) e)))
    (assert called)))
