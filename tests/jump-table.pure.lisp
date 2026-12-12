(unless (gethash 'sb-c:jump-table sb-c::*backend-template-names*)
  (invoke-restart 'run-tests::skip-file))

(with-test (:name :symbol-case-as-jump-table
                  :fails-on :sb-cover-for-internals) ; lp#2131957
  ;; Assert that a prototypical example of (CASE symbol ...)
  ;; was converted to a jump table.
  (let ((c (sb-kernel:fun-code-header #'sb-debug::parse-trace-options)))
    (assert (>= (sb-kernel:code-jump-table-words c) 14))))

(with-test (:name :type-derivation)
  (assert-type
   (lambda (x)
     (declare ((member a b c d) x)
              (optimize speed))
     (case x
       (a (print 1))
       (b (print 2))
       (c (print 4))
       (d (print 3))
       (e (print 5))))
   (integer 1 4))
  (assert-type
   (lambda (x)
     (declare ((member a b c d) x)
              (optimize speed))
     (case x
       (a 1)
       (b 2)
       (c 4)
       (d 3)
       (e 5)))
   (integer 1 4))
  (assert-type
   (lambda (x)
     (case x
       (a
        (error "x"))
       ((b k)
        (if (eq x 'a)
            11
            2))
       (c 3)
       (d 4)
       (e 5))
     (eq x 'a))
   null)
  (assert-type
   (lambda (a)
     (declare ((integer 1 5) a))
     (case a
       (1 1)
       ((2 4) (print 2))
       (3 2)
       (5 3)))
   (integer 1 3))
  (assert-type
   (lambda (a)
     (declare ((integer 1 5) a))
     (case a
       (1 1)
       ((2 4) 2)
       (3 2)
       (5 3)))
   (integer 1 3)))

(with-test (:name :type-derivation-constraints)
  (assert-type
   (lambda (x)
     (declare ((not (member b)) x)
              (optimize speed))
     (unless (eq x 'a)
       (case x
         (a (print 1))
         (b (print 2))
         (c (print 3))
         (d (print 4))
         (e (print 6))
         (g (print 5)))))
   (or null (integer 3 6)))
  (assert-type
   (lambda (x)
     (case x
       (a
        (if (eq x 'a)
            1
            10))
       ((b k)
        (if (eq x 'a)
            11
            2))
       (c 3)
       (d 4)
       (e 5)
       (t (if (eq x 'd)
              30
              6))))
   (integer 1 6)))

(defstruct a)
(defstruct (achild (:include a)))
(defstruct (agrandchild (:include achild)))
(defstruct (achild2 (:include a)))
(defstruct b)
(defstruct c)
(defstruct d)
(defstruct e)
(defstruct (echild (:include e)))
(defstruct f)

(declaim (freeze-type a b c d e f))
(macrolet ((guts ()
 `(typecase x
    (a 'is-a)
    (b 'is-b)
    (c 'is-c)
    ((or d e) (print 'is-d-or-e))
    (f 'is-f))))
  (defun typecase-jump-table (x) (guts))
  (defun typecase-no-jump-table (x)
    (declare (optimize compilation-speed))
    (guts)))

(with-test (:name :typecase-jump-table)
  (flet ((check (name n)
           (compile name)
           (let ((code (sb-kernel:fun-code-header (symbol-function name))))
             (assert (eql (sb-kernel:code-jump-table-words code) n)))))
    ;; 6 cases including NIL return, plus the size
    (check 'typecase-jump-table 7)
    (check 'typecase-no-jump-table 1)))

(with-test (:name :duplicates)
  (checked-compile-and-assert
      ()
      `(lambda (c)
         (position c "aaaaa"))
    ((#\a) 0)
    ((#\b) nil)))

(with-test (:name :array-subtype-dispatch-table
            :skipped-on (not (or :x86 :x86-64 :arm64))
            :fails-on :sb-cover-for-internals) ; lp#2131957
  (assert (> (sb-kernel:code-jump-table-words
              (sb-kernel:fun-code-header #'sb-kernel:vector-subseq))
             20)))

(with-test (:name :cleanups)
  (checked-compile-and-assert
   ()
   `(lambda (b c &optional f)
      (block b
        (case
            (let ((* b))
              (if (eql c 0)
                  (return-from b (funcall f 11))
                  b))
          (t (case c
               ((197 97 399) b)
               (t 0))))))
   ((33 0 (lambda (x) (+ x *))) 44)
   ((1 1) 0)
   ((2 197) 2)
   ((3 97) 3)
   ((4 399) 4)))

(with-test (:name :deletion-notes)
  (checked-compile
   `(lambda (key)
      (declare (optimize sb-c:jump-table))
      (when (or (eq key 'm)
                (eq key 'c)
                (eq key 'd)
                (eq key 'ab))
        key))
   :allow-notes nil))

(with-test (:name :quick-minperfect-hash)
  (checked-compile-and-assert
      ()
      `(lambda ()
         (declare (notinline boole))
         (case (boole boole-xor 0 0)
           ((-104) 0)
           ((-28 -41 -38 -99 -110 -81) 0)
           (t 1)))
    (() 1))
  #+sb-unicode
  (checked-compile
   `(lambda (p1)
      (declare (type character p1))
      (the
       (or
        (member #:g3953324 #:g3953325 #:|baaaabbbbabaababbb|
                #:|baaabbaabbbabbba|
                ,(make-symbol (map 'string #'code-char '(18689 30023 3247 59527 37241 35427))))
        standard-char)
       p1))))

(with-test (:name :should-use-jump-table)
  (assert (= (sb-kernel:code-jump-table-words
              (sb-kernel:fun-code-header
               (checked-compile `(lambda (x y)
                                   (declare (fixnum x))
                                   (let ((bits (logand x 7)))
                                     (case bits
                                       (0 (print 'foo))
                                       (1 (cons 'a y))
                                       (2 (cons y 'zook))
                                       (3 "hi")))))))
             5))
  (assert (= (sb-kernel:code-jump-table-words
              (sb-kernel:fun-code-header
               (checked-compile `(lambda (x y)
                                   (declare (fixnum x))
                                   (let ((bits (logand x 3)))
                                     (case bits
                                       (0 (print 'foo))
                                       (1 (cons 'a y))
                                       (2 (cons y 'zook))
                                       (3 "hi")))))))
             5)))

(with-test (:name :case-aref-no-word-sized-unboxed-table)
  ;; Word-sized (unsigned-byte N) / (signed-byte N) tables save no space over
  ;; simple-vector and would cons bignums (or add tagging shifts) on every lookup.
  (let ((half-word (floor sb-vm:n-word-bits 2)))
    (dolist (val (list sb-ext:most-positive-word
                       (1+ most-positive-fixnum)
                       (- (ash 1 (1- sb-vm:n-word-bits)))
                       (ash 1 half-word)
                       (- (1+ (ash 1 (1- half-word))))))
      (let ((f (checked-compile `(lambda (x)
                                   (case x
                                     (0 0) (1 1) (2 2) (3 3) (4 ,val))))))
        (assert (equal (mapcar f '(0 1 2 3 4 5)) (list 0 1 2 3 val nil)))
        ;; Must return the constant directly without consing a fresh bignum.
        (assert (eq (funcall f 4) (funcall f 4)))
        (assert (ctu:find-code-constants f :type '(simple-vector 5)))))
    ;; Sub-word integers still specialize.
    (let* ((max-sub-u (1- (ash 1 half-word)))
           (f (checked-compile `(lambda (x)
                                  (case x
                                    (0 0) (1 1) (2 2) (3 3) (4 ,max-sub-u))))))
      (assert (equal (mapcar f '(0 1 2 3 4 5)) (list 0 1 2 3 max-sub-u nil)))
      (assert (ctu:find-code-constants
               f :type `(simple-array (unsigned-byte ,half-word) (5)))))
    (let* ((min-sub-s (- (ash 1 (1- half-word))))
           (f (checked-compile `(lambda (x)
                                  (case x
                                    (0 0) (1 1) (2 2) (3 3) (4 ,min-sub-s))))))
      (assert (equal (mapcar f '(0 1 2 3 4 5)) (list 0 1 2 3 min-sub-s nil)))
      (assert (ctu:find-code-constants
               f :type `(simple-array (signed-byte ,half-word) (5)))))))
