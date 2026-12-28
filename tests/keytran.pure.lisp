(with-test (:name (:keytran :redefinition))
  (funcall (compile nil '(lambda () (defun foo (&key a) (1+ a)))))
  (funcall (compile nil '(lambda () (defun bar (x) (foo :a x :a (1+ x))))))
  (assert (eql (bar 3) 4))
  (funcall (compile nil '(lambda () (defun foo (a b c d) (list d c b a)))))
  (assert (equal (bar 3) '(4 :a 3 :a))))

#+sbcl ; #+interpreter
(invoke-restart 'run-tests::skip-file)

(sb-c:defknown foldable-placeholder * * (sb-c:foldable))

;; Can do these SETFs either before or after the DEFUN
(setf (sb-int:info :function :info '4keys) (sb-int:info :function :info 'foldable-placeholder))
(setf (sb-int:info :function :info '3keys) (sb-int:info :function :info 'foldable-placeholder))

(defun 4keys (&key (a 'a) (b 'b) (c 'c) (d 'd)) (vector a b c d))
(defun 3keys (&key (a 'a) (b 'b) (c 'c)) (vector a b c))

(assert (sb-int:info :function :specialized-xep '3keys))
(assert (sb-int:info :function :specialized-xep '4keys))

(defun testfold4 () (4keys :c "zook"))
(defun testfold3 () (3keys :c "blahblah"))
(with-test (:name :folding)
  (let ((c (ctu:find-code-constants #'testfold4)))
    (assert (equalp c '(#(A B "zook" D)))))
  (let ((c (ctu:find-code-constants #'testfold3)))
    (assert (equalp c '(#(A B "blahblah"))))))

(defconstant n-keywords (+ 30 #+slow 100))

(eval-when (:compile-toplevel :execute)
(defparameter *keyword-args*
  (loop for i from 1 to n-keywords collect (sb-int:symbolicate "K" i))))

(defun lottakeys (&key . #.(loop for k in *keyword-args*
                                 collect `(,k nil ,(sb-int:symbolicate k "-SUPPLIEDP"))))
  (append . #.(loop for k in *keyword-args* and i from 1
                    collect `(if ,(sb-int:symbolicate k "-SUPPLIEDP") (list ,i ,k)))))

(assert (sb-int:info :function :specialized-xep 'lottakeys))

(defun try-all-combinations-of-2-keywords ()
  (loop for i from 1 to n-keywords
        do
     (loop for j from 1 to n-keywords
           do
        (let* ((expr
                `(lambda (x y) (lottakeys ,(sb-int:keywordicate "K" i) x
                                          ,(sb-int:keywordicate "K" j) y)))
               (function (compile nil expr))
               (result (funcall function 'i 'j)))
          (cond ((< i j)
                 (assert (equal result (list i 'i j 'j))))
                ((< j i)
                 (assert (equal result (list j 'j i 'i))))
                (t
                 (assert (equal result (list i 'i)))))))))

;; This is slow but tolerable. About 12 seconds
(with-test (:name :try-all-combinations-of-2-keywords)
  (try-all-combinations-of-2-keywords))

(defun dirty-stack-with-bogus-pointers ()
  (declare (optimize (speed 3) (safety 0) (debug 0)))
  (let ((buf (make-array 128 :element-type 'sb-vm:word
                             :initial-element (logior #x5210 sb-vm:instance-pointer-lowtag))))
    (declare (dynamic-extent buf))
    ;; Mix invalid instance-pointer, list-pointer, and other-pointer lowtags
    (dotimes (i 128)
      (setf (aref buf i)
            (ecase (mod i 3)
              (0 (logior #x5210 sb-vm:instance-pointer-lowtag))
              (1 (logior #x7a00 sb-vm:list-pointer-lowtag))
              (2 (logior #x5200 sb-vm:other-pointer-lowtag)))))
    (aref buf 0)))
(declaim (notinline dirty-stack-with-bogus-pointers))

(with-test (:name :interpreted-keyword-xep :skipped-on (:not :sb-fasteval))
  (let ((sb-ext:*evaluator-mode* :interpret))
    (eval '(defun interp-1k (req &key (a 10)) (list req a)))
    (eval '(defun interp-2k (req &key (a 10) (b 20))
             (declare (fixnum req a b) (values fixnum))
             (the fixnum (+ req (* a 100) b))))
    (eval '(defun interp-3k (req &key (a 1) (b 2) (c 3)) (list req a b c)))
    (eval '(defun interp-5k (req &key (a 1) (b 2) (c 3) (d 4) (e 5))
             (list req a b c d e)))
    (eval `(defun interp-70k (req &key ,@(loop for i from 1 to 70
                                               collect (sb-int:symbolicate "K" i)))
             (list req k1 k63 k64 k70)))
    (eval '(defun (setf interp-setf-4k) (val req &key (a 1) (b 2) (c 3) (d 4))
             (list val req a b c d)))
    (eval '(defun interp-bt-5k (req &key (a 1) (b 2) (c 3) (d 4) (e 5))
             (let ((bt (with-output-to-string (s)
                         (sb-debug:print-backtrace :stream s :count 8))))
               (assert (not (search "error printing" bt)))
               (assert (not (search "while printing frame" bt)))
               (list req a b c d e)))))
  (assert (typep (fdefinition 'interp-2k) 'sb-kernel:interpreted-function))
  (assert (typep (fdefinition 'interp-5k) 'sb-kernel:interpreted-function))
  (assert (equal (sb-int:fname-has-specialized-xep-p 'interp-2k) '(&key 1 :a :b)))
  (assert (equal (sb-int:fname-has-specialized-xep-p 'interp-5k) '(&key 1 :a :b :c :d :e)))
  ;; Specialized fdefn is not materialized until referenced
  (assert (null (sb-int:find-fdefn '(sb-int:specialized-xep interp-2k &key 1 :a :b))))
  (assert (null (fboundp '(sb-int:specialized-xep interp-2k &key 1 :a :b))))
  ;; Derived ftype from interpreted stem propagates onto specialized-xep
  (assert (equal (sb-kernel:type-specifier
                  (sb-int:global-ftype '(sb-int:specialized-xep interp-2k &key 1 :a :b)))
                 '(function (fixnum t t) (values fixnum &optional))))
  ;; Specialized fdefn stays uncreated until a compiled caller references it
  (assert-error (fdefinition '(sb-int:specialized-xep interp-2k &key 1 :a :b))
                undefined-function)
  ;; In-memory compiled caller materializes REKEYWORDIFYING-CLOSURE via FIND-OR-CREATE-FDEFN
  ;; covering 1, 2, 3, 5 (single-word mask), 70 (multi-word + sign bit), (SETF ...),
  ;; and backtrace safety through REKEYWORDIFYING-CLOSURE on a dirty stack.
  (let ((caller (compile nil '(lambda (x)
                                (dirty-stack-with-bogus-pointers)
                                (list (interp-1k x)
                                      (interp-2k x :b 7)
                                      (interp-3k x :c 30)
                                      (interp-5k x :d 40 :a 10)
                                      (interp-70k x :k1 1 :k63 63 :k64 64 :k70 70)
                                      (setf (interp-setf-4k x :c 30) :v)
                                      (interp-bt-5k x :e 50))))))
    (assert (compiled-function-p
             (fdefinition '(sb-int:specialized-xep interp-5k &key 1 :a :b :c :d :e))))
    (assert (equal (funcall caller 3)
                   '((3 10)
                     1010
                     (3 1 2 30)
                     (3 10 2 3 40 5)
                     (3 1 63 64 70)
                     (:v 3 1 2 30 4)
                     (3 1 2 3 4 50))))
    ;; Redefining in :interpret mode updates behavior seen by already-compiled callers
    (let ((sb-ext:*evaluator-mode* :interpret))
      (eval '(defun interp-2k (req &key (a 50) (b 60))
               (+ req (* a 100) b))))
    (assert (eql (second (funcall caller 3)) 5010)))
  ;; Redefining a compiled function in :interpret mode with the same &key signature
  ;; replaces the old compiled specialized XEP with a stub while keeping specialization
  (eval '(defun comp-then-interp (req &key (a 1) (b 2))
           (+ req (* a 10) b)))
  (let ((caller2 (compile nil '(lambda (x) (comp-then-interp x :b 9)))))
    (assert (eql (funcall caller2 5) 24))
    (let ((sb-ext:*evaluator-mode* :interpret))
      (eval '(defun comp-then-interp (req &key (a 100) (b 200))
               (+ req (* a 10) b))))
    (assert (typep (fdefinition 'comp-then-interp) 'sb-kernel:interpreted-function))
    (assert (equal (sb-int:fname-has-specialized-xep-p 'comp-then-interp) '(&key 1 :a :b)))
    (assert (eql (funcall caller2 5) 1014)))
  ;; DXABLE-ARGS (extra-info) is recorded in :interpret mode
  (let ((sb-ext:*evaluator-mode* :interpret))
    (eval '(defun interp-dx (req &key f)
             (declare (dynamic-extent f))
             (funcall f req))))
  (assert (equal (sb-c::fun-name-dx-args 'interp-dx) '(:f))))

(with-test (:name :fold-interpreted-keyword-xep :skipped-on (:not :sb-fasteval))
  ;; Constant-folding a FOLDABLE function defined in :INTERPRET mode whose
  ;; specialized-XEP fdefn has never been created yet must not fail with
  ;; UNDEFINED-FUNCTION in CAREFUL-CALL.
  (setf (sb-int:info :function :info 'interp-fold3)
        (sb-int:info :function :info 'foldable-placeholder)
        (sb-int:info :function :info 'interp-fold4)
        (sb-int:info :function :info 'foldable-placeholder))
  (let ((sb-ext:*evaluator-mode* :interpret))
    (eval '(defun interp-fold3 (&key (a 'a) (b 'b) (c 'c)) (vector a b c)))
    (eval '(defun interp-fold4 (&key (a 'a) (b 'b) (c 'c) (d 'd)) (vector a b c d))))
  (assert (typep (fdefinition 'interp-fold3) 'sb-kernel:interpreted-function))
  (assert (typep (fdefinition 'interp-fold4) 'sb-kernel:interpreted-function))
  (assert (null (fboundp '(sb-int:specialized-xep interp-fold3 &key 0 :a :b :c))))
  (assert (null (fboundp '(sb-int:specialized-xep interp-fold4 &key 0 :a :b :c :d))))
  (let ((f3 (checked-compile '(lambda () (interp-fold3 :c "blah"))))
        (f4 (checked-compile '(lambda () (interp-fold4 :c "zook")))))
    (assert (equalp (ctu:find-code-constants f3) '(#(a b "blah"))))
    (assert (equalp (ctu:find-code-constants f4) '(#(a b "zook" d))))
    (assert (equalp (funcall f3) #(a b "blah")))
    (assert (equalp (funcall f4) #(a b "zook" d)))
    ;; Constant-folding should not need to install permanent specialized-XEP fdefns.
    (assert (null (sb-int:find-fdefn '(sb-int:specialized-xep interp-fold3 &key 0 :a :b :c))))
    (assert (null (sb-int:find-fdefn '(sb-int:specialized-xep interp-fold4 &key 0 :a :b :c :d))))))

;;; Prior to the fix for the bug exposed by this test case, SB-INT:UNENCAPSULATE
;;; would attempt to FSET the definition of a function whose global name was allegedly
;;;  (LAMBDA (&REST SB-IMPL::ARGS) :IN SB-IMPL::REKEYWORDIFYING-CLOSURE)
;;; as seen by this backtrace when invoking UNTRACE:
;;;  0: (SB-KERNEL:FIND-OR-CREATE-FDEFN (LAMBDA (&REST SB-IMPL::ARGS) :IN SB-IMPL::REKEYWORDIFYING-CLOSURE))
;;;  1: (SB-INT:FSET (LAMBDA (&REST SB-IMPL::ARGS) :IN SB-IMPL::REKEYWORDIFYING-CLOSURE)
;;;                  #<FUNCTION (LAMBDA (&REST SB-IMPL::ARGS) :IN SB-IMPL::REKEYWORDIFYING-CLOSURE) {D8D61F2D}>)
;;;  2: (SB-DEBUG::UNTRACE-1 INTERP-TRACE-2K)
;;; which led to the error
;;;   "Invalid function name: (LAMBDA (&REST SB-IMPL::ARGS) :IN SB-IMPL::REKEYWORDIFYING-CLOSURE)"
;;;
;;; So the easy fix was to give a correct name to rekeywordifying closures.
;;;
(with-test (:name :trace-interpreted-keyword-xep
            :skipped-on (:not (:or :sb-eval :sb-fasteval)))
  (let ((sb-ext:*evaluator-mode* :interpret))
    (eval '(defun interp-trace-2k (x &key (a 1) (b 2)) (list x a b))))
  (let* ((xep-name '(sb-int:specialized-xep interp-trace-2k &key 1 :a :b))
         (caller (compile nil '(lambda (x) (interp-trace-2k x :a 10))))
         (xep-fun (fdefinition xep-name)))
    (assert (equal (sb-kernel:%fun-name xep-fun) xep-name))
    (assert (equal (funcall caller 5) '(5 10 2)))
    (let ((*trace-output* (make-string-output-stream)))
      (trace interp-trace-2k)
      (assert (equal (funcall caller 6) '(6 10 2)))
      (assert (search "INTERP-TRACE-2K" (get-output-stream-string *trace-output*)))
      (untrace interp-trace-2k)
      (assert (eq (fdefinition xep-name) xep-fun))
      (assert (equal (funcall caller 7) '(7 10 2)))
      (assert (equal (get-output-stream-string *trace-output*) "")))))

(defun bt-8k-d2 (req &key (k1 1) (k2 2) (k3 3) (k4 4) (k5 5) (k6 6) (k7 7) (k8 8))
  (declare (optimize (debug 2)))
  (list req k1 k2 k3 k4 k5 k6 k7 k8))

(defun bt-8k-d0 (req &key (k1 1) (k2 2) (k3 3) (k4 4) (k5 5) (k6 6) (k7 7) (k8 8))
  (declare (optimize (debug 0)))
  (list req k1 k2 k3 k4 k5 k6 k7 k8))

(defun bt-70k-d2 (&key . #.(loop for i from 1 to 70 collect (sb-int:symbolicate "K" i)))
  (declare (optimize (debug 2)))
  (remove nil (list . #.(loop for i from 1 to 70 collect (sb-int:symbolicate "K" i)))))

;;; Only an interrupt or a breakpoint can stop in the XEP itself, where the
;;; unsupplied keywords must not be read.
(defun check-keyword-xep-frame (frame)
  (let ((vars (sb-di::debug-fun-debug-vars (sb-di:frame-debug-fun frame)))
        (npoisoned 0))
    (loop for var across vars
          do (when (sb-di::poisoned-keyword-xep-var-p var frame)
               (incf npoisoned)
               (assert (sb-debug::unprintable-object-p (sb-di:debug-var-value var frame)))
               (assert (handler-case (progn (setf (sb-di:debug-var-value var frame) 0) nil)
                         (sb-di:invalid-value () t)))))
    (let ((bt (with-output-to-string (s)
                (sb-debug:print-backtrace :stream s :count 8 :from frame))))
      (assert (search "SPECIALIZED-XEP" bt))
      (assert (not (search "error printing" bt)))
      (assert (not (search "while printing frame" bt))))
    npoisoned))

(with-test (:name :keyword-xep-backtrace-safety)
  (macrolet ((test (npoisoned (name . args) &rest values)
               `(let* ((xep (fdefinition `(sb-int:specialized-xep
                                           ,',name ,@(sb-int:fname-has-specialized-xep-p ',name))))
                       (found nil)
                       (breakpoint (sb-di:make-breakpoint
                                    (lambda (frame breakpoint)
                                      (declare (ignore breakpoint))
                                      (setq found (check-keyword-xep-frame frame)))
                                    (sb-di:fun-debug-fun xep)
                                    :kind :fun-start)))
                  (sb-di:activate-breakpoint breakpoint)
                  (unwind-protect
                       (assert (equal (funcall (compile nil '(lambda ()
                                                              (dirty-stack-with-bogus-pointers)
                                                              (,name ,@args))))
                                      '(,@values)))
                    (sb-di:delete-breakpoint breakpoint))
                  (assert (eql found ,npoisoned)))))
    (test 6 (bt-8k-d2 99 :k2 200 :k7 700) 99 1 200 3 4 5 6 700 8)
    (test 8 (bt-8k-d2 99) 99 1 2 3 4 5 6 7 8)
    ;; Without a lambda list none of them can be read.
    (test 8 (bt-8k-d0 99 :k3 300) 99 1 2 300 4 5 6 7 8)
    ;; Multi-word unsupplied mask (including sign bits K30/K61/K63 and word boundaries K31/K62/K64)
    (test 62 (bt-70k-d2 :k1 1 :k30 30 :k31 31 :k61 61 :k62 62 :k63 63 :k64 64 :k70 70)
          1 30 31 61 62 63 64 70))
  ;; Undefined stem after FMAKUNBOUND trampolines cleanly and backtraces safely
  (eval '(defun bt-undef-5k (req &key a b c d e) (list req a b c d e)))
  (let ((caller (compile nil '(lambda (x)
                                (dirty-stack-with-bogus-pointers)
                                (bt-undef-5k x :e 5)))))
    (fmakunbound 'bt-undef-5k)
    (let ((bt nil) (undef-name nil))
      (handler-case
          (handler-bind ((undefined-function
                           (lambda (c)
                             (setq undef-name (cell-error-name c))
                             (setq bt (with-output-to-string (s)
                                        (sb-debug:print-backtrace :stream s :count 8))))))
            (funcall caller 123))
        (undefined-function () nil))
      (assert (eq undef-name 'bt-undef-5k))
      (assert (stringp bt))
      (assert (not (search "while printing frame" bt))))))

(with-test (:name :keyword-xep-fmakunbound-and-setf-stub)
  ;; Direct FMAKUNBOUND of a SPECIALIZED-XEP name is disallowed.
  (let ((xep-name '(sb-int:specialized-xep 4keys &key 0 :a :b :c :d)))
    (assert-error (fmakunbound xep-name))
    (assert (fboundp xep-name)))
  ;; (SETF ...) keyword-specialized XEP works through both normal call and
  ;; rekeywordifying stub (after encapsulation / redefinition).
  (eval '(defun (setf kw-setf-test) (val x &key (a 1) (b 2) (c 3) (d 4))
           (list val x a b c d)))
  (assert (equal (sb-int:fname-has-specialized-xep-p '(setf kw-setf-test))
                 '(&key 2 :a :b :c :d)))
  (let ((caller (compile nil '(lambda (v x)
                                (dirty-stack-with-bogus-pointers)
                                (setf (kw-setf-test x :b 20 :d 40) v)))))
    (assert (equal (funcall caller :v 9) '(:v 9 1 20 3 40)))
    ;; Redefining with different signature replaces XEP with compiled stub.
    (eval '(defun (setf kw-setf-test) (val x &rest rest)
             (list* :redefined val x rest)))
    (assert (equal (funcall caller :v 9) '(:redefined :v 9 :b 20 :d 40))))
  ;; REKEYWORDIFYING-CLOSURE on a never-defined stem signals UNDEFINED-FUNCTION for the stem
  ;; and backtraces cleanly on a dirty stack.
  (let* ((fdefn (sb-impl::find-or-create-fdefn
                 '(sb-int:specialized-xep never-defined-kw-fn &key 1 :a :b :c :d :e)))
         (fn (sb-kernel:fdefn-fun fdefn)))
    (assert (compiled-function-p fn))
    (let ((bt nil) (undef-name nil))
      (handler-case
          (handler-bind ((undefined-function
                           (lambda (c)
                             (setq undef-name (cell-error-name c))
                             (setq bt (with-output-to-string (s)
                                        (sb-debug:print-backtrace :stream s :count 8))))))
            (dirty-stack-with-bogus-pointers)
            (funcall fn 77 #b10111 0 0 0 44 0))
        (undefined-function () nil))
      (assert (eq undef-name 'never-defined-kw-fn))
      (assert (stringp bt))
      (assert (not (search "error printing" bt)))
      (assert (not (search "while printing frame" bt))))))

(defun step-kw-nodebug (x &key a b c d)
  (list x a b c d))

(defun step-kw-debug (x &key a b c d)
  (declare (optimize debug))
  (list (+ x 1) a b c d))

(defun step-kw-caller (u)
  (declare (optimize debug))
  (list (step-kw-nodebug u :b 2 :d 4)
        (step-kw-debug u :a 1 :c 3)))

(with-test (:name :keyword-xep-step-inhibited)
  (assert (sb-int:fname-has-specialized-xep-p 'step-kw-nodebug))
  (assert (null (sb-int:fname-has-specialized-xep-p 'step-kw-debug)))
  (let* ((events nil)
         (*stepper-hook*
          (lambda (c)
            (typecase c
              (step-form-condition
               (push (list (step-condition-form c) (step-condition-args c)) events)
               (invoke-restart 'step-into))))))
    (assert (equal (step (step-kw-caller 10))
                   '((10 nil 2 nil 4) (11 1 nil 3 nil))))
    (assert (equal (nreverse events)
                   '(("(STEP-KW-CALLER 10)" (10))
                     ("(STEP-KW-NODEBUG U :B 2 :D 4)" (10 :B 2 :D 4))
                     ("(STEP-KW-DEBUG U :A 1 :C 3)" (10 :A 1 :C 3))
                     ("(+ X 1)" :UNKNOWN))))))

(defun wrap-4keys (x &key (a 'a) (b 'b) (c 'c) (d 'd))
  (vector x a b c d))

(with-test (:name :keyword-xep-untransformed-wrapper)
  ;; Calls which can't use the XEP (APPLY with opaque arg list).
  (assert (sb-int:fname-has-specialized-xep-p 'wrap-4keys))
  (assert (equalp (apply #'wrap-4keys 0 (opaque-identity '(:c 30 :a 10 :c 99)))
                  #(0 10 B 30 D)))
  (assert (equalp (apply #'wrap-4keys 0 (opaque-identity '(:b 20 :bogus 1 :allow-other-keys t)))
                  #(0 A 20 C D)))
  (assert (equalp (apply #'wrap-4keys 0 (opaque-identity '()))
                  #(0 A B C D)))
  (assert-error (apply #'wrap-4keys 0 (opaque-identity '(:a 1 :b))) program-error)
  (assert-error (apply #'wrap-4keys 0 (opaque-identity '(:a 1 :unknown 2))) program-error))

(defun wrap-12keys-s0 (&key k0 k1 k2 k3 k4 k5 k6 k7 k8 k9 k10 k11)
  (declare (optimize (safety 0)))
  (list k0 k1 k2 k3 k4 k5 k6 k7 k8 k9 k10 k11))

(locally (declare (optimize (safety 0)))
  (defun wrap-4keys-outer-s0 (&key a b c d)
    (list a b c d))
  (defun wrap-12keys-outer-s0-inner-s3 (&key k0 k1 k2 k3 k4 k5 k6 k7 k8 k9 k10 k11)
    (declare (optimize (safety 3)))
    (list k0 k1 k2 k3 k4 k5 k6 k7 k8 k9 k10 k11)))

(with-test (:name :keyword-xep-safety-0-allow-other-keys)
  ;; (safety 0) inside DEFUN or enclosing LOCALLY implies &allow-other-keys,
  ;; matching CONVERT-MORE-ENTRY; an inner (safety 3) overrides enclosing (safety 0).
  (assert (equal (apply #'wrap-12keys-s0 (opaque-identity '(:k3 30 :bogus 99 :k11 110)))
                 '(nil nil nil 30 nil nil nil nil nil nil nil 110)))
  (assert (equal (apply #'wrap-4keys-outer-s0 (opaque-identity '(:b 2 :bogus 99)))
                 '(nil 2 nil nil)))
  (assert-error (apply #'wrap-12keys-outer-s0-inner-s3 (opaque-identity '(:k0 1 :bogus 2)))
                program-error)
  ;; Odd keyword args still signal even under (safety 0).
  (assert-error (apply #'wrap-12keys-s0 (opaque-identity '(:k0))) program-error))

(with-test (:name :keyword-xep-free-special-decl)
  ;; ANSI DEFUN.7: a free SPECIAL declaration applies to the body, not &KEY/&AUX initforms.
  (assert (equal (multiple-value-list
                  (funcall (compile nil '(lambda ()
                    (let ((x 1))
                      (declare (special x))
                      (let ((x 2))
                        (defun free-spec-1k (&key (y x))
                          (declare (special x))
                          (values y x))
                        (free-spec-1k)))))))
                 '(2 1)))
  (assert (sb-int:fname-has-specialized-xep-p 'free-spec-1k))
  ;; BINDING* path (with supplied-p on first and last keyword) and &AUX
  (assert (equal (multiple-value-list
                  (funcall (compile nil '(lambda ()
                    (let ((x 1))
                      (declare (special x))
                      (let ((x 2))
                        (defun free-spec-supp (&key (y x yp) (z x zp) &aux (a x))
                          (declare (special x))
                          (values y yp z zp a x))
                        (free-spec-supp)))))))
                 '(2 nil 2 nil 2 1)))
  ;; Masked (>= 4 keywords) via both specialized XEP and untransformed APPLY
  (assert (equal (multiple-value-list
                  (funcall (compile nil '(lambda ()
                    (let ((x 1))
                      (declare (special x))
                      (let ((x 2))
                        (defun free-spec-4k (&key (a x) (b 20) (c 30) (d x))
                          (declare (special x))
                          (values a b c d x))
                        (values (multiple-value-list (free-spec-4k))
                                (multiple-value-list (apply #'free-spec-4k (opaque-identity nil))))))))))
                 '((2 20 30 2 1) (2 20 30 2 1))))
  ;; Mixed bound SPECIAL on required parameter R and free SPECIAL on X
  (assert (equal (multiple-value-list
                  (funcall (compile nil '(lambda ()
                    (let ((x 1))
                      (declare (special x))
                      (let ((x 2))
                        (defun free-spec-mixed (r &key (y (list (symbol-value 'r) x)))
                          (declare (special r x))
                          (values r y x))
                        (free-spec-mixed 99)))))))
                 '(99 (99 2) 1))))

(with-test (:name :binding*-&aux)
  (eval `(defun binding*-aux (&key (a 1 p) &aux m)
           (values a p m))))

(with-test (:name :keyword-absent-is-an-unbound-marker)
  (assert (funcall (compile nil '(lambda ()
                                  (sb-int:unbound-marker-p sb-c:+keyword-absent+))))))

(defun kw-drop (&key a) a)
(declaim (ftype (function (t) (eql :a)) kw-drop-ret-a))
(defun kw-drop-ret-a (x) (declare (ignore x)) :a)
(defvar *kw-drop* nil)

(with-test (:name :keyword-xep-dropped-arguments)
  (setq *kw-drop* nil)
  (checked-compile-and-assert ()
      '(lambda (x y)
        (kw-drop :a 1 :a (multiple-value-prog1 (opaque-identity x)
                           (setq *kw-drop* y))))
    ((2 3) 1))
  (assert (eql *kw-drop* 3))
  (checked-compile-and-assert ()
      '(lambda (x y)
        (kw-drop (multiple-value-prog1 (kw-drop-ret-a x)
                   (setq *kw-drop* y))
                 1))
    ((2 4) 1))
  (assert (eql *kw-drop* 4))
  (checked-compile-and-assert ()
      '(lambda (x y) (kw-drop :a 1 :a (eq x y)))
    ((2 3) 1))
  (checked-compile-and-assert ()
      '(lambda (x)
        (kw-drop :a 1 :a (truly-the fixnum (let ((*kw-drop* 1)) (opaque-identity x)))))
    ((2) 1))
  (checked-compile-and-assert ()
      '(lambda (x)
        (kw-drop (truly-the (eql :a) (let ((*kw-drop* 1)) (opaque-identity x))) 1))
    ((:a) 1)))

(declaim (notinline interp-kw-notinline))

(with-test (:name :interpreted-keyword-xep-like-compiled
            :skipped-on (:not (:or :sb-eval :sb-fasteval)))
  (loop for (name form specialization)
          in '((interp-kw-plain
                (defun interp-kw-plain (x &key a) (list x a))
                (&key 1 :a))
               (interp-kw-debug
                (defun interp-kw-debug (&key a)
                  (declare (optimize (debug 3)))
                  a)
                nil)
               (interp-kw-debug-env
                (locally (declare (optimize (debug 3)))
                  (defun interp-kw-debug-env (&key a) a))
                nil)
               ;; The compiler ignores a malformed quality.
               (interp-kw-bad-debug
                (defun interp-kw-bad-debug (&key a)
                  (declare (optimize (debug 3 4)))
                  a)
                (&key 0 :a))
               (interp-kw-notinline
                (defun interp-kw-notinline (&key a) a)
                nil)
               (interp-kw-lambda-list
                (defun interp-kw-lambda-list (&rest args)
                  (declare (sb-c::lambda-list (x &key a)))
                  args)
                nil))
        do (dolist (mode '(:interpret :compile))
             (let ((*evaluator-mode* mode))
               (handler-bind ((warning #'muffle-warning))
                 (eval form)))
             (assert (eq (typep (fdefinition name) 'sb-kernel:interpreted-function)
                         (eq mode :interpret)))
             (assert (equal (sb-int:fname-has-specialized-xep-p name)
                            specialization)))))

(sb-c:defknown known-kw-rec (t &key (:a t)) t ())

(with-test (:name :keyword-xep-recursion-in-known-function)
  (dotimes (i 2)
    (multiple-value-bind (fun failure-p warnings)
        (checked-compile '(lambda ()
                           (defun known-kw-rec (x &key a)
                             (known-kw-rec x :a a)))
                         :allow-warnings t)
      (declare (ignore failure-p))
      (assert (= (length warnings) 1))
      (assert (search "recursion in known function"
                      (princ-to-string (first warnings))))
      (funcall fun))))

(defun kw-dx-callee (x &key f)
  (declare (dynamic-extent f))
  (funcall f x))

(with-test (:name :keyword-xep-dynamic-extent-argument
            :skipped-on :interpreter)
  (let ((caller (checked-compile '(lambda (x)
                                   (declare (optimize (safety 0)))
                                   (kw-dx-callee 1 :f (lambda (y) (+ x y)))))))
    (assert (= (funcall caller 2) 3))
    (ctu:assert-no-consing (funcall caller 2))))

(defun kw-made-up-source (&key a)
  (list a))

(with-test (:name :keyword-xep-source-form)
  ;; The keyword XEP has no source of its own.
  (assert (null (function-lambda-expression
                 (fdefinition '(sb-int:specialized-xep kw-made-up-source &key 0 :a)))))
  (with-scratch-file (lisp "lisp")
    (with-scratch-file (fasl "fasl")
      (with-open-file (s lisp :direction :output :if-exists :supersede)
        (prin1 '(defun kw-debug-3 (&key a)
                 (declare (optimize debug speed))
                 (values a))
               s))
      (assert (compile-file lisp :output-file fasl)))))

(with-test (:name :keyword-xep-disassemble)
  (assert (not (search "SPECIALIZED-XEP"
                       (with-output-to-string (s)
                         (disassemble 'kw-made-up-source :stream s))))))
