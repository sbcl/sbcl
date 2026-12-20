(defun make-kw-parser-form (keys &key masked allow-other-keys safety return-rest)
  (let* ((nkeys (length keys))
         (key-vec (coerce keys 'simple-vector))
         (vars (loop for i below nkeys collect (make-symbol (format nil "V~D" i))))
         (nmasks (ceiling nkeys sb-vm:n-fixnum-bits))
         (masks (when masked
                  (loop for i below nmasks collect (make-symbol (format nil "M~D" i)))))
         (rest-var (make-symbol "REST"))
         (collect-forms
           (loop for k in keys
                 for v in vars
                 for i from 0
                 collect
                 (if masks
                     (multiple-value-bind (q r) (floor i sb-vm:n-fixnum-bits)
                       `(unless (logbitp ,r ,(nth q masks))
                          (cons ',k ,v)))
                     `(unless (sb-int:unbound-marker-p ,v)
                        (cons ',k ,v))))))
    `(lambda (&rest ,rest-var)
       ,@(when safety `((declare (optimize (safety ,safety)))))
       (sb-c:with-parsed-keywords (,masks ,vars ,key-vec ,rest-var ,allow-other-keys)
         (let ((parsed (delete nil (list ,@collect-forms))))
           ,(if return-rest
                `(values parsed ,rest-var)
                'parsed))))))

(defun build-kw-parser (mode keys &rest opts)
  (let ((form (apply #'make-kw-parser-form keys opts)))
    (ecase mode
      (:compile (compile nil form))
      #+(or sb-eval sb-fasteval)
      (:interpret (let ((sb-ext:*evaluator-mode* :interpret))
                    (eval form))))))

(defparameter *parser-modes*
  '(:compile #+(or sb-eval sb-fasteval) :interpret))

(defun check-basic-kw-parsing (mode keys &key masked)
  (let* ((k0 (first keys))
         (k1 (second keys))
         (klast (car (last keys)))
         (fn (build-kw-parser mode keys :masked masked))
         (aok-fn (build-kw-parser mode keys :masked masked :allow-other-keys t)))
    (assert (equal (funcall fn) nil))
    (assert (equal (funcall fn k0 nil) `((,k0 . nil))))
    (assert (equal (funcall fn klast 9 k0 1) `((,k0 . 1) (,klast . 9))))
    ;; Duplicate keywords: leftmost wins.
    (assert (equal (funcall fn k1 :first k0 :only k1 :second)
                   `((,k0 . :only) (,k1 . :first))))
    ;; Unknown keywords and :allow-other-keys (leftmost wins).
    (assert-error (funcall fn :bogus 1) program-error)
    (assert-error (funcall fn :allow-other-keys nil :allow-other-keys t :bogus 1)
                  program-error)
    (assert (equal (funcall fn :allow-other-keys t :bogus 1 k0 7)
                   `((,k0 . 7))))
    (assert (equal (funcall fn :allow-other-keys :yes :bogus 1 k1 2)
                   `((,k1 . 2))))
    (assert (equal (funcall fn :bogus 1 :allow-other-keys t k0 3)
                   `((,k0 . 3))))
    (assert (equal (funcall aok-fn :bogus 1 k0 4 :allow-other-keys nil)
                   `((,k0 . 4))))
    ;; Continuable unknown keyword error.
    (assert (equal (handler-bind ((program-error
                                    (lambda (c)
                                      (let ((r (find-restart 'continue c)))
                                        (when r (invoke-restart r))))))
                     (funcall fn k0 11 :bogus 22))
                   `((,k0 . 11))))
    ;; Odd number of arguments always fails.
    (assert-error (funcall fn k0) program-error)
    (assert-error (funcall fn k0 1 k1) program-error)
    (assert-error (funcall aok-fn :bogus) program-error)))

(with-test (:name (:with-parsed-keywords :unbound-marker))
  (dolist (mode *parser-modes*)
    (check-basic-kw-parsing mode '(:a :b :c) :masked nil)))

(with-test (:name (:with-parsed-keywords :case-masked))
  (dolist (mode *parser-modes*)
    (check-basic-kw-parsing mode '(:a :b :c :d) :masked t)))

(with-test (:name (:with-parsed-keywords :branchless-single-mask))
  (let ((keys (loop for i below 10 collect (intern (format nil "K~D" i) "KEYWORD"))))
    (dolist (mode *parser-modes*)
      (check-basic-kw-parsing mode keys :masked t))
    ;; Supplying all 10 keys.
    (let ((fn (build-kw-parser :compile keys :masked t))
          (args (loop for k in keys for i from 0 nconc (list k i)))
          (expected (loop for k in keys for i from 0 collect (cons k i))))
      (assert (equal (apply fn args) expected)))))

(with-test (:name (:with-parsed-keywords :multi-word-mask))
  (let* ((w sb-vm:n-fixnum-bits)
         (n (+ (* 2 w) 4))
         (keys (loop for i below n collect (intern (format nil "MK~D" i) "KEYWORD")))
         ;; Hit word 0 low/high/sign bit, word 1 low/sign bit, and word 2 bits.
         (indices (list 0 1 (- w 2) (1- w) w (1+ w) (1- (* 2 w)) (* 2 w) (1- n))))
    (dolist (mode *parser-modes*)
      (let ((fn (build-kw-parser mode keys :masked t)))
        (assert (equal (funcall fn) nil))
        (dolist (idx indices)
          (let ((k (nth idx keys)))
            (assert (equal (funcall fn k idx) `((,k . ,idx))))))
        (let ((args (loop for idx in (reverse indices)
                          nconc (list (nth idx keys) (* idx 10))))
              (expected (loop for idx in indices
                              collect (cons (nth idx keys) (* idx 10)))))
          (assert (equal (apply fn args) expected)))
        ;; Duplicate on sign bit and cross-word key: leftmost wins.
        (let ((ksign (nth (1- w) keys))
              (knext (nth w keys)))
          (assert (equal (funcall fn ksign :win1 knext :win2 ksign :lose1 knext :lose2)
                         `((,ksign . :win1) (,knext . :win2)))))))))

(with-test (:name (:with-parsed-keywords :safety-zero-allows-unknown))
  (dolist (count '(3 4 10))
    (let* ((keys (loop for i below count collect (intern (format nil "S~D" i) "KEYWORD")))
           (fn (build-kw-parser :compile keys :masked (>= count 4) :safety 0)))
      (assert (equal (funcall fn :unknown 1 (first keys) 42)
                     `((,(first keys) . 42)))))))

(with-test (:name (:with-parsed-keywords :escaping-rest-fallback))
  (dolist (count '(4 10))
    (let* ((keys (loop for i below count collect (intern (format nil "E~D" i) "KEYWORD")))
           (fn (build-kw-parser :compile keys :masked t :return-rest t)))
      (multiple-value-bind (parsed rest)
          (funcall fn (second keys) 2 (first keys) 1 (second keys) 99)
        (assert (equal parsed `((,(first keys) . 1) (,(second keys) . 2))))
        (assert (equal rest `(,(second keys) 2 ,(first keys) 1 ,(second keys) 99)))))))

(with-test (:name (:with-parsed-keywords :no-listify-rest-arg))
  ;; Sanity check that an escaping &REST actually emits %LISTIFY-REST-ARGS.
  (assert (member 'sb-c:%listify-rest-args (ctu:ir2-vops '(lambda (&rest r) r))))
  (dolist (count '(4 10))
    (let* ((keys (loop for i below count collect (intern (format nil "N~D" i) "KEYWORD")))
           (vars (loop for i below count collect (make-symbol (format nil "V~D" i))))
           (m (make-symbol "M"))
           (r (make-symbol "R"))
           (form `(lambda (&rest ,r)
                    (sb-c:with-parsed-keywords
                        ((,m) ,vars ,(coerce keys 'simple-vector) ,r nil)
                      (progn ,@vars) ; "use" them
                      (if (logbitp 0 ,m) :absent ,(first vars)))))
           (fn (compile nil form)))
      (assert (eq (funcall fn) :absent))
      (assert (eql (funcall fn (first keys) 123 (second keys) 456) 123))
      (assert (not (member 'sb-c:%listify-rest-args (ctu:ir2-vops form)))))))

#+interpreter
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
  ;; DXABLE-ARGS (extra-info) propagates to both stem and specialized-xep in :interpret mode
  (let ((sb-ext:*evaluator-mode* :interpret))
    (eval '(defun interp-dx (req &key f)
             (declare (dynamic-extent f))
             (funcall f req))))
  (assert (equal (sb-c::fun-name-dx-args 'interp-dx) '(:f)))
  (assert (equal (sb-c::fun-name-dx-args '(sb-int:specialized-xep interp-dx &key 1 :f)) '(1))))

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

(defun inspect-specialized-xep-frame (&optional (arg-limit sb-debug::*default-argument-limit*))
  (let ((frame (loop for f = (sb-di:frame-down (sb-di:top-frame)) then (sb-di:frame-down f)
                     while f
                     for name = (sb-di:debug-fun-name (sb-di:frame-debug-fun f))
                     when (and (typep name '(cons (eql sb-int:specialized-xep)))
                               (not (eq (second name) 'inspect-specialized-xep-frame)))
                     return f)))
    (assert frame)
    (let* ((df (sb-di:frame-debug-fun frame))
           (loc (sb-di:frame-code-location frame))
           (bt (with-output-to-string (s)
                 (sb-debug:print-backtrace :stream s :count 8))))
      (assert (plusp (length bt)))
      (assert (not (search "error printing" bt)))
      (assert (not (search "while printing frame" bt)))
      ;; Touch every :valid debug-var (like SLIME/LIST-LOCALS) and every poisoned param.
      (let ((vars (sb-di::debug-fun-debug-vars df)))
        (when vars
          (loop for v across vars do
            (assert (stringp (princ-to-string v)))
            (let ((poisoned (sb-di::poisoned-keyword-xep-var-p v frame)))
              (when (or poisoned (eq (sb-di:debug-var-validity v loc) :valid))
                (let ((val (sb-di:debug-var-value v frame)))
                  (assert (stringp (princ-to-string val)))
                  (when poisoned
                    (assert (sb-debug::unprintable-object-p val)))))
              (when poisoned
                (assert (not (sb-debug::var-valid-in-frame-p v loc frame)))
                (assert (handler-case (progn (setf (sb-di:debug-var-value v frame) 0) nil)
                          (sb-di:invalid-value () t))))))))
      (multiple-value-bind (name args)
          (sb-debug::frame-call frame :argument-limit arg-limit)
        (values name args frame)))))
(declaim (notinline inspect-specialized-xep-frame))

(defun bt-8k-d2 (req &key (k1 1) (k2 2) (k3 3) (k4 4) (k5 5) (k6 6) (k7 7) (k8 8)
                     &aux (res nil))
  (declare (optimize (debug 2)))
  (multiple-value-bind (name args frame) (inspect-specialized-xep-frame)
    (let ((sb-debug::*current-frame* frame))
      (setq res (list name args
                      (nth-value 1 (sb-debug::frame-call frame :argument-limit 0))
                      (nth-value 1 (sb-debug::frame-call frame :argument-limit 2))
                      (sb-debug:arg 0)
                      (when (> (length args) 2)
                        (list (sb-debug:arg 1) (sb-debug:arg 2)))))))
  (values res (list req k1 k2 k3 k4 k5 k6 k7 k8)))

(defvar *d1-init-captured* nil)
(defun bt-8k-d1-init (req &key (k1 (progn
                                     (setq *d1-init-captured*
                                           (multiple-value-list (inspect-specialized-xep-frame)))
                                     1))
                               (k2 2) (k3 3) (k4 4) (k5 5) (k6 6) (k7 7) (k8 8))
  (declare (optimize (speed 3) (safety 0) (debug 1)))
  (list req k1 k2 k3 k4 k5 k6 k7 k8))

(defun bt-8k-d0 (req &key (k1 1) (k2 2) (k3 3) (k4 4) (k5 5) (k6 6) (k7 7) (k8 8))
  (declare (optimize (debug 0)))
  (let (*)
    (multiple-value-bind (name args) (inspect-specialized-xep-frame)
      (values (list name args) (list req k1 k2 k3 k4 k5 k6 k7 k8)))))

(defun bt-3k-d2 (req &key (a 1) (b 2) (c 3))
  (declare (optimize (debug 2)))
  (multiple-value-bind (name args) (inspect-specialized-xep-frame)
    (values (list name args) (list req a b c))))

(defun bt-70k-d2 (&key . #.(loop for i from 1 to 70 collect (sb-int:symbolicate "K" i)))
  (declare (optimize (debug 2))
           (ignorable . #.(loop for i from 1 to 70 collect (sb-int:symbolicate "K" i))))
  (multiple-value-bind (name args) (inspect-specialized-xep-frame)
    (values (list name args) (list k1 k30 k31 k61 k62 k63 k64 k70))))

(with-test (:name :keyword-xep-backtrace-safety)
  ;; >= 4 keywords at (debug 2), all unsupplied on dirty stack
  (let ((res (funcall (compile nil '(lambda ()
                                      (dirty-stack-with-bogus-pointers)
                                      (bt-8k-d2 99))))))
    (destructuring-bind (name args args0 args2 a0 a12) res
      (assert (eq name 'bt-8k-d2))
      (assert (equal args '(99)))
      (assert (null args0))
      (assert (equal args2 '(99)))
      (assert (eql a0 99))
      (assert (null a12))))
  ;; >= 4 keywords at (debug 2), partially supplied on dirty stack
  (let ((res (funcall (compile nil '(lambda ()
                                      (dirty-stack-with-bogus-pointers)
                                      (bt-8k-d2 99 :k2 200 :k7 700))))))
    (destructuring-bind (name args args0 args2 a0 a12) res
      (assert (eq name 'bt-8k-d2))
      (assert (equal args '(99 :k2 200 :k7 700)))
      (assert (null args0))
      (assert (equal args2 '(99 :k2 200)))
      (assert (eql a0 99))
      (assert (equal a12 '(:k2 200)))))
  ;; >= 4 keywords at (speed 3) (safety 0) (debug 1) during keyword default initform
  ;; (U0 is dead/:invalid while #:K_i are :valid and poisoned)
  (let ((*d1-init-captured* nil))
    (assert (equal (funcall (compile nil '(lambda ()
                                            (dirty-stack-with-bogus-pointers)
                                            (bt-8k-d1-init 99 :k5 500))))
                   '(99 1 2 3 4 500 6 7 8)))
    (destructuring-bind (name args frame) *d1-init-captured*
      (declare (ignore frame))
      (assert (eq name 'bt-8k-d1-init))
      (assert (eql (first args) 99))
      (assert (= (length args) 17)) ; 1 req + 8 * (:k_i #<unavailable argument>)
      (loop for (k v) on (rest args) by #'cddr do
        (assert (keywordp k))
        (assert (sb-debug::unprintable-object-p v)))))
  ;; >= 4 keywords at (debug 0) (:minimal debug info) on dirty stack
  (let ((res (funcall (compile nil '(lambda ()
                                      (dirty-stack-with-bogus-pointers)
                                      (bt-8k-d0 99 :k3 300))))))
    (assert (eq (first res) 'bt-8k-d0))
    (assert (every (lambda (x) (or (keywordp x) (sb-debug::unprintable-object-p x)))
                   (second res))))
  ;; 1..3 keywords at (debug 2) (unbound-marker path)
  (let ((r1 (funcall (compile nil '(lambda () (bt-3k-d2 42)))))
        (r2 (funcall (compile nil '(lambda () (bt-3k-d2 42 :b :bee))))))
    (assert (equal r1 '(bt-3k-d2 (42))))
    (assert (equal r2 '(bt-3k-d2 (42 :b :bee)))))
  ;; Multi-word unsupplied mask (including sign bits K30/K61/K63 and word boundaries K31/K62/K64)
  (let ((r70 (funcall (compile nil '(lambda ()
                                      (dirty-stack-with-bogus-pointers)
                                      (bt-70k-d2 :k1 1 :k30 30 :k31 31 :k61 61 :k62 62 :k63 63 :k64 64 :k70 70))))))
    (assert (equal r70 '(bt-70k-d2 (:k1 1 :k30 30 :k31 31 :k61 61 :k62 62 :k63 63 :k64 64 :k70 70)))))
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
  ;; Exercise WITH-PARSED-KEYWORDS via FAST-&REST-KW -> %MORE-KW-ARG on
  ;; non-transformable runtime calls (APPLY with opaque arg list).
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
  (assert-error (apply #'wrap-12keys-s0 (opaque-identity '(:k0))) program-error)
  ;; Branchless wrapper with uninitialized DX vector on dirty stack + backtrace safety.
  (let ((r70 (funcall (compile nil '(lambda ()
                                      (dirty-stack-with-bogus-pointers)
                                      (apply #'bt-70k-d2
                                             (opaque-identity '(:k1 1 :k63 63 :k64 64 :k70 70))))))))
    (assert (equal r70 '(bt-70k-d2 (:k1 1 :k63 63 :k64 64 :k70 70))))))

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
