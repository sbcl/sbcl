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

(with-test (:name (:with-parsed-keywords :no-listify-rest-arg)
            :skipped-on (:not (:or :x86-64 :x86 :arm64)))
  (dolist (count '(4 10))
    (let* ((keys (loop for i below count collect (intern (format nil "N~D" i) "KEYWORD")))
           (fn (compile nil
                        (let ((vars (loop for i below count
                                          collect (make-symbol (format nil "V~D" i))))
                              (m (make-symbol "M"))
                              (r (make-symbol "R")))
                          `(lambda (&rest ,r)
                             (sb-c:with-parsed-keywords
                                 ((,m) ,vars ,(coerce keys 'simple-vector) ,r nil)
                               (progn ,@vars) ; "use" them
                               (if (logbitp 0 ,m) :absent ,(first vars)))))))
           (dis (with-output-to-string (*standard-output*) (disassemble fn))))
      (assert (eq (funcall fn) :absent))
      (assert (eql (funcall fn (first keys) 123 (second keys) 456) 123))
      (assert (not (search "LISTIFY-REST-ARG" dis))))))
