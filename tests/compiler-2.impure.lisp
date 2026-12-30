(load "compiler-test-util.lisp")

(defun compiles-with-warning (lambda)
  (assert (nth-value 2 (checked-compile lambda :allow-warnings t))))

(defstruct (a-test-structure-foo
            (:constructor make-a-foo-1)
            (:constructor make-a-foo-2 (b &optional a)))
  (a 0 :type symbol)
  (b nil :type integer))

(with-test (:name :improperly-initialized-slot-warns)
  ;; should warn because B's default is NIL, not an integer.
  (compiles-with-warning '(lambda () (make-a-foo-1 :a 'what)))
  ;; should warn because A's default is 0
  (compiles-with-warning '(lambda () (make-a-foo-2 3))))

(with-test (:name (inline structure :ctor :no declaim))
  (assert (ctu:ir1-named-calls '(lambda () (make-a-foo-1 :a 'wat :b 3))))
  (assert (not (ctu:ir1-named-calls
                            '(lambda ()
                               (declare (inline make-a-foo-1))
                               (make-a-foo-1 :a 'wat :b 3))))))

(defstruct %instance-ref-eq (n 0))

(with-test (:name :%instance-ref-eq-immediately-used)
  (checked-compile-and-assert
   ()
   `(lambda (s)
      (let ((n (%instance-ref-eq-n s)))
        (incf (%instance-ref-eq-n s))
        (eql n 0)))
   (((make-%instance-ref-eq)) t)))

(with-test (:name :%instance-ref-eq-load-immediate)
  (checked-compile-and-assert
   ()
   `(lambda (s)
      (eql (%instance-ref-eq-n s)
           most-positive-fixnum))
   (((make-%instance-ref-eq :n most-positive-fixnum)) t)
   (((make-%instance-ref-eq :n -1)) nil))
  (checked-compile-and-assert
   ()
   `(lambda (s)
      (eql (%instance-ref-eq-n s)
           (1- (expt 2 31))))
   (((make-%instance-ref-eq :n (1- (expt 2 31)))) t)
   (((make-%instance-ref-eq :n -1)) nil)))

(with-test (:name :%instance-ref-eq-catch)
  (checked-compile
   `(lambda ()
      (let ((* (make-%instance-ref-eq :n 0)))
        (if (catch t (eq (%instance-ref-eq-n *) 0)) 0 1)))))

(declaim (inline make-mystruct))
(macrolet ((def-mystruct () `(defstruct mystruct a b c)))
  (def-mystruct)) ; MAKE-MYSTRUCT captures a lexenv (rather pointlessly)

;;; Assert that throwaway code in compiled macrolets does not go in immobile space
#+immobile-code
(with-test (:name :macrolet-not-immobile-space :serial t
            :skipped-on :interpreter)
  (labels ((count-code-objects ()
             (length (sb-vm::list-allocated-objects
                      :immobile
                      :test (lambda (x)
                              (and (sb-kernel:code-component-p x)
                                   (/= (sb-kernel:generation-of x)
                                       sb-vm:+pseudo-static-generation+))))))
           (test (lambda)
             (sb-sys:without-gcing
              (let* ((start-count (count-code-objects))
                     (result
                       (let ((sb-c::*compile-to-memory-space* :immobile))
                         (compile nil lambda)))
                     (end-count (count-code-objects)))
                ;; 2 components because the load time component used
                ;; to return the actual function is included as well.
                (assert (= end-count (+ start-count 2)))
                result))))
    (sb-ext:gc :full t)
    ;; Test 1: simple macrolet
    (test '(lambda (x) (macrolet ((baz (arg) `(- ,arg))) (list (baz x)))))
    ;; Test 2: inline a function that captured a macrolet
    (test '(lambda (x) (make-mystruct :a x)))))

(with-test (:name (reduce :type-deriver :wild-array-upgraded-type))
  (checked-compile-and-assert
   ()
   `(lambda (x) (declare (type vector x)) (reduce #'+ x))
   ((#(1 2 3)) 6)
   (((make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(4 5 6))) 15)))

;;; We do not want functions closing over top level bindings to retain
;;; load-time code in the component when not necessary.
(with-test (:name :top-level-closure-separate-component
            :fails-on :sbcl)
  (ctu:file-compile
   `((let ((x (random 10)))
       (defun top-level-closure-1 ()
         x)
       (setq x 4)))
   :load t)
  ;; Check there's no top level code hanging out.
  (assert (= 1 (sb-kernel::code-n-entries (sb-kernel::fun-code-header (sb-kernel::%closure-fun #'top-level-closure-1)))))
  (assert (= (top-level-closure-1) 4)))

(with-test (:name :top-level-closure-separate-component.2
            :fails-on :sbcl)
  (ctu:file-compile
   `((let ((x (random 10)))
       (flet ((bar () x))
         (defun top-level-closure-2 ()
           #'bar))
       (setq x 4)))
   :load t)
  ;; Check there's no top level code hanging out. (We expect to only
  ;; have (FLET BAR) and TOP-LEVEL-CLOSURE-2 present.)
  (assert (= 2 (sb-kernel::code-n-entries (sb-kernel::fun-code-header (sb-kernel::%closure-fun #'top-level-closure-2)))))
  (assert (= (funcall (top-level-closure-2)) 4)))

(with-test (:name :dead-code-dfo-puking)
  (ctu:file-compile
   `((defun dead-code-puke-1 ()
       (let ((bar (read)))
         (labels ((emplace (thing)
                    (print thing))
                  (visit (thing)
                    (case thing
                      (0 (visit-code thing))
                      (1 (visit-code thing))
                      (2 (visit thing))
                      (3 (visit thing))))
                  (visit-code (thing)
                    (when (read)
                      (return-from visit-code))
                    (print bar)
                    (case thing
                      (1 (visit thing))
                      (2 (visit thing))
                      (3 (map nil #'visit (list thing thing))))))
           (emplace nil)))))
   :load t)
  ;; EMPLACE will have been LET-converted. VISIT and VISIT-CODE should
  ;; have been separated out or simply deleted.
  (assert (= 1 (sb-kernel::code-n-entries (sb-kernel::fun-code-header #'dead-code-puke-1)))))

(with-test (:name :top-level-closure-is-dx)
  (ctu:file-compile
   `((eval-when (:compile-toplevel :load-toplevel :execute)
       (defstruct (precondition-tag (:constructor nil))
         (%bits0 0)
         (%bits1 0)))

     (defvar *pt-hash-set* 0)

     (defmacro bit-op (operation destination source)
       `(setf (precondition-tag-%bits0 ,destination)
              (,operation (precondition-tag-%bits0 ,destination) (precondition-tag-%bits0 ,source))
              (precondition-tag-%bits1 ,destination)
              (,operation (precondition-tag-%bits1 ,destination) (precondition-tag-%bits1 ,source))))

     (declaim (inline tags-logandc2))
     (defun tags-logandc2 (a b)
       (let ((result (copy-precondition-tag a)))
         (bit-op logandc2 result b)
         result))

     (declaim (ftype (function)))
     (declaim (inline mock-get-canonical-obj))
     (defun mock-get-canonical-obj (pt)
       (flet ((compute-it () (copy-precondition-tag pt)))
         (declare (dynamic-extent #'compute-it))
         (our-hash-table-lookup *pt-hash-set* pt #'compute-it)))

     (declaim (sb-ext:freeze-type precondition-tag))
     (declaim (inline tags-logior))
     (defun tags-logior (a b)
       (if (read)
           (let ((result (copy-structure a)))
             (bit-op logior result b)
             (mock-get-canonical-obj result))
           (let ((result (copy-precondition-tag a)))
             (bit-op logior result b)
             result)))

     (defvar +z+
       (tags-logandc2 (read)
                      (tags-logior (tags-logior (read)
                                                (read))
                                   (read)))))))

(with-test (:name :top-level-closure-fun-arg-substitution)
  (ctu:file-compile
   `((let ((x (let ((y (random 8)))
                 (lambda ()
                   y))))
        (defun top-level-closure-fun-arg-substitution ()
          (funcall x))))
   :load t)
  (assert (<= 0 (top-level-closure-fun-arg-substitution) 8)))

(with-test (:name :top-level-closure-fun-arg-substitution.2)
  (ctu:file-compile
   `((let ((x (let ((y (random 8)))
                 (lambda ()
                   y))))
       (print x)
       (defun top-level-closure-fun-arg-substitution ()
         (funcall x)
         (funcall x))))
   :load t)
  (assert (<= 0 (top-level-closure-fun-arg-substitution) 8)))

(with-test (:name :top-level-closure-dead-component-reference)
  (ctu:file-compile
   `((declaim (inline top-level-closure-dead-component-reference))
     (defun top-level-closure-dead-component-reference (control &rest arguments)
       (with-standard-io-syntax
         (apply #'format nil (string control) arguments)))
     ((lambda ()
        (top-level-closure-dead-component-reference :keyword "~a" 2)
        (top-level-closure-dead-component-reference :keyword "~a" 2))))
   :load t))

(with-test (:name :top-level-closure-zombie-reference)
  (ctu:file-compile
   `((declaim (inline top-level-closure-zombie-reference))

     (defun top-level-closure-zombie-reference ()
       (multiple-value-bind (g190 param) (#.(gensym))
         (unwind-protect (#.(gensym) g190)
           (#.(gensym) g190 param))))

     (print (top-level-closure-zombie-reference)))))

(with-test (:name :top-level-closure-type-errors)
  (let (warnings)
    (handler-bind ((warning (lambda (c) (push c warnings))))
      (ctu:file-compile
       `((let ((x (random 1d0)))
           (defun test ()
             (car x))))))
    (assert (typep (car warnings) 'sb-int:type-warning))))

(with-test (:name :top-level-closure-substituted)
  (ctu:file-compile
   `((let (c (j 0))
       (defun test ()
         (let ((m c))
           (lambda () (values m (incf j)))))))))


(declaim (ftype (function (t double-float t)) specialized-xep-ignored-var))
(defun specialized-xep-ignored-var (a d b)
  (declare (ignore a))
  (when (zerop b)
    d))

(with-test (:name :specialized-xep-ignored-var)
 (checked-compile-and-assert
  ()
  `(lambda (d)
     (specialized-xep-ignored-var 1 d 0))
  ((2d0) 2d0)
  ((-2d0) -2d0)))

(defun unloaded-unboxed-xep (x) (list :old x))

(with-test (:name (compile-file :unloaded :unboxed-xep))
  (ctu:file-compile
   `((declaim (ftype (function (double-float) double-float) unloaded-unboxed-xep))
     (defun unloaded-unboxed-xep (x) (* x 2))))
  (assert (equal (funcall (checked-compile '(lambda () (unloaded-unboxed-xep 1d0))))
                 '(:old 1d0))))

(defun unloaded-keyword-xep (x &key a) (list :old x a))
(defun unloaded-keyword-xep-caller () (unloaded-keyword-xep 1 :a 2))

(with-test (:name (compile-file :unloaded :keyword-xep))
  (ctu:file-compile
   `((defun unloaded-keyword-xep (x &key a b) (list x a b))))
  (setf (fdefinition 'unloaded-keyword-xep)
        (lambda (x &key a) (list :new x a)))
  (assert (equal (unloaded-keyword-xep-caller) '(:new 1 2))))

(with-test (:name (compile-file :same-file :unboxed-xep)
            :skipped-on (not (or :arm64 :x86-64)))
  (ctu:file-compile
   `((declaim (ftype (function (double-float) (values double-float &optional))
                     same-file-unboxed-xep))
     (defun same-file-unboxed-xep (x) (* x 2))
     (defun same-file-unboxed-xep-caller () (same-file-unboxed-xep 1d0)))
   :load t)
  (assert (equal (ctu:find-named-callees (fdefinition 'same-file-unboxed-xep-caller))
                 '((sb-int:specialized-xep same-file-unboxed-xep
                    (double-float) (values double-float &optional)))))
  (assert (= (funcall 'same-file-unboxed-xep-caller) 2d0)))

(declaim (ftype (function (double-float) (values t &optional)) reproclaimed-unboxed-xep))
(defun reproclaimed-unboxed-xep (x) (list :old x))

(with-test (:name (compile-file :reproclaimed :unboxed-xep)
            :skipped-on (not (or :arm64 :x86-64)))
  (ctu:file-compile
   `((declaim (ftype (function (t) (values t &optional)) reproclaimed-unboxed-xep))
     (defun reproclaimed-unboxed-xep-caller () (reproclaimed-unboxed-xep 1d0))
     (defun reproclaimed-unboxed-xep (x) (list :new x)))
   :load t)
  (assert (equal (ctu:find-named-callees (fdefinition 'reproclaimed-unboxed-xep-caller))
                 '(reproclaimed-unboxed-xep)))
  (assert (equal (reproclaimed-unboxed-xep-caller) '(:new 1d0))))

(with-test (:name (disassemble :unboxed-xep)
            :skipped-on (not (or :arm64 :x86-64)))
  (ctu:file-compile
   `((declaim (ftype (function (double-float)) disassemble-unboxed-xep))
     (defun disassemble-unboxed-xep (x)
       (print "unboxed XEP body")
       x))
   :load t)
  ;; The body is in the specialized XEP.
  (assert (search "unboxed XEP body"
                  (with-output-to-string (s)
                    (disassemble 'disassemble-unboxed-xep :stream s)))))

(with-test (:name (sb-disassem:disassemble-code-component :unboxed-xep)
            :skipped-on (not (or :arm64 :x86-64)))
  (ctu:file-compile
   `((declaim (ftype (function (double-float)) disassemble-unboxed-xep-code))
     (defun disassemble-unboxed-xep-code (x)
       (declare (optimize speed))
       (print "unboxed XEP body")
       x))
   :load t)
  ;; Only padding before a function header is skipped, not the
  ;; function's own entry, which jumps to the specialized XEP.
  (with-input-from-string
      (s (with-output-to-string (s)
           (sb-disassem:disassemble-code-component
            #'disassemble-unboxed-xep-code :stream s)))
    (loop for line = (read-line s nil)
          while line
          when (search ".SKIP" line)
            do (assert (search ".ENTRY" (read-line s))))))

(with-test (:name (function-lambda-expression :unboxed-xep)
            :skipped-on (not (or :arm64 :x86-64)))
  (proclaim '(ftype (function (double-float)) unboxed-xep-source))
  (let ((*evaluator-mode* :compile))
    (eval '(defun unboxed-xep-source (x) x)))
  (assert (equal (car (last (function-lambda-expression #'unboxed-xep-source)))
                 '(block unboxed-xep-source x)))
  (ctu:file-compile
   `((declaim (optimize (debug 3)))
     (declaim (ftype (function (double-float)) unboxed-xep-dumped-source))
     (defun unboxed-xep-dumped-source (x) x))
   :load t)
  (assert (equal (car (last (function-lambda-expression #'unboxed-xep-dumped-source)))
                 '(block unboxed-xep-dumped-source x))))

;;; Check that non-COMPILE-FILE'd evaluated forms do not retain any
;;; toplevel code.
(let ((x 4))
  (print x)
  (print (+ x x))
  (print (* x x x))
  (defun eval-top-level-test (z)
    z))

(with-test (:name :eval-top-level-code-separate-component
                  :skipped-on :interpreter)
  ;; Check there's no top level code hanging out.
  (assert (= 1 (sb-kernel::code-n-entries
                (sb-kernel::fun-code-header
                 (sb-kernel::%closure-fun
                  (symbol-function 'eval-top-level-test))))))
  (assert (= (funcall 'eval-top-level-test 4) 4)))

(declaim (ftype (function (t) (values double-float &optional)) specialized-tail-call))
(defun specialized-tail-call (v)
  (declare (optimize (safety 0)))
  (flet ((v () v))
    (declare (notinline v))
    (v)))

(with-test (:name :specialized-tail-call)
  (assert (= (opaque-identity (specialized-tail-call 1d0)) 1d0)))
