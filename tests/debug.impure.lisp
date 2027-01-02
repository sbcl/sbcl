;;;; This file is for testing debugging functionality, using
;;;; test machinery which might have side effects (e.g.
;;;; executing DEFUN).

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

(cl:in-package :cl-user)

;;; The debugger doesn't have any native knowledge of the interpreter
(when (eq sb-ext:*evaluator-mode* :interpret)
  (invoke-restart 'run-tests::skip-file))

;;;; Check that we get debug arglists right.

(defun zoop (zeep &key beep)
  (declare (ignore zeep beep) (special blurp))
  blurp)
(assert (equal (sb-kernel:%fun-lambda-list #'zoop) '(zeep &key beep)))

;;; Check some predefined functions too.
;;;
;;; (We don't know exactly what the arguments are, e.g. the first
;;; argument of PRINT might be SB-IMPL::OBJECT or SB-KERNEL::OBJ or
;;; whatever. But we do know the general structure that a correct
;;; answer should have, so we can safely do a lot of checks.)
(with-test (:name :predefined-functions-1)
  (destructuring-bind (object-sym andoptional-sym stream-sym)
      (sb-kernel:%fun-lambda-list #'print)
    (assert (symbolp object-sym))
    (assert (eql andoptional-sym '&optional))
    (assert (symbolp stream-sym))))

(with-test (:name :predefined-functions-2)
  (destructuring-bind (dest-sym control-sym andrest-sym format-args-sym)
      (sb-kernel:%fun-lambda-list #'format)
    (assert (symbolp dest-sym))
    (assert (symbolp control-sym))
    (assert (eql andrest-sym '&rest))
    (assert (symbolp format-args-sym))))

;;;; test TRACE

(defmacro with-traced-function ((name &rest options) &body body)
  `(with-output-to-string (*trace-output*)
     (unwind-protect
          (progn
            (trace ,name ,@options)
            ,@body)
       (ignore-errors (untrace ,name)))))

(defun call-collecting-traces (fn trace-arguments)
  (let ((traces nil))
    (flet ((collect (depth what when frame values)
             (declare (ignore frame))
             (flet ((ensure-readable (x)
                      (typecase x
                        (function (sb-impl::%fun-name x))
                        (sb-debug::unprintable-object
                         (sb-debug::unprintable-object-string x))
                        (t x))))
               (push (list* depth
                            (ensure-readable what)
                            when
                            (mapcar #'ensure-readable values))
                     traces))))
      (unwind-protect
           (let ((sb-debug:*trace-report-default* #'collect))
             (eval `(trace ,@trace-arguments))
             (funcall fn))
        (ignore-errors (untrace))
        (assert (null (trace)))))
    (nreverse traces)))

(defmacro collecting-traces ((&rest trace-arguments) &body body)
  `(call-collecting-traces (lambda () ,@body) ',trace-arguments))

(defun trace-this (&optional arg)
  (declare (ignore arg))
  'ok)

(defun mv-trace-this (&optional arg)
  (case arg
    (2 (values 'ok "hi"))
    (3 (values 'ok "hi" :foo))
    (4 (values 'ok "hi" :foo :bar))))

(defun trace-fact (n)
  (if (zerop n)
      1
      (* n (trace-fact (1- n)))))

(with-test (:name (trace :simple))
  (let ((output (with-traced-function (trace-this)
                  (assert (eq 'ok (trace-this))))))
    (assert (search "TRACE-THIS" output))
    (assert (search "returned OK" output))))

(with-test (:name (trace :print-readably))
  (let ((output (with-traced-function (trace-this)
                  (let ((*print-readably* t))
                    (assert (eq 'ok (trace-this (sb-int:make-unprintable-object "foo"))))))))
    (assert (search "TRACE-THIS" output))
    (assert (search "foo" output))
    (assert (search "returned OK" output))))

;;; The following should not work:
;;;  (DEFUN G () (M))
;;;  (DEFMACRO M (&REST r) (format t "M invoked: ~S~%" r))
;;;  (ENCAPSULATE 'M 'foo (lambda (f &rest r) (format t "encapsulation: ~S ~S~%" f r)))
;;;  (G)
;;; If (ENCAPSULATE) were permitted, M's guard trampoline would be replaced by the
;;; encapsulation which is not meaningful. Most uses of the macro M will NOT invoke
;;; the encapsulation since we don't store macro functions in the symbol-function location.
;;; Only a consumer of M being accidentally compiled first and resolving M to an
;;; fdefinition would see the encapulation. That should just be an error.
(with-test (:name :no-macro-encapsulation)
  (assert-error (sb-int:encapsulate 'cond 'tryme
                                    (lambda (f &rest stuff)
                                      (declare (ignore f stuff))))))

;;; bug 379
(with-test (:name (trace :encapsulate nil))
  (let ((output (with-traced-function (trace-this :encapsulate nil)
                  (assert (eq 'ok (trace-this))))))
    (assert (search "TRACE-THIS" output))
    (assert (search "returned OK" output))))

(with-test (:name :breakpoint-trace-multival)
  (let ((output (with-traced-function (mv-trace-this :encapsulate nil)
                  (assert (equal (multiple-value-list (mv-trace-this 2))
                                 '(ok "hi"))))))
    (assert (search "MV-TRACE-THIS" output))
    (assert (search "returned OK" output)))
  (let ((output (with-traced-function (mv-trace-this :encapsulate nil)
                  (assert (equal (multiple-value-list (mv-trace-this 3))
                                 '(ok "hi" :foo))))))
    (assert (search "MV-TRACE-THIS" output))
    (assert (search "returned OK" output)))
  (let ((output (with-traced-function (mv-trace-this :encapsulate nil)
                  (assert (equal (multiple-value-list (mv-trace-this 4))
                                 '(ok "hi" :foo :bar))))))
    (assert (search "MV-TRACE-THIS" output))
    (assert (search "returned OK" output))))

(with-test (:name (trace :encapsulate nil :recursive))
  (let ((output (with-traced-function (trace-fact :encapsulate nil)
                  (assert (= 120 (trace-fact 5))))))
    (assert (search "TRACE-FACT" output))
    (assert (search "returned 1" output))
    (assert (search "returned 120" output))))

(with-test (:name (trace :encapsulate nil :recursive :threads)
            :skipped-on (not :sb-thread))
  (with-traced-function (trace-fact :encapsulate nil)
    (let ((threads '()))
      (dotimes (repeat 4)
        (push (sb-thread:make-thread
               (lambda ()
                 (let ((output
                         (with-output-to-string (*trace-output*)
                           (assert (= 120 (trace-fact 5))))))
                   (assert (search "TRACE-FACT" output))
                   (assert (search "returned 1" output))
                   (assert (search "returned 120" output)) )))
              threads))
      (mapc #'sb-thread:join-thread threads))))

;;; A hook which deletes another breakpoint trapping along with its
;;; own keeps the other's hook from running.
(defun breakpoint-deleted-by-hook (x)
  (declare (optimize debug))
  (list x))

(with-test (:name (:breakpoint :deleted-by-earlier-hook))
  (let ((debug-fun (sb-di:fun-debug-fun #'breakpoint-deleted-by-hook)))
    (dolist (kind '(:fun-start :fun-end))
      (let ((hooks-run 0)
            (breakpoints '()))
        (flet ((hook (&rest args)
                 (declare (ignore args))
                 (incf hooks-run)
                 (mapc #'sb-di:delete-breakpoint breakpoints)))
          (setf breakpoints
                (list (sb-di:make-breakpoint #'hook debug-fun :kind kind)
                      (sb-di:make-breakpoint #'hook debug-fun :kind kind)))
          (mapc #'sb-di:activate-breakpoint breakpoints)
          (unwind-protect (breakpoint-deleted-by-hook 1)
            (mapc #'sb-di:delete-breakpoint breakpoints))
          (assert (= hooks-run 1)))))))

;;; Call FUNCTION with a breakpoint at each location in the function NAME in
;;; turn, which calls HOOK.
(defun call-with-breakpoints (name function &optional (hook (constantly nil)))
  (sb-di:do-debug-fun-blocks (block (sb-di:fun-debug-fun (fdefinition name)))
    (sb-di:do-debug-block-locations (location block)
      (let ((breakpoint (sb-di:make-breakpoint
                         (lambda (frame breakpoint)
                           (declare (ignore frame breakpoint))
                           (funcall hook))
                         location)))
        (sb-di:activate-breakpoint breakpoint)
        (unwind-protect (funcall function)
          (sb-di:delete-breakpoint breakpoint))))))

(defun branches-on-type (x)
  (declare (optimize debug))
  (typecase x
    (fixnum :fixnum)
    (cons :cons)
    (t :other)))

(with-test (:name (:breakpoint :conditional-branch))
  (call-with-breakpoints
   'branches-on-type
   (lambda ()
     (assert (equal (mapcar #'branches-on-type '(1 (1) "1"))
                    '(:fixnum :cons :other))))))

(defun value-of-1 (tables)
  (and (consp tables) (values (gethash 1 (car tables)))))

(with-test (:name (:breakpoint :backward-branch))
  (let ((table (make-hash-table)))
    (setf (gethash 1 table) :one)
    (call-with-breakpoints
     'value-of-1
     (lambda ()
       (assert (eq (value-of-1 (list table)) :one))
       (assert (not (value-of-1 nil)))))))

(defun calls-local-function (x)
  (flet ((local (y) (list y)))
    (declare (notinline local))
    (append (local x) (local 2))))

(with-test (:name (:breakpoint :local-call))
  (call-with-breakpoints
   'calls-local-function
   (lambda () (assert (equal (calls-local-function 1) '(1 2))))))

(defun set-car-if-true (cons value)
  (if value (setf (car cons) value))
  cons)

;;; A breakpoint keeps what the instruction there computes.
(with-test (:name (:breakpoint :result-of-instruction))
  (call-with-breakpoints
   'set-car-if-true
   (lambda ()
     (assert (equal (set-car-if-true (list 1) 2) '(2)))
     (assert (equal (set-car-if-true (list 1) nil) '(1))))))

(with-test (:name (:breakpoint :write-barrier))
  (let ((cons (list 1))
        (hits 0))
    (gc :full t)
    (call-with-breakpoints
     'set-car-if-true
     (lambda ()
       (flet ((hits ()
                (setf hits 0)
                (set-car-if-true cons 2)
                hits))
         (let ((expected (progn (hits) (hits))))
           (gc :gen 3)
           (assert (= (hits) expected)))))
     (lambda () (incf hits)))))

(with-test (:name (:breakpoint :interrupted)
            :skipped-on (not :sb-thread))
  (let ((breakpoints '())
        (interrupted (sb-thread:make-semaphore))
        (done nil))
    (sb-di:do-debug-fun-blocks (block (sb-di:fun-debug-fun #'branches-on-type))
      (sb-di:do-debug-block-locations (location block)
        (push (sb-di:make-breakpoint (constantly nil) location) breakpoints)))
    (mapc #'sb-di:activate-breakpoint breakpoints)
    (unwind-protect
         (let ((thread (sb-thread:make-thread
                        (lambda ()
                          (loop until done
                                do (assert (eq (branches-on-type 1) :fixnum)))))))
           (loop repeat 1000
                 do (sb-thread:interrupt-thread
                     thread
                     (lambda ()
                       (assert (eq (branches-on-type '(1)) :cons))
                       (sb-thread:signal-semaphore interrupted)))
                    (assert (sb-thread:wait-on-semaphore interrupted :timeout 60)))
           (setf done t)
           (sb-thread:join-thread thread))
      (mapc #'sb-di:delete-breakpoint breakpoints))))

;;; Call BRANCHES-ON-TYPE while a timer interrupts and calls it too.
(defun interrupt-branches-on-type ()
  (let* ((interrupts 0)
         (timer (make-timer (lambda ()
                              (assert (eq (branches-on-type '(1)) :cons))
                              (incf interrupts)))))
    (schedule-timer timer 0.001 :repeat-interval 0.001)
    (unwind-protect
         (loop while (< interrupts 200)
               do (assert (eq (branches-on-type 1) :fixnum)))
      (unschedule-timer timer))))

(with-test (:name (:breakpoint :interrupted :timer)
            :skipped-on :sb-thread)
  (call-with-breakpoints 'branches-on-type #'interrupt-branches-on-type))

(with-test (:name (:breakpoint :interrupted :timer :other-breakpoint)
            :skipped-on :sb-thread)
  (let ((breakpoints '()))
    (sb-di:do-debug-fun-blocks (block (sb-di:fun-debug-fun #'branches-on-type))
      (sb-di:do-debug-block-locations (location block)
        (push (sb-di:make-breakpoint (constantly nil) location) breakpoints)))
    (mapc #'sb-di:activate-breakpoint breakpoints)
    (unwind-protect (interrupt-branches-on-type)
      (mapc #'sb-di:delete-breakpoint breakpoints))))

(with-test (:name (:breakpoint :hit-again))
  (let ((hits 0))
    (call-with-breakpoints
     'branches-on-type
     (lambda ()
       (flet ((hits ()
                (setf hits 0)
                (branches-on-type 1)
                hits))
         (assert (= (hits) (hits)))))
     (lambda () (incf hits)))))

(defun odd-integer-p (x)
  (declare (integer x))
  (oddp x))

(with-test (:name (:breakpoint :error-trap))
  (call-with-breakpoints
   'odd-integer-p
   (lambda ()
     (assert-error (funcall 'odd-integer-p 1 2) program-error))))

(defun list-car (x)
  (declare (optimize debug))
  (list (car x)))

(with-test (:name (:breakpoint :error-trap :frame)
            ;; The breakpoint overwrites the data of the trap.
            :broken-on (or :x86 :x86-64))
  (call-with-breakpoints
   'list-car
   (lambda ()
     (let ((names '()))
       (handler-case
           (handler-bind ((type-error
                            (lambda (condition)
                              (declare (ignore condition))
                              (sb-debug:map-backtrace
                               (lambda (frame)
                                 (push (sb-di:debug-fun-name
                                        (sb-di:frame-debug-fun frame))
                                       names))))))
             (funcall 'list-car 1))
         (type-error ()))
       (assert (member 'list-car names)))
     #+sb-thread
     (sb-thread:join-thread (sb-thread:make-thread #'gc) :timeout 20))))

;;; A breakpoint where a throw lands keeps the thrown value.
(declaim (notinline breakpoint-at-catch-thrower))
(defun breakpoint-at-catch-thrower ()
  (throw 'breakpoint-at-catch :thrown))

(defun breakpoint-at-catch ()
  (declare (optimize debug))
  (list (catch 'breakpoint-at-catch (breakpoint-at-catch-thrower))))

(with-test (:name (:breakpoint :non-local-entry))
  (let* ((debug-fun (sb-di:fun-debug-fun #'breakpoint-at-catch))
         (start (sb-di:debug-fun-start-location debug-fun))
         (hits 0)
         (breakpoints '()))
    (sb-di:do-debug-fun-blocks (block debug-fun)
      (sb-di:do-debug-block-locations (location block)
        (when (and (eq (sb-di:code-location-kind location) :non-local-entry)
                   (not (sb-di:code-location= location start)))
          (push (sb-di:make-breakpoint (lambda (frame breakpoint)
                                         (declare (ignore frame breakpoint))
                                         (incf hits))
                                       location)
                breakpoints))))
    (mapc #'sb-di:activate-breakpoint breakpoints)
    (unwind-protect
         (assert (equal (breakpoint-at-catch) '(:thrown)))
      (mapc #'sb-di:delete-breakpoint breakpoints))
    (assert (plusp hits))))

(declaim (notinline breakpoint-many-values))
(defun breakpoint-many-values (&rest values)
  (values-list values))

(defun breakpoint-after-many-values ()
  (declare (optimize debug))
  (multiple-value-list (breakpoint-many-values 1 2 3 4 5 6 7 8)))

(with-test (:name (:breakpoint :after-many-values))
  (let ((breakpoints '()))
    (sb-di:do-debug-fun-blocks
        (block (sb-di:fun-debug-fun #'breakpoint-after-many-values))
      (sb-di:do-debug-block-locations (location block)
        (push (sb-di:make-breakpoint (lambda (frame breakpoint)
                                       (declare (ignore frame breakpoint))
                                       (breakpoint-many-values :a :b :c :d :e :f :g :h))
                                     location)
              breakpoints)))
    (mapc #'sb-di:activate-breakpoint breakpoints)
    (unwind-protect
         (assert (equal (breakpoint-after-many-values) '(1 2 3 4 5 6 7 8)))
      (mapc #'sb-di:delete-breakpoint breakpoints))))

(defun breakpoint-many-conses ()
  (values (list 1) (list 2) (list 3) (list 4) (list 5) (list 6)))

(defun breakpoint-after-many-conses ()
  (declare (optimize debug))
  (multiple-value-list (breakpoint-many-conses)))

;;; Call FUNCTION with a breakpoint at the end of the function NAME, which
;;; calls HOOK with the values.
(defun call-with-end-breakpoint (name hook function)
  (let ((breakpoint (sb-di:make-breakpoint
                     (lambda (frame breakpoint values cookie)
                       (declare (ignore frame breakpoint cookie))
                       (funcall hook values))
                     (sb-di:fun-debug-fun (fdefinition name))
                     :kind :fun-end)))
    (sb-di:activate-breakpoint breakpoint)
    (unwind-protect (funcall function)
      (sb-di:delete-breakpoint breakpoint))))

(with-test (:name (:breakpoint :in-fun-end-hook))
  (call-with-breakpoints
   'set-car-if-true
   (lambda ()
     (let* ((seen nil)
            (result (call-with-end-breakpoint
                     'breakpoint-many-conses
                     (lambda (values)
                       (assert (equal (set-car-if-true (list 1) 2) '(2)))
                       (setf seen values))
                     #'breakpoint-after-many-conses)))
       (assert (equal seen '((1) (2) (3) (4) (5) (6))))
       (assert (equal result '((1) (2) (3) (4) (5) (6))))))))

(with-test (:name (:breakpoint :after-exit-from-fun-end-hook))
  (assert (equal (multiple-value-list
                  (catch 'exit-from-hook
                    (call-with-end-breakpoint
                     'breakpoint-many-conses
                     (lambda (values)
                       (declare (ignore values))
                       (throw 'exit-from-hook (values 1 2 3 4 5 6 7 8)))
                     #'breakpoint-after-many-conses)))
                 '(1 2 3 4 5 6 7 8)))
  (call-with-breakpoints
   'set-car-if-true
   (lambda ()
     (assert (equal (set-car-if-true (list 1) 2) '(2))))))

;;; A GC in the hook of a breakpoint updates the values of the call before it.
(defvar *breakpoint-conses*)

(defun breakpoint-more-conses ()
  (values-list *breakpoint-conses*))

(defun breakpoint-after-more-conses ()
  (declare (optimize debug))
  (multiple-value-list (breakpoint-more-conses)))

(defun assert-breakpoint-conses-kept ()
  (setf *breakpoint-conses* (loop for i below 60 collect (list i)))
  (let ((result (breakpoint-after-more-conses)))
    (assert (= (length result) 60))
    (assert (every #'eq result *breakpoint-conses*))))

(with-test (:name (:breakpoint :gc-in-hook))
  (call-with-breakpoints 'breakpoint-after-more-conses
                         #'assert-breakpoint-conses-kept
                         #'gc))

(with-test (:name (:breakpoint :gc-in-fun-end-hook))
  (call-with-end-breakpoint 'breakpoint-more-conses
                            (lambda (values)
                              (declare (ignore values))
                              (gc))
                            #'assert-breakpoint-conses-kept))

;;; Call FUNCTION with breakpoints at the ends of FUNS. Return its value and
;;; what the hooks saw, in order: the function, its values and its caller.
(defun fun-ends (funs function)
  (let* ((seen nil)
         (breakpoints
           (loop for fun in funs
                 collect (sb-di:make-breakpoint
                          (lambda (frame breakpoint values cookie)
                            (declare (ignore cookie))
                            (push (list (sb-di:debug-fun-name
                                         (sb-di:breakpoint-what breakpoint))
                                        values
                                        (sb-di:debug-fun-name
                                         (sb-di:frame-debug-fun frame)))
                                  seen))
                          fun
                          :kind :fun-end))))
    (mapc #'sb-di:activate-breakpoint breakpoints)
    (let ((value (unwind-protect (funcall function)
                   (mapc #'sb-di:delete-breakpoint breakpoints))))
      (list value (reverse seen)))))

(defun fun-end-debug-fun (name)
  (sb-di:fun-debug-fun (fdefinition name)))

(defun fun-end-one (x) (list x))
(defun fun-end-many (x) (values x x x x x x))
(defun fun-end-tail (x) (fun-end-many (list x)))
(defun fun-end-exit (x) (throw 'fun-end-exit x))

(defun fun-end-stack-use (function)
  (declare (function function))
  (let ((start (sb-sys:sap-int (sb-vm::current-sp)))
        (count 0))
    (dotimes (i 10)
      (when (nth-value 1 (funcall function i))
        (incf count)))
    (list count (- (sb-sys:sap-int (sb-vm::current-sp)) start))))

(with-test (:name (:breakpoint :fun-end :stack-use))
  (loop for (name count) in '((fun-end-one 0) (fun-end-many 10))
        do (destructuring-bind (value seen)
               (fun-ends (list (fun-end-debug-fun name))
                         (lambda () (fun-end-stack-use (fdefinition name))))
             (assert (equal value (list count 0)))
             (assert (= (length seen) 10)))))

(defun fun-end-caller ()
  (multiple-value-list (fun-end-tail 1)))

(with-test (:name (:breakpoint :fun-end :tail-call))
  (let ((values '((1) (1) (1) (1) (1) (1))))
    (assert (equal (fun-ends (mapcar #'fun-end-debug-fun
                                     '(fun-end-tail fun-end-many))
                             #'fun-end-caller)
                   `(,values ((fun-end-many ,values fun-end-caller)
                              (fun-end-tail ,values fun-end-caller)))))))

(defun fun-end-exit-caller ()
  (dotimes (i 3)
    (catch 'fun-end-exit (fun-end-exit i)))
  (car (fun-end-one 1)))

(with-test (:name (:breakpoint :fun-end :non-local-exit))
  (assert (equal (fun-ends (mapcar #'fun-end-debug-fun
                                   '(fun-end-exit fun-end-one))
                           #'fun-end-exit-caller)
                 '(1 ((fun-end-one ((1)) fun-end-exit-caller))))))

(defvar *fun-end-exit*)
(defun fun-end-known-return (x)
  (declare (optimize (debug 2)))
  (labels ((local (n)
             (declare (fixnum n))
             (when (and (= n 0) *fun-end-exit*)
               (throw 'fun-end-exit nil))
             (if (= n 0)
                 (values x 1d0 n)
                 (multiple-value-bind (a b c) (local (1- n))
                   (values a (+ b 1) (- c n))))))
    (declare (notinline local))
    (multiple-value-bind (a b c) (local 2)
      (list a b c))))

(defun fun-end-known-return-caller ()
  (let ((*fun-end-exit* t))
    (catch 'fun-end-exit (fun-end-known-return 1)))
  (let ((*fun-end-exit* nil))
    (fun-end-known-return 2)))

(with-test (:name (:breakpoint :fun-end :known-return))
  (let* ((name '(labels local :in fun-end-known-return))
         (code (sb-kernel:fun-code-header #'fun-end-known-return))
         (debug-fun
           (loop for fun across (sb-di::get-debug-info-fun-map
                                 (sb-kernel:%code-debug-info code))
                 when (and (typep fun 'sb-c::compiled-debug-fun)
                           (equal (sb-c::compiled-debug-fun-name fun) name))
                 return (sb-di::make-compiled-debug-fun fun code))))
    (assert (vectorp (sb-c::compiled-debug-fun-returns
                      (sb-di::compiled-debug-fun-compiler-debug-fun debug-fun))))
    (assert (equal (fun-ends (list debug-fun) #'fun-end-known-return-caller)
                   `((2 3d0 -3)
                     ((,name (2 1d0 0) ,name)
                      (,name (2 2d0 -1) ,name)
                      (,name (2 3d0 -3) fun-end-known-return)))))))

(defun trace-and-fmakunbound-this (x)
  x)

(with-test (:name (trace fmakunbound :bug-667657))
  (trace trace-and-fmakunbound-this)
  (fmakunbound 'trace-and-fmakunbound-this)
  ;; FIXME: this generates a pointless warning that we can't untrace a formerly
  ;; traced function. Function redefinition knows to untrace/re-trace because of
  ;; the setf-fdefn hook. fmakunbound can do something similar - drop the trace.
  (untrace)
  (assert (not (trace))))

(with-test (:name (trace :report nil :smoke))
  (let ((output (with-traced-function (trace-this :report nil)
                  (assert (eq 'ok (trace-this))))))
    (assert (string= output ""))))

(with-test (:name (trace :report nil :print))
  (let ((output (with-traced-function
                    (trace-fact :report nil :print (sb-debug:arg 0))
                  (assert (eq '2 (trace-fact 2))))))
    (assert (string= output (format nil "2~@
                                         1~@
                                         0~%")))))

(defvar *collected-traces*)
(defun custom-trace-report (depth what when frame values)
  (push (list* depth what when (sb-di:frame-p frame) values)
        *collected-traces*))

(with-test (:name (trace :custom-report))
  (let ((*collected-traces* nil))
    (let ((output (with-traced-function (trace-fact :report custom-trace-report)
                    (trace-fact 2))))
      (assert (zerop (length output)))
      (assert (equalp (reverse *collected-traces*)
                      '((0 trace-fact :enter t 2)
                        (1 trace-fact :enter t 1)
                        (2 trace-fact :enter t 0)
                        (2 trace-fact :exit  t 1)
                        (1 trace-fact :exit  t 1)
                        (0 trace-fact :exit  t 2)))))))

(with-test (:name (trace :anonymous))
  (assert (equalp (call-collecting-traces
                   (lambda ()
                     (trace-fact 1))
                   `(:function ,#'trace-fact :condition (plusp (sb-debug:arg 0))))
                  '((0 trace-fact :enter 1)
                    (0 trace-fact :exit 1)))))

(defgeneric trace-gf (x)
  (:method         ((x float))      (+ x (call-next-method)))
  (:method :before ((x float))      'bf)
  (:method :around ((x float))      (call-next-method))
  (:method :after  ((x float))      'af)
  (:method         ((x number))     (+ x (call-next-method)))
  (:method :before ((x number))     'bn)
  (:method :around ((x number))     (call-next-method))
  (:method :after  ((x number))     'an)
  (:method         ((x (eql 21.0))) (call-next-method))
  (:method         (x)              0))

(with-test (:name (trace :all-methods))
  (assert (equal (collecting-traces (trace-gf :methods t)
                   (trace-gf 21.0))
                 '((0 trace-gf :enter 21.0)
                   (1 (method trace-gf :around (float))  :enter 21.0)
                   (2 (method trace-gf :around (number)) :enter 21.0)
                   (3 (sb-pcl::combined-method trace-gf) :enter 21.0)
                   (4 (method trace-gf :before (float))  :enter 21.0)
                   (4 (method trace-gf :before (float))  :exit  bf)
                   (4 (method trace-gf :before (number)) :enter 21.0)
                   (4 (method trace-gf :before (number)) :exit  bn)
                   (4 (method trace-gf ((eql 21.0))) :enter 21.0)
                   (5 (method trace-gf (float))      :enter 21.0)
                   (6 (method trace-gf (number))     :enter 21.0)
                   (7 (method trace-gf (t))          :enter 21.0)
                   (7 (method trace-gf (t))          :exit 0)
                   (6 (method trace-gf (number))     :exit 21.0)
                   (5 (method trace-gf (float))      :exit 42.0)
                   (4 (method trace-gf ((eql 21.0))) :exit 42.0)
                   (4 (method trace-gf :after (number))  :enter 21.0)
                   (4 (method trace-gf :after (number))  :exit  an)
                   (4 (method trace-gf :after (float))   :enter 21.0)
                   (4 (method trace-gf :after (float))   :exit  af)
                   (3 (sb-pcl::combined-method trace-gf) :exit  42.0)
                   (2 (method trace-gf :around (number)) :exit  42.0)
                   (1 (method trace-gf :around (float))  :exit  42.0)
                   (0 trace-gf :exit 42.0)))))

(with-test (:name (trace :methods))
  (assert (equal (collecting-traces ((method trace-gf :after (float))
                                     (method trace-gf :around (number))
                                     (method trace-gf (t)))
                   (trace-gf 42.0))
                 '((0 (method trace-gf :around (number)) :enter 42.0)
                   (1 (method trace-gf (t)) :enter 42.0)
                   (1 (method trace-gf (t)) :exit 0)
                   (1 (method trace-gf :after (float)) :enter 42.0)
                   (1 (method trace-gf :after (float)) :exit af)
                   (0 (method trace-gf :around (number)) :exit 84.0)))))

(with-test (:name (trace :methods :encapsulate nil))
  (assert (equal (collecting-traces (:encapsulate nil
                                     (method trace-gf :after (float))
                                     (method trace-gf :around (number))
                                     (method trace-gf (t)))
                   (trace-gf 42.0))
                 '((0 (sb-pcl::fast-method trace-gf :around (number)) :enter 42.0)
                   (1 (sb-pcl::fast-method trace-gf (t)) :enter "unused argument")
                   (1 (sb-pcl::fast-method trace-gf (t)) :exit 0)
                   (1 (sb-pcl::fast-method trace-gf :after (float)) :enter "unused argument")
                   (1 (sb-pcl::fast-method trace-gf :after (float)) :exit af)
                   (0 (sb-pcl::fast-method trace-gf :around (number)) :exit 84.0)))))

(defparameter *expected-trace-gf-number+t-trace*
  '((0 (method trace-gf :around (number)) :enter 42.0)
    (1 (method trace-gf (t)) :enter 42.0)
    (1 (method trace-gf (t)) :exit 0)
    (0 (method trace-gf :around (number)) :exit 84.0)))

(with-test (:name (trace :methods :untrace-some))
  (assert (equal (collecting-traces ((method trace-gf :after (float))
                                     (method trace-gf :around (number))
                                     (method trace-gf (t)))
                   (untrace (method trace-gf :after (float)))
                   (trace-gf 42.0))
                 *expected-trace-gf-number+t-trace*)))

(with-test (:name (trace :methods :untrace-many))
  (assert (equal (collecting-traces ((method trace-gf :around (number))
                                     (method trace-gf (t))
                                     trace-gf :methods t)
                   (untrace trace-gf)
                   (trace-gf 42.0))
                 *expected-trace-gf-number+t-trace*)))

(with-test (:name (trace :methods :trace-more))
  (assert (equal (collecting-traces ((method trace-gf (t)))
                   (eval '(trace (method trace-gf :around (number))))
                   (trace-gf 42.0))
                 *expected-trace-gf-number+t-trace*)))

(defgeneric (setf trace-gf) (value)
  (:method ((x float)) (call-next-method))
  (:method :before ((x number)) 'before)
  (:method ((x number)) x))

(with-test (:name (trace :setf-methods))
  (assert (equal (collecting-traces ((method (setf trace-gf) (float))
                                     (method (setf trace-gf) (number))
                                     (method (setf trace-gf) :before (number)))
                                    (setf (trace-gf) 42.0))
                 '((0 (method (setf trace-gf) :before (number)) :enter 42.0)
                   (0 (method (setf trace-gf) :before (number)) :exit before)
                   (0 (method (setf trace-gf) (float)) :enter 42.0)
                   (1 (method (setf trace-gf) (number)) :enter 42.0)
                   (1 (method (setf trace-gf) (number)) :exit 42.0)
                   (0 (method (setf trace-gf) (float)) :exit 42.0)))))

(defun global-fact (x)
  (declare (optimize (debug 3))) ; suppress inlining
  (labels ((fact (x)
             (flet ((multiply (x y)
                      (* x y)))
               (if (zerop x)
                   1
                   (multiply x (fact (1- x)))))))
    (fact x)))

(with-test (:name (trace :labels))
  (assert (equal (collecting-traces ((labels fact :in global-fact)
                                     (flet multiply :in global-fact))
                   (global-fact 1))
                 '((0 (labels fact :in global-fact) :enter 1)
                   (1 (labels fact :in global-fact) :enter 0)
                   (1 (labels fact :in global-fact) :exit 1)
                   (1 (flet multiply :in global-fact) :enter 1 1)
                   (1 (flet multiply :in global-fact) :exit 1)
                   (0 (labels fact :in global-fact) :exit 1)))))

(defgeneric gfact (x)
  (:method ((x number))
    (declare (optimize (debug 3))) ; suppress inlining
    (flet ((fact (x) (global-fact x)))
      (fact x))))

(with-test (:name (trace :labels :within-method))
  (assert (equal (collecting-traces ((flet fact :in (method gfact (number))))
                   (gfact 3))
                 '((0 (flet fact :in (method gfact (number))) :enter 3)
                   (0 (flet fact :in (method gfact (number))) :exit 6)))))

(with-test (:name (trace :labels :within-untraced-method))
  (assert (equal (collecting-traces ((method gfact (number))
                                     (flet fact :in (method gfact (number))))
                   (untrace (method gfact (number)))
                   (gfact 3))
                 '((0 (flet fact :in (method gfact (number))) :enter 3)
                   (0 (flet fact :in (method gfact (number))) :exit 6)))))

(defun trace-foo ()
  (declare (optimize (debug 3)))
  (flet ((body () 'original-foo))
    (body)))

(defun call-with-trace-foo-redefined (fn)
  (let ((original (fdefinition 'trace-foo)))
    ;; the local function will be named (FLET BODY) instead of (FLET
    ;; BODY :IN TRACE-FOO) unless we use EVAL here.
    (eval '(defun trace-foo ()
            (declare (optimize (debug 3)))
            (flet ((body () 'redefined-foo))
              (body))))
    (unwind-protect
         (funcall fn)
      (setf (fdefinition 'trace-foo) original))))

(with-test (:name (trace :labels :redefined))
  (assert (equal (collecting-traces ((flet body :in trace-foo))
                   (trace-foo)
                   (call-with-trace-foo-redefined 'trace-foo))
                 '((0 (flet body :in trace-foo) :enter)
                   (0 (flet body :in trace-foo) :exit original-foo)
                   (0 (flet body :in trace-foo) :enter)
                   (0 (flet body :in trace-foo) :exit redefined-foo)))))

(defmethod trace-foo-gf ()
  (declare (optimize (debug 3)))
  (flet ((body () 'original-foo))
    (body)))

(defun call-with-trace-foo-gf-redefined (fn)
  ;; using ADD-METHOD and REMOVE-METHOD yields outdated DEBUG-FUN
  ;; info, so work around that using EVAL.
  (eval '(defmethod trace-foo-gf ()
          (declare (optimize (debug 3)))
          (flet ((body () 'redefined-foo))
            (body))))
  (unwind-protect
       (funcall fn)
    (eval '(defmethod trace-foo-gf ()
            (declare (optimize (debug 3)))
            (flet ((body () 'original-foo))
              (body))))))

(with-test (:name (trace :labels :redefined-method))
  (assert (equal (collecting-traces ((flet body :in (method trace-foo-gf ())))
                   (trace-foo-gf)
                   (call-with-trace-foo-gf-redefined 'trace-foo-gf))
                 '((0 (flet body :in (method trace-foo-gf ())) :enter)
                   (0 (flet body :in (method trace-foo-gf ())) :exit original-foo)
                   (0 (flet body :in (method trace-foo-gf ())) :enter)
                   (0 (flet body :in (method trace-foo-gf ())) :exit redefined-foo)))))

(defun fn-with-cmac (x) x)

(define-compiler-macro fn-with-cmac (x)
  (declare (ignore x) (optimize (debug 3))) ; suppress flet inlining
  (flet ((body () 42))
    (body)))

(with-test (:name (trace :compiler-macro))
  (assert (equal (collecting-traces ((compiler-macro fn-with-cmac))
                   (compile nil '(lambda () (fn-with-cmac 0))))
                 '((0 (compiler-macro fn-with-cmac) :enter (fn-with-cmac 0) "unused argument")
                   (0 (compiler-macro fn-with-cmac) :exit 42)))))

(with-test (:name (trace :flet :within-compiler-macro))
  (assert (equal (collecting-traces ((flet body :in (compiler-macro fn-with-cmac)))
                   (compile nil '(lambda () (fn-with-cmac 0))))
                 '((0 (flet body :in (compiler-macro fn-with-cmac)) :enter)
                   (0 (flet body :in (compiler-macro fn-with-cmac)) :exit 42)))))

(defun fn-known-values-return (x)
  (flet ((g (x)
           x))
    (g x)
    (g x)
    (g x)))

(with-test (:name (trace :flet :known-values-return))
  (assert (equal (collecting-traces ((flet g :in fn-known-values-return))
                   (fn-known-values-return 9))
                 '((0 (flet g :in fn-known-values-return) :enter 9)
                   (0 (flet g :in fn-known-values-return) :exit 9)
                   (0 (flet g :in fn-known-values-return) :enter 9)
                   (0 (flet g :in fn-known-values-return) :exit 9)
                   (0 (flet g :in fn-known-values-return) :enter 9)
                   (0 (flet g :in fn-known-values-return) :exit 9)))))

(defun fn-known-values-return-multiple (x)
  (flet ((g (x)
           (values x x x x x x x)))
    (g x)
    (g x)
    (g x)))

(with-test (:name (trace :flet :known-values-return-multiple))
  (assert
   (equal
    (collecting-traces ((flet g :in fn-known-values-return-multiple))
      (fn-known-values-return-multiple 9))
    '((0 (flet g :in fn-known-values-return-multiple) :enter 9)
      (0 (flet g :in fn-known-values-return-multiple) :exit 9 9 9 9 9 9 9)
      (0 (flet g :in fn-known-values-return-multiple) :enter 9)
      (0 (flet g :in fn-known-values-return-multiple) :exit 9 9 9 9 9 9 9)
      (0 (flet g :in fn-known-values-return-multiple) :enter 9)
      (0 (flet g :in fn-known-values-return-multiple) :exit 9 9 9 9 9 9 9)))))

(with-test (:name (trace :flet :within-compiler-macro))
  (assert (equal (collecting-traces ((flet body :in (compiler-macro fn-with-cmac)))
                                    (compile nil '(lambda () (fn-with-cmac 0))))
                 '((0 (flet body :in (compiler-macro fn-with-cmac)) :enter)
                   (0 (flet body :in (compiler-macro fn-with-cmac)) :exit 42)))))

(defun call-with-compiler-macro-redefined (fn)
  (eval `(define-compiler-macro fn-with-cmac (x)
           (declare (ignore x) (optimize (debug 3)))
           (flet ((body () ''redefined))
             (body))))
  (unwind-protect
       (funcall fn)
    (eval `(define-compiler-macro fn-with-cmac (x)
             (declare (ignore x) (optimize (debug 3)))
             (flet ((body () 42))
               (body))))))

(with-test (:name (trace :compiler-macro :redefined))
  (assert (equal (collecting-traces ((compiler-macro fn-with-cmac)
                                     (flet body :in (compiler-macro fn-with-cmac)))
                   (compile nil '(lambda () (fn-with-cmac 0)))
                   (call-with-compiler-macro-redefined
                    (lambda () (compile nil '(lambda () (fn-with-cmac 0))))))
                 '((0 (compiler-macro fn-with-cmac) :enter (fn-with-cmac 0) "unused argument")
                   (1 (flet body :in (compiler-macro fn-with-cmac)) :enter)
                   (1 (flet body :in (compiler-macro fn-with-cmac)) :exit 42)
                   (0 (compiler-macro fn-with-cmac) :exit 42)
                   (0 (compiler-macro fn-with-cmac) :enter (fn-with-cmac 0) "unused argument")
                   (1 (flet body :in (compiler-macro fn-with-cmac)) :enter)
                   (1 (flet body :in (compiler-macro fn-with-cmac)) :exit 'redefined)
                   (0 (compiler-macro fn-with-cmac) :exit 'redefined)))))

(defun throw-foo ()
  (throw 'foo 42))

(defun catch-foo ()
  (catch 'foo (throw-foo)))

(with-test (:name (trace :non-local-exit))
  (assert (equal (collecting-traces (throw-foo)
                   (catch-foo))
                 '((0 throw-foo :enter)
                   (0 throw-foo :non-local-exit)))))

(with-test (:name (trace :non-local-exit :standard-report))
  (let ((output (with-traced-function (throw-foo)
                  (catch-foo))))
    (assert (search "exited non-locally" output))))

(defun trace-inner-function (x)
  x)

(defun trace-outer-function (x)
  (declare (optimize (debug 3))) ; avoid tail call optimization
  (trace-inner-function x))

(defun test-trace-inner-function (&key encapsulate)
  (assert (equal (let ((sb-debug:*trace-encapsulate-default* encapsulate))
                   (collecting-traces (trace-inner-function
                                       :wherein trace-outer-function)
                     (trace-outer-function 'outer-value)
                     (trace-inner-function 'inner-value)))
                 '((0 trace-inner-function :enter outer-value)
                   (0 trace-inner-function :exit outer-value)))))

(with-test (:name (trace :wherein :encapsulate t))
  (test-trace-inner-function :encapsulate t))

(with-test (:name (trace :wherein :encapsulate nil))
  (test-trace-inner-function :encapsulate nil))

(defun test-trace-fact-wherein (&key encapsulate)
  (assert (equal (let ((sb-debug:*trace-encapsulate-default* encapsulate))
                   (collecting-traces (trace-fact :wherein trace-fact)
                     (trace-fact 1)))
                 '((0 trace-fact :enter 0)
                   (0 trace-fact :exit 1)))))

(with-test (:name (trace :wherein :recursive :encapsulate t))
  (test-trace-fact-wherein :encapsulate t))

(with-test (:name (trace :wherein :recursive :encapsulate nil))
  (test-trace-fact-wherein :encapsulate nil))

(defmacro macro-fact (x)
  (labels ((fact (x) (if (zerop x) 1 (* x (fact (1- x))))))
    (fact x)))

(with-test (:name (trace :macro))
  (assert (equal (collecting-traces (macro-fact)
                   (macroexpand-1 '(macro-fact 3)))
                 '((0 macro-fact :enter (macro-fact 3) "unused argument")
                   (0 macro-fact :exit 6)))))

(with-test (:name (trace :labels :within-macro))
  (assert (equal (collecting-traces ((labels fact :in macro-fact))
                   (macroexpand-1 '(macro-fact 0)))
                 '((0 (labels fact :in macro-fact) :enter 0)
                   (0 (labels fact :in macro-fact) :exit 1)))))

(defun call-with-macro-fact-redefined (fn)
  (handler-bind ((sb-kernel:redefinition-with-defmacro #'muffle-warning))
    (eval `(defmacro macro-fact (x)
             (declare (ignore x) (optimize (debug 3)))
             (labels ((fact () 'redefined)) (fact))))
    (unwind-protect
         (funcall fn)
      (eval `(defmacro macro-fact (x)
               (labels ((fact (x) (if (zerop x) 1 (* x (fact (1- x))))))
                 (fact x)))))))

(with-test (:name (trace :macro :redefined))
  (assert (equal (collecting-traces (macro-fact
                                     (labels fact :in macro-fact))
                   (macroexpand-1 '(macro-fact 0))
                   (call-with-macro-fact-redefined
                    (lambda () (macroexpand-1 '(macro-fact 0)))))
                 '((0 macro-fact :enter (macro-fact 0) "unused argument")
                   (1 (labels fact :in macro-fact) :enter 0)
                   (1 (labels fact :in macro-fact) :exit 1) (0 macro-fact :exit 1)
                   (0 macro-fact :enter (macro-fact 0) "unused argument")
                   (1 (labels fact :in macro-fact) :enter)
                   (1 (labels fact :in macro-fact) :exit redefined)
                   (0 macro-fact :exit redefined)))))

(defun (cas trace-cas) (old new x)
  (declare (optimize (debug 3)))
  (flet (((cas body) (o n)
           (+ o n x)))
    (cas (body) old new)))

(with-test (:name (trace :cas))
  (assert (equal (collecting-traces ((cas trace-cas)
                                     (flet (cas body) :in (cas trace-cas)))
                   (cas (trace-cas 1) 21 20))
                 '((0 (cas trace-cas) :enter 21 20 1)
                   (1 (flet (cas body) :in (cas trace-cas)) :enter 21 20)
                   (1 (flet (cas body) :in (cas trace-cas)) :exit 42)
                   (0 (cas trace-cas) :exit 42)))))

(defmethod (cas trace-cas-gf) (old new x)
  (declare (optimize (debug 3)))
  (flet (((cas body) (o n)
           (+ o n x)))
    (cas (body) old new)))

(with-test (:name (trace :cas :generic))
  (assert (equal (collecting-traces ((method (cas trace-cas-gf) (t t t))
                                     (flet (cas body) :in (method (cas trace-cas-gf) (t t t))))
                   (cas (trace-cas-gf 1) 21 20))
                 '((0 (method (cas trace-cas-gf) (t t t)) :enter 21 20 1)
                   (1 (flet (cas body) :in (method (cas trace-cas-gf) (t t t))) :enter 21 20)
                   (1 (flet (cas body) :in (method (cas trace-cas-gf) (t t t))) :exit 42)
                   (0 (method (cas trace-cas-gf) (t t t)) :exit 42)))))

(defun (setf trace-setf) (value x)
  (declare (optimize (debug 3)))
  (flet (((setf body) (value)
           (+ value x)))
    (setf (body) value)))

(with-test (:name (trace :setf))
  (assert (equal (collecting-traces ((setf trace-setf)
                                     (flet (setf body) :in (setf trace-setf)))
                   (setf (trace-setf 11) 31))
                 '((0 (setf trace-setf) :enter 31 11)
                   (1 (flet (setf body) :in (setf trace-setf)) :enter 31)
                   (1 (flet (setf body) :in (setf trace-setf)) :exit 42)
                   (0 (setf trace-setf) :exit 42)))))

(with-test (:name :bug-414)
  (handler-bind ((warning #'error))
    (with-scratch-file (output "fasl")
      (load (compile-file "bug-414.lisp" :output-file output
                                         :verbose nil :print nil)))
    (with-output-to-string (s)
      (disassemble 'bug-414 :stream s))))

;; A known function can be stored as a code constant in lieu of the
;; usual mode of storing an #<fdefn> and looking up the function from it.
;; One such usage occurs with TAIL-CALL-VARIABLE (e.g. via APPLY).
;; Show that declaring the function locally notinline uses the #<fdefn>
;; by first compiling a call that would have elided the #<fdefn>
;; and then TRACE.
;; XXX: what purpose has the JUNK argument?
(defun test-compile-then-load (filename junk)
  (declare (notinline compile-file load))
  (with-scratch-file (output "fasl")
    (apply 'load (apply 'compile-file filename :output-file output junk)
           junk)))
(compile 'test-compile-then-load)
(with-test (:name :traceable-known-fun)
  (let ((s (make-string-output-stream)))
    (trace compile-file load)
    (let ((*trace-output* s))
      (test-compile-then-load "bug-414.lisp" nil))
    (untrace)
    (assert (>= (count #\Newline (get-output-stream-string s)) 4))))

(with-test (:name :bug-310175)
  ;; KLUDGE: Not all DX-enabled platforms DX CONS, and the compiler
  ;; transforms two-arg-LIST* (and one-arg-LIST) to CONS.  Therefore,
  ;; use two-arg-LIST, which should get through to VOP LIST, and thus
  ;; stack-allocate on a predictable set of machines.
  (let ((dx-arg (list t t)))
    (declare (dynamic-extent dx-arg))
    (flet ((dx-arg-backtrace (x)
             (declare (optimize (debug 2)))
             (prog1 (sb-debug:list-backtrace :count 10)
               (assert (sb-debug::stack-allocated-p x)))))
      (declare (notinline dx-arg-backtrace))
      (assert (member-if (lambda (frame)
                           (and (consp frame)
                                (consp (car frame))
                                (equal '(flet dx-arg-backtrace :in) (butlast (car frame)))
                                (notany #'sb-debug::stack-allocated-p (cdr frame))))
                         (dx-arg-backtrace dx-arg))))))

(with-test (:name :bug-795245)
  (assert
   (eq :ok
       (catch 'done
         (handler-bind
             ((error (lambda (e)
                       (declare (ignore e))
                       (handler-case
                           (sb-debug:print-backtrace :count 100
                                                     :stream (make-broadcast-stream))
                         (error ()
                           (throw 'done :error))
                         (:no-error ()
                           (throw 'done :ok))))))
           (apply '/= nil 1 2 nil))))))

;;;; test infinite error protection

(defmacro nest-errors (n-levels error-form)
  (if (< 0 n-levels)
      `(handler-bind ((error (lambda (condition)
                               (declare (ignore condition))
                               ,error-form)))
        (nest-errors ,(1- n-levels) ,error-form))
      error-form))

(defun erroring-debugger-hook (condition old-debugger-hook)
  (let ((*debugger-hook* old-debugger-hook))
    (format t "recursive condition: ~A~%" condition) (force-output)
    (error "recursive condition: ~A" condition)))

(defun test-infinite-error-protection ()
  ;; after 50 successful throws to SB-IMPL::TOPLEVEL-CATCHER sbcl used
  ;; to halt, it produces so much garbage that's hard to suppress that
  ;; it is tested only once
  (write-line "--HARMLESS BUT ALARMING BACKTRACE COMING UP--")
  (let ((*debugger-hook* #'erroring-debugger-hook))
    (loop repeat 1 do
          (let ((error-counter 0)
                (*terminal-io* (make-broadcast-stream)))
            (assert
             (not (eq
                   :normal-exit
                   (catch 'sb-impl::toplevel-catcher
                     (nest-errors 20 (error "infinite error ~s"
                                            (incf error-counter)))
                     :normal-exit)))))))
  (write-line "--END OF H-B-A-B--"))

;;; *debugger-hook* is now cleared after trying to enter the debugger
;;; *once in ERROR-ERROR, breaking these tests.
(with-test (:name :infinite-error-protection
            :skipped-on :sbcl)
  (enable-debugger)
  (test-infinite-error-protection))

(with-test (:name (:infinite-error-protection :thread)
            :skipped-on (or :sbcl (not :sb-thread)))
  (enable-debugger)
  (let ((thread (sb-thread:make-thread #'test-infinite-error-protection)))
    (loop while (sb-thread:thread-alive-p thread))))

;; unconditional, in case either previous left it enabled
(disable-debugger)

;;;; test some limitations of MAKE-LISP-OBJ

;;; Older GENCGC systems had a bug in the pointer validation used by
;;; MAKE-LISP-OBJ that made SIMPLE-FUN objects always fail to
;;; validate.
(with-test (:name (:make-lisp-obj :simple-funs))
  (sb-sys:without-gcing
    (assert (eq #'identity
                (sb-kernel:make-lisp-obj
                 (sb-kernel:get-lisp-obj-address
                  #'identity))))))

;;; Older CHENEYGC systems didn't perform any real pointer validity
;;; checks beyond "is this pointer to somewhere in heap space".
(with-test (:name (:make-lisp-obj :pointer-validation))
  ;; Fun and games: We need to test MAKE-LISP-OBJ with a known-bogus
  ;; address, but we also need the GC to not pitch a fit if it sees an
  ;; object with said bogus address.  Thus, construct our known-bogus
  ;; object within an area of unboxed storage (a vector) in static
  ;; space.  We'll make it a simple object, (CONS 0 0), which has an
  ;; in-memory representation of two consecutive zero words.  We
  ;; allocate a three-word vector so that we can guarantee a
  ;; double-word aligned double-word of zeros no matter what happens
  ;; with the vector-data-offset (currently double-word aligned).
  (let* ((memory (sb-int:make-static-vector 3 :element-type `(unsigned-byte ,sb-vm:n-word-bits)
                                            :initial-element 0))
         (vector-data-address (sb-sys:sap-int (sb-kernel::vector-sap memory)))
         (object-base-address (logandc2 (+ vector-data-address sb-vm:lowtag-mask) sb-vm:lowtag-mask))
         (object-tagged-address (+ object-base-address sb-vm:list-pointer-lowtag)))
    (multiple-value-bind (object valid-p)
        (sb-kernel:make-lisp-obj object-tagged-address nil)
      (declare (ignore object))
      (assert (not valid-p)))))

;; A hack to get around non-buffering input io with string streams.
(defvar *ok-p*)

(defun test-debugger (control form &rest targets)
  (let ((out (make-string-output-stream))
        (oops t)
        (*ok-p* nil))
    (tagbody
       (unwind-protect
            (progn
              (with-simple-restart (debugger-test-done! "Debugger Test Done!")
                (let* ((*debug-io* (make-two-way-stream
                                    (make-string-input-stream control)
                                    (make-broadcast-stream out #+nil *standard-output*)))
                       ;; Initial announcement goes to *ERROR-OUTPUT*
                       (*error-output* *debug-io*)
                       (*invoke-debugger-hook* nil))
                  (handler-bind ((error #'invoke-debugger))
                    (eval form))))
              (setf oops nil))
         (when oops
           (when *ok-p*
             (go :continue))
           (error "Uncontrolled unwind from debugger test.")))
       ;; For sanity's sake this is outside the *debug-io* rebinding -- otherwise
       ;; it could swallow our asserts!
       :continue
       (with-input-from-string (s (get-output-stream-string out))
         (loop for line = (read-line s nil)
               while line
               do (assert targets nil "Line = ~a" line)
                  #+nil
                  (format *error-output* "Got: ~A~%" line)
                  (let ((match (pop targets)))
                    (if (eq '* match)
                        ;; Whatever, till the next line matches.
                        (let ((text (pop targets)))
                          #+nil
                          (format *error-output* "Looking for: ~A~%" text)
                          (unless (search text line)
                            (push text targets)
                            (push match targets)))
                        (unless (search match line)
                          (format *error-output* "~&Wanted: ~S~%   Got: ~S~%" match line)
                          (setf oops t)))))))
    ;; Check that we saw everything we wanted
    (when targets
      (error "Missed: ~S" targets))
    (assert (or (not oops) *ok-p*))))

(with-test (:name (:debugger :source 1))
  (test-debugger
   "d
    source 0
    debugger-test-done!"
   `(progn
      (defun this-will-break (x)
               (declare (optimize debug))
               (let* ((y (- x x))
                      (z (/ x y)))
                 (+ x z)))
      (this-will-break 1))
   '*
   "debugger invoked"
   '*
   "DIVISION-BY-ZERO"
   "Operation was (/ 1 0)"
   '*
   "INTEGER-/-INTEGER"
   "(THIS-WILL-BREAK 1)"
   "1]"
   "(/ X Y)"
   "1]"))

(with-test (:name (:debugger :source 2))
  (test-debugger
   "d
    source 0
    debugger-test-done!"
   `(locally (declare (optimize (speed 0) (safety 3) (debug 3)))
      (let ((f #'(lambda (x cont)
                   (print x (make-broadcast-stream))
                   (if (zerop x)
                       (error "~%foo")
                       (funcall cont (1- x) cont)))))
        (funcall f 10 f)))
   '*
   "debugger"
   '*
   "foo"
   '*
   "source: (ERROR \"~%foo\")"
   '*
   "(LAMBDA (X CONT)"
   '*
   "(FUNCALL CONT (1- X) CONT)"
   "1]"))

(with-test (:name (:debugger :bogus-debug-fun :source))
  (test-debugger
   "d
    debugger-test-done!"
   `(let ()
      (#.(gensym)))
   '*
   "undefined function"
   '*
   "1]"))

(defun ! (n)
  (declare (optimize debug))
  (if (zerop n)
      1
      (* n (! (1- n)))))

(with-test (:name (:debugger :list-locations)
            :fails-on (or :loongarch64 :riscv :ppc :ppc64 :sparc :mips))
  (test-debugger
   "ll #'!
    debugger-test-done!"
   '(break)
   '*
   "debugger invoked"
   '*
   "0]"
   "0: (DEFUN ! (N)"
   "     (DECLARE (OPTIMIZE DEBUG))"
   "     (IF (ZEROP N)"
   "        1"
   "        (* N (! (1- N)))))"
   "1-2: (ZEROP N)"
   "3: (* N (! (1- N)))"
   "4-5: (1- N)"
   "6-7: (! (1- N))"
   "8-9: (* N (! (1- N)))"
   "10: (DEFUN ! (N)"
   "      (DECLARE (OPTIMIZE DEBUG))"
   "      (IF (ZEROP N)"
   "          1"
   "          (* N (! (1- N)))))"
   "11: (IF (ZEROP N)"
   "        1"
   "        (* N (! (1- N))))"
   "0]"))

(with-test (:name (:debugger :breakpoint-and-step))
  (test-debugger
   "ll #'!
    br #.(progn (setq *ok-p* t) 3)"
   '(break)
   '*
   "debugger invoked"
   '*
   "(* N (! (1- N)))"
   '*
   "(* N (! (1- N)))"
   '*
   "(* N (! (1- N)))"
   '*
   "(* N (! (1- N)))"
   '*
   "1: 3 in !"
   "added"
   "0]")
  (test-debugger
   "step* 1
    step* 1
    step* 1
    step* 1
    debugger-test-done!"
   `(! 10)
   '*
   "*Breakpoint hit*"
   '*
   "(! 10)"
   "   source: (* N (! (1- N)))"
   "0]"
   ""
   "*Step*"
   ;; The generic arithmetic routines are assembly code on the
   ;; x86oids, with no debug fun of their own: neither the call
   ;; display nor the return values appear there.
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-- 10 1)"
   ""
   "(! 10)"
   "   source: (1- N)"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-- 10 1) returned 9."
   ""
   "*Step*"
   ""
   "(! 10)"
   "   source: (1- N)"
   "0]"
   ""
   "*Step*"
   "About to call: (! 9)"
   ""
   "(! 10)"
   "   source: (! (1- N))"
   '*
   "*Breakpoint hit*"
   '*
   "(! 9)"
   "   source: (* N (! (1- N)))"
   "0]"))

(defun step-test-callee (x)
  (declare (optimize debug))
  (+ x 1))

(defun step-test-caller (x)
  (declare (optimize debug))
  (step-test-callee x)
  x)

(with-test (:name (:debugger :step*-call-site-display))
  (test-debugger
   "ll #'step-test-caller
    br #.(progn (setq *ok-p* t) :start)"
   '(break)
   '*
   "debugger invoked"
   '*
   "0]"
   '*
   "0]"
   "2: FUN-START in STEP-TEST-CALLER"
   "added"
   "0]")
  (test-debugger
   "step* 1
    step* 1
    debugger-test-done!"
   '(step-test-caller 5)
   '*
   "*Breakpoint hit*"
   '*
   "(STEP-TEST-CALLER 5)"
   '*
   "0]"
   ""
   "*Step*"
   "About to call: (STEP-TEST-CALLEE 5)"
   ""
   "(STEP-TEST-CALLER 5)"
   "   source: (STEP-TEST-CALLEE X)"
   "0]"
   "The call (STEP-TEST-CALLEE 5) returned 6."
   ""
   "*Step*"
   ""
   "(STEP-TEST-CALLER 5)"
   "   source: (STEP-TEST-CALLEE X)"
   "0]"))

(with-test (:name (:debugger :step-into*-enters-callee))
  (test-debugger
   "ll #'step-test-caller
    br #.(progn (setq *ok-p* t) :start)"
   '(break)
   '*
   "debugger invoked"
   '*
   "0]"
   '*
   "0]"
   "3: FUN-START in STEP-TEST-CALLER"
   "added"
   "0]")
  (test-debugger
   "step* 1
    si
    step* 1
    step* 1
    debugger-test-done!"
   '(step-test-caller 5)
   '*
   "*Breakpoint hit*"
   '*
   "(STEP-TEST-CALLER 5)"
   '*
   "0]"
   ""
   "*Step*"
   "About to call: (STEP-TEST-CALLEE 5)"
   ""
   "(STEP-TEST-CALLER 5)"
   "   source: (STEP-TEST-CALLEE X)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP-TEST-CALLEE 5)"
   "   source: (DEFUN STEP-TEST-CALLEE (X) (DECLARE (OPTIMIZE DEBUG)) (+ X 1))"
   "0]"
   ""
   "*Step"
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-+ 5 1)"
   ""
   "(STEP-TEST-CALLEE 5)"
   "   source: (+ X 1)"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-+ 5 1) returned 6."
   ""
   "*Step*"
   ""
   "(STEP-TEST-CALLEE 5)"
   "  source: (+ X 1)"
   "0]"))

(with-test (:name (:debugger :step-into*-not-at-call-site))
  (test-debugger
   "si
    debugger-test-done!"
   '(break)
   '* "No call to step into"
   '* "0]"))

(defun fib (x)
  (declare (optimize debug))
  (if (< x 2)
      1
      (+ (fib (1- x))
         (fib (- x 2)))))

;; Check that recursive step breakpoints and recursvie
;; :fun-end-breakpoints for showing return values work correctly.
(with-test (:name (:debugger :step*-fib-test))
  (test-debugger
   "step* 1
    si
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    debugger-test-done!"
   '(sb-debug::step* (fib 3))
   '*
   "Stepping the form"
   '*
   "*Step*"
   '*
   "0]"
   ""
   "*Step*"
   "About to tail call: (FIB 3)"
   ""
   "(\"stepping lambda\")"
   "   source: (FIB 3)"
   "0]"
   ""
   "*Step*"
   ""
   "(FIB 3)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   ;; Generic arithmetic goes to assembly routines without a debug
   ;; fun on all backends but arm, arm64 and loongarch64, where the
   ;; generic arithmetic functions are Lisp functions: neither the
   ;; call display nor the return values appear for the routines.
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-< 3 2)"
   ""
   "(FIB 3)"
   "  source: (< X 2)"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-< 3 2) returned NIL."
   ""
   "*Step*"
   ""
   "(FIB 3)"
   "  source: (< X 2)"
   "0]"
   ""
   "*Step*"
   ""
   "(FIB 3)"
   "   source: (+ (FIB (1- X)) (FIB (- X 2)))"
   "0]"
   ""
   "*Step*"
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-- 3 1)"
   ""
   "(FIB 3)"
   "   source: (1- X)"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-- 3 1) returned 2."
   ""
   "*Step*"
   ""
   "(FIB 3)"
   "   source: (1- X)"
   "0]"
   ""
   "*Step*"
   "About to call: (FIB 2)"
   ""
   "(FIB 3)"
   "  source: (FIB (1- X))"
   "0]"
   "The call (FIB 2) returned 2."
   ""
   "*Step*"
   ""
   "(FIB 3)"
   "   source: (FIB (1- X))"
   "0]"
   ""
   "*Step*"
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-- 3 2)"
   ""
   "(FIB 3)"
   "  source: (- X 2)"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-- 3 2) returned 1."
   ""
   "*Step*"
   ""
   "(FIB 3)"
   "   source: (- X 2)"
   "0]"
   ""
   "*Step*"
   "About to call: (FIB 1)"
   ""
   "(FIB 3)"
   "   source: (FIB (- X 2))"
   "0]"
   "The call (FIB 1) returned 1."
   ""
   "*Step*"
   ""
   "(FIB 3)"
   "   source: (FIB (- X 2))"
   "0]"
   ""
   "*Step*"
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-+ 2 1)"
   ""
   "(FIB 3)"
   "   source: (+ (FIB (1- X)) (FIB (- X 2)))"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-+ 2 1) returned 3."
   ""
   "*Step*"
   ""
   "(FIB 3)"
   "   source: (+ (FIB (1- X)) (FIB (- X 2)))"
   "0]"))

;;; Test that stepping over calls correctly displays multiple return
;;; values.
(defun step*-mv-callee ()
  (declare (optimize debug))
  (values 1 2 3))

(defun step*-mv-test ()
  (declare (optimize debug))
  (step*-mv-callee)
  t)

(with-test (:name (:debugger :step*-multiple-values))
  (test-debugger
   "step* 1
    si
    step* 1
    step* 1
    debugger-test-done!"
   '(sb-debug::step* (step*-mv-test))
   '*
   "Stepping the form"
   '*
   "*Step*"
   '*
   "0]"
   ""
   "*Step*"
   "About to tail call: (STEP*-MV-TEST)"
   ""
   "(\"stepping lambda\")"
   "   source: (STEP*-MV-TEST)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP*-MV-TEST)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   "About to call: (STEP*-MV-CALLEE)"
   ""
   "(STEP*-MV-TEST)"
   "   source: (STEP*-MV-CALLEE)"
   "0]"
   "The call (STEP*-MV-CALLEE) returned 1, 2, 3."
   ""
   "*Step*"
   ""
   "(STEP*-MV-TEST)"
   "   source: (STEP*-MV-CALLEE)"
   "0]"))

;;; The arguments beyond those in registers show from the callee's
;;; frame, where the call passes them.
(declaim (notinline step*-stack-args-callee))
(defun step*-stack-args-callee (a b c d e f g h)
  (declare (optimize debug))
  (list a b c d e f g h))

(defun step*-stack-args-test ()
  (declare (optimize debug))
  (step*-stack-args-callee 1 2 3 4 5 6 7 8))

(with-test (:name (:debugger :step*-stack-args))
  (test-debugger
   "step* 1
    si
    step* 1
    step* 1
    debugger-test-done!"
   '(sb-debug::step* (step*-stack-args-test))
   '*
   "About to call: (STEP*-STACK-ARGS-CALLEE 1 2 3 4 5 6 7 8)"
   '*
   "The call (STEP*-STACK-ARGS-CALLEE 1 2 3 4 5 6 7 8) returned (1 2 3 4 5 6 7 8)."
   '*
   "0]"))

;;; Test stepping into a local (FLET) function.
(defun step*-local-fn (x)
  (declare (optimize debug))
  (flet ((add-one (y)
           (declare (optimize debug))
           (+ y 1)))
    (add-one x)))

(with-test (:name (:debugger :step*-local-function)
            :skipped-on (not (or :arm :arm64 :x86 :x86-64 :ppc64)))
  (test-debugger
   "step* 1
    si
    step* 1
    si
    step* 1
    step* 1
    step* 1
    debugger-test-done!"
   '(sb-debug::step* (step*-local-fn 5))
   '*
   "Stepping the form"
   '*
   "*Step*"
   '*
   "0]"
   ""
   "*Step*"
   "About to tail call: (STEP*-LOCAL-FN 5)"
   ""
   "(\"stepping lambda\")"
   "   source: (STEP*-LOCAL-FN 5)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP*-LOCAL-FN 5)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   "About to call: ((FLET ADD-ONE :IN STEP*-LOCAL-FN) 5)"
   ""
   "(STEP*-LOCAL-FN 5)"
   "   source: (ADD-ONE X)"
   "0]"
   ""
   "*Step*"
   ""
   "((FLET ADD-ONE :IN STEP*-LOCAL-FN) 5)"
   "   source: (ADD-ONE (Y) (DECLARE (OPTIMIZE DEBUG)) (+ Y 1))"
   "0]"
   ""
   "*Step*"
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-+ 5 1)"
   ""
   "((FLET ADD-ONE :IN STEP*-LOCAL-FN) 5)"
   "   source: (+ Y 1)"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-+ 5 1) returned 6."
   ""
   "*Step*"
   ""
   "((FLET ADD-ONE :IN STEP*-LOCAL-FN) 5)"
   "   source: (+ Y 1)"
   "0]"
   ""
   "*Step*"
   ""
   "((FLET ADD-ONE :IN STEP*-LOCAL-FN) 5)"
   "   source: (ADD-ONE (Y) (DECLARE (OPTIMIZE DEBUG)) (+ Y 1))"
   "0]"))

;;; The location immediately after a local call returns must have the
;;; :KNOWN-RETURN kind again: the debugger reads variables which are
;;; saved across the call from their save locations at such locations.
;;; At debug 2 the single local call uses the local call convention;
;;; at debug 3 local calls go through the full call machinery and
;;; their returns are :SINGLE-VALUE-RETURN, which the debugger
;;; already treats as a post-call location.
(defun step-known-ret (x)
  (declare (optimize (debug 2)))
  (flet ((bump (y) (1+ y)))
    (let ((v (* x 2)))
      (bump v)
      v)))

(with-test (:name (:debugger :known-return-location))
  (let ((kinds '()))
    (sb-di:do-debug-fun-blocks (block (sb-di:fun-debug-fun #'step-known-ret))
      (when (typep block 'sb-di::compiled-debug-block)
        (dolist (loc (coerce (sb-di::compiled-debug-block-code-locations block)
                             'list))
          (push (sb-di:code-location-kind loc) kinds))))
    (assert (member :known-return kinds))))

(with-test (:name (:debugger :known-return-var))
  ;; With V live across the local call, the stop after (BUMP V)
  ;; returns must read V from its save location: the location has the
  ;; :KNOWN-RETURN kind, and evaluating V there yields the value it
  ;; had before the call, not the call's return value.
  (test-debugger
   "step* 1
    si
    step* 1
    step* 1
    step* 1
    step* 1
    v
    debugger-test-done!"
   '(sb-debug::step* (step-known-ret 10))
   '*
   "Stepping the form"
   '*
   "*Step*"
   '*
   "0]"
   ""
   "*Step*"
   "About to tail call: (STEP-KNOWN-RET 10)"
   ""
   "(\"stepping lambda\")"
   "   source: (STEP-KNOWN-RET 10)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP-KNOWN-RET 10)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-* 10 2)"
   ""
   "(STEP-KNOWN-RET 10)"
   "   source: (* X 2)"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-* 10 2) returned 20."
   ""
   "*Step*"
   ""
   "(STEP-KNOWN-RET 10)"
   "   source: (* X 2)"
   "0]"
   ""
   "*Step*"
   "About to call: ((FLET BUMP :IN STEP-KNOWN-RET) 20)"
   ""
   "(STEP-KNOWN-RET 10)"
   "   source: (BUMP V)"
   "0]"
   "The call ((FLET BUMP :IN STEP-KNOWN-RET) 20) returned no values."
   ""
   "*Step*"
   ""
   "(STEP-KNOWN-RET 10)"
   "   source: (BUMP V)"
   "0]"
   "20"
   "0]"))

;;; The condition protocol of the instrumentation based stepper,
;;; spoken by a *STEPPER-HOOK* consumer: one STEP-FORM-CONDITION per
;;; stepped form, a STEP-VALUES-CONDITION when a stepped over call
;;; returns, and a STEP-FINISHED-CONDITION at the end.
(with-test (:name (:debugger :step-protocol))
  ;; The earlier tests leave their breakpoints on these functions.
  (dolist (info sb-debug::*breakpoints*)
    (sb-di:delete-breakpoint (sb-debug::breakpoint-info-breakpoint info)))
  (setf sb-debug::*breakpoints* nil)
  (let* ((results nil)
         (sb-ext:*stepper-hook*
           (lambda (condition)
             (typecase condition
               (sb-ext:step-form-condition
                (push (list (sb-ext:step-condition-form condition)
                            (sb-ext:step-condition-args condition))
                      results)
                (invoke-restart 'sb-ext:step-into))
               (sb-ext:step-values-condition
                (push (list :values
                            (sb-ext:step-condition-form condition)
                            (sb-ext:step-condition-result condition))
                      results))
               (sb-ext:step-finished-condition
                (push (list :finished) results))))))
    (sb-debug::step* (1+ (step-test-caller 5)))
    (assert (equal
             (reverse results)
             '(("(STEP-TEST-CALLER 5)" (5))
               ("(STEP-TEST-CALLEE X)" (5))
               ("(+ X 1)" :unknown)
               ;; The generic arithmetic is an assembly routine, with
               ;; no debug fun of its own, on the x86oids, ppcs, mips
               ;; and sparc, so its return values are not reported there.
               #-(or x86 x86-64 ppc ppc64 mips sparc) (:values "(+ X 1)" (6))
               (:values "(STEP-TEST-CALLEE X)" (6))
               (:values "(STEP-TEST-CALLER 5)" (5))
               ("(+ (STEP-TEST-CALLER 5) 1)" :unknown)
               #-(or x86 x86-64 ppc ppc64 mips sparc)
               (:values "(+ (STEP-TEST-CALLER 5) 1)" (6))
               (:finished))))))

;;; Test stepping through mutually recursive local functions.
(defun step*-mutual (n)
  (declare (optimize debug))
  (labels ((my-evenp (x)
             (declare (optimize debug))
             (if (zerop x) t (my-oddp (1- x))))
           (my-oddp (x)
             (declare (optimize debug))
             (if (zerop x) nil (my-evenp (1- x)))))
    (my-evenp n)))

(with-test (:name (:debugger :step*-mutual-recursion))
  (test-debugger
   "step* 1
    si
    step* 1
    step* 1
    step* 1
    debugger-test-done!"
   '(sb-debug::step* (step*-mutual 6))
   '*
   "Stepping the form"
   '*
   "*Step*"
   '*
   "0]"
   ""
   "*Step*"
   "About to tail call: (STEP*-MUTUAL 6)"
   ""
   "(\"stepping lambda\")"
   "   source: (STEP*-MUTUAL 6)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP*-MUTUAL 6)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   "About to call: ((LABELS MY-EVENP :IN STEP*-MUTUAL) 6)"
   ""
   "(STEP*-MUTUAL 6)"
   "   source: (MY-EVENP N)"
   "0]"
   "The call ((LABELS MY-EVENP :IN STEP*-MUTUAL) 6) returned T."
   ""
   "*Step*"
   ""
   "(STEP*-MUTUAL 6)"
   "   source: (MY-EVENP N)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP*-MUTUAL 6)"
   "   source:"
   '*
   "0]"))

;;; Combined test: a local function returning multiple values with
;;; MV-CALL.
(defun step*-combined (x)
  (declare (optimize debug))
  (flet ((compute (y)
           (declare (optimize debug))
           (values y (* y 2) (* y 3))))
    (multiple-value-call #'+ (compute x))))

(with-test (:name (:debugger :step*-combined)
            :skipped-on (not (or :arm64 :x86 :x86-64)))
  (test-debugger
   "step* 1
    si
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    debugger-test-done!"
   '(sb-debug::step* (step*-combined 5))
   '*
   "Stepping the form"
   '*
   "*Step*"
   '*
   "0]"
   ""
   "*Step*"
   "About to tail call: (STEP*-COMBINED 5)"
   ""
   "(\"stepping lambda\")"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   ""
   "(STEP*-COMBINED 5)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   "About to call: ((FLET COMPUTE :IN STEP*-COMBINED) 5)"
   ""
   "(STEP*-COMBINED 5)"
   "   source: (COMPUTE X)"
   "0]"
   "The call ((FLET COMPUTE :IN STEP*-COMBINED) 5) returned 5, 10, 15."
   ""
   "*Step*"
   ""
   "(STEP*-COMBINED 5)"
   "   source: (COMPUTE X)"
   "0]"
   ""
   "*Step*"
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-+ 5 10)"
   ""
   "(STEP*-COMBINED 5)"
   "   source: (MULTIPLE-VALUE-CALL #'+ (COMPUTE X))"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-+ 5 10) returned 15."
   ""
   "*Step*"
   ""
   "(STEP*-COMBINED 5)"
   "   source: (MULTIPLE-VALUE-CALL #'+ (COMPUTE X))"
   "0]"
   ""
   "*Step*"
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-+ 15 15)"
   ""
   "(STEP*-COMBINED 5)"
   "   source: (MULTIPLE-VALUE-CALL #'+ (COMPUTE X))"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-+ 15 15) returned 30."
   ""
   "*Step*"
   ""
   "(STEP*-COMBINED 5)"
   "   source: (MULTIPLE-VALUE-CALL #'+ (COMPUTE X))"
   "0]"))

(defun step*-target-fn (z)
  (declare (optimize debug))
  (+ z 100))

(defun step*-caller-of-arg (fn val)
  (declare (optimize debug))
  (funcall fn val))

(with-test (:name (:debugger :step*-funcall-arg)
            :skipped-on (not (or :arm64)))
  (test-debugger
   "step* 1
    si
    step* 1
    si
    step* 1
    step* 1
    step* 1
    debugger-test-done!"
   '(sb-debug::step* (step*-caller-of-arg #'step*-target-fn 20))
   '*
   "0]"
   ""
   "*Step*"
   "About to tail call: (STEP*-CALLER-OF-ARG #<FUNCTION STEP*-TARGET-FN> 20)"
   '*
   "0]"
   ""
   "*Step*"
   ""
   "(STEP*-CALLER-OF-ARG #<FUNCTION STEP*-TARGET-FN> 20)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   "About to call: (STEP*-TARGET-FN 20)"
   ""
   "(STEP*-CALLER-OF-ARG #<FUNCTION STEP*-TARGET-FN> 20)"
   "   source: (FUNCALL FN VAL)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP*-TARGET-FN 20)"
   "   source:"
   '*
   "*Step*"
   #+(or arm arm64 loongarch64 riscv) "About to call: (SB-KERNEL:TWO-ARG-+ 20 100)"
   ""
   "(STEP*-TARGET-FN 20)"
   "  source: (+ Z 100)"
   "0]"
   #+(or arm arm64 loongarch64 riscv) "The call (SB-KERNEL:TWO-ARG-+ 20 100) returned 120."
   ""
   "*Step*"
   ""
   "(STEP*-TARGET-FN 20)"
   "  source: (+ Z 100)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP*-TARGET-FN 20)"
   "  source:"
   "0]"))

;;; Step out of the current frame and continue stepping in the caller.
(defun step-out-inner (x)
  (declare (optimize debug))
  (truncate x 2))

(defun step-out-outer (x)
  (declare (optimize debug))
  (list (step-out-inner x) x))

(with-test (:name (:debugger :step-out*))
  (test-debugger
   "step* 1
    si
    step* 1
    si
    so
    step* 1
    debugger-test-done!"
   '(sb-debug::step* (step-out-outer 30))
   '*
   "0]"
   ""
   "*Step*"
   "About to tail call: (STEP-OUT-OUTER 30)"
   '*
   "0]"
   ""
   "*Step*"
   ""
   "(STEP-OUT-OUTER 30)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   "About to call: (STEP-OUT-INNER 30)"
   ""
   "(STEP-OUT-OUTER 30)"
   "   source: (STEP-OUT-INNER X)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP-OUT-INNER 30)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   ""
   "(STEP-OUT-OUTER 30)"
   "   source: (STEP-OUT-INNER X)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP-OUT-OUTER 30)"
   "   source:"
   '*
   "0]"))

;;; Stepping from the last location of a frame stops in the calling
;;; frame at the return location of the call.
(defun step-last-inner (x)
  (declare (optimize debug))
  (truncate x 2))

(defun step-last-outer (x)
  (declare (optimize debug))
  (list (step-last-inner x) x))

(with-test (:name (:debugger :step-last-location)
            :skipped-on (not (or :arm64 :x86-64)))
  (test-debugger
   "step* 1
    si
    step* 1
    si
    step* 1
    step* 1
    step* 1
    step* 1
    debugger-test-done!"
   '(sb-debug::step* (step-last-outer 30))
   '*
   "0]"
   ""
   "*Step*"
   "About to tail call: (STEP-LAST-OUTER 30)"
   ""
   "(\"stepping lambda\")"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   ""
   "(STEP-LAST-OUTER 30)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   "About to call: (STEP-LAST-INNER 30)"
   ""
   "(STEP-LAST-OUTER 30)"
   "   source: (STEP-LAST-INNER X)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP-LAST-INNER 30)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   "About to call: (TRUNCATE 30 2)"
   ""
   "(STEP-LAST-INNER 30)"
   "   source: (TRUNCATE X 2)"
   "0]"
   "The call (TRUNCATE 30 2) returned 15, 0."
   ""
   "*Step*"
   ""
   "(STEP-LAST-INNER 30)"
   "   source: (TRUNCATE X 2)"
   "0]"
   ""
   "*Step*"
   ""
   "(STEP-LAST-INNER 30)"
   "   source:"
   '*
   "0]"
   ""
   "*Step*"
   ""
   "(STEP-LAST-OUTER 30)"
   "   source: (STEP-LAST-INNER X)"
   "0]"))

(defun step-test-tail-called (x)
  (+ x 1))

(defun step-test-tail-calls (x)
  (step-test-tail-called x))

(with-test (:name (:debugger :step-tail-calls))
  (test-debugger
   "ll #'step-test-tail-calls
    br #.(progn (setq *ok-p* t) :start)"
   '(break)
   '*
   "debugger invoked"
   '*
   "0]"
   '*
   "0]"
   ;; The number of the frame the breakpoint stops in depends on the
   ;; evaluator: the fast interpreter runs a form one frame fewer
   ;; than the simple one.
   #+sb-fasteval
   "1: FUN-START in STEP-TEST-TAIL-CALLS"
   #-sb-fasteval
   "2: FUN-START in STEP-TEST-TAIL-CALLS"
   "added"
   "0]")
  (test-debugger
   "step* 1
    step* 1
    debugger-test-done!"
   '(step-test-tail-calls 5)
   '*
   "*Breakpoint hit*"
   '*
   "(STEP-TEST-TAIL-CALLS 5)"
   '*
   "0]"
   ""
   "*Step*"
   "About to tail call: (STEP-TEST-TAIL-CALLED 5)"
   ""
   "(STEP-TEST-TAIL-CALLS 5)"
   "   source: (STEP-TEST-TAIL-CALLED X)"
   "0]"
   "The tail call (STEP-TEST-TAIL-CALLED 5) returned 6."
   ""
   "*Step*"
   ""
   #+sb-fasteval
   "(SB-INT:EVAL-IN-LEXENV (STEP-TEST-TAIL-CALLS 5)"
   #-sb-fasteval
   "(SB-INT:SIMPLE-EVAL-IN-LEXENV (STEP-TEST-TAIL-CALLS 5)"
   "0]"))

(with-test (:name (disassemble :high-debug-eval))
  (eval `(defun this-will-be-disassembled (x)
           (declare (optimize debug))
           (+ x x)))
  (let* ((oopses (make-string-output-stream))
         (disassembly
           (let ((*error-output* oopses))
             (with-output-to-string (*standard-output*)
               (disassemble 'this-will-be-disassembled)))))
    (with-input-from-string (s disassembly)
      (assert (search "; disassembly for THIS-WILL-BE-DISASSEMBLED"
                      (read-line s))))
    (let ((problems (get-output-stream-string oopses)))
      (unless (zerop (length problems))
        (error problems)))))

(defun this-too-will-be-disasssembled (x)
  (declare (optimize debug))
  (+ x x))

(with-test (:name (disassemble :high-debug-load))
  (let* ((oopses (make-string-output-stream))
         (disassembly
           (let ((*error-output* oopses))
             (with-output-to-string (*standard-output*)
               (disassemble 'this-too-will-be-disasssembled)))))
    (with-input-from-string (s disassembly)
      (assert (equal "; disassembly for THIS-TOO-WILL-BE-DISASSSEMBLED"
                     (read-line s))))
    (let ((problems (get-output-stream-string oopses)))
      (unless (zerop (length problems))
        (error problems)))))

(with-test (:name (:xep-arglist-clean-up :bug-1192929))
  (assert
   (block nil
     (handler-bind ((error (lambda (e)
                             (declare (ignore e))
                             (return (< (length (car (sb-debug:list-backtrace :count 1)))
                                        10)))))
       (funcall (compile nil `(lambda (i) (declare ((mod 65536) i)) i)) nil)))))

;;; bug-1261646

(defun print-backtrace-to-string/debug-print-variable-alist (x)
  (values
   (with-output-to-string (stream)
     (let ((*debug-print-variable-alist* '((*print-length* . 5)
                                           (*print-level* . 3))))
       (sb-debug:print-backtrace :stream stream :count 5)))
   x)) ; Force use of X to prevent flushing

(with-test (:name (:print-frame-call :respect *debug-print-variable-alist*
                   *print-length* :bug-1261646))
  (let* ((printed (print-backtrace-to-string/debug-print-variable-alist
                   (make-array 200 :initial-element 0)))
         (call "(PRINT-BACKTRACE-TO-STRING/DEBUG-PRINT-VARIABLE-ALIST ")
         (position (+ (search call printed) (length call))))
    (assert (eql position (search "#(0 0 0 0 0 ...)" printed :start2 position)))))

(with-test (:name (:print-frame-call :respect *debug-print-variable-alist*
                   *print-level* :bug-1261646))
  (let* ((printed (print-backtrace-to-string/debug-print-variable-alist
                   '(((((1)))))))
         (call "(PRINT-BACKTRACE-TO-STRING/DEBUG-PRINT-VARIABLE-ALIST ")
         (position (+ (search call printed) (length call))))
    (assert (eql position (search "((#))" printed :start2 position)))))


(defvar *x* nil)
(defun foo (a) a)

(with-test (:name :trace-debug-arg)
  (trace foo :print-after (setf *x* (sb-debug:arg 0)))
  (foo 1)
  (assert (eql *x* 1))

  (trace foo :print (setf *x* (sb-debug:arg 0)))
  (foo 2)
  (assert (eql *x* 2))

  (trace foo :condition (eql (setf *x* (sb-debug:arg 0)) 0))
  (foo 3)
  (assert (eql *x* 3))

  (trace foo :condition-after (setf *x* (sb-debug:arg 0)))
  (foo 4)
  (assert (eql *x* 4))

  (trace foo :break (and (setf *x* (sb-debug:arg 0)) nil))
  (foo 5)
  (assert (eql *x* 5))

  (trace foo :break-all (and (setf *x* (sb-debug:arg 0)) nil))
  (foo 6)
  (assert (eql *x* 6))
  (trace foo :break-after (and (setf *x* (sb-debug:arg 0)) nil))
  (foo 7))

(defun frobbleize (arg) (declare (ignore arg)) (sb-debug:list-backtrace) 'win)
(defmethod low-debug-method ((self t))
  (declare (optimize (debug 0)))
  (frobbleize 'me) ; make this not a tail call, so it remains on stack
  5)
(with-test (:name :clean-fast-method-frame-lossage)
  (low-debug-method 42)) ; no need to assert. it either crashes or doesn't

(defun return-65535 ()
  65535)

(with-test (:name :indirect-closure-values)
  (let ((count 0))
    (block nil
      (handler-bind ((error (lambda (c)
                              (declare (ignore c))
                              (sb-debug:map-backtrace
                               (lambda (frame)
                                 (let ((sb-debug::*current-frame* frame)
                                       (name (sb-debug::frame-call frame)))
                                   (when (or (equal name "test")
                                             (and (consp name)
                                                  (or (eql (search '(labels f1) name) 0)
                                                      (eql (search '(labels f2) name) 0))))
                                     (incf count)
                                     (assert (eql (var 'a) 2))))))
                              (return))))
        (funcall
         (compile nil
                  `(lambda ()
                     (declare (optimize debug)
                              (sb-c::lambda-debug-name "test"))
                     (let ((a 1))
                       (labels
                           ((f1 ()
                              (incf a)
                              (signal 'error))
                            (f2 ()
                              (f1)))
                         (f2))))))))
    (assert (= count 3)))
  (let ((count 0))
    (block nil
      (handler-bind ((error (lambda (c)
                              (declare (ignore c))
                              (sb-debug:map-backtrace
                               (lambda (frame)
                                 (let ((sb-debug::*current-frame* frame)
                                       (name (sb-debug::frame-call frame)))
                                   (print name)

                                   (when (or (equal name "test")
                                             (and (consp name)
                                                  (eql (search '(labels f1) name) 0)))
                                     (incf count)
                                     (assert (eql (var 'a) 2))))))
                              (return))))
        (funcall
         (compile nil
                  `(lambda ()
                     (declare (sb-c::lambda-debug-name "test"))
                     (declare (optimize (debug 2)))
                     (let ((a 1))
                       (labels
                           ((f1 ()
                              (incf a)
                              (signal 'error)
                              2)
                            (f2 ()
                              (f1)))
                         (f2))))))))
    (assert (= count 1))))

(with-test (:name :indirect-closure-values.2)
  (let ((count 0))
    (block nil
      (handler-bind ((error (lambda (c)
                              (declare (ignore c))
                              (sb-debug:map-backtrace
                               (lambda (frame)
                                 (let ((sb-debug::*current-frame* frame)
                                       (name (sb-debug::frame-call frame)))
                                   (when (or (equal name "test")
                                             (and (consp name)
                                                  (or (eql (search '(labels f1) name) 0)
                                                      (eql (search '(labels f2) name) 0))))
                                     (incf count)
                                     (assert (eql (var 'a) 65535))))))
                              (return))))
        (funcall
         (compile nil
                  `(lambda ()
                     (declare (optimize debug)
                              (sb-c::lambda-debug-name "test"))
                     (let ((a (return-65535)))
                       (declare ((unsigned-byte 16) a))
                       (labels
                           ((f1 ()
                              (incf a)
                              (signal 'error))
                            (f2 ()
                              (f1)))
                         (f2))))))))
    (assert (= count 3))))

(with-test (:name :indirect-closure-values.crash)
  (block nil
    (handler-bind ((error (lambda (c)
                            (declare (ignore c))
                            (sb-debug:map-backtrace
                             (lambda (frame)
                               (let ((name (sb-debug::frame-call frame))
                                     (location (sb-di:frame-code-location frame))
                                     (d-fun (sb-di:frame-debug-fun frame)))
                                 (when (equal name "test")
                                   (assert (sb-di:debug-var-info-available d-fun))
                                   (dolist (v (sb-di:ambiguous-debug-vars d-fun ""))
                                     (assert (not (sb-debug::var-valid-in-frame-p v location frame))))
                                   (return))))))))
      (funcall
       (compile nil
                `(lambda ()
                   (declare (optimize debug safety)
                            (sb-c::lambda-debug-name "test"))
                   (signal 'error)
                   (let ((protos '()))
                     (mapcar (lambda (x)
                               (print x))
                             protos))))))))

(with-test (:name :non-tail-self-call-bad-variables)
  (let ((count 0))
    (block nil
      (handler-bind ((error (lambda (c)
                              (declare (ignore c))
                              (sb-debug:map-backtrace
                               (lambda (frame)
                                 (let ((sb-debug::*current-frame* frame))
                                   (multiple-value-bind (name args)
                                       (sb-debug::frame-call frame)
                                     (when (equal name "test")
                                       (assert (or (null args)
                                                   (equal args '(nil))))
                                       (incf count))))))
                              (return))))
        (funcall
         (compile nil `(lambda (&optional x)
                         (declare (optimize sb-c::recognize-self-calls)
                                  (sb-c::lambda-debug-name "test"))
                         (signal 'error :format-control "~a" :format-arguments (list x))
                         (test 1)
                         1)))))
    (assert (= count 1))))

(with-test (:name :local-tail-call-variables)
  (let ((count 0))
    (block nil
      (handler-bind ((error (lambda (c)
                              (declare (ignore c))
                              (sb-debug:map-backtrace
                               (lambda (frame)
                                 (let ((sb-debug::*current-frame* frame))
                                   (multiple-value-bind (name args)
                                       (sb-debug::frame-call frame)
                                     (when (equal name "test")
                                       (assert (equal args '(error)))
                                       (incf count))))))
                              (return))))
        (funcall
         (compile nil `(lambda (x)
                         (declare (sb-c::lambda-debug-name "test"))
                         (signal x)
                         ;; If :local-tail-call fails, this will fail
                         ;; too, because there's no jump between
                         ;; SIGNAL and the call to TAIL and it will
                         ;; show (flet tail) in the backtrace.
                         (flet ((tail ()))
                           (declare (notinline tail))
                           (tail))))
         'error)))
    (assert (= count 1))))

(with-test (:name :variables-surrounding-inlined-code)
  (let ((count 0))
    (block nil
      (handler-bind ((error (lambda (c)
                              (declare (ignore c))
                              (sb-debug:map-backtrace
                               (lambda (frame)
                                 (let ((sb-debug::*current-frame* frame))
                                   (multiple-value-bind (name)
                                       (sb-debug::frame-call frame)
                                     (when (equal name "test")
                                       (assert (equal (sb-debug:var 'l) '(1 2 3)))
                                       (incf count))))))
                              (return))))
        (funcall
         (compile nil `(lambda (a i)
                         (declare (optimize (debug 3))
                                  (sb-c::lambda-debug-name "test"))
                         (let ((l (list 1 2 3)))
                           (aref a i)
                           l)))
         #(1) 2)))
    (assert (= count 1))))

(with-test (:name :variables-surrounding-inlined-code.2)
  (let ((count 0))
    (block nil
      (handler-bind ((error (lambda (c)
                              (declare (ignore c))
                              (sb-debug:map-backtrace
                               (lambda (frame)
                                 (let ((sb-debug::*current-frame* frame))
                                   (multiple-value-bind (name)
                                       (sb-debug::frame-call frame)
                                     (when (equal name "test")
                                       (assert (equal (sb-debug:var 'l) '(1 2 3)))
                                       (incf count))))))
                              (return))))
        (funcall
         (compile nil `(lambda (c)
                         (declare (optimize (debug 3))
                                  (sb-c::lambda-debug-name "test"))
                         (let ((l (list 1 2 3)))
                           (map 'list #'signal c)
                           l)))
         '(error))))
    (assert (= count 1))))

(with-test (:name :properly-tagged-p-internal)
  ;; Pick a code component that has a ton of restarts.
  (let* ((code (sb-kernel:fun-code-header #'sb-impl::update-package-with-variance))
         (n (sb-kernel:code-n-entries code)))
    (sb-sys:with-pinned-objects (code)
      (let* ((base (logandc2 (sb-kernel:get-lisp-obj-address code)
                             sb-vm:lowtag-mask))
             (limit (+ base (sb-ext:primitive-object-size code))))
        (flet ((properly-tagged-p (ptr)
                 (eql (alien-funcall (extern-alien "properly_tagged_p_internal"
                                                   (function int unsigned unsigned))
                                     ptr base)
                      1)))
          (assert (= (loop for ptr from (+ base (* 2 sb-vm:n-word-bytes))
                           below limit count (properly-tagged-p ptr))
                     n))
          ;; Verify that the binary search algorithm for simple-fun-index works.
          (let ((count 0))
            (loop for ptr from base below limit
                  do
               (let ((index (alien-funcall
                             (extern-alien "simple_fun_index"
                                           (function int unsigned unsigned))
                             base ptr)))
                 (unless (eql index -1)
                   (let ((tagged-fun (logior ptr sb-vm:fun-pointer-lowtag)))
                     (assert (properly-tagged-p tagged-fun))
                     (incf count)
                     #+nil
                     (format t "~x -> ~d (~a)~%"
                             ptr index (sb-kernel:make-lisp-obj tagged-fun))))))
            (assert (= count n))))))))

(with-test (:name :repeatable-fasl)
  (with-scratch-file (output1 "fasl")
    (compile-file "bug-414.lisp" ; compile this file, why not
                  ::output-file output1 :verbose nil :print nil)
    (with-scratch-file (output2 "fasl")
      (compile-file "bug-414.lisp" ; compile this file, why not
                    ::output-file output2 :verbose nil :print nil)
      (with-open-file (fasl1 output1 :element-type '(unsigned-byte 8))
        (with-open-file (fasl2 output2 :element-type '(unsigned-byte 8))
          (assert (= (file-length fasl1) (file-length fasl2)))
          (loop repeat (file-length fasl1)
                do (assert (= (read-byte fasl1) (read-byte fasl2)))))))))

;; lp#1901781
(defun ll-unknown (x y) (declare (optimize (debug 0))) (+ x y))
(compile 'll-unknown)
(with-test (:name :unknown-lambda-list)
  (assert (eq (sb-kernel:%fun-lambda-list #'ll-unknown) :unknown)))

;;;; SB-DEBUG:*STACK-TOP-HINT* management

(defun buggy-handler (c)
  (declare (ignore c))
  ;; signal a nondescript condition to avoid triggering WITH-TEST's error
  ;; handling.
  (error 'simple-condition :format-control "buggy handler"))

(defun signal-and-handle-with-buggy-handler ()
  (handler-bind ((program-error #'buggy-handler))
    (signal 'program-error)))

(defun call-getting-stack-top-on-invoke-debugger (fn)
  (block nil
    (let ((*invoke-debugger-hook*
            (lambda (condition hook)
              (declare (ignore condition hook))
              (let ((top (sb-debug::resolve-stack-top-hint)))
                (return (caar (sb-debug:list-backtrace :from top)))))))
      (funcall fn))))

(defun ds-bind-when (x)
  (when x
    (sb-c::ds-bind-error '(foo) 2 3 '((:macro baz . deftype))))
  (print "something to prevent tco"))

(with-test (:name (:stack-top-hint :arg-count-error))
  (assert (eq 'ds-bind-when
              (block nil
                (handler-bind ((error
                                 (lambda (c)
                                   (declare (ignore c))
                                   (let ((top (sb-debug::resolve-stack-top-hint)))
                                     (return (caar (sb-debug:list-backtrace :from top)))))))
                  (ds-bind-when t))))))

;; If an error occurs within a signal handler, we want to see the handling
;; frames in the backtrace.
(with-test (:name (:stack-top-hint :signal))
  (assert (eq 'buggy-handler
              (call-getting-stack-top-on-invoke-debugger
               #'signal-and-handle-with-buggy-handler))))

;; When breaking on signals, we don't need to see the SIGNAL frame or other
;; frames above that.
(with-test (:name (:stack-top-hint :signal :break-on-signals))
  (assert (eq 'signal-and-handle-with-buggy-handler
              (let ((*break-on-signals* t))
                (call-getting-stack-top-on-invoke-debugger
                 #'signal-and-handle-with-buggy-handler)))))

;;;; Variables in frames

(define-condition variables-stop (condition) ())

(defun frame-named-p (frame name)
  (let ((fun-name (sb-di:debug-fun-name (sb-di:frame-debug-fun frame))))
    (or (equal fun-name name)
        (and (consp fun-name) (equal (second fun-name) name)))))

;;; The values of the valid variables named NAME in FRAME.
(defun frame-variable-values (frame name)
  (let ((location (sb-di:frame-code-location frame)))
    (loop for var in (sb-di:debug-fun-symbol-vars (sb-di:frame-debug-fun frame) name)
          ;; DEBUG-FUN-SYMBOL-VARS matches prefixes of names.
          when (and (string= (sb-di:debug-var-name var) name)
                    (sb-debug::var-valid-in-frame-p var location frame))
            collect (sb-di:debug-var-value var frame))))

;;; Call FUN on ARGS, and check each place it signals VARIABLES-STOP,
;;; or the error that ends it, against the next of STOPS. A stop is a
;;; list of clauses, applied to the innermost frame of the function
;;; named NAME, starting with :ERROR when it is an error:
;;;
;;;   (var value...)  The variables named VAR have these values. With
;;;                   STRICT, they must all be shown; otherwise the
;;;                   values shown must be among them. With no values,
;;;                   no variable named VAR may be shown.
;;;   (:set var value)  Set the variable named VAR to VALUE.
;;;   (:frame name)   Apply the following clauses to the next frame
;;;                   out of the function named NAME.
;;;
;;; Return the list of values FUN returns, or :ERROR.
(defun check-frame-variables (fun args stops &key (name "variables-test") strict debug)
  (let ((index 0))
    (flet ((check (errorp)
             (let ((stop (pop stops))
                   (frame (sb-di:top-frame)))
               (incf index)
               (assert stop () "Unexpected stop ~D." index)
               (assert (eq errorp (eq (first stop) :error)) ()
                       "Stop ~D is ~:[not ~;~]an error." index errorp)
               (flet ((next-frame (name)
                        (loop do (setf frame (sb-di:frame-down frame))
                              until (or (null frame) (frame-named-p frame name)))
                        (assert frame () "No frame of ~S at stop ~D." name index)))
                 (next-frame name)
                 (dolist (clause (if errorp (rest stop) stop))
                   (destructuring-bind (key &rest values) clause
                     (case key
                       (:frame (next-frame (first values)))
                       (:set
                        (let ((sb-debug::*current-frame* frame))
                          (setf (sb-debug:var (first values)) (second values))))
                       (t
                        (let ((shown (frame-variable-values frame key)))
                          (assert (if (and strict values)
                                      (and shown (subsetp values shown :test #'equal))
                                      (subsetp shown values :test #'equal))
                                  ()
                                  "~S at stop ~D is ~:[not shown~;~:*~{~S~^, ~}~], not ~{~S~^, ~} (debug ~D)."
                                  key index shown values debug))))))))))
      (multiple-value-prog1
          (block call
            (handler-bind ((variables-stop (lambda (c)
                                             (declare (ignore c))
                                             (check nil)))
                           (error (lambda (c)
                                    (declare (ignore c))
                                    (check t)
                                    (return-from call :error))))
              (multiple-value-list (apply fun args))))
        (assert (null stops) () "Missing stops after stop ~D." index)))))

;;; Run CHECKS with RUN-STOPS a function of ARGS and STOPS which calls
;;; the lambda, named "variables-test", with :DEBUG replaced by each of
;;; STRICT and LAX in turn, as CHECK-FRAME-VARIABLES does.
(defmacro with-variables-test ((&key (strict '(2 3)) (lax '(1)) (name '"variables-test"))
                               (lambda lambda-list &body body) &body checks)
  (let ((form `(,lambda ,lambda-list
                 (declare (sb-c::lambda-debug-name "variables-test"))
                 ,@body)))
    `(dolist (debug '(,@lax ,@strict))
       (flet ((run-stops (args stops)
                (check-frame-variables (compile nil (subst debug :debug ',form))
                                       args stops
                                       :name ,name
                                       :debug debug
                                       :strict (member debug ',strict))))
         ,@checks))))

(with-test (:name (:debugger :variables :simple))
  (with-variables-test ()
      (lambda (a b)
        (declare (optimize (debug :debug)))
        (let ((c (+ a b)))
          (signal 'variables-stop)
          (list a b c)))
    (assert (equal (run-stops '(1 2) '(((a 1) (b 2) (c 3))))
                   '((1 2 3))))))

(with-test (:name (:debugger :variables :dead))
  ;; C is still in scope after its last use.
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a)
        (declare (optimize (debug :debug)))
        (let ((c (* a 2)))
          (opaque-identity c)
          (signal 'variables-stop)
          a))
    (assert (equal (run-stops '(5) '(((a 5) (c 10))))
                   '(5)))))

(with-test (:name (:debugger :variables :nested-scopes))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a)
        (declare (optimize (debug :debug)))
        (let ((c (* a 2)))
          (signal 'variables-stop)
          (let ((d (1+ c)))
            (signal 'variables-stop)
            (opaque-identity d))
          (signal 'variables-stop)
          a))
    (assert (equal (run-stops '(5) '(((a 5) (c 10) (d))
                                     ((a 5) (c 10) (d 11))
                                     ((a 5))))
                   '(5)))))

(with-test (:name (:debugger :variables :shadowing))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((x (list x)))
          (signal 'variables-stop)
          (let ((x (length x)))
            (signal 'variables-stop)
            x)))
    (assert (equal (run-stops '(7) '(((x 7 (7)))
                                     ((x 7 (7) 1))))
                   '(1)))))

(with-test (:name (:debugger :variables :constants))
  (with-variables-test ()
      (lambda ()
        (declare (optimize (debug :debug)))
        (let ((k 5) (s "abc"))
          (signal 'variables-stop)
          (list k s)))
    (assert (equal (run-stops '() '(((k 5) (s "abc"))))
                   '((5 "abc"))))))

(with-test (:name (:debugger :variables :copy))
  (with-variables-test ()
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((y x))
          (signal 'variables-stop)
          (list x y)))
    (assert (equal (run-stops '(5) '(((x 5) (y 5))))
                   '((5 5))))))

(with-test (:name (:debugger :variables :packages))
  (with-variables-test ()
      (lambda (s)
        (declare (optimize (debug :debug)))
        (let ((string (princ-to-string s))
              (vector (list s)))
          (signal 'variables-stop)
          (list s string vector)))
    (assert (equal (run-stops '(1) '(((s 1) (string "1") (vector (1)))))
                   '((1 "1" (1)))))))

(with-test (:name (:debugger :variables :copy :replaced))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((y x))
          (signal 'variables-stop)
          (list y)))
    (assert (equal (run-stops '(5) '(((x 5))))
                   '((5)))))
  (with-variables-test ()
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((y x))
          (signal 'variables-stop)
          (list y)))
    (assert (equal (run-stops '(5) '(((x 5) (y 5))))
                   '((5))))))

(with-test (:name (:debugger :variables :copy :inline))
  (with-variables-test ()
      (lambda (s)
        (declare (optimize (debug :debug)) (simple-string s))
        (let ((n (length s)))
          (signal 'variables-stop)
          n))
    (assert (equal (run-stops '("ab") '(((s "ab") (n 2) (vector))))
                   '(2)))))

;;; Bind VAR to VALUE through a temporary, so that VAR is a copy of the
;;; temporary. The temporary has another use, so that it isn't replaced
;;; by VALUE.
(defmacro let-via-temporary ((var value) &body body)
  (let ((temporary (gensym "TEMPORARY")))
    `(let ((,temporary ,value))
       (opaque-identity ,temporary)
       (let ((,var ,temporary))
         ,@body))))

(defun frame-named (name)
  (do ((frame (sb-di:top-frame) (sb-di:frame-down frame)))
      ((frame-named-p frame name) frame)))

(with-test (:name (:debugger :variables :copy :temporary)
            :fails-on :x86-64)
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let-via-temporary (y (opaque-identity x))
          (signal 'variables-stop)
          (list y)))
    (assert (equal (run-stops '(5) '(((y 5))))
                   '((5))))))

(with-test (:name (:debugger :variables :copy :chain)
            :fails-on :x86-64)
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let-via-temporary (y (opaque-identity x))
          (let ((z y))
            (signal 'variables-stop)
            (list y z))))
    (assert (equal (run-stops '(5) '(((y 5) (z 5))))
                   '((5 5))))))

(with-test (:name (:debugger :variables :copy :of-temporary)
            :fails-on :x86-64)
  ;; INNER is a copy of OUTER, whichever is replaced first.
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((#1=#:outer (opaque-identity x)))
          (opaque-identity #1#)
          (let ((#2=#:inner #1#))
            (opaque-identity #2#)
            (let ((y #2#))
              (signal 'variables-stop)
              (list y)))))
    (assert (equal (run-stops '(5) '(((y 5))))
                   '((5))))))

(with-test (:name (:debugger :variables :copy :scopes)
            :fails-on :x86-64)
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let-via-temporary (y (opaque-identity x))
          (let ((z y))
            (signal 'variables-stop)
            (opaque-identity z))
          (signal 'variables-stop)
          (list y)))
    (assert (equal (run-stops '(5) '(((y 5) (z 5))
                                     ((y 5) (z))))
                   '((5))))))

(with-test (:name (:debugger :variables :copy :closure))
  (with-variables-test (:strict (1 2 3) :lax () :name 'inner)
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let-via-temporary (y (opaque-identity x))
          (flet ((inner ()
                   (signal 'variables-stop)
                   y))
            (declare (notinline inner))
            (list (inner) (inner)))))
    (assert (equal (run-stops '(5) '(((y 5)) ((y 5))))
                   '((5 5))))))

(with-test (:name (:debugger :variables :copy :error))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let-via-temporary (y (opaque-identity x))
          (list (car y))))
    (assert (eq (run-stops '(5) '((:error (y 5))))
                :error))))

(with-test (:name (:debugger :variables :copy :shadowing))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((x x))
          (signal 'variables-stop)
          (list x)))
    (assert (equal (run-stops '(5) '(((x 5))))
                   '((5))))))

(with-test (:name (:debugger :variables :copy :of-assigned))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((y x))
          (setq x (1+ x))
          (signal 'variables-stop)
          (list x y y)))
    (assert (equal (run-stops '(5) '(((x 6) (y 5))))
                   '((6 5 5))))))

(with-test (:name (:debugger :variables :copy :delayed))
  (with-variables-test (:strict (1 2 3) :lax ())
    (lambda (&key (b 5))
      (declare (optimize (debug :debug)) (fixnum b))
      (signal 'variables-stop)
      (funcall (opaque-identity 'identity) b))
    (assert (equal (run-stops '() '(((b 5))))
                   '(5)))))

(with-test (:name (:debugger :variables :copy :into-temporary))
  (with-variables-test (:strict (1) :lax (2 3))
      (lambda (a)
        (declare (optimize (debug :debug)))
        (let ((c (opaque-identity a)))
          (let ((#1=#:temporary c))
            (opaque-identity #1#)
            (signal 'variables-stop)
            (list #1#))))
    (assert (equal (run-stops '(1) '(((c 1))))
                   '((1))))))

(with-test (:name (:debugger :variables :copy :out-of-scope)
            :fails-on :x86-64)
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a)
        (declare (optimize (debug :debug)))
        (let ((c (let ((b (opaque-identity a)))
                   (opaque-identity b)
                   b)))
          (signal 'variables-stop)
          (list c)))
    (assert (equal (run-stops '(1) '(((b) (c 1))))
                   '((1))))))

(with-test (:name (:debugger :variables :cleanup :out-of-scope))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a)
        (declare (optimize (debug :debug)))
        (unwind-protect
             (let ((b (opaque-identity a)))
               (opaque-identity b))
          (signal 'variables-stop))
        nil)
    (assert (equal (run-stops '(1) '(((a 1) (b))))
                   '(nil)))))

(with-test (:name (:debugger :variables :cleanup :in-scope))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a)
        (declare (optimize (debug :debug)))
        (let ((b (opaque-identity a)))
          (unwind-protect (opaque-identity b)
            (signal 'variables-stop))))
    (assert (equal (run-stops '(1) '(((a 1) (b 1))))
                   '(1)))))

(with-test (:name (:debugger :variables :cleanup :nested))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a)
        (declare (optimize (debug :debug)))
        (block nil
          (unwind-protect
               (let ((b (opaque-identity a)))
                 (unwind-protect (return (opaque-identity b))
                   (signal 'variables-stop)))
            (signal 'variables-stop))))
    (assert (equal (run-stops '(1) '(((a 1) (b 1)) ((a 1) (b))))
                   '(1)))))

(with-test (:name (:debugger :variables :cleanup :special))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a)
        (declare (optimize (debug :debug)))
        (block nil
          (let ((*print-length* a))
            (let ((b (opaque-identity a)))
              (unwind-protect (return (opaque-identity b))
                (signal 'variables-stop))))))
    (assert (equal (run-stops '(1) '(((a 1) (b 1))))
                   '(1)))))

(with-test (:name (:debugger :variables :cleanup :dynamic-extent))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a)
        (declare (optimize (debug :debug)))
        (block nil
          (let ((l (list a)))
            (declare (dynamic-extent l))
            (opaque-identity l)
            (let ((b (opaque-identity a)))
              (unwind-protect (return (opaque-identity b))
                (signal 'variables-stop))))))
    (assert (equal (run-stops '(1) '(((a 1) (b 1))))
                   '(1)))))

(with-test (:name (:debugger :variables :cleanup :throw))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a)
        (declare (optimize (debug :debug)))
        (catch 'tag
          (let ((b (opaque-identity a)))
            (unwind-protect
                 (let ((c (opaque-identity b)))
                   (throw 'tag (opaque-identity c)))
              (signal 'variables-stop))
            (opaque-identity b))))
    (assert (equal (run-stops '(1) '(((a 1) (b 1) (c))))
                   '(1)))))

(with-test (:name (:debugger :variables :single-use))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((z (1+ x)))
          (signal 'variables-stop)
          (list z)))
    (assert (equal (run-stops '(5) '(((x 5) (z 6))))
                   '((6))))))

(with-test (:name (:debugger :variables :single-use :branches))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (c)
        (declare (optimize (debug :debug)))
        (let ((z (if c (opaque-identity 1) (opaque-identity 2))))
          (signal 'variables-stop)
          (list z)))
    (assert (equal (run-stops '(t) '(((z 1)))) '((1))))
    (assert (equal (run-stops '(nil) '(((z 2)))) '((2))))))

(with-test (:name (:debugger :variables :single-use :chain))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((a (let ((z (opaque-identity x)))
                   (signal 'variables-stop)
                   z)))
          (signal 'variables-stop)
          (list a)))
    (assert (equal (run-stops '(5) '(((z 5) (a)) ((a 5) (z))))
                   '((5))))))

(with-test (:name (:debugger :variables :single-use :loop))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (n)
        (declare (optimize (debug :debug)))
        (dotimes (i n)
          (let ((z (opaque-identity i)))
            (signal 'variables-stop)
            (opaque-identity z))))
    (assert (equal (run-stops '(2) '(((z 0)) ((z 1)))) '(nil)))))

(with-test (:name (:debugger :variables :not-dumped))
  ;; Y is dead at every code location below (DEBUG 3).
  (dolist (debug '(1 2 3))
    (let ((fun (compile nil `(lambda (x)
                               (declare (sb-c::lambda-debug-name "variables-test"))
                               (declare (optimize (debug ,debug)))
                               (let* ((y (car x))
                                      (c (cons y y)))
                                 (signal 'variables-stop)
                                 c))))
          (dumped :unknown))
      (handler-bind ((variables-stop
                       (lambda (c)
                         (declare (ignore c))
                         (setf dumped
                               (and (sb-di:debug-fun-symbol-vars
                                     (sb-di:frame-debug-fun (frame-named "variables-test"))
                                     'y)
                                    t)))))
        (funcall fun '(5)))
      (assert (eq dumped (= debug 3))))))

(with-test (:name (:debugger :variables :optional))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a &optional (b 10 b-p) &rest r)
        (declare (optimize (debug :debug)))
        (signal 'variables-stop)
        (list a b b-p r))
    (assert (equal (run-stops '(1) '(((a 1) (b 10) (b-p nil) (r nil))))
                   '((1 10 nil nil))))
    (assert (equal (run-stops '(1 2 3 4) '(((a 1) (b 2) (b-p t) (r (3 4)))))
                   '((1 2 t (3 4)))))))

(with-test (:name (:debugger :variables :key))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (&key (k1 1) (k2 2 k2-p))
        (declare (optimize (debug :debug)))
        (signal 'variables-stop)
        (list k1 k2 k2-p))
    (assert (equal (run-stops '(:k2 20) '(((k1 1) (k2 20) (k2-p t))))
                   '((1 20 t))))))

(with-test (:name (:debugger :variables :key :frame-call))
  (dolist (debug '(1 2 3))
    (let ((fun (compile nil `(lambda (&key key)
                               (declare (sb-c::lambda-debug-name "variables-test"))
                               (declare (optimize (debug ,debug)))
                               (signal 'variables-stop)
                               (list key))))
          (args :unknown))
      (handler-bind ((variables-stop
                       (lambda (c)
                         (declare (ignore c))
                         (setf args (nth-value 1 (sb-debug::frame-call
                                                  (frame-named "variables-test")))))))
        (funcall fun :key 1))
      (assert (equal args '(:key 1))))))

(with-test (:name (:debugger :variables :multiple-values))
  (with-variables-test ()
      (lambda (l)
        (declare (optimize (debug :debug)))
        (multiple-value-bind (q r) (truncate (car l) 3)
          (destructuring-bind (a &optional b) l
            (signal 'variables-stop)
            (list q r a b))))
    (assert (equal (run-stops '((10 20)) '(((l (10 20)) (q 3) (r 1) (a 10) (b 20))))
                   '((3 1 10 20))))))

(with-test (:name (:debugger :variables :unboxed)
            :fails-on :x86)
  (with-variables-test ()
      (lambda (d n)
        (declare (optimize (debug :debug)) (double-float d) (fixnum n))
        (let ((acc 0d0) (w (the (unsigned-byte 64) (* n n))))
          (declare (double-float acc))
          (dotimes (i n)
            (setq acc (+ acc d))
            (signal 'variables-stop))
          (list acc w)))
    (assert (equal (run-stops '(1.5d0 2) '(((d 1.5d0) (n 2) (w 4) (i 0) (acc 1.5d0))
                                           ((d 1.5d0) (n 2) (w 4) (i 1) (acc 3d0))))
                   '((3d0 4))))))

(with-test (:name (:debugger :variables :characters-and-singles))
  (with-variables-test ()
      (lambda (s)
        (declare (optimize (debug :debug)) (simple-string s))
        (let ((c (char s 0)) (f (float (length s) 1f0)))
          (signal 'variables-stop)
          (setq c (char-upcase c) f (* f 2))
          (signal 'variables-stop)
          (list c f)))
    (assert (equal (run-stops '("ab") '(((s "ab") (c #\a) (f 2f0))
                                        ((s "ab") (c #\A) (f 4f0))))
                   '((#\A 4f0))))))

(with-test (:name (:debugger :variables :dynamic-extent))
  (with-variables-test ()
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((l (list n n)))
          (declare (dynamic-extent l))
          (signal 'variables-stop)
          (length l)))
    (assert (equal (run-stops '(2) '(((n 2) (l (2 2)))))
                   '(2)))))

;;;; Assigned variables

(with-test (:name (:debugger :variables :setq))
  (with-variables-test ()
      (lambda (y)
        (declare (optimize (debug :debug)))
        (let ((x y))
          (signal 'variables-stop)
          (setq x (list x))
          (signal 'variables-stop)
          (setq x (length x))
          (signal 'variables-stop)
          (setq x (* x y))
          (signal 'variables-stop)
          x))
    (assert (equal (run-stops '(7) '(((x 7) (y 7))
                                     ((x (7)) (y 7))
                                     ((x 1) (y 7))
                                     ((x 7) (y 7))))
                   '(7)))))

(with-test (:name (:debugger :variables :setq :dead-value))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x n))
          (signal 'variables-stop)
          (setq x 99)
          (signal 'variables-stop)
          (list x)))
    (assert (equal (run-stops '(3) '(((n 3) (x 3))
                                     ((n 3) (x 99))))
                   '((99))))))

(with-test (:name (:debugger :variables :setq :unused-value))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x n))
          (signal 'variables-stop)
          (opaque-identity x)
          (setq x 2)
          (signal 'variables-stop)
          n))
    (assert (equal (run-stops '(1) '(((n 1) (x 1))
                                     ((n 1) (x 2))))
                   '(1)))))

(with-test (:name (:debugger :variables :setq :dead-parameter))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (x)
        (declare (optimize (debug :debug)))
        (setq x (+ x 3))
        (signal 'variables-stop)
        nil)
    (assert (equal (run-stops '(5) '(((x 8))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :dead-parameter :rotatef))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a b)
        (declare (optimize (debug :debug)))
        (rotatef a b)
        (signal 'variables-stop)
        nil)
    (assert (equal (run-stops '(1 2) '(((a 2) (b 1))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :dead-parameter :block))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (x)
        (declare (optimize (debug :debug)))
        (block nil
          (setq x (+ x 3)))
        (signal 'variables-stop)
        nil)
    (assert (equal (run-stops '(5) '(((x 8))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :dead-parameter :loop))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((y (* x 2)))
          (dotimes (i 2)
            (when (plusp i)
              (signal 'variables-stop))
            (setq x y))))
    (assert (equal (run-stops '(5) '(((x 10) (y 10))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :late-let-conversion))
  (with-variables-test (:strict (2 3) :lax (1))
      (lambda (x l)
        (declare (optimize (debug :debug)))
        (flet ((f ()
                 (opaque-identity l)
                 (signal 'variables-stop)))
          (setq x (list x))
          (opaque-identity x)
          (when (> (length (if (opaque-identity l) "ab" "cd")) 5)
            (f))
          (f)
          (opaque-identity x)))
    (assert (equal (run-stops '(5 t) '(((x (5)))))
                   '((5))))))

(with-test (:name (:debugger :variables :setq :late-let-conversion :loop))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (ss)
        (declare (optimize (debug :debug)))
        (let ((length 0))
          (dolist (a ss)
            (incf length (length a)))
          (let ((index 0))
            (dolist (arg ss)
              (sb-sequence:dosequence (e arg)
                (signal 'variables-stop)
                (opaque-identity e)
                (incf index)))
            (opaque-identity index))))
    (assert (equal (run-stops '((#(1 2) "a")) '(((length 3) (index 0))
                                                ((length 3) (index 1))
                                                ((length 3) (index 2))))
                   '(3)))))

(with-test (:name (:debugger :variables :setq :loop :after-stop))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((y (* x 2)))
          (dotimes (i 2)
            (signal 'variables-stop)
            (setq x y))))
    (assert (equal (run-stops '(5) '(((x 5) (y 10))
                                     ((x 10) (y 10))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :loop :let-after-stop))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((y (+ x 6)))
          (dotimes (i 2)
            (signal 'variables-stop)
            (setq y 23))
          (setq y (* y 2))
          (opaque-identity x)))
    (assert (equal (run-stops '(5) '(((x 5) (y 11))
                                     ((x 5) (y 23))))
                   '(5)))))

(with-test (:name (:debugger :variables :setq :loop :read-on-one-branch))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (c)
        (declare (optimize (debug :debug)))
        (let ((y 18))
          (dotimes (i 2)
            (signal 'variables-stop)
            (setq y 44))
          (if c
              nil
              (opaque-identity y))))
    (assert (equal (run-stops '(nil) '(((y 18)) ((y 44))))
                   '(44)))))

(with-test (:name (:debugger :variables :setq :other-branch))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x c)
        (declare (optimize (debug :debug)))
        (if c
            (signal 'variables-stop)
            (setq x (+ x x)))
        nil)
    (assert (equal (run-stops '(5 t) '(((x 5))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :other-branch :before-stop))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x y c)
        (declare (optimize (debug :debug)))
        (unless c
          (setq x (* y 2))
          (setq y 32))
        (signal 'variables-stop)
        nil)
    (assert (equal (run-stops '(5 20 t) '(((y 20))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :other-branch :let))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (c)
        (declare (optimize (debug :debug)))
        (let ((x 37))
          (if c
              (progn
                (signal 'variables-stop)
                (opaque-identity x))
              (progn
                (setq x (* x 2))
                (opaque-identity x)))))
    (assert (equal (run-stops '(t) '(((x 37))))
                   '(37)))))

(with-test (:name (:debugger :variables :setq :before-read))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda ()
        (declare (optimize (debug :debug)))
        (let ((x 39))
          (signal 'variables-stop)
          (opaque-identity x)
          (setq x (+ x x))
          (opaque-identity x)))
    (assert (equal (run-stops '() '(((x 39))))
                   '(78)))))

(with-test (:name (:debugger :variables :setq :shadowed :outer-on-other-branch))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x c)
        (declare (optimize (debug :debug)))
        (if c
            (setq x (* x 2))
            (let ((x (+ x 7)))
              (signal 'variables-stop)
              (opaque-identity x))))
    (assert (equal (run-stops '(5 nil) '(((x 5 12))))
                   '(12)))))

(with-test (:name (:debugger :variables :setq :shadowed :outer-unread))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x y)
        (declare (optimize (debug :debug)))
        (let ((x (+ x x)))
          (signal 'variables-stop)
          (setq x (+ x y))
          (opaque-identity x)))
    (assert (equal (run-stops '(5 7) '(((x 5 10) (y 7))))
                   '(17)))))

(with-test (:name (:debugger :variables :setq :shadowed :inner-set))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x c)
        (declare (optimize (debug :debug)))
        (let ((x (+ x 7)))
          (when c
            (setq x 16)
            (signal 'variables-stop))
          (opaque-identity x)))
    (assert (equal (run-stops '(5 t) '(((x 5 16))))
                   '(16)))))

(with-test (:name (:debugger :variables :setq :rotatef :read-one))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a b)
        (declare (optimize (debug :debug)))
        (rotatef b a)
        (opaque-identity a)
        (signal 'variables-stop)
        nil)
    (assert (equal (run-stops '(1 2) '(((a 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :constant :speed))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug) (speed 3)))
        (setq x 11)
        (signal 'variables-stop)
        (opaque-identity x))
    (assert (equal (run-stops '(5) '(((x 11))))
                   '(11)))))

(with-test (:name (:debugger :variables :setq :rotatef :speed))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x c)
        (declare (optimize (debug :debug) (speed 3)))
        (let ((y 7))
          (when c
            (rotatef x y)
            (signal 'variables-stop))
          (opaque-identity x)))
    (assert (equal (run-stops '(5 t) '(((x 7))))
                   '(7)))))

(with-test (:name (:debugger :variables :setq :before-dead))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x y)
        (declare (optimize (debug :debug)))
        (signal 'variables-stop)
        (setq x (+ y y))
        (setq x 39)
        (opaque-identity x))
    (assert (equal (run-stops '(5 7) '(((x 5))))
                   '(39)))))

(with-test (:name (:debugger :variables :setq :dead-in-branch))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x c)
        (declare (optimize (debug :debug)))
        (when c
          (setq x (* x 2)))
        (signal 'variables-stop)
        nil)
    (assert (equal (run-stops '(5 t) '(((x 10))))
                   '(nil)))
    (assert (equal (run-stops '(5 nil) '(((x 5))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :eql-copy))
  (with-variables-test (:strict (2 3) :lax (1))
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let (y)
          (setq y x)
          (signal 'variables-stop)
          (list x y)))
    (assert (equal (run-stops '(5) '(((x 5) (y 5))))
                   '((5 5))))))

(with-test (:name (:debugger :variables :setq :copy-of-split))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x c)
        (declare (optimize (debug :debug)))
        (let ((y x))
          (signal 'variables-stop)
          (opaque-identity y))
        (when c
          (setq x (+ x 5)))
        (opaque-identity x))
    (assert (equal (run-stops '(5 nil) '(((x 5) (y 5))))
                   '(5)))))

(with-test (:name (:debugger :variables :setq :dead-loop))
  (assert (handler-bind ((warning #'muffle-warning))
            (compile nil '(lambda (a b)
                            (dotimes (i 0)
                              (dotimes (i 1)
                                (opaque-identity a)))
                            (rotatef b a)
                            (flet ((f ()
                                     (setq a (* a 2))))
                              (dotimes (i 1))))))))

(with-test (:name (:debugger :variables :setq :used-then-dead))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (l)
        (declare (optimize (debug :debug)))
        (let ((x 0))
          (opaque-identity l)
          (setq x 1)
          (signal 'variables-stop)
          (setq x 2)
          (opaque-identity x)
          (signal 'variables-stop)
          (setq x 3)
          (signal 'variables-stop)
          (opaque-identity l)))
    (assert (equal (run-stops '(5) '(((x 1)) ((x 2)) ((x 3))))
                   '(5)))))

(with-test (:name (:debugger :variables :setq :dead-merge))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (c)
        (declare (optimize (debug :debug)))
        (let ((x 0))
          (opaque-identity x)
          (if c (setq x 1) (setq x 2))
          (signal 'variables-stop)
          c))
    (assert (equal (run-stops '(t) '(((x 1) (c t)))) '(t)))
    (assert (equal (run-stops '(nil) '(((x 2) (c nil)))) '(nil)))))

(with-test (:name (:debugger :variables :setq :until-overwritten))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x c)
        (declare (optimize (debug :debug)))
        (if c
            (signal 'variables-stop)
            (setq x (+ x x)))
        (setq x 5)
        nil)
    (assert (equal (run-stops '(7 t) '(((x 7))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :dead :alias))
  (with-variables-test (:strict () :lax (1 2 3))
      (lambda (a c)
        (declare (optimize (debug :debug)))
        (let ((x (opaque-identity a)))
          (let ((y x))
            (opaque-identity x)
            (setq x 5)
            (when c
              (signal 'variables-stop))
            (opaque-identity y))))
    (assert (equal (run-stops '(1 t) '(((x 5) (y 1))))
                   '(1)))))

(with-test (:name (:debugger :variables :setq :shadowed :outer-set-before))
  (with-variables-test (:strict (2 3) :lax (1))
      (lambda (x y)
        (declare (optimize (debug :debug)))
        (let ((x y))
          (opaque-identity x))
        (setq y (+ x x))
        (let ((y 27))
          (signal 'variables-stop)
          (opaque-identity y)))
    (assert (equal (run-stops '(5 9) '(((x 5) (y 27 10))))
                   '(27)))))

(with-test (:name (:debugger :variables :setq :only-set))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda ()
        (declare (optimize (debug :debug)))
        (let ((x 23))
          (setq x (* x 2))
          (signal 'variables-stop)
          nil))
    (assert (equal (run-stops '() '(((x 46))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :only-set :parameter))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (x)
        (declare (optimize (debug :debug)))
        (setq x 46)
        (signal 'variables-stop)
        nil)
    (assert (equal (run-stops '(5) '(((x 46))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :copy-of-split :unused-fun))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a b)
        (declare (optimize (debug :debug)))
        (let ((d b))
          (signal 'variables-stop)
          (opaque-identity d)
          (flet ((f ()
                   (opaque-identity b)))))
        (setq b (+ a 5))
        nil)
    (assert (equal (run-stops '(1 2) '(((a 1) (b 2) (d 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :rotatef :cancelling))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a b)
        (declare (optimize (debug :debug)))
        (signal 'variables-stop)
        (rotatef b a)
        (rotatef b a)
        nil)
    (assert (equal (run-stops '(1 2) '(((a 1) (b 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :rotatef :cancelling :flet :speed))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a b c)
        (declare (optimize (debug :debug) (speed 3)))
        (when c
          (signal 'variables-stop))
        (flet ((h ()
                 (rotatef a b)
                 (rotatef a b)))
          (h))
        nil)
    (assert (equal (run-stops '(1 2 t) '(((a 1) (b 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :copy-back :speed))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug) (speed 3)))
        (let ((y x))
          (signal 'variables-stop)
          (setq x y)
          (opaque-identity x)))
    (assert (equal (run-stops '(5) '(((x 5))))
                   '(5)))))

(with-test (:name (:debugger :variables :setq :copy-set :speed))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a b)
        (declare (optimize (debug :debug) (speed 3)))
        (let ((c (+ b 9)))
          (setq c b)
          (signal 'variables-stop)
          (setq b (opaque-identity c)))
        (opaque-identity a))
    (assert (equal (run-stops '(1 2) '(((b 2))))
                   '(1)))))

(with-test (:name (:debugger :variables :setq :rotatef :branch :speed))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a b c)
        (declare (optimize (debug :debug) (speed 3)))
        (if c
            (setq b (+ a a))
            (setq b (+ a 4)))
        (when c
          (signal 'variables-stop)
          (setq a (+ b a)))
        (rotatef a b)
        (setq a (+ b 8))
        nil)
    (assert (equal (run-stops '(1 2 t) '(((a 1) (b 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :out-of-scope-copy))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a p)
        (declare (optimize (debug :debug)))
        (let ((b (* a 2)))
          (let ((c (+ a b)))
            (setq a c)
            (opaque-identity c))
          (signal 'variables-stop)
          (if (funcall p)
              (opaque-identity a))))
    (assert (equal (run-stops (list 1 (constantly nil)) '(((a 3) (c))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :copy-of-inner))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a b)
        (declare (optimize (debug :debug)))
        (let ((a (* a 2)))
          (opaque-identity a)
          (setq b a))
        (opaque-identity b)
        (signal 'variables-stop)
        (setq b (opaque-identity a))
        nil)
    (assert (equal (run-stops '(1 5) '(((a 1) (b 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :copy-of-inner :flet))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a b)
        (declare (optimize (debug :debug)))
        (let ((b (opaque-identity b)))
          (setq a b)
          (opaque-identity b))
        (flet ((h ()
                 (signal 'variables-stop)
                 (rotatef a b)))
          (h))
        nil)
    (assert (equal (run-stops '(1 2) '(((a 2) (b 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :copy-of-inner :loop))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a)
        (declare (optimize (debug :debug)))
        (dotimes (i 1)
          (let ((b (* a 2)))
            (let ((c (+ a b)))
              (setq a c)
              (opaque-identity c)))
          (signal 'variables-stop))
        nil)
    (assert (equal (run-stops '(1) '(((a 3))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :copy-swapped-in-loop :speed))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (b p)
        (declare (optimize (debug :debug) (speed 3)))
        (let ((d b))
          (when (funcall p)
            (dotimes (i 2)
              (rotatef d b)))
          (signal 'variables-stop))
        (let ((c (* b 2)))
          c)
        nil)
    (assert (equal (run-stops (list 2 (constantly nil)) '(((b 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :read-through-copy :branch))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (a b c)
        (declare (optimize (debug :debug)))
        (let ((d (* b 2)))
          (let ((a b))
            (when c
              (setq b (opaque-identity d)))
            (flet ((h ()
                     (rotatef b a)))
              (signal 'variables-stop)
              (setq d a)
              (opaque-identity d))))
        nil)
    (assert (equal (run-stops '(1 2 nil) '(((a 2) (b 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :copy-of-version))
  (with-variables-test (:strict (1) :lax (2 3))
      (lambda (b)
        (declare (optimize (debug :debug)))
        (let ((a b))
          (let ((d (opaque-identity b)))
            (setq a d)
            (signal 'variables-stop))
          (setq a (+ a b)))
        nil)
    (assert (equal (run-stops '(2) '(((b 2) (d 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :copy-of-version :speed))
  (with-variables-test (:strict (1) :lax (2 3))
      (lambda (b)
        (declare (optimize (debug :debug) (speed 3)))
        (let ((a b))
          (let ((d (opaque-identity b)))
            (setq a d)
            (signal 'variables-stop))
          (setq a (+ a b)))
        nil)
    (assert (equal (run-stops '(2) '(((b 2) (d 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :rotatef :cancelling :nested :speed))
  (with-variables-test (:strict (2 3) :lax (1))
      (lambda (a b c d)
        (declare (optimize (debug :debug) (speed 3)))
        (block nil
          (when c (return))
          (block nil
            (let ((b (+ a b))))
            (when d (return))
            (rotatef a b)
            (rotatef a b))
          (signal 'variables-stop))
        (let ((e (opaque-identity b)))
          (flet ((h ()
                   (setq b (opaque-identity b))))))
        nil)
    (assert (equal (run-stops '(1 2 nil t) '(((b 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :out-of-scope-value))
  (with-variables-test (:strict () :lax (1 2 3))
      (lambda (a b)
        (declare (optimize (debug :debug)))
        (let ((b (+ a 5)))
          (opaque-identity b)
          (setq a b))
        (signal 'variables-stop)
        (opaque-identity a)
        nil)
    (assert (equal (run-stops '(1 2) '(((a 6) (b 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :out-of-scope-value :speed))
  (with-variables-test (:strict () :lax (1 2 3))
      (lambda (a b)
        (declare (optimize (debug :debug) (speed 3)))
        (let ((b (+ a 5)))
          (opaque-identity b)
          (setq a b))
        (signal 'variables-stop)
        (rotatef b a)
        nil)
    (assert (equal (run-stops '(1 2) '(((a 6) (b 2))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :rotatef :copy-of-copy))
  (with-variables-test (:strict (1) :lax (2 3))
      (lambda (a)
        (declare (optimize (debug :debug)))
        (let ((d a))
          (dotimes (i 1)
            (rotatef a d)
            (signal 'variables-stop)))
        nil)
    (assert (equal (run-stops '(1) '(((a 1) (d 1))))
                   '(nil)))))

(with-test (:name (:debugger :variables :setq :late-noreturn))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (a b c)
        (declare (optimize (debug :debug)))
        (let ((d (opaque-identity a)))
          (setq d (opaque-identity b))
          (flet ((g ()
                   (signal 'variables-stop)
                   (error "boom")))
            (when c (g))
            (setq d (opaque-identity 7))
            (when (not c) (g)))
          (opaque-identity d))
        nil)
    (assert (eq (run-stops '(1 2 t) '(((d 2)) (:error (d 2))))
                :error))))

(with-test (:name (:debugger :variables :setq :parameter))
  (with-variables-test ()
      (lambda (n)
        (declare (optimize (debug :debug)))
        (setq n (* n 2))
        (signal 'variables-stop)
        (setq n (1+ n))
        (signal 'variables-stop)
        n)
    (assert (equal (run-stops '(5) '(((n 10)) ((n 11))))
                   '(11)))))

(with-test (:name (:debugger :variables :setq :rotatef))
  (with-variables-test ()
      (lambda (a b)
        (declare (optimize (debug :debug)))
        (signal 'variables-stop)
        (rotatef a b)
        (signal 'variables-stop)
        (list a b))
    (assert (equal (run-stops '(1 2) '(((a 1) (b 2)) ((a 2) (b 1))))
                   '((2 1))))))

(with-test (:name (:debugger :variables :setq :branches))
  (with-variables-test ()
      (lambda (c)
        (declare (optimize (debug :debug)))
        (let ((x :initial))
          (if c
              (progn (setq x :then)
                     (signal 'variables-stop))
              (progn (setq x :else)
                     (signal 'variables-stop)))
          (signal 'variables-stop)
          x))
    (assert (equal (run-stops '(t) '(((x :then) (c t)) ((x :then) (c t))))
                   '(:then)))
    (assert (equal (run-stops '(nil) '(((x :else) (c nil)) ((x :else) (c nil))))
                   '(:else)))))

(with-test (:name (:debugger :variables :setq :one-branch))
  (with-variables-test ()
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x n))
          (when (> n 1)
            (setq x (* x 2)))
          (signal 'variables-stop)
          x))
    (assert (equal (run-stops '(3) '(((n 3) (x 6)))) '(6)))
    (assert (equal (run-stops '(1) '(((n 1) (x 1)))) '(1)))))

(with-test (:name (:debugger :variables :setq :shadowed))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x n))
          (setq x (* x 2))
          (let ((x (1+ x)))
            (signal 'variables-stop)
            (setq x (1+ x))
            (signal 'variables-stop)
            x)))
    (assert (equal (run-stops '(3) '(((n 3) (x 6 7))
                                     ((n 3) (x 6 8))))
                   '(8)))))

(with-test (:name (:debugger :variables :setq :loop))
  (with-variables-test ()
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x 0))
          (dotimes (i n)
            (setq x (+ x (* i 10)))
            (signal 'variables-stop))
          x))
    (assert (equal (run-stops '(3) '(((x 0) (i 0) (n 3))
                                     ((x 10) (i 1) (n 3))
                                     ((x 30) (i 2) (n 3))))
                   '(30)))))

(with-test (:name (:debugger :variables :setq :loop-parameters))
  (with-variables-test ()
      (lambda (n acc)
        (declare (optimize (debug :debug)))
        (loop (when (zerop n)
                (return acc))
              (setq acc (cons n acc)
                    n (1- n))
              (signal 'variables-stop)))
    (assert (equal (run-stops '(2 ()) '(((n 1) (acc (2)))
                                        ((n 0) (acc (1 2)))))
                   '((1 2))))))

(with-test (:name (:debugger :variables :setq :tagbody))
  (with-variables-test ()
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x 0) (y 100))
          (tagbody
           top
             (when (< x n)
               (setq x (1+ x) y (- y x))
               (signal 'variables-stop)
               (go top)))
          (list x y)))
    (assert (equal (run-stops '(3) '(((n 3) (x 1) (y 99))
                                     ((n 3) (x 2) (y 97))
                                     ((n 3) (x 3) (y 94))))
                   '((3 94))))))

(with-test (:name (:debugger :variables :setq :nested-loops))
  (with-variables-test ()
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((sum 0))
          (dotimes (i n)
            (dotimes (j i)
              (setq sum (+ sum j))
              (signal 'variables-stop)))
          sum))
    (assert (equal (run-stops '(4) '(((n 4) (i 1) (j 0) (sum 0))
                                     ((n 4) (i 2) (j 0) (sum 0))
                                     ((n 4) (i 2) (j 1) (sum 1))
                                     ((n 4) (i 3) (j 0) (sum 1))
                                     ((n 4) (i 3) (j 1) (sum 2))
                                     ((n 4) (i 3) (j 2) (sum 4))))
                   '(4)))))

(with-test (:name (:debugger :variables :setq :after-loop))
  (with-variables-test ()
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x n) (y 0))
          (loop while (> x 0)
                do (setq y (+ y x)
                         x (- x 2)))
          (signal 'variables-stop)
          (list x y)))
    (assert (equal (run-stops '(5) '(((n 5) (x -1) (y 9))))
                   '((-1 9))))))

;;;; Non-local exits

(with-test (:name (:debugger :variables :setq :block))
  (with-variables-test ()
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x 0))
          (block b
            (dotimes (i n)
              (setq x (+ x i))
              (when (> x 2)
                (return-from b))))
          (signal 'variables-stop)
          x))
    (assert (equal (run-stops '(5) '(((n 5) (x 3))))
                   '(3)))))

(with-test (:name (:debugger :variables :setq :catch))
  (with-variables-test ()
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x 0))
          (catch 'tag
            (setq x 1)
            (signal 'variables-stop)
            (when (plusp n)
              (throw 'tag :early))
            (setq x 2))
          (signal 'variables-stop)
          x))
    (assert (equal (run-stops '(1) '(((x 1)) ((x 1)))) '(1)))
    (assert (equal (run-stops '(0) '(((x 1)) ((x 2)))) '(2)))))

(with-test (:name (:debugger :variables :setq :unwind-protect))
  ;; X is 1 only until it is set again.
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda ()
        (declare (optimize (debug :debug)))
        (let ((x 0))
          (unwind-protect
               (progn (setq x 1)
                      (signal 'variables-stop)
                      (setq x 2))
            (signal 'variables-stop))
          x))
    (assert (equal (run-stops '() '(((x 1)) ((x 2))))
                   '(2)))))

(with-test (:name (:debugger :variables :setq :handler-case))
  (with-variables-test ()
      (lambda ()
        (declare (optimize (debug :debug)))
        (let ((x 1))
          (handler-case (progn (setq x 2)
                               (signal 'variables-stop)
                               (error "foo"))
            (error ()
              (signal 'variables-stop)
              x))))
    (assert (equal (run-stops '() '(((x 2)) ((x 2))))
                   '(2)))))

;;;; Errors

(with-test (:name (:debugger :variables :error :type))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let ((y (1+ x)))
          (list (car y) x)))
    (assert (eq (run-stops '(5) '((:error (x 5) (y 6))))
                :error))))

(with-test (:name (:debugger :variables :error :bounds))
  (with-variables-test (:strict (3) :lax (1 2))
      (lambda (v i)
        (declare (optimize (debug :debug)))
        (let ((j (1+ i)))
          (list (aref v j) i)))
    (assert (eq (run-stops '("ab" 4) '((:error (v "ab") (i 4) (j 5))))
                :error))))

;;;; Several frames

(with-test (:name (:debugger :variables :recursion))
  (with-variables-test (:name 'rec)
      (lambda (n)
        (declare (optimize (debug :debug)))
        (labels ((rec (k)
                   (if (zerop k)
                       (signal 'variables-stop)
                       (rec (1- k)))
                   (list k)))
          (rec n)))
    (assert (equal (run-stops '(2) '(((k 0) (:frame rec) (k 1) (:frame rec) (k 2))))
                   '((2))))))

(with-test (:name (:debugger :variables :caller))
  (with-variables-test (:name 'inner)
      (lambda (n)
        (declare (optimize (debug :debug)))
        (flet ((inner (a)
                 (let ((b (* a a)))
                   (signal 'variables-stop)
                   (list b a))))
          (declare (notinline inner))
          (let ((r (inner (1+ n))))
            (list r n))))
    (assert (equal (run-stops '(2) '(((a 3) (b 9) (:frame "variables-test") (n 2) (r))))
                   '(((9 3) 2))))))

(with-test (:name (:debugger :variables :closure))
  (with-variables-test (:name 'f :strict (3) :lax (1 2))
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x (* n 3)))
          (flet ((f ()
                   (signal 'variables-stop)
                   x))
            (declare (notinline f))
            (list (f) n))))
    (assert (equal (run-stops '(2) '(((x 6) (:frame "variables-test") (n 2) (x 6))))
                   '((6 2))))))

(with-test (:name (:debugger :variables :closure :inside))
  (with-variables-test (:strict (1 2 3) :lax () :name 'f)
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x (* n 3)))
          (flet ((f ()
                   (signal 'variables-stop)
                   x))
            (declare (notinline f))
            (list (f) n))))
    (assert (equal (run-stops '(2) '(((x 6))))
                   '((6 2))))))

(with-test (:name (:debugger :variables :closure :setq))
  (with-variables-test ()
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x 0) (fs '()))
          (dotimes (i n)
            (push (lambda () x) fs)
            (setq x (+ x 10))
            (signal 'variables-stop))
          (mapcar #'funcall fs)))
    (assert (equal (run-stops '(2) '(((n 2) (i 0) (x 10))
                                     ((n 2) (i 1) (x 20))))
                   '((20 20))))))

;;;; Setting variables from the debugger

(with-test (:name (:debugger :variables :set :loop))
  (with-variables-test (:lax ())
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x 0))
          (dotimes (i n)
            (setq x (+ x 1))
            (signal 'variables-stop))
          x))
    (assert (equal (run-stops '(3) '(((x 1) (:set x 100))
                                     ((x 101))
                                     ((x 102))))
                   '(102)))))

(with-test (:name (:debugger :variables :set :parameter))
  (with-variables-test (:lax ())
      (lambda (n)
        (declare (optimize (debug :debug)))
        (signal 'variables-stop)
        (* n 2))
    (assert (equal (run-stops '(3) '(((n 3) (:set n 10))))
                   '(20)))))

(with-test (:name (:debugger :variables :set :branches))
  (with-variables-test (:lax ())
      (lambda (c)
        (declare (optimize (debug :debug)))
        (let ((x 0))
          (if c
              (setq x 1)
              (setq x 2))
          (signal 'variables-stop)
          (list x)))
    (assert (equal (run-stops '(t) '(((x 1) (:set x 5)))) '((5))))
    (assert (equal (run-stops '(nil) '(((x 2) (:set x 5)))) '((5))))))

(with-test (:name (:debugger :variables :set :unboxed)
            :fails-on :x86)
  (with-variables-test (:lax ())
      (lambda (n)
        (declare (optimize (debug :debug)) (fixnum n))
        (let ((acc 0d0))
          (declare (double-float acc))
          (dotimes (i n)
            (setq acc (+ acc 1))
            (signal 'variables-stop))
          acc))
    (assert (equal (run-stops '(2) '(((acc 1d0) (:set acc 10d0))
                                     ((acc 11d0))))
                   '(11d0)))))

(with-test (:name (:debugger :variables :set :closed-over))
  (with-variables-test (:lax ())
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let* ((x n)
               (f (lambda () x)))
          (setq x (1+ x))
          (signal 'variables-stop)
          (list (funcall f) x)))
    (assert (equal (run-stops '(2) '(((x 3) (:set x 7))))
                   '((7 7))))))

(with-test (:name (:debugger :variables :set :copy)
            :fails-on :x86-64)
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (x)
        (declare (optimize (debug :debug)))
        (let-via-temporary (y (opaque-identity x))
          (signal 'variables-stop)
          (list y)))
    (assert (equal (run-stops '(5) '(((y 5) (:set y 7))))
                   '((7))))))

(with-test (:name (:debugger :variables :set :key))
  (with-variables-test (:strict (1 2 3) :lax ())
      (lambda (&key key)
        (declare (optimize (debug :debug)))
        (signal 'variables-stop)
        (list key))
    (assert (equal (run-stops '(:key 1) '(((key 1) (:set key 2))))
                   '((2))))))

(with-test (:name (:debugger :variables :set :caller))
  (with-variables-test (:lax () :name 'inner)
      (lambda (n)
        (declare (optimize (debug :debug)))
        (let ((x n))
          (flet ((inner ()
                   (signal 'variables-stop)
                   nil))
            (declare (notinline inner))
            (inner)
            (list x))))
    (assert (equal (run-stops '(2) '(((:frame "variables-test") (x 2) (:set x 42))))
                   '((42))))))

;;; Stepping puts breakpoints in the functions the stepped code calls,
;;; like the GETHASH the breakpoint trap handler used to look up the
;;; breakpoint it trapped on with: trapping there again during the
;;; lookup went on to the interrupt nesting limit.
(defun step-gethash (table)
  (declare (optimize debug))
  (gethash 1 table))

(defvar *step-gethash-table*
  (let ((table (make-hash-table :test 'eq :synchronized t)))
    (setf (gethash 1 table) 42)
    table))

(with-test (:name (:debugger :step*-breakpoint-handler-machinery))
  (test-debugger
   ;; Some backends stop at more locations on the way to the call.
   "step* 1
    si
    step* 1
    step* 1
    step* 1
    step* 1
    step* 1
    :step-gethash-done
    debugger-test-done!"
   '(sb-debug::step* (step-gethash *step-gethash-table*))
   '*
   "(STEP-GETHASH #<HASH-TABLE"
   '*
   "returned 42, T."
   '*
   ":STEP-GETHASH-DONE"
   "0]"))

;;; Return a stepper hook which pushes the forms it stops at and the
;;; values reported onto the list in the cons EVENTS, stepping into the
;;; forms in STEP-INTO and over the others.
(defun step-events-hook (events &rest step-into)
  (lambda (condition)
    (typecase condition
      (sb-ext:step-form-condition
       (let ((form (sb-ext:step-condition-form condition)))
         (push form (car events))
         (invoke-restart (if (member form step-into :test #'string=)
                             'sb-ext:step-into
                             'sb-ext:step-next))))
      (sb-ext:step-values-condition
       (push (list :values
                   (sb-ext:step-condition-form condition)
                   (sb-ext:step-condition-result condition))
             (car events))))))

(declaim (notinline step-into-leaf))
(defun step-into-leaf (x)
  x)

(defun step-into-callee (x)
  (declare (optimize debug))
  (list (step-into-leaf x)))

(defun step-into-caller ()
  (declare (optimize debug))
  (list (step-into-callee 1)))

;;; Step into STEP-INTO-CALLER, a tail call from the stepped form, and
;;; into STEP-INTO-CALLEE.
(defun step-into-events ()
  (let* ((events (list '()))
         (sb-ext:*stepper-hook*
           (step-events-hook events "(STEP-INTO-CALLER)" "(STEP-INTO-CALLEE 1)")))
    (step (step-into-caller))
    (reverse (car events))))

(defparameter *step-into-events*
  '("(STEP-INTO-CALLER)"
    "(STEP-INTO-CALLEE 1)"
    "(STEP-INTO-LEAF X)"
    (:values "(STEP-INTO-LEAF X)" (1))
    (:values "(STEP-INTO-CALLEE 1)" ((1)))
    (:values "(STEP-INTO-CALLER)" (((1))))))

;;; The values of a tail call are reported after stepping into it.
(with-test (:name (:step :into-tail-call))
  (assert (equal (step-into-events) *step-into-events*)))

(defun step-into-other ()
  (declare (optimize debug))
  (list (step-into-leaf 2)))

;;; Another thread entering the function being stepped into, and
;;; stepping code of its own, leaves the stepping alone.
(with-test (:name (:step :threads)
            :skipped-on (not :sb-thread))
  (let* ((main sb-thread:*current-thread*)
         (start (sb-thread:make-semaphore))
         (done (sb-thread:make-semaphore))
         (other-events (list '()))
         (other (sb-thread:make-thread
                 (lambda ()
                   (when (sb-thread:wait-on-semaphore start :timeout 60)
                     (let ((sb-ext:*stepper-hook* (step-events-hook other-events)))
                       (step-into-callee 3)
                       (step (step-into-other)))
                     (sb-thread:signal-semaphore done)))))
         (other-ran nil)
         ;; The hooks of the breakpoints at a place run in the order
         ;; they were activated, so when this thread enters the callee,
         ;; the other thread runs before the stepper's hooks there,
         ;; with its breakpoints for the entry ready.
         (wait (sb-di:make-breakpoint
                (lambda (frame breakpoint)
                  (declare (ignore frame breakpoint))
                  (when (and (eq sb-thread:*current-thread* main)
                             (not other-ran))
                    (sb-thread:signal-semaphore start)
                    (setf other-ran
                          (sb-thread:wait-on-semaphore done :timeout 60))))
                (sb-di:fun-debug-fun #'step-into-callee)
                :kind :fun-start)))
    (sb-di:activate-breakpoint wait)
    (let ((events (unwind-protect (step-into-events)
                    (sb-di:delete-breakpoint wait))))
      (sb-thread:join-thread other :default nil :timeout 60)
      (assert other-ran)
      (assert (equal events *step-into-events*))
      (assert (equal (reverse (car other-events))
                     '("(STEP-INTO-OTHER)"
                       (:values "(STEP-INTO-OTHER)" ((2)))))))))

(declaim (notinline step-throw-thrower step-throw-leaf))
(defun step-throw-thrower (how)
  (declare (optimize debug))
  (case how
    (:throw (throw 'step-throw :thrown))
    (:error (error "step-throw"))))

(defun step-throw-leaf ()
  :leaf)

(defun step-throw-callee (how)
  (declare (optimize debug))
  (step-throw-thrower how)
  (list (step-throw-leaf)))

(defun step-throw-caller ()
  (declare (optimize debug))
  (list (catch 'step-throw (step-throw-callee :throw))
        (step-throw-callee nil)))

(defun step-error-caller ()
  (declare (optimize debug))
  (list (ignore-errors (step-throw-callee :error))
        (step-throw-callee nil)))

;;; Stepping goes on where a throw out of the call stepped over lands,
;;; and not in the next call at the address of the frame thrown out of.
(with-test (:name (:step :throw))
  (let* ((events (list '()))
         (sb-ext:*stepper-hook*
           (step-events-hook events "(STEP-THROW-CALLER)" "(STEP-THROW-CALLEE :THROW)")))
    (step (step-throw-caller))
    (assert (equal (reverse (car events))
                   '("(STEP-THROW-CALLER)"
                     "(STEP-THROW-CALLEE :THROW)"
                     "(STEP-THROW-THROWER HOW)"
                     "(STEP-THROW-CALLEE NIL)"
                     (:values "(STEP-THROW-CALLEE NIL)" ((:leaf)))
                     (:values "(STEP-THROW-CALLER)" ((:thrown (:leaf)))))))))

(with-test (:name (:step :handled-error))
  (let* ((events (list '()))
         (sb-ext:*stepper-hook*
           (step-events-hook events "(STEP-ERROR-CALLER)" "(STEP-THROW-CALLEE :ERROR)")))
    (step (step-error-caller))
    (assert (equal (reverse (car events))
                   '("(STEP-ERROR-CALLER)"
                     "(STEP-THROW-CALLEE :ERROR)"
                     "(STEP-THROW-THROWER HOW)"
                     "(STEP-THROW-CALLEE NIL)"
                     (:values "(STEP-THROW-CALLEE NIL)" ((:leaf)))
                     (:values "(STEP-ERROR-CALLER)" ((nil (:leaf)))))))))
