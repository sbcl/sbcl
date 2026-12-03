;;;; Testing signal handling in non-lisp threads.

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

#+(or :win32 (not :sb-thread)) (invoke-restart 'run-tests::skip-file)

#+sb-thread (sb-impl::finalizer-thread-stop)
(use-package :sb-alien)

(defun run (program &rest arguments)
  (let* ((proc nil)
         (output
          (with-output-to-string (s)
            (setf proc (run-program program arguments
                                    :output s)))))
    (unless (zerop (process-exit-code proc))
      (error "Bad exit code: ~S~%Output:~% ~S"
             (process-exit-code proc)
             output))
    output))

(defvar *delete* nil)
(unless (probe-file "kill-non-lisp-thread.so")
  (run "/bin/sh" "run-compiler.sh" "-sbcl-pic" "-sbcl-shared"
       "-O3" "-I" "../src/runtime/"
       "kill-non-lisp-thread.c" "-o" "kill-non-lisp-thread.so")
  (setq *delete* t))
(load-shared-object (truename "kill-non-lisp-thread.so"))

(define-alien-routine kill-non-lisp-thread void)

(with-test (:name :kill-non-lisp-thread :skipped-on :openbsd)
  (let ((sem (sb-thread:make-semaphore)))
    (push (lambda ()
            (sb-thread:signal-semaphore sem))
          (sb-thread::thread-interruptions sb-thread:*current-thread*))
    #+sb-safepoint
    ;; On sb-safepoint builds, the usual resignalling of SIGURG will
    ;; work without problems, but the signal handler won't ordinarily
    ;; think that there's anything to be done.  Since we're poking at
    ;; INTERRUPT-THREAD internals anyway, let's help it along.
    (setf sb-unix::*thruption-pending* t)
    (kill-non-lisp-thread)
    (assert (sb-thread:wait-on-semaphore sem))))

(defglobal *install-fallback-handler*
    (format nil
      "(progn~
        (sb-alien:load-shared-object ~S)~
        (setf (sb-alien:extern-alien \"sbcl_fallback_sigsegv_handler\" sb-alien:word) ~
              (sb-sys:find-foreign-symbol-address \"custom_sigsegvhand\")))"
      (namestring (truename "kill-non-lisp-thread.so"))))

(defun cause-memfault (form expected-msg)
  (let* ((err (make-string-output-stream))
         (proc (run-program
                sb-ext:*runtime-pathname*
                `("--core" ,sb-int:*core-string*
                  "--noinform" "--no-sysinit" "--no-userinit"
                  "--noprint" "--disable-debugger"
                  "--eval" ,*install-fallback-handler*
                  "--eval" ,form)
                :error err))
         (stderr (get-output-stream-string err)))
    (assert (eq (process-status proc) :exited) ()
            "expected :exited, got ~S (code ~S), stderr:~%~A"
            (process-status proc) (process-exit-code proc) stderr)
    (assert (member (process-exit-code proc)
                    (list sb-unix:sigsegv sb-unix:sigbus))
            ()
            "unexpected exit code ~S, stderr:~%~A"
            (process-exit-code proc) stderr)
    (when expected-msg
      (assert (search expected-msg stderr) ()
              "expected ~S in stderr, got:~%~A"
              expected-msg stderr))))

(with-test (:name :fallback-sigsegv-handler-non-lisp-thread)
  (cause-memfault
   "sb-alien::(alien-funcall (extern-alien \"segfault_in_non_lisp_thread\"
                              (function void unsigned)) 0)"
   nil))

(with-test (:name :fallback-sigsegv-handler-lisp-thread-not-stackfault)
  (cause-memfault "sb-sys::(print (sap-ref-8 (int-sap 0) 0))" nil))

;; Only :c-stack-is-control-stack puts WITH-ALIEN on SBCL's guarded alien stack.
;; Other architectures would exhaust the C control stack instead.
(with-test (:name :fallback-sigsegv-handler-alien-stack
            :skipped-on (:not :c-stack-is-control-stack))
  (cause-memfault
   "(funcall
     (compile nil
      '(lambda ()
        sb-alien::(labels
            ((f () (with-alien ((a (array int 500))) (+ (deref a 0) (f)))))
          (f)))))"
   "Lisp Alien stack exhausted"))

(with-test (:name :fallback-sigsegv-handler-binding-stack)
  (cause-memfault "(let ((syms (sb-int:make-gensym-list 1024)))
                     (labels ((f () (progv syms nil (f) (f)))) (f)))"
                  "Lisp Binding stack exhausted"))

(with-test (:name :fallback-sigsegv-handler-control-stack)
  (cause-memfault "(labels ((f () (f) (f))) (f))"
                  "Lisp Control stack exhausted"))

(when *delete* (delete-file "kill-non-lisp-thread.so"))
