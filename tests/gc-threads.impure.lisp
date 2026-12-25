#-sb-thread (invoke-restart 'run-tests::skip-file)

(with-test (:name (:two-threads-running-gc)
                  )
  (let (a-done b-done)
    (make-join-thread (lambda ()
                        (dotimes (i 100)
                          (sb-ext:gc) (princ "\\") (force-output))
                        (setf a-done t)))
    (make-join-thread (lambda ()
                        (dotimes (i 25)
                          (sb-ext:gc :full t)
                          (princ "/") (force-output))
                        (setf b-done t)))
    (loop
      (when (and a-done b-done) (return))
      (sleep 1))))

(defun waste (&optional (n 1000))
  (loop repeat n do (test-util:opaque-identity (make-string 16384))))

(compile 'waste)

(with-test (:name (:one-thread-runs-gc-while-other-conses))
  (loop for i below 100 do
        (princ "!")
        (force-output)
        (make-join-thread
         #'(lambda ()
             (waste)))
        (waste)
        (sb-ext:gc)))

(defparameter *aaa* nil)
(with-test (:name (:one-thread-runs-gc-while-other-conses :again))
  (loop for i below 100 do
        (princ "!")
        (force-output)
        (make-join-thread
         #'(lambda ()
             (let ((*aaa* (waste)))
               (waste))))
        (let ((*aaa* (waste)))
          (waste))
        (sb-ext:gc)))

(with-test (:name :fullcgc-marks-boxed-registers
                  :skipped-on (not :generational))
  (let* ((stop (make-array 2 :initial-element nil))
         (fallback (cons 111 222))
         ;; Use an anonymous compiled worker so neither its code object nor
         ;; the register-held cons is referenced outside the worker thread.
         (worker
          (sb-thread:make-thread
           (compile
            nil
            '(lambda (stop-flag fallback)
              (declare (optimize (speed 3) (safety 0) (debug 0))
                       (sb-ext:muffle-conditions sb-ext:compiler-note)
                       (type (simple-array t (2)) stop-flag)
                       (type cons fallback))
              (loop until (svref stop-flag 0)
                    do (let ((c (cons 111 222)))
                         (let ((s 0))
                           (declare (fixnum s))
                           (dotimes (i 50001)
                             (setq s (logxor s i)))
                           ;; Prevent compile-time folding of CAR/CDR
                           ;; without spilling C to the stack.
                           (let ((p (if (or (svref stop-flag 1) (= s 1))
                                        fallback
                                        c)))
                             (unless (and (eq (car p) 111) (eq (cdr p) 222))
                               (return (values :corrupted
                                               (sb-kernel:get-lisp-obj-address (car p))
                                               (sb-kernel:get-lisp-obj-address (cdr p)))))))))))
            :arguments (list stop fallback))))
    (unwind-protect (dotimes (i 25)
                      (sleep 0.002)
                      (sb-ext:gc :gen (1+ sb-vm:+pseudo-static-generation+)))
      (setf (svref stop 0) t))
    (multiple-value-bind (res car-bits cdr-bits) (sb-thread:join-thread worker)
      (assert (not (eq res :corrupted)) ()
              "Register-held cons corrupted by fullcgc: car=#x~X cdr=#x~X"
              car-bits cdr-bits))))
