;;;; miscellaneous tests of LOOP-related stuff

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

;;; As reported by Gregory Wright sbcl-devel 2002-07-15, SBCL 0.7.5
;;; didn't honor the LOAD :IF-DOES-NOT-EXIST argument when the type of
;;; the LOADed file was specified.

(with-test (:name :nonexistent)
  (assert (null (load "i-am-not" :if-does-not-exist nil)))
  (assert (null (load "i-am-not.lisp" :if-does-not-exist nil)))

  ;; In 1.0.17, LOAD didn't error when the file didn't exist and
  ;; IF-DOES-NOT-EXIST was true.
  (assert (typep (nth-value 1 (ignore-errors (load "i-am-not"))) 'file-error))
  (assert (typep (nth-value 1 (ignore-errors (load "i-am-not" :if-does-not-exist t))) 'file-error)))

(with-test (:name :nested-compile-errors)
  (assert (nth-value 5
                     (checked-compile
                      `(lambda ()
                         (macrolet ((x ()
                                      (load "data/wonky1.lisp")))
                           (x)))
                      :allow-failure t))))

(with-test (:name :fasl-policy-notes)
  (with-scratch-file (fasl "fasl")
    (with-scratch-file (src "lisp")
      (with-open-file (f src :direction :output :if-exists :supersede)
        (format f "~{~S~%~}"
                '((declaim (optimize (speed 3)))
                  (declaim (optimize (speed 3))) ; no-op
                  (defun note-testfn (x) (declare (optimize (speed 0))) x)
                  (eval-when (:compile-toplevel)
                    (restrict-compiler-policy 'debug 2 3)
                    (restrict-compiler-policy 'debug 2 3)) ; no-op
                  (eval-when (:compile-toplevel)
                    (set-macro-policy '((speed 0) (safety 3)))
                    (set-macro-policy '((speed 0) (safety 3)))) ; no-op
                  (eval-when (:compile-toplevel)
                    (restrict-compiler-policy 'safety 0 3)
                    (restrict-compiler-policy 'debug 0 3))
                  (eval-when (:compile-toplevel)
                    (set-macro-policy nil)))))
      (with-compilation-unit (:policy '(optimize (speed 1) (safety 1) (debug 1)
                                                 (space 1) (compilation-speed 1))
                              :override t)
        ;; W-C-U rebinds *policy-min* and *policy-max* keeping this test pure.
        ;; Shouldn't it also rebind *MACRO-POLICY* so we don't have to here?
        (let ((sb-c::*macro-policy* nil))
          (restrict-compiler-policy 'safety 2)
          (set-macro-policy '((debug 2)))
          (compile-file src :output-file fasl :verbose nil :print nil))))
    (let* ((notes (make-array 10 :fill-pointer 0 :adjustable t))
           (sb-fasl::*fasl-note-handler*
            (lambda (note)
              (vector-push-extend
               (ecase (car note)
                 (optimize
                  (cons 'optimize (remove 'sb-c::instrument-consing (cdr note) :key #'car)))
                 ((set-macro-policy restrict-compiler-policy) note))
               notes))))
      (load fasl :verbose nil)
      (assert (equal (coerce notes 'list)
                     '((optimize (sb-c::inhibit-warnings 1)
                                 (speed 1) (space 1) (safety 1) (debug 1)
                                 (compilation-speed 1))
                       (restrict-compiler-policy ((safety 2)) nil)
                       (set-macro-policy (debug 2))
                       (optimize (sb-c::inhibit-warnings 1)
                                 (speed 3) (space 1) (safety 1) (debug 1)
                                 (compilation-speed 1))
                       (restrict-compiler-policy ((safety 2) (debug 2)) nil)
                       (set-macro-policy (speed 0) (safety 3))
                       (restrict-compiler-policy ((debug 2)) nil)
                       (restrict-compiler-policy nil nil)
                       (set-macro-policy)))))))
