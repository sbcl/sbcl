;;;; OS interface functions for SBCL common to all target OSes

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-SYS")

(define-load-time-global %*init-conditions* ())

;; If a future SBCL is able to initialize these variables without ever
;; having problems, this could become a no-op that returns NIL.
(defun finish-initialization-warnings ()
  "Call WARN on any deferred warnings encountered during Lisp initialization,
then clear those warnings. Returns true if any warnings are reported."
  (when %*init-conditions*
    (mapc #'warn %*init-conditions*)
    (setq %*init-conditions* ())
    t))

(defmacro init-var-ignoring-errors (variable
                                    form
                                    &key default
                                         explanation
                                         (condition 'error))
  `(setf ,variable
         (handler-case ,form
           (,condition (c)
             (let ((default ,default))
               (push
                (make-condition
                 'simple-warning
                 :format-control
                 "Error initializing ~a~@[ ~a~]:~@
                  ~a
                  ~% Using ~s instead."
                 :format-arguments
                 (list ',variable
                  ,explanation
                  c
                  default))
                %*init-conditions*)
               default)))))

;;; If something ever needs to be done differently for one OS, then
;;; split out the different part into per-os functions.

(define-load-time-global *core-string* "")
(define-load-time-global *core-pathname* nil
    "The absolute pathname of the running SBCL core.")
(define-load-time-global *software-version* nil)
;; This is intended solely as an internal helper for saving an
;; executable when we can only get a relative sbcl_runtime.
(define-load-time-global *runtime-string* nil)
(define-load-time-global *runtime-pathname* nil
    "An absolute pathname of the running SBCL runtime, or NIL if
this cannot be determined. Used by the fasl dumper and to save
standalone executables. Users may assign this variable, but should
make sure that the value names the currently-running runtime file.")
(define-load-time-global *sbcl-homedir-pathname* nil)

(defun os-deinit ()
  (setf *default-pathname-defaults* (make-trivial-default-pathname)
        *core-string* ""
        *runtime-string* nil
        *software-version* nil
        *runtime-pathname* nil
        *core-pathname* nil
        *posix-argv* nil
        *sbcl-homedir-pathname* nil
        %*init-conditions* ())
  (sb-impl:%makunbound '*machine-version*))

(defun os-cold-init-or-reinit ()
  (/show0 "entering OS-COLD-INIT-OR-REINIT")
  (/show0 "setting *CORE-STRING*")
  (init-var-ignoring-errors
   *core-string*
   (possibly-base-stringize
    (sb-alien:extern-alien "core_string" sb-alien:c-string))
   :default "")
  (/show0 "setting *POSIX-ARGV*")
  (init-var-ignoring-errors
   *posix-argv*
   (loop for i from 0
         for arg =
         (sb-alien:deref (sb-alien:extern-alien posix_argv
                          (* (sb-alien:c-string #+win32 :external-format #+win32 :ucs-2)))
                         i)
         while arg
         collect (possibly-base-stringize arg)))
  (/show0 "setting *DEFAULT-PATHNAME-DEFAULTS*")
  ;; Temporary value, so that #'PARSE-NATIVE-NAMESTRING won't blow up
  ;; when we call it below.
  (setf *default-pathname-defaults* (make-trivial-default-pathname))
  (init-var-ignoring-errors
   *default-pathname-defaults*
   (let* ((cwd (sb-unix:posix-getcwd/)))
     #-win32
     (if (sb-unix:unix-access cwd sb-unix:x_ok)
         (parse-native-namestring cwd)
         (simple-perror "access"))
     ;; IDK if the cwd be inaccessible on Windows, but we've not
     ;; guarded against it so far.
     #+win32
     (parse-native-namestring cwd))
   :default *default-pathname-defaults*
   :explanation "with the current directory")
  (/show0 "setting *CORE-PATHNAME*")
  ;; TODO: this can be relative when *D-P-D* is #P"", but we've always
  ;; documented the value as absolute. (Unlike *RUNTIME-PATHNAME*,
  ;; where we have a known, internal use that actually wants an
  ;; absolute pathname, nothing in SBCL uses *CORE-PATHNAME*. So it's
  ;; unclear whether we should conform to or relax the docstring.)
  (setf *core-pathname* (merge-pathnames (native-pathname *core-string*)))
  (/show0 "setting *RUNTIME-STRING*")
  (init-var-ignoring-errors
   *runtime-string*
   (let ((string (sb-alien:extern-alien "sbcl_runtime" sb-alien:c-string)))
     ;; sbcl_runtime can sometimes be NULL.
     (when string (possibly-base-stringize string))))
  (/show0 "setting *RUNTIME-PATHNAME*")
  (init-var-ignoring-errors
   *runtime-pathname*
   (let ((pathname (when *runtime-string* (native-pathname *runtime-string*))))
     ;; We've documented *RUNTIME-PATHNAME* as absolute, and don't
     ;; want to output relative pathnames in FASL shebang lines.
     (when (and pathname (eql :absolute (car (pathname-directory pathname))))
       pathname)))
  (init-var-ignoring-errors
   *sbcl-homedir-pathname* (sb-impl::%sbcl-homedir-pathname))
  (/show0 "leaving OS-COLD-INIT-OR-REINIT"))
