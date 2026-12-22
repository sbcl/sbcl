;;;; the routines that C code calls to run Lisp functions

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")

;;; The backend's tramps.lisp defines
;;;  SAVE-C-REGISTERS, which also puts the address of the caller's stack
;;;   arguments in CALLBACK-STACK-ARGS-TN
;;;  RETURN-TO-C, which does the reverse
;;;  LOAD-CURRENT-THREAD, which jumps to LABEL as a fallback
;;;  CALL-LISP, which switches to Lisp and calls a Lisp function
;;;  LOAD-FUNCTION-ARGUMENTS, which gets CALL-LISP's arguments from C's
;;;  LOAD-CALLBACK-REGISTERS and STORE-CALLBACK-REGISTERS, which copy the
;;;   registers with the arguments or results of a callback from or to the frame
;;;   that is CALL-ALIEN-CALLBACK's argument
;;;  CALL-WITH-CALLBACK-REGISTERS, which calls a C function with such a frame

;;; The stub that C calls loads the offset of the callback's function in
;;; *ALIEN-CALLBACK-FUNCTIONS* and jumps here. The function takes its arguments
;;; from C's argument registers, and leaves its results in C's result registers.
;;;
;;; On x86-64, this comes before the other routines because the branch predictor
;;; mixes up addresses with the same low 32 bits, and the stubs in static space
;;; start at a higher offset than this has in text space.
(define-assembly-routine (alien-callback-entry (:return-style :none)) ()
  (save-c-registers)
  (load-current-thread FOREIGN-THREAD)
  (call-lisp t)
  (return-to-c t)
  FOREIGN-THREAD
  #+sb-thread
  (progn
    (call-with-callback-registers "callback_in_foreign_thread")
    (return-to-c t)))

#+sb-thread
(define-assembly-routine (call-alien-callback (:return-style :none)) ()
  (save-c-registers)
  (load-callback-registers)
  (call-lisp t)
  (store-callback-registers)
  (return-to-c))

(define-assembly-routine (call-into-lisp (:return-style :none)) ()
  (save-c-registers)
  (load-function-arguments)
  (call-lisp)
  (return-to-c))

;;; The main thread switches to its own stack.
#+(and (or x86 x86-64) (not (or win32 darwin)))
(define-assembly-routine (call-into-lisp-first-time (:return-style :none)) ()
  (save-c-registers t)
  (load-function-arguments)
  (call-lisp)
  (return-to-c))
