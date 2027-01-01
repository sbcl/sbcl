;;;; Undefined-function and closure trampoline definitions

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-VM")

(define-assembly-routine
    (undefined-tramp (:return-style :none))
    ()
  (inst str lr-tn (@ cfp-tn 8))
  (emit-error-break nil cerror-trap (error-number-or-lose 'undefined-fun-error)
                    (list lexenv-tn))
  (loadw lr-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
  (inst add lr-tn lr-tn 4)
  (inst br lr-tn))

(define-assembly-routine
    (undefined-alien-tramp (:return-style :none))
    ((:temp r9-tn unsigned-reg r9-offset))
  (inst str lr-tn (@ cfp-tn 8))
  (error-call nil 'undefined-alien-fun-error r9-tn))

(define-assembly-routine
    (closure-tramp (:return-style :none))
    ()
  (inst str lr-tn (@ cfp-tn 8))
  (loadw lexenv-tn lexenv-tn fdefn-fun-slot other-pointer-lowtag)
  (loadw lr-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
  (inst add lr-tn lr-tn 4)
  (inst br lr-tn))

(define-assembly-routine
    (funcallable-instance-tramp (:return-style :none))
    ()
  (inst str lr-tn (@ cfp-tn 8))
  (loadw lexenv-tn lexenv-tn funcallable-instance-function-slot fun-pointer-lowtag)
  (loadw lr-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
  (inst add lr-tn lr-tn 4)
  (inst br lr-tn))

(flet ((regs (sc from to)
         (loop for offset from from to to
               collect (make-random-tn (sc-or-lose sc) offset))))
  (defun c-saved-regs ()
    (append (regs 'any-reg 19 30) (regs 'double-reg 8 15)))
  (defun callback-regs ()
    (append (list ocfp-tn nargs-tn) (regs 'any-reg 0 9) (regs 'double-reg 0 7)))
  ;; All that C may change but TMP-TN. It saves R9, which is here to have pairs,
  ;; and the low halves of some SIMD registers.
  (defun c-unsaved-regs ()
    (append (regs 'any-reg 0 8) (regs 'any-reg 10 19) (list lr-tn)
            (regs 'complex-double-reg 0 31))))

(defun regs-size (regs)
  (loop for reg in regs
        sum (if (sc-is reg complex-double-reg) 16 8)))

(defun store-regs (regs base)
  (loop with offset = 0
        for (a b) on regs by #'cddr
        do (inst stp a b (@ base offset))
           (incf offset (regs-size (list a b)))))

(defun load-regs (regs base)
  (loop with offset = 0
        for (a b) on regs by #'cddr
        do (inst ldp a b (@ base offset))
           (incf offset (regs-size (list a b)))))

(defun push-regs (regs)
  (inst sub nsp-tn nsp-tn (regs-size regs))
  (store-regs regs nsp-tn))

(defun pop-regs (regs)
  (load-regs regs nsp-tn)
  (inst add nsp-tn nsp-tn (regs-size regs)))

;;; The GC looks at these once it thinks that this is Lisp code.
(defun clear-boxed-regs ()
  (dolist (reg descriptor-regs)
    (inst mov (make-random-tn (sc-or-lose 'descriptor-reg) reg) 0)))

(defun save-c-registers ()
  (push-regs (c-saved-regs))
  (inst add nargs-tn nsp-tn (regs-size (c-saved-regs)))
  ;; From the stub of a callback
  (inst mov ocfp-tn (make-random-tn (sc-or-lose 'any-reg) 17))
  #-relocatable-static-space
  (load-immediate-word null-tn nil-value)
  #+relocatable-static-space
  (progn
    (load-foreign-symbol null-tn "STATIC_SPACE_START" :dataref t)
    (inst ldr null-tn (@ null-tn))
    (inst add null-tn null-tn (- nil-value static-space-start))))

(defun return-to-c (&optional callback)
  (declare (ignore callback))
  (pop-regs (c-saved-regs))
  (inst ret))

(defun call-with-callback-registers (name &optional result)
  (push-regs (callback-regs))
  (inst mov-sp (make-random-tn (sc-or-lose 'any-reg) 0) nsp-tn)
  (invoke-foreign-routine name tmp-tn)
  (when result
    (move result (make-random-tn (sc-or-lose 'any-reg) 0)))
  (pop-regs (callback-regs)))

(defun load-current-thread (label)
  #+(and gcc-tls (not openbsd))
  (progn
    (load-symbol-value tmp-tn current-thread-offset)
    (inst mrs thread-tn #-darwin :tpidr_el0 #+darwin :tpidrro_el0)
    #+darwin (inst and thread-tn thread-tn (ldb (byte 64 0) -8))
    (inst ldr thread-tn (@ thread-tn tmp-tn)))
  #-(and gcc-tls (not openbsd))
  (call-with-callback-registers "find_lisp_thread" thread-tn)
  (inst cbz thread-tn label))

;;; Call the function in LEXENV, or the callback at offset OCFP.
(defun call-lisp (&optional callback)
  (when callback
    (clear-boxed-regs))
  (load-foreign-symbol cardtable-tn "gc_card_mark" :dataref t)
  (inst ldr cardtable-tn (@ cardtable-tn))
  (loadw-pair lr-tn thread-control-frame-pointer-slot
              csp-tn thread-control-stack-pointer-slot thread-tn)
  (move cfp-tn csp-tn)
  #+(or sb-safepoint nonstop-foreign-call)
  (assemble ()
    (loadw tmp-tn thread-tn thread-saved-csp-slot)
    (inst str tmp-tn (@ nsp-tn -16 :pre-index))
    (inst cbz tmp-tn IN-LISP)
    (storew zr-tn thread-tn thread-saved-csp-slot)
    IN-LISP)
  (storew zr-tn thread-tn thread-control-stack-pointer-slot)
  ;; Until then, the GC would scrub this.
  (inst str lr-tn (@ csp-tn))
  (when callback
    (load-symbol-value lexenv-tn sb-alien::*alien-callback-functions*)
    (inst ldr lexenv-tn (@ lexenv-tn ocfp-tn)))
  (loadw lr-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
  (inst blr lr-tn)
  (unless callback
    #-tls-based-mv-return               ; drop multiple values
    (inst csel csp-tn ocfp-tn csp-tn :eq)
    (inst mov (make-random-tn (sc-or-lose 'any-reg) 0) (first *register-arg-tns*)))
  (storew-pair cfp-tn thread-control-frame-pointer-slot
               csp-tn thread-control-stack-pointer-slot thread-tn)
  #+(or sb-safepoint nonstop-foreign-call)
  (assemble ()
    (inst ldr tmp-tn (@ nsp-tn 16 :post-index))
    (inst cbz tmp-tn IN-LISP)
    (storew tmp-tn thread-tn thread-saved-csp-slot)
    IN-LISP))

(defun load-function-arguments ()
  (destructuring-bind (function args count thread)
      (loop for offset below 4
            collect (make-random-tn (sc-or-lose 'any-reg) offset))
    (move thread-tn thread)
    (clear-boxed-regs)
    (move lexenv-tn function)
    (inst lsl nargs-tn count n-fixnum-tag-bits)
    (assemble ()
      (loop for tn in *register-arg-tns*
            for i from 0
            do (inst cmp nargs-tn (fixnumize i))
               (inst b :le CALL)
               (loadw tn args i))
      CALL)))

(defun load-callback-registers ()
  (destructuring-bind (frame thread)
      (loop for offset below 2
            collect (make-random-tn (sc-or-lose 'any-reg) offset))
    (inst str frame (@ nsp-tn -16 :pre-index))
    (move thread-tn thread)
    (move lr-tn frame)
    (load-regs (callback-regs) lr-tn)))

(defun store-callback-registers ()
  (inst ldr lr-tn (@ nsp-tn 16 :post-index))
  (store-regs (callback-regs) lr-tn))

;;; Call the C function in R9 for VOPs other than CALL-OUT. The VOP has put the
;;; arguments where C expects them.
(define-assembly-routine (call-into-c (:return-style :none))
    ((:temp r9 any-reg r9-offset)
     (:temp r10 any-reg r10-offset))
  ;; Make a frame.
  (inst stp cfp-tn lr-tn (@ csp-tn))
  (inst add r10 csp-tn (* 2 n-word-bytes))
  (move lexenv-tn lr-tn)
  (storew-pair csp-tn thread-control-frame-pointer-slot
               r10 thread-control-stack-pointer-slot thread-tn)
  #+(or sb-safepoint nonstop-foreign-call)
  (storew csp-tn thread-tn thread-saved-csp-slot)
  (inst blr r9)
  ;; C has saved these where the GC doesn't see them. The others are no objects.
  (dolist (offset (set-difference descriptor-regs
                                  (list r9-offset r10-offset lexenv-offset)))
    (inst mov (make-random-tn (sc-or-lose 'descriptor-reg) offset) 0))
  #+(or sb-safepoint nonstop-foreign-call)
  (storew zr-tn thread-tn thread-saved-csp-slot)
  (storew zr-tn thread-tn thread-control-stack-pointer-slot)
  (move lr-tn lexenv-tn)
  (inst ret))

;;; Call a C function from a pseudo-atomic section. The GC doesn't look at the
;;; registers then, so they can be on the number stack.
(defun call-c-pseudo-atomic (name)
  (let ((thread #+sb-thread thread-tn #-sb-thread tmp-tn))
    (flet ((load-thread ()
             #-sb-thread
             (progn
               (load-foreign-symbol thread "all_threads" :dataref t)
               (inst ldr thread (@ thread)))))
      (load-thread)
      (storew-pair cfp-tn thread-control-frame-pointer-slot
                   csp-tn thread-control-stack-pointer-slot thread)
      (invoke-foreign-routine name tmp-tn)
      (load-thread)
      (storew zr-tn thread thread-control-stack-pointer-slot))))

;;; The size is in TMP-TN, which the result replaces.
(macrolet ((def (name c-name &body arguments)
             `(define-assembly-routine (,name (:return-style :none))
                  ((:temp nl0 unsigned-reg nl0-offset)
                   (:temp nl1 unsigned-reg nl1-offset)
                   (:temp nl2 unsigned-reg nl2-offset))
                (declare (ignorable nl1 nl2))
                (push-regs (c-unsaved-regs))
                (inst mov nl0 tmp-tn)
                ,@arguments
                (call-c-pseudo-atomic ,c-name)
                (inst mov tmp-tn nl0)
                (pop-regs (c-unsaved-regs))
                (inst ret))))
  (def alloc-tramp "alloc" (inst mov nl1 0))
  (def sys-alloc-tramp "alloc" (inst mov nl1 2))
  (def list-alloc-tramp "alloc_list" (inst mov nl1 0))
  (def sys-list-alloc-tramp "alloc_list" (inst mov nl1 2))
  ;; For this it is the address of the values, which are at the top of the stack.
  (def listify-&rest "listify_rest_arg"
    (inst sub nl1 csp-tn tmp-tn)
    (inst mov nl2 0))
  (def sys-listify-&rest "listify_rest_arg"
    (inst sub nl1 csp-tn tmp-tn)
    (inst mov nl2 2)))

;;; The argument is in NL0. The VOP doesn't need NL1 any more.
(define-assembly-routine (switch-to-arena (:return-style :none))
    ((:temp nl1 unsigned-reg nl1-offset))
  (pseudo-atomic (nl1)
    (push-regs (c-unsaved-regs))
    (call-c-pseudo-atomic "switch_to_arena")
    (pop-regs (c-unsaved-regs)))
  (inst ret))

;;; The arguments are on the control stack.
#+debug-gc-barriers
(define-assembly-routine (check-barrier (:return-style :none))
    ((:temp nl0 unsigned-reg nl0-offset)
     (:temp nl1 unsigned-reg nl1-offset)
     (:temp nl2 unsigned-reg nl2-offset)
     (:temp nl3 unsigned-reg nl3-offset))
  (push-regs (list nl3 tmp-tn))
  (pseudo-atomic (nl3)
    (push-regs (c-unsaved-regs))
    (dolist (arg (list nl0 nl1 nl2))
      (inst ldr arg (@ csp-tn (- n-word-bytes) :pre-index)))
    (call-c-pseudo-atomic "check_barrier")
    (pop-regs (c-unsaved-regs)))
  (pop-regs (list nl3 tmp-tn))
  (inst ret))

;;; C calls this to run what a pseudo-atomic section has deferred.
(define-assembly-routine do-pending-interrupt ()
  (inst #-udf-breakpoints brk #+udf-breakpoints udf pending-interrupt-trap))

;;; Call a C function with one argument, on another stack. The arguments are that
;;; argument, the function and the end of the stack.
#+os-thread-stack
(define-assembly-routine (funcall1-switching-stack (:return-style :none))
    ((:temp function any-reg nl1-offset)
     (:temp stack any-reg nl2-offset))
  (inst stp cfp-tn lr-tn (@ nsp-tn -16 :pre-index))
  (inst mov-sp cfp-tn nsp-tn)           ; also C's frame pointer
  (inst mov-sp nsp-tn stack)
  (inst blr function)
  (inst mov-sp nsp-tn cfp-tn)
  (inst ldp cfp-tn lr-tn (@ nsp-tn 16 :post-index))
  (inst ret))
