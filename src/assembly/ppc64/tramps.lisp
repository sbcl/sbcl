;;;; Undefined-function and closure trampoline definitions

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-VM")

(define-assembly-routine
    (xundefined-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export undefined-tramp
                               (undefined-tramp-tagged ; can this junk go away?
                                (+ xundefined-tramp
                                   fun-pointer-lowtag))))
    ;; I very much suspect this doesn't have to be wired to fdefn-tn any more.
    ;; (Same goes for funcallable-instance-tramp)
    ((:temp fdefn-tn descriptor-reg fdefn-offset))
  (inst dword simple-fun-widetag) ;; header
  (inst dword (make-fixup 'undefined-tramp-tagged :assembly-routine)) ;; self
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst dword nil-value))

  UNDEFINED-TRAMP
  ;; I see no purpose to computing CODE-TN here. Normally we need it in order
  ;; to load header constants since there is no PC-relative load form,
  ;; but there are no constants, and this routine can't be GC'ed so it's
  ;; not for that either.
  (inst addi code-tn lip-tn (- (ash simple-fun-insts-offset word-shift)))

  (inst cmpwi nargs-tn (fixnumize register-arg-count))
  (inst bgt NO-STACK-ARGS)
  (inst addi csp-tn cfp-tn (* register-arg-count n-word-bytes))
  (inst b FINISH-FRAME-SETUP)
  NO-STACK-ARGS
  (inst add csp-tn cfp-tn nargs-tn)
  FINISH-FRAME-SETUP
  (storew ocfp-tn cfp-tn 0)
  (inst mflr lra-tn)
  (storew lra-tn cfp-tn 1)
  (error-call nil 'undefined-fun-error fdefn-tn))

(define-assembly-routine
    (xfuncallable-instance-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export funcallable-instance-tramp))
    ()
  (inst dword simple-fun-widetag)
  (inst dword (make-fixup 'funcallable-instance-tramp :assembly-routine))
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst dword nil-value))

  FUNCALLABLE-INSTANCE-TRAMP
  (loadw lexenv-tn lexenv-tn funcallable-instance-function-slot fun-pointer-lowtag)
  (loadw lip-tn lexenv-tn closure-fun-slot fun-pointer-lowtag) ; RAW ADDR
  (inst mtctr lip-tn)
  (inst bctr))

;;; This is the super-slow out-of-line allocator in which all allocations
;;; go through C. It acts like CALL-INTO-C without affecting the pseudo-atomic
;;; state or any CPU register except the one into which allocation occurs.
;;; We use a static area in which to perform the spill/restore just prior to
;;; this code, making it accessible relative to the instruction pointer on entry.
#+nil
(define-assembly-routine
    (xalloc-tramp (:return-style :raw)
                  (:align n-lowtag-bits)
                  (:export (alloc-tramp (+ xalloc-tramp (* 68 n-word-bytes)))))
    ((:temp r0 unsigned-reg 0)
     (:temp machine-sp unsigned-reg 1)
     (:temp r2 unsigned-reg 2)
     (:temp r3 unsigned-reg 3)
     (:temp r12 unsigned-reg 12)
     (:temp lip unsigned-reg 31))      ; lisp LIP reg needn't be saved
  ;; Reserve space for spilling 32 GPRs, 32 FPRs, the argument/result,
  ;; the link register, and the caller's link register (already spilled).
  ;; And double-lispword align the start of the routine.
  ;; This works only because alloc-tramp is not re-entrant
  ;; and we're not using threads (yet).
  (inst .skip (* 68 n-word-bytes))
  (flet ((reg (offset sc)
           (make-random-tn (sc-or-lose sc) offset)))
    ;;  -8 = arg
    ;; -16 = caller's LR spill (for calling into me)
    ;; -24 = my LR spill (for calling out to C)
    ;; -32 ... = GPR/FPR spill
    (let ((disp -24))
      (dotimes (i 32)
        (inst stfd (reg i 'double-reg) lip (decf disp 8)))
      ;; don't bother saving LIP register, we'll reload it as a constant
      (dotimes (i 31)
        (inst std (reg i 'unsigned-reg) lip (decf disp 8))))
    ;; Everything else has been spilled now, except CTR which is volatile across calls.
    ;; Store the LR that we received in the normal save location of 16(sp).
    ;; This works because whenever Lisp adjusts the C stack pointer, it reserves
    ;; the mandatory 4 words.
    (inst mflr r0)
    (inst std r0 machine-sp 16)
    ;; Allocate a new minimal C frame.
    (inst stdu machine-sp machine-sp -32)
    (inst lr r12 (make-fixup "alloc" :foreign))
    ;; We assume that little-endian machines use V2 of the ABI.
    ;; In V2 you can call a function via its global entry point
    ;; without loading r2. Just r12 is enough, because the callee
    ;; can compute r2 from r12 if it needs to.
    ;; big-endian would more accurately be: if this is the v1 ABI
    #+big-endian (progn (inst ld r2 r12 8) ; TODO: SEE WHAT HAPPENS IF WE DON'T DO THIS AT ALL
                        (inst ld r12 r12 0))
    ;; load the size argument into the first C argument register
    (inst ld r3 lip -8)

    (inst mtctr r12)
    (inst bctrl)
    ;; We're back.
    (inst mtctr r3) ; stash the result in a reg that won't be clobbered
    ;; Reload a pointer to this asm routine
    (inst addi lip null-tn (make-fixup 'alloc-tramp :assembly-routine))
    ;; Restore the return address from the caller's frame.
    ;; 'sp' hasn't been restored yet, so add our frame size.
    (inst ld r0 machine-sp (+ 32 16))
    (inst mtlr r0)
    ;; Restore all registers except LIP (register 31).
    ;; LIP is a lisp-volatile register for lisp.
    ;; Also note that we implicitly restore r1 (the C stack pointer)
    ;; so there is no "add 1, 1, 32" to undo the 'stdu'.
    (let ((disp -24))
      (dotimes (i 32)
        (inst lfd (reg i 'double-reg) lip (decf disp 8)))
      (dotimes (i 31)
        (inst ld (reg i 'unsigned-reg) lip (decf disp 8))))
    ;; Return is automatic
    ))

;;; Call the C function in CFUNC. The VOP has put the arguments where C expects
;;; them.
(define-assembly-routine (call-into-c (:return-style :none)) ()
  (let ((cfunc (make-reg-tn cfunc-offset))
        (rtoc (make-reg-tn rtoc-offset))
        (flag (make-reg-tn nl3-offset))) ; what the runtime expects in a trap
    #-ppc64-elfv1
    (inst mtctr cfunc)
    (inst mflr lip-tn)
    ;; Make a frame.
    (move ocfp-tn cfp-tn)
    (move cfp-tn csp-tn)
    (inst addi csp-tn csp-tn 32)
    (storew ocfp-tn cfp-tn ocfp-save-offset)
    (storew lip-tn cfp-tn lra-save-offset)
    (storew code-tn cfp-tn 2)
    (move nargs-tn flag)                ; an argument
    (pseudo-atomic (flag :sync nil)
      (save-lisp-context))
    (move flag nargs-tn)
    (storew rtoc nsp-tn 3)
    #+ppc64-elfv1                       ; a function descriptor
    (progn
      (loadw rtoc cfunc 1)
      (loadw cfunc cfunc)
      (inst mtctr cfunc))
    (inst bctrl)
    (load-null)
    (loadw rtoc nsp-tn 3)
    ;; C has saved these where the GC doesn't see them. OCFP is no object.
    (dolist (offset boxed-regs)
      (unless (= offset ocfp-offset)
        (inst li (make-reg-tn offset) 0)))
    (pseudo-atomic (flag :sync nil)
      (storew code-tn thread-base-tn thread-ffcall-active-p-slot) ; 0
      (loadw bsp-tn thread-base-tn thread-binding-stack-pointer-slot)
      (loadw lip-tn cfp-tn lra-save-offset)
      (loadw code-tn cfp-tn 2)
      ;; The debugger wants a valid LR after this.
      (inst mtlr lip-tn))
    (move csp-tn cfp-tn)
    (move cfp-tn ocfp-tn)
    (inst blr)))
