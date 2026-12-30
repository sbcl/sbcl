;;;; Undefined-function and closure trampoline definitions

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-VM")

(define-assembly-routine
    (xundefined-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export undefined-tramp
                               (undefined-tramp-tagged
                                (+ xundefined-tramp
                                   fun-pointer-lowtag))))
    ((:temp fdefn-tn descriptor-reg fdefn-offset))
  (inst word simple-fun-widetag) ;; header
  (inst word (make-fixup 'undefined-tramp-tagged :assembly-routine)) ;; self
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst word nil-value))

  UNDEFINED-TRAMP
  (inst addi code-tn lip-tn (- other-pointer-lowtag
                               (ash simple-fun-insts-offset word-shift)))

  (inst cmpwi nargs-tn 16)
  (inst bgt NO-STACK-ARGS)
  (inst addi csp-tn cfp-tn 16)
  (inst b FINISH-FRAME-SETUP)
  NO-STACK-ARGS
  (inst add csp-tn cfp-tn nargs-tn)
  FINISH-FRAME-SETUP
  (storew ocfp-tn cfp-tn 0)
  (inst mflr lra-tn)
  (storew lra-tn cfp-tn 1)
  (error-call nil 'undefined-fun-error fdefn-tn))

(define-assembly-routine
    (closure-tramp (:return-style :none)
                   (:align n-lowtag-bits))
    ((:temp fdefn-tn descriptor-reg fdefn-offset))
  (loadw lexenv-tn fdefn-tn fdefn-fun-slot other-pointer-lowtag)
  (loadw code-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
  (inst addi lip-tn code-tn (- (ash simple-fun-insts-offset word-shift)
                               fun-pointer-lowtag))
  (inst mtctr lip-tn)
  (inst bctr))

(define-assembly-routine
    (xfuncallable-instance-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export (funcallable-instance-tramp
                                (+ xfuncallable-instance-tramp
                                   fun-pointer-lowtag))))
    ((:temp fdefn-tn descriptor-reg fdefn-offset))
  (inst word simple-fun-widetag)
  (inst word (make-fixup 'funcallable-instance-tramp :assembly-routine))
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst word nil-value))

  (loadw lexenv-tn lexenv-tn funcallable-instance-function-slot fun-pointer-lowtag)
  (loadw fdefn-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
  (inst addi lip-tn fdefn-tn (- (ash simple-fun-insts-offset word-shift)
                                fun-pointer-lowtag))
  (inst mtctr lip-tn)
  (inst bctr))

(define-assembly-routine (call-into-c (:return-style :none)) ()
  (let ((flag (make-reg-tn nl3-offset))) ; what the runtime expects in a trap
    (inst mtctr (make-reg-tn cfunc-offset))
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
    (inst bctrl)
    (load-null)
    (inst li zero-tn 0)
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
