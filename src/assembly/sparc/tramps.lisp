;;;; Undefined-function and closure trampoline definitions

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-VM")

(define-assembly-routine
    (xundefined-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export (undefined-tramp
                                (+ xundefined-tramp fun-pointer-lowtag))))
    ((:temp cname-tn descriptor-reg cname-offset))
  (without-scheduling ()
    (inst word simple-fun-widetag)
    (inst word (make-fixup 'undefined-tramp :assembly-routine))
    (dotimes (i (- simple-fun-insts-offset 2))
      (inst word nil-value))

    ;; Make a frame for the debugger, which regards a function pointer
    ;; in CODE that isn't in a code object as an undefined function.
    (move code-tn lip-tn)
    (storew ocfp-tn cfp-tn ocfp-save-offset)
    (storew lra-tn cfp-tn lra-save-offset)
    (error-call nil 'undefined-fun-error cname-tn)))

(define-assembly-routine
    (xclosure-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export (closure-tramp
                                (+ xclosure-tramp fun-pointer-lowtag))))
    ((:temp lexenv-tn descriptor-reg lexenv-offset)
     (:temp cname-tn descriptor-reg cname-offset))
  (without-scheduling ()
    (inst word simple-fun-widetag)
    (inst word (make-fixup 'closure-tramp :assembly-routine))
    (dotimes (i (- simple-fun-insts-offset 2))
      (inst word nil-value))

    (loadw lexenv-tn cname-tn fdefn-fun-slot other-pointer-lowtag)
    (loadw lip-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
    (inst j lip-tn (- (ash simple-fun-insts-offset word-shift)
                      fun-pointer-lowtag))
    (inst nop)))

(define-assembly-routine
    (xfuncallable-instance-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export (funcallable-instance-tramp
                                (+ xfuncallable-instance-tramp
                                   fun-pointer-lowtag))))
    ((:temp lexenv-tn descriptor-reg lexenv-offset))
  (without-scheduling ()
    (inst word simple-fun-widetag)
    (inst word (make-fixup 'funcallable-instance-tramp :assembly-routine))
    (dotimes (i (- simple-fun-insts-offset 2))
      (inst word nil-value))

    (loadw lexenv-tn lexenv-tn funcallable-instance-function-slot fun-pointer-lowtag)
    (loadw lip-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
    (inst j lip-tn (- (ash simple-fun-insts-offset word-shift)
                      fun-pointer-lowtag))
    (inst nop)))
