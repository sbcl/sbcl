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

;;; The frame has the register window and the return address.
(let ((size (* 18 n-word-bytes)))
  (defun save-c-registers ()
    (inst save nsp-tn nsp-tn (- size))
    (inst t :t 3)                       ; flush C's register windows
    (storew lip-tn nsp-tn 17)
    (inst li null-tn nil-value))

  (defun return-to-c (&optional callback)
    (declare (ignore callback))
    (loadw lip-tn nsp-tn 17)
    (without-scheduling ()
      (inst j lip-tn 8)
      (inst restore zero-tn zero-tn zero-tn))))

(defun load-current-thread (label)
  (declare (ignore label)))

(defun save-lisp-context ()
  (storew bsp-tn thread-tn thread-binding-stack-pointer-slot)
  (storew csp-tn thread-tn thread-control-stack-pointer-slot)
  (storew cfp-tn thread-tn thread-control-frame-pointer-slot)
  (storew csp-tn thread-tn thread-ffcall-active-p-slot))

;;; Call the function in LEXENV with NARGS arguments at CFP, or the callback at
;;; offset CFP.
(defun call-lisp (&optional callback)
  (flet ((reg (offset)
           (make-random-tn (sc-or-lose 'any-reg) offset)))
    (let ((temp (reg cfunc-offset))
          (lexenv (reg lexenv-offset))
          (result (reg 24)))            ; %i0
      (when callback
        (dotimes (i 6)
          (move (reg (+ nl0-offset i)) (reg (+ 24 i))))
        (move nargs-tn (reg 30))        ; the stack arguments
        (move lexenv cfp-tn))
      (dolist (offset boxed-regs)
        (unless (= offset lexenv-offset)
          (move (reg offset) zero-tn)))
      (inst li thread-tn (make-fixup "all_threads" :foreign-dataref))
      (loadw thread-tn thread-tn)
      (loadw thread-tn thread-tn)
      (pseudo-atomic (temp)
        (storew zero-tn thread-tn thread-ffcall-active-p-slot)
        (loadw bsp-tn thread-tn thread-binding-stack-pointer-slot)
        (loadw csp-tn thread-tn thread-control-stack-pointer-slot)
        (loadw ocfp-tn thread-tn thread-control-frame-pointer-slot))
      (cond (callback
             (move cfp-tn csp-tn)
             (load-symbol-value code-tn sb-alien::*alien-callback-functions*)
             (inst ld lexenv code-tn lexenv))
            (t
             (loop for tn in *register-arg-tns*
                   for index from 0
                   do (loadw tn cfp-tn index))))
      (loadw lip-tn lexenv closure-fun-slot fun-pointer-lowtag)
      (without-scheduling ()
        (inst jal lra-tn lip-tn
              (- (* simple-fun-insts-offset n-word-bytes) fun-pointer-lowtag))
        (inst nop)
        (unless callback
          (inst move csp-tn ocfp-tn)    ; multiple values
          (inst nop)))
      (pseudo-atomic (temp)
        (save-lisp-context))
      (cond (callback
             (move result (reg nl0-offset))
             (move (reg 25) (reg nl1-offset)))
            (t
             (move result (first *register-arg-tns*)))))))

(defun load-function-arguments ()
  (flet ((arg (n)
           (make-random-tn (sc-or-lose 'any-reg) (+ 24 n))))
    (move cfp-tn (arg 1))
    (move (make-random-tn (sc-or-lose 'any-reg) lexenv-offset) (arg 0))
    (inst sll nargs-tn (arg 2) n-fixnum-tag-bits)))

;;; Call the C function in CFUNC. The VOP has put the arguments where C expects
;;; them.
(define-assembly-routine (call-into-c (:return-style :none))
    ((:temp cfunc any-reg cfunc-offset)
     (:temp nl2 any-reg nl2-offset)
     (:temp l0 any-reg l0-offset))
  ;; Make a frame.
  (move ocfp-tn cfp-tn)
  (move cfp-tn csp-tn)
  (inst add csp-tn 32)
  (storew ocfp-tn cfp-tn ocfp-save-offset)
  (storew lip-tn cfp-tn lra-save-offset)
  (storew code-tn cfp-tn 2)
  (pseudo-atomic (l0)
    (save-lisp-context))
  ;; C doesn't preserve the global registers. The linkage table uses L0.
  (without-scheduling ()
    (inst jal lra-tn cfunc)
    (inst move nargs-tn thread-tn))
  (move thread-tn nargs-tn)
  (inst li null-tn nil-value)
  (pseudo-atomic (nl2)
    (storew zero-tn thread-tn thread-ffcall-active-p-slot)
    (loadw bsp-tn thread-tn thread-binding-stack-pointer-slot)
    (loadw csp-tn thread-tn thread-control-stack-pointer-slot)
    (loadw cfp-tn thread-tn thread-control-frame-pointer-slot)
    (loadw lip-tn cfp-tn lra-save-offset)
    (loadw code-tn cfp-tn 2))
  (move csp-tn cfp-tn)
  (without-scheduling ()
    (inst j lip-tn 8)
    (inst move cfp-tn ocfp-tn)))

;;; C calls this to run what a pseudo-atomic section has deferred.
(define-assembly-routine (do-pending-interrupt (:return-style :none)) ()
  (inst unimp pending-interrupt-trap)
  ;; C's return address is in %o7.
  (inst j (make-random-tn (sc-or-lose 'any-reg) lra-offset) 8)
  (inst nop))
