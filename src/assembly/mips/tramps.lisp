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
    ((:temp nl0 unsigned-reg nl0-offset)
     (:temp lra descriptor-reg lra-offset))
  (progn nl0) ; "use" it. Don't know if it's needed, and don't care to know.
  (inst word simple-fun-widetag)
  (inst word (make-fixup 'undefined-tramp-tagged
                          :assembly-routine))
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst word nil-value))

  UNDEFINED-TRAMP
  ;; Point reg_CODE to the header and tag it as function, since
  ;; the debugger regards a function pointer in reg_CODE which
  ;; doesn't point to a code object as undefined function.
  (inst li code-tn (make-fixup 'undefined-tramp-tagged
                               :assembly-routine))
  (storew ocfp-tn cfp-tn 0)
  (storew lra cfp-tn 1)
  (error-call nil 'undefined-fun-error fdefn-tn))

(define-assembly-routine
    (xclosure-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export closure-tramp
                               (closure-tramp-tagged
                                (+ xclosure-tramp
                                   fun-pointer-lowtag))))
    ()
  (inst word simple-fun-widetag)
  (inst word (make-fixup 'closure-tramp-tagged
                         :assembly-routine))
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst word nil-value))

  CLOSURE-TRAMP
  (loadw lexenv-tn fdefn-tn fdefn-fun-slot other-pointer-lowtag)
  (loadw code-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
  (inst addu lip-tn code-tn (- (* simple-fun-insts-offset n-word-bytes) fun-pointer-lowtag))
  (inst j lip-tn)
  (inst nop))

(define-assembly-routine
    (xfuncallable-instance-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export (funcallable-instance-tramp
                                (+ xfuncallable-instance-tramp
                                   fun-pointer-lowtag))))
    ()
  (inst word simple-fun-widetag)
  (inst word (make-fixup 'funcallable-instance-tramp :assembly-routine))
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst word nil-value))

  (loadw lexenv-tn lexenv-tn funcallable-instance-function-slot fun-pointer-lowtag)
  (loadw code-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
  (inst addu lip-tn code-tn (- (* simple-fun-insts-offset n-word-bytes) fun-pointer-lowtag))
  (inst j lip-tn)
  (inst nop))

;;; The doubles come first, for their alignment.
(let* ((float-regs (loop for i from 20 to 30 by 2
                         collect (make-random-tn (sc-or-lose 'double-reg) i)))
       (regs (loop for i in '(16 17 18 19 20 21 22 23 30 28 31)
                   collect (make-random-tn (sc-or-lose 'any-reg) i)))
       (regs-start (* 8 (length float-regs)))
       (size (align-up (+ regs-start (* n-word-bytes (length regs))) 8)))
  (defun save-c-registers ()
    (inst subu nsp-tn size)
    (loop for tn in float-regs
          for offset from 0 by 8
          do (str-double tn nsp-tn offset))
    (loop for tn in regs
          for offset from regs-start by n-word-bytes
          do (inst sw tn nsp-tn offset))
    (inst addu (make-random-tn (sc-or-lose 'any-reg) cfunc-offset) nsp-tn size)
    (inst li null-tn nil-value))

  (defun return-to-c (&optional callback)
    (declare (ignore callback))
    (loop for tn in float-regs
          for offset from 0 by 8
          do (ld-double tn nsp-tn offset))
    (loop for tn in regs
          for offset from regs-start by n-word-bytes
          do (inst lw tn nsp-tn offset))
    (inst addu nsp-tn size)
    (inst j lip-tn)
    (inst nop)))

(defun load-current-thread (label)
  (declare (ignore label)))

(defun load-c-variable (reg name)
  (inst li reg (make-fixup name :foreign-dataref))
  (inst lw reg reg 0)
  (inst lw reg reg 0))

(defun save-lisp-context (thread)
  (storew bsp-tn thread thread-binding-stack-pointer-slot)
  (storew csp-tn thread thread-control-stack-pointer-slot)
  (storew cfp-tn thread thread-control-frame-pointer-slot)
  (storew csp-tn thread thread-ffcall-active-p-slot))

;;; Call the function in LEXENV with NARGS arguments at CFP, or the callback at
;;; offset LEXENV.
(defun call-lisp (&optional callback)
  (let ((temp (make-random-tn (sc-or-lose 'any-reg) nl3-offset))
        (result (make-random-tn (sc-or-lose 'any-reg) cfunc-offset)))
    (dolist (offset boxed-regs)
      (unless (member offset (list lexenv-offset ocfp-offset))
        (zeroize (make-random-tn (sc-or-lose 'descriptor-reg) offset))))
    (load-c-variable cardbase-tn "gc_card_mark")
    (load-c-variable temp "all_threads")
    (pseudo-atomic (temp)
      (loadw bsp-tn temp thread-binding-stack-pointer-slot)
      (loadw csp-tn temp thread-control-stack-pointer-slot)
      (loadw ocfp-tn temp thread-control-frame-pointer-slot)
      (storew zero-tn temp thread-ffcall-active-p-slot))
    (cond (callback
           (move cfp-tn csp-tn)
           (load-symbol-value code-tn sb-alien::*alien-callback-functions*)
           (inst addu lip-tn code-tn lexenv-tn)
           (loadw lexenv-tn lip-tn))
          (t
           (loop for tn in *register-arg-tns*
                 for index from 0
                 do (loadw tn cfp-tn index))))
    (loadw code-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
    (inst addu lip-tn code-tn
          (- (* simple-fun-insts-offset n-word-bytes) fun-pointer-lowtag))
    (inst jal lra-tn lip-tn)
    (inst nop)
    (unless callback
      (without-scheduling ()
        (inst move csp-tn ocfp-tn)    ; multiple values
        (inst nop)))
    (load-c-variable temp "all_threads")
    (pseudo-atomic (temp)
      (save-lisp-context temp))
    (cond (callback
           (inst move result (make-random-tn (sc-or-lose 'any-reg) nl0-offset))
           (inst move (make-random-tn (sc-or-lose 'any-reg) nl4-offset)
                 (make-random-tn (sc-or-lose 'any-reg) nl1-offset)))
          (t
           (move result (first *register-arg-tns*))))))

(defun load-function-arguments ()
  (flet ((arg (offset)
           (make-random-tn (sc-or-lose 'any-reg) offset)))
    (move lexenv-tn (arg nl0-offset))
    (move cfp-tn (arg nl1-offset))
    (inst sll nargs-tn (arg nl2-offset) n-fixnum-tag-bits)))

;;; Call the C function in CFUNC. The VOP has put the arguments where C expects
;;; them.
(define-assembly-routine (call-into-c (:return-style :none))
    ((:temp cfunc any-reg cfunc-offset)
     (:temp nl0 any-reg nl0-offset)
     (:temp nl1 any-reg nl1-offset)
     (:temp nl4 any-reg nl4-offset)
     (:temp thread any-reg l0-offset))  ; C preserves this
  ;; Make a frame.
  (move ocfp-tn cfp-tn)
  (move cfp-tn csp-tn)
  (inst addu csp-tn cfp-tn 32)
  (storew ocfp-tn cfp-tn ocfp-save-offset)
  (storew lip-tn cfp-tn lra-save-offset)
  (storew code-tn cfp-tn 2)
  (storew (make-random-tn (sc-or-lose 'any-reg) gp-do-not-use-offset) cfp-tn 3)
  (load-c-variable thread "all_threads")
  (pseudo-atomic (nl4)
    (save-lisp-context thread))
  ;; Position-independent code finds its address in $25.
  (without-scheduling ()
    (inst jal cfunc)
    (inst move cardbase-tn cfunc))
  (inst lw (make-random-tn (sc-or-lose 'any-reg) gp-do-not-use-offset)
        cfp-tn (* 3 n-word-bytes))
  (move nl0 cfunc)                      ; the results
  (move nl1 nl4)
  ;; C has saved these where the GC doesn't see them. The others are no objects.
  (dolist (offset boxed-regs)
    (unless (member offset (list nfp-offset ocfp-offset l0-offset))
      (inst li (make-random-tn (sc-or-lose 'any-reg) offset) 0)))
  (pseudo-atomic (nl4)
    (inst lw bsp-tn thread (* thread-binding-stack-pointer-slot n-word-bytes))
    (inst lw lip-tn cfp-tn (* lra-save-offset n-word-bytes))
    (inst lw code-tn cfp-tn (* 2 n-word-bytes))
    (storew zero-tn thread thread-ffcall-active-p-slot))
  (move csp-tn cfp-tn)
  (load-c-variable cardbase-tn "gc_card_mark")
  (without-scheduling ()
    (inst j lip-tn)
    (inst move cfp-tn ocfp-tn)))

;;; C calls this to run what a pseudo-atomic section has deferred.
(define-assembly-routine do-pending-interrupt ()
  (inst break 0 pending-interrupt-trap))
