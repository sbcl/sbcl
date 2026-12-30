;;;; Undefined-function and closure trampoline definitions

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-VM")

(define-assembly-routine
    (xundefined-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export (undefined-tramp
                                (+ xundefined-tramp fun-pointer-lowtag))))
    ((:temp lexenv-tn descriptor-reg lexenv-offset))
  (inst word simple-fun-widetag)
  (inst word (make-fixup 'undefined-tramp :assembly-routine))
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst word nil-value))

  (storew lr-tn cfp-tn lra-save-offset)
  (error-call nil 'undefined-fun-error lexenv-tn))

(define-assembly-routine
    (xundefined-alien-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export undefined-alien-tramp
                               (undefined-alien-tramp-tagged
                                (+ xundefined-alien-tramp
                                   fun-pointer-lowtag))))
    ((:temp r8 unsigned-reg r8-offset)
     (:temp r0 descriptor-reg r0-offset)
     (:temp r1 descriptor-reg r1-offset)
     (:temp r2 descriptor-reg r2-offset)
     (:temp lexenv descriptor-reg lexenv-offset))
  (inst word simple-fun-widetag)
  (inst word (make-fixup 'undefined-alien-tramp-tagged
                         :assembly-routine))
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst word nil-value))
  UNDEFINED-ALIEN-TRAMP
  ;; Zero out C arguments, they are not descriptors
  (inst mov r0 0)
  (inst mov r1 0)
  (inst mov r2 0)
  (inst mov lexenv 0)
  (storew lr-tn cfp-tn lra-save-offset)
  (error-call nil 'undefined-alien-fun-error r8))

(define-assembly-routine
    (xclosure-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export (closure-tramp
                                (+ xclosure-tramp fun-pointer-lowtag))))
    ((:temp lexenv descriptor-reg lexenv-offset)
     (:temp temp descriptor-reg r8-offset))
  (inst word simple-fun-widetag)
  (inst word (make-fixup 'closure-tramp :assembly-routine))
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst word nil-value))

  (loadw lexenv lexenv fdefn-fun-slot other-pointer-lowtag)
  (loadw temp lexenv closure-fun-slot fun-pointer-lowtag)
  (inst add pc-tn temp (- (* simple-fun-insts-offset n-word-bytes) fun-pointer-lowtag)))

(define-assembly-routine
    (xfuncallable-instance-tramp (:return-style :none)
                      (:align n-lowtag-bits)
                      (:export (funcallable-instance-tramp
                                (+ xfuncallable-instance-tramp
                                   fun-pointer-lowtag))))
    ((:temp lexenv descriptor-reg lexenv-offset)
     (:temp temp descriptor-reg r8-offset))
  (inst word simple-fun-widetag)
  (inst word (make-fixup 'funcallable-instance-tramp :assembly-routine))
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst word nil-value))

  (loadw lexenv lexenv funcallable-instance-function-slot fun-pointer-lowtag)
  (loadw temp lexenv closure-fun-slot fun-pointer-lowtag)
  (inst add pc-tn temp (- (* simple-fun-insts-offset n-word-bytes) fun-pointer-lowtag)))

;;;; Calls from C, see call-in.lisp

(let* ((float-regs (loop for i from 16 to 30 by 2 ; D8 to D15
                         collect (make-random-tn (sc-or-lose 'double-reg) i)))
       (regs (loop for i in '(4 5 6 7 8 9 10 11 14)
                   collect (make-random-tn (sc-or-lose 'any-reg) i)))
       (regs-start (* 8 (length float-regs)))
       (size (align-up (+ regs-start (* n-word-bytes (length regs)))
                       (1+ +number-stack-alignment-mask+))))
  (defun save-c-registers ()
    (inst sub nsp-tn nsp-tn size)
    (loop for tn in float-regs
          for offset from 0 by 8
          do (inst fstd tn (@ nsp-tn offset)))
    (loop for tn in regs
          for offset from regs-start by n-word-bytes
          do (inst str tn (@ nsp-tn offset)))
    (load-immediate-word null-tn nil-value))

  (defun return-to-c (&optional callback)
    (loop for tn in float-regs
          for offset from 0 by 8
          do (inst fldd tn (@ nsp-tn offset)))
    (loop for tn in regs
          for offset from regs-start by n-word-bytes
          do (inst ldr tn (@ nsp-tn offset)))
    (inst add nsp-tn nsp-tn (+ size (if callback 8 0)))
    (inst bx lr-tn))

  (defun load-callback-index (index stack-args)
    ;; The stub has pushed the index.
    (inst ldr index (@ nsp-tn size))
    (inst add stack-args nsp-tn (+ size 8))))

(defun load-current-thread (label)
  (declare (ignore label)))

;;; Call the function in LEXENV with NARGS arguments at NL2, or a callback.
(defun call-lisp (&optional callback)
  (flet ((reg (offset)
           (make-random-tn (sc-or-lose 'any-reg) offset))
         (c-variable (name temp)
           (let ((label (gen-label)))
             (assemble (:elsewhere)
               (emit-label label)
               (inst word (make-fixup name :foreign-dataref)))
             (inst load-from-label temp lr-tn label)
             (inst ldr temp (@ temp))
             (@ temp))))
    (let ((r0 (reg r0-offset))
          (lexenv (reg lexenv-offset))
          (r8 (reg r8-offset))
          (args (reg nl2-offset))
          (temp (reg nfp-offset)))
      (when callback
        (dotimes (i +max-register-args+)
          (move (reg (register-args-offset i)) (reg i)))
        (load-callback-index lexenv r8))
      (dolist (offset boxed-regs)
        (unless (member offset (list* lexenv-offset (when callback (list r8-offset))))
          (inst mov (reg offset) 0)))
      (pseudo-atomic (temp)
        (inst str r0 (c-variable "foreign_function_call_active" temp))
        (inst ldr cfp-tn (c-variable "current_control_stack_pointer" temp))
        (inst add csp-tn cfp-tn (* 2 n-word-bytes))
        (inst ldr temp (c-variable "current_control_frame_pointer" temp))
        (storew temp cfp-tn ocfp-save-offset))
      (cond (callback
             (load-symbol-value r0 sb-alien::*alien-callback-functions*)
             (inst ldr lexenv (@ r0 lexenv)))
            (t
             (loop for tn in *register-arg-tns*
                   for index from 0
                   do (inst cmp nargs-tn (fixnumize index))
                      (inst ldr :gt tn (@ args (* index n-word-bytes))))))
      (let ((fun (if callback r0 r8)))
        (loadw fun lexenv closure-fun-slot fun-pointer-lowtag)
        (inst add lr-tn fun
              (- (* simple-fun-insts-offset n-word-bytes) fun-pointer-lowtag))
        (inst blx lr-tn))
      (unless callback
        (move csp-tn ocfp-tn :eq))      ; drop multiple values
      (pseudo-atomic (temp)
        (inst str cfp-tn (c-variable "current_control_frame_pointer" temp))
        (inst str csp-tn (c-variable "current_control_stack_pointer" temp))
        (inst str csp-tn (c-variable "foreign_function_call_active" temp)))
      (when callback
        (dotimes (i 2)
          (move (reg i) (reg (result-reg-offset i))))))))

(defun load-function-arguments ()
  (flet ((reg (offset)
           (make-random-tn (sc-or-lose 'any-reg) offset)))
    (move (reg lexenv-offset) (reg 0))
    (move (reg nl2-offset) (reg 1))
    (inst mov nargs-tn (lsl (reg 2) n-fixnum-tag-bits))))

;;; PSEUDO-ATOMIC and C call this to run what was deferred.
(define-assembly-routine do-pending-interrupt ()
  (inst debug-trap)
  (inst byte pending-interrupt-trap)
  (emit-alignment 2))
