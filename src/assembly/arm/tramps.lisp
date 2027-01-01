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

(let* ((regs (loop for i in '(4 5 6 7 8 9 10 11 12 14) ; R12 for the alignment
                   collect (make-random-tn (sc-or-lose 'any-reg) i)))
       (d8 (make-random-tn (sc-or-lose 'double-reg) 16)) ; up to D15
       (size (+ (* n-word-bytes (length regs)) (* 8 8))))
  (defun save-c-registers ()
    (inst stm (cons nsp-tn :decrement) regs)
    (inst fstmd (cons nsp-tn :decrement) d8 8)
    (load-immediate-word null-tn nil-value))

  (defun return-to-c (&optional callback)
    (inst fldmd (cons nsp-tn :increment) d8 8)
    (inst ldm (cons nsp-tn :increment) regs)
    (when callback
      (inst add nsp-tn nsp-tn 8))
    (inst bx lr-tn))

  (defun load-callback-index (index stack-args)
    ;; The stub has pushed the index.
    (inst ldr index (@ nsp-tn size))
    (inst add stack-args nsp-tn (+ size 8))))

(defun load-current-thread (label)
  (declare (ignore label)))

;;; LABEL is that of a word with the fixup.
(defun load-current-thread-base (reg label)
  (inst load-from-label reg lr-tn label)
  (loadw reg reg)
  (loadw reg reg))

(defun save-lisp-context (thread frame-pointer)
  (storew frame-pointer thread thread-control-frame-pointer-slot)
  (storew csp-tn thread thread-control-stack-pointer-slot)
  (storew csp-tn thread thread-ffcall-active-p-slot))

;;; Call the function in LEXENV with NARGS arguments at NL2, or a callback.
(defun call-lisp (&optional callback)
  (flet ((reg (offset)
           (make-random-tn (sc-or-lose 'any-reg) offset)))
    (let ((r0 (reg r0-offset))
          (lexenv (reg lexenv-offset))
          (r8 (reg r8-offset))
          (args (reg nl2-offset))
          (temp (reg nfp-offset))
          (all-threads (gen-label)))
      (assemble (:elsewhere)
        (emit-label all-threads)
        (inst word (make-fixup "all_threads" :foreign-dataref)))
      (when callback
        (dotimes (i +max-register-args+)
          (move (reg (register-args-offset i)) (reg i)))
        (load-callback-index lexenv r8))
      (dolist (offset boxed-regs)
        (unless (member offset (list* lexenv-offset (when callback (list r8-offset))))
          (inst mov (reg offset) 0)))
      (load-current-thread-base temp all-threads)
      (pseudo-atomic (temp)
        (storew r0 temp thread-ffcall-active-p-slot)
        (loadw cfp-tn temp thread-control-stack-pointer-slot)
        (inst add csp-tn cfp-tn (* 2 n-word-bytes))
        (loadw temp temp thread-control-frame-pointer-slot)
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
      (load-current-thread-base temp all-threads)
      (pseudo-atomic (temp)
        (save-lisp-context temp cfp-tn))
      (when callback
        (dotimes (i 2)
          (move (reg i) (reg (result-reg-offset i))))))))

(defun load-function-arguments ()
  (flet ((reg (offset)
           (make-random-tn (sc-or-lose 'any-reg) offset)))
    (move (reg lexenv-offset) (reg 0))
    (move (reg nl2-offset) (reg 1))
    (inst mov nargs-tn (lsl (reg 2) n-fixnum-tag-bits))))

;;; Call the C function in R8 with the arguments in the registers of
;;; REGISTER-ARGS-OFFSET and those that the VOP has stored for C.
(define-assembly-routine (call-into-c (:return-style :none))
    ((:temp r0 any-reg r0-offset)
     (:temp r1 any-reg r1-offset)
     (:temp r2 any-reg r2-offset)
     (:temp r3 any-reg lexenv-offset)
     (:temp r8 any-reg r8-offset)
     (:temp nl2 any-reg nl2-offset)
     (:temp nl3 any-reg nl3-offset)
     (:temp nfp any-reg nfp-offset))
  (let ((all-threads (gen-label)))
    ;; Make a frame.
    (inst add csp-tn csp-tn (* 2 n-word-bytes))
    (storew cfp-tn csp-tn (- ocfp-save-offset 2))
    (storew lr-tn csp-tn (- lra-save-offset 2))
    (load-current-thread-base nfp all-threads)
    (pseudo-atomic (ocfp-tn)
      (inst sub r0 csp-tn (* 2 n-word-bytes))
      (save-lisp-context nfp r0)
      (move r0 ocfp-tn))
    (move r1 nargs-tn)
    (move r2 nl2)
    (move r3 nl3)
    ;; C preserves this. The linkage table uses NFP.
    (move nl2 nfp)
    (inst blx r8)
    (move nargs-tn r0)                  ; the results
    (move nl3 r1)
    ;; C has saved these where the GC doesn't see them.
    (dolist (tn (list r0 r1 r2 r3 r8))
      (inst mov tn 0))
    ;; C has preserved the other registers that Lisp needs, so storing this is
    ;; all it takes to be in Lisp again.
    (storew r0 nl2 thread-ffcall-active-p-slot)
    (loadw lr-tn csp-tn (- lra-save-offset 2))
    (inst sub csp-tn csp-tn (* 2 n-word-bytes))
    (inst bx lr-tn)
    (emit-label all-threads)
    (inst word (make-fixup "all_threads" :foreign-dataref))))

;;; The caller has pushed the size, which the result replaces, and LR.
;;; The GC doesn't need to see any registers, since this is pseudo-atomic.
(macrolet
    ((def (name c-name)
       `(define-assembly-routine (,name (:return-style :none))
            ((:temp r0 any-reg r0-offset)
             (:temp r1 any-reg r1-offset)
             (:temp r2 any-reg r2-offset)
             (:temp r3 any-reg lexenv-offset))
          (let* ((regs (list r0 r1 r2 r3 nargs-tn lr-tn))
                 (d0 (make-random-tn (sc-or-lose 'double-reg) 0)) ; up to D7
                 (size (+ (* n-word-bytes (length regs)) (* 8 8)))
                 (all-threads (gen-label))
                 (fun (gen-label)))
            (inst stm (cons nsp-tn :decrement) regs)
            (inst fstmd (cons nsp-tn :decrement) d0 8)
            (load-current-thread-base r0 all-threads)
            (save-lisp-context r0 cfp-tn)
            (inst ldr r0 (@ nsp-tn size))
            ;; Not a fixup for a function, as that would use NFP.
            (inst load-from-label lr-tn lr-tn fun)
            (loadw lr-tn lr-tn)
            (inst blx lr-tn)
            (inst str r0 (@ nsp-tn size))
            (load-current-thread-base r0 all-threads)
            (inst mov r1 0)
            (storew r1 r0 thread-ffcall-active-p-slot)
            (inst fldmd (cons nsp-tn :increment) d0 8)
            (inst ldm (cons nsp-tn :increment) regs)
            (inst bx lr-tn)
            (emit-label all-threads)
            (inst word (make-fixup "all_threads" :foreign-dataref))
            (emit-label fun)
            (inst word (make-fixup ,c-name :foreign-dataref))))))
  (def alloc-tramp "alloc")
  (def list-alloc-tramp "alloc_list"))

;;; PSEUDO-ATOMIC and C call this to run what was deferred.
(define-assembly-routine do-pending-interrupt ()
  (inst debug-trap)
  (inst byte pending-interrupt-trap)
  (emit-alignment 2))
