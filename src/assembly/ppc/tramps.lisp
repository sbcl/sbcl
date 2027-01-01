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
  (inst nword simple-fun-widetag) ;; header
  (inst nword (make-fixup 'undefined-tramp-tagged :assembly-routine)) ;; self
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst nword nil-value))

  UNDEFINED-TRAMP
  ;; I see no purpose to computing CODE-TN here. Normally we need it in order
  ;; to load header constants since there is no PC-relative load form,
  ;; but there are no constants, and this routine can't be GC'ed so it's
  ;; not for that either.
  (inst addi code-tn lip-tn (- code-tn-lowtag (ash simple-fun-insts-offset word-shift)))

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

#-64-bit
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
                      (:export #-64-bit (funcallable-instance-tramp
                                         (+ xfuncallable-instance-tramp
                                            fun-pointer-lowtag))
                               #+64-bit funcallable-instance-tramp))
    (#-64-bit (:temp fdefn-tn descriptor-reg fdefn-offset))
  (inst nword simple-fun-widetag)
  (inst nword (make-fixup 'funcallable-instance-tramp :assembly-routine))
  (dotimes (i (- simple-fun-insts-offset 2))
    (inst nword nil-value))

  #+64-bit FUNCALLABLE-INSTANCE-TRAMP
  (loadw lexenv-tn lexenv-tn funcallable-instance-function-slot fun-pointer-lowtag)
  #-64-bit
  (progn
    (loadw fdefn-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
    (inst addi lip-tn fdefn-tn (- (ash simple-fun-insts-offset word-shift)
                                  fun-pointer-lowtag)))
  #+64-bit (loadw lip-tn lexenv-tn closure-fun-slot fun-pointer-lowtag) ; RAW ADDR
  (inst mtctr lip-tn)
  (inst bctr))

(defun make-reg-tn (offset &optional (sc 'any-reg))
  (make-random-tn (sc-or-lose sc) offset))

(defun make-reg-tns (from to &optional (sc 'any-reg))
  (loop for i from from to to collect (make-reg-tn i sc)))

;;; The start of a frame, for the C functions that are called from it.
(defconstant frame-header-size
  (align-up (* #+64-bit +stack-frame-size+
               #-64-bit (+ (/ number-stack-displacement n-word-bytes) #+darwin 6)
               n-word-bytes)
            16))

;;; Where a function saves LR in its caller's frame.
(defconstant lr-save-slot #+(or 64-bit darwin) 2 #-(or 64-bit darwin) 1)

(defun copy-regs (float-op op float-regs regs base offset)
  (dolist (tn float-regs)
    (inst* float-op tn base offset)
    (incf offset 8))
  (dolist (tn regs)
    (inst* op tn base offset)
    (incf offset n-word-bytes)))

(defun save-regs (float-regs regs base offset)
  (copy-regs 'stfd #+64-bit 'std #-64-bit 'stw float-regs regs base offset))

(defun restore-regs (float-regs regs base offset)
  (copy-regs 'lfd #+64-bit 'ld #-64-bit 'lwz float-regs regs base offset))

(defun push-frame (size)
  (inst stnu nsp-tn nsp-tn (- size)))

(defun load-null ()
  (inst lis null-tn (ash nil-value -16))
  (inst ori null-tn null-tn (ldb (byte 16 0) nil-value)))

(let* ((temp (make-reg-tn zero-offset))
       (float-regs (make-reg-tns 14 31 'double-reg))
       (regs (make-reg-tns #-darwin 14 #+darwin 13 31))
       (cr-slot (+ (/ (+ frame-header-size (* 8 (length float-regs))) n-word-bytes)
                   (length regs)))
       (frame-slot (1+ cr-slot))
       (size (align-up (* (1+ frame-slot) n-word-bytes) 16)))
  (defun save-c-registers ()
    (inst mflr temp)
    (storew temp nsp-tn lr-save-slot)
    (push-frame size)
    (save-regs float-regs regs nsp-tn frame-header-size)
    (inst mfcr temp)
    (storew temp nsp-tn cr-slot)
    (move lexenv-tn nargs-tn)           ; from the stub
    (inst addi (make-reg-tn l0-offset) nsp-tn size)
    (load-null))

  (defun return-to-c (&optional callback)
    (declare (ignore callback))
    (restore-regs float-regs regs nsp-tn frame-header-size)
    (loadw temp nsp-tn cr-slot)
    (inst mtcrf #x38 temp)              ; CR2 to CR4
    (inst addi nsp-tn nsp-tn size)
    (loadw temp nsp-tn lr-save-slot)
    (inst mtlr temp)
    (inst blr))

  #+sb-thread
  (let ((float-regs (make-reg-tns 1 #+(or 64-bit darwin) 13 #-(or 64-bit darwin) 8
                                  'double-reg))
        (regs (list* lexenv-tn (make-reg-tn l0-offset)
                     (make-reg-tns nl0-offset fdefn-offset))))
    (defun load-callback-registers ()
      (storew (make-reg-tn nl0-offset) nsp-tn frame-slot)
      (move thread-base-tn (make-reg-tn nl1-offset))
      (move lip-tn (make-reg-tn nl0-offset))
      (restore-regs float-regs regs lip-tn 0))

    (defun store-callback-registers ()
      (loadw lip-tn nsp-tn frame-slot)
      (save-regs float-regs regs lip-tn 0))

    (defun call-with-callback-registers (name &optional result)
      (let ((fun (make-reg-tn 12))
            (size (align-up (+ frame-header-size (* 8 (length float-regs))
                               (* n-word-bytes (length regs)))
                            16)))
        (push-frame size)
        (save-regs float-regs regs nsp-tn frame-header-size)
        (inst addi (make-reg-tn nl0-offset) nsp-tn frame-header-size)
        (inst lr fun (make-fixup name :foreign))
        #+ppc64-elfv1                   ; a function descriptor
        (progn
          (loadw (make-reg-tn rtoc-offset) fun 1)
          (loadw fun fun))
        (inst mtctr fun)
        (inst bctrl)
        (when result
          (move result (make-reg-tn nl0-offset)))
        (restore-regs float-regs regs nsp-tn frame-header-size)
        (inst addi nsp-tn nsp-tn size)))))

(defun load-current-thread (label)
  (declare (ignorable label))
  #-sb-thread
  (progn
    (inst lr thread-base-tn (make-fixup "all_threads" :foreign-dataref))
    (loadw thread-base-tn thread-base-tn)
    (loadw thread-base-tn thread-base-tn))
  #+sb-thread
  (progn
    #+gcc-tls
    (progn
      (load-symbol-value thread-base-tn current-thread-offset)
      (inst lnx thread-base-tn thread-base-tn
            (make-reg-tn #+64-bit 13 #-64-bit 2))) ; the C library's thread pointer
    #-gcc-tls
    (call-with-callback-registers "find_lisp_thread" thread-base-tn)
    (inst cmpni thread-base-tn 0)
    (inst beq label)))

(defun save-lisp-context ()
  (storew bsp-tn thread-base-tn thread-binding-stack-pointer-slot)
  (storew csp-tn thread-base-tn thread-control-stack-pointer-slot)
  (storew cfp-tn thread-base-tn thread-control-frame-pointer-slot)
  (storew csp-tn thread-base-tn thread-ffcall-active-p-slot))

;;; Call the function in LEXENV with NARGS arguments at CFP, or the callback at
;;; offset LEXENV.
(defun call-lisp (&optional callback)
  (let ((temp (make-reg-tn nl3-offset)) ; what the runtime expects in a trap
        (arg3 (make-reg-tn cfunc-offset)))
    ;; The GC would take an argument in FDEFN for an object.
    (when callback
      (move arg3 temp)
      (move nargs-tn (make-reg-tn fdefn-offset)))
    (dolist (offset boxed-regs)
      (unless (member offset (list lexenv-offset l0-offset))
        (inst li (make-reg-tn offset) 0)))
    #-64-bit (inst li zero-tn 0)
    (pseudo-atomic (temp :sync nil)
      (storew code-tn thread-base-tn thread-ffcall-active-p-slot) ; 0
      (loadw bsp-tn thread-base-tn thread-binding-stack-pointer-slot)
      (loadw csp-tn thread-base-tn thread-control-stack-pointer-slot)
      (loadw ocfp-tn thread-base-tn thread-control-frame-pointer-slot))
    #+64-bit
    (inst ld card-table-base-tn null-tn (- (+ list-pointer-lowtag 16)))
    (cond (callback
           (move temp arg3)
           (move cfp-tn csp-tn)
           (load-symbol-value code-tn sb-alien::*alien-callback-functions*)
           (inst lnx lexenv-tn code-tn lexenv-tn))
          (t
           (loop for tn in *register-arg-tns*
                 for index from 0
                 do (loadw tn cfp-tn index))))
    #+64-bit
    (progn
      (loadw lip-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
      (emit-alignment 3 :long-nop))     ; for the return address
    #-64-bit
    (progn
      (loadw code-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
      (inst addi lip-tn code-tn
            (- (* simple-fun-insts-offset n-word-bytes) fun-pointer-lowtag)))
    (inst mtctr lip-tn)
    (inst bctrl)
    (unless callback                    ; drop multiple values
      #+64-bit (inst isel csp-tn csp-tn ocfp-tn :eq)
      #-64-bit (without-scheduling ()
                 (inst mr csp-tn ocfp-tn)
                 (inst nop))
      (move (make-reg-tn nl0-offset) (first *register-arg-tns*)))
    (pseudo-atomic (temp :sync nil)
      (save-lisp-context))))

(defun load-function-arguments ()
  (destructuring-bind (function args count thread)
      (make-reg-tns nl0-offset nl3-offset)
    (move thread-base-tn thread)
    (move lexenv-tn function)
    (move cfp-tn args)
    (inst slni nargs-tn count n-fixnum-tag-bits)))

;;;; Calls to C

(define-assembly-routine (call-into-c (:return-style :none)) ()
  (let ((cfunc (make-reg-tn cfunc-offset))
        #+64-bit (rtoc (make-reg-tn rtoc-offset))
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
    #+64-bit (storew rtoc nsp-tn 3)
    #+ppc64-elfv1                       ; a function descriptor
    (progn
      (loadw rtoc cfunc 1)
      (loadw cfunc cfunc)
      (inst mtctr cfunc))
    (inst bctrl)
    (load-null)
    #-64-bit (inst li zero-tn 0)
    #+64-bit (loadw rtoc nsp-tn 3)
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

;;; C calls this to run what a pseudo-atomic section has deferred.
;;; UNIMP traps only if a register has the value it has in Lisp.
(define-assembly-routine do-pending-interrupt
    ((:temp zero unsigned-reg zero-offset))
  (inst tw :t zero zero))

;;; Call a C function with one argument, on another stack. The arguments are that
;;; argument, the function and the end of the stack.
#+os-thread-stack
(define-assembly-routine (funcall1-switching-stack (:return-style :none)) ()
  (destructuring-bind (function stack)
      (make-reg-tns nl1-offset nl2-offset)
    (let ((temp (make-reg-tn zero-offset)))
      (inst mflr temp)
      (storew temp nsp-tn lr-save-slot)
      (inst stnu nsp-tn stack (- frame-header-size))
      (move nsp-tn stack)
      #+ppc64-elfv1                     ; a function descriptor
      (progn
        (loadw (make-reg-tn rtoc-offset) function 1)
        (loadw function function))
      #+(and 64-bit (not ppc64-elfv1)) (move (make-reg-tn 12) function)
      (inst mtctr function)
      (inst bctrl)
      (loadw nsp-tn nsp-tn)
      (loadw temp nsp-tn lr-save-slot)
      (inst mtlr temp)
      (inst blr))))
