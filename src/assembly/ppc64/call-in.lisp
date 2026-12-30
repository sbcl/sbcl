;;;; the machine-dependent parts of calls from C to Lisp, for ppc and ppc64

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")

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
  (inst #+64-bit stdu #-64-bit stwu nsp-tn nsp-tn (- size)))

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
    (inst lis null-tn (ash nil-value -16))
    (inst ori null-tn null-tn (ldb (byte 16 0) nil-value)))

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
      (inst #+64-bit ldx #-64-bit lwzx thread-base-tn thread-base-tn
            (make-reg-tn #+64-bit 13 #-64-bit 2))) ; the C library's thread pointer
    #-gcc-tls
    (call-with-callback-registers "find_lisp_thread" thread-base-tn)
    (inst #+64-bit cmpdi #-64-bit cmpwi thread-base-tn 0)
    (inst beq label)))

;;; Call the function in LEXENV with NARGS arguments at CFP, or the callback at
;;; offset LEXENV.
(defun call-lisp (&optional callback)
  (let ((temp (make-reg-tn nl3-offset)) ; what the runtime expects in a trap
        (arg3 (make-reg-tn cfunc-offset)))
    (flet ((state (op tn #+sb-thread slot #-sb-thread variable)
             #-sb-thread
             (progn
               (inst lr temp (make-fixup variable :foreign-dataref))
               (loadw temp temp))
             (let ((base #+sb-thread thread-base-tn #-sb-thread temp)
                   (slot #+sb-thread slot #-sb-thread 0))
               (ecase op
                 (:load (loadw tn base slot))
                 (:store (storew tn base slot))))))
      ;; The GC would take an argument in FDEFN for an object.
      (when callback
        (move arg3 temp)
        (move nargs-tn (make-reg-tn fdefn-offset)))
      (dolist (offset boxed-regs)
        (unless (member offset (list lexenv-offset l0-offset))
          (inst li (make-reg-tn offset) 0)))
      #-64-bit (inst li zero-tn 0)
      (pseudo-atomic (temp :sync nil)
        (state :store code-tn           ; 0
               #+sb-thread thread-ffcall-active-p-slot
               #-sb-thread "foreign_function_call_active")
        (state :load bsp-tn
               #+sb-thread thread-binding-stack-pointer-slot
               #-sb-thread "current_binding_stack_pointer")
        (state :load csp-tn
               #+sb-thread thread-control-stack-pointer-slot
               #-sb-thread "current_control_stack_pointer")
        (state :load ocfp-tn
               #+sb-thread thread-control-frame-pointer-slot
               #-sb-thread "current_control_frame_pointer"))
      #+64-bit
      (inst ld card-table-base-tn null-tn (- (+ list-pointer-lowtag 16)))
      (cond (callback
             (move temp arg3)
             (move cfp-tn csp-tn)
             (load-symbol-value code-tn sb-alien::*alien-callback-functions*)
             (inst #+64-bit ldx #-64-bit lwzx lexenv-tn code-tn lexenv-tn))
            (t
             (loop for tn in *register-arg-tns*
                   for index from 0
                   do (loadw tn cfp-tn index))))
      #+64-bit
      (progn
        (loadw lip-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
        (emit-alignment 3 :long-nop))   ; for the return address
      #-64-bit
      (progn
        (loadw code-tn lexenv-tn closure-fun-slot fun-pointer-lowtag)
        (inst addi lip-tn code-tn
              (- (* simple-fun-insts-offset n-word-bytes) fun-pointer-lowtag)))
      (inst mtctr lip-tn)
      (inst bctrl)
      (unless callback                  ; drop multiple values
        #+64-bit (inst isel csp-tn csp-tn ocfp-tn :eq)
        #-64-bit (without-scheduling ()
                   (inst mr csp-tn ocfp-tn)
                   (inst nop))
        (move (make-reg-tn nl0-offset) (first *register-arg-tns*)))
      (pseudo-atomic (temp :sync nil)
        (state :store bsp-tn
               #+sb-thread thread-binding-stack-pointer-slot
               #-sb-thread "current_binding_stack_pointer")
        (state :store csp-tn
               #+sb-thread thread-control-stack-pointer-slot
               #-sb-thread "current_control_stack_pointer")
        (state :store cfp-tn
               #+sb-thread thread-control-frame-pointer-slot
               #-sb-thread "current_control_frame_pointer")
        (state :store csp-tn
               #+sb-thread thread-ffcall-active-p-slot
               #-sb-thread "foreign_function_call_active")))))

(defun load-function-arguments ()
  (destructuring-bind (function args count thread)
      (make-reg-tns nl0-offset nl3-offset)
    (move thread-base-tn thread)
    (move lexenv-tn function)
    (move cfp-tn args)
    (inst #+64-bit sldi #-64-bit slwi nargs-tn count n-fixnum-tag-bits)))

;;; C calls this to run what a pseudo-atomic section has deferred.
;;; UNIMP traps only if a register has the value it has in Lisp.
(define-assembly-routine do-pending-interrupt
    ((:temp zero unsigned-reg zero-offset))
  (inst tw :t zero zero))
