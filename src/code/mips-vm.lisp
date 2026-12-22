;;; This file contains the MIPS specific runtime stuff.
;;;
(in-package "SB-VM")

(defun machine-type ()
  "Return a string describing the type of the local machine."
  "MIPS")

(defun return-machine-address (scp)
  (context-register scp lip-offset))

;;; Return the target of the call instruction in the current signal
;;; context.
(defun context-call-site-target (context instruction)
  (declare (type (alien (* os-context-t)) context)
           (ignore instruction))
  (flet ((sx (value bits)
           (if (logbitp (1- bits) value)
               (logior value (- (ash 1 bits)))
               value)))
    (with-pinned-context-code-object (context)
      (let* ((pc (context-pc context))
             ;; Calls are all jumps, and breakpoints go in their
             ;; delay slots, leaving them in place.
             (word (sap-ref-32 pc 0)))
        (cond
          ((and (= (ldb (byte 6 26) word) 1)
                (= (ldb (byte 5 16) word) #b10001))
           ;; bal: the target is the delay slot plus the offset.
           (sap+ pc (+ 4 (* 4 (sx (ldb (byte 16 0) word) 16)))))
          ((and (zerop (ldb (byte 6 26) word))
                (member (ldb (byte 6 0) word) '(8 9)))
           ;; jr, jalr: the register holds the raw entry point.
           (int-sap (context-register context
                                       (ldb (byte 5 21) word))))
          (t
           (error "Unrecognized call instruction: ~x, pc: ~x"
                  word pc)))))))

(define-alien-routine ("os_context_bd_cause" context-bd-cause-int)
    unsigned-int
  (context (* os-context-t) :in))

;;; This is like CONTEXT-REGISTER, but returns the value of a float
;;; register. FORMAT is the type of float to return.
(define-alien-type os-context-register-t unsigned-long-long)
(define-alien-routine ("os_context_fpregister_addr" context-float-register-addr)
    (* os-context-register-t)
  (context (* os-context-t) :in)
  (index int :in))

(defun context-float-register (context index format &optional integer)
  (declare (ignore integer)
           (type (alien (* os-context-t)) context))
  (let ((bits (deref (context-float-register-addr context index))))
    (ecase format
      (single-float
       (make-single-float (sb-c::mask-signed-field 32 bits)))
      (double-float
       (make-double-float (sb-c::mask-signed-field 32 (ash bits -32))
                          (ldb (byte 32 0) bits)))
      (complex-single-float
       (complex (context-float-register context index 'single-float)
                (context-float-register context (+ index 2) 'single-float)))
      (complex-double-float
       (complex (context-float-register context index 'double-float)
                (context-float-register context (+ index 2) 'double-float))))))

(defun %set-context-float-register (context index format new)
  (declare (type (alien (* os-context-t)) context))
  (let ((addr (context-float-register-addr context index)))
    (ecase format
      (single-float
       (setf (ldb (byte 32 0) (deref addr))
             (ldb (byte 32 0) (single-float-bits new))))
      (double-float
       (setf (deref addr)
             (logior (ash (ldb (byte 32 0) (double-float-high-bits new)) 32)
                     (double-float-low-bits new))))
      ((complex-single-float complex-double-float)
       (let ((part (if (eq format 'complex-single-float)
                       'single-float
                       'double-float)))
         (%set-context-float-register context index part (realpart new))
         (%set-context-float-register context (+ index 2) part (imagpart new)))))))

(define-alien-routine
    ("arch_get_fp_control" floating-point-modes) unsigned-int)

(define-alien-routine
    ("arch_set_fp_control" %floating-point-modes-setter) void (fp unsigned-int :in))

(defun (setf floating-point-modes) (val) (%floating-point-modes-setter val))

;;; Given a signal context, return the floating point modes word in
;;; the same format as returned by FLOATING-POINT-MODES.
(define-alien-routine ("os_context_fp_control" context-floating-point-modes)
    unsigned-int
  (context (* os-context-t) :in))

(defun internal-error-args (context)
  (declare (type (alien (* os-context-t)) context))
  (let* ((pc (context-pc context))
         (cause (context-bd-cause-int context))
         ;; KLUDGE: This exposure of the branch delay mechanism hurts.
         (offset (if (logbitp 31 cause) 4 0))
         (trap-number (ldb (byte 8 6) (sap-ref-32 pc offset))))
    (declare (type system-area-pointer pc))
    ;; Pick off invalid-arg-count here. Otherwise call the generic routine
    (let ((inst (sap-ref-32 pc offset)))
      ;; FIXME: recognize the whole gamut of trap instructions
      (cond ((and (= (ldb (byte 6 0) inst) #b110110) ; TNE
                  (= (ldb (byte 10 6) inst) invalid-arg-count-trap))
             (let ((rs (ldb (byte 5 21) inst))) ; expect this to be NARGS-TN
               (values (error-number-or-lose 'invalid-arg-count-error)
                       (list (make-sc+offset (sc-number-or-lose 'any-reg) rs))
                       invalid-arg-count-trap)))
            (t
             (sb-kernel::decode-internal-error-args (sap+ pc (+ offset 4)) trap-number))))))
