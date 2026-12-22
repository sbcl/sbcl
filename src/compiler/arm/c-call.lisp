;;;; VOPs and other machine-specific support routines for call-out to C

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")

(defconstant +number-stack-alignment-mask+ 7)

(defconstant +max-register-args+ 4)

(defstruct arg-state
  (num-register-args 0)
  ;; A mask of the single registers in use.
  #-arm-softfp
  (fp-registers 0 :type (unsigned-byte 16))
  (stack-frame-size 0))

(defstruct (result-state (:copier nil))
  (num-results 0))

(defun result-reg-offset (slot)
  (ecase slot
    (0 nargs-offset)
    (1 nl3-offset)))

(defun register-args-offset (index)
  (elt `(,ocfp-offset ,nargs-offset ,nl2-offset ,nl3-offset)
       index))

(defun int-arg (state prim-type reg-sc stack-sc)
  (let ((reg-args (arg-state-num-register-args state)))
    (cond ((< reg-args +max-register-args+)
           (setf (arg-state-num-register-args state) (1+ reg-args))
           (make-wired-tn* prim-type reg-sc (register-args-offset reg-args)))
          (t
           (let ((frame-size (arg-state-stack-frame-size state)))
             (setf (arg-state-stack-frame-size state) (1+ frame-size))
             (make-wired-tn* prim-type stack-sc frame-size))))))

(define-alien-type-method (integer :arg-tn) (type state)
  ;; A 64-bit integer goes in r0-r1, r2-r3 or aligned stack slots.
  (when (= (alien-type-alignment type) 64)
    (setf (arg-state-num-register-args state)
          (align-up (arg-state-num-register-args state) 2))
    (when (= (arg-state-num-register-args state) +max-register-args+)
      (setf (arg-state-stack-frame-size state)
            (align-up (arg-state-stack-frame-size state) 2))))
  (if (alien-integer-type-signed type)
      (int-arg state 'signed-byte-32 signed-reg-sc-number signed-stack-sc-number)
      (int-arg state 'unsigned-byte-32 unsigned-reg-sc-number unsigned-stack-sc-number)))

(define-alien-type-method (system-area-pointer :arg-tn) (type state)
  (declare (ignore type))
  (int-arg state 'system-area-pointer sap-reg-sc-number sap-stack-sc-number))

#+arm-softfp
(define-alien-type-method (single-float :arg-tn) (type state)
  (declare (ignore type))
  (let ((register (arg-state-num-register-args state)))
    (cond ((>= register +max-register-args+)
           (let ((frame-size (arg-state-stack-frame-size state)))
             (incf (arg-state-stack-frame-size state))
             (make-wired-tn* 'single-float single-stack-sc-number frame-size)))
          (t
           (incf (arg-state-num-register-args state))
           (list
            (make-wired-tn* 'unsigned-byte-32 unsigned-reg-sc-number
                            (register-args-offset register))
            'move-single-to-int-args)))))

;;; A single can use the register a double skipped for its alignment, but
;;; no registers are used after the first float on the stack.
#-arm-softfp
(defun allocate-fp-register (state n)
  (let* ((used (arg-state-fp-registers state))
         (register (loop for i below 16 by n
                         unless (ldb-test (byte n i) used) return i)))
    (setf (arg-state-fp-registers state)
          (if register (dpb -1 (byte n register) used) #xffff))
    register))

#-arm-softfp
(define-alien-type-method (single-float :arg-tn) (type state)
  (declare (ignore type))
  (let ((register (allocate-fp-register state 1)))
    (if register
        (make-wired-tn* 'single-float single-reg-sc-number register)
        (let ((frame-size (arg-state-stack-frame-size state)))
          (setf (arg-state-stack-frame-size state) (1+ frame-size))
          (make-wired-tn* 'single-float single-stack-sc-number frame-size)))))

#+arm-softfp
(define-alien-type-method (double-float :arg-tn) (type state)
  (declare (ignore type))
  (let* ((register (arg-state-num-register-args state))
         ;; The registers used are aligned, only r0-r1 and r2-r3 pairs
         ;; can be used.
         (register (+ register (logand register 1))))
    (cond ((> (+ register 2) +max-register-args+)
           (setf (arg-state-num-register-args state) +max-register-args+)
           (let ((frame-size (align-up (arg-state-stack-frame-size state) 2)))
             (setf (arg-state-stack-frame-size state) (+ frame-size 2))
             (make-wired-tn* 'double-float double-stack-sc-number frame-size)))
          (t
           (setf (arg-state-num-register-args state) (+ register 2))
           (list
            (make-wired-tn* 'unsigned-byte-32 unsigned-reg-sc-number
                              (register-args-offset register))
            (make-wired-tn* 'unsigned-byte-32 unsigned-reg-sc-number
                              (register-args-offset (1+ register)))
            'move-double-to-int-args)))))

#-arm-softfp
(define-alien-type-method (double-float :arg-tn) (type state)
  (declare (ignore type))
  (let ((register (allocate-fp-register state 2)))
    (if register
        (make-wired-tn* 'double-float double-reg-sc-number register)
        (let ((frame-size (align-up (arg-state-stack-frame-size state) 2)))
          (setf (arg-state-stack-frame-size state) (+ frame-size 2))
          (make-wired-tn* 'double-float double-stack-sc-number frame-size)))))

(define-alien-type-method (integer :result-tn) (type state)
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (multiple-value-bind (ptype reg-sc)
        (if (alien-integer-type-signed type)
            (values 'signed-byte-32 signed-reg-sc-number)
            (values 'unsigned-byte-32 unsigned-reg-sc-number))
      (make-wired-tn* ptype reg-sc
                        (result-reg-offset num-results)))))

(define-alien-type-method (system-area-pointer :result-tn) (type state)
  (declare (ignore type state))
  (make-wired-tn* 'system-area-pointer sap-reg-sc-number nargs-offset))

#+arm-softfp
(define-alien-type-method (single-float :result-tn) (type state)
  (declare (ignore type state))
  (list (make-wired-tn* 'unsigned-byte-32 unsigned-reg-sc-number nargs-offset)
        (make-normal-tn (primitive-type-or-lose 'single-float))
        'move-int-args-to-single))

#-arm-softfp
(define-alien-type-method (single-float :result-tn) (type state)
  (declare (ignore type state))
  (make-wired-tn* 'single-float single-reg-sc-number 0))

#+arm-softfp
(define-alien-type-method (double-float :result-tn) (type state)
  (declare (ignore type state))
  (list (make-wired-tn* 'unsigned-byte-32 unsigned-reg-sc-number nargs-offset)
        (make-wired-tn* 'unsigned-byte-32 unsigned-reg-sc-number nl3-offset)
        (make-normal-tn (primitive-type-or-lose 'double-float))
        'move-int-args-to-double))

#-arm-softfp
(define-alien-type-method (double-float :result-tn) (type state)
  (declare (ignore type state))
  (make-wired-tn* 'double-float double-reg-sc-number 0))

(define-alien-type-method (values :result-tn) (type state)
  (let ((values (alien-values-type-values type)))
    (when (> (length values) 2)
      (error "Too many result values from c-call."))
    (mapcar (lambda (type)
              (invoke-alien-type-method :result-tn type state))
            values)))

(defun make-call-out-tns (type)
  (let ((arg-state (make-arg-state)))
    (collect ((arg-tns))
      (dolist (arg-type (alien-fun-type-arg-types type))
        (arg-tns (invoke-alien-type-method :arg-tn arg-type arg-state)))
      (values (make-normal-tn *fixnum-primitive-type*)
              (* (arg-state-stack-frame-size arg-state) n-word-bytes)
              (arg-tns)
              (invoke-alien-type-method :result-tn
                                        (alien-fun-type-result-type type)
                                        (make-result-state))))))

(define-vop (foreign-symbol-sap)
  (:translate foreign-symbol-sap)
  (:args)
  (:arg-types (:constant simple-string))
  (:info foreign-symbol)
  (:temporary (:sc non-descriptor-reg) lip)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    (let ((fixup-label (gen-label)))
      (inst load-from-label res lip fixup-label)
      (assemble (:elsewhere)
        (emit-label fixup-label)
        (inst word (make-fixup foreign-symbol :foreign))))))

(define-vop (foreign-symbol-dataref-sap)
  (:translate foreign-symbol-dataref-sap)
  (:args)
  (:arg-types (:constant simple-string))
  (:info foreign-symbol)
  (:temporary (:sc non-descriptor-reg) lip)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    (let ((fixup-label (gen-label)))
      (inst load-from-label res lip fixup-label)
      (inst ldr res (@ res))
      (assemble (:elsewhere)
        (emit-label fixup-label)
        (inst word (make-fixup foreign-symbol :foreign-dataref))))))

(define-vop (call-out)
  (:args (function :scs (sap-reg sap-stack))
         (args :more t))
  (:results (results :more t))
  (:ignore args results)
  (:save-p t)
  (:temporary (:sc any-reg :offset r8-offset
                   :from (:argument 0) :to (:result 0)) cfunc)
  (:temporary (:sc control-stack :offset nfp-save-offset) nfp-save)
  (:temporary (:sc any-reg) temp)
  (:temporary (:sc any-reg :offset lr-offset) lip)
  (:vop-var vop)
  (:generator 0
    (let ((call-into-c-fixup (gen-label))
          (cur-nfp (current-nfp-tn vop)))
      (assemble (:elsewhere)
        (emit-label call-into-c-fixup)
        (inst word (make-fixup "call_into_c" :foreign)))
      (when cur-nfp
        (store-stack-tn nfp-save cur-nfp))
      (inst load-from-label temp lip call-into-c-fixup)
      (sc-case function
        (sap-reg (move cfunc function))
        (sap-stack
         (load-stack-offset cfunc cur-nfp function)))
      (inst blx temp)
      (when cur-nfp
        (load-stack-tn cur-nfp nfp-save)))))

(define-vop (alloc-number-stack-space)
  (:info amount)
  (:result-types system-area-pointer)
  (:results (result :scs (sap-reg any-reg)))
  (:generator 0
    (unless (zerop amount)
      (let ((delta (logandc2 (+ amount +number-stack-alignment-mask+)
                             +number-stack-alignment-mask+)))
        (composite-immediate-instruction sub nsp-tn nsp-tn delta)
        (move result nsp-tn)))))

(define-vop (dealloc-number-stack-space)
  (:info amount)
  (:generator 0
    (unless (zerop amount)
      (let ((delta (logandc2 (+ amount +number-stack-alignment-mask+)
                             +number-stack-alignment-mask+)))
        (composite-immediate-instruction add nsp-tn nsp-tn delta)))))
;;;

#+arm-softfp
(progn
  (define-vop (move-double-to-int-args)
    (:args (double :scs (double-reg)))
    (:results (lo-bits :scs (unsigned-reg))
              (hi-bits :scs (unsigned-reg)))
    (:arg-types double-float)
    (:result-types unsigned-num unsigned-num)
    (:generator 1
      (inst fmrrd lo-bits hi-bits double)))


  (define-vop (move-int-args-to-double)
    (:args (lo-bits :scs (unsigned-reg))
           (hi-bits :scs (unsigned-reg)))
    (:results (double :scs (double-reg)))
    (:arg-types unsigned-num unsigned-num)
    (:result-types double-float)
    (:generator 1
      (inst fmdrr double lo-bits hi-bits)))

  (define-vop (move-single-to-int-args)
    (:args (single :scs (single-reg)))
    (:results (bits :scs (unsigned-reg)))
    (:arg-types single-float)
    (:result-types unsigned-num)
    (:generator 1
      (inst fmrs bits single)))


  (define-vop (move-int-args-to-single)
    (:args (bits :scs (unsigned-reg)))
    (:results (single :scs (single-reg)))
    (:arg-types unsigned-num)
    (:result-types single-float)
    (:generator 1
      (inst fmsr single bits))))

;;; Callback

;;; The frame has d0-d7, LR and r0-r3.
(defconstant callback-frame-size 88)

;;; The offset in the frame of the register or caller's stack slot that
;;; TN is wired to.
(defun callback-frame-offset (tn)
  (let ((offset (tn-offset tn)))
    (ecase (sb-name (sc-sb (tn-sc tn)))
      (float-registers (* offset n-word-bytes))
      ;; :ARG-TN has the registers call_into_c moves to r0-r3.
      (registers (+ 72 (* (loop for i below +max-register-args+
                                when (= (register-args-offset i) offset) return i)
                          n-word-bytes)))
      (non-descriptor-stack (+ callback-frame-size (* offset n-word-bytes))))))

#-sb-xc-host
(defun assemble-callback-wrapper (segment index saved-tns result-tns)
  (flet ((reg (offset) (make-random-tn (sc-or-lose 'any-reg) offset)))
    (assemble (segment 'nil)
      (inst sub nsp-tn nsp-tn callback-frame-size)
      (inst str lr-tn (@ nsp-tn 64))
      (dolist (tn saved-tns)
        (let ((offset (callback-frame-offset tn)))
          (sc-case tn
            (single-reg (inst fsts tn (@ nsp-tn offset)))
            (double-reg (inst fstd tn (@ nsp-tn offset)))
            (t (inst str (reg (floor (- offset 72) n-word-bytes)) (@ nsp-tn offset))))))
      (load-immediate-word (reg 0) (fixnumize index))
      (inst mov (reg 1) nsp-tn)
      ;; Jump to the address in the linkage table entry, because the code
      ;; in the entry uses NFP-TN, which C expects to be preserved.
      (load-immediate-word (reg 3) (callback_wrapper_trampoline))
      (inst ldr (reg 3) (@ (reg 3) 12))
      (inst blx (reg 3))
      ;; :RESULT-TN has the registers call_into_c moves r0 and r1 to.
      (loop for tn in result-tns
            for reg from 0
            for offset = (callback-frame-offset tn) then (+ offset n-word-bytes)
            do (sc-case tn
                 (single-reg (inst flds tn (@ nsp-tn offset)))
                 (double-reg (inst fldd tn (@ nsp-tn offset)))
                 (t (inst ldr (reg reg) (@ nsp-tn offset)))))
      (inst ldr lr-tn (@ nsp-tn 64))
      (inst add nsp-tn nsp-tn callback-frame-size)
      (inst bx lr-tn))))
