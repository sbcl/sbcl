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

(defstruct arg-state
  (stack-frame-size 0)
  (did-int-arg nil)
  (float-args 0))

(define-alien-type-method (integer :arg-tn) (type state)
  ;; A 64-bit integer goes in an aligned pair of registers or stack slots.
  (when (= (alien-type-alignment type) 64)
    (setf (arg-state-stack-frame-size state)
          (align-up (arg-state-stack-frame-size state) 2)))
  (let ((stack-frame-size (arg-state-stack-frame-size state)))
    (setf (arg-state-stack-frame-size state) (1+ stack-frame-size))
    (setf (arg-state-did-int-arg state) t)
    (multiple-value-bind
        (ptype reg-sc stack-sc)
        (if (alien-integer-type-signed type)
            (values 'signed-byte-32 signed-reg-sc-number signed-stack-sc-number)
            (values 'unsigned-byte-32 unsigned-reg-sc-number unsigned-stack-sc-number))
      (if (< stack-frame-size 4)
          (make-wired-tn* ptype reg-sc (+ stack-frame-size 4))
          (make-wired-tn* ptype stack-sc stack-frame-size)))))

(define-alien-type-method (system-area-pointer :arg-tn) (type state)
  (declare (ignore type))
  (let ((stack-frame-size (arg-state-stack-frame-size state)))
    (setf (arg-state-stack-frame-size state) (1+ stack-frame-size))
    (setf (arg-state-did-int-arg state) t)
    (if (< stack-frame-size 4)
        (make-wired-tn* 'system-area-pointer sap-reg-sc-number
                          (+ stack-frame-size 4))
        (make-wired-tn* 'system-area-pointer sap-stack-sc-number
                          stack-frame-size))))

(define-alien-type-method (double-float :arg-tn) (type state)
  (declare (ignore type))
  (let ((stack-frame-size (logandc2 (1+ (arg-state-stack-frame-size state)) 1))
        (float-args (arg-state-float-args state)))
    (setf (arg-state-stack-frame-size state) (+ stack-frame-size 2))
    (setf (arg-state-float-args state) (1+ float-args))
    (cond ((>= stack-frame-size 4)
           (make-wired-tn* 'double-float double-stack-sc-number
                             stack-frame-size))
          ((and (not (arg-state-did-int-arg state))
                (< float-args 2))
           (make-wired-tn* 'double-float double-reg-sc-number
                             (+ (* float-args 2) 12)))
          (t
           (make-wired-tn* 'double-float double-int-carg-reg-sc-number
                             (+ stack-frame-size 4))))))

(define-alien-type-method (single-float :arg-tn) (type state)
  (declare (ignore type))
  (let ((stack-frame-size (arg-state-stack-frame-size state))
        (float-args (arg-state-float-args state)))
    (setf (arg-state-stack-frame-size state) (1+ stack-frame-size))
    (setf (arg-state-float-args state) (1+ float-args))
    (cond ((>= stack-frame-size 4)
           (make-wired-tn* 'single-float single-stack-sc-number
                             stack-frame-size))
          ((and (not (arg-state-did-int-arg state))
                (< float-args 2))
           (make-wired-tn* 'single-float single-reg-sc-number
                             (+ (* float-args 2) 12)))
          (t
           (make-wired-tn* 'single-float single-int-carg-reg-sc-number
                             (+ stack-frame-size 4))))))

(defstruct result-state
  (num-results 0))

(defun result-reg-offset (slot)
  (ecase slot
    (0 nl0-offset)
    (1 nl1-offset)))

(define-alien-type-method (integer :result-tn) (type state)
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (multiple-value-bind (ptype reg-sc)
        (if (alien-integer-type-signed type)
            (values 'signed-byte-32 signed-reg-sc-number)
            (values 'unsigned-byte-32 unsigned-reg-sc-number))
      (make-wired-tn* ptype reg-sc (result-reg-offset num-results)))))

(define-alien-type-method (system-area-pointer :result-tn) (type state)
  (declare (ignore type))
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (make-wired-tn* 'system-area-pointer sap-reg-sc-number (result-reg-offset num-results))))

;;; FIXME: do these still work? -- CSR, 2002-08-28
(define-alien-type-method (double-float :result-tn) (type state)
  (declare (ignore type))
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (make-wired-tn* 'double-float double-reg-sc-number (* num-results 2))))

(define-alien-type-method (single-float :result-tn) (type state)
  (declare (ignore type))
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (make-wired-tn* 'single-float single-reg-sc-number (* num-results 2))))

(define-alien-type-method (values :result-tn) (type state)
  (let ((values (alien-values-type-values type)))
    (when (> (length values) 2)
      (error "Too many result values from c-call."))
    (mapcar #'(lambda (type)
                (invoke-alien-type-method :result-tn type state))
            values)))

(defun make-call-out-tns (type)
  (let ((arg-state (make-arg-state)))
    (collect ((arg-tns))
      (dolist (arg-type (alien-fun-type-arg-types type))
        (arg-tns (invoke-alien-type-method :arg-tn arg-type arg-state)))
      (values (make-wired-tn* 'positive-fixnum any-reg-sc-number nsp-offset)
              (* (max (arg-state-stack-frame-size arg-state) 4) n-word-bytes)
              (arg-tns)
              (invoke-alien-type-method :result-tn
                                        (alien-fun-type-result-type type)
                                        (make-result-state))))))

(define-vop (foreign-symbol-sap)
  (:translate foreign-symbol-sap)
  (:args)
  (:arg-types (:constant simple-string))
  (:info foreign-symbol)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    (inst li res (make-fixup foreign-symbol :foreign))
    ;; The linkage table has addresses, not code.
    (loadw res res)))

(define-vop (foreign-symbol-dataref-sap)
  (:translate foreign-symbol-dataref-sap)
  (:args)
  (:arg-types (:constant simple-string))
  (:info foreign-symbol)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    (inst li res (make-fixup foreign-symbol :foreign-dataref))
    (loadw res res)))

(define-vop (call-out)
  (:args (function :scs (sap-reg) :target cfunc)
         (args :more t))
  (:results (results :more t))
  (:ignore args results)
  (:save-p t)
  (:temporary (:sc any-reg :offset cfunc-offset
                   :from (:argument 0) :to (:result 0)) cfunc)
  (:temporary (:sc control-stack :offset nfp-save-offset) nfp-save)
  (:temporary (:sc any-reg :offset nl3-offset) tramp) ; = $at
  (:vop-var vop)
  (:generator 0
    (let ((cur-nfp (current-nfp-tn vop)))
      (when cur-nfp
        (store-stack-tn nfp-save cur-nfp))
      ;; (alien-linkage-index-to-addr 0) is "call-into-c" in mips-assem.S
      (inst lw tramp null-tn (- (alien-linkage-index-to-addr 0) nil-value))
      (inst nop)
      (inst jal tramp)
      (inst move cfunc function)
      (when cur-nfp
        (load-stack-tn cur-nfp nfp-save)))))

(define-vop (alloc-number-stack-space)
  (:info amount)
  (:result-types system-area-pointer)
  (:results (result :scs (sap-reg any-reg)))
  (:temporary (:scs (unsigned-reg) :to (:result 0)) temp)
  (:generator 0
    (unless (zerop amount)
      (let ((delta (logandc2 (+ amount 7) 7)))
        (cond ((< delta (ash 1 15))
               (inst subu nsp-tn delta))
              (t
               (inst li temp delta)
               (inst subu nsp-tn temp)))))
    (move result nsp-tn)))

(define-vop (dealloc-number-stack-space)
  (:info amount)
  (:temporary (:scs (unsigned-reg) :to (:result 0)) temp)
  (:generator 0
    (unless (zerop amount)
      (let ((delta (logandc2 (+ amount 7) 7)))
        (cond ((< delta (ash 1 15))
               (inst addu nsp-tn delta))
              (t
               (inst li temp delta)
               (inst addu nsp-tn temp)))))))

;;; Callback

;;; The frame has the callee's shadow area for a0-a3, f12, f14, GP and
;;; RA. a0-a3 are saved in the caller's shadow area.
(defconstant callback-frame-size 40)

;;; The offset in the frame of the register or caller's stack slot that
;;; TN is wired to.
(defun callback-frame-offset (tn)
  (let ((offset (tn-offset tn)))
    (ecase (sb-name (sc-sb (tn-sc tn)))
      ;; This also gives F0 a place.
      (float-registers (+ 16 (* (mod offset 4) n-word-bytes)))
      (registers (+ callback-frame-size (* (- offset 4) n-word-bytes)))
      (non-descriptor-stack (+ callback-frame-size (* offset n-word-bytes))))))

#-sb-xc-host
(defun assemble-callback-wrapper (segment index saved-tns result-tns)
  (flet ((reg (offset) (make-random-tn (sc-or-lose 'any-reg) offset)))
    (let ((a0 (reg 4)) (a1 (reg 5))
          (t9 (reg 25)) (gp (reg 28)) (ra (reg 31)))
      (assemble (segment 'nil)
        (inst subu nsp-tn callback-frame-size)
        (inst sw gp nsp-tn 32)
        (inst sw ra nsp-tn 36)
        (dolist (tn saved-tns)
          (let ((offset (callback-frame-offset tn)))
            (sc-case tn
              (single-reg (inst swc1 tn nsp-tn offset))
              (double-reg (str-double tn nsp-tn offset))
              (t
               (inst sw tn nsp-tn offset)
               (when (sc-is tn double-int-carg-reg)
                 (inst sw (reg (1+ (tn-offset tn))) nsp-tn (+ offset n-word-bytes)))))))
        (inst li t9 (alien-linkage-index-to-addr
                     (sb-impl::ensure-alien-linkage-index
                      "callback_wrapper_trampoline" nil)))
        (inst lw t9 t9 0)
        (inst li a0 (fixnumize index))
        (inst jal t9)
        (inst move a1 nsp-tn)
        (inst lw gp nsp-tn 32)
        ;; :RESULT-TN has the registers call_into_c moves integer results to.
        (loop for tn in result-tns
              for reg from 2
              for offset = (callback-frame-offset tn) then (+ offset n-word-bytes)
              do (sc-case tn
                   (single-reg (inst lwc1 tn nsp-tn offset))
                   (double-reg (ld-double tn nsp-tn offset))
                   (t (inst lw (reg reg) nsp-tn offset))))
        (inst lw ra nsp-tn 36)
        (inst j ra)
        (inst addu nsp-tn callback-frame-size)))))
