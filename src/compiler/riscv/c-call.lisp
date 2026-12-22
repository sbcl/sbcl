;;;; function call for the RISC-V VM

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")


(defconstant-eqx c-saved-registers
  `(1 8 9 ,@(loop for i from 18 to 27 collect i))
  #'equal)

(defconstant-eqx c-unsaved-registers
  `(1 ,@(loop for i from 5 to 7 collect i)
      ,@(loop for i from 10 to 17 collect i)
      ,@(loop for i from 28 to 31 collect i))
  #'equal)

(defconstant-eqx c-saved-float-registers
  `(8 9 ,@(loop for i from 18 to 27 collect i))
  #'equal)

(defconstant-eqx c-unsaved-float-registers
  `(,@(loop for i from 0 to 7 collect i)
      ,@(loop for i from 10 to 17 collect i)
      ,@(loop for i from 28 to 31 collect i))
  #'equal)

(defun make-reg-tn (offset &optional (sc 'any-reg))
  (make-random-tn (sc-or-lose sc) offset))

(defenum (:start 10)
  ca0-offset
  ca1-offset
  ca2-offset
  ca3-offset
  ca4-offset
  ca5-offset
  ca6-offset
  ca7-offset)

(defenum (:start 10)
  fa0-offset
  fa1-offset
  fa2-offset
  fa3-offset
  fa4-offset
  fa5-offset
  fa6-offset
  fa7-offset)

;; On RISC-V, the number stack is always aligned to 16-byte
;; boundraries, no matter the word size.
(defconstant +number-stack-alignment-mask+ (1- 16))
(defconstant foreign-register-arg-start 10)
(defconstant n-foreign-register-args 8)

(defstruct arg-state
  (int-arg-index 0)
  (stack-frame-size 0)
  (float-arg-index 0))

(defstruct (result-state (:copier nil))
  (num-results 0))

(defun result-reg-offset (slot)
  (ecase slot
    (0 nl1-offset)
    (1 nl0-offset)))

(defun register-args-offset (index) (+ foreign-register-arg-start index))

(defun int-arg-tn (state prim-type reg-sc stack-sc)
  (let ((index (arg-state-int-arg-index state)))
    (cond
     ((< index n-foreign-register-args)
      (setf (arg-state-int-arg-index state) (1+ index))
      (make-wired-tn* prim-type reg-sc (register-args-offset index)))
     (t
      (let ((frame-size (arg-state-stack-frame-size state)))
        (setf (arg-state-stack-frame-size state) (1+ frame-size))
        (make-wired-tn* prim-type stack-sc frame-size))))))

;;; On rv32, a 64-bit argument that isn't in a float register goes in two
;;; integer registers, in the last one and on the stack, or in an aligned
;;; stack slot.
#-64-bit
(progn
(defun align-stack-arg (state)
  (when (= (arg-state-int-arg-index state) n-foreign-register-args)
    (setf (arg-state-stack-frame-size state)
          (align-up (arg-state-stack-frame-size state) 2))))

(defun double-int-arg (state)
  (align-stack-arg state)
  (let ((low (int-arg-tn state 'unsigned-byte-32 unsigned-reg-sc-number unsigned-stack-sc-number))
        (high (int-arg-tn state 'signed-byte-32 signed-reg-sc-number signed-stack-sc-number)))
    (make-arg-tn-loader
     (list low high)
     (lambda (arg call block nsp)
       (let ((double (sb-c::lvar-tn call block arg))
             (low-temp (sb-c:make-representation-tn (primitive-type-or-lose 'unsigned-byte-32)
                                                    unsigned-reg-sc-number))
             (high-temp (sb-c:make-representation-tn (primitive-type-or-lose 'signed-byte-32)
                                                     signed-reg-sc-number)))
         (sb-c::vop double-float-low-bits call block double low-temp)
         (sb-c::vop double-float-high-bits call block double high-temp)
         (sb-c::vop move-word-arg call block low-temp nsp low)
         (sb-c::vop move-word-arg call block high-temp nsp high))))))
)

(defun float-arg-tn (state prim-type reg-sc stack-sc)
  (let ((index (arg-state-float-arg-index state)))
    (cond ((< index n-foreign-register-args)
           (setf (arg-state-float-arg-index state) (1+ index))
           (make-wired-tn* prim-type reg-sc (register-args-offset index)))
          #-64-bit
          ((eq prim-type 'double-float) (double-int-arg state))
          ((let ((index (arg-state-int-arg-index state)))
             (cond
               ((< index n-foreign-register-args)
                (setf (arg-state-int-arg-index state) (1+ index))
                (list
                 (make-wired-tn* #-64-bit 'signed-byte-32 #+64-bit 'signed-byte-64
                                 signed-reg-sc-number (register-args-offset index))
                 (if (eq prim-type 'single-float)
                     'single-float-bits
                     #+64-bit 'double-float-bits)))
               (t
                (let ((frame-size (arg-state-stack-frame-size state)))
                  (setf (arg-state-stack-frame-size state) (1+ frame-size))
                  (make-wired-tn* prim-type stack-sc frame-size)))))))))

(define-alien-type-method (integer :arg-tn) (type state)
  #-64-bit
  (when (= (alien-type-alignment type) 64)
    (align-stack-arg state))
  (if (or (alien-integer-type-signed type)
          #+64-bit (sb-c::sign-extended-unsigned-type-p type))
      (int-arg-tn state #-64-bit 'signed-byte-32 #+64-bit 'signed-byte-64 signed-reg-sc-number signed-stack-sc-number)
      (int-arg-tn state #-64-bit 'unsigned-byte-32  #+64-bit 'unsigned-byte-64 unsigned-reg-sc-number unsigned-stack-sc-number)))

(define-alien-type-method (system-area-pointer :arg-tn) (type state)
  (declare (ignore type))
  (int-arg-tn state 'system-area-pointer sap-reg-sc-number sap-stack-sc-number))

(define-alien-type-method (single-float :arg-tn) (type state)
  (declare (ignore type))
  (float-arg-tn state 'single-float single-reg-sc-number single-stack-sc-number))

(define-alien-type-method (double-float :arg-tn) (type state)
  (declare (ignore type))
  (float-arg-tn state 'double-float double-reg-sc-number double-stack-sc-number))

(define-alien-type-method (integer :result-tn) (type state)
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (multiple-value-bind (ptype reg-sc)
        (if (alien-integer-type-signed type)
            (values #-64-bit 'signed-byte-32 #+64-bit 'signed-byte-64 signed-reg-sc-number)
            (values #-64-bit 'unsigned-byte-32 #+64-bit 'unsigned-byte-64 unsigned-reg-sc-number))
      (make-wired-tn* ptype reg-sc
                      (result-reg-offset num-results)))))

(define-alien-type-method (system-area-pointer :result-tn) (type state)
  (declare (ignore type state))
  (make-wired-tn* 'system-area-pointer sap-reg-sc-number (result-reg-offset 0)))

(define-alien-type-method (single-float :result-tn) (type state)
  (declare (ignore type state))
  (make-wired-tn* 'single-float single-reg-sc-number fa0-offset))

(define-alien-type-method (double-float :result-tn) (type state)
  (declare (ignore type state))
  (make-wired-tn* 'double-float double-reg-sc-number fa0-offset))

(define-alien-type-method (values :result-tn) (type state)
  (let ((values (alien-values-type-values type)))
    (when (> (length values) 2)
      (error "Too many result values from c-call."))
    (mapcar (lambda (type)
              (invoke-alien-type-method :result-tn type state))
            values)))

(define-alien-type-method (integer :naturalize-gen) (type alien)
  (if (and (not (alien-integer-type-signed type))
           (= (alien-type-bits type) 32))
      `(logand ,alien ,(1- (ash 1 (alien-type-bits type))))
      alien))

(defun make-call-out-tns (type)
  (let ((arg-state (make-arg-state)))
    (collect ((arg-tns))
      (dolist (arg-type (alien-fun-type-arg-types type))
        (arg-tns (invoke-alien-type-method :arg-tn arg-type arg-state)))
      (values (make-wired-tn* 'positive-fixnum any-reg-sc-number nsp-offset)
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
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    (inst li res (make-fixup foreign-symbol :foreign))))

(define-vop (foreign-symbol-dataref-sap)
  (:translate foreign-symbol-dataref-sap)
  (:args)
  (:arg-types (:constant simple-string))
  (:info foreign-symbol)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    ;; This probably has to be 3 instructions unless we can put some linkage entries
    ;; near enough to NULL-TN. Would only make a difference when compiling to memory
    ;; since compiling to file has to assume worst case.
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
  (:vop-var vop)
  (:generator 0
    (let ((cur-nfp (current-nfp-tn vop)))
      (when cur-nfp
        (store-stack-tn nfp-save cur-nfp))
      (move cfunc function)
      (inst jal ra-tn (make-fixup 'call-into-c :assembly-routine))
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
        (add-imm nsp-tn nsp-tn (- delta) 'alloc-number-stack-space tmp-tn)))
    (move result nsp-tn)))

(define-vop (dealloc-number-stack-space)
  (:info amount)
  (:generator 0
    (unless (zerop amount)
      (let ((delta (logandc2 (+ amount +number-stack-alignment-mask+)
                             +number-stack-alignment-mask+)))
        (add-imm nsp-tn nsp-tn delta 'dealloc-number-stack-space tmp-tn)))))

;;; Callback

;;; The frame has fa0-fa7, RA and a0-a7. The integer registers are next to
;;; the caller's stack arguments, so that an 8-byte argument split between
;;; the two on rv32 is in one piece.
(defconstant callback-frame-size (+ 80 (* 8 n-word-bytes)))

;;; The offset in the frame of the register or caller's stack slot that
;;; TN is wired to.
(defun callback-frame-offset (tn)
  (let ((offset (tn-offset tn)))
    (ecase (sb-name (sc-sb (tn-sc tn)))
      (registers (+ 80 (* (- offset ca0-offset) n-word-bytes)))
      (float-registers (* (- offset fa0-offset) 8))
      (non-descriptor-stack (+ callback-frame-size (* offset n-word-bytes))))))

#-sb-xc-host
(defun assemble-callback-wrapper (segment index saved-tns result-tns)
  (assemble (segment 'nil)
    (inst subi nsp-tn nsp-tn callback-frame-size)
    (storew ra-tn nsp-tn (/ 64 n-word-bytes))
    (dolist (tn saved-tns)
      (sc-case tn
        (single-reg (inst fstore :single tn nsp-tn (callback-frame-offset tn)))
        (double-reg (inst fstore :double tn nsp-tn (callback-frame-offset tn)))
        (t (storew tn nsp-tn 0 (- (callback-frame-offset tn))))))
    (inst li (make-reg-tn ca0-offset) (fixnumize index))
    (move (make-reg-tn ca1-offset) nsp-tn)
    ;; This is a linkage table address, which is below 2GB, so LI
    ;; doesn't use TMP-TN, which C expects to be preserved.
    (inst li lip-tn (callback_wrapper_trampoline))
    (inst jalr ra-tn lip-tn 0)
    ;; :RESULT-TN has the registers CALL-INTO-C moves integer results to.
    (loop for tn in result-tns
          for reg from ca0-offset
          for offset = (callback-frame-offset tn) then (+ offset n-word-bytes)
          do (sc-case tn
               (single-reg (inst fload :single tn nsp-tn offset))
               (double-reg (inst fload :double tn nsp-tn offset))
               (t (loadw (make-reg-tn reg) nsp-tn 0 (- offset)))))
    (loadw ra-tn nsp-tn (/ 64 n-word-bytes))
    (inst addi nsp-tn nsp-tn callback-frame-size)
    (inst jalr zero-tn ra-tn 0)))
