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

;;; Return the number of bytes needed for the current non-descriptor
;;; stack frame.  Non-descriptor stack frames must be multiples of 16
;;; bytes under the PPC SVr4 ABI (though the EABI may be less
;;; restrictive).  On linux, two words are reserved for the stack
;;; backlink and saved LR (see SB-VM::NUMBER-STACK-DISPLACEMENT).

;;; ELFv2 (2.2.2.1): "The stack pointer (stored in r1) shall maintain
;;; quadword alignment."
(defconstant +stack-alignment-mask+
  ;; Duh.  PPC Linux (and VxWorks) adhere to the EABI.
  #-(or 64-bit darwin) 7
  ;; But Darwin doesn't
  #+(or 64-bit darwin) 15)

#+64-bit
(progn
(defconstant +parameter-save-area-offset+ #-ppc64-elfv1 4 #+ppc64-elfv1 6)
(defconstant +stack-frame-size+ (+ +parameter-save-area-offset+ 8))

;;; Every argument has a doubleword in the parameter save area, even if
;;; it's passed in a register.
(defstruct arg-state
  (doublewords 0)
  (fpr-args 0))

(defun next-doubleword (state)
  (prog1 (arg-state-doublewords state)
    (incf (arg-state-doublewords state))))

(defun int-arg (state prim-type reg-sc stack-sc)
  (let ((index (next-doubleword state)))
    (if (< index 8)
        (make-wired-tn* prim-type reg-sc (+ index nl0-offset))
        (make-wired-tn* prim-type stack-sc (+ index +parameter-save-area-offset+)))))

(defun float-arg (state prim-type reg-sc stack-sc)
  (let ((index (next-doubleword state)))
    (if (< (arg-state-fpr-args state) 13)
        (make-wired-tn* prim-type reg-sc (incf (arg-state-fpr-args state)))
        (make-wired-tn* prim-type stack-sc (+ index +parameter-save-area-offset+))))))

#-64-bit
(progn
(defstruct arg-state
  (gpr-args 0)
  (fpr-args 0)
  ;; SVR4 [a]abi wants two words on stack (callee saved lr,
  ;; backpointer).
  #-darwin (stack-frame-size 2)
  ;; PowerOpen ABI wants 8 words on the stack corresponding to GPR3-10
  ;; in addition to the 6 words of link area (see number-stack-displacement)
  #+darwin (stack-frame-size (+ 8 6)))

(defun int-arg (state prim-type reg-sc stack-sc)
  (let ((reg-args (arg-state-gpr-args state)))
    (cond ((< reg-args 8)
           (setf (arg-state-gpr-args state) (1+ reg-args))
           (make-wired-tn* prim-type reg-sc (+ reg-args nl0-offset)))
          (t
           (let ((frame-size (arg-state-stack-frame-size state)))
             (setf (arg-state-stack-frame-size state) (1+ frame-size))
             (make-wired-tn* prim-type stack-sc frame-size)))))))

(define-alien-type-method (integer :arg-tn) (type state)
  ;; A 64-bit integer goes in an aligned pair of registers or stack slots.
  #-64-bit
  (when (= (alien-type-alignment type) 64)
    (setf (arg-state-gpr-args state) (align-up (arg-state-gpr-args state) 2))
    (when (= (arg-state-gpr-args state) 8)
      (setf (arg-state-stack-frame-size state)
            (align-up (arg-state-stack-frame-size state) 2))))
  (if (alien-integer-type-signed type)
      (int-arg state #-64-bit 'signed-byte-32 #+64-bit 'signed-byte-64
               signed-reg-sc-number signed-stack-sc-number)
      (int-arg state #-64-bit 'unsigned-byte-32 #+64-bit 'unsigned-byte-64
               unsigned-reg-sc-number unsigned-stack-sc-number)))

(define-alien-type-method (system-area-pointer :arg-tn) (type state)
  (declare (ignore type))
  (int-arg state 'system-area-pointer sap-reg-sc-number sap-stack-sc-number))

;;; A single float on the stack is in the low half of its doubleword.
#+(and 64-bit big-endian)
(define-vop (store-single-float-arg)
  (:args (x :scs (single-reg))
         (nsp :scs (any-reg)))
  (:info offset)
  (:generator 1
    (inst stfs x nsp offset)))
#+64-bit
(define-alien-type-method (single-float :arg-tn) (type state)
  (declare (ignore type))
  (let ((tn (float-arg state 'single-float single-reg-sc-number single-stack-sc-number)))
    #+big-endian
    (when (sc-is tn single-stack)
      (let ((offset (+ (tn-byte-offset tn) 4)))
        (setf tn (make-arg-tn-loader
                  (list tn)
                  (lambda (arg call block nsp)
                    (sb-c::vop store-single-float-arg call block
                               (sb-c::lvar-tn call block arg) nsp offset))
                  offset))))
    tn))

;;; The Linux/PPC 32bit ABI says:
;;;
;;;   If a single-float arg has to go on the stack, it's promoted to
;;;   a double.
;;;
;;; gcc does:
;;;
;;;   Excess floats stored on the stack are stored as floats.
;;;
;;; We follow gcc.
#-(or 64-bit darwin)
(define-alien-type-method (single-float :arg-tn) (type state)
  (declare (ignore type))
  (let* ((fprs (arg-state-fpr-args state)))
    (cond ((< fprs 8)
           (incf (arg-state-fpr-args state))
           ;; Assign outgoing FPRs starting at FP1
           (make-wired-tn* 'single-float single-reg-sc-number (1+ fprs)))
          (t
           (let* ((stack-offset (arg-state-stack-frame-size state)))
             (setf (arg-state-stack-frame-size state) (+ stack-offset 1))
             (make-wired-tn* 'single-float single-stack-sc-number stack-offset))))))

#+64-bit
(define-alien-type-method (double-float :arg-tn) (type state)
  (declare (ignore type))
  (float-arg state 'double-float double-reg-sc-number double-stack-sc-number))

;;; If a single-float arg has to go on the stack, it's promoted to
;;; double.  That way, C programs can get subtle rounding errors when
;;; unrelated arguments are introduced.
#+darwin
(define-alien-type-method (single-float :arg-tn) (type state)
  (declare (ignore type))
  (let* ((fprs (arg-state-fpr-args state))
         (gprs (arg-state-gpr-args state)))
    (cond ((< gprs 8) ; and by implication also (< fprs 13)
           (incf (arg-state-fpr-args state))
           ;; Assign outgoing FPRs starting at FP1
           (list (make-wired-tn* 'single-float single-reg-sc-number (1+ fprs))
                 (int-arg state 'signed-byte-32 signed-reg-sc-number signed-stack-sc-number)))
          ((< fprs 13)
           ;; See comments below for double-float.
           (incf (arg-state-fpr-args state))
           (incf (arg-state-stack-frame-size state))
           (make-wired-tn* 'single-float single-reg-sc-number (1+ fprs)))
          (t
           ;; Pass on stack only
           (let ((stack-offset (arg-state-stack-frame-size state)))
             (incf (arg-state-stack-frame-size state))
             (make-wired-tn* 'single-float single-stack-sc-number stack-offset))))))

#-(or 64-bit darwin)
(define-alien-type-method (double-float :arg-tn) (type state)
  (declare (ignore type))
  (let* ((fprs (arg-state-fpr-args state)))
    (cond ((< fprs 8)
           (incf (arg-state-fpr-args state))
           ;; Assign outgoing FPRs starting at FP1
           (make-wired-tn* 'double-float double-reg-sc-number (1+ fprs)))
          (t
           (let* ((stack-offset (arg-state-stack-frame-size state)))
             (if (oddp stack-offset)
               (incf stack-offset))
             (setf (arg-state-stack-frame-size state) (+ stack-offset 2))
             (make-wired-tn* 'double-float double-stack-sc-number stack-offset))))))

#+darwin
(define-alien-type-method (double-float :arg-tn) (type state)
  (declare (ignore type))
  (let ((fprs (arg-state-fpr-args state))
        (gprs (arg-state-gpr-args state)))
    (cond ((< gprs 8) ; and by implication also (< fprs 13)
           (incf (arg-state-fpr-args state))
           ;; Assign outgoing FPRs starting at FP1
           ;;
           ;; The PowerOpen ABI says float values are stored in float
           ;; regs.  But if we're calling a varargs function, we also
           ;; need to put the float into some gprs.  We indicate this
           ;; to %alien-funcall ir2-convert by making a list of the
           ;; TNs for the float reg and for the int regs.
           ;;
           (list (make-wired-tn* 'double-float double-reg-sc-number (1+ fprs))
                 (int-arg state 'signed-byte-32 signed-reg-sc-number signed-stack-sc-number)
                 (int-arg state 'unsigned-byte-32 unsigned-reg-sc-number unsigned-stack-sc-number)))
          ((< fprs 13)
           (incf (arg-state-fpr-args state))
           (list (make-wired-tn* 'double-float double-reg-sc-number (1+ fprs))
                 (int-arg state 'signed-byte-32 signed-reg-sc-number signed-stack-sc-number)
                 (int-arg state 'unsigned-byte-32 unsigned-reg-sc-number unsigned-stack-sc-number)))
          (t
           ;; Pass on stack only
           (let ((stack-offset (arg-state-stack-frame-size state)))
             (incf (arg-state-stack-frame-size state) 2)
             (make-wired-tn* 'double-float double-stack-sc-number stack-offset))))))

;;; Result state handling

(defstruct result-state
  (num-results 0))

(defun result-reg-offset (slot)
  (ecase slot
    (0 nl0-offset)
    (1 nl1-offset)))

;;; FIXME: These #-DARWIN methods should be adjusted to take a state
;;; argument, firstly because that's our "official" API (see
;;; src/code/host-alieneval) and secondly because that way we can
;;; probably have less duplication of code.  -- CSR, 2003-07-29

(define-alien-type-method (system-area-pointer :result-tn) (type state)
  (declare (ignore type))
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (make-wired-tn* 'system-area-pointer sap-reg-sc-number
                      (result-reg-offset num-results))))

(define-alien-type-method (single-float :result-tn) (type state)
  (declare (ignore type state))
  (make-wired-tn* 'single-float single-reg-sc-number 1))

(define-alien-type-method (double-float :result-tn) (type state)
  (declare (ignore type state))
  (make-wired-tn* 'double-float double-reg-sc-number 1))

(define-alien-type-method (values :result-tn) (type state)
  (let ((values (alien-values-type-values type)))
    (when (> (length values) 2)
      (error "Too many result values from c-call."))
    (mapcar #'(lambda (type)
                (invoke-alien-type-method :result-tn type state))
            values)))

(define-alien-type-method (integer :result-tn) (type state)
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (multiple-value-bind (ptype reg-sc)
        (if (alien-integer-type-signed type)
            (values #-64-bit 'signed-byte-32 #+64-bit 'signed-byte-64
                    signed-reg-sc-number)
            (values #-64-bit 'unsigned-byte-32 #+64-bit 'unsigned-byte-64
                    unsigned-reg-sc-number))
      (make-wired-tn* ptype reg-sc (result-reg-offset num-results)))))

(defun make-call-out-tns (type)
  (declare (type alien-fun-type type))
  (let ((arg-state (make-arg-state)))
    (collect ((arg-tns))
      (dolist (arg-type (alien-fun-type-arg-types type))
        (arg-tns (invoke-alien-type-method :arg-tn arg-type arg-state)))
      (values (make-wired-tn* 'positive-fixnum any-reg-sc-number nsp-offset)
              #-64-bit
              (* (arg-state-stack-frame-size arg-state) n-word-bytes)
              #+64-bit
              (let ((size (+ +parameter-save-area-offset+
                             (max 8 (arg-state-doublewords arg-state)))))
                (cond #-ppc64-elfv1
                      ((= size +stack-frame-size+)
                       ;; no stack args
                       0)
                      (t
                       ;; it's later added by alloc-number-stack-space
                       (- (* size n-word-bytes) number-stack-displacement))))
              (arg-tns)
              (invoke-alien-type-method
               :result-tn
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
    (inst lr res  (make-fixup foreign-symbol :foreign))))

(define-vop (foreign-symbol-dataref-sap)
  (:translate foreign-symbol-dataref-sap)
  (:args)
  (:arg-types (:constant simple-string))
  (:info foreign-symbol)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    (inst lr res (make-fixup foreign-symbol :foreign-dataref))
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
  (:temporary (:scs (non-descriptor-reg)) temp)
  (:vop-var vop)
  (:generator 0
    (let ((cur-nfp (current-nfp-tn vop)))
      (when cur-nfp
        (store-stack-tn nfp-save cur-nfp))
      (load-asm-rtn-addr temp 'call-into-c)
      (move cfunc function)
      #+64-bit (emit-alignment 3 :long-nop)
      (inst mtctr temp)
      (inst bctrl)
      (when cur-nfp
        (load-stack-tn cur-nfp nfp-save)))))


(define-vop (alloc-number-stack-space)
  (:info amount)
  (:results (result :scs (sap-reg any-reg)))
  (:result-types system-area-pointer)
  (:temporary (:scs (unsigned-reg) :to (:result 0)) temp)
  (:generator 0
    (let ((delta (- (logandc2 (+ amount number-stack-displacement
                                 +stack-alignment-mask+)
                              +stack-alignment-mask+))))
      (cond ((typep delta '(signed-byte 16))
             (inst stnu nsp-tn nsp-tn delta))
            (t
             (inst lr temp delta)
             (inst stnux nsp-tn nsp-tn temp))))
    (unless (location= result nsp-tn)
      ;; They are only location= when the result tn was allocated by
      ;; make-call-out-tns above, which takes the number-stack-displacement
      ;; into account itself.
      (inst addi result nsp-tn number-stack-displacement))))

(define-vop (dealloc-number-stack-space)
  (:info amount)
  (:generator 0
    (let ((delta (logandc2 (+ amount number-stack-displacement
                              +stack-alignment-mask+)
                           +stack-alignment-mask+)))
      (cond ((typep delta '(signed-byte 16))
             (inst addi nsp-tn nsp-tn delta))
            (t
             (inst ln nsp-tn nsp-tn 0))))))

;;; Callbacks

;;; Where ALIEN-CALLBACK-ENTRY puts the address of the caller's stack arguments.
;;; It looks like a fixnum to the GC.
(defun callback-stack-args-tn ()
  (make-wired-tn* 'system-area-pointer sap-reg-sc-number l0-offset))

;;; ALIEN-CALLBACK-ENTRY moves the argument that C passes in FDEFN, where the
;;; GC would take it for an object.
(defun move-callback-argument-tn (tn)
  (when (and (= (tn-offset tn) fdefn-offset)
             (eq (sb-name (sc-sb (tn-sc tn))) 'registers))
    (setf (tn-offset tn) nargs-offset))
  tn)

#-sb-xc-host
(defun assemble-callback-stub (segment index)
  (let ((fun (make-random-tn (sc-or-lose 'any-reg) 12)))
    (flet ((load-word (reg value)
             ;; The LR macro would put a big constant in the code header.
             (inst lis reg (ldb (byte 16 16) value))
             (inst ori reg reg (ldb (byte 16 0) value))))
      (assemble (segment 'nil)
        ;; The function descriptor, which FIXUP-CALLBACK-STUB fills in.
        #+ppc64-elfv1 (dotimes (i 6) (inst nop))
        (load-word nargs-tn index)
        (load-word fun (+ (get-lisp-obj-address 'alien-callback-entry)
                          (- (ash symbol-value-slot word-shift) other-pointer-lowtag)))
        (loadw fun fun)
        (inst mtctr fun)
        (inst bctr)))))

;;; The stub doesn't use the TOC or environment pointers of the descriptor.
#+(and ppc64-elfv1 (not sb-xc-host))
(defun fixup-callback-stub (vector)
  (let ((sap (vector-sap vector)))
    (setf (sap-ref-64 sap 0) (+ (sap-int sap) 24))))

;;; For (CAS SAP-REF-{8,16,32})
#+64-bit
(defknown sign-extend ((signed-byte 64) t) fixnum
    (foldable flushable movable))

#+64-bit
(define-vop (sign-extend)
  (:translate sign-extend)
  (:args (val :scs (signed-reg)))
  (:arg-types signed-num (:constant fixnum))
  (:info size)
  (:results (res :scs (signed-reg)))
  (:result-types fixnum)
  (:generator 1
    (inst* (ecase size (8 'extsb) (16 'extsh) (32 'extsw)) res val)))

#+(and 64-bit (not sb-xc-host))
(defun sign-extend (x size)
  (declare (type (signed-byte 64) x))
  (ecase size
    (8 (sign-extend x size))
    (16 (sign-extend x size))
    (32 (sign-extend x size))))
