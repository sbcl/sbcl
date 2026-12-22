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

;;;; 2.2.2.1 General Stack Frame Requirements
;;;; The following general requirements apply to all stack frames:
;;;; * The stack shall be quadword aligned.
;;;; * The minimum stack frame size shall be 32 bytes.

;;;; "The stack pointer (stored in r1) shall maintain quadword alignment."
;;;; (quadword = 16 bytes)
(defconstant +stack-alignment-mask+ 15)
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
        (make-wired-tn* prim-type stack-sc (+ index +parameter-save-area-offset+)))))

(define-alien-type-method (integer :arg-tn) (type state)
  (if (alien-integer-type-signed type)
      (int-arg state 'signed-byte-64 signed-reg-sc-number signed-stack-sc-number)
      (int-arg state 'unsigned-byte-64 unsigned-reg-sc-number unsigned-stack-sc-number)))

(define-alien-type-method (system-area-pointer :arg-tn) (type state)
  (declare (ignore type))
  (int-arg state 'system-area-pointer sap-reg-sc-number sap-stack-sc-number))

;;; A single float on the stack is in the low half of its doubleword.
#+big-endian
(define-vop (store-single-float-arg)
  (:args (x :scs (single-reg))
         (nsp :scs (any-reg)))
  (:info offset)
  (:generator 1
    (inst stfs x nsp offset)))

(define-alien-type-method (single-float :arg-tn) (type state)
  (declare (ignore type))
  (let ((tn (float-arg state 'single-float single-reg-sc-number single-stack-sc-number)))
    #+big-endian
    (when (sc-is tn single-stack)
      (setf tn (make-arg-tn-loader
                (list tn)
                (let ((offset (+ (tn-byte-offset tn) 4)))
                  (lambda (arg call block nsp)
                    (sb-c::vop store-single-float-arg call block
                               (sb-c::lvar-tn call block arg) nsp offset))))))
    tn))

(define-alien-type-method (double-float :arg-tn) (type state)
  (declare (ignore type))
  (float-arg state 'double-float double-reg-sc-number double-stack-sc-number))

;;; Result state handling

(defstruct result-state
  (num-results 0))

(defun result-reg-offset (slot)
  (ecase slot
    (0 nl0-offset)
    (1 nl1-offset)))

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
            (values 'signed-byte-64 signed-reg-sc-number)
            (values 'unsigned-byte-64 unsigned-reg-sc-number))
      (make-wired-tn* ptype reg-sc (result-reg-offset num-results)))))

(defun make-call-out-tns (type)
  (declare (type alien-fun-type type))
  (let ((arg-state (make-arg-state)))
    (collect ((arg-tns))
      (dolist (arg-type (alien-fun-type-arg-types type))
        (arg-tns (invoke-alien-type-method :arg-tn arg-type arg-state)))
      (values (make-wired-tn* 'positive-fixnum any-reg-sc-number nsp-offset)
              (let ((size (+ +parameter-save-area-offset+
                             (max 8 (arg-state-doublewords arg-state)))))
                (cond #-ppc64-elfv1
                      ((= size +stack-frame-size+)
                       ;; no stack args
                       0)
                      (t
                       ;; it's later added by alloc-number-stack-space
                       (- size (/ number-stack-displacement n-word-bytes)))))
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
      (inst lr temp (make-fixup "call_into_c" :foreign))
      (move cfunc function)
      (emit-alignment 3 :long-nop)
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
    (let ((delta (- (logandc2 (+ (* amount n-word-bytes)
                                 number-stack-displacement +stack-alignment-mask+)
                              +stack-alignment-mask+))))
      (cond ((typep delta '(signed-byte 16))
             (inst stdu nsp-tn nsp-tn delta))
            (t
             (inst lr temp delta)
             (inst stdux nsp-tn nsp-tn temp))))
    (unless (location= result nsp-tn)
      ;; They are only location= when the result tn was allocated by
      ;; make-call-out-tns above, which takes the number-stack-displacement
      ;; into account itself.
      (inst addi result nsp-tn number-stack-displacement))))

(define-vop (dealloc-number-stack-space)
  (:info amount)
  (:generator 0
    (let ((delta (logandc2 (+ (* amount n-word-bytes)
                              number-stack-displacement +stack-alignment-mask+)
                           +stack-alignment-mask+)))
      (cond ((typep delta '(signed-byte 16))
             (inst addi nsp-tn nsp-tn delta))
            (t
             (inst ld nsp-tn nsp-tn 0))))))

;;; Callback

;;; The frame has the callee's linkage and parameter save areas, f1-f13
;;; and r3-r10.
(defconstant callback-frame-size
  (align-up (* (+ +stack-frame-size+ 13 8) n-word-bytes) (1+ +stack-alignment-mask+)))

;;; The offset in the frame of the register or caller's stack slot that
;;; TN is wired to.
(defun callback-frame-offset (tn)
  (let ((offset (tn-offset tn)))
    (ecase (sb-name (sc-sb (tn-sc tn)))
      (float-registers (* (+ +stack-frame-size+ (- offset 1)) n-word-bytes))
      (registers (* (+ +stack-frame-size+ 13 (- offset nl0-offset)) n-word-bytes))
      (non-descriptor-stack
       (+ callback-frame-size (* offset n-word-bytes)
          #+big-endian (if (sc-is tn single-stack) 4 0))))))

#-sb-xc-host
(progn
(defun assemble-callback-wrapper (segment index saved-tns result-tns)
  (flet ((reg (offset) (make-random-tn (sc-or-lose 'any-reg) offset))
         ;; The LR macro would put a big constant in the code header.
         (load-word (reg value)
           (inst lis reg (ldb (byte 16 16) value))
           (inst ori reg reg (ldb (byte 16 0) value))))
    (assemble (segment 'nil)
      ;; The function descriptor, which FIXUP-CALLBACK-WRAPPER fills in.
      #+ppc64-elfv1 (dotimes (i 6) (inst nop))
      (inst mflr (reg 0))
      (inst std (reg 0) nsp-tn (* 2 n-word-bytes))
      (inst stdu nsp-tn nsp-tn (- callback-frame-size))
      (dolist (tn saved-tns)
        (let ((offset (callback-frame-offset tn)))
          (sc-case tn
            (single-reg (inst stfs tn nsp-tn offset))
            (double-reg (inst stfd tn nsp-tn offset))
            (t (inst std tn nsp-tn offset)))))
      (load-word (reg 3) (fixnumize index))
      (move (reg 4) nsp-tn)
      (load-word (reg 12) (callback_wrapper_trampoline))
      #+ppc64-elfv1
      (progn
        (inst ld (reg 2) (reg 12) 8)
        (inst ld (reg 12) (reg 12) 0))
      (inst mtctr (reg 12))
      (inst bctrl)
      (dolist (tn result-tns)
        (let ((offset (callback-frame-offset tn)))
          (sc-case tn
            (single-reg (inst lfs tn nsp-tn offset))
            (double-reg (inst lfd tn nsp-tn offset))
            (t (inst ld tn nsp-tn offset)))))
      (inst addi nsp-tn nsp-tn callback-frame-size)
      (inst ld (reg 0) nsp-tn (* 2 n-word-bytes))
      (inst mtlr (reg 0))
      (inst blr))))

;;; Only the address in the descriptor matters, as the wrapper doesn't use
;;; the TOC or environment pointers.
#+ppc64-elfv1
(defun fixup-callback-wrapper (segment vector)
  (declare (ignore segment))
  (let ((sap (vector-sap vector)))
    (setf (sap-ref-64 sap 0) (+ (sap-int sap) 24)))))

;;; For (CAS SAP-REF-{8,16,32})
(defknown sign-extend ((signed-byte 64) t) fixnum
    (foldable flushable movable))

(define-vop (sign-extend)
  (:translate sign-extend)
  (:args (val :scs (signed-reg)))
  (:arg-types signed-num (:constant fixnum))
  (:info size)
  (:results (res :scs (signed-reg)))
  (:result-types fixnum)
  (:generator 1
    (inst* (ecase size (8 'extsb) (16 'extsh) (32 'extsw)) res val)))

#-sb-xc-host
(defun sign-extend (x size)
  (declare (type (signed-byte 64) x))
  (ecase size
    (8 (sign-extend x size))
    (16 (sign-extend x size))
    (32 (sign-extend x size))))
