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

(defconstant +number-stack-alignment-mask+ (1- (* n-word-bytes 2)))

(defconstant +max-register-args+ 8)

(defstruct (arg-state
            (:copier nil)
            (:predicate nil)
            (:constructor make-arg-state ()))
  (num-register-args 0)
  (fp-registers 0)
  (stack-frame-size 0))

(defstruct (result-state (:copier nil) (:predicate nil)
                         (:constructor make-result-state ()))
  (num-results 0))

(defun result-reg-offset (slot)
  (ecase slot
    (0 nl0-offset)
    (1 nl1-offset)))

(defun register-args-offset (index)
  (elt '#.(list nl0-offset nl1-offset nl2-offset nl3-offset nl4-offset nl5-offset nl6-offset
                      nl7-offset)
       index))

(define-vop (move-word-arg-stack)
  (:args (x :scs (signed-reg unsigned-reg single-reg))
         (fp :scs (any-reg)))
  (:info size offset)
  (:generator 0
    (let ((addr (@ fp (load-store-offset offset))))
      (ecase size
        (1
         (inst strb x addr))
        (2
         (inst strh x addr))
        (4
         (inst str (if (sc-is x single-reg)
                       x
                       (32-bit-reg x))
               addr))
        (8
         (inst str x addr))))))

(defun move-to-stack-location (value size offset prim-type sc node block nsp)
  (let ((temp-tn (sb-c:make-representation-tn
                  (primitive-type-or-lose prim-type)
                  sc)))
    (sb-c::emit-move node
                     block
                     (sb-c::lvar-tn node block value)
                     temp-tn)
    (sb-c::vop move-word-arg-stack node block temp-tn nsp size offset)))

(defun int-arg (state prim-type reg-sc stack-sc &optional (size 8))
  (let ((reg-args (arg-state-num-register-args state)))
    (cond ((< reg-args +max-register-args+)
           (setf (arg-state-num-register-args state) (1+ reg-args))
           (make-wired-tn* prim-type reg-sc (register-args-offset reg-args)))
          (t
           (let ((frame-size (align-up (arg-state-stack-frame-size state) size)))
             (setf (arg-state-stack-frame-size state) (+ frame-size size))
             (cond #+darwin
                   ((/= size n-word-bytes)
                    (make-arg-tn-loader
                     nil
                     (lambda (value node block nsp)
                       (move-to-stack-location value size frame-size
                                               prim-type reg-sc node block nsp))
                     frame-size))
                   (t
                    (make-wired-tn* prim-type stack-sc (truncate frame-size size)))))))))

(defun float-arg (state prim-type reg-sc stack-sc &optional (size 8))
  (let ((reg-args (arg-state-fp-registers state)))
    (cond ((< reg-args +max-register-args+)
           (setf (arg-state-fp-registers state) (1+ reg-args))
           (make-wired-tn* prim-type reg-sc reg-args))
          (t
           (let ((frame-size (align-up (arg-state-stack-frame-size state) size)))
             (setf (arg-state-stack-frame-size state) (+ frame-size size))
             (cond #+darwin
                   ((/= size n-word-bytes)
                    (make-arg-tn-loader
                     nil
                     (lambda (value node block nsp)
                       (move-to-stack-location value size frame-size
                                               prim-type reg-sc node block nsp))
                     frame-size))
                   (t
                    (make-wired-tn* prim-type stack-sc (truncate frame-size size)))))))))

(define-alien-type-method (integer :arg-tn) (type state)
 (let ((size #+darwin (truncate (alien-type-bits type) n-byte-bits)
             #-darwin n-word-bytes))
   (if (alien-integer-type-signed type)
       (int-arg state 'signed-byte-64 signed-reg-sc-number signed-stack-sc-number
                size)
       (int-arg state 'unsigned-byte-64 unsigned-reg-sc-number unsigned-stack-sc-number
                size))))

(define-alien-type-method (system-area-pointer :arg-tn) (type state)
  (declare (ignore type))
  (int-arg state 'system-area-pointer sap-reg-sc-number sap-stack-sc-number))

(define-alien-type-method (single-float :arg-tn) (type state)
  (declare (ignore type))
  (float-arg state 'single-float single-reg-sc-number single-stack-sc-number #+darwin 4))

(define-alien-type-method (double-float :arg-tn) (type state)
  (declare (ignore type))
  (float-arg state 'double-float double-reg-sc-number double-stack-sc-number))
;;;

(defknown sign-extend ((signed-byte 64) t) (signed-byte 32)
    (foldable flushable movable))

(defoptimizer (sign-extend derive-type) ((x size))
  (when (sb-c:constant-lvar-p size)
    (make-numeric-type 'signed-byte (sb-c:lvar-value size))))

(define-vop (sign-extend)
  (:translate sign-extend)
  (:args (val :scs (signed-reg)))
  (:arg-types signed-num (:constant fixnum))
  (:info size)
  (:results (res :scs (signed-reg)))
  (:result-types fixnum)
  (:generator 1
    (check-type size (member 8 16 32))
    (inst sbfm res val 0 (1- size))))

#-sb-xc-host
(defun sign-extend (x size)
  (declare (type (signed-byte 64) x))
  (ecase size
    (8 (sign-extend x size))
    (16 (sign-extend x size))
    (32 (sign-extend x size))))

(define-alien-type-method (integer :naturalize-gen) (type alien)
  (if (<= (alien-type-bits type) 32)
      (if (alien-integer-type-signed type)
          `(sign-extend ,alien ,(alien-type-bits type))
          `(logand ,alien ,(1- (ash 1 (alien-type-bits type)))))
      alien))

(define-alien-type-method (integer :result-tn) (type state)
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (multiple-value-bind (ptype reg-sc)
        (if (alien-integer-type-signed type)
            (values 'signed-byte-64 signed-reg-sc-number)
            (values 'unsigned-byte-64 unsigned-reg-sc-number))
      (make-wired-tn* ptype reg-sc
                        (result-reg-offset num-results)))))

(define-alien-type-method (system-area-pointer :result-tn) (type state)
  (declare (ignore type state))
  (make-wired-tn* 'system-area-pointer sap-reg-sc-number (result-reg-offset 0)))


(define-alien-type-method (single-float :result-tn) (type state)
  (declare (ignore type state))
  (make-wired-tn* 'single-float single-reg-sc-number 0))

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

;;;; Struct Return-by-Value Support for ARM64 (AAPCS64)

;;; Check if a record type is a Homogeneous Floating-point Aggregate (HFA)
;;; An HFA is a struct with 1-4 floating-point members of the same type.
;;; Members can be scalar floats, arrays of floats, or nested HFA structs.
(defun hfa-member-info (alien-type)
  "Return (values base-type count) for a potential HFA member, or NIL if not HFA-compatible.
   BASE-TYPE is 'single-float or 'double-float, COUNT is the number of elements."
  (cond
    ;; Single-float scalar
    ((sb-alien::alien-single-float-type-p alien-type)
     (values 'single-float 1))
    ;; Double-float scalar
    ((sb-alien::alien-double-float-type-p alien-type)
     (values 'double-float 1))
    ;; Array type - check if element type is float
    ((sb-alien::alien-array-type-p alien-type)
     (let ((element-type (sb-alien::alien-array-type-element-type alien-type))
           (dims (sb-alien::alien-array-type-dimensions alien-type)))
       ;; Only 1-D arrays for HFA
       (when (and (= (length dims) 1)
                  (integerp (first dims)))
         (let ((len (first dims)))
           (cond
             ((sb-alien::alien-single-float-type-p element-type)
              (values 'single-float len))
             ((sb-alien::alien-double-float-type-p element-type)
              (values 'double-float len))
             ;; Could also be an array of HFA structs
             ((sb-alien::alien-record-type-p element-type)
              (multiple-value-bind (nested-base nested-count)
                  (hfa-base-type element-type)
                (when nested-base
                  (values nested-base (* len nested-count)))))
             (t nil))))))
    ;; Nested record - recursively check HFA
    ((sb-alien::alien-record-type-p alien-type)
     (hfa-base-type alien-type))
    ;; Non-float field
    (t nil)))

(defun hfa-base-type (record-type)
  "Check if record is an HFA. Returns (values base-type member-count) where
   base-type is 'single-float or 'double-float, or NIL if not an HFA."
  (let ((fields (sb-alien::alien-record-type-fields record-type))
        (base-type nil)
        (count 0))
    (dolist (field fields)
      (let ((field-type (sb-alien::alien-record-field-type field)))
        (multiple-value-bind (member-base member-count)
            (hfa-member-info field-type)
          (cond
            ;; Not HFA-compatible member
            ((null member-base)
             (return-from hfa-base-type nil))
            ;; Compatible with existing base type (or first member)
            ((or (null base-type) (eq base-type member-base))
             (setf base-type member-base)
             (incf count member-count))
            ;; Mixed float types - not an HFA
            (t (return-from hfa-base-type nil))))))
    ;; HFA must have 1-4 members
    (when (and base-type (<= 1 count 4))
      (values base-type count))))

;;; Main classification function for ARM64 AAPCS64.
(defun classify-struct (record-type)
  "Classify struct for ARM64 AAPCS64 return."
  (let* ((bits (sb-alien::alien-type-bits record-type))
         (byte-size (ceiling bits 8))
         (alignment (sb-alien::alien-type-alignment record-type)))
    (multiple-value-bind (hfa-type hfa-count) (hfa-base-type record-type)
      (cond
        ;; HFA: return in floating-point registers
        (hfa-type
         (make-struct-classification
          :register-slots (make-list hfa-count :initial-element
                                 (if (eq hfa-type 'single-float) :single :double))
          :size byte-size
          :alignment alignment
          :memory-p nil))
        ;; Small non-HFA: return in x0 (and x1 if 9-16 bytes)
        ((<= byte-size 16)
         (make-struct-classification
          :register-slots (make-list (ceiling byte-size 8) :initial-element :integer)
          :size byte-size
          :alignment alignment
          :memory-p nil))
        ;; Large struct: use x8 indirect result
        (t
         (make-struct-classification
          :register-slots '(:memory)
          :size byte-size
          :alignment alignment
          :memory-p t))))))

;;; Result TN generation for record types
;;; Called from src/code/c-call.lisp
(defun record-result-tn (type state)
  "Handle struct return values."
  (let ((classification (classify-struct type)))
    (if (struct-classification-memory-p classification)
        ;; Large struct: return via hidden pointer in x8
        ;; The caller allocates space and passes pointer in x8
        (progn
          (setf (result-state-num-results state) 1)
          (make-wired-tn* 'system-area-pointer sap-reg-sc-number (result-reg-offset 0)))
        ;; Small struct: return in registers
        (let ((result-tns nil)
              (int-results 0)
              (fp-results 0))
          (dolist (class (struct-classification-register-slots classification))
            (ecase class
              (:integer
               (push (make-wired-tn* 'unsigned-byte-64
                                     unsigned-reg-sc-number
                                     (result-reg-offset int-results))
                     result-tns)
               (incf int-results))
              (:single
               (push (make-wired-tn* 'single-float
                                     single-reg-sc-number
                                     fp-results)
                     result-tns)
               (incf fp-results))
              (:double
               (push (make-wired-tn* 'double-float
                                     double-reg-sc-number
                                     fp-results)
                     result-tns)
               (incf fp-results))))
          (setf (result-state-num-results state) (+ int-results fp-results))
          (nreverse result-tns)))))

(define-vop (sap-ref-partial-64-c)
  (:args (sap :scs (sap-reg) :to :save))
  (:info offset bytes)
  (:results (res :scs (unsigned-reg)))
  (:temporary (:sc unsigned-reg) temp)
  (:generator 5
    (cond ((= bytes 8)
           (inst ldr res (@ sap offset)))
          (t
           (let ((shift 0))
             (when (>= bytes 4)
               (inst ldr (32-bit-reg res) (@ sap offset))
               (decf bytes 4)
               (incf offset 4)
               (setf shift 32))
             (when (>= bytes 2)
               (if (zerop shift)
                   (inst ldrh res (@ sap offset))
                   (progn
                     (inst ldrh temp (@ sap offset))
                     (inst bfi res temp shift 16)))
               (decf bytes 2)
               (incf offset 2)
               (incf shift 16))
             (when (>= bytes 1)
               (if (zerop shift)
                   (inst ldrb res (@ sap offset))
                   (progn
                     (inst ldrb temp (@ sap offset))
                     (inst bfi res temp shift 8)))))))))

;;; Arg TN generation for record types
;;; Called from src/code/c-call.lisp
(defun record-arg-tn (type state)
  "Handle struct arguments.
   For large structs (>16 bytes), returns a SAP TN for pointer passing.
   For small structs, returns a function that emits load VOPs."
  (let ((classification (classify-struct type)))
    (if (struct-classification-memory-p classification)
        ;; Large struct: pass by pointer
        (int-arg state 'system-area-pointer sap-reg-sc-number sap-stack-sc-number)
        ;; Small struct: allocate target TNs and return a function to load into them
        (let* ((arg-tns nil)
               (offsets nil)
               (offset 0)
               (slots (struct-classification-register-slots classification))
               (n-int (count :integer slots))
               (n-fp (+ (count :single slots) (count :double slots)))
               (bytes (ceiling (sb-alien::alien-type-bits type) n-byte-bits))
               stack)
          ;; Don't split between registers/stack
          (when (> (+ (arg-state-num-register-args state) n-int) +max-register-args+)
            (setf (arg-state-num-register-args state) +max-register-args+
                  stack t))
          (when (> (+ (arg-state-fp-registers state) n-fp) +max-register-args+)
            (setf (arg-state-fp-registers state) +max-register-args+
                  stack t))
          (cond ((not stack)
                 (dolist (class slots)
                   (ecase class
                     (:integer
                      (push (int-arg state 'unsigned-byte-64
                                     unsigned-reg-sc-number
                                     unsigned-stack-sc-number)
                            arg-tns)
                      (push (cons offset :integer) offsets)
                      (incf offset 8))
                     (:single
                      (push (float-arg state 'single-float
                                       single-reg-sc-number
                                       single-stack-sc-number #+darwin 4)
                            arg-tns)
                      (push (cons offset :single) offsets)
                      (incf offset 4))
                     (:double
                      (push (float-arg state 'double-float
                                       double-reg-sc-number
                                       double-stack-sc-number)
                            arg-tns)
                      (push (cons offset :double) offsets)
                      (incf offset 8))))
                 (setf arg-tns (nreverse arg-tns))
                 (setf offsets (nreverse offsets))
                 ;; Return arg-tn-loader with TNs exposed for register allocator
                 (make-arg-tn-loader
                  arg-tns
                  (lambda (arg call block nsp)
                    (declare (ignore nsp))
                    (let ((sap-tn (sb-c::lvar-tn call block arg)))
                      (loop for target-tn in arg-tns
                            for (off . class) in offsets
                            do (ecase class
                                 (:integer
                                  (let ((chunk (min bytes 8)))
                                    (sb-c::vop sap-ref-partial-64-c
                                               call block sap-tn off chunk target-tn)
                                    (decf bytes chunk)))
                                 (:single
                                  (sb-c::vop sap-ref-single-c
                                             call block sap-tn off target-tn)
                                  (decf bytes 4))
                                 (:double
                                  (sb-c::vop sap-ref-double-c
                                             call block sap-tn off target-tn)
                                  (decf bytes 8))))))))
                (stack
                 (let* ((alignment (or #+darwin (when (eq (first slots) :single) 4)
                                       n-word-bytes))
                        (frame-offset (align-up (arg-state-stack-frame-size state)
                                                alignment)))
                   (setf (arg-state-stack-frame-size state)
                         (+ frame-offset (align-up bytes alignment)))
                   (make-arg-tn-loader
                    nil
                    (lambda (arg call block nfp)
                      (let ((sap-tn (sb-c::lvar-tn call block arg))
                            (stack-offset frame-offset))
                        (loop for temp = (sb-c:make-representation-tn
                                          (primitive-type-or-lose 'unsigned-byte-64)
                                          unsigned-reg-sc-number)
                              do
                              (multiple-value-bind (sap-ref size)
                                  (cond
                                    ((>= bytes 8)
                                     (values 'sap-ref-64-c 8))
                                    ((>= bytes 4)
                                     (values 'sap-ref-32-c 4))
                                    ((>= bytes 2)
                                     (values 'sap-ref-16-c 2))
                                    (t
                                     (values 'sap-ref-8-c 1)))
                                (emit-and-insert-vop
                                 call block
                                 (template-or-lose sap-ref)
                                 (sb-c::reference-tn sap-tn nil)
                                 (sb-c::reference-tn temp t)
                                 nil
                                 (list offset))
                                (sb-c::vop move-word-arg-stack call block temp nfp size stack-offset)
                                (when (zerop (decf bytes size))
                                  (return))
                                (incf offset size)
                                (incf stack-offset size)))))
                    frame-offset))))))))

(defun make-call-out-tns (type)
  (let ((arg-state (make-arg-state))
        (result-type (alien-fun-type-result-type type)))
    (collect ((arg-tns))
      (let (#+darwin (variadic (sb-alien::alien-fun-type-varargs type)))
        (loop for i from 0
              for arg-type in (alien-fun-type-arg-types type)
              do
              #+darwin
              (when (eql i variadic)
                (setf (arg-state-num-register-args arg-state) +max-register-args+
                      (arg-state-fp-registers arg-state) +max-register-args+))
              (arg-tns (invoke-alien-type-method :arg-tn arg-type arg-state))))
      ;; Check if result is a large struct that needs hidden pointer
      (let* ((stack-frame-size (arg-state-stack-frame-size arg-state))
             ;; For large struct returns, we don't allocate stack space here
             ;; The IR1 transform allocates heap memory and passes it as first arg
             ;; We just return a flag indicating this is a large struct return
             (large-struct-return-p
               (when (sb-alien::alien-record-type-p result-type)
                 (let ((classification (classify-struct result-type)))
                   (struct-classification-memory-p classification)))))
        (values (make-normal-tn *fixnum-primitive-type*)
                stack-frame-size
                (arg-tns)
                (invoke-alien-type-method :result-tn result-type (make-result-state))
                ;; 5th value: T if large struct return (sret pointer passed as first arg)
                large-struct-return-p)))))

;;; VOP to set up for return of large structs (>16 bytes) via a
;;; hidden pointer: caller allocates memory and passes the address in
;;; x8.
(define-vop (set-struct-return-pointer)
  (:args (sap :scs (sap-reg) :target x8))
  (:temporary (:sc sap-reg :from (:argument 0) :offset 8) x8)  ; x8 is the indirect result register
  (:generator 1
    (move x8 sap)))

(define-vop (foreign-symbol-sap)
  (:translate foreign-symbol-sap)
  (:args)
  (:arg-types (:constant simple-string))
  (:info foreign-symbol)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    (load-foreign-symbol res foreign-symbol)))

(define-vop (foreign-symbol-dataref-sap)
  (:translate foreign-symbol-dataref-sap)
  (:args)
  (:arg-types (:constant simple-string))
  (:info foreign-symbol)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    (load-foreign-symbol res foreign-symbol :dataref t)))

#+(or sb-safepoint nonstop-foreign-call)
(defconstant thread-saved-csp-slot -1)

(defconstant-eqx +destroyed-c-registers+
  (loop for i from 0 to 18 collect i)
  #'equal)

(defun emit-c-call (vop nfp-save temp temp2 cfunc function args)
  (let ((cur-nfp (current-nfp-tn vop)))
    (when cur-nfp
      (store-stack-tn nfp-save cur-nfp))
    (when (sb-c:msan-unpoison sb-c:*compilation*)
      (loadw temp thread-tn thread-msan-param-tls-slot)
      ;; Unpoison parameters
      (do ((n 0 (+ n n-word-bytes))
           (arg args (tn-ref-across arg)))
          ((null arg))
        ;; KLUDGE: assume all parameters are 8 bytes or less
        (inst str zr-tn (@ temp n))))
    (assemble ()
      #+sb-thread
      (progn
        (inst add temp csp-tn (* 2 n-word-bytes))
        ;; Build a new frame to stash a pointer to the current code object
        ;; for the GC to see.
        (inst adr temp2 return)
        (inst stp cfp-tn temp2 (@ csp-tn))
        (storew-pair csp-tn thread-control-frame-pointer-slot temp thread-control-stack-pointer-slot thread-tn)
        ;; OK to run GC without stopping this thread from this point
        ;; on.
        #+(or sb-safepoint nonstop-foreign-call)
        (storew csp-tn thread-tn thread-saved-csp-slot)
        (cond ((stringp function)
               (invoke-foreign-routine function cfunc))
              (t
               (sc-case function
                 (sap-reg (move cfunc function))
                 (sap-stack
                  (load-stack-offset cfunc cur-nfp function)))
               (inst blr cfunc)))
        ;; Blank all boxed registers that potentially contain Lisp
        ;; pointers, not just volatile ones, since GC could
        ;; potentially observe stale pointers otherwise.
        (loop for reg in (set-difference descriptor-regs
                                         ;; any-reg temporaries contain no pointers
                                         (list #-immobile-space r9-offset ;; invoke-foreign-routine doesn't touch it
                                               r10-offset lexenv-offset))
              do (inst mov
                       (make-random-tn (sc-or-lose 'descriptor-reg) reg)
                       0))
        ;; No longer OK to run GC except at safepoints.
        #+(or sb-safepoint nonstop-foreign-call)
        (storew zr-tn thread-tn thread-saved-csp-slot))
      (storew zr-tn thread-tn thread-control-stack-pointer-slot)
      return
      #-sb-thread
      (progn
        temp2
        (if (stringp function)
            (load-foreign-symbol cfunc function)
            (sc-case function
              (sap-reg (move cfunc function))
              (sap-stack
              (load-stack-offset cfunc cur-nfp function))))
        (invoke-foreign-routine "call_into_c" temp))
      (when cur-nfp
        (load-stack-tn cur-nfp nfp-save)))))

(eval-when (#-sb-xc :compile-toplevel :load-toplevel :execute)
  (defun destroyed-c-registers ()
    (let ((gprs +destroyed-c-registers+)
          (vars))
      (append
       (loop for gpr in gprs
             collect `(:temporary (:sc any-reg :offset ,gpr :from :eval :to :result)
                                  ,(car (push (gensym) vars))))
       (loop for float to 31
             collect `(:temporary (:sc single-reg :offset ,float :from :eval :to :result)
                                  ,(car (push (gensym) vars))))
       `((:ignore ,@vars))))))

(define-vop (call-out)
  (:args (function :scs (sap-reg sap-stack))
         (args :more t))
  (:results (results :more t))
  (:ignore results lr)
  (:temporary (:sc non-descriptor-reg :offset lr-offset) lr)
  (:temporary (:sc any-reg :offset r9-offset
               :from (:argument 0) :to (:result 0)) cfunc)
  (:temporary (:sc control-stack :offset nfp-save-offset) nfp-save)
  (:temporary (:sc any-reg :offset r10-offset) temp)
  (:temporary (:sc any-reg :offset lexenv-offset) temp2)
  (:vop-var vop)
  (:generator 0
    (emit-c-call vop nfp-save temp temp2 cfunc function args))
  .
  #. (destroyed-c-registers))

;;; Manually load the fixup instead of using foreign-symbol-sap,
;;; because it wants to go to r9, which is not compatible with sap-reg.
(define-vop (call-out-named call-out)
  (:args (args :more t))
  (:info function variadic)
  (:ignore results variadic lr))

(define-vop (alloc-number-stack-space)
  (:info amount)
  (:result-types system-area-pointer)
  (:results (result :scs (sap-reg any-reg)))
  (:generator 0
    (unless (zerop amount)
      (let ((delta (logandc2 (+ amount +number-stack-alignment-mask+)
                             +number-stack-alignment-mask+)))
        (inst sub nsp-tn nsp-tn (add-sub-immediate delta))
        (inst mov-sp result nsp-tn)
        (when (sb-c:msan-unpoison sb-c:*compilation*)
          (inst eor tmp-tn result #x800000000000)
          (inst eor tmp-tn tmp-tn #x300000000000)
          (cond ((<= delta 64)
                 (dotimes (i (ash delta -4))
                   (inst stp zr-tn zr-tn (@ tmp-tn (* i 16)))))
                (t
                 (inst mov result delta)
                 (let ((loop (gen-label)))
                   (emit-label loop)
                   (inst stp zr-tn zr-tn (@ tmp-tn 16 :post-index))
                   (inst subs result result 16)
                   (inst b :ne loop))
                 (inst mov-sp result nsp-tn))))))))

(define-vop (dealloc-number-stack-space)
  (:info amount)
  (:generator 0
    (unless (zerop amount)
      (let ((delta (logandc2 (+ amount +number-stack-alignment-mask+)
                             +number-stack-alignment-mask+)))
        (inst add nsp-tn nsp-tn (add-sub-immediate delta))))))

;;; Callback

;;; The frame has x0-x8, d0-d7, and the saved x29 and x30.
(defconstant callback-frame-size 160)
(defconstant callback-stack-args-offset callback-frame-size)

;;; The offset in the frame of the register or caller's stack slot that
;;; TN is wired to.
(defun callback-frame-offset (tn)
  (let ((offset (* (tn-offset tn) n-word-bytes)))
    (ecase (sb-name (sc-sb (tn-sc tn)))
      (registers offset)
      (float-registers (+ 80 offset))
      (non-descriptor-stack (+ callback-stack-args-offset offset)))))

(defun struct-return-pointer-tn ()
  (make-random-tn (sc-or-lose 'sap-reg) 8))

#-sb-xc-host
(defun assemble-callback-wrapper (segment index saved-tns result-tns)
  (flet ((reg (offset) (make-random-tn (sc-or-lose 'any-reg) offset))
         (slot (tn) (@ nsp-tn (callback-frame-offset tn))))
    (assemble (segment 'nil)
      ;; Reserve 8 bytes before the entrypoint for a KCFI type ID,
      ;; optionally filled in before passing to foreign code.
      (inst nop) (inst nop)
      (inst sub nsp-tn nsp-tn callback-frame-size)
      (inst stp (reg 29) lr-tn (@ nsp-tn 144))
      (inst add (reg 29) nsp-tn 144)
      (dolist (tn saved-tns)
        (inst str tn (slot tn)))
      (load-immediate-word (reg 0) (fixnumize index))
      (inst mov-sp (reg 1) nsp-tn)
      (load-immediate-word (reg 3) (callback_wrapper_trampoline))
      (inst blr (reg 3))
      (dolist (tn result-tns)
        (inst ldr tn (slot tn)))
      (inst ldp (reg 29) lr-tn (@ nsp-tn 144))
      (inst add nsp-tn nsp-tn callback-frame-size)
      (inst ret))))
