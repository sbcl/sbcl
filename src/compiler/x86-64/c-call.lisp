;;;; the VOPs and other necessary machine specific support
;;;; routines for call-out to C

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")

;; The MOVE-ARG vop is going to store args on the stack for
;; call-out. These tn's will be used for that. move-arg is normally
;; used for things going down the stack but C wants to have args
;; indexed in the positive direction.

(defstruct (arg-state (:copier nil))
  (register-args 0)
  (xmm-args 0)
  (stack-frame-size 0))
(declaim (freeze-type arg-state))

;;; Cache for struct classification to avoid redundant computation.
;;; Bound in make-call-out-tns when processing struct return types.
(defvar *cached-struct-classification* nil)

(defconstant max-int-args #.(length *c-call-register-arg-offsets*))
(defconstant max-xmm-args #+win32 4 #-win32 8)

(defun int-arg (state prim-type reg-sc stack-sc)
  (let ((reg-args (max (arg-state-register-args state)
                       #+win32 (arg-state-xmm-args state))))
    (cond ((< reg-args max-int-args)
           (setf (arg-state-register-args state) (1+ reg-args))
           (make-wired-tn* prim-type reg-sc
                             (nth reg-args *c-call-register-arg-offsets*)))
          (t
           (let ((frame-size (arg-state-stack-frame-size state)))
             (setf (arg-state-stack-frame-size state) (1+ frame-size))
             (make-wired-tn* prim-type stack-sc frame-size))))))

(define-alien-type-method (integer :arg-tn) (type state)
  (if (alien-integer-type-signed type)
      (int-arg state 'signed-byte-64 signed-reg-sc-number signed-stack-sc-number)
      (int-arg state 'unsigned-byte-64 unsigned-reg-sc-number unsigned-stack-sc-number)))

(define-alien-type-method (system-area-pointer :arg-tn) (type state)
  (declare (ignore type))
  (int-arg state 'system-area-pointer sap-reg-sc-number sap-stack-sc-number))

(defun float-arg (state prim-type reg-sc stack-sc)
  (let ((xmm-args (max (arg-state-xmm-args state)
                        #+win32 (arg-state-register-args state))))
    (cond ((< xmm-args max-xmm-args)
           (setf (arg-state-xmm-args state) (1+ xmm-args))
           (make-wired-tn* prim-type reg-sc xmm-args))
          (t
           (let ((frame-size (arg-state-stack-frame-size state)))
             (setf (arg-state-stack-frame-size state) (1+ frame-size))
             (make-wired-tn* prim-type stack-sc frame-size))))))

(define-alien-type-method (double-float :arg-tn) (type state)
  (declare (ignore type))
  (float-arg state 'double-float double-reg-sc-number double-stack-sc-number))

(define-alien-type-method (single-float :arg-tn) (type state)
  (declare (ignore type))
  (float-arg state 'single-float single-reg-sc-number single-stack-sc-number))

(defstruct (result-state (:copier nil))
  (num-results 0))
(declaim (freeze-type result-state))

(defun result-reg-offset (slot)
  (ecase slot
    (0 rax-offset)
    (1 rdx-offset)))

(define-alien-type-method (integer :result-tn) (type state)
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (multiple-value-bind (ptype reg-sc)
        (if (alien-integer-type-signed type)
            (values 'signed-byte-64 signed-reg-sc-number)
            (values 'unsigned-byte-64 unsigned-reg-sc-number))
      (make-wired-tn* ptype reg-sc (result-reg-offset num-results)))))

(define-alien-type-method (integer :naturalize-gen) (type alien)
  (if (<= (alien-type-bits type) 32)
      (if (alien-integer-type-signed type)
          `(sign-extend ,alien ,(alien-type-bits type))
          `(logand ,alien ,(1- (ash 1 (alien-type-bits type)))))
      alien))

(define-alien-type-method (system-area-pointer :result-tn) (type state)
  (declare (ignore type))
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (make-wired-tn* 'system-area-pointer sap-reg-sc-number
                      (result-reg-offset num-results))))

(define-alien-type-method (double-float :result-tn) (type state)
  (declare (ignore type))
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (make-wired-tn* 'double-float double-reg-sc-number num-results)))

(define-alien-type-method (single-float :result-tn) (type state)
  (declare (ignore type))
  (let ((num-results (result-state-num-results state)))
    (setf (result-state-num-results state) (1+ num-results))
    (make-wired-tn* 'single-float single-reg-sc-number num-results)))

(define-alien-type-method (values :result-tn) (type state)
  (let ((values (alien-values-type-values type)))
    (when (> (length values) 2)
      (error "Too many result values from c-call."))
    (mapcar (lambda (type)
              (invoke-alien-type-method :result-tn type state))
            values)))

;;;; Struct Return-by-Value Support (System V AMD64 ABI)

#-win32
(defun classify-field-sysv-amd64 (type)
  "Classify a leaf scalar field for SysV AMD64 ABI.
   Returns :INTEGER, :DOUBLE, or :MEMORY.  Aggregates (records and
   arrays) are flattened by CLASSIFY-STRUCT and never reach here."
  (cond
    ((sb-alien::alien-integer-type-p type) :integer)
    ((sb-alien::alien-pointer-type-p type) :integer)
    ((sb-alien::alien-single-float-type-p type) :double)
    ((sb-alien::alien-double-float-type-p type) :double)
    ((typep type 'sb-alien::alien-system-area-pointer-type) :integer)
    (t :memory)))

;;; Merge two classes within an eightbyte per ABI rules
#-win32
(defun merge-classes (class1 class2)
  "Merge two classes within an eightbyte per ABI rules.
   INTEGER dominates SSE; MEMORY dominates everything."
  (cond
    ((eq class1 class2) class1)
    ((eq class1 :no-class) class2)
    ((eq class2 :no-class) class1)
    ((or (eq class1 :memory) (eq class2 :memory)) :memory)
    ((or (eq class1 :integer) (eq class2 :integer)) :integer)
    (t :double)))

;;; Main classification function for x86-64 System V AMD64 ABI
#-win32
(defun classify-struct (record-type)
  "Classify struct for x86-64 System V ABI return.
   Returns STRUCT-CLASSIFICATION.

   Walks fields recursively, descending into nested records and arrays
   so each leaf scalar contributes to the eightbyte it lands in."
  (let* ((bits (alien-type-bits record-type))
         (byte-size (ceiling bits 8))
         (alignment (alien-type-alignment record-type)))
    ;; Rule: Structs > 16 bytes always use memory (hidden pointer)
    (when (> byte-size 16)
      (return-from classify-struct
        (make-struct-classification
         :register-slots '(:memory)
         :size byte-size
         :alignment alignment
         :memory-p t)))

    (let* ((num-eightbytes (ceiling byte-size 8))
           (eightbytes (make-list num-eightbytes :initial-element :no-class)))
      (labels ((merge-leaf (offset-bytes size-bytes class align-bytes)
                 (if (and (> align-bytes 0)
                          (plusp (mod offset-bytes align-bytes)))
                     ;; Unaligned fields go to memory
                     (setf (first eightbytes) :memory)
                     (loop for byte-offset from offset-bytes
                           below (+ offset-bytes size-bytes)
                           by 8
                           for eb = (floor byte-offset 8)
                           when (< eb num-eightbytes)
                           do (setf (nth eb eightbytes)
                                    (merge-classes (nth eb eightbytes) class)))))
               (walk (type offset-bytes)
                 (cond
                   ((alien-record-type-p type)
                    (dolist (field (alien-record-type-fields type))
                      (walk (alien-record-field-type field)
                            (+ offset-bytes
                               (floor (alien-record-field-offset field) 8)))))
                   ((alien-array-type-p type)
                    (let* ((elt (alien-array-type-element-type type))
                           (elt-bytes (ceiling (alien-type-bits elt) 8))
                           (n (or (first (alien-array-type-dimensions type)) 0)))
                      (dotimes (i n)
                        (walk elt (+ offset-bytes (* i elt-bytes))))))
                   ;; Leaf scalar
                   (t
                    (merge-leaf offset-bytes
                                (ceiling (alien-type-bits type) 8)
                                (classify-field-sysv-amd64 type)
                                (floor (alien-type-alignment type) 8))))))
        (walk record-type 0))
      (cond ((member :memory eightbytes)
             ;; If anything goes to memory then everything goes too
          (setf eightbytes '(:memory)))
            (t
             ;; Convert remaining :no-class to :integer (padding bytes are treated as integer)
             (setf eightbytes
                   (mapcar (lambda (c) (if (eq c :no-class) :integer c)) eightbytes))
             ;; The last byte might be single
             (when (and (eq (car (last eightbytes)) :double)
                        (<= (- byte-size (* 8 (1- num-eightbytes))) 4))
               (setf (car (last eightbytes)) :single))))
      (make-struct-classification
       :register-slots eightbytes
       :size byte-size
       :alignment alignment
       :memory-p (and (member :memory eightbytes) t)))))

#+win32
(defun classify-struct (record-type)
  "Classify struct for Windows AMD64 ABI.
Size-based only: <=8 bytes in single integer register, >8 bytes via pointer.
Floats are passed in integer registers."
  (let* ((bits (alien-type-bits record-type))
         (byte-size (ceiling bits 8))
         (alignment (alien-type-alignment record-type)))
    (if (member byte-size '(1 2 4 8))
        ;; Small aligned struct: single integer
        (make-struct-classification
         :register-slots '(:integer)
         :size byte-size
         :alignment alignment
         :memory-p nil)
        ;; Large struct: hidden pointer
        (make-struct-classification
         :register-slots '(:memory)
         :size byte-size
         :alignment alignment
         :memory-p t))))

;;; Result TN generation for record types
;;; Called from src/code/c-call.lisp

;;; Windows verison: large struct uses pointer in RAX, otherwise value in RAX

#+win32
(defun record-result-tn (type state)
  "Handle struct return values."
  (let ((classification (or *cached-struct-classification*
                            (classify-struct type))))
    (setf (result-state-num-results state) 1)
    (if (struct-classification-memory-p classification)
        (make-wired-tn* 'system-area-pointer sap-reg-sc-number rax-offset)
        (make-wired-tn* 'unsigned-byte-64 unsigned-reg-sc-number rax-offset))))

#-win32
(defun record-result-tn (type state)
  "Handle struct return values."
  (let ((classification (or *cached-struct-classification*
                            (classify-struct type))))
    (if (struct-classification-memory-p classification)
        (progn
          (setf (result-state-num-results state) 1)
          (make-wired-tn* 'system-area-pointer sap-reg-sc-number rax-offset))
        (let ((result-tns nil)
              (int-results 0)
              (sse-results 0))
          (dolist (class (struct-classification-register-slots classification))
            (ecase class
              (:integer
               (push (make-wired-tn* 'unsigned-byte-64
                                     unsigned-reg-sc-number
                                     (result-reg-offset int-results))
                     result-tns)
               (incf int-results))
              (:double
               (push (make-wired-tn* 'double-float
                                     double-reg-sc-number
                                     sse-results)
                     result-tns)
               (incf sse-results))
              (:single
               (push (make-wired-tn* 'single-float
                                     single-reg-sc-number
                                     sse-results)
                     result-tns)
               (incf sse-results))))
          (setf (result-state-num-results state) (+ int-results sse-results))
          (nreverse result-tns)))))

;;; VOPs for struct argument passing
;;; These VOPs load eightbytes from a struct SAP into target registers

(defun emit-load-partial-int (target sap offset size temp)
  (ecase size
    (8 (inst mov :qword target (ea offset sap)))
    (4 (inst mov :dword target (ea offset sap))) ; zero-extends
    (2 (inst movzx '(:word :qword) target (ea offset sap)))
    (1 (inst movzx '(:byte :qword) target (ea offset sap)))
    (3
     (inst movzx '(:word :qword) target (ea offset sap))
     (inst movzx '(:byte :qword) temp   (ea (+ offset 2) sap))
     (inst shl temp 16)
     (inst or target temp))
    (5
     (inst mov :dword target (ea offset sap))
     (inst movzx '(:byte :qword) temp (ea (+ offset 4) sap))
     (inst shl temp 32)
     (inst or target temp))
    (6
     (inst mov :dword target (ea offset sap))
     (inst movzx '(:word :qword) temp (ea (+ offset 4) sap))
     (inst shl temp 32)
     (inst or target temp))
    (7
     (inst mov :dword target (ea offset sap))
     (inst movzx '(:word :qword) temp (ea (+ offset 4) sap))
     (inst shl temp 32)
     (inst or target temp)
     (inst movzx '(:byte :qword) temp (ea (+ offset 6) sap))
     (inst shl temp 48)
     (inst or target temp))))

(define-vop (load-struct-int-arg)
  (:args (sap :scs (sap-reg) :to :save))
  (:info offset size)
  (:results (target :scs (unsigned-reg signed-reg)))
  (:temporary (:sc unsigned-reg) temp)
  (:generator 5
    (emit-load-partial-int target sap offset size temp)))

(define-vop (load-struct-sse-arg)
  (:args (sap :scs (sap-reg)))
  (:info offset size)
  (:results (target :scs (double-reg single-reg)))
  (:generator 5
    (ecase size
      (4 (inst movss target (ea offset sap)))
      (8 (inst movsd target (ea offset sap))))))

;;; VOP to copy a full or partial qword from struct SAP to the C
;;; argument stack Used for passing large structs (>16 bytes) by value

(define-vop (copy-struct-arg-to-stack)
  (:args (sap :scs (sap-reg) :to :save)
         (nsp :scs (any-reg)))
  (:info src-offset dst-offset size)
  (:temporary (:sc unsigned-reg :from (:argument 0)) temp)
  (:temporary (:sc unsigned-reg) temp2)
  (:generator 5
    (emit-load-partial-int temp sap src-offset size temp2)
    (inst mov :qword (ea dst-offset nsp) temp)))

;;; Arg TN generation for record types
;;; Called from src/code/c-call.lisp

;;; Windows: structs >8 bytes passed by pointer, <=8 bytes in
;;; integer register.
#+win32
(defun record-arg-tn (type state)
  "Handle struct arguments."
  (let* ((classification (classify-struct type))
         (arg-tn (int-arg state 'unsigned-byte-64
                          unsigned-reg-sc-number unsigned-stack-sc-number))
         (temp (and (sc-is arg-tn unsigned-stack)
                    (sb-c:make-representation-tn (primitive-type-or-lose 'unsigned-byte-64)
                                                 unsigned-reg-sc-number)))
         (move-target (or temp arg-tn)))
    (make-arg-tn-loader
     (list arg-tn)
     (if (struct-classification-memory-p classification)
         (lambda (arg call block nsp)
           (let ((sap-tn (sb-c::lvar-tn call block arg)))
             (sb-c::vop sap-int call block sap-tn move-target)
             (when temp
               (sb-c::vop move-word-arg call block temp nsp arg-tn))))
         (lambda (arg call block nsp)
           (sb-c::vop sap-ref-64 call block (sb-c::lvar-tn call block arg)
                      (emit-constant 0) move-target)
           (when temp
             (sb-c::vop move-word-arg call block temp nsp arg-tn)))))))

;;; System V: structs >16 bytes copied to stack, <=16 bytes in up to 2
;;; registers.
#-win32
(defun record-arg-tn (type state)
  "Handle struct arguments.
   For large structs (>16 bytes), copies to stack per System V AMD64 ABI.
   For small structs, returns a function that emits load VOPs into registers."
  (let* ((classification (classify-struct type))
         (struct-size (struct-classification-size classification))
         (slots (struct-classification-register-slots classification)))
    (if (or (struct-classification-memory-p classification)
            (let ((n-int (count :integer slots))
                  (n-fp (+ (count :single slots) (count :double slots))))
              ;; Don't split between registers/stack
              (or (> (+ (arg-state-register-args state) n-int) max-int-args)
                  (> (+ (arg-state-xmm-args state) n-fp) max-xmm-args))))
        ;; Large struct: copy to stack (System V AMD64 ABI)
        ;; The struct is passed by value on the stack, not by pointer
        (let* ((words (ceiling struct-size 8))
               (stack-base (arg-state-stack-frame-size state)))
          ;; Reserve stack slots for the struct
          (incf (arg-state-stack-frame-size state) words)
          ;; Return a function that copies the struct to the stack
          (make-arg-tn-loader
           nil
           (lambda (arg call block nsp)
             (let ((sap-tn (sb-c::lvar-tn call block arg)))
               (loop for i from 0 below words
                     for src-offset = (* i 8)
                     for dst-offset = (* (+ stack-base i) n-word-bytes)
                     for load-size = (min 8 (- struct-size src-offset))
                     do (emit-and-insert-vop
                         call block
                         (template-or-lose 'copy-struct-arg-to-stack)
                         (reference-tn-list (list sap-tn nsp) nil)
                         nil  ; no results
                         nil  ; insert at end
                         (list src-offset dst-offset load-size)))))
           (* stack-base n-word-bytes)))
        ;; Small struct: allocate target TNs and return a function to load into them
        (let ((arg-tns nil)
              (offsets nil)
              (offset 0))
          (dolist (class slots)
            (ecase class
              (:integer
               (push (int-arg state 'unsigned-byte-64
                              unsigned-reg-sc-number
                              unsigned-stack-sc-number)
                     arg-tns)
               (push (cons offset :integer) offsets))
              (:double
               (push (float-arg state 'double-float
                                double-reg-sc-number
                                double-stack-sc-number)
                     arg-tns)
               (push (cons offset :double) offsets))
              (:single
               (push (float-arg state 'single-float
                                single-reg-sc-number
                                single-stack-sc-number)
                     arg-tns)
               (push (cons offset :single) offsets)))
            (incf offset 8))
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
                     for load-size = (min 8 (- struct-size off))
                     do (let ((vop (ecase class
                                     (:integer 'load-struct-int-arg)
                                     ((:single :double) 'load-struct-sse-arg))))
                          (emit-and-insert-vop
                           call block
                           (template-or-lose vop)
                           (sb-c::reference-tn sap-tn nil)
                           (sb-c::reference-tn target-tn t)
                           nil
                           (list off load-size)))))))))))

;;; VOP to set up hidden struct return pointer in first arg register.
#+win32
(define-vop (set-struct-return-pointer)
  (:args (sap :scs (sap-reg) :target rcx))
  (:temporary (:sc sap-reg :offset rcx-offset) rcx)
  (:generator 1
    (move rcx sap)))

#-win32
(define-vop (set-struct-return-pointer)
  (:args (sap :scs (sap-reg) :target rdi))
  (:temporary (:sc sap-reg :offset rdi-offset :from (:argument 0)) rdi)  ; RDI is the first arg register
  (:generator 1
    (move rdi sap)))

(defun make-call-out-tns (type)
  (let ((arg-state (make-arg-state))
        (result-type (alien-fun-type-result-type type)))
    ;; Check for large struct return and reserve first arg register
    ;; for sret pointer
    ;; Cache the classification to avoid recomputing it in record-result-tn
    (let* ((result-classification
             (when (alien-record-type-p result-type)
               (classify-struct result-type)))
           (large-struct-return-p
             (and result-classification
                  (struct-classification-memory-p result-classification))))
      ;; For large struct returns, consume first int arg register
      ;; so regular arguments start from the second register
      (when large-struct-return-p
        (setf (arg-state-register-args arg-state) 1))
      (collect ((arg-tns))
        (dolist (arg-type (alien-fun-type-arg-types type))
          (arg-tns (invoke-alien-type-method :arg-tn arg-type arg-state)))
        (let ((stack-frame-size (* (arg-state-stack-frame-size arg-state) n-word-bytes))
              ;; Bind cached classification so record-result-tn doesn't recompute
              (*cached-struct-classification* result-classification))
          (values (make-wired-tn* 'positive-fixnum any-reg-sc-number rsp-offset)
                  stack-frame-size
                  (arg-tns)
                  (invoke-alien-type-method :result-tn result-type (make-result-state))
                  ;; 5th value: T if large struct return (sret pointer passed as first arg)
                  large-struct-return-p))))))


(deftransform %alien-funcall ((function type &rest args) * * :node node)
  (aver (sb-c:constant-lvar-p type))
  (let* ((type (sb-c:lvar-value type))
         (env (sb-c::node-lexenv node))
         (arg-types (alien-fun-type-arg-types type))
         (result-type (alien-fun-type-result-type type))
         ;; Large struct returns have a hidden first arg (sret pointer) added by IR1
         #-sb-xc-host
         (large-struct-return-p
           (multiple-value-bind (in-registers-p register-slots size)
               (sb-alien::struct-return-info result-type)
             (declare (ignore register-slots))
             (and size (not in-registers-p))))
         #+sb-xc-host
         (large-struct-return-p nil))
    (aver (= (length arg-types)
             (- (length args) (if large-struct-return-p 1 0))))
    (if (or (some #'(lambda (type)
                      (and (alien-integer-type-p type)
                           (> (sb-alien::alien-integer-type-bits type) 64)))
                  arg-types)
            (and (alien-integer-type-p result-type)
                 (> (sb-alien::alien-integer-type-bits result-type) 64)))
        (collect ((new-args) (lambda-vars) (new-arg-types))
          ;; When the OUTER struct-return path injected a hidden
          ;; buffer SAP as the first arg, thread it through.
          (let ((buf-var (and large-struct-return-p (gensym "BUF"))))
            (when buf-var
              (lambda-vars buf-var)
              (new-args buf-var)))
          (dolist (type arg-types)
            (let ((arg (gensym)))
              (lambda-vars arg)
              (cond ((and (alien-integer-type-p type)
                          (> (sb-alien::alien-integer-type-bits type) 64))
                     (let ((signed (alien-integer-type-signed type)))
                       (new-args `(ldb (byte 64 0) ,arg))
                       (new-args (if signed
                                     `(sb-c::mask-signed-field 64 (ldb (byte 64 64) ,arg))
                                     `(ldb (byte 64 64) ,arg)))
                       (new-arg-types (parse-alien-type '(unsigned 64) env))
                       (if signed
                           (new-arg-types (parse-alien-type '(signed 64) env))
                           (new-arg-types (parse-alien-type '(unsigned 64) env)))))
                    (t
                     (new-args arg)
                     (new-arg-types type)))))
          (cond ((and (alien-integer-type-p result-type)
                      (> (sb-alien::alien-integer-type-bits result-type) 64))
                 (let ((new-result-type
                        (let ((sb-alien::*values-type-okay* t))
                          (parse-alien-type
                           (if (alien-integer-type-signed result-type)
                               '(values (unsigned 64) (signed 64))
                               '(values (unsigned 64) (unsigned 64)))
                           env))))
                   `(lambda (function type ,@(lambda-vars))
                      (declare (ignore type))
                      (multiple-value-bind (low high)
                          (%alien-funcall function
                                          ',(make-alien-fun-type
                                             :arg-types (new-arg-types)
                                             :result-type new-result-type)
                                          ,@(new-args))
                        (logior low (ash high 64))))))
                (t
                 `(lambda (function type ,@(lambda-vars))
                    (declare (ignore type))
                    (%alien-funcall function
                                    ',(make-alien-fun-type
                                       :arg-types (new-arg-types)
                                       :result-type result-type)
                                    ,@(new-args))))))
        (sb-c::give-up-ir1-transform))))

;;; The ABI is vague about how signed sub-word integer return values
;;; are handled, but since gcc versions >=4.3 no longer do sign
;;; extension in the callee, we need to do it in the caller.  FIXME:
;;; If the value to be extended is known to already be of the target
;;; type at compile time, we can (and should) elide the extension.
(defknown sign-extend ((signed-byte 64) t) fixnum
    (foldable flushable movable))

(defoptimizer (sign-extend derive-type) ((x size))
  (when (sb-c:constant-lvar-p size)
    (specifier-type `(signed-byte ,(sb-c:lvar-value size)))))

(define-vop (sign-extend)
  (:translate sign-extend)
  (:args (val :scs (signed-reg)))
  (:arg-types signed-num (:constant fixnum))
  (:info size)
  (:results (res :scs (signed-reg)))
  (:result-types fixnum)
  (:generator 1
    (inst movsx `(,(ecase size (8 :byte) (16 :word) (32 :dword)) :qword) res val)))

#-sb-xc-host
(defun sign-extend (x size)
  (declare (type (signed-byte 64) x))
  (ecase size
    (8 (sign-extend x size))
    (16 (sign-extend x size))
    (32 (sign-extend x size))))

(define-vop (foreign-symbol-sap)
  (:translate foreign-symbol-sap)
  (:args)
  (:arg-types (:constant simple-string))
  (:info foreign-symbol)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:vop-var vop)
  (:generator 2
    #-immobile-space (inst lea res (ea (make-fixup foreign-symbol :foreign) null-tn))
    #+immobile-space
    (cond ((code-immobile-p vop)
           (inst lea res (rip-relative-ea (make-fixup foreign-symbol :foreign))))
          (t
           (inst mov res (make-fixup foreign-symbol :foreign))
           (inst add res (static-constant-ea alien-linkage-table))))))

(define-vop (foreign-symbol-dataref-sap)
  (:translate foreign-symbol-dataref-sap)
  (:args)
  (:arg-types (:constant simple-string))
  (:info foreign-symbol)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:vop-var vop)
  (:generator 2
    #-immobile-space (inst mov res (ea (make-fixup foreign-symbol :foreign-dataref) null-tn))
    #+immobile-space
    (cond ((code-immobile-p vop)
           (inst mov res (rip-relative-ea (make-fixup foreign-symbol :foreign-dataref))))
          (t
           (inst mov res (static-constant-ea alien-linkage-table))
           (inst mov res (ea (make-fixup foreign-symbol :foreign-dataref) res))))))

#+(or sb-safepoint nonstop-foreign-call)
(defconstant thread-saved-csp-offset -1)

(eval-when (#-sb-xc :compile-toplevel :load-toplevel :execute)
  (defun destroyed-c-registers ()
    ;; Safepoints do not save interrupt contexts to be scanned during
    ;; GCing, it only looks at the stack, so if a register isn't
    ;; spilled it won't be visible to the GC.
    #+(or sb-safepoint nonstop-foreign-call)
    '((:save-p t))
    #-(or sb-safepoint nonstop-foreign-call)
    (let ((gprs (list '#:rcx '#:rdx #-win32 '#:rsi #-win32 '#:rdi
                      '#:r8 '#:r9 '#:r10 '#:r11))
          (vars))
      (append
       ;; Caller-saved GPRs.
       (loop for gpr in gprs
             for offset = (symbol-value
                           (intern (concatenate 'string
                                                (symbol-name gpr)
                                                "-OFFSET")
                                   "SB-VM"))
             collect `(:temporary
                       (:sc any-reg :offset ,offset :from :eval :to :result)
                       ,(car (push gpr vars))))

       ;; Low 16 vector registers, XMM0-15.
       ;; These also cover the low halves of YMM0-15 and ZMM0-15.
       (loop for float below 16
             for varname = (format nil "FLOAT~D" float)
             collect `(:temporary
                       (:sc single-reg :offset ,float :from :eval :to :result)
                       ,(car (push (make-symbol varname) vars))))
       #+sb-simd-pack-512
       '((:save-p :avx512))
       `((:ignore ,@vars))))))

(define-vop (call-out)
  (:args (function :scs (sap-reg)
                   :target rbx)
         (args :more t))
  (:results (results :more t))
  ;; RBX is used to first load the address, allowing the debugger to
  ;; determine which alien was accessed in case it's undefined.
  (:temporary (:sc sap-reg :offset rbx-offset :from (:argument 0)) rbx)
  (:temporary (:sc unsigned-reg :offset rax-offset :to :result) rax)
  #+sb-safepoint
  (:temporary (:sc unsigned-stack :from :eval :to :result) pc-save)
  #+win32
  (:temporary (:sc unsigned-reg :offset r15-offset :from :eval :to :result) r15)
  (:ignore results)
  (:vop-var vop)
  (:generator 0
    (move rbx function)
    (emit-c-call vop rax rbx args
                 sb-alien::*alien-fun-type-varargs-default*
                 #+sb-safepoint pc-save
                 #+win32 rbx))
  #+win32 (:ignore r15)
  . #.(destroyed-c-registers))

;;; Calls to C can generally be made without loading a register
;;; with the function. We receive the function name as an info argument.
(define-vop (call-out-named)
  (:args (args :more t))
  (:results (results :more t))
  (:info c-symbol varargsp)
  (:temporary (:sc unsigned-reg :offset rax-offset :to :result) rax)
  #+sb-safepoint
  (:temporary (:sc unsigned-stack :from :eval :to :result) pc-save)
  #+win32
  (:temporary (:sc unsigned-reg :offset r15-offset :from :eval :to :result) r15)
  #+win32
  (:ignore r15)
  (:temporary (:sc unsigned-reg :offset rbx-offset :from :eval :to :result) rbx)
  (:ignore results)
  (:vop-var vop)
  (:generator 0
    (progn rbx)
    (emit-c-call vop rax c-symbol args varargsp
                 #+sb-safepoint pc-save
                 #+win32 rbx))
  . #.(destroyed-c-registers))

;;; Remember when changing this to check that these work:
;;; - disassembly, undefined alien, and conversion to ELF core
(defun emit-c-call (vop rax fun args varargsp #+sb-safepoint pc-save #+win32 rbx
                    &aux (pseudo-atomic (call-out-pseudo-atomic-p vop)))
  (declare (ignorable varargsp))
  ;; Current PC - don't rely on function to keep it in a form that
  ;; GC understands
  #+sb-safepoint
  (let ((label (gen-label)))
    (inst lea rax (rip-relative-ea label))
    (emit-label label)
    (move pc-save rax))
  (when (sb-c:msan-unpoison sb-c:*compilation*)
    (inst mov rax (thread-slot-ea thread-msan-param-tls-slot))
    ;; Unpoison parameters
    (do ((n 0 (+ n n-word-bytes))
         (arg args (tn-ref-across arg)))
        ((null arg))
      ;; KLUDGE: assume all parameters are 8 bytes or less
      (inst mov :qword (ea n rax) 0)))
  #-win32
  ;; ABI: AL contains amount of arguments passed in XMM registers
  ;; for vararg calls.
  (when varargsp
    (move-immediate rax
                    (loop for tn-ref = args then (tn-ref-across tn-ref)
                          while tn-ref
                          count (eq (sb-name (sc-sb (tn-sc (tn-ref-tn tn-ref))))
                                    'float-registers))))

  ;; Store SP in thread struct, unless the enclosing block says not to

  #+(or sb-safepoint nonstop-foreign-call)
  (unless pseudo-atomic
    (when (and #+sb-safepoint
               (policy (sb-c::vop-node vop) (/= sb-c:insert-safepoints 0)))
      (inst mov (thread-slot-ea thread-saved-csp-offset) rsp-tn)))

  #+win32 (inst sub rsp-tn #x20)       ;MS_ABI: shadow zone

  ;; Immobile code uses "CALL rel32" to reach the linkage table entry,
  ;; but movable code computes the linkage entry address into RBX first.
  ;; N.B.: if you change how the call is emitted, you will also have to adjust
  ;; the UNDEFINED-ALIEN-TRAMP lisp asm routine to recognize the various shapes
  ;; this instruction sequence can take.
  #-win32
  (pseudo-atomic (:elide-if (not pseudo-atomic))
    (inst call
          #-immobile-space ; always call via RBX
          (cond ((stringp fun) (inst lea rbx-tn (ea (make-fixup fun :foreign) null-tn)) rbx-tn)
                (t fun))
          #+immobile-space ; sometimes call via RBX
          (if (stringp fun)
              (cond ((code-immobile-p vop) (make-fixup fun :foreign))
                    (t
                     (inst mov rbx-tn (make-fixup fun :foreign))
                     (inst add rbx-tn (static-constant-ea alien-linkage-table))
                     rbx-tn))
              ;; Emit a 3-byte NOP so the undefined-alien routine reads a well-defined byte
              ;; on error. In practice, decoding never seemed to go wrong, but looked fishy
              ;; due to the possibility of any random bytes preceding the call.
              (dolist (b '(#x0f #x1f #x00) fun) (inst byte b)))))

  ;; On win64, calls go through a thunk defined in set_up_win64_seh_data().
  #+win32
  (progn
    (cond ((tn-p fun) (move rbx fun)) ; wasn't this already done by the VOP ?
          ;; Compute address of entrypoint in the alien linkage table into RBX
          ((code-immobile-p vop)
           (inst lea rbx (rip-relative-ea (make-fixup fun :foreign))))
          (t
           #-immobile-space (inst lea rbx (ea (make-fixup fun :foreign) null-tn))
           #+immobile-space
           (progn (inst mov rbx (make-fixup fun :foreign))
                  (inst add rbx (static-constant-ea alien-linkage-table)))))
    (invoke-asm-routine 'call 'seh-trampoline vop))

  ;; For the undefined alien error
  (note-this-location vop :internal-error)
  #+win32 (inst add rsp-tn #x20)       ;MS_ABI: remove shadow space

  ;; Zero the saved CSP, unless this code shouldn't ever stop for GC
  (unless pseudo-atomic
    #+sb-safepoint
    (when (policy (sb-c::vop-node vop) (/= sb-c:insert-safepoints 0))
      (inst xor (thread-slot-ea thread-saved-csp-offset) rsp-tn))
    #+nonstop-foreign-call
    (inst mov :qword (thread-slot-ea thread-saved-csp-offset) 0)))

(define-vop (alloc-number-stack-space)
  (:info amount)
  (:results (result :scs (sap-reg any-reg)))
  (:result-types system-area-pointer)
  (:generator 0
    (aver (location= result rsp-tn))
    (unless (zerop amount)
      (let ((delta (align-up amount 8)))
        (inst sub rsp-tn delta)))
    ;; C stack must be 16 byte aligned
    (inst and rsp-tn -16)
    (move result rsp-tn)))

(macrolet ((alien-stack-ptr ()
             #+sb-thread `(thread-slot-ea ,(symbol-thread-slot '*alien-stack-pointer*))
             #-sb-thread '(static-symbol-value-ea '*alien-stack-pointer*)))
  (define-vop (alloc-alien-stack-space)
    (:info amount)
    (:results (result :scs (sap-reg any-reg)))
    (:result-types system-area-pointer)
    (:generator 0
      (aver (not (location= result rsp-tn)))
      (inst mov result (alien-stack-ptr))
      (unless (zerop amount)
        (inst sub result (align-up amount 8))
        (inst mov (alien-stack-ptr) result)))))

;;; Callbacks

;;; The frame has the 6 integer argument registers, RAX and XMM0-7. The
;;; saved RBP and the return address are above it.
#-win32
(progn
(defconstant callback-frame-size 128)
(defconstant callback-stack-args-offset (+ callback-frame-size 16)))

;;; The frame starts with the return address. The caller's shadow zone
;;; above it is for the argument registers. CALLBACK_WRAPPER_TRAMPOLINE
;;; expects the saved RBP just below the frame.
#+win32
(defconstant callback-stack-args-offset 40)

;;; The offset in the frame of the register or caller's stack slot that
;;; TN is wired to.
(defun callback-frame-offset (tn)
  (let ((offset (tn-offset tn)))
    (ecase (sb-name (sc-sb (tn-sc tn)))
      (registers
       (let ((arg (position offset *c-call-register-arg-offsets*)))
         #-win32 (if arg (* arg n-word-bytes) 48)
         #+win32 (if arg (* (1+ arg) n-word-bytes) 8)))
      (float-registers
       (+ #-win32 64 #+win32 8 (* offset 8)))
      (stack (+ callback-stack-args-offset (* offset n-word-bytes))))))

(defun struct-return-pointer-tn ()
  (make-random-tn (sc-or-lose 'sap-reg) (first *c-call-register-arg-offsets*)))

#-sb-xc-host
(defun assemble-callback-wrapper (segment index saved-tns result-tns)
  (flet ((slot (tn)
           #-win32 (ea (callback-frame-offset tn) rsp-tn)
           #+win32 (ea (+ 8 (callback-frame-offset tn)) rbp-tn)))
    (assemble (segment 'nil)
      ;; Reserve 8 bytes before the entrypoint for a KCFI type ID,
      ;; optionally filled in before passing to foreign code.
      (emit-long-nop segment 8)
      (inst push rbp-tn)
      (inst mov rbp-tn rsp-tn)
      (inst sub rsp-tn #-win32 callback-frame-size #+win32 32)
      (dolist (tn saved-tns)
        (sc-case tn
          (single-reg (inst movss (slot tn) tn))
          (double-reg (inst movsd (slot tn) tn))
          (t (inst mov (slot tn) tn))))
      #-win32
      (progn
        (inst mov rdi-tn (fixnumize index))
        (inst mov rsi-tn rsp-tn))
      #+win32
      (progn
        (inst mov rcx-tn (fixnumize index))
        (inst lea rdx-tn (ea 8 rbp-tn)))
      ;; Technically this fixup should have an optional arg of
      ;;  (- (ASH SYMBOL-VALUE-SLOT WORD-SHIFT) OTHER-POINTER-LOWTAG)
      ;; but as the fixup is hand-crafted anyway, it doesn't matter.
      (inst call (rip-relative-ea (make-fixup 'callback-wrapper-trampoline :immobile-symbol)))
      (dolist (tn result-tns)
        (sc-case tn
          (single-reg (inst movss tn (slot tn)))
          (double-reg (inst movsd tn (slot tn)))
          (t (inst mov tn (slot tn)))))
      (inst leave)
      (inst ret))))

#-sb-xc-host
(defun fixup-callback-wrapper (segment vector)
  ;; This is an ad-hoc substitute for the general fixup logic, due to
  ;; absence of a code component. Even the machine-dependent part is not
  ;; useful since it wants to call CODE-INSTRUCTIONS.
  (let ((note (car (sb-assem::segment-fixup-notes segment))))
    (aver (eq (fixup-note-kind note) :rel32))
    ;; +4 is because RIP-relative EA is relative to following instruction
    (let* ((pc (sap+ (vector-sap vector) (+ (fixup-note-position note) 4)))
           (fixup (fixup-note-fixup note))
           (ea (+ nil-value (ea-disp (static-symbol-value-ea (fixup-name fixup))))))
      (setf (signed-sap-ref-32 (vector-sap vector) (fixup-note-position note))
            (sap- (int-sap ea) pc)))))
