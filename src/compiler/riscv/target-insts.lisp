;;;; This file is for stuff which was in CMUCL's insts.lisp
;;;; file, but which in the SBCL build process can't be compiled
;;;; into code for the cross-compilation host.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-RISCV-ASM")

(defun current-instruction (dstate &optional (offset 0))
  (sap-ref-int (dstate-segment-sap dstate)
               (+ (dstate-cur-offs dstate) offset)
               n-word-bytes
               (dstate-byte-order dstate)))

(defun instruction-opcode (instruction)
  (ldb (byte 7 0) instruction))

(defvar *disassem-use-lisp-reg-names* t
  "If non-NIL, print registers using the Lisp register names.
Otherwise, use the RISC-V register names")

;; FIXME: Can this be a property of DSTATE instead?
(defvar *note-u-inst* (make-array 32 :initial-element nil)
  "A map for the disassembler indicating the target register and value
used in a u-type instruction.  This is used to make annotations about
function addresses and register values.")

(defconstant-eqx lisp-reg-symbols
  (map 'vector
       (lambda (name)
         (and name (make-symbol (concatenate 'base-string "$" name))))
       sb-vm::*register-names*)
  #'equalp)

(defconstant-eqx riscv-reg-symbols
  (coerce (loop for n from 0 to 31 collect (make-symbol (format nil "x~d" n)))
          'vector)
  #'equalp)

(defun print-reg (value stream dstate)
  (declare (stream stream) (fixnum value))
  (let ((regname (aref (if *disassem-use-lisp-reg-names*
                           lisp-reg-symbols
                           riscv-reg-symbols)
                       value))
        (instruction (current-instruction dstate)))
    (case (instruction-opcode instruction)
      ;; LUI
      ((#b0110111)
       (note-absolute-u-inst value (ldb (byte 20 12) instruction)))
      ;; AUIPC
      ((#b0010111)
       (note-pc-relative-u-inst value (ldb (byte 20 12) instruction) dstate))
      (t
       ;; Delete any u-inst entry with the same target register.
       #+ (or)
       (setf (aref *note-u-inst* value) nil)))
    (princ regname stream)
    (maybe-note-associated-storage-ref
     value 'registers regname dstate)))

(defun note-absolute-u-inst (rd u-imm)
  (setf (aref *note-u-inst* rd) (coerce-signed u-imm 12)))

(defun note-pc-relative-u-inst (rd u-imm dstate)
  (setf (aref *note-u-inst* rd) (+ (dstate-cur-addr dstate)
                                   (coerce-signed u-imm 12))))

(defconstant-eqx float-reg-symbols
  (coerce (loop for n from 0 to 31 collect (make-symbol (format nil "ft~d" n)))
          'vector)
  #'equalp)

(defun print-fp-reg (value stream dstate)
  (declare (stream stream) (fixnum value))
  (let ((regname (aref float-reg-symbols value)))
    (princ regname stream)
    (maybe-note-associated-storage-ref
     value 'float-registers regname dstate)))

(defun reconstruct-s-immediate (value)
  (coerce-signed (dpb (first value) (byte 7 5) (second value)) 12))

(defun print-s-imm (value stream dstate)
  (declare (stream stream) (ignore dstate))
  (princ (reconstruct-s-immediate value) stream))

(defun use-b-label (value dstate)
  (declare (type disassem-state dstate))
  (let* ((value (coerce-signed
                 (logior (ash (first value) 12)
                         (ash (second value) 11)
                         (ash (third value) 5)
                         (ash (fourth value) 1))
                 12))
         (address (+ value (dstate-cur-addr dstate))))
    ;; LRA pointer
    (if (= (logand address lowtag-mask) other-pointer-lowtag)
        (- address (- other-pointer-lowtag n-word-bytes))
        address)))

(defun use-j-label (value dstate)
  (declare (type disassem-state dstate))
  (let* ((value (coerce-signed
                 (logior (ash (first value) 20)
                         (ash (second value) 12)
                         (ash (third value) 11)
                         (ash (fourth value) 1))
                 20))
         (address (+ value (dstate-cur-addr dstate))))
    ;; LRA pointer
    (if (= (logand address lowtag-mask) other-pointer-lowtag)
        (- address (- other-pointer-lowtag n-word-bytes))
        address)))

(defun print-float-fmt (value stream dstate)
  (declare (ignore dstate)
           (stream stream)
           (type (unsigned-byte 3) value))
  (princ (case value
           (#b00 's)
           (#b01 'd)
           (#b10 'q)
           (t '?))
         stream))

(defun print-float-rm (value stream dstate)
  (declare (ignore dstate)
           (stream stream)
           (type (unsigned-byte 3) value))
  (princ (aref #(rne rtz rdn rup rmm unused1 unused2 dynamic)
               value)
         stream))

(defun print-a-ordering (value stream dstate)
  (declare (ignore dstate)
           (stream stream)
           (type (unsigned-byte 2) value))
  (when (logbitp 0 value)
    (princ 'aq stream)
    (princ #\Space stream))
  (when (logbitp 1 value)
    (princ 'rl stream)))

(defun print-fence-ordering (value stream dstate)
  (declare (ignore dstate)
           (stream stream)
           (type (unsigned-byte 4) value))
  (dotimes (index 4)
    (when (logbitp (- 3 index) value)
      (princ (aref #(i o r w) index) stream))))

(defun maybe-augment (rd i-imm)
  (+ (ash (or (aref *note-u-inst* rd) 0) 12)
     (coerce-signed i-imm 12)))

(defun annotate-load-store (register offset dstate)
  (case register
    (#.sb-vm::code-offset
     (note-code-constant offset dstate))
    (#.sb-vm::null-offset
     (let ((offset (+ sb-vm:nil-value offset)))
       (maybe-note-assembler-routine offset nil dstate)
       (maybe-note-static-symbol (logior offset other-pointer-lowtag)
                                 dstate)))
    #+sb-thread
    (#.sb-vm::thread-offset
     (let* ((thread-slots
              (load-time-value
               (primitive-object-slots (sb-vm::primitive-object 'sb-vm::thread))
               t))
            (slot (find (ash offset (- word-shift)) thread-slots
                        :key #'slot-offset)))
       (when slot
         (note (lambda (stream)
                 (format stream "thread.~(~A~)" (slot-name slot)))
               dstate))))
    (t
     (let ((offset (maybe-augment register offset)))
       (maybe-note-assembler-routine offset nil dstate)
       (maybe-note-static-symbol (logior offset other-pointer-lowtag)
                                 dstate)))))

(defun print-load-annotation (value stream dstate)
  (declare (ignore stream))
  (annotate-load-store (first value)
                       (coerce-signed (second value) 12)
                       dstate))

(defun print-store-annotation (value stream dstate)
  (declare (ignore stream))
  (annotate-load-store (first value)
                       (reconstruct-s-immediate (rest value))
                       dstate))

(defun print-jalr-annotation (value stream dstate)
  (declare (ignore stream))
  (destructuring-bind (rs i-imm) value
    (maybe-note-assembler-routine (maybe-augment rs i-imm) t dstate)))

;;;; printers for RISC-V C extension

(defun print-rvc-reg (value stream dstate)
  (declare (stream stream) (fixnum value))
  (print-reg (+ value 8) stream dstate))

(macrolet ((define-rvc-imm-printer (name fields immediate)
             `(defun ,name (value stream dstate)
                (declare (stream stream) (ignorable dstate))
                (destructuring-bind ,fields value
                  (princ ,immediate stream)))))
  (define-rvc-imm-printer print-ci-imm (b5 b4-0)
    (coerce-signed (logior (ash b5 5) b4-0) 6))
  (define-rvc-imm-printer print-ci-load-32-imm (b5 b4-2/7-6)
    (logior (ash (ldb (byte 2 0) b4-2/7-6) 6) (ash b5 5)
            (ash (ldb (byte 3 2) b4-2/7-6) 2)))
  (define-rvc-imm-printer print-ci-load-64-imm (b5 b4-3/8-6)
    (logior (ash (ldb (byte 3 0) b4-3/8-6) 6) (ash b5 5)
            (ash (ldb (byte 2 3) b4-3/8-6) 3)))
  (define-rvc-imm-printer print-css-32-imm (b7-6 b5-2)
    (logior (ash b7-6 6) (ash b5-2 2)))
  (define-rvc-imm-printer print-css-64-imm (b8-6 b5-3)
    (logior (ash b8-6 6) (ash b5-3 3)))
  (define-rvc-imm-printer print-ciw-imm (b9-6 b5-4 b3 b2)
    (logior (ash b9-6 6) (ash b5-4 4) (ash b3 3) (ash b2 2)))
  (define-rvc-imm-printer print-cl/cs-32-imm (b2 b5-3 b6)
    (logior (ash b6 6) (ash b5-3 3) (ash b2 2)))
  (define-rvc-imm-printer print-cl/cs-64-imm (b7-6 b5-3)
    (logior (ash b7-6 6) (ash b5-3 3)))
  (define-rvc-imm-printer print-cb-arith-imm (b5 b4-0)
    (let ((imm (logior (ash b5 5) b4-0)))
      ;; Shift amounts are unsigned, the operand of C.ANDI isn't.
      (if (= (ldb (byte 2 10) (sap-ref-16 (dstate-segment-sap dstate)
                                          (dstate-cur-offs dstate)))
             #b10)
          (coerce-signed imm 6)
          imm))))

(defun use-cb-label (value dstate)
  (declare (type disassem-state dstate))
  (destructuring-bind (b8 b7-6 b5 b4-3 b2-1) value
    (+ (dstate-cur-addr dstate)
       (coerce-signed (logior (ash b8 8) (ash b7-6 6) (ash b5 5)
                              (ash b4-3 3) (ash b2-1 1))
                      9))))

(defun use-cj-label (value dstate)
  (declare (type disassem-state dstate))
  (destructuring-bind (b11 b10 b9-8 b7 b6 b5 b4 b3-1) value
    (+ (dstate-cur-addr dstate)
       (coerce-signed (logior (ash b11 11) (ash b10 10) (ash b9-8 8)
                              (ash b7 7) (ash b6 6) (ash b5 5)
                              (ash b4 4) (ash b3-1 1))
                      12))))

;;;; interrupt instructions

(defun break-control (chunk inst stream dstate)
  (declare (ignore inst))
  (flet ((nt (x) (if stream (note x dstate))))
    (let ((trap (trap-code chunk dstate)))
     (case trap
       (#.breakpoint-trap
        (nt "breakpoint trap"))
       (#.pending-interrupt-trap
        (nt "pending interrupt trap"))
       (#.halt-trap
        (nt "halt trap"))
       (#.fun-end-breakpoint-trap
        (nt "function end breakpoint trap"))
       (#.invalid-arg-count-trap
        (nt "Invalid argument count trap"))
       (t
        (when (or (and (= trap error-trap) (progn (nt "cerror trap") t))
                  (>= trap error-trap))
          (handle-break-args #'snarf-error-junk trap stream dstate)))))))
