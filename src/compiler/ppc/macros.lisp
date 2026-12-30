;;;; a bunch of handy macros for the PPC

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")

;;; Instruction-like macros.

(defmacro move (dst src)
  "Move SRC into DST unless they are location=."
  (once-only ((n-dst dst)
              (n-src src))
    `(unless (location= ,n-dst ,n-src)
       (inst mr ,n-dst ,n-src))))

(macrolet
    ((def (op inst inst-indexed)
       (declare (ignorable inst-indexed))
       `(defun ,op (object base &optional (offset 0) (lowtag 0))
          (let ((displacement (- (ash offset word-shift) lowtag)))
            (cond #+64-bit
                  ((logtest displacement #b11) ; not directly encodable in ld/std
                   (inst li temp-reg-tn displacement)
                   (inst ,inst-indexed object base temp-reg-tn))
                  (t
                   (inst ,inst object base displacement)))))))
  (def loadw ln lnx)
  (def storew stn stnx))

;;; Return a TN holding the byte offset of the word that the fixnum INDEX
;;; counts. That is INDEX itself if a fixnum has WORD-SHIFT tag bits.
(defun word-offset (index &optional (temp #+64-bit temp-reg-tn))
  (cond ((= n-fixnum-tag-bits word-shift) index)
        (t (inst slni temp index (- word-shift n-fixnum-tag-bits))
           temp)))

;;; Turn the byte offset of a word in REG into a fixnum.
(defun word-offset-to-fixnum (reg)
  (unless (= n-fixnum-tag-bits word-shift)
    (inst srani reg reg (- word-shift n-fixnum-tag-bits))))

;;; Clear the summary overflow bit, which stays set otherwise
(defmacro clear-xer ()
  #-64-bit '(inst mtxer zero-tn)
  #+64-bit '(progn (inst li temp-reg-tn 0)
                   (inst mtxer temp-reg-tn)))

(defmacro load-asm-rtn-addr (reg name)
  ;; asm code resides in static space and we can reference it relative to NIL.
  ;; The :L fixup subtracts the address of NIL for you.
  `(inst addi ,reg null-tn (make-fixup ,name :assembly-routine)))

(defmacro load-symbol (reg symbol)
  `(inst addi ,reg null-tn (static-symbol-offset ,symbol)))

#+sb-thread
(progn
;;; Displacement of the TLS index from a tagged pointer to a symbol
(defconstant tls-index-displacement
  (- #-64-bit (ash symbol-tls-index-slot word-shift)
     #+64-bit (+ #+little-endian 4)
     other-pointer-lowtag))
(defun load-tls-index (reg symbol)
  (inst lwz reg symbol tls-index-displacement))
(defun store-tls-index (reg symbol)
  (inst stw reg symbol tls-index-displacement)))

(defmacro load-symbol-value (reg symbol)
  `(loadw ,reg null-tn symbol-value-slot
          (- other-pointer-lowtag (static-symbol-offset ',symbol))))
(defmacro store-symbol-value (reg symbol)
  `(storew ,reg null-tn symbol-value-slot
           (- other-pointer-lowtag (static-symbol-offset ',symbol))))

;; FIXME: These are only good for static-symbols, so why not
;; statically-allocate the static-symbol TLS slot indices at
;; cross-compile time so we can just use a fixed offset within the
;; TLS block instead of mucking about with the extra memory access
;; (and temp register, for stores)?
#+sb-thread
(progn
(defmacro load-tl-symbol-value (reg symbol)
  `(progn
     (inst lwz ,reg null-tn (+ (static-symbol-offset ',symbol)
                               tls-index-displacement))
     (inst lnx ,reg thread-base-tn ,reg)))
(defmacro store-tl-symbol-value (reg symbol temp)
  `(progn
     (inst lwz ,temp null-tn (+ (static-symbol-offset ',symbol)
                                tls-index-displacement))
     (inst stnx ,reg thread-base-tn ,temp))))
#-sb-thread
(progn
(defmacro load-tl-symbol-value (reg symbol)
  `(load-symbol-value ,reg ,symbol))
(defmacro store-tl-symbol-value (reg symbol temp)
  (declare (ignore temp))
  `(store-symbol-value ,reg ,symbol)))

(defmacro load-type (target source &optional (offset 0))
  "Load the type bits of a pointer into target independent of
  byte-ordering issues."
  (once-only ((n-target target)
              (n-source source)
              (n-offset offset))
    (ecase *backend-byte-order*
      (:little-endian
       `(inst lbz ,n-target ,n-source ,n-offset))
      (:big-endian
       `(inst lbz ,n-target ,n-source (+ ,n-offset (1- n-word-bytes)))))))

;;; Macros to handle the fact that we cannot use the machine native call and
;;; return instructions.
#-64-bit
(defmacro lisp-jump (function lip)
  "Jump to the lisp function FUNCTION.  LIP is LIP-TN"
  `(progn
    (inst addi ,lip ,function (- (* n-word-bytes simple-fun-insts-offset) fun-pointer-lowtag))
    (inst mtctr ,lip)
    (inst bctr)))

;;; Return a single value, or, if MULTIPLE is true, any other number of them.
;;; For a single value, 32-bit returns to RETURN-PC + 8 instead of RETURN-PC,
;;; and 64-bit sets the EQ flag.
(defmacro lisp-return (return-pc &key multiple (mtlr t) (mflr t))
  "Return to RETURN-PC."
  #-64-bit
  `(progn
     ,@(when (and mflr (not mtlr)) `((inst mflr ,return-pc)))
     (inst addi lip-tn ,return-pc ,(if multiple 0 8))
     (inst mtlr lip-tn)
     (inst blr))
  #+64-bit
  `(progn
     ;; The caller needs to get the address from LRA to compute its CODE
     (assert (location= ,return-pc lra-tn))
     ,(if mtlr
          `(inst mtlr ,return-pc)
          (and mflr
               `(inst mflr ,lra-tn)))
     ;; Set a flag for single/multiple return values
     (inst cmpd null-tn ,(if multiple
                             'csp-tn
                             'null-tn))
     (inst blr)))

;;;; Stack TN's

;;; Move a stack TN to a register and vice-versa.
(defmacro load-stack-tn (reg stack)
  `(let ((reg ,reg)
         (stack ,stack))
     (let ((offset (tn-offset stack)))
       (sc-case stack
         ((control-stack)
          (loadw reg cfp-tn offset))))))
(defmacro store-stack-tn (stack reg)
  `(let ((stack ,stack)
         (reg ,reg))
     (let ((offset (tn-offset stack)))
       (sc-case stack
         ((control-stack)
          (storew reg cfp-tn offset))))))

(defmacro maybe-load-stack-tn (reg reg-or-stack)
  "Move the TN Reg-Or-Stack into Reg if it isn't already there."
  (once-only ((n-reg reg)
              (n-stack reg-or-stack))
    `(sc-case ,n-reg
       ((any-reg descriptor-reg)
        (sc-case ,n-stack
          ((any-reg descriptor-reg)
           (move ,n-reg ,n-stack))
          ((control-stack)
           (loadw ,n-reg cfp-tn (tn-offset ,n-stack))))))))


(defmacro with-fixed-allocation ((result-tn flag-tn temp-tn type-code size
                                            &key (lowtag other-pointer-lowtag)
                                                 stack-allocate-p)
                                 &body body)
  "Do stuff to allocate an other-pointer object of fixed Size with a single
  word header having the specified Type-Code.  The result is placed in
  Result-TN, and Temp-TN is a non-descriptor temp (which may be randomly used
  by the body.)  The body is placed inside the PSEUDO-ATOMIC, and presumably
  initializes the object."
  (once-only ((result-tn result-tn) (temp-tn temp-tn) (flag-tn flag-tn)
              (type-code type-code) (size size) (lowtag lowtag))
    `(pseudo-atomic (,flag-tn :sync ,type-code)
       (if ,stack-allocate-p
           (progn
             (align-csp ,temp-tn)
             (inst ori ,result-tn csp-tn ,lowtag)
             (inst addi csp-tn csp-tn (pad-data-block ,size)))
         (allocation nil
                     (* (pad-data-block ,size)
                        #+bignum-assertions (if (eql ,type-code bignum-widetag) 2 1))
                     ,lowtag ,result-tn
                     :temp-tn ,temp-tn
                     :flag-tn ,flag-tn))
       (inst lr ,temp-tn (compute-object-header ,size ,type-code))
       (storew ,temp-tn ,result-tn 0 ,lowtag)
       ,@body)))


;;;; Error Code
(defun emit-error-break (vop kind code values)
  (assemble ()
    (when vop
      (note-this-location vop :internal-error))
    (emit-internal-error kind code values
                         :trap-emitter (lambda (tramp-number)
                                         (inst unimp tramp-number)))
    (emit-alignment 2)))

(defun generate-error-code (vop error-code &rest values)
  "Generate-Error-Code Error-code Value*
  Emit code for an error with the specified Error-Code and context Values."
  (assemble (:elsewhere)
    (let ((start-lab (gen-label)))
      (emit-label start-lab)
      (emit-error-break vop error-trap (error-number-or-lose error-code) values)
      start-lab)))

;;;; PSEUDO-ATOMIC

;;; handy macro for making sequences look atomic with respect to GC
(defmacro pseudo-atomic ((flag-tn &key elide-if (sync #+sb-thread t)) &body forms)
  `(progn
     (unless ,elide-if
       (inst stb null-tn thread-base-tn (* n-word-bytes thread-pseudo-atomic-bits-slot)))
     ,@forms
     (unless ,elide-if
       (when ,sync
         ;; sync is generally needed so that stores aren't delayed past the end of P-A,
         ;; which is important for GC-correctness.
         ;; Given that, I'm unsure why it's ever not needed.
         (inst sync))
       (without-scheduling ()
         ;; Clear PA. The low byte of THREAD-BASE-TN contains 0 as the value to store
         (inst stb thread-base-tn thread-base-tn (* n-word-bytes thread-pseudo-atomic-bits-slot))
         ;; Now test to see if the pseudo-atomic interrupted bit is set.
         (inst lhz ,flag-tn thread-base-tn (+ 2 (* n-word-bytes thread-pseudo-atomic-bits-slot)))
         #+sigill-traps
         (let ((continue (gen-label)))
           (inst beq continue)
           (inst mfmq (make-random-tn (sc-or-lose 'unsigned-reg) 1))
           (emit-label continue))
         #-sigill-traps
         (inst twi :ne ,flag-tn 0)))))
