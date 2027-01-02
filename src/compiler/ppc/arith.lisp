;;;; the VM definition arithmetic VOPs for the PPC

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")

;;;; Unary operations.

(define-vop (fixnum-unop)
  (:args (x :scs (any-reg)))
  (:results (res :scs (any-reg)))
  (:note "inline fixnum arithmetic")
  (:arg-types tagged-num)
  (:result-types tagged-num))

(define-vop (signed-unop)
  (:args (x :scs (signed-reg)))
  (:results (res :scs (signed-reg)))
  (:note "inline (signed-byte 32) arithmetic")
  (:arg-types signed-num)
  (:result-types signed-num))

(define-vop (negate/fixnum fixnum-unop)
  (:translate %negate)
  (:generator 1
    (inst neg res x)))

(define-vop (negate/signed signed-unop)
  (:translate %negate)
  (:generator 2
    (inst neg res x)))

(define-vop (lognot/fixnum fixnum-unop)
  (:translate lognot)
  (:generator 1
    (inst subfic res x (fixnumize -1))))

(define-vop (lognot/signed signed-unop)
  (:translate lognot)
  (:generator 2
    (inst not res x)))

;;;; Binary fixnum operations.

;;; Assume that any constant operand is the second arg...

(define-vop (fixnum-binop)
  (:args (x :target r :scs (any-reg #-64-bit zero))
         (y :target r :scs (any-reg #-64-bit zero)))
  (:arg-types tagged-num tagged-num)
  (:results (r :scs (any-reg)))
  (:result-types tagged-num)
  (:note "inline fixnum arithmetic"))

(define-vop (unsigned-binop)
  (:args (x :target r :scs (unsigned-reg #-64-bit zero))
         (y :target r :scs (unsigned-reg #-64-bit zero)))
  (:arg-types unsigned-num unsigned-num)
  (:results (r :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:note "inline word arithmetic"))

(define-vop (signed-binop)
  (:args (x :target r :scs (signed-reg #-64-bit zero))
         (y :target r :scs (signed-reg #-64-bit zero)))
  (:arg-types signed-num signed-num)
  (:results (r :scs (signed-reg)))
  (:result-types signed-num)
  (:note "inline signed-word arithmetic"))

(define-vop (fixnum-binop-c)
  (:args (x :target r :scs (any-reg #-64-bit zero)))
  (:info y)
  (:arg-types tagged-num (:constant fixnum))
  (:results (r :scs (any-reg)))
  (:result-types tagged-num)
  (:note "inline fixnum arithmetic"))

(define-vop (fixnum-logop-c)
  (:args (x :target r :scs (any-reg #-64-bit zero)))
  (:info y)
  (:arg-types tagged-num (:constant fixnum))
  (:results (r :scs (any-reg)))
  (:result-types tagged-num)
  (:note "inline fixnum logical op"))

(define-vop (unsigned-binop-c)
  (:args (x :target r :scs (unsigned-reg #-64-bit zero)))
  (:info y)
  (:arg-types unsigned-num (:constant word))
  (:results (r :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:note "inline word arithmetic"))

(define-vop (unsigned-logop-c)
  (:args (x :target r :scs (unsigned-reg #-64-bit zero)))
  (:info y)
  (:arg-types unsigned-num (:constant word))
  (:results (r :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:note "inline word logical op"))

(define-vop (signed-binop-c)
  (:args (x :target r :scs (signed-reg #-64-bit zero)))
  (:info y)
  (:arg-types signed-num (:constant signed-word))
  (:results (r :scs (signed-reg)))
  (:result-types signed-num)
  (:note "inline signed-word arithmetic"))

(define-vop (signed-logop-c)
  (:args (x :target r :scs (signed-reg #-64-bit zero)))
  (:info y)
  (:arg-types signed-num (:constant signed-word))
  (:results (r :scs (signed-reg)))
  (:result-types signed-num)
  (:note "inline signed-word logical op"))

(defmacro !define-var-binop (translate untagged-penalty op
                             &optional arg-swap restore-fixnum-mask)
  `(progn
     (define-vop (,(symbolicate translate "/FIXNUM=>FIXNUM")
                  fixnum-binop)
       ,@(when restore-fixnum-mask
           `((:temporary (:sc non-descriptor-reg) temp)))
       (:translate ,translate)
       (:generator 2
         ,(if arg-swap
             `(inst ,op ,(if restore-fixnum-mask 'temp 'r) y x)
             `(inst ,op ,(if restore-fixnum-mask 'temp 'r) x y))
         ;; FIXME: remind me what convention we used for 64bitizing
         ;; stuff?  -- CSR, 2003-08-27
         ,@(when restore-fixnum-mask
             `((inst clrrni r temp n-fixnum-tag-bits)))))
     (define-vop (,(symbolicate translate "/SIGNED=>SIGNED")
                  signed-binop)
       (:translate ,translate)
       (:generator ,(1+ untagged-penalty)
         ,(if arg-swap
             `(inst ,op r y x)
             `(inst ,op r x y))))
     (define-vop (,(symbolicate translate "/UNSIGNED=>UNSIGNED")
                  unsigned-binop)
       (:translate ,translate)
       (:generator ,(1+ untagged-penalty)
         ,(if arg-swap
             `(inst ,op r y x)
             `(inst ,op r x y))))))

(!define-var-binop + 4 add)
(!define-var-binop - 4 sub)
(!define-var-binop logand 2 and)
(!define-var-binop logandc2 2 andc)
(!define-var-binop logior 2 or)
(!define-var-binop logorc1 2 orc t t)
(!define-var-binop logorc2 2 orc nil t)
(!define-var-binop logxor 2 xor)
(!define-var-binop logeqv 2 eqv nil t)
(!define-var-binop lognand 2 nand nil t)
(!define-var-binop lognor 2 nor nil t)

(defun generate-+-c (r x y)
  (flet ((try (y)
           (let ((low (ldb (byte 16 0) y))
                 ;; If bit 15 is on, 1 is added to the high part to undo the
                 ;; effect of sign-extension from the low.
                 (high (+ (ash y -16) (ldb (byte 1 15) y))))
             ;; The post-adjustment high part needs to fit in (signed-byte 16),
             ;; except that 32-bit drops the bits above it anyway.
             #-64-bit (setq high (sb-c::mask-signed-field 16 high))
             (cond ((typep y '(signed-byte 16))
                    (inst addi r x y)
                    t)
                   ((typep high '(signed-byte 16))
                    (inst addis r x high)
                    (unless (zerop low)
                      (inst addi r r low))
                    t)))))
    (cond #+64-bit ((try y))
          ((try (sb-c::mask-signed-field n-word-bits y)))
          #+64-bit
          (t
           (if (typep y '(or (signed-byte 64) (unsigned-byte 64)))
               (inst lr temp-reg-tn y)
               (inst lr temp-reg-tn (ldb (byte 64 0) y)))
           (inst add r x temp-reg-tn)))))

(macrolet ((define-const-binop (translate untagged-penalty)
             `(progn
                (define-vop (,(symbolicate translate '-c/fixnum=>fixnum) fixnum-binop-c)
                  (:translate ,translate)
                  (:generator 1
                    (cond #+64-bit
                          ((and (eq ',translate '-)
                                (= y most-negative-fixnum))
                           (inst lr temp-reg-tn (fixnumize y))
                           (inst sub r x temp-reg-tn))
                          (t
                           (generate-+-c r x (fixnumize (,translate y)))))))
                (define-vop (,(symbolicate translate '-c/signed=>signed) signed-binop-c)
                  (:translate ,translate)
                  (:generator ,untagged-penalty
                    (cond #+64-bit
                          ((and (eq ',translate '-)
                                (= y (- (expt 2 (1- n-word-bits)))))
                           (inst lr temp-reg-tn y)
                           (inst sub r x temp-reg-tn))
                          (t
                           (generate-+-c r x (,translate y))))))
                (define-vop (,(symbolicate translate '-c/unsigned=>unsigned) unsigned-binop-c)
                  (:translate ,translate)
                  (:generator ,untagged-penalty
                    (generate-+-c r x (,translate y)))))))
  (define-const-binop + 4)
  (define-const-binop - 4))

(macrolet ((define-const-logop (translate untagged-penalty op shifted-op general-op)
  #-64-bit (declare (ignore general-op))
  `(flet ((emit (r x y &aux #-64-bit (y (ldb (byte n-word-bits 0) y)))
            (cond ((typep y '(unsigned-byte 16))
                   (inst ,op r x y))
                  ((and (typep (ash y -16) '(unsigned-byte 16)) ; effectively (unsigned-byte 32)
                        ;; logical AND can't be split into two instructions
                        ,@(if (eq translate 'logand) '((zerop (ldb (byte 16 0) y)))))
                   (inst ,shifted-op r x (ash y -16))
                   (when (ldb-test (byte 16 0) y)
                     (inst ,op r r (ldb (byte 16 0) y)))) ; not sign-extended
                  #+64-bit
                  (t ; everything else: just load the constant from memory
                   (inst lr temp-reg-tn y)
                   (inst ,general-op r x temp-reg-tn)))))
     (define-vop (,(symbolicate translate '-c/fixnum=>fixnum) fixnum-logop-c)
       (:translate ,translate)
       ;; A logical AND can't be split into two instructions
       #-64-bit
       ,@(when (eq translate 'logand)
           '((:arg-types tagged-num (:constant (unsigned-byte 14)))))
       (:generator 1 (emit r x (fixnumize y))))
     (define-vop (,(symbolicate translate '-c/signed=>signed) signed-logop-c)
       (:translate ,translate)
       #-64-bit
       ,@(when (eq translate 'logand)
           '((:arg-types signed-num (:constant (unsigned-byte 16)))))
       (:generator ,untagged-penalty (emit r x y)))
     (define-vop (,(symbolicate translate '-c/unsigned=>unsigned) unsigned-logop-c)
       (:translate ,translate)
       #-64-bit
       ,@(when (eq translate 'logand)
           '((:arg-types unsigned-num (:constant (unsigned-byte 16)))))
       (:generator ,untagged-penalty (emit r x y))))))

  (define-const-logop logand 2 andi. andis. and)
  (define-const-logop logior 2 ori oris or)
  (define-const-logop logxor 2 xori xoris xor))

(define-vop (logandc2/unsigned-signed=>unsigned logandc2/unsigned=>unsigned)
  (:args (x :scs (unsigned-reg))
         (y :scs (signed-reg)))
  (:arg-types unsigned-num signed-num))

(define-vop (logand/signed-unsigned=>unsigned logand/unsigned=>unsigned)
  (:args (x :scs (signed-reg) :target r)
         (y :scs (unsigned-reg) :target r))
  (:arg-types signed-num unsigned-num))

(define-vop (logand-c/signed-unsigned=>unsigned logand/unsigned=>unsigned)
  (:args (x :scs (signed-reg) :target r))
  (:arg-types signed-num (:constant (eql #.most-positive-word)))
  (:info y)
  (:ignore y)
  (:generator 1
    (move r x)))

(define-vop (logand-word-mask/integer-unsigned)
  (:translate logand)
  (:args (x :scs (descriptor-reg))
         (mask :scs (unsigned-reg) :to :save))
  (:arg-types t unsigned-num)
  (:results (r :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:generator 10
    (inst andi. r x fixnum-tag-mask)
    (inst srani r x n-fixnum-tag-bits)
    (inst beq DONE)
    (loadw r x bignum-digits-offset other-pointer-lowtag)
    DONE
    (cond ((eql mask most-positive-word))
          ((integerp mask)
           (inst andi. r r mask))
          (t
           (inst and r r mask)))))

(define-vop (logand-word-mask/unsigned-integer logand-word-mask/integer-unsigned)
  (:args (mask :scs (unsigned-reg) :to :save)
         (x :scs (descriptor-reg)))
  (:arg-types unsigned-num t))

(define-vop (logand-word-mask logand-word-mask/integer-unsigned)
  (:args (x :scs (descriptor-reg)))
  (:info mask)
  (:arg-types t (:constant (or (unsigned-byte 16) (eql #.most-positive-word))))
  (:variant-cost 9))

(define-vop (*/fixnum=>fixnum fixnum-binop)
  (:temporary (:scs (non-descriptor-reg)) temp)
  (:translate *)
  (:generator 2
    (inst srani temp y n-fixnum-tag-bits)
    (inst mulln r x temp)))

(define-vop (*/signed=>signed signed-binop)
  (:translate *)
  (:generator 4
    (inst mulln r x y)))

(define-vop (*/unsigned=>unsigned unsigned-binop)
  (:translate *)
  (:generator 4
    (inst mulln r x y)))

(macrolet ((generate (temp)
             `(cond ((typep y '(signed-byte 16))
                     (inst mulli r x y))
                    (t
                     (inst lr ,temp y)
                     (inst mulln r x ,temp)))))
  (define-vop (*-c/fixnum=>fixnum fixnum-binop-c)
    (:translate *)
    #-64-bit (:temporary (:scs (non-descriptor-reg)) temp)
    (:generator 1 (generate #-64-bit temp #+64-bit temp-reg-tn)))
  (define-vop (*-c/signed=>signed signed-binop-c)
    (:translate *)
    #-64-bit (:arg-types signed-num (:constant (signed-byte 16)))
    (:generator 3 #-64-bit (inst mulli r x y)
                  #+64-bit (generate temp-reg-tn)))
  (define-vop (*-c/unsigned=>unsigned unsigned-binop-c)
    (:translate *)
    #-64-bit (:arg-types unsigned-num (:constant (signed-byte 16)))
    (:generator 3 #-64-bit (inst mulli r x y)
                  #+64-bit (generate temp-reg-tn))))

;;; Shifting

(macrolet ((def (name sc-type type result-type cost)
             `(define-vop (,name)
                (:note "inline ASH")
                (:translate ash)
                (:args (number :scs (,sc-type))
                       (amount :scs (signed-reg unsigned-reg immediate)))
                (:arg-types ,type positive-fixnum)
                (:results (result :scs (,result-type)))
                (:result-types ,type)
                (:generator ,cost
                   (sc-case amount
                     ((signed-reg unsigned-reg)
                      (inst sln result number amount))
                     (immediate
                      (let ((amount (tn-value amount)))
                        (aver (>= amount 0))
                        (if (>= amount n-word-bits)
                            (inst li result 0)
                            (inst slni result number amount)))))))))
  ;; FIXME: There's the opportunity for a sneaky optimization here, I
  ;; think: a ash-LEFT-C/FIXNUM=>SIGNED vop.  -- CSR, 2003-09-03
  (def ash-left/fixnum=>fixnum any-reg tagged-num any-reg 2)
  (def ash-left/signed=>signed signed-reg signed-num signed-reg 3)
  (def ash-left/unsigned=>unsigned unsigned-reg unsigned-num unsigned-reg 3))

(define-vop (ash/unsigned=>unsigned)
  (:note "inline ASH")
  (:args (number :scs (unsigned-reg) :to :save)
         (amount :scs (signed-reg)))
  (:arg-types (:or unsigned-num) signed-num)
  (:results (result :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:translate ash)
  (:temporary (:sc non-descriptor-reg) ndesc)
  (:generator 5
      (inst cmpni amount 0)
      (inst neg ndesc amount)
      (inst bge positive)
      (inst cmplni ndesc (1- n-word-bits))
      (inst srn result number ndesc)
      (inst ble done)
      (inst li result 0)
      (inst b done)

      POSITIVE
      ;; The result-type assures us that this shift will not overflow.
      (inst sln result number amount)

      DONE))

(define-vop (ash-c/unsigned=>unsigned)
  (:note "inline constant ASH")
  (:args (number :scs (unsigned-reg)))
  (:info amount)
  (:arg-types unsigned-num (:constant integer))
  (:results (result :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:translate ash)
  (:generator 4
    (cond
      ((and (minusp amount) (<= amount (- n-word-bits))) (inst li result 0))
      ((minusp amount) (inst srni result number (- amount)))
      ;; possible because this is used in the modular version too
      ((>= amount n-word-bits) (inst li result 0))
      (t (inst slni result number amount)))))

(define-vop (ash/signed=>signed)
  (:note "inline ASH")
  (:args (number :scs (signed-reg) :to :save)
         (amount :scs (signed-reg immediate)))
  (:arg-types (:or signed-num) signed-num)
  (:results (result :scs (signed-reg)))
  (:result-types (:or signed-num))
  (:translate ash)
  (:temporary (:sc non-descriptor-reg) ndesc)
  (:generator 3
    (sc-case amount
      (signed-reg
       (let ((positive (gen-label))
             (done (gen-label)))
         (inst cmpni amount 0)
         (inst neg ndesc amount)
         (inst bge positive)
         (inst cmplni ndesc (1- n-word-bits))
         (inst sran result number ndesc)
         (inst ble done)
         ;; smear the sign bit into all bits
         (inst srani result number (1- n-word-bits))
         (inst b done)

         (emit-label positive)
         ;; The result-type assures us that this shift will not overflow.
         (inst sln result number amount)

         (emit-label done)))

      (immediate
       (let ((amount (tn-value amount)))
         (cond ((minusp amount)
                (inst srani result number (min (1- n-word-bits) (- amount))))
               ((>= amount n-word-bits)
                (inst li result 0))
               (t
                (inst slni result number amount))))))))

(define-vop (%ash/right/unsigned)
  (:translate %ash/right)
  (:args (number :scs (unsigned-reg)) (amount :scs (unsigned-reg)))
  (:arg-types unsigned-num unsigned-num)
  (:results (result :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:generator 1
    (inst srn result number amount)))

(define-vop (%ash/right/signed)
  (:translate %ash/right)
  (:args (number :scs (signed-reg)) (amount :scs (unsigned-reg)))
  (:arg-types signed-num unsigned-num)
  (:results (result :scs (signed-reg)))
  (:result-types signed-num)
  (:generator 1
    (inst sran result number amount)))

(define-vop (%ash/right/fixnum)
  (:translate %ash/right)
  (:args (number :scs (any-reg)) (amount :scs (unsigned-reg)))
  (:arg-types tagged-num unsigned-num)
  (:results (result :scs (any-reg)))
  (:result-types tagged-num)
  (:temporary (:sc signed-reg) temp)
  (:generator 2
    (inst sran temp number amount)
    (inst clrrni result temp n-fixnum-tag-bits)))

(define-vop (signed-word-len)
  (:translate integer-length)
  (:note "inline signed-word integer-length")
  (:args (arg :scs (signed-reg)))
  (:arg-types signed-num)
  (:results (res :scs (unsigned-reg) :from :load))
  (:result-types unsigned-num)
  (:generator 6
    ; (integer-length arg) = (- n-word-bits (cntlz (if (>= arg 0) arg (lognot arg))))
    (inst cntlzn. res arg)
    (inst bne nonneg)
    (inst not res arg)
    (inst cntlzn res res)
    NONNEG
    (inst subfic res res n-word-bits)))

(define-vop (unsigned-word-len)
  (:translate integer-length)
  (:note "inline word integer-length")
  (:args (arg :scs (unsigned-reg)))
  (:arg-types unsigned-num)
  (:results (res :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:generator 4
    (inst cntlzn res arg)
    (inst subfic res res n-word-bits)))

#-64-bit
(define-vop (unsigned-byte-32-count)
  (:translate logcount)
  (:note "inline (unsigned-byte 32) logcount")
  (:args (arg :scs (unsigned-reg) :target shift))
  (:arg-types unsigned-num)
  (:results (res :scs (any-reg)))
  (:result-types positive-fixnum)
  (:temporary (:scs (non-descriptor-reg) :from (:argument 0)) shift temp)
  (:generator 30
    (let ((loop (gen-label))
          (done (gen-label)))
      (inst add. shift zero-tn arg)
      (move res zero-tn)
      (inst beq done)

      (emit-label loop)
      (inst subi temp shift 1)
      (inst and. shift shift temp)
      (inst addi res res (fixnumize 1))
      (inst bne loop)

      (emit-label done))))



#+64-bit
(define-vop (unsigned-byte-64-count)
  (:translate logcount)
  (:note "inline (unsigned-byte 64) logcount")
  (:args (arg :scs (unsigned-reg)))
  (:arg-types unsigned-num)
  (:results (res :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:generator 2
    (inst popcntd res arg)))


;;;; %LDB

#-64-bit
(define-vop (ldb-c/fixnum)
  (:translate %ldb)
  (:args (x :scs (any-reg)))
  (:arg-types (:constant (integer 1 29)) (:constant (integer 0 29)) tagged-num)
  (:info size posn)
  (:results (res :scs (any-reg)))
  (:result-types tagged-num)
  (:generator 2
    (let ((phantom-bits (- (+ size posn) 30)))
      (cond
        ((plusp phantom-bits)
         ;; The byte to be loaded into RES includes sign bits which are not
         ;; present in the input X physically.  RLWINM as used below would
         ;; mask these out with 0 even for negative inputs.
         (inst srawi res x phantom-bits)
         (inst rlwinm res res
               (mod (- 32 posn (- phantom-bits)) 32)
               (- 32 size n-fixnum-tag-bits)
               (- 31 n-fixnum-tag-bits)))
        (t
         (inst rlwinm res x
               (mod (- 32 posn) 32)     ; effectively rotate right
               (- 32 size n-fixnum-tag-bits)
               (- 31 n-fixnum-tag-bits)))))))

#-64-bit
(deftransform %ldb ((size posn integer)
                    (:or (((constant-arg (integer 1 #.(1- n-word-bits)))
                           (constant-arg integer)
                           word)
                          unsigned-byte)
                         (((constant-arg (integer 1 #.(1- n-word-bits)))
                           (constant-arg integer)
                           signed-word)
                          unsigned-byte))
                    *
                    :vop t)
  (<= (+ (sb-c:lvar-value size)
         (sb-c:lvar-value posn))
      n-word-bits))

#-64-bit
(define-vop (ldb-c/signed)
  (:translate %ldb)
  (:args (x :scs (signed-reg)))
  (:arg-types (:constant (integer 1 29)) (:constant (integer 0 31)) signed-num)
  (:info size posn)
  (:results (res :scs (any-reg)))
  (:result-types tagged-num)
  (:generator 3
    (inst rlwinm res x
          (mod (- (+ 32 n-fixnum-tag-bits) posn) 32)
          (- 32 size n-fixnum-tag-bits)
          (- 31 n-fixnum-tag-bits))))

#-64-bit
(define-vop (ldb-c/unsigned)
  (:translate %ldb)
  (:args (x :scs (unsigned-reg)))
  (:arg-types (:constant (integer 1 29)) (:constant (integer 0 31)) unsigned-num)
  (:info size posn)
  (:results (res :scs (any-reg)))
  (:result-types tagged-num)
  (:generator 3
    (inst rlwinm res x
          (mod (- (+ 32 n-fixnum-tag-bits) posn) 32)
          (- 32 size n-fixnum-tag-bits)
          (- 31 n-fixnum-tag-bits))))

;;;; Modular functions:
(define-modular-fun #-64-bit lognot-mod32 #+64-bit lognot-mod64 (x)
  lognot :untagged nil #.n-word-bits)
(define-vop (#-64-bit lognot-mod32/unsigned=>unsigned
             #+64-bit lognot-mod64/unsigned=>unsigned)
  (:translate #-64-bit lognot-mod32 #+64-bit lognot-mod64)
  (:args (x :scs (unsigned-reg)))
  (:arg-types unsigned-num)
  (:results (res :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:generator 1
    (inst not res x)))

(define-vop (#-64-bit ash-left-mod32-c/unsigned=>unsigned
             #+64-bit ash-left-mod64-c/unsigned=>unsigned
             ash-c/unsigned=>unsigned)
  (:translate #-64-bit ash-left-mod32 #+64-bit ash-left-mod64))

(define-vop (#-64-bit ash-left-mod32/unsigned=>unsigned
             #+64-bit ash-left-mod64/unsigned=>unsigned
             ash-left/unsigned=>unsigned))
(deftransform #-64-bit ash-left-mod32 #+64-bit ash-left-mod64
    ((integer count) (word (mod #.n-word-bits)))
  (when (sb-c:constant-lvar-p count)
    (sb-c::give-up-ir1-transform))
  '(%primitive #-64-bit ash-left-mod32/unsigned=>unsigned
               #+64-bit ash-left-mod64/unsigned=>unsigned
               integer count))

#-64-bit
(macrolet
    ((define-modular-backend (fun &optional constantp)
       (let ((mfun-name (symbolicate fun '-mod32))
             (modvop (symbolicate fun '-mod32/unsigned=>unsigned))
             (modcvop (symbolicate fun 'mod32-c/unsigned=>unsigned))
             (vop (symbolicate fun '/unsigned=>unsigned))
             (cvop (symbolicate fun '-c/unsigned=>unsigned)))
               `(progn
            (define-modular-fun ,mfun-name (x y) ,fun :untagged nil 32)
            (define-vop (,modvop ,vop)
              (:translate ,mfun-name))
            ,@(when constantp
                `((define-vop (,modcvop ,cvop)
                    (:translate ,mfun-name))))))))
  (define-modular-backend + t)
  (define-modular-backend - t)
  (define-modular-backend * t)
  (define-modular-backend logeqv)
  (define-modular-backend lognand)
  (define-modular-backend lognor)
  (define-modular-backend logandc2)
  (define-modular-backend logorc1)
  (define-modular-backend logorc2))


#+64-bit
(defmacro define-mod-binop ((name prototype) function)
  `(define-vop (,name ,prototype)
     (:args (x :target r :scs (unsigned-reg signed-reg))
            (y :scs (unsigned-reg signed-reg)))
     (:arg-types untagged-num untagged-num)
     (:results (r :scs (unsigned-reg signed-reg) :from (:argument 0)))
     (:result-types unsigned-num)
     (:translate ,function)))

#+64-bit
(defmacro define-mod-binop-c ((name prototype) function)
  `(define-vop (,name ,prototype)
     (:args (x :target r :scs (unsigned-reg signed-reg)))
     (:info y)
     (:arg-types untagged-num (:constant (and (signed-byte 30) (not (integer 0 0)))))
     (:results (r :scs (unsigned-reg signed-reg) :from (:argument 0)))
     (:result-types unsigned-num)
     (:translate ,function)))

#+64-bit
(macrolet ((def (name -c-p)
             (let ((fun64   (symbolicate name "-MOD64"))
                   (funfx   (symbolicate name "-MODFX"))
                   (vopu    (symbolicate name "/UNSIGNED=>UNSIGNED"))
                   (vopcu   (symbolicate name "-C/UNSIGNED=>UNSIGNED"))
                   (vopf    (symbolicate name "/FIXNUM=>FIXNUM"))
                   (vopcf   (symbolicate name "-C/FIXNUM=>FIXNUM"))
                   (vop64u  (symbolicate name "-MOD64/WORD=>UNSIGNED"))
                   (vop64f  (symbolicate name "-MOD64/FIXNUM=>FIXNUM"))
                   (vop64cu (symbolicate name "-MOD64-C/WORD=>UNSIGNED"))
                   (vopfxf  (symbolicate name "-MODFX/FIXNUM=>FIXNUM"))
                   (vopfxcf (symbolicate name "-MODFX-C/FIXNUM=>FIXNUM")))
               `(progn
                  (define-modular-fun ,fun64 (x y) ,name :untagged nil 64)
                  (define-modular-fun ,funfx (x y) ,name :tagged t
                    #.(- n-word-bits n-fixnum-tag-bits))
                  (define-mod-binop (,vop64u ,vopu) ,fun64)
                  (define-vop (,vop64f ,vopf) (:translate ,fun64))
                  (define-vop (,vopfxf ,vopf) (:translate ,funfx))
                  ,@(when -c-p
                      `((define-mod-binop-c (,vop64cu ,vopcu) ,fun64)
                        (define-vop (,vopfxcf ,vopcf) (:translate ,funfx))))))))
  (def + t)
  (def - t)
  (def * nil))



;;;; Binary conditional VOPs:

(define-vop (conditional)
  (:conditional)
  (:info target not-p))

(define-vop (conditional/fixnum conditional)
  (:args (x :scs (any-reg #-64-bit zero))
         (y :scs (any-reg #-64-bit zero)))
  (:arg-types tagged-num tagged-num)
  (:note "inline fixnum comparison"))

(define-vop (conditional-c/fixnum conditional/fixnum)
  (:args (x :scs (any-reg #-64-bit zero)))
  (:arg-types tagged-num (:constant (signed-byte #.(- 16 n-fixnum-tag-bits))))
  (:info target not-p y))

(define-vop (conditional/signed conditional)
  (:args (x :scs (signed-reg #-64-bit zero))
         (y :scs (signed-reg #-64-bit zero)))
  (:arg-types signed-num signed-num)
  (:note "inline signed-word comparison"))

(define-vop (conditional-c/signed conditional/signed)
  (:args (x :scs (signed-reg #-64-bit zero)))
  (:arg-types signed-num (:constant (signed-byte 16)))
  (:info target not-p y))

(define-vop (conditional/unsigned conditional)
  (:args (x :scs (unsigned-reg #-64-bit zero))
         (y :scs (unsigned-reg #-64-bit zero)))
  (:arg-types unsigned-num unsigned-num)
  (:note "inline word comparison"))

(define-vop (conditional-c/unsigned conditional/unsigned)
  (:args (x :scs (unsigned-reg #-64-bit zero)))
  (:arg-types unsigned-num (:constant (unsigned-byte 16)))
  (:info target not-p y))

#-64-bit
(deftransform logtest ((x y) (:or ((signed-word signed-word) *)
                                  ((word word) *)) * :vop t)
  t)

(macrolet ((define-logtest-vops ()
             `(progn
               ,@(loop for suffix in '(/fixnum -c/fixnum
                                       /signed -c/signed
                                       /unsigned -c/unsigned)
                       for sc in '(any-reg any-reg
                                   signed-reg signed-reg
                                   unsigned-reg unsigned-reg)
                       for cost in '(4 3 6 5 6 5)
                       collect
                       `(define-vop (,(symbolicate "LOGTEST" suffix)
                                     ,(symbolicate "CONDITIONAL" suffix))
                         (:translate logtest)
                         (:temporary (:scs (,sc) :to (:result 0)) test)
                          ,@(case suffix
                              (-c/unsigned
                               `((:arg-types unsigned-num
                                             (:constant (and (unsigned-byte 16) (not (eql 0)))))))
                              (-c/signed
                               `((:arg-types signed-num
                                             (:constant (and (unsigned-byte 16) (not (eql 0)))))))
                              (-c/fixnum
                               `((:arg-types tagged-num
                                             (:constant (and (unsigned-byte ,(- 16 n-fixnum-tag-bits)) (not (eql 0))))))))
                         (:generator ,cost
                          ;; We could be a lot more sophisticated here and
                          ;; check for possibilities with ANDIS..
                          ,(if (string= "-C" suffix :end2 2)
                               `(inst andi. test x ,(if (eq suffix '-c/fixnum)
                                                        '(fixnumize y)
                                                        'y))
                               `(inst and. test x y))
                          (inst b? (if not-p :eq :ne) target)))))))
  (define-logtest-vops))

#-64-bit
(deftransform logbitp ((x y) (:or (((constant-arg (mod #.n-word-bits)) signed-word) *)
                                  (((constant-arg (mod #.n-word-bits)) word) *)) * :vop t)
  t)

#-64-bit
(define-vop (logbitp-c/fixnum conditional-c/fixnum)
  (:translate logbitp)
  (:arg-types (:constant (integer 0 29)) tagged-num)
  (:temporary (:scs (any-reg) :to (:result 0)) test)
  (:generator 4
    (if (< y (- 16 n-fixnum-tag-bits))
        (inst andi. test x (ash 1 (+ y n-fixnum-tag-bits)))
        (inst andis. test x (ash 1 (- y (- 16 n-fixnum-tag-bits)))))
    (inst b? (if not-p :eq :ne) target)))

#-64-bit
(define-vop (logbitp-c/signed conditional-c/signed)
  (:translate logbitp)
  (:arg-types (:constant (integer 0 31)) signed-num)
  (:temporary (:scs (signed-reg) :to (:result 0)) test)
  (:generator 4
    (if (< y 16)
        (inst andi. test x (ash 1 y))
        (inst andis. test x (ash 1 (- y 16))))
    (inst b? (if not-p :eq :ne) target)))

#-64-bit
(define-vop (logbitp-c/unsigned conditional-c/unsigned)
  (:translate logbitp)
  (:arg-types (:constant (integer 0 31)) unsigned-num)
  (:temporary (:scs (unsigned-reg) :to (:result 0)) test)
  (:generator 4
    (if (< y 16)
        (inst andi. test x (ash 1 y))
        (inst andis. test x (ash 1 (- y 16))))
    (inst b? (if not-p :eq :ne) target)))

#+64-bit
(progn
(define-vop (mask-signed-field-word/c)
  (:translate sb-c::mask-signed-field)
  (:args (x :scs (signed-reg unsigned-reg) :target r))
  (:arg-types (:constant (integer 0 64)) untagged-num)
  (:results (r :scs (signed-reg)))
  (:result-types signed-num)
  (:info width)
  (:generator 3
    (aver (/= width 0))
    (cond ((= width 64)
           (move r x))
          (t
           (inst sldi r x (- n-word-bits width))
           (inst sradi r r (- n-word-bits width))))))

(define-vop (mask-signed-field-bignum/c)
  (:translate sb-c::mask-signed-field)
  (:args (x :scs (descriptor-reg) :target r))
  (:arg-types (:constant (integer 0 64)) bignum)
  (:results (r :scs (signed-reg)))
  (:result-types signed-num)
  (:info width)
  (:generator 4
    (aver (/= width 0))
    (loadw r x bignum-digits-offset other-pointer-lowtag)
    (inst sldi r r (- n-word-bits width))
    (inst sradi r r (- n-word-bits width))))

(define-vop (mask-signed-field-fixnum)
  (:translate sb-c::mask-signed-field)
  (:args (x :scs (descriptor-reg) :target r))
  (:arg-types (:constant (eql #.n-fixnum-bits)) t)
  (:results (r :scs (any-reg)))
  (:result-types fixnum)
  (:info width)
  (:ignore width)
  (:generator 5
    (move r x)
    (inst andi. temp-reg-tn r fixnum-tag-mask)
    (inst beq DONE)
    (loadw temp-reg-tn r bignum-digits-offset other-pointer-lowtag)
    (inst sldi r temp-reg-tn (- n-word-bits n-fixnum-bits))
    DONE)))

(define-vop (if-</fixnum conditional/fixnum)
  (:translate <)
  (:generator 4
    (inst cmpn x y)
    (inst b? (if not-p :ge :lt) target)))

(define-vop (if-<-c/fixnum conditional-c/fixnum)
  (:translate <)
  (:generator 3
    (inst cmpni x (fixnumize y))
    (inst b? (if not-p :ge :lt) target)))

(define-vop (if-</signed conditional/signed)
  (:translate <)
  (:generator 6
    (inst cmpn x y)
    (inst b? (if not-p :ge :lt) target)))

(define-vop (if-<-c/signed conditional-c/signed)
  (:translate <)
  (:generator 5
    (inst cmpni x y)
    (inst b? (if not-p :ge :lt) target)))

(define-vop (if-</unsigned conditional/unsigned)
  (:translate <)
  (:generator 6
    (inst cmpln x y)
    (inst b? (if not-p :ge :lt) target)))

(define-vop (if-<-c/unsigned conditional-c/unsigned)
  (:translate <)
  (:generator 5
    (inst cmplni x y)
    (inst b? (if not-p :ge :lt) target)))

(define-vop (if->/fixnum conditional/fixnum)
  (:translate >)
  (:generator 4
    (inst cmpn x y)
    (inst b? (if not-p :le :gt) target)))

(define-vop (if->-c/fixnum conditional-c/fixnum)
  (:translate >)
  (:generator 3
    (inst cmpni x (fixnumize y))
    (inst b? (if not-p :le :gt) target)))

(define-vop (if->/signed conditional/signed)
  (:translate >)
  (:generator 6
    (inst cmpn x y)
    (inst b? (if not-p :le :gt) target)))

(define-vop (if->-c/signed conditional-c/signed)
  (:translate >)
  (:generator 5
    (inst cmpni x y)
    (inst b? (if not-p :le :gt) target)))

(define-vop (if->/unsigned conditional/unsigned)
  (:translate >)
  (:generator 6
    (inst cmpln x y)
    (inst b? (if not-p :le :gt) target)))

(define-vop (if->-c/unsigned conditional-c/unsigned)
  (:translate >)
  (:generator 5
    (inst cmplni x y)
    (inst b? (if not-p :le :gt) target)))

(define-vop (if-eql/signed conditional/signed)
  (:translate eql)
  (:generator 6
    (inst cmpn x y)
    (inst b? (if not-p :ne :eq) target)))

(define-vop (if-eql-c/signed conditional-c/signed)
  (:translate eql)
  (:generator 5
    (inst cmpni x y)
    (inst b? (if not-p :ne :eq) target)))

(define-vop (if-eql/unsigned conditional/unsigned)
  (:translate eql)
  (:generator 6
    (inst cmpln x y)
    (inst b? (if not-p :ne :eq) target)))

(define-vop (if-eql-c/unsigned conditional-c/unsigned)
  (:translate eql)
  (:generator 5
    (inst cmplni x y)
    (inst b? (if not-p :ne :eq) target)))


;;; EQL/FIXNUM is funny because the first arg can be of any type, not just a
;;; known fixnum.

;;; These versions specify a fixnum restriction on their first arg.  We have
;;; also generic-eql/fixnum VOPs which are the same, but have no restriction on
;;; the first arg and a higher cost.  The reason for doing this is to prevent
;;; fixnum specific operations from being used on word integers, spuriously
;;; consing the argument.
;;;

(define-vop (eql/fixnum conditional)
  (:args (x :scs (any-reg #-64-bit zero))
         (y :scs (any-reg #-64-bit zero)))
  (:arg-types tagged-num tagged-num)
  (:note "inline fixnum comparison")
  (:translate eql)
  (:generator 4
    (inst cmpn x y)
    (inst b? (if not-p :ne :eq) target)))
;;;
(define-vop (generic-eql/fixnum eql/fixnum)
  (:args (x :scs (any-reg descriptor-reg))
         (y :scs (any-reg)))
  (:arg-types * tagged-num)
  (:variant-cost 7))

(define-vop (eql-c/fixnum conditional/fixnum)
  (:args (x :scs (any-reg #-64-bit zero)))
  (:arg-types tagged-num (:constant (signed-byte #.(- 16 n-fixnum-tag-bits))))
  (:info target not-p y)
  (:translate eql)
  (:generator 2
    (inst cmpni x (fixnumize y))
    (inst b? (if not-p :ne :eq) target)))
;;;
#-64-bit
(define-vop (generic-eql-c/fixnum eql-c/fixnum)
  (:args (x :scs (any-reg descriptor-reg)))
  (:arg-types * (:constant (signed-byte 11)))
  (:variant-cost 6))


;;;; Word-sized logical operations

(macrolet ((define (translate operation)
             `(define-vop ()
                (:translate ,translate)
                (:note ,(string translate))
                (:args (num :scs (unsigned-reg))
                       (amount :scs (signed-reg)))
                (:arg-types unsigned-num tagged-num)
                (:temporary (:sc unsigned-reg) temp)
                (:results (r :scs (unsigned-reg)))
                (:result-types unsigned-num)
                (:generator 1
                 (inst andi. temp amount (1- n-word-bits))
                 (inst ,operation r num temp)))))
  (define shift-towards-start #+big-endian sln #+little-endian srn)
  (define shift-towards-end   #+big-endian srn #+little-endian sln))

(define-vop (mulhi)
  (:translate %multiply-high)
  (:args (x :scs (unsigned-reg))
         (y :scs (unsigned-reg)))
  (:arg-types unsigned-num unsigned-num)
  (:results (hi :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:generator 20
    (inst mulhnu hi x y)))

(define-vop (mulhi/fx)
  (:translate %multiply-high)
  (:args (x :scs (any-reg))
         (y :scs (unsigned-reg)))
  (:arg-types positive-fixnum unsigned-num)
  (:temporary (:sc non-descriptor-reg :from :eval :to :result) temp)
  (:results (hi :scs (any-reg)))
  (:result-types positive-fixnum)
  (:generator 15
    (inst mulhnu temp x y)
    (inst clrrni hi temp n-fixnum-tag-bits)))

(define-vop ()
  (:translate fastrem-32)
  (:args (dividend :scs (unsigned-reg))
         (c :scs (unsigned-reg))
         (divisor :scs (unsigned-reg)))
  (:arg-types unsigned-num unsigned-num unsigned-num)
  (:results (remainder :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:temporary (:sc unsigned-reg) temp)
  (:generator 10
    (inst mulln temp dividend c)
    #-64-bit (inst mulhwu remainder temp divisor)
    #+64-bit
    (progn
      (inst rldicl temp temp 0 32) ; drop the high 32 bits, keep the low 32 bits
      (inst mulld temp temp divisor)
      (inst srdi remainder temp 32)))) ; take the high 32 bits

#+64-bit
(define-vop ()
  (:translate fastrem-64)
  (:args (dividend :scs (unsigned-reg))
         (c :scs (unsigned-reg))
         (divisor :scs (unsigned-reg)))
  (:arg-types unsigned-num unsigned-num unsigned-num)
  (:results (remainder :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:temporary (:sc unsigned-reg) temp)
  (:generator 10
    (inst mulld temp dividend c) ; want only the low 64 bits
    (inst mulhdu remainder temp divisor))) ; want only the high 64 bits

(define-vop (truncate/signed=>signed)
  (:translate truncate)
  (:args (x :scs (signed-reg) :to :result)
         (y :scs (signed-reg) :to :result))
  (:arg-types signed-num signed-num)
  (:arg-refs nil y-ref)
  (:results (quo :scs (signed-reg) :from :eval)
            (rem :scs (signed-reg) :from :eval))
  (:optional-results rem)
  (:result-types signed-num signed-num)
  (:note "inline signed-word arithmetic")
  (:vop-var vop)
  (:save-p :compute-only)
  (:generator 33
    (when (types-equal-or-intersect (tn-ref-type y-ref)
                                    (specifier-type '(eql 0)))
      (let ((zero (generate-error-code vop 'division-by-zero-error x)))
        (inst cmpni y 0)
        (inst beq zero)))
    (inst divn quo x y)
    (unless (eq (tn-kind rem) :unused)
      (inst mulln rem quo y)
      (inst subf rem rem x))))

(define-vop (truncate/unsigned=>unsigned)
  (:translate truncate)
  (:args (x :scs (unsigned-reg) :to :result)
         (y :scs (unsigned-reg) :to :result))
  (:arg-types unsigned-num unsigned-num)
  (:arg-refs nil y-ref)
  (:results (quo :scs (unsigned-reg) :from :eval)
            (rem :scs (unsigned-reg) :from :eval))
  (:optional-results rem)
  (:result-types unsigned-num unsigned-num)
  (:note "inline word arithmetic")
  (:vop-var vop)
  (:save-p :compute-only)
  (:generator 30
    (when (types-equal-or-intersect (tn-ref-type y-ref)
                                    (specifier-type '(eql 0)))
      (let ((zero (generate-error-code vop 'division-by-zero-error x)))
        (inst cmpni y 0)
        (inst beq zero)))
    (inst divnu quo x y)
    (unless (eq (tn-kind rem) :unused)
      (inst mulln rem quo y)
      (inst subf rem rem x))))

(in-package "SB-C")

#-64-bit
(deftransform * ((x y)
                 ((unsigned-byte 32) (constant-arg (unsigned-byte 32)))
                 (unsigned-byte 32))
  "recode as shifts and adds"
  (let ((y (lvar-value y)))
    (multiple-value-bind (result adds shifts)
        (ub32-strength-reduce-constant-multiply 'x y)
      (cond
       ((typep y '(signed-byte 16))
        ;; a mulli instruction has a latency of 5.
        (when (> (+ adds shifts) 4)
          (give-up-ir1-transform)))
       (t
        ;; a mullw instruction also has a latency of 5, plus two
        ;; instructions (in general) to load the immediate into a
        ;; register.
        (when (> (+ adds shifts) 6)
          (give-up-ir1-transform))))
      (or result 0))))
