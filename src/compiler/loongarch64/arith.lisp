;;;; the VM definition of arithmetic VOPs for the LoongArch

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")

(define-vop (fixnum-unop)
  (:args (x :scs (any-reg)))
  (:results (res :scs (any-reg)))
  (:note "inline fixnum arithmetic")
  (:arg-types tagged-num)
  (:result-types tagged-num))

(define-vop (signed-unop)
  (:args (x :scs (signed-reg)))
  (:results (res :scs (signed-reg)))
  (:note #.(format nil "inline (signed-byte ~a) arithmetic" n-machine-word-bits))
  (:arg-types signed-num)
  (:result-types signed-num))

(define-vop (negate/fixnum fixnum-unop)
  (:translate %negate)
  (:generator 1
    (inst sub.d res zero-tn x)))

(define-vop (negate/signed signed-unop)
  (:translate %negate)
  (:generator 2
    (inst sub.d res zero-tn x)))

(define-vop (lognot/fixnum fixnum-unop)
  (:translate lognot)
  (:generator 1
    (inst s_xori res x (fixnumize -1))))

(define-vop (lognot/signed signed-unop)
  (:translate lognot)
  (:generator 2
    (inst s_xori res x -1)))

;;;; Binary fixnum operations.
;;; Assume that any constant operand is the second arg...
(define-vop (fixnum-binop)
  (:args (x :target r :scs (any-reg zero))
         (y :target r :scs (any-reg zero)))
  (:arg-types tagged-num tagged-num)
  (:results (r :scs (any-reg)))
  (:result-types tagged-num)
  (:note "inline fixnum arithmetic"))

(define-vop (unsigned-binop)
  (:args (x :target r :scs (unsigned-reg zero))
         (y :target r :scs (unsigned-reg zero)))
  (:arg-types unsigned-num unsigned-num)
  (:results (r :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:note #.(format nil "inline (unsigned-byte ~a) arithmetic" n-machine-word-bits)))

(define-vop (signed-binop)
  (:args (x :target r :scs (signed-reg zero))
         (y :target r :scs (signed-reg zero)))
  (:arg-types signed-num signed-num)
  (:results (r :scs (signed-reg)))
  (:result-types signed-num)
  (:note #.(format nil "inline (signed-byte ~a) arithmetic" n-machine-word-bits)))

(define-vop (fixnum-binop-c)
  (:args (x :target r :scs (any-reg zero)))
  (:info y)
  (:arg-types tagged-num (:constant short-immediate-fixnum))
  (:results (r :scs (any-reg)))
  (:result-types tagged-num)
  (:note "inline arithmetic"))

(define-vop (unsigned-binop-c)
  (:args (x :target r :scs (unsigned-reg zero)))
  (:info y)
  (:arg-types unsigned-num (:constant short-immediate))
  (:results (r :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:note "inline unsigned unboxed arithmetic"))

(define-vop (signed-binop-c)
  (:args (x :target r :scs (signed-reg zero)))
  (:info y)
  (:arg-types signed-num (:constant short-immediate))
  (:results (r :scs (signed-reg)))
  (:result-types signed-num)
  (:note "inline signed unboxed arithmetic"))

(defmacro define-binop (translate cost untagged-cost r-op &optional i-op c-type fc-type)
  `(progn
     (define-vop (,(symbolicate translate "/FIXNUM=>FIXNUM")
                  fixnum-binop)
       (:translate ,translate)
       (:generator ,(1+ cost)
         (inst ,r-op r x y)))
     (define-vop (,(symbolicate translate "/SIGNED=>SIGNED")
                  signed-binop)
       (:translate ,translate)
       (:generator ,(1+ untagged-cost)
         (inst ,r-op r x y)))
     (define-vop (,(symbolicate translate "/UNSIGNED=>UNSIGNED")
                  unsigned-binop)
       (:translate ,translate)
       (:generator ,(1+ untagged-cost)
         (inst ,r-op r x y)))
     ,@(when i-op
         `((define-vop (,(symbolicate translate "-C/FIXNUM=>FIXNUM")
                        fixnum-binop-c)
             (:translate ,translate)
             ,@(when fc-type
                 `((:arg-types tagged-num (:constant ,fc-type))))
             (:generator ,cost
               (inst ,i-op r x (fixnumize y))))
           (define-vop (,(symbolicate translate "-C/SIGNED=>SIGNED")
                        signed-binop-c)
             (:translate ,translate)
             ,@(when c-type
                 `((:arg-types signed-num (:constant ,c-type))))
             (:generator ,untagged-cost
               (inst ,i-op r x y)))
           (define-vop (,(symbolicate translate
                                      "-C/UNSIGNED=>UNSIGNED")
                        unsigned-binop-c)
             (:translate ,translate)
             ,@(when c-type
                 `((:arg-types unsigned-num (:constant ,c-type))))
             (:generator ,untagged-cost
               (inst ,i-op r x y)))))))
(define-binop + 1 5 add.d addi.d)
(define-binop - 1 5 sub.d subi
  (integer #.(- (1- (ash 1 11))) #.(ash 1 11))
  (integer #.(- (1- (ash 1 (- 11 n-fixnum-tag-bits))))
           #.(ash 1 (- 11 n-fixnum-tag-bits))))
(define-binop logior 1 3 or s_ori)
(define-binop logxor 1 3 xor s_xori)
(define-binop logand 1 3 and s_andi)

(define-vop (logand/signed-unsigned=>unsigned logand/unsigned=>unsigned)
  (:args (x :scs (signed-reg) :target r)
         (y :scs (unsigned-reg) :target r))
  (:arg-types signed-num unsigned-num))

(define-vop (logand-c/signed-unsigned=>unsigned logand-c/unsigned=>unsigned)
  (:args (x :scs (signed-reg) :target r))
  (:arg-types signed-num (:constant (eql #.most-positive-word)))
  (:ignore y)
  (:generator 1
    (move r x)))

(define-vop (logand-word-mask/integer-unsigned)
  (:translate logand)
  (:args (x :scs (descriptor-reg))
         (mask :scs (unsigned-reg) :to :save))
  (:arg-types t unsigned-num)
  (:temporary (:scs (non-descriptor-reg)) temp)
  (:results (r :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:generator 10
    (inst s_andi temp x fixnum-tag-mask)
    (inst srai.d r x n-fixnum-tag-bits)
    (inst beq temp zero-tn DONE)
    (loadw r x bignum-digits-offset other-pointer-lowtag)
    DONE
    (cond ((eql mask most-positive-word))
          ((integerp mask)
           (inst s_andi r r mask))
          (t
           (inst and r r mask)))))

(define-vop (logand-word-mask/unsigned-integer logand-word-mask/integer-unsigned)
  (:args (mask :scs (unsigned-reg) :to :save)
         (x :scs (descriptor-reg)))
  (:arg-types unsigned-num t))

(define-vop (logand-word-mask logand-word-mask/integer-unsigned)
  (:args (x :scs (descriptor-reg)))
  (:info mask)
  (:arg-types t (:constant (or (unsigned-byte 11) (eql #.most-positive-word))))
  (:variant-cost 9))

(define-source-transform logeqv (&rest args)
  (if (oddp (length args))
      `(logxor ,@args)
      `(lognot (logxor ,@args))))
(define-source-transform logandc2 (x y)
  `(logand ,x (lognot ,y)))
(define-source-transform logorc1 (x y)
  `(logior (lognot ,x) ,y))
(define-source-transform logorc2 (x y)
  `(logior ,x (lognot ,y)))
(define-source-transform lognor (x y)
  `(lognot (logior ,x ,y)))
(define-source-transform lognand (x y)
  `(lognot (logand ,x ,y)))

;;; Shifting
(define-vop (ash-left-c/fixnum=>fixnum)
  (:translate ash)
  (:args (number :scs (any-reg) :target result))
  (:info amount)
  (:arg-types tagged-num (:constant unsigned-byte))
  (:results (result :scs (any-reg)))
  (:result-types tagged-num)
  (:note "inline ASH")
  (:generator 1
    (if (< amount n-word-bits)
        (inst slli.d result number amount)
        (inst li result 0))))

(define-vop (ash-right-c/fixnum=>fixnum)
  (:translate ash)
  (:args (number :scs (any-reg) :target result))
  (:info amount)
  (:arg-types tagged-num (:constant (integer * -1)))
  (:results (result :scs (any-reg)))
  (:result-types tagged-num)
  (:temporary (:sc unsigned-reg :target result) temp)
  (:note "inline ASH")
  (:generator 1
    (inst srai.d temp number (min (- amount) (1- n-word-bits)))
    (inst s_andi result temp (lognot fixnum-tag-mask))))

(define-vop (ash-c/unsigned=>unsigned)
  (:translate ash)
  (:args (number :scs (unsigned-reg) :target result))
  (:info amount)
  (:arg-types unsigned-num (:constant integer))
  (:results (result :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:note "inline ASH")
  (:generator 1
    (cond ((< (- n-word-bits) amount n-word-bits)
           (if (plusp amount)
               (inst slli.d result number amount)
               (inst srli.d result number (- amount))))
          (t
           (inst li result 0)))))

(define-vop (ash-c/signed=>signed)
  (:translate ash)
  (:args (number :scs (signed-reg) :target result))
  (:info amount)
  (:arg-types signed-num (:constant integer))
  (:results (result :scs (signed-reg)))
  (:result-types signed-num)
  (:note "inline ASH")
  (:generator 1
    (cond ((< (- n-word-bits) amount n-word-bits)
           (if (plusp amount)
               (inst slli.d result number amount)
               (inst srai.d result number (- amount))))
          ((>= amount n-word-bits)
           (inst li result 0))
          (t
           (inst srai.d result number (1- n-word-bits))))))

(define-vop (ash/signed/unsigned)
  (:note "inline ASH")
  (:args (number)
         (amount))
  (:results (result))
  (:temporary (:sc non-descriptor-reg) ndesc)
  (:variant-vars variant)
  (:generator 3
    (inst bge amount zero-tn positive)
    (inst li ndesc (- n-word-bits))
    (inst blt ndesc amount no-overflow)
    (ecase variant
      (:signed (inst srai.d result number (1- n-word-bits)))
      (:unsigned (move result zero-tn)))
    (inst j done)

    NO-OVERFLOW
    (inst sub.d ndesc zero-tn amount)
    (ecase variant
      (:signed (inst sra.d result number ndesc))
      (:unsigned (inst srl.d result number ndesc)))
    (inst j done)

    POSITIVE
    ;; The result-type assures us that this shift will not overflow.
    (inst sll.d result number amount)

    DONE))

(define-vop (ash/unsigned=>unsigned ash/signed/unsigned)
  (:args (number :scs (unsigned-reg) :to :save)
         (amount :scs (signed-reg) :to :save :target ndesc))
  (:arg-types unsigned-num signed-num)
  (:results (result :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:translate ash)
  (:variant :unsigned))

(define-vop (ash/signed=>signed ash/signed/unsigned)
  (:args (number :scs (signed-reg) :to :save)
         (amount :scs (signed-reg) :to :save :target ndesc))
  (:arg-types signed-num signed-num)
  (:results (result :scs (signed-reg)))
  (:result-types signed-num)
  (:translate ash)
  (:variant :signed))

(macrolet ((def (name sc-type type result-type cost)
             `(define-vop (,name)
                (:note "inline ASH")
                (:translate ash)
                (:args (number :scs (,sc-type))
                       (amount :scs (signed-reg unsigned-reg)))
                (:arg-types ,type positive-fixnum)
                (:results (result :scs (,result-type)))
                (:result-types ,type)
                (:generator ,cost
                  (inst sll.d result number amount)))))
  ;; FIXME: There's the opportunity for a sneaky optimization here, I
  ;; think: a ash-LEFT-C/FIXNUM=>SIGNED vop.  -- CSR, 2003-09-03
  (def ash-left/fixnum=>fixnum any-reg tagged-num any-reg 2)
  (def ash-left/signed=>signed signed-reg signed-num signed-reg 3)
  (def ash-left/unsigned=>unsigned unsigned-reg unsigned-num unsigned-reg 3))

(define-vop (%ash/right/unsigned)
  (:translate %ash/right)
  (:args (number :scs (unsigned-reg) :target result)
         (amount :scs (unsigned-reg)))
  (:arg-types unsigned-num unsigned-num)
  (:results (result :scs (unsigned-reg) :from (:argument 0)))
  (:result-types unsigned-num)
  (:generator 4
    (inst srl.d result number amount)))

(define-vop (%ash/right/signed)
  (:translate %ash/right)
  (:args (number :scs (signed-reg) :target result)
         (amount :scs (unsigned-reg)))
  (:arg-types signed-num unsigned-num)
  (:results (result :scs (signed-reg) :from (:argument 0)))
  (:result-types signed-num)
  (:generator 4
    (inst sra.d result number amount)))

(define-vop (%ash/right/fixnum)
  (:translate %ash/right)
  (:args (number :scs (any-reg) :target result)
         (amount :scs (unsigned-reg) :target temp))
  (:arg-types tagged-num unsigned-num)
  (:results (result :scs (any-reg) :from (:argument 0)))
  (:result-types tagged-num)
  (:temporary (:sc unsigned-reg :target result) temp)
  (:generator 3
    (inst sra.d temp number amount)
    (inst s_andi result temp (lognot fixnum-tag-mask))))

(define-vop (signed-byte-64-len)
  (:translate integer-length)
  (:note #.(format nil "inline (signed-byte ~a) integer-length" n-machine-word-bits))
  (:args (arg :scs (signed-reg)))
  (:arg-types signed-num)
  (:results (res :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:temporary (:scs (non-descriptor-reg)) temp)
  (:generator 5
    (inst srai.d temp arg 63) ; blast the sign bit across the word
    (inst xor temp temp arg)
    (inst clz.d res temp)
    (inst li temp 64)
    (inst sub.d res temp res)))

(define-vop (unsigned-byte-64-count)
  (:translate logcount)
  (:note #.(format nil "inline (unsigned-byte ~a) logcount" n-machine-word-bits))
  (:args (arg :scs (unsigned-reg) :target num))
  (:arg-types unsigned-num)
  (:results (res :scs (unsigned-reg)))
  (:result-types positive-fixnum)
  (:temporary (:scs (non-descriptor-reg) :from (:argument 0) :to (:result 0)
                    :target res) num)
  (:temporary (:scs (non-descriptor-reg)) mask temp)
  (:generator 30
    (let* ((maskers
             '(#x5555555555555555 #x3333333333333333 #x0f0f0f0f0f0f0f0f #x00ff00ff00ff00ff #x0000ffff0000ffff #x00000000ffffffff))
           ;;; FIXME (first (last maskers)) can't transform this early
           ;;; in the build...
           (last #x00000000ffffffff))
      (loop for masker in maskers
            for shift = 1 then (ash shift 1) do
              (inst li mask masker)
              (let ((input (if (= shift 1) arg num)))
                (inst srli.d temp input shift)
                (inst and num input mask))
              (inst and temp temp mask)
              (inst add.d (if (= masker last) res num) num temp)))))

(define-vop (*/fixnum=>fixnum fixnum-binop)
  (:args (x :scs (signed-reg))
         (y :target r :scs (any-reg)))
  (:translate *)
  (:generator 2
    (inst mul.d r x y)))

(define-vop (*/signed=>signed signed-binop)
  (:translate *)
  (:generator 3
    (inst mul.d r x y)))

(define-vop (*/unsigned=>unsigned unsigned-binop)
  (:translate *)
  (:generator 3
    (inst mul.d r x y)))

(define-vop (truncate/fixnum fixnum-binop)
  (:translate truncate)
  (:args (x :scs (any-reg))
         (y :scs (any-reg) :to (:eval 1)))
  (:results (q :scs (any-reg))
            (r :scs (any-reg) :from (:eval 0)))
  (:result-types tagged-num tagged-num)
  (:temporary (:scs (non-descriptor-reg) :target q) temp)
  (:vop-var vop)
  (:save-p :compute-only)
  (:generator 11
    (inst div.d temp x y)
    (inst mod.d r x y)
    ;; Division by zero check performed after division per the ISA
    ;; documentation recommendation.
    (let ((zero (generate-error-code vop 'division-by-zero-error x)))
      (inst beq y zero-tn zero))
    (inst slli.d q temp n-fixnum-tag-bits)))

(define-vop (truncate/unsigned unsigned-binop)
  (:translate truncate)
  (:args (x :scs (unsigned-reg) :to :result)
         (y :scs (unsigned-reg) :to :save))
  (:results (q :scs (unsigned-reg) :from :eval)
            (r :scs (unsigned-reg)))
  (:result-types unsigned-num unsigned-num)
  (:vop-var vop)
  (:save-p :compute-only)
  (:generator 12
    (inst div.du q x y)
    (inst mod.du r x y)
    (let ((zero (generate-error-code vop 'division-by-zero-error x)))
      (inst beq y zero-tn zero))))

(define-vop (truncate/signed signed-binop)
  (:translate truncate)
  (:args (x :scs (signed-reg) :to :result)
         (y :scs (signed-reg) :to :save))
  (:results (q :scs (signed-reg) :from :eval)
            (r :scs (signed-reg)))
  (:result-types signed-num signed-num)
  (:vop-var vop)
  (:save-p :compute-only)
  (:generator 12
    (inst div.d q x y)
    (inst mod.d r x y)
    (let ((zero (generate-error-code vop 'division-by-zero-error x)))
      (inst beq y zero-tn zero))))

(define-vop (conditional)
  (:conditional)
  (:variant-vars condition)
  (:info target not-p))

(define-vop (conditional/fixnum conditional)
  (:args (x :scs (any-reg zero))
         (y :scs (any-reg zero)))
  (:arg-types tagged-num tagged-num)
  (:note "inline fixnum comparison")
  (:generator 1
    (three-way-comparison x y condition :signed not-p target)))

(define-vop (conditional/signed conditional)
  (:args (x :scs (signed-reg zero))
         (y :scs (signed-reg zero)))
  (:arg-types signed-num signed-num)
  (:note #.(format nil "inline (signed-byte ~a) comparison" n-word-bits))
  (:generator 1
    (three-way-comparison x y condition :signed not-p target)))

(define-vop (conditional/unsigned conditional)
  (:args (x :scs (unsigned-reg zero))
         (y :scs (unsigned-reg zero)))
  (:arg-types unsigned-num unsigned-num)
  (:note #.(format nil "inline (unsigned-byte ~a) comparison" n-word-bits))
  (:generator 1
    (three-way-comparison x y condition :unsigned not-p target)))

(defmacro define-conditional-vop (translate op)
  `(progn
     ,@(mapcar (lambda (suffix)
                 (unless (and (eq suffix '/fixnum)
                              (eq translate 'eql))
                   `(define-vop (,(intern (format nil "~:@(IF-~A~A~)"
                                                  translate suffix))
                                 ,(intern
                                   (format nil "~:@(CONDITIONAL~A~)"
                                           suffix)))
                      (:translate ,translate)
                      (:variant ,op))))
               '(/fixnum /signed /unsigned))))
(define-conditional-vop < :lt)
(define-conditional-vop > :gt)
(define-conditional-vop eql :eq)

(define-vop (eql/fixnum conditional)
  (:args (x :scs (any-reg zero))
         (y :scs (any-reg zero)))
  (:arg-types tagged-num tagged-num)
  (:note "inline fixnum comparison")
  (:translate eql)
  (:ignore condition)
  (:generator 1
    (three-way-comparison x y :eq nil not-p target)))

(define-vop (generic-eql/fixnum eql/fixnum)
  (:args (x :scs (any-reg descriptor-reg))
         (y :scs (any-reg)))
  (:arg-types * tagged-num)
  (:variant-cost 7))

(macrolet ((define (translate operation)
             `(define-vop ()
                (:translate ,translate)
                (:note ,(string translate))
                (:args (num :scs (unsigned-reg))
                       (amount :scs (signed-reg)))
                (:arg-types unsigned-num tagged-num)
                (:results (r :scs (unsigned-reg)))
                (:result-types unsigned-num)
                (:generator 1 (inst ,operation r num amount)))))
  (define shift-towards-start srl.d)
  (define shift-towards-end   sll.d))

;;;; Modular arithmetic
(defmacro define-mod-binop ((name prototype) function)
  `(define-vop (,name ,prototype)
     (:args (x :target r :scs (unsigned-reg signed-reg))
            (y :scs (unsigned-reg signed-reg)))
     (:arg-types untagged-num untagged-num)
     (:results (r :scs (unsigned-reg signed-reg) :from (:argument 0)))
     (:result-types unsigned-num)
     (:translate ,function)))

(defmacro define-mod-binop-c ((name prototype) function)
  `(define-vop (,name ,prototype)
     (:args (x :target r :scs (unsigned-reg signed-reg)))
     (:info y)
     (:arg-types untagged-num (:constant short-immediate))
     (:results (r :scs (unsigned-reg signed-reg) :from (:argument 0)))
     (:result-types unsigned-num)
     (:translate ,function)))

(macrolet ((def (name -c-p)
             (let ((funmod   (symbolicate name "-MODXLEN"))
                   (funfx   (symbolicate name "-MODFX"))
                   (vopu    (symbolicate name "/UNSIGNED=>UNSIGNED"))
                   (vopcu   (symbolicate name "-C/UNSIGNED=>UNSIGNED"))
                   (vopf    (symbolicate name "/FIXNUM=>FIXNUM"))
                   (vopcf   (symbolicate name "-C/FIXNUM=>FIXNUM"))
                   (vopmodu  (symbolicate name "-MODXLEN/WORD=>UNSIGNED"))
                   (vopmodf  (symbolicate name "-MODXLEN/FIXNUM=>FIXNUM"))
                   (vopmodcu (symbolicate name "-MODXLEN-C/WORD=>UNSIGNED"))
                   (vopfxf  (symbolicate name "-MODFX/FIXNUM=>FIXNUM"))
                   (vopfxcf (symbolicate name "-MODFX-C/FIXNUM=>FIXNUM")))
               `(progn
                  (define-modular-fun ,funmod (x y) ,name :untagged nil ,n-word-bits)
                  (define-modular-fun ,funfx (x y) ,name :tagged t
                                      ,(- n-word-bits n-fixnum-tag-bits))
                  (define-mod-binop (,vopmodu ,vopu) ,funmod)
                  (define-vop (,vopmodf ,vopf) (:translate ,funmod))
                  (define-vop (,vopfxf ,vopf) (:translate ,funfx))
                  ,@(when -c-p
                      `((define-mod-binop-c (,vopmodcu ,vopcu) ,funmod)
                        (define-vop (,vopfxcf ,vopcf) (:translate ,funfx))))))))
  (def + t)
  (def - t)
  (def * nil))

(define-vop (ash-left-mod64-c/unsigned=>unsigned
             ash-c/unsigned=>unsigned)
  (:translate ash-left-mod64))

(define-vop (ash-left-mod64/unsigned=>unsigned
             ash-left/unsigned=>unsigned))

(deftransform ash-left-mod64 ((integer count)
                              ((unsigned-byte 64) (unsigned-byte 6)))
  (when (sb-c:constant-lvar-p count)
    (sb-c::give-up-ir1-transform))
  '(%primitive ash-left-mod64/unsigned=>unsigned integer count))

(define-modular-fun lognot-mod64 (x) lognot :untagged nil 64)

(define-vop (lognot-mod64/unsigned=>unsigned)
  (:translate lognot-mod64)
  (:args (x :scs (unsigned-reg)))
  (:arg-types unsigned-num)
  (:results (r :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:generator 1
    (inst s_xori r x -1)))

(define-vop (mask-signed-field-fixnum)
  (:translate sb-c::mask-signed-field)
  (:args (x :scs (descriptor-reg) :target r))
  (:arg-types (:constant (eql #.n-fixnum-bits)) t)
  (:temporary (:scs (non-descriptor-reg)) temp)
  (:results (r :scs (any-reg)))
  (:result-types tagged-num)
  (:info width)
  (:ignore width)
  (:generator 5
    (move r x)
    (inst s_andi temp r fixnum-tag-mask)
    (inst beq temp zero-tn DONE)
    (loadw temp r bignum-digits-offset other-pointer-lowtag)
    (inst slli.d r temp n-fixnum-tag-bits)
    DONE))

(define-vop (mulhi)
  (:translate %multiply-high)
  (:args (x :scs (unsigned-reg) :target hi)
         (y :scs (unsigned-reg)))
  (:arg-types unsigned-num unsigned-num)
  (:results (hi :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:generator 1
    (inst mulh.du hi x y)))

(define-vop (mulhi/fx)
  (:translate %multiply-high)
  (:args (x :scs (any-reg) :target hi)
         (y :scs (unsigned-reg)))
  (:arg-types positive-fixnum unsigned-num)
  (:temporary (:sc unsigned-reg) temp)
  (:results (hi :scs (any-reg)))
  (:result-types positive-fixnum)
  (:generator 15
    (inst mulh.du temp x y)
    (inst s_andi hi temp (lognot fixnum-tag-mask))))

(define-vop (mask-signed-field-32)
  (:translate sb-c::mask-signed-field)
  (:args (x :scs (signed-reg unsigned-reg)))
  (:arg-types (:constant (eql 32)) untagged-num)
  (:info width)
  (:ignore width)
  (:results (r :scs (signed-reg)))
  (:result-types signed-num)
  (:generator 1
    (inst addi.w r x 0)))

(progn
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
    (inst mul.d temp dividend c)
    (inst slli.d temp temp 32) ; drop the high 32 bits, keep the low 32 bits
    (inst srli.d temp temp 32)
    (inst mul.d temp temp divisor)
    (inst srli.d remainder temp 32))) ; take the high 32 bits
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
    (inst mul.d temp dividend c) ; keep only the low 64 bits
    (inst mulh.du remainder temp divisor)))) ; only the high 64 bits
