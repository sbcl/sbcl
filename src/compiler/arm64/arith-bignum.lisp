;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")

(define-vop (bignum-length get-header-data)
  (:translate sb-bignum:%bignum-length)
  (:results (res :scs (unsigned-reg)))
  (:generator 6
    (inst ldr (32-bit-reg res) (@ x (1+ (- other-pointer-lowtag))))))

(define-vop (bignum-set-length set-header-data)
  (:translate sb-bignum:%bignum-set-length))

(define-full-reffer bignum-ref * bignum-digits-offset other-pointer-lowtag
  (unsigned-reg) unsigned-num sb-bignum:%bignum-ref)

(define-full-setter bignum-set * bignum-digits-offset other-pointer-lowtag
  (unsigned-reg) unsigned-num sb-bignum:%bignum-set)

(define-partial-reffer sb-c::%half-bignum-ref bignum
  32 nil bignum-digits-offset other-pointer-lowtag (unsigned-reg signed-reg)
  positive-fixnum
  sb-bignum:%half-bignum-ref)

(define-partial-setter sb-c::%half-bignum-set bignum
  32 bignum-digits-offset other-pointer-lowtag (unsigned-reg signed-reg)
  positive-fixnum
  (setf sb-bignum:%half-bignum-ref))


(define-vop (digit-0-or-plus)
  (:translate sb-bignum:%digit-0-or-plusp)
  (:args (digit :scs (unsigned-reg)))
  (:arg-types unsigned-num)
  (:conditional :ge)
  (:generator 2
    (inst cmp digit 0)))

(define-vop (add-w/carry)
  (:translate sb-bignum:%add-with-carry)
  (:args (a :scs (unsigned-reg))
         (b :scs (unsigned-reg))
         (c :scs (unsigned-reg any-reg immediate)))
  (:arg-types unsigned-num unsigned-num positive-fixnum)
  (:results (result :scs (unsigned-reg))
            (carry :scs (unsigned-reg) :from :eval))
  (:optional-results carry)
  (:result-types unsigned-num positive-fixnum)
  (:generator 3
    (cond ((and (sc-is c immediate)
                (zerop (tn-value c)))
           (inst adds result a b))
          (t
           (inst cmp c 1)
           (inst adcs result a b)))
    (unless (eq (tn-kind carry) :unused)
      (inst cset carry :cs))))

(define-vop (sub-w/borrow)
  (:translate sb-bignum:%subtract-with-borrow)
  (:args (a :scs (unsigned-reg))
         (b :scs (unsigned-reg))
         (c :scs (unsigned-reg any-reg immediate)))
  (:arg-types unsigned-num unsigned-num positive-fixnum)
  (:results (result :scs (unsigned-reg))
            (borrow :scs (unsigned-reg) :from :eval))
  (:optional-results borrow)
  (:result-types unsigned-num positive-fixnum)
  (:generator 4
    (cond ((and (sc-is c immediate)
                (eql (tn-value c) 1))
           (inst subs result a b))
          (t
           (inst cmp c 1)
           (inst sbcs result a b)))

    (unless (eq (tn-kind borrow) :unused)
      (inst cset borrow :cs))))

(define-vop (bignum-add-loop)
  (:args (a* :scs (descriptor-reg))
         (b* :scs (descriptor-reg))
         (la :scs (unsigned-reg))
         (lb :scs (unsigned-reg))
         (r* :scs (descriptor-reg)))
  (:arg-types bignum bignum unsigned-num unsigned-num bignum)
  (:temporary (:sc unsigned-reg) length)
  (:temporary (:sc unsigned-reg) n index digit-a digit-b a b r)
  (:generator 10
    (inst add-sub a a* #1=(- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))
    (inst add-sub b b* #1#)
    (inst add-sub r r* #1#)
    (move length lb)

    (inst adds index zr-tn zr-tn) ;; clear the carry flag

    LOOP-B
    (inst ldr digit-b (@ b (extend index :lsl 3)))
    (inst ldr digit-a (@ a (extend index :lsl 3)))
    (inst adcs n digit-a digit-b)
    (inst str n (@ r (extend index :lsl 3)))
    (inst add index index 1)
    (inst sub length length 1)
    (inst cbnz length LOOP-B)

    (inst asr digit-b digit-b 63) ;; has the last digit of B
    (inst sub length la lb)
    (inst cbz length DONE)

    ;; Add the sign digit with carry to the remaining digits of the longest bignum
    LOOP-A
    (inst ldr digit-a (@ a (extend index :lsl 3)))
    (inst adcs n digit-a digit-b)
    (inst str n (@ r (extend index :lsl 3)))

    (inst add index index 1)
    (inst sub length length 1)
    (inst cbnz length LOOP-A)

    DONE
    (inst asr digit-a digit-a 63) ;; has the last digit of A
    (inst adc n digit-a digit-b)
    (inst str n (@ r (extend index :lsl 3)))))

(define-vop (bignum-add-word-loop)
  (:args (a* :scs (descriptor-reg))
         (b :scs (unsigned-reg))
         (la :scs (unsigned-reg))
         (r* :scs (descriptor-reg)))
  (:arg-types bignum unsigned-num unsigned-num bignum)
  (:temporary (:sc unsigned-reg) length)
  (:temporary (:sc unsigned-reg) n index digit-a digit-b a r)
  (:generator 10
    (inst add-sub a a* #1=(- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))
    (inst add-sub r r* #1#)

    (inst ldr digit-a (@ a))
    (inst adds n digit-a b)
    (inst str n (@ r))
    (inst mov index 1)
    (inst sub length la 1)

    (inst asr digit-b b 63)
    (inst cbz length DONE)

    ;; Add the sign digit with carry to the remaining digits of the bignum
    LOOP-A
    (inst ldr digit-a (@ a (extend index :lsl 3)))
    (inst adcs n digit-a digit-b)
    (inst str n (@ r (extend index :lsl 3)))

    (inst add index index 1)
    (inst sub length length 1)
    (inst cbnz length LOOP-A)

    DONE
    (inst asr digit-a digit-a 63) ;; has the last digit of A
    (inst adc n digit-a digit-b)
    (inst str n (@ r (extend index :lsl 3)))))

(define-vop (bignum-sub-word-loop)
  (:args (a* :scs (descriptor-reg))
         (b :scs (unsigned-reg))
         (la :scs (unsigned-reg))
         (r* :scs (descriptor-reg)))
  (:arg-types bignum unsigned-num unsigned-num bignum)
  (:temporary (:sc unsigned-reg) length)
  (:temporary (:sc unsigned-reg) n index digit-a digit-b a r)
  (:generator 10
    (inst add-sub a a* #1=(- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))
    (inst add-sub r r* #1#)

    (inst ldr digit-a (@ a))
    (inst subs n digit-a b)
    (inst str n (@ r))
    (inst mov index 1)
    (inst sub length la 1)

    (inst asr digit-b b 63)
    (inst cbz length DONE)

    LOOP
    (inst ldr digit-a (@ a (extend index :lsl 3)))
    (inst sbcs n digit-a digit-b)
    (inst str n (@ r (extend index :lsl 3)))

    (inst add index index 1)
    (inst sub length length 1)
    (inst cbnz length LOOP)

    DONE
    (inst asr digit-a digit-a 63) ;; has the last digit of A
    (inst sbc n digit-a digit-b)
    (inst str n (@ r (extend index :lsl 3)))))

(define-vop (word-sub-bignum-loop)
  (:args (a :scs (unsigned-reg))
         (b* :scs (descriptor-reg))
         (lb :scs (unsigned-reg))
         (r* :scs (descriptor-reg)))
  (:arg-types unsigned-num bignum unsigned-num bignum)
  (:temporary (:sc unsigned-reg) length)
  (:temporary (:sc unsigned-reg) n index digit-a digit-b b r)
  (:generator 10
    (inst add-sub b b* #1=(- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))
    (inst add-sub r r* #1#)

    (inst ldr digit-b (@ b))
    (inst subs n a digit-b)
    (inst str n (@ r))
    (inst mov index 1)
    (inst sub length lb 1)

    (inst asr digit-a a 63)
    (inst cbz length DONE)

    LOOP
    (inst ldr digit-b (@ b (extend index :lsl 3)))
    (inst sbcs n digit-a digit-b)
    (inst str n (@ r (extend index :lsl 3)))

    (inst add index index 1)
    (inst sub length length 1)
    (inst cbnz length LOOP)

    DONE
    (inst asr digit-b digit-b 63) ;; has the last digit of B
    (inst sbc n digit-a digit-b)
    (inst str n (@ r (extend index :lsl 3)))))

(define-vop (bignum-negate-loop)
  (:args (a* :scs (descriptor-reg) :to :save)
         (l :scs (unsigned-reg) :target length)
         (r* :scs (descriptor-reg) :to :save))
  (:arg-types bignum unsigned-num bignum)
  (:temporary (:sc unsigned-reg :from (:argument 1)) length)
  (:temporary (:sc unsigned-reg) index a r)
  (:results (last1 :scs (unsigned-reg))
            (last2 :scs (unsigned-reg)))
  (:result-types unsigned-num unsigned-num)
  (:generator 10
    (inst add-sub a a* #1=(- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))
    (inst add-sub r r* #1#)
    (inst mov last2 0)
    (inst subs index zr-tn zr-tn) ;; set carry
    (move length l)
    LOOP
    (move last1 last2)
    (inst ldr last2 (@ a (extend index :lsl 3)))
    (inst sbcs last2 zr-tn last2)
    (inst str last2 (@ r (extend index :lsl 3)))
    (inst add index index 1)
    (inst sub length length 1)
    (inst cbnz length LOOP)))

(define-vop (bignum-negate-in-place-loop)
  (:args (a* :scs (descriptor-reg) :to :save)
         (l :scs (unsigned-reg) :target length))
  (:arg-types bignum unsigned-num)
  (:temporary (:sc unsigned-reg :from (:argument 1)) length)
  (:temporary (:sc unsigned-reg) a)
  (:generator 10
    (inst subs a a* (- other-pointer-lowtag (* bignum-digits-offset n-word-bytes))) ;; set carry
    (move length l)
    LOOP
    (inst ldr tmp-tn (@ a))
    (inst sbcs tmp-tn zr-tn tmp-tn)
    (inst str tmp-tn (@ a n-word-bytes :post-index))
    (inst sub length length 1)
    (inst cbnz length LOOP)))

(define-vop (bignum-negate-last-two-loop)
  (:args (a* :scs (descriptor-reg) :to :save)
         (l :scs (unsigned-reg) :target length))
  (:arg-types bignum unsigned-num)
  (:temporary (:sc unsigned-reg :from (:argument 1)) length)
  (:temporary (:sc unsigned-reg) a)
  (:results (last1 :scs (unsigned-reg))
            (last2 :scs (unsigned-reg)))
  (:result-types unsigned-num unsigned-num)
  (:generator 10
    (inst subs a a* (- other-pointer-lowtag (* bignum-digits-offset n-word-bytes))) ;; set carry
    (move length l)
    (inst mov last2 0)
    LOOP
    (move last1 last2)
    (inst ldr last2 (@ a n-word-bytes :post-index))
    (inst sbcs last2 zr-tn last2)
    (inst sub length length 1)
    (inst cbnz length LOOP)))

(define-vop (bignum-neg-equal-loop)
  (:args (p* :scs (descriptor-reg))
         (n* :scs (descriptor-reg))
         (len :scs (unsigned-reg)))
  (:arg-types bignum bignum unsigned-num)
  (:results (res :scs (descriptor-reg) :from :load))
  (:temporary (:sc unsigned-reg) p n index length digit-p digit-n)
  (:generator 8
    (inst add-sub p p* (- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))
    (inst add-sub n n* (- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))
    (move length len)
    (inst adds index zr-tn zr-tn) ;; clear carry
    (move res null-tn)

    LOOP
    (inst ldr digit-p (@ p index))
    (inst ldr digit-n (@ n index))
    (inst sub length length 1)
    (inst add index index 8)
    (inst adcs zr-tn digit-p digit-n)

    (inst b :ne DONE)

    (inst cbnz length LOOP)

    (inst b :cc DONE)

    (load-symbol res t)
    DONE))

(define-vop (bignum-mult-and-add-word-loop)
  (:args (a* :scs (descriptor-reg))
         (b :scs (unsigned-reg))
         (la :scs (unsigned-reg) :target length)
         (r* :scs (descriptor-reg)))
  (:arg-types bignum unsigned-num unsigned-num bignum)
  (:temporary (:sc unsigned-reg) length)
  (:temporary (:sc unsigned-reg) index digit-a a r
              lo hi)
  (:generator 10
    (inst add-sub a a* #1=(- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))
    (inst add-sub r r* #1#)

    (move length la)
    (inst mov hi 0)
    (inst adds index zr-tn zr-tn) ;; clear carry

    LOOP
    (inst ldr digit-a (@ a (extend index :lsl 3)))
    (inst mul lo digit-a b)
    (inst adcs lo lo hi)
    (inst umulh hi digit-a b)

    (inst str lo (@ r (extend index :lsl 3)))

    (inst add index index 1)
    (inst sub length length 1)
    (inst cbnz length LOOP)

    (inst adc hi hi zr-tn)
    (inst str hi (@ r (extend index :lsl 3)))))

(define-vop (bignum-multiply-loop)
  (:args (a* :scs (descriptor-reg))
         (la :scs (unsigned-reg))
         (b* :scs (descriptor-reg))
         (lb :scs (unsigned-reg))
         (r* :scs (descriptor-reg)))
  (:arg-types bignum unsigned-num bignum unsigned-num bignum)
  (:temporary (:sc descriptor-reg) a b-base b r-row-base r)
  (:temporary (:sc unsigned-reg) outer-len inner-len
                                 x b-digit r-digit lo hi carry)
  (:generator 40
    (inst add-sub a a* (- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))
    (inst add-sub b-base b* (- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))
    (inst add-sub r-row-base r* (- (* bignum-digits-offset n-word-bytes) other-pointer-lowtag))


    (inst ldr x (@ a n-word-bytes :post-index))
    (inst mov b b-base)
    (inst mov r r-row-base)
    (inst mov inner-len lb)
    (inst adds hi zr-tn zr-tn) ;; clear carry

    ROW0-LOOP
    (inst ldr b-digit (@ b n-word-bytes :post-index))
    (inst mul lo b-digit x)
    (inst adcs lo lo hi)
    (inst umulh hi b-digit x)
    (inst str lo (@ r n-word-bytes :post-index))
    (inst sub inner-len inner-len 1)
    (inst cbnz inner-len ROW0-LOOP)

    (inst adc hi hi zr-tn)
    (inst str hi (@ r))

    (inst subs outer-len la 1)
    (inst b :eq DONE)

    (inst add r-row-base r-row-base n-word-bytes)

    OUTER-LOOP
    (inst ldr x (@ a n-word-bytes :post-index))
    (inst mov b b-base)
    (inst mov r r-row-base)
    (inst mov inner-len lb)
    (inst adds carry zr-tn zr-tn) ;; clear carry

    INNER-LOOP
    (inst ldr b-digit (@ b n-word-bytes :post-index))
    (inst ldr r-digit (@ r))

    (inst mul lo b-digit x)
    (inst umulh hi b-digit x)

    (inst adcs lo lo carry)
    (inst adc carry hi zr-tn)

    (inst adds lo lo r-digit)

    (inst str lo (@ r n-word-bytes :post-index))
    (inst sub inner-len inner-len 1)
    (inst cbnz inner-len INNER-LOOP)

    (inst adc carry carry zr-tn)
    (inst str carry (@ r))

    (inst add r-row-base r-row-base n-word-bytes)
    (inst subs outer-len outer-len 1)
    (inst b :ne OUTER-LOOP)

    DONE))

(define-vop (bignum-mult-and-add-3-arg)
  (:translate sb-bignum:%multiply-and-add)
  (:args (x :scs (unsigned-reg) :to :result)
         (y :scs (unsigned-reg) :to :result)
         (carry-in :scs (unsigned-reg)))
  (:arg-types unsigned-num unsigned-num unsigned-num)
  (:results (hi :scs (unsigned-reg) :from (:argument 2))
            (lo :scs (unsigned-reg) :from :load))
  (:result-types unsigned-num unsigned-num)
  (:generator 2
    (inst mul lo x y)
    (inst adds lo lo carry-in)
    (inst umulh hi x y)
    (inst adc hi hi zr-tn)))

(define-vop (bignum-mult-and-add-4-arg)
  (:translate sb-bignum:%multiply-and-add)
  (:args (x :scs (unsigned-reg) :to :save)
         (y :scs (unsigned-reg) :target lo)
         (prev :scs (unsigned-reg) :to :save)
         (carry-in :scs (unsigned-reg) :to :save))
  (:arg-types unsigned-num unsigned-num unsigned-num unsigned-num)
  (:results (hi :scs (unsigned-reg) :from :load)
            (lo :scs (unsigned-reg)))
  (:result-types unsigned-num unsigned-num)
  (:generator 9
    (inst umulh hi x y)
    (inst mul lo x y)
    (inst adds lo lo prev)
    (inst adc hi hi zr-tn)
    (inst adds lo lo carry-in)
    (inst adc hi hi zr-tn)))

(define-vop (bignum-mult)
  (:translate sb-bignum:%multiply)
  (:args (x :scs (unsigned-reg) :to :result)
         (y :scs (unsigned-reg) :to :result))
  (:arg-types unsigned-num unsigned-num)
  (:results (hi :scs (unsigned-reg) :from :eval)
            (lo :scs (unsigned-reg) :from :eval))
  (:result-types unsigned-num unsigned-num)
  (:generator 1
    (inst umulh hi x y)
    (inst mul lo x y)))

(deftransform sb-bignum:%bigfloor ((div-high div-low divisor) * * :result result)
  #-darwin
  (if (sb-c::lvar-single-value-p result)
      `(values (sb-alien:alien-funcall
                (sb-alien:extern-alien "sb_udivmodti4"
                                       (function (sb-alien:unsigned 64)
                                                 (sb-alien:unsigned 64)
                                                 (sb-alien:unsigned 64)
                                                 (sb-alien:unsigned 64)
                                                 (sb-alien:unsigned 64)))
                div-low div-high divisor 0)
               0)
      `(with-alien ((rem (sb-alien:unsigned 64)))
         (values (sb-alien:alien-funcall (sb-alien:extern-alien "sb_udivmodti4"
                                                                (function (sb-alien:unsigned 64)
                                                                          (sb-alien:unsigned 64)
                                                                          (sb-alien:unsigned 64)
                                                                          (sb-alien:unsigned 64)
                                                                          (* (sb-alien:unsigned 64))))
                                         div-low div-high divisor (addr rem))
                 rem)))
  #+darwin
  (if (sb-c::lvar-single-value-p result)
      `(values (sb-alien:alien-funcall
                (sb-alien:extern-alien  "__udivmodti4"
                                        (function (sb-alien:unsigned 64)
                                                  (sb-alien:unsigned 64)
                                                  (sb-alien:unsigned 64)
                                                  (sb-alien:unsigned 64)
                                                  (sb-alien:unsigned 64)
                                                  (sb-alien:unsigned 64)))
                div-low div-high divisor 0 0)
               0)
      `(with-alien ((rem (sb-alien:unsigned 64)))
         (values (sb-alien:alien-funcall (sb-alien:extern-alien "__udivmodti4"
                                                                (function (sb-alien:unsigned 64)
                                                                          (sb-alien:unsigned 64)
                                                                          (sb-alien:unsigned 64)
                                                                          (sb-alien:unsigned 64)
                                                                          (sb-alien:unsigned 64)
                                                                          (* (sb-alien:unsigned 64))))
                                         div-low div-high divisor 0 (addr rem))
                 rem))))

#+nil
(define-vop (bignum-floor)
  (:translate sb-bignum:%bigfloor)
  (:args (div-high :scs (unsigned-reg) :target rem)
         (div-low :scs (unsigned-reg) :target quo)
         (divisor :scs (unsigned-reg)))
  (:arg-types unsigned-num unsigned-num unsigned-num)
  (:results (quo :scs (unsigned-reg) :from (:argument 1))
            (rem :scs (unsigned-reg) :from (:argument 0)))
  (:result-types unsigned-num unsigned-num)
  (:generator 300
    (move rem div-high)
    (move quo div-low)
    (dotimes (i 65)
      (assemble ()
        (inst cmp rem divisor)
        (inst b :cc CC)
        (inst sub rem rem divisor)
        CC
        (inst adcs quo quo quo)
        (unless (= i 64)
          (inst adc rem rem rem))))))


(define-vop (half-bignum-floor)
  (:translate sb-bignum:%half-bigfloor)
  (:args (div-high :scs (unsigned-reg) :to :save)
         (div-low :scs (unsigned-reg) :target x)
         (divisor :scs (unsigned-reg) :to (:result 1)))
  (:arg-types unsigned-num unsigned-num unsigned-num)
  (:temporary (:sc unsigned-reg :from (:argument 1)) x)
  (:results (quo :scs (unsigned-reg) :from (:argument 1))
            (rem :scs (unsigned-reg) :from (:argument 0)))
  (:result-types unsigned-num unsigned-num)
  (:generator 30
    (move x div-low)
    (inst bfm x div-high 32 31)
    (inst udiv quo x divisor)
    (inst msub rem quo divisor x)))

(define-vop (signify-digit)
  (:translate sb-bignum:%fixnum-digit-with-correct-sign)
  (:args (digit :scs (unsigned-reg)))
  (:arg-types unsigned-num)
  (:results (res :scs (any-reg signed-reg)))
  (:result-types signed-num)
  (:generator 1
    (if (sc-is res any-reg)
        (inst lsl res digit n-fixnum-tag-bits)
        (move res digit))))

(define-vop (digit-ashr)
  (:translate sb-bignum:%ashr)
  (:args (digit :scs (unsigned-reg))
         (count :scs (unsigned-reg immediate)))
  (:arg-types unsigned-num positive-fixnum)
  (:results (result :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:generator 1
    (inst asr result digit (sc-case count
                             (immediate
                              (tn-value count))
                             (t count)))))

(define-vop (digit-lshr digit-ashr)
  (:translate sb-bignum:%digit-logical-shift-right)
  (:generator 1
    (inst lsr result digit count)))

(define-vop (digit-ashl digit-ashr)
  (:translate sb-bignum:%ashl)
  (:generator 1
    (inst lsl result digit count)))
