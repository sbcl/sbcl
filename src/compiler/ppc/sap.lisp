;;;; the PPC VM definition of SAP operations

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")


;;;; Moves and coercions:

;;; Move a tagged SAP to an untagged representation.
(define-vop (move-to-sap)
  (:args (x :scs (any-reg descriptor-reg)))
  (:results (y :scs (sap-reg)))
  (:note "pointer to SAP coercion")
  (:generator 1
    (loadw y x sap-pointer-slot other-pointer-lowtag)))

(define-move-vop move-to-sap :move
  (descriptor-reg) (sap-reg))


;;; Move an untagged SAP to a tagged representation.
(define-vop (move-from-sap)
  (:args (sap :scs (sap-reg) :to :save))
  (:temporary (:scs (non-descriptor-reg)) ndescr)
  (:temporary (:sc non-descriptor-reg :offset nl3-offset) pa-flag)
  (:results (res :scs (descriptor-reg)))
  (:note "SAP to pointer coercion")
  (:generator 20
    (with-fixed-allocation (res pa-flag ndescr sap-widetag sap-size)
      (storew sap res sap-pointer-slot other-pointer-lowtag))))

(define-move-vop move-from-sap :move
  (sap-reg) (descriptor-reg))

;;; Move untagged sap values.
(define-vop (sap-move)
  (:args (x :target y
            :scs (sap-reg)
            :load-if (not (location= x y))))
  (:results (y :scs (sap-reg)
               :load-if (not (location= x y))))
  (:note "SAP move")
  (:generator 0
    (move y x)))

(define-move-vop sap-move :move
  (sap-reg) (sap-reg))


;;; Move untagged sap arguments/return-values.
(define-vop (move-sap-arg)
  (:args (x :target y
            :scs (sap-reg))
         (fp :scs (any-reg)
             :load-if (not (sc-is y sap-reg))))
  (:results (y))
  (:note "SAP argument move")
  (:generator 0
    (sc-case y
      (sap-reg
       (move y x))
      (sap-stack
       (storew x fp (tn-offset y))))))

(define-move-vop move-sap-arg :move-arg
  (descriptor-reg sap-reg) (sap-reg))

;;; Use standard MOVE-ARG + coercion to move an untagged sap to a
;;; descriptor passing location.
(define-move-vop move-arg :move-arg
  (sap-reg) (descriptor-reg))

;;;; SAP-INT and INT-SAP
(define-vop (sap-int)
  (:args (sap :scs (sap-reg) :target int))
  (:arg-types system-area-pointer)
  (:results (int :scs (unsigned-reg)))
  (:result-types unsigned-num)
  (:translate sap-int)
  (:generator 1
    (move int sap)))

(define-vop (int-sap)
  (:args (int :scs (unsigned-reg) :target sap))
  (:arg-types unsigned-num)
  (:results (sap :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:translate int-sap)
  (:generator 1
    (move sap int)))

;;;; POINTER+ and POINTER-
(define-vop (pointer+)
  (:translate sap+)
  (:args (ptr :scs (sap-reg))
         (offset :scs (signed-reg)))
  (:arg-types system-area-pointer signed-num)
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    (inst add res ptr offset)))

(define-vop (pointer+-c)
  (:translate sap+)
  (:args (ptr :scs (sap-reg)))
  (:info offset)
  (:arg-types system-area-pointer (:constant (signed-byte 16)))
  (:results (res :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 1
    (inst addi res ptr offset)))

(define-vop (pointer-)
  (:translate sap-)
  (:args (ptr1 :scs (sap-reg))
         (ptr2 :scs (sap-reg)))
  (:arg-types system-area-pointer system-area-pointer)
  (:results (res :scs (signed-reg)))
  (:result-types signed-num)
  (:generator 1
    (inst sub res ptr1 ptr2)))

;;; 32-bit PowerPC before POWER8 has no byte or halfword load-and-reserve,
;;; so operate on the containing word.
#-64-bit
(defmacro define-small-cas-sap-ref (name ref-name type bytes)
  `(define-vop (,name)
     (:translate (cas ,ref-name))
     (:args (oldval :scs (unsigned-reg))
            (newval :scs (unsigned-reg))
            (sap :scs (sap-reg))
            (offset :scs (signed-reg)))
     (:arg-types ,type ,type system-area-pointer signed-num)
     (:results (result :scs (unsigned-reg) :from :load))
     (:result-types ,type)
     (:temporary (:scs (non-descriptor-reg)) word)
     (:temporary (:scs (non-descriptor-reg)) index)
     (:temporary (:scs (non-descriptor-reg)) shift)
     (:temporary (:scs (non-descriptor-reg)) diff)
     (:generator 10
       (aver (/= (tn-offset sap) 0))
       (inst add index sap offset)
       (inst andi. shift index 3)
       (inst sub index offset shift)
       (inst xori shift shift ,(- 4 bytes))
       (inst slwi shift shift 3)
       (inst xor diff oldval newval)
       (inst slw diff diff shift)
       (inst sync)
       LOOP
       (inst lwarx word sap index)
       (inst srw result word shift)
       (inst clrlwi result result ,(- 32 (* 8 bytes)))
       (inst cmpw result oldval)
       (inst bne EXIT)
       (inst xor word word diff)
       (inst stwcx. word sap index)
       (inst bne LOOP)
       EXIT
       (inst isync))))

;;;; mumble-SYSTEM-REF and mumble-SYSTEM-SET
(macrolet ((def-system-ref-and-set
               (ref-name set-name sc type size &optional signed)
             `(progn
                ;; Byte and halfword load-and-reserve need POWER8.
                ,@(when (implements-cas-sap-ref ref-name)
                   (if (and #+64-bit nil (member size '(:byte :short)))
                    `((define-small-cas-sap-ref ,(symbolicate "CAS-" ref-name)
                        ,ref-name ,type ,(if (eq size :byte) 1 2)))
                    (multiple-value-bind (load store)
                        (ecase size
                          (:byte  (values 'lbarx 'stbcx.))
                          (:short (values 'lharx 'sthcx.))
                          (:word  (values 'lwarx 'stwcx.))
                          (:long  (values #-64-bit 'lwarx #+64-bit 'ldarx
                                          #-64-bit 'stwcx. #+64-bit 'stdcx.)))
                      `((define-vop (,(symbolicate "CAS-" ref-name))
                          (:translate (cas ,ref-name))
                          (:args (oldval :scs (,sc))
                                 (newval :scs (,sc))
                                 (sap :scs (sap-reg))
                                 (offset :scs (signed-reg)))
                          (:arg-types ,type ,type system-area-pointer signed-num)
                          (:results (result :scs (,sc) :from :load))
                          (:result-types ,type)
                          (:generator 5
                           ;; sap-registers = non-descriptor-registers which does not include reg 0,
                           ;; but make sure, because 0 as RA means the immediate value 0.
                           (aver (/= (tn-offset sap) 0))
                           (inst sync)
                           LOOP
                           (inst ,load result sap offset)
                           ;; The load-and-reserve forms shorter than 'Doubleword' clear
                           ;; all the remaining bits of the destination register,
                           ;; so it's always OK to use a doubleword comparison.
                           (inst cmpd result oldval)
                           (inst bne EXIT)
                           (inst ,store newval sap offset)
                           (inst bne LOOP)
                           EXIT
                           (inst isync)))))))
                (define-vop (,ref-name)
                     (:translate ,ref-name)
                     (:args (sap :scs (sap-reg)) (offset :scs (signed-reg)))
                     (:arg-types system-area-pointer signed-num)
                     (:results (result :scs (,sc)))
                     (:result-types ,type)
                     (:generator 5
                      (inst ,(ecase size
                                    (:byte 'lbzx)
                                    (:short (if signed 'lhax 'lhzx))
                                    (:word (if signed '#-64-bit lwzx #+64-bit lwax 'lwzx))
                                    (:long 'lnx)
                                    (:single 'lfsx)
                                    (:double 'lfdx))
                            result sap offset)
                      ,@(when (and (eq size :byte) signed)
                          '((inst extsb result result)))))
                ;; FIXME: need to add a constraint on the offset alignment for doubleword
                #-64-bit
                (define-vop (,(symbolicate ref-name "-C"))
                     (:translate ,ref-name)
                     (:args (sap :scs (sap-reg)))
                     (:arg-types system-area-pointer (:constant (signed-byte 16)))
                     (:info offset)
                     (:results (result :scs (,sc)))
                     (:result-types ,type)
                     (:generator 4
                      (inst ,(ecase size
                                    (:byte 'lbz)
                                    (:short (if signed 'lha 'lhz))
                                    (:word (if signed '#-64-bit lwz #+64-bit lwa 'lwz))
                                    (:long 'ln)
                                    (:single 'lfs)
                                    (:double 'lfd))
                            result sap offset)
                      ,@(when (and (eq size :byte) signed)
                              '((inst extsb result result)))))
                (define-vop (,set-name)
                     (:translate ,set-name)
                     (:args (value :scs (,sc))
                            (sap :scs (sap-reg))
                            (offset :scs (signed-reg)))
                     (:arg-types ,type system-area-pointer signed-num)
                     (:generator 5
                      (inst ,(ecase size
                                    (:byte 'stbx)
                                    (:short 'sthx)
                                    (:word 'stwx)
                                    (:long 'stnx)
                                    (:single 'stfsx)
                                    (:double 'stfdx))
                            value sap offset)))
                #-64-bit
                (define-vop (,(symbolicate set-name "-C"))
                     (:translate ,set-name)
                     (:args (value :scs (,sc))
                            (sap :scs (sap-reg)))
                     (:arg-types ,type system-area-pointer (:constant (signed-byte 16)))
                     (:info offset)
                     (:generator 4
                      (inst ,(ecase size
                                    (:byte 'stb)
                                    (:short 'sth)
                                    (:word 'stw)
                                    (:long 'stn)
                                    (:single 'stfs)
                                    (:double 'stfd))
                            value sap offset))))))
  (def-system-ref-and-set sap-ref-8 %set-sap-ref-8
    unsigned-reg positive-fixnum :byte nil)
  (def-system-ref-and-set signed-sap-ref-8 %set-signed-sap-ref-8
    signed-reg tagged-num :byte t)
  (def-system-ref-and-set sap-ref-16 %set-sap-ref-16
    unsigned-reg positive-fixnum :short nil)
  (def-system-ref-and-set signed-sap-ref-16 %set-signed-sap-ref-16
    signed-reg tagged-num :short t)
  (def-system-ref-and-set sap-ref-32 %set-sap-ref-32
    unsigned-reg unsigned-num :word nil)
  (def-system-ref-and-set signed-sap-ref-32 %set-signed-sap-ref-32
    signed-reg signed-num :word t)
  #+64-bit
  (def-system-ref-and-set sap-ref-64 %set-sap-ref-64
    unsigned-reg unsigned-num :long)
  #+64-bit
  (def-system-ref-and-set signed-sap-ref-64 %set-signed-sap-ref-64
    signed-reg signed-num :long t)
  (def-system-ref-and-set sap-ref-sap %set-sap-ref-sap
    sap-reg system-area-pointer :long)
  (def-system-ref-and-set sap-ref-lispobj %set-sap-ref-lispobj
    descriptor-reg * :long)
  (def-system-ref-and-set sap-ref-single %set-sap-ref-single
    single-reg single-float :single)
  (def-system-ref-and-set sap-ref-double %set-sap-ref-double
    double-reg double-float :double))

;;; Noise to convert normal lisp data objects into SAPs.
(define-vop (vector-sap)
  (:translate vector-sap)
  (:args (vector :scs (descriptor-reg)))
  (:results (sap :scs (sap-reg)))
  (:result-types system-area-pointer)
  (:generator 2
    (inst addi sap vector
          (- (* vector-data-offset n-word-bytes) other-pointer-lowtag))))
