(in-package "SB-ROTATE-BYTE")

(macrolet ((def (name translate bits inst)
             `(progn
                (define-vop (,(symbolicate name "/C"))
                  (:translate ,translate)
                  (:note "inline constant rotation")
                  (:info count)
                  (:args (integer :scs (sb-vm::unsigned-reg) :target res))
                  (:arg-types (:constant (integer ,(- 1 bits) ,(1- bits)))
                              sb-vm::unsigned-num)
                  (:results (res :scs (sb-vm::unsigned-reg)))
                  (:result-types sb-vm::unsigned-num)
                  (:generator 2
                    ;; the 0 case is an identity operation and should be
                    ;; DEFTRANSFORMed away.
                    (aver (not (= count 0)))
                    (inst ,(symbolicate inst "I") res integer (mod count ,bits))))
                (define-vop (,name)
                  (:translate ,translate)
                  (:note "inline rotation")
                  (:args (count :scs (sb-vm::signed-reg))
                         (integer :scs (sb-vm::unsigned-reg) :target res))
                  (:arg-types sb-vm::tagged-num sb-vm::unsigned-num)
                  (:results (res :scs (sb-vm::unsigned-reg)))
                  (:result-types sb-vm::unsigned-num)
                  (:generator 6
                    ;; This takes the count modulo the word size.
                    (inst ,inst res integer count))))))
  (def %32bit-rotate-byte %unsigned-32-rotate-byte 32 rotlw)
  #+64-bit
  (def %64bit-rotate-byte %unsigned-64-rotate-byte 64 rotld))

;;; Remove the tag of a fixnum by rotating less.
#-64-bit
(define-vop (%32bit-rotate-byte-fixnum/c)
  (:translate %unsigned-32-rotate-byte)
  (:note "inline constant rotation")
  (:info count)
  (:args (integer :scs (sb-vm::any-reg) :target res))
  (:arg-types (:constant (integer -31 31)) sb-vm::positive-fixnum)
  (:results (res :scs (sb-vm::unsigned-reg)))
  (:result-types sb-vm::unsigned-num)
  (:generator 1
    (aver (not (= count 0)))
    (inst rotlwi res integer (mod (- count sb-vm:n-fixnum-tag-bits) 32))))
