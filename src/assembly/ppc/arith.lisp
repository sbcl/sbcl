(in-package "SB-VM")



;;;; Addition and subtraction.

;;; static-fun-offset returns the address of the raw_addr slot of
;;; a static function's fdefn.

;;; Note that there is only one use of static-fun-offset outside this
;;; file (in genesis.lisp)

(defmacro maybe-call-static-fun ()
  '(progn (inst or temp x y)
          (inst andi. temp temp fixnum-tag-mask)
          (inst bne DO-STATIC-FUN)))

(defmacro tail-call-fallback-fun (name)
  `(progn
     #-64-bit
     (progn
       (inst addi lexenv-tn null-tn (static-fdefn-offset ',name))
       (loadw code-tn lexenv-tn fdefn-fun-slot other-pointer-lowtag)
       (loadw lip lexenv-tn fdefn-raw-addr-slot other-pointer-lowtag))
     ;; The ADDIS will be fixup-patched along with the instruction after it
     #+64-bit
     (progn
       (inst addis lip card-table-base-tn 0)
       (inst ld lip lip (make-fixup ',name :linkage-cell)))
     (inst li nargs (fixnumize 2))
     (inst mr ocfp cfp-tn)
     (inst mr cfp-tn csp-tn)
     (inst j lip 0)))

(define-assembly-routine
  (generic-+
   (:cost 10)
   (:return-style :full-call)
   (:translate +)
   (:policy :safe)
   (:save-p t))
  ((:arg x (descriptor-reg any-reg) a0-offset)
   (:arg y (descriptor-reg any-reg) a1-offset)

   (:res res (descriptor-reg any-reg) a0-offset)

   (:temp temp non-descriptor-reg nl0-offset)
   (:temp temp2 non-descriptor-reg nl1-offset)
   (:temp flag non-descriptor-reg nl3-offset)
   (:temp lra descriptor-reg lra-offset)
   (:temp nargs any-reg nargs-offset)
   (:temp lip any-reg lip-offset)
   (:temp ocfp any-reg ocfp-offset))

  (maybe-call-static-fun)
  (clear-xer)
  (inst addo. temp x y)
  (inst bns done)

  (inst srani temp x n-fixnum-tag-bits)
  (inst srani temp2 y n-fixnum-tag-bits)
  (inst add temp2 temp2 temp)
  (with-fixed-allocation (res flag temp bignum-widetag (1+ bignum-digits-offset))
    (storew temp2 res bignum-digits-offset other-pointer-lowtag))
  (lisp-return lra :mtlr nil)

  DO-STATIC-FUN (tail-call-fallback-fun two-arg-+)

  DONE
  (move res temp))


(define-assembly-routine
  (generic--
   (:cost 10)
   (:return-style :full-call)
   (:translate -)
   (:policy :safe)
   (:save-p t))
  ((:arg x (descriptor-reg any-reg) a0-offset)
   (:arg y (descriptor-reg any-reg) a1-offset)

   (:res res (descriptor-reg any-reg) a0-offset)

   (:temp temp non-descriptor-reg nl0-offset)
   (:temp temp2 non-descriptor-reg nl1-offset)
   (:temp flag non-descriptor-reg nl3-offset)
   (:temp lip any-reg lip-offset)
   (:temp lra descriptor-reg lra-offset)
   (:temp nargs any-reg nargs-offset)
   (:temp ocfp any-reg ocfp-offset))

  (maybe-call-static-fun)
  (clear-xer)
  (inst subo. temp x y)
  (inst bns done)

  (inst srani temp x n-fixnum-tag-bits)
  (inst srani temp2 y n-fixnum-tag-bits)
  (inst sub temp2 temp temp2)
  (with-fixed-allocation (res flag temp bignum-widetag (1+ bignum-digits-offset))
    (storew temp2 res bignum-digits-offset other-pointer-lowtag))
  (lisp-return lra :mtlr nil)

  DO-STATIC-FUN (tail-call-fallback-fun two-arg--)

  DONE
  (move res temp))



;;;; Multiplication


(define-assembly-routine
  (generic-*
   (:cost 50)
   (:return-style :full-call)
   (:translate *)
   (:policy :safe)
   (:save-p t))
  ((:arg x (descriptor-reg any-reg) a0-offset)
   (:arg y (descriptor-reg any-reg) a1-offset)

   (:res res (descriptor-reg any-reg) a0-offset)

   (:temp temp non-descriptor-reg nl0-offset)
   (:temp lo non-descriptor-reg nl1-offset)
   (:temp hi non-descriptor-reg nl2-offset)
   (:temp pa-flag non-descriptor-reg nl3-offset)
   (:temp lip any-reg lip-offset)
   (:temp lra descriptor-reg lra-offset)
   (:temp nargs any-reg nargs-offset)
   (:temp ocfp any-reg ocfp-offset))

  (maybe-call-static-fun)
  (inst srani temp x n-fixnum-tag-bits) ; Remove the tag from X
  (clear-xer)
  (inst #-64-bit mullwo. #+64-bit mulldo. lo y temp)
  (inst bns DONE)

  ;; Compute upper bits of the double-precision product.
  (inst #-64-bit mulhw #+64-bit mulhd hi y temp)
  ;; Perform double-precision right shift of hi:lo by n-fixnum-tag-bits.
  (inst slni temp hi (- n-word-bits n-fixnum-tag-bits))
  (inst srani hi hi n-fixnum-tag-bits)
  (inst srni lo lo n-fixnum-tag-bits)
  (inst or lo temp lo)
  ;; Determine whether 'hi' is just the extension of lo's sign bit.
  (inst srani temp lo (1- n-word-bits)) ; temp <- replicas of sign bit
  (inst cmpn hi temp)
  (inst bne TWO-WORD-BIGNUM)
  ;; one word bignum
  (with-fixed-allocation (res pa-flag temp bignum-widetag (1+ bignum-digits-offset))
    (storew lo res bignum-digits-offset other-pointer-lowtag))
  (lisp-return lra :mtlr nil)
  TWO-WORD-BIGNUM
  (with-fixed-allocation (res pa-flag temp bignum-widetag (+ bignum-digits-offset 2))
    (storew lo res bignum-digits-offset other-pointer-lowtag)
    (storew hi res (1+ bignum-digits-offset) other-pointer-lowtag))
  (lisp-return lra :mtlr nil)

  DO-STATIC-FUN (tail-call-fallback-fun two-arg-*)

  DONE
  (move res lo))

;;;; Comparison
(macrolet
    ((define-cond-assem-rtn (name translate static-fn cond isel)
       (declare (ignorable cond isel))
       `(define-assembly-routine
          (,name
           (:cost 10)
           (:return-style :full-call)
           (:policy :safe)
           (:translate ,translate)
           (:save-p t))
          ((:arg x (descriptor-reg any-reg) a0-offset)
           (:arg y (descriptor-reg any-reg) a1-offset)

           (:res res descriptor-reg a0-offset)

           (:temp lip any-reg lip-offset)
           (:temp nargs any-reg nargs-offset)
           (:temp ocfp any-reg ocfp-offset))

          (inst or nargs x y) ; (x|y) tag is 0 if both are fixnums
          (inst andi. nargs nargs fixnum-tag-mask)
          (inst beq FIXNUM)

          (tail-call-fallback-fun ,static-fn)

          FIXNUM
          (inst cmpn x y) ; RES and X are the same register, so do this first
          (load-symbol res t)
          #-64-bit (inst b? ,cond DONE)
          #-64-bit (inst mr res null-tn)
          #+64-bit (inst isel res ,@isel)
          DONE)))

  (define-cond-assem-rtn generic-= = two-arg-=    :eq (res null-tn :eq))
  (define-cond-assem-rtn generic-< < two-arg-<    :lt (res null-tn :lt))
  (define-cond-assem-rtn generic-<= <= two-arg-<= :le (null-tn res :gt))
  (define-cond-assem-rtn generic-> > two-arg->    :gt (res null-tn :gt))
  (define-cond-assem-rtn generic->= >= two-arg->= :ge (null-tn res :lt)))

(define-assembly-routine (generic-eql
                          (:cost 10)
                          (:return-style :full-call)
                          (:policy :safe)
                          (:translate eql)
                          (:save-p t))
                         ((:arg x (descriptor-reg any-reg) a0-offset)
                          (:arg y (descriptor-reg any-reg) a1-offset)

                          (:res res descriptor-reg a0-offset)

                          (:temp lra descriptor-reg lra-offset)
                          (:temp lip any-reg lip-offset)
                          (:temp nargs any-reg nargs-offset)
                          (:temp ocfp any-reg ocfp-offset))
  (inst cmpn :cr1 x y)
  (inst and nargs x y) ; (x&y) tag is 0 if at least one is fixnum
  (inst andi. nargs nargs fixnum-tag-mask)
  (inst beq :cr1 RETURN-T)
  (inst beq RETURN-NIL)
  (tail-call-fallback-fun eql)

  RETURN-NIL
  (inst mr res null-tn)
  (lisp-return lra :mtlr nil)

  RETURN-T
  (load-symbol res t))
