;;;
;;; Converted by William Lott.
;;;

(in-package "SB-VM")


;;;; The Branch VOP.

;;; The unconditional branch, emitted when we can't drop through to the desired
;;; destination.  Dest is the continuation we transfer control to.
;;;
(define-vop (branch)
  (:info dest)
  (:generator 5
    (inst b dest)))


;;;; Generic conditional VOPs

;;; The generic conditional branch, emitted immediately after test
;;; VOPs that only set flags.

(define-vop (branch-if)
  (:info dest not-p flags)
  (:ignore dest not-p flags)
  (:generator 0
     (error "BRANCH-IF not yet implemented")))

(define-vop (jump-table)
  (:args (index :scs (signed-reg unsigned-reg any-reg)
                :target offset))
  (:info targets otherwise min max)
  #-64-bit (:temporary (:sc unsigned-reg) temp)
  (:temporary (:sc any-reg :from (:argument 0)) offset)
  (:temporary (:sc any-reg :offset lip-offset) lip)
  (:generator 0
    (let (#+64-bit (temp temp-reg-tn)
          (fixnump (sc-is index any-reg)))
      (flet ((fix (x)
               (if fixnump
                   (fixnumize x)
                   x)))
        (unless (zerop min)
          (let ((start (- (fix min))))
            (cond ((typep start '(signed-byte 16))
                   (inst addi offset index start))
                  (t
                   (inst lr temp start)
                   (inst add offset index temp)))
            (setf index offset)))
        (when otherwise
          (let ((diff (fix (- max min))))
            (cond ((typep diff '(signed-byte 16))
                   (inst cmplni index diff))
                  (t
                   (inst lr temp diff)
                   (inst cmpln index temp))))
          (inst b? :gt otherwise))
        (cond (fixnump
               (let ((s (- word-shift n-fixnum-tag-bits)))
                 (unless (zerop s)
                   (inst slni offset index s)
                   (setf index offset))))
              (t
               (inst slni offset index word-shift)
               (setf index offset)))

        (let ((table-label (register-inline-constant targets :jump-table)))
          (inst addi offset index (make-fixup nil :code-object table-label))
          (inst lnx lip code-tn offset)
          (inst mtctr lip)
          (inst bctr))))))

(defun convert-conditional-move-p (dst-tn)
  (declare (ignore dst-tn))
  nil)


;;;; Conditional VOPs:

(define-vop (if-eq)
  (:args (x :scs (any-reg descriptor-reg #-64-bit zero null))
         (y :scs (any-reg descriptor-reg #-64-bit zero null)))
  (:conditional)
  (:info target not-p)
  (:translate eq)
  (:generator 6
    (inst cmpn x y)
    (inst b? (if not-p :ne :eq) target)))

;;; Compare words without making bignums of them.
(macrolet ((def (eq-name eql-name cost)
             `(define-vop (,eq-name ,eql-name)
                (:translate eq)
                (:variant-cost ,cost))))
  (def if-eq-fixnum eql/fixnum 3)
  (def if-eq-fixnum/c eql-c/fixnum 2)
  (def if-eq-signed if-eql/signed 5)
  (def if-eq-signed/c if-eql-c/signed 4)
  (def if-eq-unsigned if-eql/unsigned 5)
  (def if-eq-unsigned/c if-eql-c/unsigned 4))

(define-vop (move-conditional-result)
  (:results (res :scs (descriptor-reg)))
  (:info true)
  (:generator 1
    (move res null-tn)
    (inst b done)
    (emit-label true)
    (load-symbol res t)
    done))
