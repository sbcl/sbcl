;;;; the VM definition of predicate VOPs for the Sparc

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")

;;;; the Branch VOP.

;;; The unconditional branch, emitted when we can't drop through to
;;; the desired destination.  Dest is the continuation we transfer
;;; control to.
(define-vop (branch)
  (:info dest)
  (:generator 5
    (inst b dest)
    (inst nop)))


;;;; Generic conditional VOPs

;;; The generic conditional branch, emitted immediately after test
;;; VOPs that only set flags.

(define-vop (branch-if)
  (:info dest not-p flags)
  (:ignore dest not-p flags)
  (:generator 0
     (error "BRANCH-IF not yet implemented")))

(defun convert-conditional-move-p (dst-tn)
  (declare (ignore dst-tn))
  nil)


;;;; conditional VOPs:

(define-vop (if-eq)
  (:args (x :scs (any-reg descriptor-reg zero null))
         (y :scs (any-reg descriptor-reg zero null)))
  (:conditional)
  (:info target not-p)
  (:translate eq)
  (:generator 6
    (inst cmp x y)
    (inst b (if not-p :ne :eq) target)
    (inst nop)))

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
    (inst b done)
    (move res null-tn)
    (emit-label true)
    (load-symbol res t)
    done))
