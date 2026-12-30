;;;; predicate VOPs for the ARM VM

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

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
  (:generator 0
    (let ((flags (conditional-flags-flags flags)))
      (aver (null (rest flags)))
      (inst b
            (if not-p
                (negate-condition (first flags))
                (first flags))
            dest))))

(defun convert-conditional-move-p (dst-tn)
  (declare (ignore dst-tn))
  nil)


;;;; Conditional VOPs:

(define-vop (if-eq)
  (:args (x :scs (any-reg descriptor-reg null))
         (y :scs (any-reg descriptor-reg null)))
  (:conditional)
  (:info target not-p)
  (:translate eq)
  (:generator 6
    (inst cmp
          (sc-case x
            (null null-tn)  ;; FIXME: should it really be like that?
            (t x))
          (sc-case y
            (null null-tn)
            (t y)))
    (inst b (if not-p :ne :eq) target)))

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

;;; Only handle t and nil coming from ir2-convert-conditional-result
(define-vop (move-if/t)
  (:args (then)
         (else))
  (:results (res :scs (descriptor-reg any-reg)))
  (:info flags)
  (:generator 0
    (aver (and (eq (tn-value then) t) (eq (tn-value else) nil)))
    (let* ((flags (conditional-flags-flags flags))
           (not-p (eq (first flags) 'not))
           (flag (if not-p
                     (cadr flags)
                     (negate-condition (car flags)))))
      (load-symbol res t)
      (inst mov flag res nil-value))
    done))

(define-vop (move-conditional-result)
  (:results (res :scs (descriptor-reg)))
  (:info true)
  (:generator 1
    (move res null-tn)
    (inst b done)
    (emit-label true)
    (load-symbol res t)
    done))
