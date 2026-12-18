;;;; the machine-specific support routines needed by the file assembler

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-VM")

(defun generate-call-sequence (name style vop options)
  (declare (ignore options))
  (ecase style
    ((:raw :none :full-call-no-return)
     (values
      `((inst li fixup (make-fixup ',name :assembly-routine))
        ,(if (eq style :full-call-no-return)
             '(inst jal fixup)
             '(inst j fixup))
        (inst nop))
      `((:temporary (:sc any-reg) fixup))))
    (:full-call
     (let ((temp (make-symbol "TEMP"))
           (nfp-save (make-symbol "NFP-SAVE"))
           (lra (make-symbol "LRA")))
       (values
        `((let ((lra-label (gen-label))
                (cur-nfp (current-nfp-tn ,vop)))
            (when cur-nfp
              (store-stack-tn ,nfp-save cur-nfp))
            (note-next-instruction ,vop :assembly-call-site)
            (inst li fixup (make-fixup ',name :assembly-routine))
            (inst jal ,lra fixup)
            (inst nop)
            (without-scheduling ()
              (emit-label lra-label)
              (note-this-location ,vop :assembly-return)
              (inst move csp-tn ocfp-tn)
              (inst nop))
            (inst compute-code-from-lra code-tn ,lra lra-label ,temp)
            (when cur-nfp
              (load-stack-tn cur-nfp ,nfp-save))))
        `((:temporary (:scs (non-descriptor-reg) :from (:eval 0) :to (:eval 1)) ,temp)
          (:temporary (:sc descriptor-reg :offset lra-offset :from (:eval 0) :to (:eval 1)) ,lra)
          (:temporary (:scs (control-stack) :offset nfp-save-offset) ,nfp-save)
          (:temporary (:sc any-reg) fixup)
          (:save-p t)))))))

(defun generate-return-sequence (style)
  (ecase style
    (:raw
     `((inst j lip-tn)
       (inst nop)))
    (:full-call
     `((lisp-return (make-random-tn (sc-or-lose 'descriptor-reg) lra-offset)
                    (make-random-tn (sc-or-lose 'descriptor-reg) lip-offset) :offset 2)))
    ((:none :full-call-no-return))))
