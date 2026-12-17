;;;; This file contains definitions of VOPs used as internal markers by
;;;; the compiler. Since they don't emit any code, they should be
;;;; portable.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

;;; This notes the place at which the environment is properly
;;; initialized, for debug-info purposes.
(define-vop (note-environment-start)
  (:info start-lab)
  (:vop-var vop)
  (:save-p :compute-only)
  (:generator 0
    (emit-label start-lab)
    (note-debug-location vop start-lab :non-local-entry)))

;;; Call a move function. Used for register save/restore and spilling.
(define-vop (move-operand)
  (:args (x))
  (:results (y))
  (:info name)
  (:vop-var vop)
  (:generator 0
    (funcall (symbol-function name) vop x y)))

;;; Read X so that its value stays live for the debugger.
(define-vop (keep-live)
  (:translate %keep-live)
  (:args (x))
  (:ignore x)
  (:arg-types *)
  (:generator 0))

;;; Satisfy lifetime analysis for a +KEYWORD-POISON+ argument without emitting
;;; any move. Safe on both conservative-GC and precise-GC backends:
;;; descriptor-reg and control-stack locations already hold valid descriptors
;;; (or zero) on precise backends. Exclude ANY-REG on precise backends because
;;; it includes non-descriptor registers that could spill to CONTROL-STACK.
(define-vop (poisoning-move)
  (:results (y :scs (#+(or x86 x86-64) sb-vm::any-reg
                     sb-vm::descriptor-reg sb-vm::control-stack)
               :load-if nil))
  (:ignore y)
  (:generator 1))

;;; Emit a label for sub-block (or sub-node) reference.
(define-vop (emit-label)
  (:info the-label)
  (:vop-var vop)
  (:generator 0
     (emit-label the-label)))

#+sb-safepoint
(define-vop (sb-vm::insert-safepoint)
  (:translate sb-kernel::gc-safepoint)
  (:generator 0
    (sb-vm::emit-safepoint)))

#-x86-64 (define-vop (fixed-alloc-to-stack fixed-alloc))

;;; x86-64 defines this vop for real
#-x86-64 (define-vop (end-pseudo-atomic) (:generator 1))

;;; SPLAT is always a no-op for architectures other than x86-64
;;; because:
;;; - the heap is zero-filled, and only value that can be
;;;   splatted is zero which would be redundant.
;;; - stack-allocation vops for precise GC have to zero-fill at the
;;;   time of allocation, while inside the pseudo-atomic,
;;;   so zero-filling would be redundant.
;;; Those architectures which require the initializing inside the
;;; pseudo-atomic would benefit from a way to advise the allocator
;;; to fill with a non-default value.
#-x86-64
(define-source-transform sb-vm::splat (vector n value)
  `(prog1 ,vector ,n ,value))
