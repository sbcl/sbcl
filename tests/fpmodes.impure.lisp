;;;; Floating-point mode interoperability tests.

;;; On x86-64, arch_set_fp_modes() used to mirror MXCSR's sticky exception
;;; flags into the x87 status word via fnstenv/fldenv. Unlike ldmxcsr, which
;;; never traps when loading sticky bits, loading an unmasked exception flag
;;; into the x87 status word sets ES=1 and arms a deferred x87 SIGFPE on the
;;; next waiting x87 instruction.
;;;
;;; On x86-64 Linux, glibc's fegetexcept(), feenableexcept(), and
;;; fedisableexcept() all use waiting FSTCW (FWAIT; FNSTCW). Consequently,
;;; any foreign library trying to defensively query or disable FP traps
;;; would immediately die with a spurious SIGFPE whenever an earlier masked
;;; SSE exception -- or a C math routine setting MXCSR flags without trapping
;;; -- had left a sticky bit set before a subsequent set-floating-point-modes
;;; call. This is not hypothetical; both halves of the problem can be exposed
;;; in float.pure:
;;; When compiling (:LOG2 :NEGATIVE-POWERS-OF-TWO), the type deriver invokes
;;; log2(0.0). Depending on how libm was compiled, "raising" an exception
;;; for this may just set the exception bit and return -infinity, using this
;;; 3-instruction sequence:
;;;    stmxcsr -0xc(%rbp)        ; write the register to memory
;;;    or       $0x4, -0xc(%rbp) ; set the divide-by-zero exception bit (ZE)
;;;    ldmxcsr -0xc(%rbp)        ; read the register from memory
;;; Then, a later test in float.pure executes Lisp code such as:
;;;    (with-float-traps-masked (:underflow :overflow) ...)
;;; which copies the accrued divide-by-zero into the x87 status word,
;;; and also sets the x87 exception-summary bit (ES).
;;; So far, no SIGFPE has occurred, but the trigger is armed:
;;; the next FWAIT -anywhere- will deliver SIGFPE at an instruction
;;; completely unrelated to the code that originally set the ZE bit.
;;; Even the sequence documented as a "no-op" in GET-FLOATING-POINT-MODES:
;;;    (apply #'set-floating-point-modes (get-floating-point-modes))
;;; could arm this deferred trap.
;;;
;;; Clearing the x87 status word and syncing only the control word avoids
;;; spurious x87 traps while keeping x87 exception masks and rounding modes
;;; in sync for fegetexcept() and foreign long-double code. Accrued flags
;;; remain in MXCSR, which both arch_get_fp_modes() and C's fetestexcept()
;;; logically OR with the x87 status word.

(with-test (:name (:fp-modes :glibc-fenv-no-spurious-sigfpe)
            :skipped-on (not (and :x86-64 :linux)))
  (let ((orig (sb-int:get-floating-point-modes)))
    (unwind-protect
         (progn
           (sb-int:set-floating-point-modes :traps nil :accrued-exceptions nil)
           (/ (opaque-identity 1.0d0) (opaque-identity 0.0d0))
           ;; Re-enable :divide-by-zero without clearing :accrued-exceptions.
           (sb-int:set-floating-point-modes :traps '(:divide-by-zero))
           (assert (member :divide-by-zero
                           (getf (sb-int:get-floating-point-modes)
                                 :accrued-exceptions)))
           ;; FE_DIVBYZERO is bit 2 (#x04) on x86-64.
           (when (sb-sys:find-foreign-symbol-address "fegetexcept")
             (assert (eql 4 (sb-alien:alien-funcall
                             (sb-alien:extern-alien
                              "fegetexcept" (function sb-alien:int))))))
           (when (sb-sys:find-foreign-symbol-address "fedisableexcept")
             (assert (eql 4 (sb-alien:alien-funcall
                             (sb-alien:extern-alien
                              "fedisableexcept" (function sb-alien:int sb-alien:int))
                             0))))
           (when (sb-sys:find-foreign-symbol-address "feenableexcept")
             (assert (eql 4 (sb-alien:alien-funcall
                             (sb-alien:extern-alien
                              "feenableexcept" (function sb-alien:int sb-alien:int))
                             0)))))
      (apply #'sb-int:set-floating-point-modes orig))))
