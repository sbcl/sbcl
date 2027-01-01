;;;; Undefined-function and closure trampoline definitions

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-VM")

;;; This is _not_ conditioned on #+win32 so that there is one less distinction
;;; in x86-64-arch.c - ok, so it wastes a few words on #+unix.
(define-assembly-routine (seh-trampoline (:return-style :none)) ()
  (inst pop r15-tn)      ; \
  (inst call rbx-tn)     ;  \ __ exactly 8 bytes
  (inst push r15-tn)     ;  /
  (inst ret) (inst nop)  ; /
  ;; Caution: SORT-INLINE-CONSTANTS rearranges constants by size, putting larger ones first.
  ;; We rely on it here! For this to work, no other asm routine may have unboxed data.
  ;; If that becomes a problem, this could reserve one :HWORD instead, but that overaligns,
  ;; causing 3 extra words of padding to be inserted.
  (inst jmp (register-inline-constant :qword -1))
  (register-inline-constant :oword -1)) ; for effect

(define-assembly-routine (memory-fault-trap (:return-style :none)) ()
  (inst break memory-fault-emulation-trap))

;;; The SYNCHRONOUS-TRAP routine has nearly the same effect as executing INT3
;;; but is more friendly to gdb. There may be some subtle bugs with regard to
;;; blocking/unblocking of async signals which arrive nearly around the same
;;; time as a synchronous trap.
;;; Partal avoidance will use a call for handle-pending-interrupt after a
;;; pseudo-atomic sequence, and will emit trapping instructions for TYPE-ERROR
;;; and other traps.
;;; For either feature, use at your own risk.
#+(or sw-int-avoidance partial-sw-int-avoidance) ; "software interrupt avoidance"
(define-assembly-routine (synchronous-trap) ()
  (inst pushf)
  (inst push rbp-tn)
  (inst mov rbp-tn rsp-tn)
  (inst and rsp-tn (- 32))
  ;; Arrange in the utterly confusing order that a linux signal context has them
  ;; so that we can memcpy() into a context. Push RBX twice to maintain alignment.
  ;; This enum is usually in "/usr/include/x86_64-linux-gnu/sys/ucontext.h"
  (regs-pushlist rsp rcx rax rdx rbx rbx rsi rdi r15 r14 r13 r12 r11 r10 r9 r8)
  ;;                                 ^^^ technically this is the slot for RBP

  (do ((i 15 (1- i))) ((< i 0))
    (when (member i '(15 11 7 3)) (inst sub rsp-tn (* 4 32))) ; 4 32-byte regs
    (inst vmovaps (ea (* (mod i 4) 32) rsp-tn) (sb-x86-64-asm::get-fpr :ymm i)))

  (call-c "synchronous_trap" rsp-tn (addressof (ea 24 rbp-tn)))

  (dotimes (i 16)
    (inst vmovaps (sb-x86-64-asm::get-fpr :ymm i) (ea (* (mod i 4) 32) rsp-tn))
    (when (member i '(15 11 7 3)) (inst add rsp-tn (* 4 32)))) ; 4 32-byte regs

  (regs-poplist rcx rax rdx rbx rbx rsi rdi r15 r14 r13 r12 r11 r10 r9 r8)
  (inst leave)
  (inst popf))

(macrolet ((do-fprs (operation regset &aux (displacement 0))
             ;; The YMM case could be removed now I suppose, since we use XSAVE + XRSTOR
             (multiple-value-bind (mnemonic fpr-align)
                 (ecase regset
                   (:xmm (values 'movaps 16))
                   (:ymm (values 'vmovaps 32)))
               (collect ((insts))
                 ;; RAX as the base register encodes shorter than RSP in an EA.
                 (insts '(inst lea rax-tn (ea 8 rsp-tn)))
                 (dotimes (regno 16 `(progn ,@(insts)))
                   (when (>= displacement 128)
                     (insts '(inst add rax-tn 128))
                     (decf displacement 128)) ; EA displacement stays 1-byte this way
                   (let ((fpr `(sb-x86-64-asm::get-fpr ,regset ,regno)))
                     (insts (ecase operation
                              (push `(inst ,mnemonic (ea ,displacement rax-tn) ,fpr))
                              (pop `(inst ,mnemonic ,fpr (ea ,displacement rax-tn))))))
                   (incf displacement fpr-align))))))
  ;; Caller will have allocated 512+64+256 bytes above the stack-pointer
  ;; prior to the CALL. Use that as the save area.
  (define-assembly-routine (fpr-save) ()
    (test-cpu-feature cpu-has-ymm-registers)
    (inst jmp :nz have-ymm)
    (do-fprs push :xmm)
    (inst ret)
    HAVE-YMM
    ;; This routine preserves RDX because when calling from Lisp into C on #+win32
    ;; where the 2nd ABI-specified arg-passing register is RDX, it might be an outgoing
    ;; argument that we have not stashed away safely yet.
    (inst push rdx-tn)
    (zeroize rdx-tn)
    ;; After PUSH the save area is at RSP+16 with the return-PC at [RSP+8]
    ;; Zero the header
    (inst lea rax-tn (ea (+ 512 16) rsp-tn))
    (dotimes (i 8)
      (inst mov (ea (ash i word-shift) rax-tn) rdx-tn))
    (inst mov rax-tn 7)
    (inst xsave (ea 16 rsp-tn))
    (inst pop rdx-tn))

  (define-assembly-routine (fpr-restore) ()
    (test-cpu-feature cpu-has-ymm-registers) (inst jmp :nz have-ymm)
    (do-fprs pop :xmm)
    (inst ret)
    HAVE-YMM
    ;; We can freely clobber RDX and RAX because the surrounding code - namely that
    ;; which invoked FPR-RESTORE - will restore all GPRs upon return from this.
    (inst mov rax-tn 7)
    (zeroize rdx-tn)
    (inst xrstor (ea 8 rsp-tn))))

(define-assembly-routine (switch-to-arena (:return-style :raw)) ()
  ;; RSI and RDI are vop temps, so don't bother preserving them
  (with-registers-preserved (c :except (rsi rdi))
    (pseudo-atomic ()
      #-system-tlabs (inst break halt-trap)
      #+system-tlabs (call-c "switch_to_arena" #+win32 rdi-tn #+win32 rsi-tn))))

#+system-tlabs
(define-assembly-routine (handle-arena-request) ()
  ;; we're pseudo-atomic. End it and handle a trap if necessary.
  (emit-end-pseudo-atomic)
  ;; Registers that weren't already spilled by (WITH-REGISTERS-PRESERVED (c) ...)
  ;; (There's no technical reason to push THREAD-TN and NULL-TN. It's purely pragmatic
  ;; in that they should be changeable without adding a bunch of #+/- here)
  (let ((save (list rbx-tn r12-tn r13-tn r14-tn r15-tn)))
    (dolist (reg save) (inst push reg))
    ;; count of bytes or elements (always at RBP+16) into 2nd arg
    (inst mov (second *register-arg-tns*) (ea 16 rbp-tn))
    (call-lisp-fun 'handle-arena-request 2)
    (inst mov rax-tn (first *register-arg-tns*)) ; Lisp result reg into C result reg
    (dolist (reg (reverse save)) (inst pop reg)))
  (emit-begin-pseudo-atomic))

(macrolet ((def-routine-pair (name&options vars &body code)
             `(progn
                (symbol-macrolet ((system-tlab-p 0))
                  (define-assembly-routine ,name&options ,vars ,@code))
                ;; In absence of this feature, don't define extra routines.
                ;; (Don't want to have a way to mess things up)
                #+system-tlabs
                (symbol-macrolet ((system-tlab-p 2))
                  (define-assembly-routine
                      (,(symbolicate "SYS-" (car name&options)) . ,(cdr name&options))

                    ,vars ,@code))))
           (test-arena-exhausted (units)
             (declare (ignorable units))
             ;; UNITS qualfies what the first arg to the handler measures.
             #+system-tlabs
             `(progn (inst test rax-tn rax-tn)
                     (inst jmp :nz SUCCESS)
                     ,(ecase units
                        (:list-elts `(zeroize ,(first *register-arg-tns*)))
                        (:bytes-non-list `(inst mov ,(first *register-arg-tns*) (fixnumize 1)))
                        (:bytes-list `(inst mov ,(first *register-arg-tns*) (fixnumize 2))))
                     (inst call (make-fixup 'handle-arena-request :assembly-routine))
                     ;; if an oversized object which the predicate determined should be allocated
                     ;; then it was in fact already allocated, and its address is in rax.
                     (inst test rax-tn rax-tn)
                     (inst jmp :z RESTART))))

  (def-routine-pair (alloc-tramp) ()
    (with-registers-preserved (c)
      RESTART
      (call-c "alloc" (ea 16 rbp-tn) system-tlab-p)
      (test-arena-exhausted :bytes-non-list)
      SUCCESS
      (inst mov (ea 16 rbp-tn) rax-tn))) ; result onto stack

  (def-routine-pair (list-alloc-tramp) () ; CONS, ACONS, LIST, LIST*
    (with-registers-preserved (c)
      RESTART
      (call-c "alloc_list" (ea 16 rbp-tn) system-tlab-p)
      (test-arena-exhausted :bytes-list)
      SUCCESS
      (inst mov (ea 16 rbp-tn) rax-tn))) ; result onto stack

  (def-routine-pair (listify-&rest (:return-style :none)) ()
    (with-registers-preserved (c)
      RESTART
      (call-c "listify_rest_arg" (ea 16 rbp-tn) (ea 24 rbp-tn) system-tlab-p)
      (test-arena-exhausted :list-elts)
      SUCCESS
      (inst mov (ea 24 rbp-tn) rax-tn)) ; result
    (inst ret 8)) ; pop one argument; the unpopped word now holds the result

  (def-routine-pair (make-list (:return-style :none)) ()
    (with-registers-preserved (c)
      RESTART
      (call-c "make_list" (ea 16 rbp-tn) (ea 24 rbp-tn) system-tlab-p)
      (test-arena-exhausted :list-elts)
      SUCCESS
      (inst mov (ea 24 rbp-tn) rax-tn)) ; result
    (inst ret 8)) ; pop one argument; the unpopped word now holds the result
  )

(define-assembly-routine (alloc-funinstance) ()
  (with-registers-preserved (c)
    (call-c "alloc_funinstance" (ea 16 rbp-tn))
    (inst mov (ea 16 rbp-tn) rax-tn)))

;;; These routines are for the deterministic consing profiler.
;;; The C support routine's argument is the return PC.
(define-assembly-routine (enable-alloc-counter) ()
  (with-registers-preserved (c)
    #+sb-thread
    (pseudo-atomic ()
      (call-c "allocation_tracker_counted" (addressof (ea 8 rbp-tn))))))

(define-assembly-routine (enable-sized-alloc-counter) ()
  (with-registers-preserved (c)
    #+sb-thread
    (pseudo-atomic ()
      (call-c "allocation_tracker_sized" (addressof (ea 8 rbp-tn))))))

#+(or win32 (not immobile-space))
(define-assembly-routine
    (undefined-alien-tramp (:return-style :none))
    ()
  (error-call nil 'undefined-alien-fun-error rbx-tn))

#+(and immobile-space (not win32))
(define-assembly-routine
    (undefined-alien-tramp (:return-style :none))
    ()
  ;; This routine computes into RBX the address of the linkage table entry that was called,
  ;; corresponding to the undefined alien function.
  (inst push rax-tn)
  ;; load RAX with the PC after the call site
  (inst mov rax-tn (ea 8 rsp-tn))
  ;; The CALL takes one of 3 shapes. Only the first has #xE8 at next PC - 5.
  ;;  * CALL rel32                                  | from immobile code
  ;;  * MOV EBX, imm32 / ADD EBX, [tbl] / CALL RBX  | from dynamic space
  ;;  * multibyte-nop / CALL rbx                    | anonymous call
  (inst cmp :byte (ea -5 rax-tn) #xE8)
  (inst jmp :ne TRAP) ; RBX is valid
  ;; load RBX with the signed 32-bit immediate from the call instruction
  (inst movsx '(:dword :qword) rbx-tn (ea -4 rax-tn))
  (inst add rbx-tn rax-tn)
  TRAP
  (inst pop rax-tn)
  (error-call nil 'undefined-alien-fun-error rbx-tn))

#+debug-gc-barriers
(define-assembly-routine (check-barrier (:return-style :none)) ()
  (inst push rax-tn)
  (inst mov rax-tn (ea 16 rsp-tn))
  (inst not rax-tn)
  (inst test :byte rax-tn 3)
  (inst pop rax-tn)
  (inst jmp :e check)
  (inst ret 24)
  check
  (with-registers-preserved (c :except fp) ;; shouldn't have any fp operations
    (call-c "check_barrier" (ea 16 rbp-tn) (ea 24 rbp-tn) (ea 32 rbp-tn)))
  (inst ret 24))

;;; Perform a store to code, updating the GC card mark bit.
;;; This has two additional complications beyond the ordinary
;;; generational barrier:
;;; 1. immobile code uses its own card table which maps linearly
;;;    with the page index, unlike the dynamic space card table
;;;    that has a different way of computing a card address.
;;; 2. code objects are so seldom written that it behooves us to
;;;    track within each object whether it has been written,
;;;    thereby avoiding scanning of unwritten objects.
;;;    This is especially important for immobile space where
;;;    it is likely that new code will be co-located on a page
;;;    with old code due to the non-moving allocator.
(define-assembly-routine (code-header-set (:return-style :none)) ()
  ;; stack: ret-pc, object, index, value-to-store
  (symbol-macrolet ((object (ea 8 rsp-tn))
                    (word-index (ea 16 rsp-tn))
                    (newval (ea 24 rsp-tn))
                    ;; these are declared as vop temporaries
                    (rax rax-tn)
                    (rdx rdx-tn)
                    (rdi rdi-tn))
    (pseudo-atomic ()
      #+immobile-space
      (progn
        (inst mov rax object)
        (inst sub rax (static-constant-ea text-space-addr))
        (inst shr rax (1- (integer-length immobile-card-bytes)))
        (inst cmp rax (static-constant-ea text-card-count))
        (inst jmp :ae try-dynamic-space)
        (inst mov rdi (static-constant-ea text-card-marks))
        (inst bts :dword :lock (ea rdi-tn) rax)
        (inst jmp store))
      TRY-DYNAMIC-SPACE
      (inst mov rax object)
      (mark-gc-card rax)
      STORE
      (inst mov rdi object)
      (inst mov rdx word-index)
      (inst mov rax newval)
      ;; set 'written' flag in the code header
      (inst or :byte :lock (ea (- 3 other-pointer-lowtag) rdi) #x40)
      ;; store newval into object
      (inst mov (ea (- other-pointer-lowtag) rdi rdx n-word-bytes) rax)))
  (inst ret 24)) ; remove 3 stack args

#+ultrafutex
(progn
(define-assembly-routine (mutex-wake-waiter (:return-style :raw)) ()
  (with-registers-preserved (lisp)
    (inst call (make-fixup "lispmutex_wake_waiter" :foreign)))) ; no args!

(define-assembly-routine (mutex-unlock (:return-style :raw)) ()
  ;; There are no registers reserved for this asm routine
  (inst push rax-tn)
  (inst mov rax-tn (thread-tls-ea (load-time-tls-offset '*current-mutex*)))
  (inst mov :qword (mutex-slot rax-tn %owner) 0)
  (inst dec :lock :byte (mutex-slot rax-tn state))
  (inst jmp :z uncontended) ; if ZF then previous value was 1, no waiters
  (inst call (make-fixup 'mutex-wake-waiter :assembly-routine))
  uncontended
  (inst pop rax-tn))
) ; end PROGN

(defun callback-regs ()
  (append (list r11-tn r10-tn rax-tn)
          (loop for offset in *c-call-register-arg-offsets*
                collect (make-random-tn (sc-or-lose 'unsigned-reg) offset))
          (loop for offset below 8
                collect (make-random-tn (sc-or-lose 'double-reg) offset))))

(defun store-callback-regs (base)
  (loop for tn in (callback-regs)
        for slot from 0
        do (sc-case tn
             (double-reg (inst movsd (ea (* slot n-word-bytes) base) tn))
             (t (storew tn base slot)))))

(defun load-callback-regs (base)
  (loop for tn in (callback-regs)
        for slot from 0
        do (sc-case tn
             (double-reg (inst movsd tn (ea (* slot n-word-bytes) base)))
             (t (loadw tn base slot)))))

(defun save-c-registers (&optional switch-stack)
  ;; Without unwind info, debuggers look for these two instructions.
  (inst push rbp-tn)
  (inst mov rbp-tn rsp-tn)
  (when switch-stack
    (loadw rsp-tn rcx-tn thread-control-stack-end-slot))
  (regs-pushlist rbx r12 r13 r14 r15)
  #+win32
  (progn
    (regs-pushlist rdi rsi)
    (inst sub rsp-tn 168)
    (loop for offset from 6 to 15
          for disp from 0 by 16
          do (inst movups (ea disp rsp-tn)
                   (make-random-tn (sc-or-lose 'double-reg) offset))))
  (inst lea r10-tn (ea (+ 16 #+win32 32) rbp-tn)) ; past the space for registers
  (inst mov null-tn (rip-relative-ea (make-fixup "gc_card_mark" :foreign-dataref)))
  (inst mov null-tn (ea null-tn))
  (inst sub null-tn nil-cardtable-disp))

(defun return-to-c (&optional callback)
  (declare (ignore callback))
  #+win32
  (progn
    (loop for offset from 6 to 15
          for disp from 0 by 16
          do (inst movups (make-random-tn (sc-or-lose 'double-reg) offset)
                   (ea disp rsp-tn)))
    (inst add rsp-tn 168)
    (regs-poplist rdi rsi))
  (regs-poplist rbx r12 r13 r14 r15)
  (inst leave)
  (inst ret))

(defun call-with-callback-registers (name &optional result)
  (inst sub rsp-tn 136)
  (store-callback-regs rsp-tn)
  (inst mov rbx-tn rsp-tn)
  (inst mov #-win32 rdi-tn #+win32 rcx-tn rsp-tn)
  #+win32 (inst sub rsp-tn 40)          ; space for C to save its arguments
  (inst call (make-fixup name :foreign))
  (when result
    (inst mov result rax-tn))
  (load-callback-regs rbx-tn)
  (inst lea rsp-tn (ea 136 rbx-tn)))

(defun load-current-thread (label)
  (declare (ignorable label))
  #-sb-thread
  (progn
    (inst mov thread-tn (rip-relative-ea (make-fixup "all_threads" :foreign-dataref)))
    (inst mov thread-tn (ea thread-tn)))
  #+sb-thread
  (progn
    #+(and gcc-tls (not openbsd))
    (progn
      (inst mov rax-tn (static-symbol-value-ea 'current-thread-offset))
      (inst mov thread-tn (ea #-darwin :fs #+darwin :gs rax-tn)))
    #-(and gcc-tls (not openbsd))
    (call-with-callback-registers "find_lisp_thread" thread-tn)
    (inst test thread-tn thread-tn)
    (inst jmp :z label)))

;;; Call the function in RAX, or the callback at offset R11.
(defun call-lisp (&optional callback)
  #+(or sb-safepoint nonstop-foreign-call)
  (assemble ()
    (inst push (thread-slot-ea thread-saved-csp-offset))
    (inst cmp :qword (ea rsp-tn) 0)
    (inst jmp :e IN-LISP)
    (inst mov :qword (thread-slot-ea thread-saved-csp-offset) 0)
    IN-LISP)
  (inst push rbp-tn)                    ; dummy for the return address
  (inst push rbp-tn)
  (inst mov rbp-tn rsp-tn)
  (when callback
    (inst mov rax-tn (static-symbol-value-ea 'sb-alien::*alien-callback-functions*))
    (inst mov rax-tn (ea rax-tn r11-tn)))
  (inst call (object-slot-ea rax-tn closure-fun-slot fun-pointer-lowtag))
  (unless callback
    #-tls-based-mv-return               ; drop multiple values
    (inst cmov :c rsp-tn rbx-tn)
    (inst mov rax-tn (first *register-arg-tns*)))
  #+(or sb-safepoint nonstop-foreign-call)
  (assemble ()
    (inst pop rbx-tn)
    (inst test rbx-tn rbx-tn)
    (inst jmp :z IN-LISP)
    (inst mov (thread-slot-ea thread-saved-csp-offset) rbx-tn)
    IN-LISP))

;;; RDI = function, RSI = vector of up to 3 arguments, EDX = how many, RCX = thread
(defun load-function-arguments ()
  (inst mov thread-tn rcx-tn)
  (inst mov rax-tn rdi-tn)
  (inst mov rbx-tn rsi-tn)
  (inst mov :dword rcx-tn rdx-tn)
  (mapc #'zeroize *register-arg-tns*)
  (assemble ()
    (loop for tn in *register-arg-tns*
          for i from 0
          do (inst cmp rcx-tn i)
             (inst jmp :le CALL)
             (loadw tn rbx-tn i))
    CALL)
  (inst shl rcx-tn n-fixnum-tag-bits))

;;; RDI = frame, RSI = thread
(defun load-callback-registers ()
  (inst push rdi-tn)
  (inst mov thread-tn rsi-tn)
  (inst mov rbx-tn rdi-tn)
  (load-callback-regs rbx-tn))

(defun store-callback-registers ()
  (inst pop rbx-tn)
  (store-callback-regs rbx-tn))

;;; C calls this to run what a pseudo-atomic section has deferred.
(define-assembly-routine do-pending-interrupt ()
  (inst break pending-interrupt-trap))

;;; Call a Lisp function.
(define-assembly-routine (post-signal-tramp (:return-style :none)) ()
  (inst pushf)
  (regs-pushlist rax rcx rdx rbx rsi rdi r8 r9 r10 r11 r12 r13 r14 r15)
  (inst and rsp-tn -16)
  (call-c "funcall0" (ea (- n-word-bytes) rbp-tn))
  (inst lea rsp-tn (ea (* -16 n-word-bytes) rbp-tn))
  (regs-poplist rax rcx rdx rbx rsi rdi r8 r9 r10 r11 r12 r13 r14 r15)
  (inst popf)
  (inst leave)
  (inst ret))

;;; The handler of these traps runs on the control stack.
#+(and sb-safepoint (not win32))
(macrolet ((def (name trap)
             `(define-assembly-routine (,name (:return-style :none)) ()
                (inst break ,trap)
                (inst leave)
                (inst ret))))
  (def global-safepoint-tramp global-safepoint-trap)
  (def csp-safepoint-tramp csp-safepoint-trap))

;;; Clear the unused part of the control stack down to the address in RDI, the
;;; end of the guard page. C can't do this, since it doesn't know where its own
;;; frame ends.
(define-assembly-routine (arch-scrub-control-stack (:return-style :none)) ()
  (let ((limit r9-tn)
        (xmm0 (make-random-tn (sc-or-lose 'double-reg) 0)))
    (flet ((c-variable-ea (name)
             (inst mov rax-tn (rip-relative-ea (make-fixup name :foreign-dataref)))
             (ea rax-tn)))
      (assemble ()
        ;; A margin of 64 bytes, so that the loads below don't touch the guard page
        (inst lea limit (ea 64 rdi-tn))
        (inst cmp :dword (c-variable-ea "aggressive_scrub_control_stack") 0)
        (inst jmp :nz HIT-BOTTOM)
        ;; Align to a cache line, so that the loads of an iteration are all in one.
        (inst mov rdi-tn rsp-tn)
        (inst and rdi-tn -64)
        (inst cmp rdi-tn limit)
        (inst jmp :be HIT-BOTTOM)
        (inst test :dword (c-variable-ea "cpuid_fn1_ecx") (ash 1 19)) ; SSE4.1
        (inst jmp :nz PROBE-SSE)
        ;; First look for where to stop, then clear all of that at once.
        ;; 1. The only possible downside is that there is a tiny chance the OS
        ;;    could evict a certain page between looking at it and clearing it.
        ;; 2. Looking at every byte just to write over it would waste bus cycles.
        ;;    Sampling is good enough.
        ;; 3. There's no reason to operate on 4k at a time. That granularity
        ;;    has nothing to do with anything about how the stack is used.
        PROBE
        (inst mov rax-tn (ea -64 rdi-tn))
        (loop for disp from -56 to -8 by 8
              do (inst or rax-tn (ea disp rdi-tn)))
        (inst jmp :z FOUND-CLEAR)
        (inst sub rdi-tn 1024)
        (inst cmp rdi-tn limit)
        (inst jmp :a PROBE)
        (inst jmp HIT-BOTTOM)
        PROBE-SSE
        (inst movdqa xmm0 (ea -64 rdi-tn))
        (loop for disp from -48 to -16 by 16
              do (inst por xmm0 (ea disp rdi-tn)))
        (inst ptest xmm0 xmm0)
        (inst jmp :z FOUND-CLEAR)
        (inst sub rdi-tn 1024)
        (inst cmp rdi-tn limit)
        (inst jmp :a PROBE-SSE)
        HIT-BOTTOM
        (inst lea rdi-tn (ea -64 limit))
        FOUND-CLEAR
        (inst mov rcx-tn rsp-tn)
        (inst sub rcx-tn rdi-tn)
        (inst jmp :be DONE)
        (inst shr rcx-tn word-shift)
        (zeroize rax-tn)
        ;; This needs no memset call:
        ;; 1. Lisp codegen uses it in the SPLAT vops, so we've already decided
        ;;    it's fine.
        ;; 2. Whether or not the CPU has ERMS, this runs as fast as or faster than
        ;;    individual stores. If present, ERMS has the added benefit of
        ;;    effectively doing stores that are equal in bit width to the widest
        ;;    FPR (YMM or ZMM).
        (inst rep)
        (inst stos :qword)
        DONE
        (inst ret)))))

;;; Call a C function with one argument, on another stack. The arguments are that
;;; argument, the function and the end of the stack.
#+os-thread-stack
(define-assembly-routine (funcall1-switching-stack (:return-style :none)) ()
  (inst push rbp-tn)
  (inst mov rbp-tn rsp-tn)
  (inst mov rsp-tn rdx-tn)
  (inst call rsi-tn)
  (inst leave)
  (inst ret))
