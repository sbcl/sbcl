;;;; Undefined-function and closure trampoline definitions

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-VM")

(define-assembly-routine (memory-fault-trap (:return-style :none)) ()
  (inst break memory-fault-emulation-trap))

(define-assembly-routine
    (undefined-tramp (:return-style :none))
    ()
  (inst pop (make-ea :dword :base ebp-tn :disp 4))
  (error-call nil 'undefined-fun-error
              ;; We can't just use EAX-TN because the SC is wrong.
              (make-random-tn (sc-or-lose 'descriptor-reg) eax-offset)))

(define-assembly-routine
    (closure-tramp (:return-style :none))
    ()
  (loadw eax-tn eax-tn fdefn-fun-slot other-pointer-lowtag)
  (inst jmp (object-slot-ea eax-tn closure-fun-slot fun-pointer-lowtag)))

(define-assembly-routine
    (funcallable-instance-tramp (:return-style :none))
    ()
  (loadw eax-tn eax-tn funcallable-instance-function-slot fun-pointer-lowtag)
  (inst jmp (object-slot-ea eax-tn closure-fun-slot fun-pointer-lowtag)))

(defun save-c-registers (&optional switch-stack)
  (inst push ebp-tn)
  (inst mov ebp-tn esp-tn)
  (inst lea edx-tn (make-ea :dword :base ebp-tn :disp 8))
  (when switch-stack
    (loadw ecx-tn edx-tn 3)
    (loadw esp-tn ecx-tn thread-control-stack-end-slot))
  (inst push ebx-tn)
  (inst push esi-tn)
  (inst push edi-tn))

(defun return-to-c (&optional callback)
  (when callback                        ; see CALLBACK-EXIT-CODE
    (assemble ()
      (inst shr ecx-tn 1)
      (inst jmp :c FLOAT)
      (inst fstp fr0-tn)
      FLOAT)
    (loadw ebx-tn ebp-tn 1)
    (inst lea ecx-tn (make-ea :dword :base ebp-tn :index ecx-tn :scale 4 :disp 4))
    (storew ebx-tn ecx-tn))
  (inst pop edi-tn)
  (inst pop esi-tn)
  (inst pop ebx-tn)
  (inst mov esp-tn ebp-tn)
  (inst pop ebp-tn)
  (when callback
    (inst mov esp-tn ecx-tn))
  (inst ret))

(defun load-current-thread (label)
  (declare (ignorable label))
  #+sb-thread
  (progn
    #+(and gcc-tls linux)
    (progn
      (load-symbol-value ecx-tn current-thread-offset)
      (inst mov ecx-tn (make-ea :dword :base ecx-tn) :gs))
    #+win32
    (inst mov ecx-tn (make-ea :dword :disp +win32-tib-arbitrary-field-offset+) :fs)
    #-(or (and gcc-tls linux) win32)
    (progn
      (inst push eax-tn)
      (inst push edx-tn)
      (inst push ecx-tn)                ; for the alignment
      (inst call (make-fixup "find_lisp_thread" :foreign)) ; also sets FS
      (inst mov ecx-tn eax-tn)
      (inst pop edx-tn)
      (inst pop edx-tn)
      (inst pop eax-tn))
    (inst test ecx-tn ecx-tn)
    (inst jmp :z label)))

#+sb-safepoint
(progn
  (defun load-thread-base (reg)
    (inst mov reg (make-ea :dword :disp #+win32 +win32-tib-arbitrary-field-offset+
                                        #-win32 (ash thread-this-slot word-shift))
          :fs))
  ;; The page before the thread, where the stack pointer is while C runs
  (defun saved-csp-ea (thread)
    (make-ea :dword :base thread :disp (- n-word-bytes))))

;;; Call the function in EAX, or the callback at offset EAX.
(defun call-lisp (&optional callback)
  (let ((state-size (if callback 4 108))
        (state (make-ea :dword :base esp-tn))
        #+win32 (seh-chain (make-ea :dword :disp 0)))
    #+sb-safepoint
    (progn
      (load-thread-base ebx-tn)
      (inst push (saved-csp-ea ebx-tn))
      (inst mov (saved-csp-ea ebx-tn) 0))
    ;; When C calls a callback, there is nothing on the x87 stack.
    (cond (callback
           (inst sub esp-tn state-size)
           (inst fnstcw state))
          (t
           (inst byte #x9b)             ; FWAIT, to get pending exceptions
           (inst sub esp-tn state-size)
           (inst fsave state)))
    (inst movzx ebx-tn (make-ea :word :base esp-tn))
    (inst and ebx-tn #xfffff2ff)        ; round to nearest
    (inst or ebx-tn #x200)              ; 53-bit precision
    (inst push ebx-tn)
    (inst fldcw state)
    (inst pop ebx-tn)
    (dotimes (i 8)                      ; Lisp code wants no empty registers
      (inst fldz))
    #+win32
    (progn
      (load-binding-stack-pointer ebx-tn)
      (inst push ebx-tn)
      (inst push (make-ea :dword :disp (make-fixup "exception_handler_wrapper"
                                                   :foreign-dataref)))
      (inst push seh-chain :fs)
      (inst mov seh-chain esp-tn :fs))
    (inst push ebp-tn)                  ; dummy for the return address
    (inst push ebp-tn)
    (inst mov ebp-tn esp-tn)
    (inst sub esp-tn 4)                 ; the frame has at least 3 slots
    (when callback
      (load-symbol-value ebx-tn sb-alien::*alien-callback-functions*)
      (inst mov eax-tn (make-ea :dword :base ebx-tn :index eax-tn)))
    (inst call (object-slot-ea eax-tn closure-fun-slot fun-pointer-lowtag))
    (unless callback                    ; drop multiple values
      (assemble ()
        (inst jmp :nc SINGLE-VALUE)
        (inst mov esp-tn ebx-tn)
        SINGLE-VALUE)
      (inst mov eax-tn edx-tn))
    #+win32
    (progn
      (inst mov esp-tn seh-chain :fs)
      (loadw ebx-tn esp-tn)
      (inst mov seh-chain ebx-tn :fs)
      (inst add esp-tn 12))
    (cond (callback
           (dolist (tn (list fr1-tn fr2-tn fr3-tn fr4-tn fr5-tn fr6-tn fr7-tn))
             (inst ffree tn))
           (inst fldcw state))
          (t
           (inst frstor state)))
    (inst add esp-tn state-size)
    #+sb-safepoint
    (progn
      (load-thread-base ebx-tn)
      (inst pop (saved-csp-ea ebx-tn)))))

;;; EDX = the address of the function, the address of a vector of up to 3
;;; arguments, and how many
(defun load-function-arguments ()
  (loadw eax-tn edx-tn 0)
  (loadw ebx-tn edx-tn 1)
  (loadw ecx-tn edx-tn 2)
  (dolist (tn *register-arg-tns*)
    (inst xor tn tn))
  (assemble ()
    (loop for tn in *register-arg-tns*
          for i from 0
          do (inst cmp ecx-tn i)
             (inst jmp :le CALL)
             (loadw tn ebx-tn i))
    CALL)
  (inst shl ecx-tn n-fixnum-tag-bits))

;;; EDX = the address of the frame's address
(defun load-callback-registers ()
  (loadw ebx-tn edx-tn)
  (inst push ebx-tn)
  (loadw eax-tn ebx-tn 0)
  (loadw edx-tn ebx-tn 1))

(defun store-callback-registers ()
  (inst pop ebx-tn)
  (storew eax-tn ebx-tn 0)
  (storew edx-tn ebx-tn 1)
  (storew ecx-tn ebx-tn 2)
  (inst fstpl (make-ea :dword :base ebx-tn :disp 12)))

(defun call-with-callback-registers (name)
  (inst sub esp-tn 28)
  (storew eax-tn esp-tn 1)
  (storew edx-tn esp-tn 2)
  (inst lea eax-tn (make-ea :dword :base esp-tn :disp 4))
  (storew eax-tn esp-tn)
  (inst call (make-fixup name :foreign))
  (loadw eax-tn esp-tn 1)
  (loadw edx-tn esp-tn 2)
  (loadw ecx-tn esp-tn 3)
  (inst fldl (make-ea :dword :base esp-tn :disp 16))
  (inst add esp-tn 28))

;;; Call the C function in EAX with the arguments on the stack. CALL-OUT has the
;;; same inline.
;;;
;;; The return address has to be off the stack for that, but with safepoints the
;;; GC must see it, so the VOP passes the address of a stack slot in EDI.
;;; While the thread has its stack pointer in the CSP page, the GC doesn't wait
;;; for it. Access to that page traps if it returns to Lisp in the meantime.
(define-assembly-routine (call-into-c (:return-style :none) (:align 4)) ()
  (inst pop ebx-tn)                     ; C preserves this
  (dotimes (i 8)                        ; C wants the x87 stack to be empty
    (inst fstp fr0-tn))
  (inst cld)
  #+sb-safepoint
  (progn
    (storew ebx-tn edi-tn)
    (load-thread-base edi-tn)
    (inst mov (saved-csp-ea edi-tn) esp-tn))
  (inst call eax-tn)
  #+sb-safepoint
  (progn
    (inst xor ecx-tn ecx-tn)
    (inst mov (saved-csp-ea edi-tn) ecx-tn))
  (inst mov ecx-tn eax-tn)
  (inst fxam)                           ; Is there a floating-point result?
  (inst fnstsw)
  (inst and eax-tn #x4500)
  (inst cmp eax-tn #x4100)
  (inst jmp :ne FLOAT)
  (dotimes (i 8)                        ; Lisp code wants no empty registers
    (inst fldz))
  (inst mov eax-tn ecx-tn)
  (inst jmp ebx-tn)
  FLOAT
  (dotimes (i 7)
    (inst fldz))
  (inst fxch fr7-tn)
  (inst jmp ebx-tn))

;;; C calls this to run what a pseudo-atomic section has deferred.
(define-assembly-routine do-pending-interrupt ()
  (inst break pending-interrupt-trap))

;;; Call a Lisp function.
(define-assembly-routine (post-signal-tramp (:return-style :none)) ()
  (inst pushf)
  (inst pusha)
  (loadw eax-tn ebp-tn -1)
  (inst sub esp-tn 4)
  (inst and esp-tn -16)
  (storew eax-tn esp-tn)
  (inst call (make-fixup "funcall0" :foreign))
  (inst lea esp-tn (make-ea :dword :base ebp-tn :disp (* -10 n-word-bytes)))
  (inst popa)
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

;;; Clear the unused part of the control stack down to the address that is the
;;; argument, the end of the guard page. C can't do this, since it doesn't know
;;; where its own frame ends.
(define-assembly-routine (arch-scrub-control-stack (:return-style :none)) ()
  (let ((limit edx-tn)
        (word (make-ea :dword :base eax-tn)))
    (flet ((next-word ()                ; :Z if that is on another page
             (inst test eax-tn #xfff)
             (inst lea eax-tn (make-ea :dword :base eax-tn :disp -4))))
      (assemble ()
        (loadw limit esp-tn 1)
        (inst lea eax-tn (make-ea :dword :base esp-tn :disp -4))
        (inst cmp eax-tn limit)
        (inst jmp :b DONE)
        ;; Clear the rest of the page.
        CLEAR
        (inst mov word 0)
        (next-word)
        (inst jmp :nz CLEAR)
        (inst cmp eax-tn limit)
        (inst jmp :b DONE)
        ;; Continue if there is something on the next page.
        CHECK
        (inst cmp word 0)
        (inst jmp :nz CLEAR)
        (next-word)
        (inst jmp :nz CHECK)
        DONE
        (inst ret)))))

;;; Call a C function with one argument, on another stack. The arguments are that
;;; argument, the function and the end of the stack.
#+os-thread-stack
(define-assembly-routine (funcall1-switching-stack (:return-style :none)) ()
  (inst push ebp-tn)
  (inst mov ebp-tn esp-tn)
  (loadw eax-tn ebp-tn 2)
  (loadw edx-tn ebp-tn 3)
  (loadw esp-tn ebp-tn 4)
  (inst sub esp-tn 12)                  ; for the alignment
  (inst push eax-tn)
  (inst call edx-tn)
  (inst leave)
  (inst ret))
