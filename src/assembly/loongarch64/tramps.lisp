;;;; Undefined-function and closure trampoline definitions

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

(in-package "SB-VM")

(define-fun-tramp undefined-tramp
    ((:temp ra non-descriptor-reg ra-offset))
  ;; Point reg_CODE to the header and tag it as function, since
  ;; the debugger regards a function pointer in reg_CODE which
  ;; doesn't point to a code object as undefined function.
  (inst li code-tn (make-fixup 'undefined-tramp :assembly-routine))
  (storew ocfp-tn cfp-tn ocfp-save-offset)
  (storew ra cfp-tn ra-save-offset)
  (error-call nil 'undefined-fun-error lexenv-tn))

(define-fun-tramp closure-tramp
    ((:temp function descriptor-reg l0-offset)
    (:temp tmp any-reg t7-offset))
  (loadw lexenv-tn lexenv-tn fdefn-fun-slot other-pointer-lowtag)
  (loadw function lexenv-tn closure-fun-slot fun-pointer-lowtag)
  (inst addi.d tmp function (- fun-pointer-lowtag))
  (inst jirl zero-tn tmp (* simple-fun-insts-offset n-word-bytes)))

(define-fun-tramp funcallable-instance-tramp
    ((:temp function descriptor-reg l0-offset)
    (:temp tmp any-reg t7-offset))
  (loadw lexenv-tn lexenv-tn funcallable-instance-function-slot fun-pointer-lowtag)
  (loadw function lexenv-tn closure-fun-slot fun-pointer-lowtag)
  (inst addi.d tmp function (- fun-pointer-lowtag))
  (inst jirl zero-tn tmp (* simple-fun-insts-offset n-word-bytes)))

(defun make-reg-tns (offsets &optional float-offsets)
  (append (mapcar #'make-reg-tn offsets)
          (loop for offset in float-offsets
                collect (make-reg-tn offset 'double-reg))))

(defun regs-size (regs)
  (align-up (loop for reg in regs
                  sum (if (sc-is reg double-reg) 8 n-word-bytes))
            (1+ +number-stack-alignment-mask+)))

(defun save-regs (regs base &aux (offset 0))
  (dolist (reg regs)
    (cond ((sc-is reg double-reg)
           (inst fstore :double reg base offset)
           (incf offset 8))
          (t
           (inst st.d reg base offset)
           (incf offset n-word-bytes)))))

(defun restore-regs (regs base &aux (offset 0))
  (dolist (reg regs)
    (cond ((sc-is reg double-reg)
           (inst fload :double reg base offset)
           (incf offset 8))
          (t
           (inst ld.d reg base offset)
           (incf offset n-word-bytes)))))

(defun push-regs (regs)
  (inst subi nsp-tn nsp-tn (regs-size regs))
  (save-regs regs nsp-tn))

(defun pop-regs (regs)
  (restore-regs regs nsp-tn)
  (inst addi.d nsp-tn nsp-tn (regs-size regs)))

(let ((regs (make-reg-tns c-saved-registers c-saved-float-registers)))
  (defun save-c-registers ()
    (push-regs regs)
    (inst addi.d (make-reg-tn l1-offset) nsp-tn (regs-size regs))
    (inst li null-tn nil-value))

  (defun return-to-c (&optional callback)
    (declare (ignore callback))
    (pop-regs regs)
    (inst jirl zero-tn ra-tn 0)))

(defun load-current-thread (label)
  (declare (ignorable label))
  #+sb-thread
  (progn
    (load-symbol-value lip-tn current-thread-offset)
    (inst add.d lip-tn lip-tn (make-reg-tn tp-offset))
    (loadw thread-base-tn lip-tn)
    (inst beq thread-base-tn zero-tn label)))

;;; Call the function in LEXENV with NARGS arguments at CFP, or the callback at
;;; offset LEXENV.
(defun call-lisp (&optional callback)
  (let ((fun (make-reg-tn l0-offset 'descriptor-reg)))
    (when callback
      (loop for offset from ca0-offset to ca7-offset
            do (move (make-reg-tn (callback-register-offset offset)) (make-reg-tn offset))))
    (initialize-boxed-regs (list lexenv-tn (make-reg-tn l1-offset)))
    (pseudo-atomic (nfp-tn :sync nil)
      (set-up-lisp-context csp-tn ocfp-tn t7-tn))
    (cond (callback
           (move cfp-tn csp-tn)
           (load-symbol-value fun sb-alien::*alien-callback-functions*)
           (inst add.d lip-tn fun lexenv-tn)
           (loadw lexenv-tn lip-tn))
          (t
           (loop for arg in *register-arg-tns*
                 for index from 0
                 do (loadw arg cfp-tn index))))
    (loadw fun lexenv-tn closure-fun-slot fun-pointer-lowtag)
    (inst addi.d lip-tn fun (- fun-pointer-lowtag))
    (inst jirl ra-tn lip-tn (* simple-fun-insts-offset n-word-bytes))
    (unless callback                    ; drop multiple values
      (assemble ()
        (inst blt nargs-tn zero-tn SINGLE-VALUE)
        (move csp-tn ocfp-tn)
        SINGLE-VALUE))
    (pseudo-atomic (nfp-tn :sync nil)
      (save-lisp-context csp-tn cfp-tn t7-tn))
    (if callback
        (loop for i below 2
              do (move (make-reg-tn (+ ca0-offset i)) (make-reg-tn (result-reg-offset i))))
        (move (make-reg-tn ca0-offset) (first *register-arg-tns*)))))

(defun load-function-arguments ()
  (destructuring-bind (function args count thread)
      (make-reg-tns (list ca0-offset ca1-offset ca2-offset ca3-offset))
    (declare (ignorable thread))
    #+sb-thread (move thread-base-tn thread)
    (move lexenv-tn function)
    (move cfp-tn args)
    (inst slli.d nargs-tn count n-fixnum-tag-bits)))

#+sb-thread
(let ((regs (make-reg-tns (list* lexenv-offset l1-offset
                                 (loop for i from ca0-offset to ca7-offset collect i))
                          (loop for i from fa0-offset to fa7-offset collect i))))
  (defun load-callback-registers ()
    (inst subi nsp-tn nsp-tn 16)
    (storew (make-reg-tn ca0-offset) nsp-tn)
    (move thread-base-tn (make-reg-tn ca1-offset))
    (move lip-tn (make-reg-tn ca0-offset))
    (restore-regs regs lip-tn))

  (defun store-callback-registers ()
    (loadw lip-tn nsp-tn)
    (inst addi.d nsp-tn nsp-tn 16)
    (save-regs regs lip-tn))

  (defun call-with-callback-registers (name)
    (push-regs regs)
    (move (make-reg-tn ca0-offset) nsp-tn)
    (inst jal ra-tn (make-fixup name :foreign))
    (pop-regs regs)))

;;; A stub has put the free pointer plus the size on the control stack, where it
;;; gets the end of the object. This is pseudo-atomic, so the GC doesn't look at
;;; the registers. Lisp keeps nothing in T7 and T8.
(macrolet
    ((def (name c-name)
       `(define-assembly-routine (,name (:return-style :none))
            ((:temp temp unsigned-reg nl0-offset)
             (:temp ca0 any-reg ca0-offset))
          (let ((regs (make-reg-tns (set-difference c-unsaved-registers
                                               (list t7-offset t8-offset))
                               c-unsaved-float-registers)))
            (push-regs regs)
            (save-lisp-context csp-tn cfp-tn temp)
            (loadw ca0 csp-tn -1)
            (load-alloc-free-pointer temp)
            (inst sub.d ca0 ca0 temp)
            (storew ca0 csp-tn -1)      ; the size
            (inst jal ra-tn (make-fixup ,c-name :foreign))
            (loadw temp csp-tn -1)
            (inst add.d ca0 ca0 temp)
            (storew ca0 csp-tn -1)
            (storew zero-tn (load-current-thread-base temp) thread-ffcall-active-p-slot)
            (pop-regs regs)
            (inst jirl zero-tn lip-tn 0)))))
  (def alloc-tramp "alloc")
  (def list-alloc-tramp "alloc_list"))

;;; There is one for each register, to keep the allocation sites small. They get
;;; the free pointer plus the size in it and return the end of the object.
(macrolet
    ((def (type tramp)
       `(progn
          ,@(loop for offset in (union descriptor-regs non-descriptor-regs)
                  collect
                  `(define-assembly-routine
                       (,(alloc-tramp-stub-name offset type) (:return-style :none))
                       ((:temp reg unsigned-reg ,offset))
                     (inst addi.d csp-tn csp-tn n-word-bytes)
                     (storew reg csp-tn -1)
                     (move reg lip-tn)
                     (inst jal lip-tn (make-fixup ',tramp :assembly-routine))
                     (move lip-tn reg)
                     (loadw reg csp-tn -1)
                     (inst subi csp-tn csp-tn n-word-bytes)
                     (inst jirl zero-tn lip-tn 0))))))
  (def nil alloc-tramp)
  (def list list-alloc-tramp))

;;; C calls this to run what a pseudo-atomic section has deferred.
(define-assembly-routine do-pending-interrupt ()
  (inst break pending-interrupt-trap))
