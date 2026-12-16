;;;; keyword-argument parsing helpers and transforms

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is in the public domain and is provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for
;;;; more information.

(in-package "SB-C")

;;; This file adds utilities to allow function calls with "pre-parsed" keyword argument
;;; bundles into functions that accept keywords. This is built upon the same mechanism
;;; that gives unboxed XEPs both a specialized and unspecialized entry point.
;;; There are crucial distinctions though. Unboxed XEPs can't work in interpreted code,
;;; but keyword-specialized XEPs can and must. A proclamation alone will not advertise
;;; existence of two XEPs, and is technically inadequate when it comes to picking the
;;; ordering of keywords, because the DEFUN can arrange them differently, which is not
;;; an error. So we have to choose an order, and the only sensible order is the DEFUN.

;;; Additionally, to support a compilation model in which each file loads its requisites
;;; as interpreted code, we must allow that interpreted code can advertise existence
;;; of two XEPs. This brings about a concern that does not exist for unboxed XEPs:
;;; If the keyword-specialized XEP has been made known, and the function definition is
;;; interpreted, how does it work? A lazily materialized stub (coming next) handles
;;; compiled callers, while this macro makes the wrapper work compiled or interpreted.
;;; Consider also that keyword-accepting functions could be inside
;;; (eval-when (:compile-toplevel) ...) called by a macroexpander in the same file.
;;;
;;; And anticipating the question of how forcing callers to pass all keywords becomes
;;; more efficient than just passing the supplied keywords: that relies on compiler
;;; magic in the backend: the compiler "passes" unsupplied keywords by not passing
;;; them, while still consuming a frame slot. The debugger is cautiously aware
;;; of this convention, and will not read unsupplied keyword arguments.

(define-source-transform fast-&rest-kw (n list)
  (multiple-value-bind (context count) (possible-rest-arg-context list)
    (if context
        `(%rest-kw-arg ,n ,list ,context ,count)
        (bug "no &REST context for FAST-&REST-KW"))))

(deftransform %rest-kw-arg ((n list context count))
  (cond ((rest-var-more-context-ok list)
         `(%more-kw-arg context n))
        #+stack-grows-downward-not-upward
        (t
         `(values (nth (- n) list) (nth (1- (- n)) list)))
        #-stack-grows-downward-not-upward
        (t
         `(values (nth (1+ n) list) (nth n list)))))

;;; Parse keyword arguments from REST-VAR into positional variables VARS
;;; (and optional unsupplied-bitmask words MASKS) for the normal-name wrapper
;;; of a keyword-specialized DEFUN.
;;; The wrapper takes a standard &REST argument rather than &MORE so that
;;; intra-block local calls with non-constant keywords don't trigger locall's
;;; "can't local-call functions with &MORE args" warning, and so that a DEFUN
;;; expanded in :COMPILE mode remains valid if evaluated by an interpreter.
;;; Under compilation on backends with %MORE-KW-ARG, FAST-&REST-KW lowers
;;; through %REST-KW-ARG to a single %MORE-KW-ARG VOP per pair without
;;; consing a rest list, matching CONVERT-MORE-ENTRY.
(defmacro with-parsed-keywords (&environment env
                                (masks vars keys rest-var allow-other-keys)
                                &body body
                                &aux (nmasks (ceiling (length keys) sb-vm:n-fixnum-bits))
                                     (compile (compiling-p env))
                                     (branchless (and compile masks
                                                      (vop-existsp :translate sb-vm::ash-modfx)
                                                      (>= (length keys) 10))))
  (declare (simple-vector keys))
  (when masks (aver (= (length masks) nmasks)))
  (let* ((allow-other-keys (or allow-other-keys
                               (and compile (policy env (zerop safety)))))
         (case-form
          ;; BRANCHLESS eliminates a jump table by computing a small integer for the key
          ;; and using that to index an array of values. (It doesn't imply zero branching.)
          (if branchless
              `(let ((i (position key ',keys))) ; O(1) lookup via transform
                 (cond ((fixnump i)
                        (setf (aref ka i) val)
                        ,(if (= nmasks 1)
                             `(setf ,(car masks) (logior ,(car masks) (sb-vm::ash-modfx 1 i)))
                             ;; Dispatch on the range in which I falls. This is slightly suboptimal
                             ;; for huge NMASKS. e.g. 450 keywords need 8 masks. This could be
                             ;; refined to use binary search. But frankly if you accept that many
                             ;; keys, you should consider using an argument structure instead.
                             `(cond ,@(loop for j from 0 repeat nmasks
                                            for low from 0 by sb-vm:n-fixnum-bits
                                            collect
                                        `((< i ,(+ low sb-vm:n-fixnum-bits))
                                          (setf ,(nth j masks)
                                                (logior ,(nth j masks)
                                                        (sb-vm::ash-modfx 1 (- i ,low)))))))))
                       ,@(unless allow-other-keys
                           '(((eq key :allow-other-keys) (setq allowp val))
                             (t (setq lossage key))))))
              `(case key
                 ,@(loop with masks = masks and bit = 1
                         for key across keys for var in vars
                         collect
                         `((,key)
                           (setq ,var val
                                 ,@(if masks `(,(car masks) (logandc2 ,(car masks) ,bit)))))
                         do (setq bit (cond ((eql bit (ash (1+ most-positive-fixnum) -1))
                                             most-negative-fixnum)
                                            ((minusp bit) (setq masks (cdr masks)) 1)
                                            (t (ash bit 1)))))
                 ,@(unless allow-other-keys
                     '((:allow-other-keys (setq allowp val))
                       (t (setq lossage key)))))))
         (parsing-loop
          (if (and compile (vop-existsp :translate %more-kw-arg))
              #+stack-grows-downward-not-upward
              `(let* ((count (length ,rest-var))
                      (index (- (1- count))))
                 (declare (fixnum index))
                 (when (oddp count) (sb-c::%odd-key-args-error))
                 (loop (when (plusp index) (return))
                       (multiple-value-bind (val key) (fast-&rest-kw index ,rest-var)
                         (incf index 2)
                         ,case-form)))
              #-stack-grows-downward-not-upward
              `(let ((index (length ,rest-var)))
                 (declare (fixnum index))
                 (when (oddp index) (sb-c::%odd-key-args-error))
                 (loop (when (<= index 0) (return))
                       (decf index 2)
                       (multiple-value-bind (val key) (fast-&rest-kw index ,rest-var)
                         ,case-form)))
              (let ((nth (if compile 'fast-&rest-nth 'nth)))
                `(let ((index (1- (length ,rest-var))))
                   (declare (fixnum index))
                   (when (evenp index)
                     ,(if compile
                          '(sb-c::%odd-key-args-error)
                          '(%program-error "odd number of &KEY arguments")))
                   (loop (when (minusp index) (return))
                         (multiple-value-bind (val key)
                             (values (,nth index ,rest-var) (,nth (1- index) ,rest-var))
                           ,case-form)
                         (decf index 2))))))
         (error-check
          (unless allow-other-keys
            (if compile
                (let ((location (make-restart-location)))
                  `((if (and (not (unbound-marker-p lossage)) (not allowp))
                        (%unknown-key-arg-error lossage ,location)
                        (restart-point ,location))))
                `((when (and (not (unbound-marker-p lossage)) (not allowp))
                    (cerror "Ignore all unknown keywords"
                            'unknown-keyword-argument :name lossage)))))))
    ;; Now that we have decided on the guts of the keyword parsing loop,
    ;; construct the complete form, which has a slightly different
    ;; shape depending on which approach we're using.
    (if branchless
        `(let (,@(mapcar (lambda (x) `(,x 0)) masks)
               ,@(unless allow-other-keys `(allowp (lossage (make-unbound-marker)))))
           (declare (fixnum ,@masks))
           (multiple-value-bind ,vars
               ;; Use ALLOCATE-VECTOR directly to omit the zero-fill SPLAT on
               ;; x86-64 (other backends' allocate-vector-on-stack routines still
               ;; zero-fill). Unsupplied slots are never read by the callee
               ;; (masked out by MASKS).
               (dx-let ((ka (allocate-vector #+ubsan nil sb-vm:simple-vector-widetag
                                             ,(length keys) ,(length keys))))
                 ,parsing-loop
                 ,@error-check
                 (values ,@(loop for i from 0 below (length keys) collect `(aref ka ,i))))
             ,@(loop for m in masks collect `(setq ,m (lognot ,m))) ; masks are inverted
             ,@body))
        `(let* ((,(car vars) (make-unbound-marker))
                ,@(mapcar (lambda (x) `(,x ,(car vars))) (cdr vars)) ; copy unbound-marker
                ,@(mapcar (lambda (x) `(,x -1)) masks)
                ,@(unless allow-other-keys `(allowp (lossage ,(car vars)))))
           ,@(when masks `((declare (fixnum ,@masks))))
           ,parsing-loop
           ,@error-check
           ,@body))))
