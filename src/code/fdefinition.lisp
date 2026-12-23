;;;; This file contains functions that hack on the global function
;;;; namespace (primarily concerned with SETF functions here). Also,
;;;; function encapsulation and routines that set and return
;;;; definitions disregarding whether they might be encapsulated.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-IMPL")


;;;; fdefinition (fdefn) objects

(declaim (ftype (sfunction (t) (or fdefn #+linkage-space symbol)) find-or-create-fdefn))
#-linkage-space
(progn
(defun fset (fname fun)
  (declare (type (or fdefn symbol list) fname))
  (setf (fdefn-fun (if (fdefn-p fname) fname (find-or-create-fdefn fname))) fun))
(defun (setf fdefn-fun) (fun fdefn)
  (%primitive sb-vm::set-fdefn-fun fun fdefn)
  fun))

;;; Return the FDEFN object for NAME, or NIL if there is no fdefn.
;;; Signal an error if name isn't valid.
;;; Assume that exists-p implies LEGAL-FUN-NAME-P.
(declaim (ftype (sfunction ((or symbol list)) (or fdefn null)) find-fdefn))
(defun find-fdefn (name)
  (declare (explicit-check))
  (when (symbolp name) ; Don't need LEGAL-FUN-NAME-P check
    ;; FDEFNs can only be created for names that aren't symbols with #+linkage-space
    #+linkage-space (bug "FIND-FDEFN ~S" name)
    #-linkage-space
    (let ((fdefn (sb-vm::%symbol-fdefn name))) ; slot default is 0, not NIL
      (return-from find-fdefn (if (eql fdefn 0) nil fdefn))))
  ;; Technically the ALLOW-ATOM argument of NIL isn't needed, but
  ;; the compiler isn't figuring out not to test SYMBOLP twice in a row.
  (with-globaldb-name (key1 key2 nil) name
      :specialized
      (return-from find-fdefn
        (awhen (info :function :specialized-xep (second name))
          (find name (specxep-info-fdefns it) :key #'fdefn-name :test #'equal)))
      :hairy
      (awhen (get-fancily-named-fdefn name nil)
        (return-from find-fdefn it))
      :simple
      (progn
        (awhen (symbol-dbinfo key1)
          (multiple-value-bind (data-idx descriptor-idx field-idx)
              (info-find-aux-key/packed it key2)
            (declare (type index descriptor-idx)
                     (type (integer 0 #.+infos-per-word+) field-idx))
          ;; Secondary names must have at least one info, so if a descriptor
          ;; exists, there's no need to extract the n-infos field.
            (when data-idx
              (when (eql (incf field-idx) +infos-per-word+)
                (setq field-idx 0 descriptor-idx (1+ descriptor-idx)))
              (when (eql (packed-info-field it descriptor-idx field-idx)
                         +fdefn-info-num+)
                (return-from find-fdefn
                  (%info-ref it (1- (the index data-idx))))))))
        (when (eq key1 'setf) ; bypass the legality test
          (return-from find-fdefn nil))))
  (legal-fun-name-or-type-error name))

;;; Return T if FUNCTION is the error-signaling trampoline for a macro or a
;;; special operator. Test for this by seeing whether FUNCTION is the same
;;; closure as for a known macro.
(declaim (inline macro/special-guard-fun-p))
(defun macro/special-guard-fun-p (function)
  ;; When inlined, this is a few instructions shorter than CLOSUREP
  ;; if we already know that FUNCTION is a function.
  ;; It will signal a type error if not, which is the right thing to do anyway.
  ;; (this isn't quite a true predicate)
  (and (= (%fun-pointer-widetag function) sb-vm:closure-widetag)
       ;; This test needs to reference the name of any macro, but in order for
       ;; cold-init to work, the macro has to be defined first.
       ;; So pick DX-LET, as it's in primordial-extensions.
       ;; Prior to cold-init fixing up the load-time-value, this compares
       ;; %closure-fun to 0, which is ok - it returns NIL.
       (eq (load-time-value (%closure-fun (symbol-function 'dx-let)) t)
           (%closure-fun function))))

;;; This is the implementation of (COERCE s 'function) when S is of type symbol
;;; used by either the full call or the compile-time transform for that pattern.
(defun coerce-symbol-to-fun (symbol)
  (let ((def (%symbol-function symbol)))
    (cond ((not def) (error 'undefined-function :name symbol))
          ((macro/special-guard-fun-p def)
           (error (ecase (car (%fun-name def))
                    (:macro "~S names a macro.")
                    (:special "~S names a special operator."))
                  symbol))
          (t def))))

#-linkage-space (define-load-time-global *fdefn-of-nil* (make-fdefn nil))
(defun find-or-create-fdefn (name &aux made-new)
  (when (symbolp name)
    (return-from find-or-create-fdefn
     #+linkage-space name
     #-linkage-space
     (let ((fdefn (sb-vm::%symbol-fdefn name)))
       (cond ((and fdefn (neq fdefn 0)) fdefn)
             ((null name) *fdefn-of-nil*)
             (t (let* ((new (make-fdefn name))
                       (actual (sb-vm::cas-symbol-fdefn name 0 new)))
                  (if (eql actual 0) new (the fdefn actual))))))))
  (awhen (find-fdefn name)
    (return-from find-or-create-fdefn it))
  ;; We won't reach here if the name was not legal
  (dx-flet ((new (name)
              (setq made-new t)
              (make-fdefn name)))
  (let ((fdefn
         (with-globaldb-name (key1 key2) name
           :simple (get-info-value-initializing :function :definition name (new name))
           :specialized
           (let* ((holder (ensure-specxep-info-holder name))
                  (list (specxep-info-fdefns holder))
                  (enforce-fboundp (typep (cddr name) '(cons (eql &key))))
                  new)
             (loop (let ((found (find name list :key #'fdefn-name :test #'equal)))
                     (if found (return found)))
                   (unless new
                     (setq new (new name))
                     (when enforce-fboundp
                       (fset new (set-closure-name (rekeywordifying-closure name)
                                                   t name))))
                   (let ((old (cas (specxep-info-fdefns holder) list (cons new list))))
                     (if (eq old list) (return new) (setq list old)))))
           :hairy (get-fancily-named-fdefn name #'new))))
    ;; Slot accessors spring into existence as soon as a reference
    ;; is made to the respective fdefn, but we can't do this in
    ;; (flet NEW) because ENSURE-ACCESSOR calls (SETF FDEFINITION)
    ;; which would recurse, as the fdefn would not have been
    ;; installed yet.
    (when (and made-new
               ;; I hope that (and think) this is idempotent. A racing thread
               ;; could install the fdefn even if MADE-NEW is true, right?
               (typep name '(cons (eql sb-pcl::slot-accessor))))
      (sb-pcl::ensure-accessor name))
    fdefn)))

;;; Remove NAME's FTYPE information unless it was explicitly PROCLAIMED.
;;; The NEW-FUNCTION argument is presently unused, but could be used
;;; for checking compatibility of the NEW-FUNCTION against a proclamation.
;;; (We could issue a warning and/or remove the type if incompatible.)
(defun maybe-clobber-ftype (name new-function)
  (declare (ignore new-function))
  ;; Ignore PCL-internal and specialized-xep function names.
  (unless (or (pcl-methodfn-name-p name)
              (typep name '(cons (eql specialized-xep))))
    (unless (eq :declared (info :function :where-from name))
      (clear-info :function :type name))))

;;; Return the fdefn-fun of NAME's fdefinition including any
;;; encapsulations. This is the core of the implementation of the
;;; standard FDEFINITION function.
(defun %coerce-name-to-fun (name)
  (typecase name
    ((and symbol (not null))
     (let ((fun (%symbol-function name)))
       (when (and fun (not (macro/special-guard-fun-p fun)))
         (return-from %coerce-name-to-fun fun))))
    (cons
     (binding* ((fdefn (find-fdefn name) :exit-if-null)
                (fun (fdefn-fun fdefn) :exit-if-null))
       (return-from %coerce-name-to-fun fun))))
  ;; We explicitly allow any function name when retrying,
  ;; even if the erring caller was SYMBOL-FUNCTION. It is consistent
  ;; that both #'(SETF MYNEWFUN) and '(SETF MYNEWFUN) are permitted
  ;; as the object to use in the USE-VALUE restart.
  (setq name (restart-case (if (legal-fun-name-p name)
                               (error 'undefined-function :name name)
                               (legal-fun-name-or-type-error name))
               (continue ()
                 :report (lambda (stream)
                           (format stream "Retry using ~s." name))
                 name)
               (use-value (value)
                 :report (lambda (stream)
                           (format stream "Use specified function"))
                 :interactive read-evaluated-form
                 (if (functionp value)
                     (return-from %coerce-name-to-fun value)
                     value))))
  (%coerce-name-to-fun name))

;; Coerce CALLABLE (a function-designator) to a FUNCTION.
;; The compiler emits this when someone tries to FUNCALL something.
;; Extended-function-designators are not accepted,
;; This function declares EXPLICIT-CHECK, and we avoid calling
;; SYMBOL-FUNCTION because that would do another check.
;; It would be great if this could change its error message
;; depending on the input to either:
;;   "foo is not a function designator" if not a CALLABLE
;;   "foo does not designate a currently defined function"
;;    if a symbol does not satisfy FBOUNDP.
(defun %coerce-callable-to-fun (callable)
  (declare (explicit-check))
  (typecase callable
    (function
     (return-from %coerce-callable-to-fun callable))
    ((and symbol (not null)) ; NIL can't be fboundp. Quicker test this way.
     (let ((fun (%symbol-function callable)))
       (when (and fun (not (macro/special-guard-fun-p fun)))
         (return-from %coerce-callable-to-fun fun))))
    ;; If NIL, it's not technically a type-error, so instead hit the error
    ;; in %coerce-name-to-fun which has a restart.
    (null)
    (t (error 'type-error :expected-type '(or symbol function) :datum callable)))
  (%coerce-name-to-fun callable))

;;; Behaves just like %COERCE-CALLABLE-TO-FUN but has an ir2-convert optimizer.
(setf (symbol-function '%coerce-callable-for-call) (symbol-function '%coerce-callable-to-fun))


;;;; Function definition encapsulation
;;;;
;;;; The API is based on names to allow the associated function object
;;;; to be changed. We do this for normal functions. For generic
;;;; functions, we mutate the object.

(defstruct (encapsulation-info (:constructor make-encapsulation-info
                                             (type definition))
                               (:copier nil))
  (type nil :type symbol)
  ;; the underlying definition prior to getting wrapped in a closure
  (definition nil :type function)
  ;; the specialized XEP of DEFINITION when in the innermost
  ;; encapsulation. Its callers go through a stub until the last
  ;; encapsulation is removed.
  (specialized-xep nil :type (or null function)))
(declaim (freeze-type encapsulation-info))

;;; Find the encapsulation info that has been closed over.
(defun encapsulation-info (fun)
  (truly-the (or encapsulation-info null)
    (when (closurep fun)
      (find-if-in-closure #'encapsulation-info-p fun))))

(defun innermost-encapsulation-info (fun)
  (do ((info (encapsulation-info fun)
             (encapsulation-info (encapsulation-info-definition info)))
       (innermost nil info))
      ((null info) innermost)))

(flet ((name->fun (name)
         (typecase name
           (symbol (%symbol-function name))
           (t (binding* ((fdefn (find-fdefn name) :exit-if-null))
                (fdefn-fun fdefn)))))
       (has-encap (fun type &aux predecessor)
         (do ((info (encapsulation-info fun)
                    (encapsulation-info (encapsulation-info-definition info))))
             ((null info) (values nil nil))
           (if (eq (encapsulation-info-type info) type)
               (return (values info predecessor))
               (setq predecessor info)))))

;;; Does NAME have an encapsulation of the given TYPE?
(defun encapsulated-p (name type)
  (declare (symbol type))
  (let ((fun (name->fun name)))
    (if (typep fun 'generic-function)
        (encapsulated-generic-function-p fun type)
        (values (has-encap fun type)))))

;;; Replace the definition of NAME with a function that calls FUNCTION
;;; with the original function and its arguments.
;;; TYPE is whatever you would like to associate with this
;;; encapsulation for identification in case you need multiple
;;; encapsulations of the same function name.
;;; For non-generic functions only: if encapsulation TYPE already exists,
;;; it will be replaced by a new encapsulation in an order-preserving manner,
;;; otherwise the new encapsulation goes to the front of the chain.
(defun encapsulate (name type function)
  (let ((underlying-fun (name->fun name)))
    ;; No error is signaled when encapsulating a nonexistent function, however
    ;; the wrapper will receive as its first arg a function that signals an error.
    (when (or (and underlying-fun (macro/special-guard-fun-p underlying-fun))
              (not name))
      (error "~S can not be encapsulated" name))
    (when (typep underlying-fun 'generic-function)
      (return-from encapsulate
        (encapsulate-generic-function underlying-fun type function)))
    (multiple-value-bind (existing predecessor) (has-encap underlying-fun type)
      ;; If TYPE existed, the new DEFINITION comes from the existing
      (let* ((info (if (not existing)
                       (make-encapsulation-info
                        type
                        (or underlying-fun
                            (lambda (&rest args)
                              (declare (sb-c::lambda-list ($undef$)))
                              (declare (ignore args))
                              (error "~S is undefined" name))))
                       (copy-structure existing)))
             (specialization (fname-has-specialized-xep-p name))
             (closure (named-lambda "encapsulation" (&rest args)
                        (apply function (encapsulation-info-definition info)
                               args))))
        (when (and specialization (not (encapsulation-info underlying-fun)))
          (let* ((specialized-name `(specialized-xep ,name ,@specialization))
                 (xep-fun (name->fun specialized-name)))
            (when xep-fun
              (setf (encapsulation-info-specialized-xep info) xep-fun)
              (remove-specialized-xep name nil))))
        (if predecessor
            ;; Become the successor of the existing predecessor
            (setf (encapsulation-info-definition predecessor) closure)
            ;; Was first in chain or didn't exist
            (fset name closure))))))

(defun unencapsulate (name type)
  "Remove NAME's encapsulation of the specified TYPE if such exists."
  (let ((fun (name->fun name)))
    (if (typep fun 'generic-function)
        (unencapsulate-generic-function fun type)
        (multiple-value-bind (existing predecessor) (has-encap fun type)
          (when existing
            (let* ((next (encapsulation-info-definition existing))
                   (specialized-xep (encapsulation-info-specialized-xep existing)))
              (cond (predecessor
                     (setf (encapsulation-info-definition predecessor) next))
                    ;; It's the first one, so change the fdefn object.
                    ((equal (%fun-lambda-list next) '($undef$)) (fmakunbound name))
                    (t (fset name next)))
              (when specialized-xep
                (if predecessor
                    (setf (encapsulation-info-specialized-xep predecessor)
                          specialized-xep)
                    (fset (%fun-name specialized-xep) specialized-xep))))))))))

(defun unencapsulated-function (function)
  "Return the innermost function within any encapsulations of the
  function designated by FUNCTION. The identity of the returned
  function is not affected by encapsulations.

  Note that the unencapsulated function may be EQ to the designated
  function even in the presence of encapsulations. For generic
  functions, this is currently always the case."
  (let ((fun (if (functionp function)
                 function
                 (fdefinition function))))
    (loop
      (let ((encap-info (encapsulation-info fun)))
        (if encap-info
            (setf fun (encapsulation-info-definition encap-info))
            (return fun))))))

;;;; FDEFINITION

(defun fdefinition (name)
  "Return the global function associated with NAME. SETFable.

  Note that encapsulations (e.g. by TRACE and SB-PROFILE:PROFILE)
  can change the global function definition. FDEFINITION always returns
  outermost encapsulation. SB-EXT:UNENCAPSULATED-FUNCTION may be used
  to get the innermost function.

  When SETFed, NAME's encapsulations are kept and the innermost
  encapsulated function is replaced by the new value (stripped from
  any encapsulations)."
  (declare (explicit-check))
  ;; %COERCE-NAME-TO-FUN signals an error for macros and special operators,
  ;; but FDEFINITION should not, so pick off symbols using %SYMBOL-FUNCTION.
  (or (and (symbolp name) (%symbol-function name))
      (%coerce-name-to-fun name)))

;; Reject any "object of implementation-dependent nature" that
;; so happens to be a function in SBCL, but which must not be
;; bound to a function-name by way of (SETF FEDFINITION).
(defun err-if-unacceptable-function (object setter)
  (when (macro/special-guard-fun-p object)
    (error 'simple-reference-error
           :references '((:ansi-cl :function fdefinition))
           :format-control "~S is not acceptable to ~S."
           :format-arguments (list object setter))))

(eval-when (:compile-toplevel :execute) ; don't need post-build
  (sb-xc:defmacro xep-name-keys (xep-name)
    ;; If CDDDDR isn't my favorite function, I don't know what is!
    `(the list (cddddr ,xep-name))))

(defun keyword-xep-name-p (name)
  (and (typep name '(cons (eql specialized-xep))) (eq (third name) '&key)))

;;; Redirect a positionalized keyword-accepting XEP back to its normal name.
;;; This is for ENCAPSULATE and/or redefinition. Callers which have already been
;;; compiled to use the specialized XEP go through this trampoline which spreads the
;;; arguments back out into a keyword/value property list. Then we apply the regular
;;; function stored in its plain name (the symbol).
;;; Technically, it is called with MULTIPLE-VALUE-CALL, but logically it is APPLY
;;; on a reconstituted list.
(defun rekeywordifying-stub (specialized-name)
  (destructuring-bind (name key nrequired . keywords) (cdr specialized-name)
    (aver (eq key '&key))
    (let* ((nkeywords (length keywords))
           (nmasks (keyword-xep-mask-count nkeywords))
           (req-args (loop for i below nrequired
                           collect (make-symbol (format nil "A~D" i))))
           (masks (loop for i below nmasks collect (make-symbol (format nil "U~D" i))))
           (key-args (loop for i from 0 below nkeywords
                           collect (make-symbol (format nil "K~D" i)))))
      `(lambda (,@req-args ,@masks ,@key-args)
         (declare (sb-c::lambda-for-defun ,specialized-name)
                  (notinline ,name) (fixnum ,@masks)
                  (muffle-conditions warning compiler-note)
                  (optimize inhibit-warnings))
         (multiple-value-call
           #',name ,@req-args
           ,@(loop for a in key-args for k in keywords for i from 0
                   collect
               (multiple-value-bind (quo rem) (floor i sb-vm:n-fixnum-bits)
                 `(if ,(if masks `(logbitp ,rem ,(nth quo masks)) `(unbound-marker-p ,a))
                      (values)
                      (values ',k ,a)))))))))

;;; Return a closure that redirects a keyword-specialized XEP back to its
;;; unspecialized XEP. This is very similar in concept to REKEYWORDIFYING-STUB,
;;; but has advantages:
;;;   - it does not need to compile anything, consequently it is safe to call
;;;     with locks held, and can be installed instantly.
;;; and disadvantages:
;;;   - it uses a &MORE arg, it stack-conses its outgoing args, and can not tail-call
;;;     the callee.  It could, in theory, but it would heap-cons the outgoing args.
;;;
;;; Keyword-specialized XEP fdefns maintain an invariant that unboxed XEPs do not:
;;; once created, they are permanently FBOUNDP (never unbound, and direct FMAKUNBOUND
;;; is disallowed). Two things require this:
;;;   1. Unsupplied keyword slots may be uninitialized ("poisoned") stack words.
;;;      Because callers pass NARGS, reaching undefined-tramp on an unbound fdefn
;;;      would let the debugger inspect/print those poisoned argument slots. Going
;;;      through a stub/closure ensures only actually supplied arguments are read
;;;      before signaling a normal UNDEFINED-FUNCTION on the unspecialized stem.
;;;   2. Unlike compiler-only unboxed XEPs, interpreted DEFUNs advertise keyword
;;;      specializations without eagerly compiling the XEP (supporting parallel
;;;      builds that LOAD prerequisite sources under sb-fasteval before compiling
;;;      dependents; see src/compiler/ir1tran-lambda.lisp). Installing this closure
;;;      at FIND-OR-CREATE-FDEFN time handles interpreted callees, forward
;;;      references, and recursive calls during LOAD with no separate lazy
;;;      materialization machinery.
;;; Compiled stubs (REKEYWORDIFYING-STUB) are still used on redefinition and
;;; ENCAPSULATE because they preserve tail-callability and avoid stack-consing.
(defun rekeywordifying-closure
    ;; specialized-name matches (SPECIALIZED-XEP <name> &KEY <n> . <list>)
    (specialized-name &aux (unspecialized-name (second specialized-name))
                           (unspecialized-fdefn
                            (find-or-create-fdefn unspecialized-name))
                           (symbols (coerce (xep-name-keys specialized-name) 'vector))
                           (nfixed (the (mod 1000) (fourth specialized-name))))
  (macrolet
      ((stuff (val) ; the verb STUFF, not the noun, if you're wondering
         `(progn (setq tail (cdr tail)) (rplaca tail ,val)))
       (stuffpair (val key &optional (test '(unbound-marker-p x)))
         `(let ((x ,val))
            (unless ,test
              (stuff ,key)
              (stuff x))))
       (stub (&body body)
         `(lambda (&rest args)
            (sb-int:dx-let ((new-args (make-list (1+ total))))
              (let ((tail new-args))
                ;; Remember: specialized XEPs are always called with a correct
                ;; argument count. It is impossible to overrun NEW-ARGS.
                (dotimes (i nfixed) (stuff (fast-&rest-nth i args)))
                ,@body
                (rplacd tail nil) ; terminate the list
                ;; Because NEW-ARGS are in my frame, it can't be re-used until
                ;; the called function returns. So this is not truly a tail-call.
                (apply (sb-c:safe-fdefn-fun unspecialized-fdefn) (cdr new-args)))))))
    ;; KEYWORD-SPECIALIZATION refuses an absurdly large number of args in total.
    (let* ((nkeys (the (integer 1 999) (length symbols)))
           (total (the (mod 2000) (+ nfixed (* 2 nkeys)))))
      ;; Only the closures, not this entire function, want 0 safety/debug.
      (declare (optimize (debug 0) (safety 0)))
      ;; Stitch together an arglist for the unspecialized function
      (cond
        ((<= nkeys 3)
         (let ((k1 (aref symbols 0))
               (k2 (if (> nkeys 1) (aref symbols 1)))
               (k3 (if (> nkeys 2) (aref symbols 2))))
           (case nkeys
             (1 (stub (stuffpair (fast-&rest-nth (+ nfixed 0) args) k1)))
             (2 (stub (stuffpair (fast-&rest-nth (+ nfixed 0) args) k1)
                      (stuffpair (fast-&rest-nth (+ nfixed 1) args) k2)))
             (3 (stub (stuffpair (fast-&rest-nth (+ nfixed 0) args) k1)
                      (stuffpair (fast-&rest-nth (+ nfixed 1) args) k2)
                      (stuffpair (fast-&rest-nth (+ nfixed 2) args) k3))))))
        ((> nkeys sb-vm:n-fixnum-bits) ; >1 mask word
         (let ((nmasks (ceiling nkeys sb-vm:n-fixnum-bits)))
           (stub
            (let* ((mask-index nfixed)
                   (mask-bit 0)
                   (mask (truly-the fixnum (fast-&rest-nth nfixed args)))
                   (start (+ nfixed nmasks)))
              (dotimes (i nkeys)
                (unless (logbitp mask-bit mask)
                  (stuffpair (fast-&rest-nth (+ start i) args) (aref symbols i) nil))
                (incf mask-bit)
                (when (= mask-bit sb-vm:n-fixnum-bits)
                  ;; load a new mask word except if we're at the end
                  (setq mask-bit 0)
                  (incf mask-index)
                  (when (< mask-index start)
                    (setq mask (truly-the fixnum (fast-&rest-nth mask-index args))))))))))
        (t ; >= 4 and <= n-fixnum-bits keywords, 1 mask word
         (stub
          (let ((mask (truly-the fixnum (fast-&rest-nth nfixed args)))
                (start (1+ nfixed)))
            (dotimes (i nkeys)
              (unless (oddp mask)
                (stuffpair (fast-&rest-nth (+ start i) args) (aref symbols i) nil))
              (setq mask (ash mask -1))))))))))

;;; Return a lambda expression which will be fbound to SPECIALIZED-NAME and which
;;; trampolines to the global -unspecialized- function. This redirects specialized
;;; call sites when the function is redefined or encapsulated.
(defun stub-lexpr-for-specialized-name (specialized-name)
  (destructuring-bind (name . specialization) (cdr specialized-name)
    (cond ((eq (car specialization) '&key)
           (rekeywordifying-stub specialized-name))
          (t
           (let ((vars (loop for arg in (car specialization)
                             for i from 0
                             collect (make-symbol (format nil "A~a" i)))))
             `(lambda ,vars
                (declare (sb-c::lambda-for-defun ,specialized-name)
                         (notinline ,name)
                         (muffle-conditions warning)
                         (optimize inhibit-warnings))
                (funcall #',name ,@vars)))))))

(defun remove-specialized-xep (name &optional (clear-info t))
  (binding* ((holder (info :function :specialized-xep name) :exit-if-null)
             (specialization (specxep-info-specialization holder)))
    (when specialization
      (let* ((specialized-name `(specialized-xep ,name ,@specialization))
             (fdefn (find-fdefn specialized-name)))
        (when fdefn
          (fset fdefn (compile nil (stub-lexpr-for-specialized-name specialized-name))))
        (when clear-info
          (setf (specxep-info-specialization holder) nil))))))

(defun setf-fdefinition (new-value name clear-specialized-xep)
  (declare (type function new-value) (optimize (safety 1)))
  (declare (explicit-check))
  (setq new-value (unencapsulated-function new-value))
  (when (typep name '(cons (eql specialized-xep)))
    (when (typep new-value 'interpreted-function)
      (setq new-value (compile nil (stub-lexpr-for-specialized-name name))))
    (awhen (innermost-encapsulation-info (fboundp (second name)))
      (setf (encapsulation-info-specialized-xep it) new-value
            new-value (compile nil (stub-lexpr-for-specialized-name name)))))
  (with-single-package-locked-error (:symbol name "setting fdefinition of ~A")
    (maybe-clobber-ftype name new-value)

    ;; Check for hash-table stuff. Woe onto him that mixes encapsulation
    ;; with this.
    (when (symbolp name)
      (let ((old (%symbol-function name)))
        (dolist (spec *user-hash-table-tests*)
          (cond ((eq old (second spec))
                 ;; test-function
                 (setf (second spec) new-value))
                ((eq old (third spec))
                 ;; hash-function
                 (setf (third spec) new-value))))))

    (let ((fdefn (find-or-create-fdefn name)))
      (dolist (f *setf-fdefinition-hook*)
        (declare (type function f))
        (funcall f name new-value))
      (when clear-specialized-xep
        (remove-specialized-xep name))
      ;; fdefn may be a symbol if #+linkage-space. fdefn-fun vop is fine with that
      (let ((encap-info (innermost-encapsulation-info (fdefn-fun fdefn))))
        (cond (encap-info
               (setf (encapsulation-info-specialized-xep encap-info) nil
                     (encapsulation-info-definition encap-info) new-value))
              (t
               (fset fdefn new-value)))))))

(defun (setf fdefinition) (new-value name)
  "Set NAME's global function definition."
  (declare (type function new-value) (optimize (safety 1)))
  (declare (explicit-check))
  (err-if-unacceptable-function new-value '(setf fdefinition))
  (setf-fdefinition new-value name t))

;;;; FBOUNDP and FMAKUNBOUND

(defun fboundp (name)
  "Return true if name has a global function definition."
  (declare (explicit-check))
  #+linkage-space (fdefn-fun (if (symbolp name) name (find-fdefn name)))
  #-linkage-space (awhen (find-fdefn name) (fdefn-fun it)))

(defun fmakunbound (name)
  "Make NAME have no global function definition."
  (declare (explicit-check))
  (with-single-package-locked-error
      (:symbol name "removing the function or macro definition of ~A")
    (when (typep name '(cons (eql specialized-xep)))
      (error "Cannot FMAKUNBOUND ~S" name))
    #+linkage-space (acond ((symbolp name) (fset name 0))
                           ((find-fdefn name) (fset it 0)))
    #-linkage-space (awhen (find-fdefn name) (fdefn-makunbound it))
    (undefine-fun-name name)
    name))

;;; A simple open-addressing hashset.
(define-load-time-global *fdefns*
  (cons (make-array 128 :initial-element 0) 0))
(define-load-time-global *fdefns-lock* (sb-thread:make-mutex :name "fdefns"))

;;; Fancily named fdefns are not attached to symbols, but instead in a custom
;;; data structure which we probe in the manner of a quadratic probing hash-table.
;;; A max load factor ensures that probing terminates.
;;; https://fgiesen.wordpress.com/2015/02/22/triangular-numbers-mod-2n/
;;; contains a proof that triangular numbers mod 2^N visit every cell.

;;; The intent here - which may be impossible to realize - was to allow garbage-collection
;;; of FDEFNs whose name is not reachable.  I couldn't get it to do the right thing.
;;; e.g. (defmethod foo (x (y cons)) ...) creates mappings:
;;; (SB-PCL::FAST-METHOD FOO (T CONS)) -> #<SB-KERNEL:FDEFN (SB-PCL::FAST-METHOD FOO (T CONS))>
;;; (SB-PCL::SLOW-METHOD FOO (T CONS)) -> #<SB-KERNEL:FDEFN (SB-PCL::SLOW-METHOD FOO (T CONS))>
;;; where it seems like (unintern 'FOO) should allow both of those to get GCd.
;;; I suspect that it will require hanging those fancily named fdefns off the symbol
;;; FOO rather than having a global table.  Alternatively, that can be simulated by
;;; having GC preserve liveness of any element whenever the second item in the list
;;; comprising fdefn-name is an a-priori live symbol.  That will be more efficient than
;;; having a hash-table hanging off every symbol that names a method.
;;; e.g. both of the preceding names would be hanging off of FOO, as would others
;;; such as (FAST-METHOD FOO :AROUND (LIST INTEGER)) and a myriad of others.
;;; I suspect that any approach of hanging off the symbols will be space-inefficient
;;; and difficult to implement.

;;; At any rate, we can make use of the key-in-value nature of fdefns to halve
;;; the number of words required to store the name -> object mapping.
(defun get-fancily-named-fdefn (name constructor &aux (hash (globaldb-sxhashoid name)))
  (declare (type (or function null) constructor))
  (labels ((lookup (vector &aux (mask (1- (length vector)))
                                (index (logand hash mask))
                                (step 0)
                                (empty-cell nil))
             ;; Because rehash is forced well before the table becomes 100% full,
             ;; it should not be possible to loop infinitely here.
             (loop (let ((fdefn (svref vector index)))
                     (cond ((eql fdefn 0) ; not found
                            (return-from lookup (or empty-cell index)))
                           #+nil ((eql fdefn nil) ; smashed by GC
                                  (unless empty-cell (setq empty-cell index)))
                           ((equal (fdefn-name fdefn) name)
                            (return-from lookup fdefn))))
                   (setq index (logand (+ index (incf step)) mask))))
           (insert (hash item vector mask &aux (index (logand hash mask))
                                               (step 0)
                                               (empty-cell nil))
             (loop (case (svref vector index)
                    ((0) ; not found
                     (return (setf (svref vector (or empty-cell index)) item)))
                    #+nil ((nil) ; smashed by GC
                           (unless empty-cell (setq empty-cell index))))
                   (setq index (logand (+ index (incf step)) mask)))))
    (or (let ((result (lookup (car *fdefns*))))
          (when (fdefn-p result) result))
        (when constructor ; double-check w/lock before inserting
          (with-system-mutex (*fdefns-lock*)
            (let* ((fdefns *fdefns*)
                   (vector (car fdefns))
                   (result (lookup vector)))
              (if (fdefn-p result)
                  result
                  (let ((new-fdefn (funcall constructor name)))
                    (if (<= (incf (cdr fdefns)) (ash (length vector) -1)) ; under 50% full
                        ;; It might even be less full than that due to GC.
                        (setf (svref vector result) new-fdefn)
                        ;; The actual count is unknown without re-counting.
                        (let* ((count (count-if #'fdefn-p vector))
                               (new-size (power-of-two-ceiling
                                          (ceiling (* count 2))))
                               (new-vect (make-array new-size :initial-element 0))
                               (new-mask (1- new-size)))
                          (dovector (item vector)
                            (when (fdefn-p item)
                              (insert (globaldb-sxhashoid (fdefn-name item)) item
                                      new-vect new-mask)))
                          (insert hash new-fdefn new-vect new-mask)
                          (setf *fdefns* (cons new-vect (1+ count)))))
                    new-fdefn))))))))
