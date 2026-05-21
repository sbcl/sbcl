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
;;; interpreted, how does it work? A lazily materialized stub handles
;;; compiled callers, while this macro makes the wrapper work compiled or interpreted.
;;; Consider also that keyword-accepting functions could be inside
;;; (eval-when (:compile-toplevel) ...) called by a macroexpander in the same file.
;;;
;;; And anticipating the question of how forcing callers to pass all keywords becomes
;;; more efficient than just passing the supplied keywords: that relies on compiler
;;; magic in the backend: the compiler "passes" unsupplied keywords by not passing
;;; them, while still consuming a frame slot. The debugger is cautiously aware
;;; of this convention, and will not read unsupplied keyword arguments.

;;; Number of keywords below which we avoid using a bitmask to specify
;;; the values, instead preferring to pass an unbound-marker
(defconstant suppliedp-mask-min-keywords 4)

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

;;; We need -our- representation of the FUN-INFO defstruct to autogenerate
;;; the following predicate, which is never invoked during cross-compilation.
(defun unexceptional-fun-info-p (info)
  (macrolet ((all-null-slots ()
               (let ((slots
                      (map 'list #'dsd-accessor-name
                           (dd-slots (find-defstruct-description 'fun-info)))))
                 `(and ,@(mapcar (lambda (f) `(null (,f info)))
                                 (remove 'fun-info-attributes slots))))))
    (let* ((allowed
            (ir1-attributes flushable unsafely-flushable foldable movable dx-safe))
           (attributes (fun-info-attributes info)))
      (and (logtest attributes allowed) ; at least one of the allowed
           (zerop (logandc2 attributes allowed)) ; and at most those
           (all-null-slots)))))

;;; Try to convert a keyword-passing call to a positional call as a source-transform.
;;; Doing this in IR1 conversion rather than as a late IR1/IR2 optimization is
;;; deliberate: the primary reason callers use &KEY arguments is to avoid
;;; remembering argument order, so keywords are almost always literal symbols.
;;; Attempting partial parsing of mixed dynamic/constant keyword pairs, or
;;; waiting for macroexpansion/constant-propagation into keyword position,
;;; isn't worth the complexity.
;;;
;;; If the args after mandatory args are a well-formed plist and every indicator
;;; is literally a symbol (possibly quoted) accepted by the function, we rewrite
;;; the call to invoke (SPECIALIZED-XEP name &KEY n-req :k1 ... :kN) directly:
;;; - For 1..3 keywords, unsupplied slots receive +KEYWORD-ABSENT+ (emitted as
;;;   UNBOUND-MARKER).
;;; - For >= 4 keywords, unsupplied-bitmask fixnums (bit = 1 means unsupplied)
;;;   precede the keyword slots, and unsupplied slots receive +KEYWORD-POISON+
;;;   (elided by IR2's POISONING-MOVE).
;;; Duplicate keywords preserve leftmost-wins semantics while still evaluating
;;; all value forms in left-to-right order (binding ignored dummies as needed).
;;; We never discard unknown keys even with :ALLOW-OTHER-KEYS T, because under
;;; interactive redefinition the callee might later be edited to accept them.
;;; Symbols defined via DEFCONSTANT, or macros/symbol-macros in keyword position,
;;; simply fall through to the normal unspecialized entry point.
(defun keyword-to-boa-call (arg-spec form name env)
  (let* ((nreq (cadr arg-spec)) ; ARG-SPEC is (&KEY n-mandatory-args key1 ... keyN)
         (known-keys (cddr arg-spec))
         (kwdargs :fail))
    (when (and (proper-list-p (cdr form)) (>= (length (cdr form)) nreq))
      (let ((plist (nthcdr nreq (cdr form))))
        (when (evenp (length plist))
          (setq kwdargs nil)
          (loop for (keyword value) on plist by #'cddr
                do
            (acond ((position (cond ((keywordp keyword) keyword)
                                    ((typep keyword '(cons (eql quote) (cons symbol null)))
                                     (the symbol (cadr keyword)))
                                    (t 0))
                              known-keys)
                    (push (cons it value) kwdargs))
                   (t
                    (return (setq kwdargs :fail))))))))
    (when (eq kwdargs :fail)
      (return-from keyword-to-boa-call (values nil t)))
    (let* ((nkeys (length known-keys))
           (positional-kwds (make-array nkeys :initial-element 0))
           (permutation (make-array nkeys :initial-element -1 :element-type 'fixnum))
           (missing (make-array nkeys :element-type 'bit :initial-element 1))
           (ignore)
           (kwd-bindings)
           (masks))
      (let ((i -1))
        (dolist (kwdarg (nreverse kwdargs))
          (incf i)
          (destructuring-bind (position . value) kwdarg
            (let ((gensym
                   (cond ((not (eql (aref positional-kwds position) 0)) ; dup
                          (let ((s (make-symbol (format nil "DUMMY~D" (length ignore)))))
                            (push s ignore)
                            s))
                         (t
                          (unless (constantp value env) (setf (aref permutation position) i))
                          (setf (aref missing position) 0)
                          (setf (aref positional-kwds position)
                                (copy-symbol (nth position known-keys)))))))
              (push `(,gensym ,value) kwd-bindings)))))
      (when (>= nkeys suppliedp-mask-min-keywords)
        (do () ((zerop (length missing))) ; MISSING becomes one or more fixnums
          (let* ((slice (subseq missing 0 (min (length missing) sb-vm:n-fixnum-bits)))
                 ;; Keep all-supplied = 0 and sparse calls negative (-1 with supplied
                 ;; bits cleared) so common call-site masks fit in small immediates.
                 (bits (if (find 1 slice) -1 0)))
            (unless (eql bits 0)
              (dotimes (j (length slice))
                (when (= (sbit slice j) 0)
                  (setq bits (logandc2 bits (if (< j sb-vm:n-positive-fixnum-bits)
                                                (ash 1 j)
                                                most-negative-fixnum))))))
            (push bits masks)
            (setq missing (subseq missing (length slice))))))
      (let* ((permuted
              ;; If all non-constant arguments are consumed in the order as written
              ;; then we can forgo LET binding anything.
              (or ignore ; have to let-bind args anyway (probably)
                  (let ((order (delete -1 permutation)))
                    (and (> (length order) 1)
                         ;; You've got problems if this APPLY exceeds call-arguments-limit
                         (not (apply #'< (coerce order 'list)))))))
             (req-bindings
              (when permuted
                (loop for i from 0 below nreq for arg in (cdr form)
                      collect `(,(make-symbol (format nil "A~D" i)) ,arg))))
             (all-bindings
              (when permuted
                ;; NREVERSE is ok even though KWD-BINDINGS is referred to again below.
                ;; KWD-BINDINGS is only needed again if ELIDE-LET is true.
                (append req-bindings (nreverse kwd-bindings))))
             (all-args
              `(,@(if permuted (mapcar #'car req-bindings) (subseq (cdr form) 0 nreq))
                ,@(nreverse masks)
                ,@(map 'list (lambda (x)
                               (cond ((not (eql x 0))
                                      (if permuted x (cadr (assoc x kwd-bindings))))
                                     (masks '+keyword-poison+)
                                     (t '+keyword-absent+)))
                       positional-kwds)))
             (xep `(specialized-xep ,name ,@arg-spec)))
        ;; Avoid LET + IGNORE if all keywords are passed in order, w/o dups.
        (if (or all-bindings)
            `(let (,@all-bindings)
               ,@(when ignore `((declare (ignore ,@ignore))))
               (funcall #',xep ,@all-args))
            `(funcall #',xep ,@all-args))))))

(defun keyword-to-boa-transform-p (name)
  (unless (policy *lexenv* (= insert-step-conditions 3))
    (let ((specialization (fname-has-specialized-xep-p name)))
      (when (eq (car specialization) '&key)
        specialization))))

;;;; DEFUN expansion, ftype/DX derivation, and rekeywordifying stubs

(in-package "SB-IMPL")

(eval-when (:compile-toplevel :execute) ; don't need post-build
  (sb-xc:defmacro keyword-xep-mask-count (nkeys)
    (once-only ((nkeys nkeys))
      `(if (>= ,nkeys sb-c::suppliedp-mask-min-keywords) (ceiling ,nkeys sb-vm:n-fixnum-bits)
           0)))
  (sb-xc:defmacro xep-name-keys (xep-name)
    ;; If CDDDDR isn't my favorite function, I don't know what is!
    `(the list (cddddr ,xep-name))))

(defun keyword-xep-name-p (name)
  (and (typep name '(cons (eql specialized-xep))) (eq (third name) '&key)))

(defun keyword-xep-ftype (stem tail)
  (let* ((nmandatory (cadr tail))
         (nkeys (length (cddr tail)))
         (nmasks (keyword-xep-mask-count nkeys))
         (stem-type (global-ftype stem))
         (good-stem-p (and (fun-type-p stem-type)
                           (not (fun-type-wild-args stem-type))
                           (null (fun-type-optional stem-type))
                           (= (length (fun-type-required stem-type))
                              nmandatory))))
    (make-fun-type
     :required (append (if good-stem-p
                           (fun-type-required stem-type)
                           (make-list nmandatory :initial-element *universal-type*))
                       (make-list nmasks :initial-element (specifier-type 'fixnum))
                       (make-list nkeys :initial-element *universal-type*))
     :returns (if (fun-type-p stem-type)
                  (fun-type-returns stem-type)
                  *wild-type*))))

;;; Translate DXABLE-ARGS from an unspecialized keyword function (positional
;;; indices and keyword symbols) into purely positional indices for its
;;; (SPECIALIZED-XEP name &KEY nreq . keys) entry point.
(defun keyword-xep-dxable-args (specialized-name dxable-args)
  (destructuring-bind (nreq . keys) (cdddr specialized-name)
    (declare (list keys))
    (let ((nmasks (keyword-xep-mask-count (length keys))))
      (mapcar (lambda (x)
                (if (symbolp x)
                    (+ nreq nmasks (the index (position x keys)))
                    x))
              dxable-args))))

(defun sb-c::apply-keyword-specialized-xep (specialized-name args)
  (destructuring-bind (nreq . keys) (cdddr specialized-name)
    (declare (list keys))
    ;; Keyword to BOA source transform would not transform to a wrong number
    ;; of arguments, so we don't need to be super cautious.
    ;; Also there's a HANDLER-CASE wrapping this from CAREFUL-CALL just in case.
    (apply (or (fboundp specialized-name)
               (rekeywordifying-closure specialized-name))
           (if (< (length keys) sb-c::suppliedp-mask-min-keywords)
               ;; For few keywords, translate our compile-time proxy marker that
               ;; represents missing keywords into the physical representation
               ;; that the function expects.
               (append (subseq args 0 nreq)
                       (substitute-if (make-unbound-marker)
                                      #'sb-c::keyword-absent-p (nthcdr nreq args)))
               ;; Otherwise we're good to go.
               args))))

;;; DEFSTRUCT has too much magic for automatic keyword-to-boa transform, e.g. uninitialized
;;; slots due to &AUX with no initform.  unboxed xeps seem to support structure constructors
;;; but only if you dare to tread near the edge of legality: you have to proclaim an ftype
;;; prior to compiling a defstruct, which paradoxically warns that you are clobbering
;;; a structure constructor. Maybe some day try enabling this for constructors.
(defun keyword-specialized-xep-p (lambda-list-parts name env decls)
  (and (typep name '(or symbol (cons (eql setf) (cons symbol null))))
       (not (let ((policy (if env
                              (sb-c::%coerce-to-policy env)
                              sb-c::*policy*)))
              (dolist (decl decls)
                (dolist (spec (cdr decl))
                  (when (and (typep spec '(cons (eql optimize)))
                             (proper-list-p (cdr spec)))
                    (handler-bind ((warning #'muffle-warning))
                      (setq policy (sb-c::process-optimize-decl spec policy))))))
              (sb-c:policy policy (= sb-c:insert-step-conditions 3))))
       (destructuring-bind (llks required optional rest keys . ignore) lambda-list-parts
         (declare (ignore optional rest ignore))
         (let ((nreq (length required))
               (nkeys (length keys)))
           (when (and keys ; >= 1 &KEY arg - presence of &KEY by itself is inadequate
                      (< nreq 1000)
                      (< nkeys 1000)
                      (< (+ nreq (* 2 nkeys)) 2000)
                      (not (logtest llks (lambda-list-keyword-mask '(&optional &rest &more))))
                      (let ((info (info :function :info name)))
                        (or (null info) (sb-c::unexceptional-fun-info-p info))))
             (collect ((keywords) (vars))
               (dolist (r required) (vars r))
               (dolist (spec keys)
                 (multiple-value-bind (key var default sup-p) (parse-key-arg-spec spec)
                   (declare (ignore default))
                   (keywords key)
                   (vars var)
                   (when sup-p (vars (car sup-p)))))
               ;; Require semantic correctness- no repeated keywords or lambda vars.
               (and (= (length (remove-duplicates (keywords))) nkeys)
                    (= (length (remove-duplicates (vars))) (length (vars)))
                    ;; A keyword named :allow-other-keys is too fubar to bother with.
                    (not (memq :allow-other-keys (keywords)))
                    ;; The result of the predicate is (&KEY n-required key1 ... keyN)
                    `(&key ,nreq ,@(keywords)))))))))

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
;;;      specializations without eagerly compiling an XEP. Installing this closure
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
    ;; KEYWORD-SPECIALIZED-XEP-P refuses keyword-to-BOA transforms when the
    ;; function takes an absurdly large number of args in total.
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


(defun extract-declared-arg-types (decls req allowed-keys kwd-vars allow)
  (let ((var-types (mapcar #'list (append req kwd-vars))))
    (dolist (decl decls)
      (dolist (raw-spec (cdr decl))
        (binding* ((raw-spec (and (consp raw-spec) (neq (car raw-spec) 'values) raw-spec)
                             :exit-if-null)
                   (spec (sb-c::canonized-decl-spec raw-spec))
                   (tail (and (eq (car spec) 'type) (cdr spec)) :exit-if-null))
          (dolist (var (cdr tail))
            (awhen (assq var var-types)
              (push (car tail) (cdr it)))))))
    (flet ((var-type (v)
             (let ((ts (nreverse (cdr (assq v var-types)))))
               (cond ((null ts) t)
                     ((null (cdr ts)) (car ts))
                     (t `(and ,@ts))))))
      (list (mapcar #'var-type req)
            (mapcar (lambda (k v) (cons k (var-type v)))
                    allowed-keys kwd-vars)
            allow))))

;;; Transform a DEFUN accepting &KEY (and no &OPTIONAL/&REST/&MORE) into a
;;; pair of entry points:
;;; - A strictly positional (SPECIALIZED-XEP name &KEY n-req :k1 ... :kN)
;;;   entry point containing the actual body, called directly by callers
;;;   rewritten by KEYWORD-TO-BOA-CALL.
;;; - The ordinary entry point under NAME, which parses &REST via
;;;   WITH-PARSED-KEYWORDS and tail-calls the positional XEP.
;;;
;;; Unsupplied-argument representation:
;;; - For 1..3 keywords (< SUPPLIEDP-MASK-MIN-KEYWORDS), each keyword is passed
;;;   positionally, with UNBOUND-MARKER indicating absence. Call sites pass the
;;;   compile-time proxy +KEYWORD-ABSENT+ (which IR2 emits as UNBOUND-MARKER),
;;;   distinguishing an intentional absent-arg sentinel from a genuine unbound
;;;   value in the compiler.
;;; - For >= 4 keywords, one or more N-FIXNUM-BITS-wide bitmasks (U0..Un,
;;;   including the sign bit) precede the keyword parameters, with bit = 1
;;;   meaning unsupplied and 0 meaning supplied (so supplying every keyword
;;;   passes mask 0, and LOGBITP has the same sense as UNBOUND-MARKER-P).
;;;   Call sites pass +KEYWORD-POISON+ for unsupplied slots, which IR2 lowers
;;;   via POISONING-MOVE (a no-op) so the caller doesn't even move a value into
;;;   those argument locations; the callee only reads a slot when its mask bit
;;;   is 0, and the debugger guards those slots via POISONED-KEYWORD-XEP-VAR-P.
(defun keyword-to-boa-defun (name lambda-list lambda-list-parts specialized-name decls doc
                                  forms source-form &optional extra-info)
  (declare (ignorable source-form))
  (destructuring-bind (llks req opt rest keys aux . ignore) lambda-list-parts
    (declare (ignore opt rest ignore))
    (let* ((nkeys (length keys))
           (allowed-keys (mapcar #'parse-key-arg-spec keys))
           (nmask (keyword-xep-mask-count nkeys))
           (kwd-vars (mapcar (lambda (x) (nth-value 1 (parse-key-arg-spec x))) keys))
           (kwd-params (mapcar #'copy-symbol kwd-vars))
           (req-params (mapcar #'copy-symbol req))
           ;; U0..Un are the "unsupplied" masks. Passing "unsupplied" rather than "supplied"
           ;; has two nice consequences:
           ;; - (LOGBITP j mask) and (UNBOUND-MARKER-P val) have the same sense,
           ;;   otherwise you'd have to invert one or the other.
           ;; - if you always pass all keywords, then the mask is 0.
           (masks (loop for i below nmask collect (make-symbol (format nil "U~D" i))))
           (bind 'let*)
           (bound-vars nil)
           (declared-ftype (and (eq (info :function :where-from name) :declared)
                                (global-ftype name)))
           (declared-keys (and (fun-type-p declared-ftype)
                               (fun-type-keyp declared-ftype)
                               (fun-type-keywords declared-ftype)))
           (explicit-check
            (loop for d in decls
                  thereis (loop for s in (cdr d)
                                when (typep s '(cons (eql sb-c::explicit-check)))
                                  return (or (cdr s) t))))
           (defaulting-forms
            (let ((idx -1))
              (mapcar
               (lambda (spec param)
                 (binding* (((word bit) (floor (incf idx) sb-vm:n-fixnum-bits))
                            ((key var default sup-p-var) (parse-key-arg-spec spec))
                            (ki (and declared-keys
                                     (neq explicit-check t)
                                     (not (memq var explicit-check))
                                     (find key declared-keys :key #'key-info-name)))
                            (checked-param
                             (if (and ki (neq (key-info-type ki) *universal-type*))
                                 `(the ,(type-specifier (key-info-type ki)) ,param)
                                 param))
                            (missing (if masks
                                         `(logbitp ,bit ,(nth word masks))
                                         `(unbound-marker-p ,param)))
                            (default (if (consp spec)
                                         `(sb-c::with-source-form ,spec ,default)
                                         default)))
                   (push var bound-vars)
                   (cond (sup-p-var
                          (push (car sup-p-var) bound-vars)
                          (setq bind 'binding*)
                          `((,var ,(car sup-p-var))
                            (if ,missing (values ,default nil) (values ,checked-param t))))
                         (t
                          `(,var (if ,missing ,default ,checked-param))))))
               keys kwd-params)))
           (allow (ll-kwds-allowp llks))
           (param-map (pairlis kwd-vars kwd-params)))
      (dolist (a aux)
        (push (if (consp a) (car a) a) bound-vars))
      ;; Free SPECIAL declarations must not apply to &KEY/&AUX initforms
      ;; (CLHS 3.3.4), so move any SPECIAL symbol not in REQ into VAR-DECLS
      ;; inside the LET*/BINDING* rather than LAMBDA-DECLS outside it.
      (dolist (decl decls)
        (dolist (spec (cdr decl))
          (when (and (typep spec '(cons (eql special)))
                     (proper-list-p (cdr spec)))
            (dolist (sym (cdr spec))
              (when (and (symbolp sym) (not (memq sym req)))
                (pushnew sym bound-vars))))))
      (multiple-value-bind (var-decls lambda-decls)
          (extract-var-decls decls bound-vars)
        (setq lambda-decls
              (mapcar (lambda (decl)
                        `(declare ,@(mapcar (lambda (spec)
                                              (if (eq (car spec) 'sb-c::explicit-check)
                                                  `(sb-c::explicit-check
                                                    ,@(mapcar (lambda (x)
                                                                (or (cdr (assq x param-map)) x))
                                                              (cdr spec)))
                                                  spec))
                                            (cdr decl))))
                      lambda-decls))
        (let ((body-safety
               ;; Forward any SAFETY declaration from the DEFUN body onto the wrapper
               ;; so WITH-PARSED-KEYWORDS sees (zerop safety) matching CONVERT-MORE-ENTRY,
               ;; without forwarding DEBUG (which can inhibit tail-calling XEP).
               (let ((s nil))
                 (dolist (decl lambda-decls s)
                   (dolist (spec (cdr decl))
                     (when (and (typep spec '(cons (eql optimize)))
                                (proper-list-p (cdr spec)))
                       (dolist (elt (cdr spec))
                         (cond ((eq elt 'safety) (setq s 3))
                               ((typep elt '(cons (eql safety) (cons (integer 0 3) null)))
                                (setq s (second elt)))))))))))
          `(let ((xep
                  (lambda (,@req ,@masks ,@kwd-params)
                    (declare (sb-c::lambda-for-defun ,specialized-name))
                    ,@lambda-decls
                    ;(declare (sb-c::source-form ,source-form))
                    (,bind (,@(mapcar (lambda (x) `(,x (truly-the fixnum ,x))) masks)
                            ,@defaulting-forms
                            ,@aux)
                      ,@(when var-decls (list var-decls))
                      (block ,(fun-name-block-name name) ,@forms)))))
             ;; if an FTYPE was proclaimed, this muffle is needed to silence two warnings
             ;; "The definition doesn't have &KEY arguments, but previous declaration does."
             ;; "The definition has &REST argument, but previous declaration doesn't."
             (declare (muffle-conditions style-warning))
             (sb-impl::%defun-specialized-xep
              ',name
              #'(lambda (,@req-params &rest rest)
                  (declare (sb-c::lambda-for-defun ,name))
                  ,@(when *top-level-form-p* '((declare (sb-c::top-level-form))))
                  ,@(when body-safety `((declare (optimize (safety ,body-safety)))))
                  (declare (sb-c::lambda-list ,lambda-list)
                           (sb-c::defined-arg-types
                            ,(extract-declared-arg-types decls req allowed-keys kwd-vars allow)))
                  ,@(when doc (list doc))
                  (sb-c:with-parsed-keywords (,masks ,kwd-params ,(coerce allowed-keys 'vector)
                                              rest ,allow)
                    (funcall xep ,@req-params ,@masks ,@kwd-params)))
              xep
              ',(cddr specialized-name)
              ,@(when extra-info `(,extra-info)))))))))

;;;; Debugger support for poisoned unsupplied keyword slots

(in-package "SB-DI")

;;; Return T if DEBUG-VAR in FRAME is an incoming keyword parameter of a
;;; mask-using SPECIALIZED-XEP whose slot may be uninitialized (poisoned)
;;; because the corresponding unsupplied-mask bit is set or the mask
;;; variable is not validly readable at FRAME's code location.
(defun poisoned-keyword-xep-var-p (debug-var frame)
  (binding* ((df (frame-debug-fun frame))
             (nil (and (compiled-debug-fun-p df) (compiled-debug-var-p debug-var))
                  :exit-if-null)
             (name (debug-fun-name df))
             (nil (sb-impl::keyword-xep-name-p name) :exit-if-null)
             (n-req (fourth name))
             (nkeys (length (sb-impl::xep-name-keys name)))
             (nmasks (keyword-xep-mask-count nkeys))
             (nil (and (typep n-req 'index) (plusp nmasks)) :exit-if-null)
             (ll (handler-case (compiled-debug-fun-lambda-list df)
                   (lambda-list-unavailable () nil)))
             (offset (if (eq (debug-fun-kind df) :external) 1 0))
             (kw-start (+ offset n-req nmasks)))
    ;; Once we know this frame is a mask-using keyword XEP, the conservative assumption,
    ;; if we cannot inspect a lambda list, is that DEBUG-VAR is *not* OK to read.
    (when (or (null ll) (/= (length ll) (+ kw-start nkeys)))
      (return-from poisoned-keyword-xep-var-p t))
    (binding* ((pos (position debug-var ll :start kw-start) :exit-if-null)
               ((quo rem) (floor (- pos kw-start) sb-vm:n-fixnum-bits))
               (mask-var (nth (+ offset n-req quo) ll))
               (loc (frame-code-location frame)))
      ;; It is not a readable location if any of these are true:
      (or (not (compiled-debug-var-p mask-var)) ; no compiled-debug-var
          (neq (compiled-debug-var-validity mask-var loc) :valid) ; not valid
          (let ((mask (access-compiled-debug-var-slot mask-var frame)))
            (or (not (fixnump mask)) ; not a good mask
                (logbitp rem mask))))))) ; not supplied

(in-package "SB-DEBUG")

;;; Decode arguments for a keyword-specialized XEP frame:
;;;   (SB-INT:SPECIALIZED-XEP stem &KEY n-req :k1 ... :kN)
;;; Its lambda list has positional layout:
;;;   [arg-count (if :external)] req_0..req_{n-req-1} [U0..U_{nmasks-1}] K0..K_{nkeys-1}
;;; When nmasks > 0, bit j of mask word q is 1 iff keyword j was unsupplied,
;;; in which case its slot is uninitialized (poisoned) and must not be read.
;;; When nmasks = 0, unsupplied keywords hold UNBOUND-MARKER.
(defun keyword-xep-frame-args-as-list (frame debug-fun limit
                                       &aux (name (sb-di:debug-fun-name debug-fun)))
  (unless (sb-impl::keyword-xep-name-p name)
    (return-from keyword-xep-frame-args-as-list (values nil nil)))
  (when (zerop limit)
    (return-from keyword-xep-frame-args-as-list (values nil t)))
  (let* ((n-req (the index (fourth name)))
         (keywords (sb-impl::xep-name-keys name))
         (nkeys (length keywords))
         (externalp (eq (sb-di:debug-fun-kind debug-fun) :external))
         (nmasks (keyword-xep-mask-count nkeys))
         (ll (sb-di:debug-fun-lambda-list debug-fun)))
    (unless (= (length ll) (+ (if externalp 1 0) n-req nmasks nkeys))
      (return-from keyword-xep-frame-args-as-list (values nil nil)))
    (let ((location (sb-di:frame-code-location frame))
          (tail (if externalp (cdr ll) ll))
          (masks (when (plusp nmasks) (make-array nmasks :initial-element nil))))
      (collect ((result))
        (macrolet ((emit (&rest items)
                     `(progn (result ,@items)
                             (when (zerop (decf limit))
                               (return-from keyword-xep-frame-args-as-list
                                 (values (result) t))))))
          (when externalp
            ;; CLEAN-XEP will strip the leading arg-count slot.
            (result (make-unprintable-object "unused argument")))
          (dotimes (i n-req)
            (emit (frame-call-arg (pop tail) location frame)))
          (dotimes (m nmasks)
            (let* ((elt (pop tail))
                   (val (and (sb-di::compiled-debug-var-p elt)
                             (eq (sb-di:debug-var-validity elt location) :valid)
                             (sb-di::access-compiled-debug-var-slot elt frame))))
              (when (fixnump val)
                (setf (svref masks m) val))))
          (loop for key in keywords
                for elt in tail
                for i from 0
                when masks
                do (multiple-value-bind (quo rem) (floor i sb-vm:n-fixnum-bits)
                     (let ((mask (svref masks quo)))
                       (cond ((null mask)
                              ;; Mask unavailable: slot may be poisoned, do not read it.
                              (emit key (make-unprintable-object
                                         (if (eq elt :deleted)
                                             "unused argument"
                                             "unavailable argument"))))
                             ((logbitp rem mask)) ; unsupplied (poisoned)
                             (t
                              (emit key (frame-call-arg elt location frame))))))
                else do
                (let ((val (frame-call-arg elt location frame)))
                  (unless (unbound-marker-p val)
                    (emit key val)))))
        (values (result) t)))))

(defun keyword-xep-frame-nth-arg (frame n)
  (let ((df (sb-di:frame-debug-fun frame)))
    (multiple-value-bind (kw-args handled-p)
        (handler-case
            (keyword-xep-frame-args-as-list frame df call-arguments-limit)
          (sb-di:lambda-list-unavailable ()
            (error "No argument values are available.")))
      (when handled-p
        (when (eq (sb-di:debug-fun-kind df) :external)
          (pop kw-args))
        (unless (and (typep n 'index) (< n (length kw-args)))
          (error "The argument specification ~S is out of range." n))
        (let ((val (nth n kw-args)))
          (if (unprintable-object-p val)
              (error "invalid argument value")
              (values val t)))))))

;;; Decode incoming full-call-site arguments for a keyword-specialized XEP
;;; without reading poisoned unsupplied keyword slots.
(defun call-site-keyword-xep-args (frame debug-fun pointer
                                   &aux (name (sb-di:debug-fun-name debug-fun)))
  (unless (sb-impl::keyword-xep-name-p name)
    (return-from call-site-keyword-xep-args (values nil nil)))
  (let* ((n-req (the index (fourth name)))
         (keywords (sb-impl::xep-name-keys name))
         (nkeys (length keywords))
         (escaped (sb-di::compiled-frame-escaped frame))
         (nmasks (keyword-xep-mask-count nkeys))
         (masks (when (plusp nmasks) (make-array nmasks))))
    (collect ((result))
      (dotimes (i n-req)
        (result (sb-di::sub-access-debug-var-slot
                 pointer (sb-c:standard-arg-location-sc i) escaped)))
      (dotimes (i nmasks)
        (setf (svref masks i)
              (sb-di::sub-access-debug-var-slot
               pointer (sb-c:standard-arg-location-sc (+ n-req i)) escaped)))
      (loop for key in keywords
            for i from 0
            for arg-idx from (+ n-req nmasks)
            when masks
            do (multiple-value-bind (quo rem) (floor i sb-vm:n-fixnum-bits)
                 (let ((mask (svref masks quo)))
                   (cond ((not (fixnump mask))
                          (result key (make-unprintable-object "unavailable argument")))
                         ((logbitp rem mask)) ; unsupplied
                         (t
                          (result key
                                  (sb-di::sub-access-debug-var-slot
                                   pointer (sb-c:standard-arg-location-sc arg-idx)
                                   escaped))))))
            else do
            (let ((val (sb-di::sub-access-debug-var-slot
                        pointer (sb-c:standard-arg-location-sc arg-idx)
                        escaped)))
              (unless (unbound-marker-p val)
                (result key val))))
      (values (result) t))))
