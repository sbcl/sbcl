;;;; This file contains code which does the translation of lambda
;;;; forms from Lisp code to the first intermediate representation
;;;; (IR1).

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

;;;; LAMBDA hackery

;;;; Note: Take a look at the compiler-overview.tex section on "Hairy
;;;; function representation" before you seriously mess with this
;;;; stuff.
(declaim (start-block ir1-convert-lambda ir1-convert-lambda-body
                      ir1-convert-keyword-xep
                      ir1-convert-aux-bindings varify-lambda-arg))

;;; Return a VAR structure for NAME, filling in info if it is globally
;;; special. If it is losing, we punt with a COMPILER-ERROR.
(defun varify-lambda-arg (name &optional source-form)
  (declare (type symbol name))
  (case (info :variable :kind name)
    (:special
     (let ((variable (find-free-var name)))
       (make-lambda-var name
                        :type (leaf-type variable)
                        :where-from (leaf-where-from variable)
                        :specvar variable)))
    (t
     (make-lambda-var name
                      :source-form source-form))))

;;; Parse a lambda list into a list of VAR structures, stripping off
;;; any &AUX bindings. Each arg name is checked for legality, and
;;; duplicate names are checked for. If an arg is globally special,
;;; the var is marked as :SPECIAL instead of :LEXICAL. &KEY,
;;; &OPTIONAL and &REST args are annotated with an ARG-INFO structure
;;; which contains the extra information. If we hit something losing,
;;; we bug out with COMPILER-ERROR. These values are returned:
;;;  1. a list of the var structures for each top level argument;
;;;  2. a flag indicating whether &KEY was specified;
;;;  3. a flag indicating whether other &KEY args are allowed;
;;;  4. a list of the &AUX variables; and
;;;  5. a list of the &AUX values.
(declaim (ftype (sfunction (list) (values list list list fixnum
                                          t t t t t))
                make-lambda-vars))
(defun make-lambda-vars (list)
  (multiple-value-bind (llks required optional rest/more keys aux)
      (multiple-value-call #'check-lambda-list-names (parse-lambda-list list))
    (collect ((vars)
              (aux-vars)
              (aux-vals))
      (flet ((add-var (name &optional source-form)
               (let ((var (varify-lambda-arg name)))
                 (setf (lambda-var-source-form var) source-form)
                 (vars var)
                 var))
             (add-info (var kind &key (default nil defaultp) suppliedp-var key)
               (let ((info (make-arg-info kind)))
                 (when defaultp
                   (setf (arg-info-default info) default
                         (arg-info-default-p info) t))
                 (when suppliedp-var
                   (let ((var (varify-lambda-arg suppliedp-var)))
                     (setf (arg-info-supplied-p info) var
                           (leaf-defined-type var) (specifier-type 'boolean))))
                 (when key
                   (setf (arg-info-key info) key))
                 (setf (lambda-var-arg-info var) info))))
        ;; Required
        (mapc #'add-var required)
        ;; Optional
        (dolist (spec optional)
          (multiple-value-bind (name default suppliedp-var defaultp)
              (parse-optional-arg-spec spec)
            (apply #'add-info (add-var name) :optional
                   :suppliedp-var (first suppliedp-var)
                   (when defaultp (list :default default)))))
        ;; Rest/more
        (when rest/more
          (mapc (lambda (name kind)
                  (add-info (add-var name) kind))
                rest/more (let ((morep (eq (ll-kwds-restp llks) '&more)))
                            (if morep '(:more-context :more-count) '(:rest)))))
        ;; Keys
        (dolist (spec keys)
          (multiple-value-bind (keyword name default suppliedp-var defaultp)
              (parse-key-arg-spec spec)
            (apply #'add-info (add-var name spec) :keyword
                   :suppliedp-var (first suppliedp-var)
                   :key keyword
                   (when defaultp (list :default default)))))
        ;; Aux
        (dolist (spec aux)
          (multiple-value-bind (name val)
              (if (atom spec) spec (values (car spec) (cadr spec)))
            (let ((var (varify-lambda-arg name)))
              (aux-vars var)
              (aux-vals val))))

        (values (vars) (aux-vars) (aux-vals)
                llks
                required optional rest/more keys aux)))))

;;; This is similar to IR1-CONVERT-PROGN-BODY except that we
;;; sequentially bind each AUX-VAR to the corresponding AUX-VAL before
;;; converting the body. If there are no bindings, just convert the
;;; body, otherwise do one binding and recurse on the rest.
;;;
;;; FIXME: This could and probably should be converted to use
;;; SOURCE-NAME and DEBUG-NAME. But I (WHN) don't use &AUX bindings,
;;; so I'm not motivated. Patches will be accepted...
(defun ir1-convert-aux-bindings (start next result body aux-vars aux-vals
                                 post-binding-lexenv &key value-source-forms)
  (declare (type ctran start next) (type (or lvar null) result)
           (list body aux-vars aux-vals))
  (if (null aux-vars)
      (let ((*lexenv* (make-lexenv :vars post-binding-lexenv)))
        (ir1-convert-progn-body start next result body))
      (let ((ctran (make-ctran))
            (fun-lvar (make-lvar))
            (fun (ir1-convert-lambda-body body
                                          (list (first aux-vars))
                                          :aux-vars (rest aux-vars)
                                          :aux-vals (rest aux-vals)
                                          :post-binding-lexenv post-binding-lexenv
                                          :debug-name (debug-name
                                                       '&aux-bindings
                                                       (mapcar #'leaf-source-name
                                                               aux-vars))
                                          :value-source-forms (rest value-source-forms))))
        (reference-leaf start ctran fun-lvar fun)
        (ir1-convert-combination-args fun-lvar ctran next result
                                      (list (first aux-vals))
                                      :arg-source-forms (list (first value-source-forms)))))
  (values))

;;; This is similar to IR1-CONVERT-PROGN-BODY except that code to bind
;;; the SPECVAR for each SVAR to the value of the variable is wrapped
;;; around the body. If there are no special bindings, we just convert
;;; the body, otherwise we do one special binding and recurse on the
;;; rest.
;;;
;;; We make a cleanup and introduce it into the lexical
;;; environment. If there are multiple special bindings, the cleanup
;;; for the blocks will end up being the innermost one. We force NEXT
;;; to start a block outside of this cleanup, causing cleanup code to
;;; be emitted when the scope is exited.
(defun ir1-convert-special-bindings
    (start next result body aux-vars aux-vals svars post-binding-lexenv
     &key value-source-forms)
  (declare (type ctran start next) (type (or lvar null) result)
           (list body aux-vars aux-vals svars))
  (cond
   ((null svars)
    (ir1-convert-aux-bindings start next result body aux-vars aux-vals
                              post-binding-lexenv
                              :value-source-forms value-source-forms))
   (t
    (ctran-starts-block next)
    (let ((cleanup (make-cleanup :special-bind))
          (var (first svars))
          (bind-ctran (make-ctran))
          (cleanup-ctran (make-ctran)))
      (ir1-convert start bind-ctran nil
                   `(%special-bind ',(lambda-var-specvar var) ,var))
      (setf (cleanup-mess-up cleanup) (ctran-use bind-ctran))
      (let ((*lexenv* (make-lexenv :cleanup cleanup)))
        (ir1-convert bind-ctran cleanup-ctran nil '(%cleanup-point))
        (ir1-convert-special-bindings cleanup-ctran next result
                                      body aux-vars aux-vals
                                      (rest svars)
                                      post-binding-lexenv
                                      :value-source-forms value-source-forms)))))
  (values))

;;; Create a lambda node out of some code, returning the result. The
;;; bindings are specified by the list of VAR structures VARS. We deal
;;; with adding the names to the LEXENV-VARS for the conversion. The
;;; result is added to the NEW-FUNCTIONALS in the *CURRENT-COMPONENT*
;;; and linked to the component head and tail.
;;;
;;; We detect special bindings here, replacing the original VAR in the
;;; lambda list with a temporary variable. We then pass a list of the
;;; special vars to IR1-CONVERT-SPECIAL-BINDINGS, which actually emits
;;; the special binding code.
;;;
;;; We ignore any ARG-INFO in the VARS, trusting that someone else is
;;; dealing with &NONSENSE, except for &REST vars with DYNAMIC-EXTENT.
;;;
;;; AUX-VARS is a list of VAR structures for variables that are to be
;;; sequentially bound. Each AUX-VAL is a form that is to be evaluated
;;; to get the initial value for the corresponding AUX-VAR.
(defun ir1-convert-lambda-body (body
                                vars
                                &key
                                aux-vars
                                aux-vals
                                (source-name '.anonymous.)
                                debug-name
                                (note-lexical-bindings t)
                                post-binding-lexenv
                                local-policy
                                value-source-forms)
  (declare (list body vars aux-vars aux-vals))

  (let* ((bind (make-bind))
         (lambda (make-clambda :vars vars
                              :bind bind
                              :%source-name source-name
                              :%debug-name debug-name
                              :lexenv (if local-policy
                                          (make-lexenv :policy local-policy)
                                          *lexenv*)))
         (result-ctran (make-ctran))
         (result-lvar (make-lvar))
         dynamic-extent)
    ;; just to check: This function should fail internal assertions if
    ;; we didn't set up a valid debug name above.
    ;;
    ;; (In SBCL we try to make everything have a debug name, since we
    ;; lack the omniscient perspective the original implementors used
    ;; to decide which things didn't need one.)
    (functional-debug-name lambda)

    (setf (lambda-home lambda) lambda)
    (collect ((svars)
              (new-venv nil cons))

      (dolist (var vars)
        ;; As far as I can see, LAMBDA-VAR-HOME should never have
        ;; been set before. Let's make sure. -- WHN 2001-09-29
        (aver (not (lambda-var-home var)))
        (setf (lambda-var-home var) lambda)
        (when (leaf-dynamic-extent var)
          (unless dynamic-extent
            (setq dynamic-extent (make-dynamic-extent))
            (setf (bind-dynamic-extent bind) dynamic-extent)
            (setf (dynamic-extent-cleanup dynamic-extent)
                  (make-cleanup :dynamic-extent dynamic-extent))
            (push dynamic-extent (lambda-dynamic-extents lambda))))
        (let ((specvar (lambda-var-specvar var)))
          (cond (specvar
                 (svars var)
                 (new-venv (cons (leaf-source-name specvar) specvar)))
                (t
                 (when note-lexical-bindings
                   (note-lexical-binding (leaf-source-name var)))
                 (new-venv (cons (leaf-source-name var) var))))))

      (let ((*lexenv* (make-lexenv :vars (new-venv)
                                   :lambda lambda
                                   :cleanup nil)))
        (setf (bind-lambda bind) lambda)
        (setf (node-lexenv bind) *lexenv*)
        (when dynamic-extent
          (setf (node-lexenv dynamic-extent) *lexenv*))

        (let ((block (ctran-starts-block result-ctran)))
          (declare (inline make-return))
          (let ((return (make-return result-lvar lambda))
                (tail-set (make-tail-set (list lambda))))
            (setf (lambda-tail-set lambda) tail-set)
            (setf (lambda-return lambda) return)
            (setf (lvar-dest result-lvar) return)
            (link-node-to-previous-ctran return result-ctran)
            (setf (block-last block) return))
          (link-blocks block (component-tail *current-component*)))

        (with-component-last-block (*current-component*
                                    (ctran-block result-ctran))
          (let ((prebind-ctran (make-ctran))
                (postbind-ctran (make-ctran))
                (start-ctran (if dynamic-extent
                                 (make-ctran)
                                 nil))
                (*lexenv* (if dynamic-extent
                              (make-lexenv
                               :default *lexenv*
                               :cleanup
                               (dynamic-extent-cleanup dynamic-extent))
                              *lexenv*)))
            (ctran-starts-block prebind-ctran)
            (link-node-to-previous-ctran bind prebind-ctran)
            (use-ctran bind postbind-ctran)
            (when dynamic-extent
              (link-node-to-previous-ctran dynamic-extent postbind-ctran)
              (use-ctran dynamic-extent start-ctran))
            (ir1-convert-special-bindings (or start-ctran postbind-ctran)
                                          result-ctran
                                          result-lvar body
                                          aux-vars aux-vals (svars)
                                          post-binding-lexenv
                                          :value-source-forms value-source-forms)))))

    (link-blocks (component-head *current-component*) (node-block bind))
    (push lambda (component-new-functionals *current-component*))

    lambda))

;;; Entry point CLAMBDAs have a special kind
(defun register-entry-point (entry dispatcher)
  (declare (type clambda entry)
           (type optional-dispatch dispatcher))
  (setf (functional-kind entry) (functional-kind-attributes optional))
  (setf (leaf-ever-used entry) t)
  (setf (lambda-optional-dispatch entry) dispatcher)
  entry)

;;; Create the actual entry-point function for an optional entry
;;; point. The lambda binds copies of each of the VARS, then calls FUN
;;; with the argument VALS and the DEFAULTS. Presumably the VALS refer
;;; to the VARS by name. The VALS are passed in the reverse order.
;;;
;;; If any of the copies of the vars are referenced more than once,
;;; then we mark the corresponding var as EVER-USED to inhibit
;;; "defined but not read" warnings for arguments that are only used
;;; by default forms.
(defun convert-optional-entry (fun vars vals defaults name)
  (declare (type clambda fun) (list vars vals defaults))
  (let* ((fvars (reverse vars))
         (arg-vars (mapcar (lambda (var)
                             (make-lambda-var
                              (leaf-source-name var)
                              :type (leaf-type var)
                              :where-from (leaf-where-from var)
                              :specvar (lambda-var-specvar var)))
                           fvars))
         (fun (collect ((default-bindings)
                        (default-vals))
                (dolist (default defaults)
                  (if (constantp default)
                      (default-vals default)
                      (let ((var (gensym)))
                        (default-bindings `(,var ,default))
                        (default-vals var))))
                (let ((bindings (default-bindings))
                      (call
                       `(locally
                         ;; See lengthy comment at top of 'seqtran'
                         ;; as to why muffling is not done during xc.
                            #-sb-xc-host
                            (declare (muffle-conditions code-deletion-note))
                          (%funcall ,fun ,@(reverse vals) ,@(default-vals)))))
                  (ir1-convert-lambda-body (if bindings
                                               `((let (,@bindings) ,call))
                                               `(,call))
                                          arg-vars
                                          ;; FIXME: Would be nice to
                                          ;; share these names instead
                                          ;; of consing up several
                                          ;; identical ones. Oh well.
                                          :debug-name (debug-name
                                                       '&optional-processor
                                                       name)
                                          :note-lexical-bindings nil)))))
    (mapc (lambda (var arg-var)
            (when (cdr (leaf-refs arg-var))
              (setf (leaf-ever-used var) t)))
          fvars arg-vars)
    fun))

;;; This function deals with supplied-p vars in optional arguments. If
;;; there is no supplied-p arg, then we just call
;;; IR1-CONVERT-HAIRY-ARGS on the remaining arguments, and generate a
;;; optional entry that calls the result. If there is a supplied-p
;;; var, then we add it into the default vars and throw a T into the
;;; entry values. The resulting entry point function is returned.
(defun generate-optional-default-entry (res default-vars default-vals
                                        entry-vars entry-vals
                                        vars supplied-p-p body
                                        aux-vars aux-vals
                                        source-name debug-name
                                        force post-binding-lexenv)
  (declare (type optional-dispatch res)
           (list default-vars default-vals entry-vars entry-vals vars body
                 aux-vars aux-vals))
  (let* ((arg (first vars))
         (arg-name (leaf-source-name arg))
         (info (lambda-var-arg-info arg))
         (default (arg-info-default info))
         (supplied-p (arg-info-supplied-p info))
         (force (or force
                    (not (constantp (arg-info-default info)))))
         (ep (if supplied-p
                 (ir1-convert-hairy-args
                  res
                  (list* supplied-p arg default-vars)
                  (list* (leaf-source-name supplied-p) arg-name default-vals)
                  (cons arg entry-vars)
                  (list* t arg-name entry-vals)
                  (rest vars) t body aux-vars aux-vals
                  source-name debug-name
                  force post-binding-lexenv)
                 (ir1-convert-hairy-args
                  res
                  (cons arg default-vars)
                  (cons arg-name default-vals)
                  (cons arg entry-vars)
                  (cons arg-name entry-vals)
                  (rest vars) supplied-p-p body aux-vars aux-vals
                  source-name debug-name
                  force post-binding-lexenv))))

    ;; We want to delay converting the entry, but there exist
    ;; problems: hidden references should not be established to
    ;; lambdas of kind NIL should not have (otherwise the compiler
    ;; might let-convert or delete them) and to variables.
    (let ((name (or debug-name source-name)))
      (if (or force
              supplied-p-p ; this entry will be of kind NIL
              (and (lambda-p ep) (functional-kind-eq ep nil)))
          (convert-optional-entry ep
                                  default-vars default-vals
                                  (if supplied-p (list default nil) (list default))
                                  name)
          (let* ((value (constant-form-value default))
                 ;; One-and-only-once-more: MAYBE-EMIT-MAKE-LOAD-FORMS has a similar test.
                 (namedp-not-eql-comparable
                  (and (symbolp default)
                       (not (typep value '(or symbol character number)))))
                 (default (if namedp-not-eql-comparable default `',value))
                 (defaults (if supplied-p (list default nil) (list default))))
            ;; DEFAULT can contain a reference to a
            ;; to-be-optimized-away function/block/tag, so better to
            ;; reduce code now (but we possibly lose syntax checking
            ;; in an unreachable code).
            (delay
             (register-entry-point
              (convert-optional-entry (force ep)
                                      default-vars default-vals
                                      defaults
                                      name)
              res)))))))

(defun key-arg-value-form (var temp)
  (if (eq (leaf-defined-type var) *universal-type*)
      temp
      (wrap-if (policy *lexenv* (plusp safety))
               '(locally (declare (optimize (safety 1))))
               `(the* (,(leaf-defined-type var)
                       :context ,(arg-info-key (lambda-var-arg-info var)))
                      ,temp))))

(defun key-arg-default-form (var)
  (let ((default (arg-info-default (lambda-var-arg-info var))))
    (if (and default
             (neq default '+keyword-absent+)
             (neq (lambda-var-type var) *universal-type*))
        `(the* (,(lambda-var-type var)
                :use-annotations t
                :source-form ,(lambda-var-source-form var))
               ,default)
        default)))

;;; Create the MORE-ENTRY function for the OPTIONAL-DISPATCH RES.
;;; ENTRY-VARS and ENTRY-VALS describe the fixed arguments. REST is
;;; the var for any &REST arg. KEYS is a list of the &KEY arg vars.
;;;
;;; The most interesting thing that we do is parse keywords. We create
;;; a bunch of temporary variables to hold the result of the parse,
;;; and then loop over the supplied arguments, setting the appropriate
;;; temps for the supplied keyword. Note that it is significant that
;;; we iterate over the keywords in reverse order --- this implements
;;; the CL requirement that (when a keyword appears more than once)
;;; the first value is used.
;;;
;;; If there is no supplied-p var, then we initialize the temp to the
;;; default and just pass the temp into the main entry. Since
;;; non-constant &KEY args are forcibly given a supplied-p var or an
;;; unbound marker as the default, we know that the default is
;;; constant, and thus safe to evaluate out of order.
;;;
;;; If there is a supplied-p var, then we create temps for both the
;;; value and the supplied-p, and pass them into the main entry,
;;; letting it worry about defaulting.
;;;
;;; We deal with :ALLOW-OTHER-KEYS by delaying unknown keyword errors
;;; until we have scanned all the keywords.
(defun convert-more-entry (res entry-vars entry-vals rest morep keys name)
  (declare (type optional-dispatch res) (list entry-vars entry-vals keys))
  (collect ((arg-vars)
            (arg-vals (reverse entry-vals))
            (temps)
            (body))

    (dolist (var (reverse entry-vars))
      (arg-vars (make-lambda-var (leaf-source-name var)
                                 :type (leaf-type var)
                                 :where-from (leaf-where-from var))))

    (let* ((*allow-instrumenting* nil)
           (n-context (gensym "N-CONTEXT-"))
           (context-temp (make-lambda-var n-context
                                          :arg-info (make-arg-info :more-context)))
           (n-count (gensym "N-COUNT-"))
           (count-temp (make-lambda-var n-count
                                        :type (specifier-type 'index)
                                        :arg-info (make-arg-info :more-count))))

      (arg-vars context-temp count-temp)

      (when rest
        (arg-vals `(%listify-rest-args ,n-context ,n-count)))
      (when morep
        (arg-vals n-context)
        (arg-vals n-count))

      ;; The reason for all the noise with
      ;; STACK-GROWS-DOWNWARD-NOT-UPWARD is to enable generation of
      ;; slightly more efficient code on x86oid processors.  (We can
      ;; hoist the negation of the index outside the main parsing loop
      ;; and take advantage of the base+index+displacement addressing
      ;; mode on x86oids.)
      (when (optional-dispatch-keyp res)
        (let ((n-index (gensym "N-INDEX-"))
              (n-key (gensym "N-KEY-"))
              (n-value-temp (gensym "N-VALUE-TEMP-"))
              (n-allowp (gensym "N-ALLOWP-"))
              (n-lose (gensym "N-LOSE-"))
              (allowp (or (optional-dispatch-allowp res)
                          (policy *lexenv* (zerop safety))))
              (found-allow-p nil))

          (temps #-stack-grows-downward-not-upward
                 `(,n-index (+ ,n-count ,(if (vop-existsp :translate %more-kw-arg)
                                             0
                                             -1)))
                 #+stack-grows-downward-not-upward
                 `(,n-index (- (1- ,n-count))))
          (body `(declare (fixnum ,n-index)))

          (collect ((tests))
            (dolist (key keys)
              (let* ((info (lambda-var-arg-info key))
                     (keyword (arg-info-key info))
                     (supplied-p (arg-info-supplied-p info))
                     (supplied-used-p (arg-info-supplied-used-p info))
                     (n-value (gensym "N-VALUE-"))
                     (n-value-checked (key-arg-value-form key n-value-temp))
                     (clause (cond (supplied-p
                                    (let ((n-supplied (gensym "N-SUPPLIED-")))
                                      (temps (list n-supplied
                                                   (if supplied-used-p
                                                       nil
                                                       0)))
                                      (arg-vals n-value n-supplied)
                                      `((,keyword)
                                        (setq ,n-supplied ,(if supplied-used-p
                                                               t
                                                               1))
                                        (setq ,n-value ,n-value-checked))))
                                   (t
                                    (arg-vals n-value)
                                    `((,keyword)
                                      (setq ,n-value ,n-value-checked))))))
                (when (and (not allowp) (eq keyword :allow-other-keys))
                  (setq found-allow-p t)
                  (setq clause
                        (append clause `((setq ,n-allowp ,n-value-temp)))))
                (temps `(,n-value ,(key-arg-default-form key)))
                (tests clause)))

            (unless allowp
              (temps n-allowp
                     (list n-lose '(make-unbound-marker)))
              (unless found-allow-p
                (tests `(:allow-other-keys
                         (setq ,n-allowp ,n-value-temp))))
              (tests `(t
                       (setq ,n-lose ,n-key))))

            (body
             `(when (oddp ,(cond #-stack-grows-downward-not-upward
                                 ((vop-existsp :translate %more-kw-arg)
                                  n-index)
                                 (t
                                  n-count)))
                (%odd-key-args-error)))

            (body
             #-stack-grows-downward-not-upward
             `(locally
                (declare (optimize (safety 0)))
                (loop
                  ,@(cond ((vop-existsp :translate %more-kw-arg)
                           `((when (zerop ,n-index) (return))
                             (decf ,n-index 2)
                             (multiple-value-bind (,n-value-temp ,n-key)
                                 (%more-kw-arg ,n-context ,n-index)
                               (declare (ignorable ,n-value-temp ,n-key))
                               (case ,n-key ,@(tests)))))
                          (t
                           `((when (minusp ,n-index) (return))
                             (let ((,n-value-temp (%more-arg ,n-context ,n-index))
                                   (,n-key (%more-arg ,n-context (decf ,n-index))))
                               (declare (ignorable ,n-value-temp ,n-key))
                               (decf ,n-index)
                               (case ,n-key ,@(tests))))))))
             #+stack-grows-downward-not-upward
             `(locally (declare (optimize (safety 0)))
                (loop
                  (when (plusp ,n-index) (return))
                  (multiple-value-bind (,n-value-temp ,n-key)
                      (%more-kw-arg ,n-context ,n-index)
                    (declare (ignorable ,n-value-temp ,n-key))
                    (incf ,n-index 2)
                    (case ,n-key ,@(tests))))))

            (unless allowp
              (let ((location (make-restart-location)))
                (body `(if (and (not (unbound-marker-p ,n-lose))
                                (not ,n-allowp))
                           (%unknown-key-arg-error ,n-lose ,location)
                           (restart-point ,location))))))))

      (let ((ep (ir1-convert-lambda-body
                 `((let ,(temps)
                     ,@(body)
                     (%funcall ,(optional-dispatch-main-entry res)
                               ,@(arg-vals))))
                 (arg-vars)
                 :debug-name (debug-name '&more-processor name)
                 :note-lexical-bindings nil)))
        (setf (optional-dispatch-more-entry res)
              (register-entry-point ep res)))))

  (values))

;;; Convert the keyword XEP of FUN. Like the main entry, which it calls, it takes
;;; the keyword arguments by position. It fills in the constant defaults; the
;;; main entry computes the others.
;;;
;;; - For 1..3 keywords, UNBOUND-MARKER indicates absence. Call sites pass the
;;;   compile-time proxy +KEYWORD-ABSENT+ (which IR2 emits as UNBOUND-MARKER),
;;;   distinguishing an intentional absent-arg sentinel from a genuine unbound
;;;   value in the compiler.
;;; - For >= 4 keywords, one or more N-FIXNUM-BITS-wide bitmasks (including the
;;;   sign bit) precede the keyword arguments, with bit = 1 meaning unsupplied.
;;;   (So supplying every keyword passes mask 0.) Call sites pass
;;;   +KEYWORD-POISON+ for unsupplied slots, which IR2 lowers via POISONING-MOVE
;;;   (a no-op) so the caller doesn't even move a value into those argument
;;;   locations; the callee only reads a slot when its mask bit is 0, and the
;;;   debugger guards those slots via POISONED-KEYWORD-XEP-VAR-P.
(defun ir1-convert-keyword-xep (fun name)
  (declare (type optional-dispatch fun))
  (let* ((*lexenv* (functional-lexenv fun))
         (*current-path* (optional-dispatch-source-path fun))
         (*allow-instrumenting* nil)
         (vars (optional-dispatch-arglist fun))
         (temps (mapcar (lambda (var) (copy-symbol (leaf-source-name var))) vars))
         (nreq (optional-dispatch-min-args fun))
         (required (subseq temps 0 nreq))
         (masks (make-gensym-list (keyword-xep-mask-count (- (length vars) nreq)))))
    (collect ((bindings) (key-args))
      (dolist (mask masks)
        (bindings `(,mask (truly-the fixnum ,mask))))
      (loop for key in (nthcdr nreq vars)
            for temp in (nthcdr nreq temps)
            for default = (key-arg-default-form key)
            for value = (key-arg-value-form key temp)
            for i from 0
            for missing = (if masks
                              (multiple-value-bind (word bit)
                                  (floor i sb-vm:n-fixnum-bits)
                                `(logbitp ,bit ,(nth word masks)))
                              `(unbound-marker-p ,temp))
            do (key-args temp)
               (cond ((arg-info-supplied-p (lambda-var-arg-info key))
                      (let ((supplied (gensym)))
                        (key-args supplied)
                        (bindings `((,temp ,supplied)
                                    (if ,missing
                                        (values ,default nil)
                                        (values ,value t))))))
                     ;; Pass on an unbound marker as it is.
                     ((or masks (neq value temp) (neq default '+keyword-absent+))
                      (bindings `(,temp (if ,missing ,default ,value))))))
      (let ((xep (ir1-convert-lambda
                  `(lambda (,@required ,@masks ,@(nthcdr nreq temps))
                     ;; The standard entry point reports the same problems.
                     (declare (muffle-conditions warning compiler-note))
                     (binding* ,(bindings)
                       (%funcall ,(optional-dispatch-main-entry fun)
                                 ,@required ,@(key-args))))
                  :source-name name)))
        ;; This form isn't source, and refers to FUN's main entry.
        (setf (functional-inline-expansion xep) nil)
        xep))))

;;; This is called by IR1-CONVERT-HAIRY-ARGS when we run into a &REST
;;; or &KEY arg. The arguments are similar to that function, but we
;;; split off any &REST arg and pass it in separately. REST is the
;;; &REST arg var, or NIL if there is no &REST arg. KEYS is a list of
;;; the &KEY argument vars.
;;;
;;; When there are &KEY arguments, we introduce temporary gensym
;;; variables to hold the values while keyword defaulting is in
;;; progress to get the required sequential binding semantics.
;;;
;;; This gets interesting mainly when there are &KEY arguments with
;;; supplied-p vars or non-constant defaults. In either case, pass in
;;; a supplied-p var. If the default is non-constant, we introduce an
;;; IF in the main entry that tests the supplied-p var and decides
;;; whether to evaluate the default or not. In this case, the real
;;; incoming value is NIL, so we must union NULL with the declared
;;; type when computing the type for the main entry's argument.
;;;
;;; In a global function, an absent argument with a non-constant
;;; default and no supplied-p var is an unbound marker instead. Local
;;; calls know what is supplied, so a constant supplied-p arg is better
;;; there.
(defun ir1-convert-more (res default-vars default-vals entry-vars entry-vals
                         rest more-context more-count keys supplied-p-p
                         body aux-vars aux-vals source-name debug-name
                         post-binding-lexenv)
  (declare (type optional-dispatch res)
           (list default-vars default-vals entry-vars entry-vals keys body
                 aux-vars aux-vals))
  (collect ((main-vars (reverse default-vars))
            (main-vals default-vals cons)
            (bind-vars)
            (bind-vals))
    (when rest
      (main-vars rest)
      (main-vals '())
      (unless (lambda-var-ignorep rest)
        ;; Make up two extra variables, and squirrel them away in
        ;; ARG-INFO-DEFAULT for transforming (VALUES-LIST REST) into
        ;; (%MORE-ARG-VALUES CONTEXT 0 COUNT) when possible.
        (let* ((context-name (gensym "REST-CONTEXT-"))
               (context (make-lambda-var context-name
                                         :arg-info (make-arg-info :more-context)))
               (count-name (gensym "REST-COUNT-"))
               (count (make-lambda-var count-name
                                       :arg-info (make-arg-info :more-count)
                                       :type (specifier-type 'index))))
          (setf (arg-info-default (lambda-var-arg-info rest)) (list context count)
                (leaf-ever-used context) t
                (leaf-ever-used count) t)
          (setf more-context context
                more-count count))))
    (when more-context
      (main-vars more-context)
      (main-vals nil)
      (main-vars more-count)
      (main-vals 0))

    (dolist (key keys)
      (let* ((info (lambda-var-arg-info key))
             (default (arg-info-default info))
             (hairy-default (not (constantp default)))
             (supplied-p (arg-info-supplied-p info))
             ;; was: (format nil "~A-DEFAULTING-TEMP" (leaf-source-name key))
             (n-val (make-symbol ".DEFAULTING-TEMP."))
             (val-temp (make-lambda-var n-val))
             (default `(with-source-form ,(lambda-var-source-form key)
                         ,default)))
        (main-vars val-temp)
        (bind-vars key)
        (cond ((and hairy-default
                    (not supplied-p)
                    (optional-dispatch-globalp res))
               (setf (arg-info-default info) '+keyword-absent+)
               (main-vals '+keyword-absent+)
               (bind-vals `(if (unbound-marker-p ,n-val)
                               ,default
                               (truly-the ,(leaf-defined-type key) ,n-val))))
              ((or hairy-default supplied-p)
               (let* ((n-supplied (gensym "N-SUPPLIED-"))
                      (supplied-temp (make-lambda-var n-supplied)))
                 (unless supplied-p
                   (setf (arg-info-supplied-p info) supplied-temp))
                 (when hairy-default
                   (setf (arg-info-default info) nil)
                   (unless supplied-p
                     (setf (arg-info-supplied-used-p info) nil)))
                 (main-vars supplied-temp)
                 (cond (hairy-default
                        (main-vals nil
                                   (if supplied-p
                                       nil
                                       0))
                        (let ((n-val (wrap-if
                                      (neq (leaf-defined-type key) *universal-type*)
                                      `(truly-the ,(leaf-defined-type key))
                                      n-val)))
                          (bind-vals
                           (if supplied-p
                               `(if ,n-supplied ,n-val ,default)
                               `(if (eq ,n-supplied 0) ,default ,n-val)))))
                       (t
                        (main-vals default nil)
                        (bind-vals n-val)))
                 (when supplied-p
                   (bind-vars supplied-p)
                   (bind-vals n-supplied))))
              (t
               (main-vals default)
               (bind-vals n-val)))))

    (let* ((main-entry (ir1-convert-lambda-body
                        body (main-vars)
                        :aux-vars (append (bind-vars) aux-vars)
                        :aux-vals (append (bind-vals) aux-vals)
                        :post-binding-lexenv post-binding-lexenv
                        :source-name source-name
                        :debug-name debug-name))
           (name (or debug-name source-name))
           (last-entry (convert-optional-entry main-entry default-vars
                                               (main-vals) () name)))
      (setf (optional-dispatch-main-entry res)
            (register-entry-point main-entry res))
      (convert-more-entry res entry-vars entry-vals rest more-context keys
                          name)

      (push (register-entry-point
             (if supplied-p-p
                (convert-optional-entry last-entry entry-vars entry-vals
                                        () name)
                last-entry)
             res)
            (optional-dispatch-entry-points res))
      last-entry)))

;;; This function generates the entry point functions for the
;;; OPTIONAL-DISPATCH RES. We accomplish this by recursion on the list
;;; of arguments, analyzing the arglist on the way down and generating
;;; entry points on the way up.
;;;
;;; DEFAULT-VARS is a reversed list of all the argument vars processed
;;; so far, including supplied-p vars. DEFAULT-VALS is a list of the
;;; names of the DEFAULT-VARS.
;;;
;;; ENTRY-VARS is a reversed list of processed argument vars,
;;; excluding supplied-p vars. ENTRY-VALS is a list things that can be
;;; evaluated to get the values for all the vars from the ENTRY-VARS.
;;; It has the var name for each required or optional arg, and has T
;;; for each supplied-p arg.
;;;
;;; VARS is a list of the LAMBDA-VAR structures for arguments that
;;; haven't been processed yet. SUPPLIED-P-P is true if a supplied-p
;;; argument has already been processed; only in this case are the
;;; DEFAULT-XXX and ENTRY-XXX different.
;;;
;;; The result at each point is a lambda which should be called by the
;;; above level to default the remaining arguments and evaluate the
;;; body. We cause the body to be evaluated by converting it and
;;; returning it as the result when the recursion bottoms out.
;;;
;;; Each level in the recursion also adds its entry point function to
;;; the result OPTIONAL-DISPATCH. For most arguments, the defaulting
;;; function and the entry point function will be the same, but when
;;; SUPPLIED-P args are present they may be different.
;;;
;;; When we run into a &REST or &KEY arg, we punt out to
;;; IR1-CONVERT-MORE, which finishes for us in this case.
(defun ir1-convert-hairy-args (res default-vars default-vals
                               entry-vars entry-vals
                               vars supplied-p-p body aux-vars
                               aux-vals
                               source-name debug-name
                               force post-binding-lexenv)
  (declare (type optional-dispatch res)
           (list default-vars default-vals entry-vars entry-vals vars body
                 aux-vars aux-vals))
  (aver (or debug-name (neq '.anonymous. source-name)))
  (cond ((not vars)
         (if (optional-dispatch-keyp res)
             ;; Handle &KEY with no keys...
             (ir1-convert-more res default-vars default-vals
                               entry-vars entry-vals
                               nil nil nil vars supplied-p-p body aux-vars
                               aux-vals source-name debug-name
                               post-binding-lexenv)
             (let* ((name (or debug-name source-name))
                    (fun (ir1-convert-lambda-body
                         body (reverse default-vars)
                         :aux-vars aux-vars
                         :aux-vals aux-vals
                         :post-binding-lexenv post-binding-lexenv
                         :source-name source-name
                         :debug-name debug-name)))

               (setf (optional-dispatch-main-entry res) fun)
               (register-entry-point fun res)
               (push (if supplied-p-p
                         (register-entry-point
                          (convert-optional-entry fun entry-vars entry-vals ()
                                                  name)
                          res)
                          fun)
                     (optional-dispatch-entry-points res))
               fun)))
        ((not (lambda-var-arg-info (first vars)))
         (let* ((arg (first vars))
                (nvars (cons arg default-vars))
                (nvals (cons (leaf-source-name arg) default-vals)))
           (ir1-convert-hairy-args res nvars nvals nvars nvals
                                   (rest vars) nil body aux-vars aux-vals
                                   source-name debug-name
                                   nil post-binding-lexenv)))
        (t
         (let* ((arg (first vars))
                (info (lambda-var-arg-info arg))
                (kind (arg-info-kind info)))
           (ecase kind
             (:optional
              (let ((ep (generate-optional-default-entry
                         res default-vars default-vals
                         entry-vars entry-vals vars supplied-p-p body
                         aux-vars aux-vals
                         source-name debug-name
                         force post-binding-lexenv)))
                ;; See GENERATE-OPTIONAL-DEFAULT-ENTRY.
                (push (if (lambda-p ep)
                          (register-entry-point
                           (if supplied-p-p
                               (convert-optional-entry
                                ep entry-vars entry-vals nil
                                (or debug-name source-name))
                               ep)
                           res)
                          (progn (aver (not supplied-p-p))
                                 ep))
                      (optional-dispatch-entry-points res))
                ep))
             (:rest
              (ir1-convert-more res default-vars default-vals
                                entry-vars entry-vals
                                arg nil nil (rest vars) supplied-p-p body
                                aux-vars aux-vals
                                source-name debug-name
                                post-binding-lexenv))
             (:more-context
              (ir1-convert-more res default-vars default-vals
                                entry-vars entry-vals
                                nil arg (second vars) (cddr vars) supplied-p-p
                                body aux-vars aux-vals
                                source-name debug-name
                                post-binding-lexenv))
             (:keyword
              (ir1-convert-more res default-vars default-vals
                                entry-vars entry-vals
                                nil nil nil vars supplied-p-p body aux-vars
                                aux-vals source-name debug-name
                                post-binding-lexenv)))))))

;;; This function deals with the case where we have to make an
;;; OPTIONAL-DISPATCH to represent a LAMBDA. We cons up the result and
;;; call IR1-CONVERT-HAIRY-ARGS to do the work. When it is done, we
;;; figure out the MIN-ARGS and MAX-ARGS.
(defun ir1-convert-hairy-lambda (body vars keyp allowp aux-vars aux-vals
                                 &key post-binding-lexenv
                                 (source-name '.anonymous.)
                                 debug-name globalp)
  (declare (list body vars aux-vars aux-vals)
           (inline make-optional-dispatch))
  (aver (or debug-name (neq '.anonymous. source-name)))
  (let ((res (make-optional-dispatch vars
                                     allowp
                                     keyp
                                     source-name
                                     debug-name
                                     *current-path*
                                     globalp))
        (min (or (position-if #'lambda-var-arg-info vars) (length vars))))
    (ir1-convert-hairy-args res () () () () vars nil body aux-vars aux-vals
                            source-name debug-name nil post-binding-lexenv)
    ;; ir1-convert-hairy-args can throw 'locall-already-let-converted
    ;; push optional-dispatch into the current component only after it
    ;; normally returned
    (push res (component-new-functionals *current-component*))
    (setf (optional-dispatch-min-args res) min)
    (setf (optional-dispatch-max-args res)
          (+ (1- (length (optional-dispatch-entry-points res))) min))

    res))

(defvar *lambda-conversions*)

(defun add-types-for-fixed-args (fun vars)
  (let ((fun-info (info :function :info fun))
        (is-unboxed-xep (unboxed-specialized-xep-name-p fun)))
    (when (or (and fun-info
                   (ir1-attributep (fun-info-attributes fun-info) fixed-args))
              is-unboxed-xep)
      (loop for type in (fun-type-required (if is-unboxed-xep
                                               (specifier-type `(function ,@(cddr fun)))
                                               (info :function :type fun)))
            for var in vars
            for intersection = (type-intersection type (lambda-var-type var))
            unless (eq intersection *empty-type*)
            do (setf (lambda-var-type var) intersection))))
  vars)

(defun add-ftype (vars ftype explicit-check)
  (flet ((check-p (var)
           (and (neq explicit-check t)
                (not (memq (lambda-var-%source-name var) explicit-check)))))
    (loop for req in (fun-type-required ftype)
          for var = (pop vars)
          do
          (unless (and var
                       (not (lambda-var-arg-info var)))
            (return-from add-ftype))
          (when (check-p var)
            (setf (leaf-defined-type var) req)))
    (loop for opt in (fun-type-optional ftype)
          for var = (pop vars)
          do (unless (and var
                          (let ((arg-info (lambda-var-arg-info var)))
                            (and arg-info
                                 (eq (arg-info-kind arg-info) :optional))))
               (return-from add-ftype ))
             (when (check-p var)
               (setf (leaf-defined-type var) opt)))
    (when (fun-type-keyp ftype)
      (loop with keys = (fun-type-keywords ftype)
            for var in vars
            for info = (lambda-var-arg-info var)
            when (and info
                      (eq (arg-info-kind info) :keyword)
                      (check-p var))
            do (let ((type (find (arg-info-key info) keys :key #'key-info-name)))
                 (when type
                   (setf (leaf-defined-type var) (key-info-type type))))))))

;;; Convert a LAMBDA form into a LAMBDA leaf or an OPTIONAL-DISPATCH leaf.
(defun ir1-convert-lambda (form &key (source-name '.anonymous.)
                                     debug-name maybe-add-debug-catch
                                     ftype allow-lambda-for-defun globalp)
  (unless (consp form)
    (compiler-error "A ~S was found when expecting a lambda expression:~%  ~S"
                    (type-of form)
                    form))
  (unless (eq (car form) 'lambda)
    (compiler-error "~S was expected but ~S was found:~%  ~S"
                    'lambda
                    (car form)
                    form))
  (unless (and (consp (cdr form)) (listp (cadr form)))
    (compiler-error
     "The lambda expression has a missing or non-list lambda list:~%  ~S"
     form))
  (binding* ((outer-lexenv *lexenv*)
             ((forms decls doc) (parse-body (cddr form) t))
             ((*lexenv* source-form defun-name)
              (process-early-decls decls *lexenv*))
             (defun-name (cond ((not allow-lambda-for-defun) nil)
                               ((eq source-name '.anonymous.) defun-name)
                               (t source-name)))
             ((var simple-lexenv-p)
              (when defun-name
                (ir1-prepare-lambda-for-defun defun-name (cadr form)
                                              outer-lexenv)))
             (source-name (if var defun-name source-name))
             (ftype (if var
                        (and (eq (leaf-where-from var) :declared)
                             (leaf-type var))
                        ftype))
             (*inline-expansions* (if var
                                      (list defun-name 1 *inline-expansions*)
                                      *inline-expansions*))
             (*current-path* (or (and source-form
                                      (get-source-path source-form))
                                 *current-path*))
             ((vars aux-vars aux-vals
               llks req opt rest keys aux)
              (make-lambda-vars (cadr form)))
             (keyp (ll-kwds-keyp llks))
             ((*lexenv* result-type post-binding-lexenv
                        lambda-list explicit-check source-form
                        local-policy lambda-debug-name
                        top-level-form-p)
              (process-decls decls (append aux-vars vars) nil
                             :binding-form-p t :allow-lambda-list t
                             :allow-lambda-for-defun allow-lambda-for-defun))
             (debug-name (cond (lambda-debug-name)
                               ((or debug-name (neq '.anonymous. source-name))
                                debug-name)
                               (t
                                (name-lambdalike (cadr form) llks req opt rest keys aux))))
             (debug-catch-p (and maybe-add-debug-catch
                                 *allow-instrumenting*
                                 (policy *lexenv*
                                     (>= insert-debug-catch 2))))
             (forms (if debug-catch-p
                        (wrap-forms-in-debug-catch forms)
                        forms))
             (forms (if (eq result-type *wild-type*)
                        forms
                        `((the ,(type-specifier result-type) (progn ,@forms)))))
             (res (progn
                    (when (fun-type-p ftype)
                      (add-ftype vars ftype explicit-check))
                    (when (unboxed-specialized-xep-name-p source-name)
                      (push source-name
                            (lexenv-user-data *lexenv*)))
                    (if (or (find-if #'lambda-var-arg-info vars) keyp)
                        (ir1-convert-hairy-lambda forms vars keyp
                                                  (ll-kwds-allowp llks)
                                                  aux-vars aux-vals
                                                  :post-binding-lexenv post-binding-lexenv
                                                  :source-name source-name
                                                  :debug-name debug-name
                                                  :globalp (and var globalp))
                        (ir1-convert-lambda-body forms
                                                 (add-types-for-fixed-args source-name vars)
                                                 :aux-vars aux-vars
                                                 :aux-vals aux-vals
                                                 :post-binding-lexenv post-binding-lexenv
                                                 :source-name source-name
                                                 :debug-name debug-name
                                                 :local-policy local-policy)))))
    (when explicit-check
      (setf (getf (functional-plist res) 'explicit-check) explicit-check))
    (setf (functional-inline-expansion res) (or (and (not defun-name) source-form) form))
    (setf (functional-arg-documentation res)
          (if (eq lambda-list :unspecified)
              (if (and aux
                       (not *strip-lamba-list-retain-aux*))
                  (make-lambda-list llks nil req opt rest keys nil)
                  (cadr form))
              lambda-list))
    (setf (functional-documentation res) doc)
    (when (boundp '*lambda-conversions*)
      (incf *lambda-conversions*))
    (when var
      (ir1-finish-lambda-for-defun res var simple-lexenv-p top-level-form-p))
    res))

(defun wrap-forms-in-debug-catch (forms)
  #+unwind-to-frame-and-call-vop
  `((multiple-value-prog1
      (progn
        ,@forms)
      ;; Just ensure that there won't be any tail-calls, IR2 magic will
      ;; handle the rest.
      (values)))
  #-unwind-to-frame-and-call-vop
  `( ;; Normally, we'll return from this block with the below RETURN-FROM.
    (block
        return-value-tag
      ;; If DEBUG-CATCH-TAG is thrown (with a thunk as the value) the
      ;; RETURN-FROM is elided and we funcall the thunk instead. That
      ;; thunk might either return a value (for a RETURN-FROM-FRAME)
      ;; or call this same function again (for a RESTART-FRAME).
      ;; -- JES, 2007-01-09
      (funcall
       (the function
         ;; Use a constant catch tag instead of consing a new one for every
         ;; entry to this block. The uniquencess of the catch tags is
         ;; ensured when the tag is throw by the debugger. It'll allocate a
         ;; new tag, and modify the reference this tag in the proper
         ;; catch-block structure to refer to that new tag. This
         ;; significantly decreases the runtime cost of high debug levels.
         ;;  -- JES, 2007-01-09
         (catch 'debug-catch-tag
           (return-from return-value-tag
             (progn
               ,@forms))))))))

(declaim (end-block))

;;;; defining global functions

;;; Given a lambda-list, return a FUN-TYPE object representing the signature:
;;; return type is *, and each individual arguments type is T -- but we get
;;; the argument counts and keywords.
;;; TODO: enhance this to optionally accept an alist of (var . type)
;;; and use that lieu of SB-INTERPRETER:APPROXIMATE-PROTO-FN-TYPE.
(defun ftype-from-lambda-list (lambda-list)
  (multiple-value-bind (llks req opt rest key-list)
      (parse-lambda-list lambda-list :silent t)
    (flet ((list-of-t (list) (mapcar (constantly t) list)))
      (let ((reqs (list-of-t req))
            (opts (when opt (cons '&optional (list-of-t opt))))
            ;; When it comes to building a type, &REST means pretty much the
            ;; same thing as &MORE.
            (rest (when rest '(&rest t)))
            (keys (when (ll-kwds-keyp llks)
                    (cons '&key (mapcar (lambda (spec)
                                          (list (parse-key-arg-spec spec) t))
                                        key-list))))
            (allow (when (ll-kwds-allowp llks) '(&allow-other-keys))))
        (careful-specifier-type `(function (,@reqs ,@opts ,@rest ,@keys ,@allow) *))))))

;;; Return a lambda form that has been "closed" with respect to
;;; LEXENV, returning a LAMBDA-WITH-LEXENV if there are interesting
;;; declarations. To handle local macros, rather than closing over
;;; definitions in the environment, expand all macros in the body of
;;; LAMBDA, so that nothing in the syntactic environment is needed in
;;; the expansion. If there is something too complex in the lexical
;;; environment (like a lexical variable), then we return NIL.
(defun inline-syntactic-closure-lambda (lambda lexenv)
  (declare (type list lambda) (type lexenv-designator lexenv))
  (aver (eql (first lambda) 'lambda))
  (typecase lexenv
   (lexenv
    (let ((vars (lexenv-vars lexenv))
          (funs (lexenv-funs lexenv))
          (decls ()))
      (cond ((or (lexenv-blocks lexenv) (lexenv-tags lexenv)) nil)
            ((and (null vars) (null funs)) lambda)
            ((dolist (x vars nil)
               (let ((name (car x))
                     (what (cdr x)))
                 (when (eq x (assoc name vars :test #'eq))
                   (typecase what
                     (cons
                      (aver (eq (car what) 'macro)))
                     (global-var
                      (aver (eq (global-var-kind what) :special))
                      (push `(special ,name) decls))
                     (t (return t))))))
             nil)
            ((dolist (x funs nil)
               (let ((name (car x))
                     (what (cdr x)))
                 (when (eq x (assoc name funs :test #'equal))
                   (typecase what
                     (cons)
                     ;; FIXME: Is there a good reason for this not to be
                     ;; DEFINED-FUN (which :INCLUDEs GLOBAL-VAR, in case
                     ;; you're wondering how this ever worked :-)? Maybe
                     ;; in conjunction with an AVERrance that it's not an
                     ;; (AND GLOBAL-VAR (NOT GLOBAL-FUN))? -- CSR,
                     ;; 2002-07-08
                     (global-var
                      (when (defined-fun-p what)
                        (push `(,(car (defined-fun-inlinep what))
                                ,name)
                              decls)))
                     (t (return t))))))
             nil)
            (t
             (let ((expansion (sb-walker:macroexpand-all lambda lexenv)))
               (if decls
                   `(lambda-with-lexenv ((declare ,@decls)) ,@(cdr expansion))
                   expansion))))))
   #+(and sb-fasteval (not sb-xc-host))
   (sb-interpreter:basic-env
    (sb-interpreter::inline-syntactic-closure-lambda lambda lexenv))
   #+sb-fasteval
   (null lambda))) ; trivial case. Never occurs in the compiler.

;;; Convert FUN as a lambda in the null environment, but use the
;;; current compilation policy. Note that FUN may be a
;;; LAMBDA-WITH-LEXENV, so we may have to augment the environment to
;;; reflect the state at the definition site.
(defun ir1-convert-inline-lambda (fun
                                  &key
                                    (source-name '.anonymous.)
                                    debug-name
                                    ftype)
  (destructuring-bind (decls &rest body)
      (if (eq (car fun) 'lambda-with-lexenv)
          (cdr fun)
          `(() . ,(cdr fun)))
    (let* ((notinlines
             (loop for fun in (lexenv-funs *lexenv*)
                   when (and (defined-fun-p (cdr fun))
                             (defined-fun-inlinep (cdr fun)))
                   collect fun))
           (*lexenv*
             (if decls
                 (make-lexenv
                  :default (process-decls decls nil nil
                                          :lexenv (make-null-lexenv))
                  ;; Inherit MUFFLE-CONDITIONS from the call-site lexenv
                  ;; rather than the definition-site lexenv, since it seems
                  ;; like a much more common case.
                  :handled-conditions (lexenv-handled-conditions *lexenv*)
                  :policy (lexenv-policy *lexenv*)
                  :flushable (lexenv-flushable *lexenv*)
                  :lambda (lexenv-lambda *lexenv*)
                  :parent *lexenv*)
                 (make-almost-null-lexenv
                  (lexenv-policy *lexenv*)
                  (lexenv-handled-conditions *lexenv*)
                  (lexenv-flushable *lexenv*)
                  (lexenv-lambda *lexenv*)
                  *lexenv*)))
           (*inlining* (if (> *transforming* 0)
                           *inlining*
                           (1+ *inlining*)))
           (clambda (progn
                      (when notinlines
                        (setf (lexenv-funs *lexenv*)
                              notinlines))
                      (ir1-convert-lambda `(lambda ,@body)
                                          :source-name source-name
                                          :debug-name debug-name
                                          :ftype ftype))))
      (setf (functional-inline-expanded clambda) t)
      clambda)))

;;; Get a DEFINED-FUN object for a function we are about to define. If
;;; the function has been forward referenced, then substitute for the
;;; previous references.
(defun get-defined-fun (name)
  (proclaim-as-fun-name name)
  (let ((found (find-free-fun name "shouldn't happen! (defined-fun)"))
        (free-funs (free-funs *ir1-namespace*)))
    (note-name-defined name :function)
    (cond ((not (defined-fun-p found))
           ;; This assertion is wrong in block compilation mode, for
           ;; instance
           ;;
           ;; (defun foo (x) (bar x))
           ;; (declaim (inline bar))
           ;; (defun bar (x) x)
           (aver (or (block-compile *compilation*)
                     (not (info :function :inlinep name))))
           (let* ((where-from (leaf-where-from found))
                  (res (make-defined-fun
                        name
                        (if (eq where-from :declared-verify)
                            (leaf-defined-type found)
                            (leaf-type found))
                        (if (memq where-from '(:declared :declared-verify))
                            :declared
                            :defined-here))))
             (substitute-leaf res found)
             (setf (gethash name free-funs) res)))
          ;; If FREE-FUNS has a previously converted definition
          ;; for this name, then blow it away and try again.
          ((defined-fun-functional found)
           (remhash name free-funs)
           (get-defined-fun name))
          (t found))))

;;; Check a new global function definition for consistency with
;;; previous declaration or definition, and assert argument/result
;;; types if appropriate. This assertion is suppressed by the
;;; EXPLICIT-CHECK attribute, which is specified on functions that
;;; check their argument types as a consequence of type dispatching.
;;; This avoids redundant checks such as NUMBERP on the args to +, etc.
(defun assert-new-definition (var fun)
  (let* ((type (massage-global-definition-type (leaf-type var) fun))
         (for-real (eq (leaf-where-from var) :declared))
         (explicit-check (getf (functional-plist fun) 'explicit-check)))
    (when for-real
      (setf (leaf-defined-type fun) type))
    (assert-definition-type
     fun type
     ;; KLUDGE: Common Lisp is such a dynamic language that in general
     ;; all we can do here is issue a STYLE-WARNING. It would be nice
     ;; to issue a full WARNING in the special case of type mismatches
     ;; within a compilation unit (as in section 3.2.2.3 of the spec)
     ;; but at least as of sbcl-0.6.11, we don't keep track of whether
     ;; the mismatched data came from the same compilation unit, so we
     ;; can't do that. -- WHN 2001-02-11
     :lossage-fun #'compiler-style-warn
     :really-assert (if for-real
                        (explicit-check->really-assert explicit-check))
     :where (if for-real
                "previous declaration"
                "previous definition"))))

;;; The lexical environment is hairy if it has stuff like lexical
;;; variables, blocks, or tags that are not load-time constants. Local
;;; functions and macros are OK, since we are worried about outside
;;; calls. Macros get expanded, and local functions are load-time
;;; constants.
(defun simple-lexical-environment-p (lexenv)
  (and (null (lexenv-blocks lexenv))
       (null (lexenv-tags lexenv))
       (every (lambda (entry)
                (consp (cdr entry)))
              (lexenv-vars lexenv))))

;;; Prepare to convert a lambda with LAMBDA-LIST as the global
;;; definition of NAME in LEXENV. Return its DEFINED-FUN and whether
;;; LEXENV is simple.
(defun ir1-prepare-lambda-for-defun (name lambda-list lexenv)
  (let ((simple-lexenv-p (simple-lexical-environment-p lexenv)))
    ;; If not in a simple environment, then discard any
    ;; forward references to this function. If the lexical
    ;; environment is too hairy, then we only install the
    ;; definition during the processing of this lambda,
    ;; ensuring that the function cannot be called outside of
    ;; the correct environment. If the function is globally
    ;; NOTINLINE, then that inhibits even local substitution.
    (unless simple-lexenv-p
      (remhash name (free-funs *ir1-namespace*)))
    (let ((var (get-defined-fun name)))
      (setf (defined-fun-same-block-p var) t)
      ;;
      ;; If there is a type from a previous definition, blast it, since it is
      ;; obsolete.
      (when (neq :declared (leaf-where-from var))
        (setf (leaf-type var)
              ;; Use the type from the lambda list so that self
              ;; calls warn about mismatched args.
              (or (and lambda-list
                       (ignore-errors
                        (ftype-from-lambda-list lambda-list)))
                  (specifier-type 'function))))
      (values var simple-lexenv-p))))

;;; Do all the basic stuff we would do after converting FUN as a DEFUN
;;; of VAR.
(defun ir1-finish-lambda-for-defun (fun var simple-lexenv-p top-level-form-p)
  (let* ((name (leaf-source-name var))
         (info (info :function :info name)))
    (setf (functional-inlinep fun) (info :function :inlinep name))
    (unless (and info
                 (ir1-attributep (fun-info-attributes info) fixed-args))
      (assert-new-definition var fun))
    ;; FIXME: really should be an aspect of the lexical environment,
    ;; but LEXENVs don't know whether they are toplevel or not.
    (when top-level-form-p
      (setf (functional-top-level-defun-p fun) t))
    ;; If definitely not an interpreter stub, then substitute for any
    ;; old references.
    (unless (or (eq (defined-fun-inlinep var) 'notinline)
                (and info
                     (or (fun-info-transforms info)
                         (fun-info-templates info)
                         (fun-info-ir2-convert info))))
      (let (type)
        (if (block-compile *compilation*)
            (progn
              (substitute-leaf fun var)
              ;; If in a simple environment, then we can allow backward
              ;; references to this function from following top-level
              ;; forms.
              (when simple-lexenv-p
                (setf (defined-fun-functional var) fun)))
            (substitute-leaf-if
             (lambda (ref)
               (if (policy ref (> recognize-self-calls 0))
                   t
                   (let ((type (or type
                                   (setf type (definition-type fun))))
                         (call (node-dest ref)))
                     (when (and (combination-p call)
                                (eq (combination-fun call)
                                    (ref-lvar ref))
                                (fun-type-p type))
                       (assert-call-type call type t :defined-here))
                     nil)))
             fun var))))
    fun))

;;; The two kinds of specialized XEP share (:FUNCTION :SPECIALIZED-XEP) in globaldb
;;; and are mutually exclusive (unboxed XEPs require fixed args only; keyword XEPs
;;; require >= 1 &KEY arg), but they differ in how they interact with block compilation
;;; and the interpreter:
;;;
;;; 1. Block compilation: unboxed XEPs alter the IR2/GTN call and return conventions
;;;    (:UNBOXED return-info on the tail-set), which conflicts with block compilation's
;;;    local-call substitution (lp#2131118) and is redundant, because local calls
;;;    already pass unboxed floats directly. Keyword XEPs use the ordinary calling
;;;    convention.
;;;
;;; 2. Interpreter: unboxed XEPs are compiler-only, whereas keyword XEPs still record
;;;    their specialization in globaldb when interpreted. If called from compiled code,
;;;    FIND-OR-CREATE-FDEFN initializes the specialized fdefn with a REKEYWORDIFYING-CLOSURE
;;;    that reconstructs the keyword arglist and dispatches to the stem name.
;;;
;;;    This supports a massively-parallel separate-compilation model (e.g. Bazel's
;;;    lisp_library, as described in ELS 2016) where maintaining a fine-grained
;;;    file dependency DAG is impractical and abundant worker CPUs are traded for
;;;    wall-clock latency: given a coarsely ordered chain of files 0..N-1, file k is
;;;    compiled in its own process by LOADing source files 0..k-1 under sb-fasteval
;;;    (which lazily skips unexecuted bodies) and running COMPILE-FILE only on file k.
;;;    Serializing on earlier files' COMPILE-FILE outputs (even with .cfasl files)
;;;    would still impose an O(N) critical path, because file k must wait for each
;;;    earlier file's compiler run to emit its .cfasl.
;;;
;;;    The trade-off of LOADing raw sources is that COMPILE-FILE on file k cannot see
;;;    compiler-only analyses of earlier files (such as *DERIVE-FUNCTION-TYPES*).
;;;    A compile-for-effect-only approach (like SBCL's own make-host-2) avoids loading
;;;    FASLs of earlier files, but requires strict EVAL-WHEN (:COMPILE-TOPLEVEL)
;;;    discipline that general user code rarely obeys. Because keyword specializations
;;;    depend only on the lambda list and policy, recording them on interpreted DEFUNs
;;;    lets compiled callers still emit positional keyword calls targeting the
;;;    specialized XEP that will be installed once all compiled FASLs are loaded together.

;;; Return what follows the name in the name of the unboxed XEP that a function
;;; with NAME and LAMBDA-LIST gets, or NIL.
(defun unboxed-specialization (name lambda-list)
  (let ((type (info :function :type name)))
    (and #-(or arm64 x86-64) nil
         (fun-type-p type)
         (eq (info :function :where-from name) :declared)
         (not (or (fun-type-optional type)
                  (fun-type-keyp type)
                  (fun-type-rest type)))
         (proper-list-p lambda-list)
         (not (intersection lambda-list lambda-list-keywords))
         (= (length lambda-list)
            (length (fun-type-required type)))
         (or (loop for arg in (fun-type-required type)
                   thereis (csubtypep arg (specifier-type 'double-float)))
             (let ((return (fun-type-returns type)))
               (and (values-type-p return)
                    (not (or (values-type-optional return)
                             (values-type-rest return)))
                    (loop for value in (values-type-required return)
                          thereis (csubtypep value (specifier-type 'double-float))))))
         ;; To be clear, this final clause is the result of the predicate:
         ;; (ARG-TYPES RESULT-TYPE)
         (cdr (type-specifier type)))))

;;; Return the keyword part of LAMBDA-LIST if it makes sense to create
;;; a specialization under POLICY, or NIL otherwise.
(defun keyword-specialization (lambda-list policy &optional specs)
  (handler-bind ((warning #'muffle-warning))
    (dolist (spec specs)
      (when (and (typep spec '(cons (eql optimize)))
                 (proper-list-p spec))
        (setq policy (process-optimize-decl spec (%coerce-to-policy policy))))))
  (multiple-value-bind (llks required optional rest keys)
      (parse-lambda-list lambda-list :silent t)
    (declare (ignore optional rest))
    (let ((nreq (length required))
          (nkeys (length keys))
          (keywords (mapcar (lambda (spec) (values (parse-key-arg-spec spec))) keys)))
      (when (and keys
                 (not (policy policy (= insert-step-conditions 3)))
                 (< nreq 1000)
                 (< nkeys 1000)
                 (< (+ nreq (* 2 nkeys)) 2000)
                 (not (logtest llks (lambda-list-keyword-mask '(&optional &rest &more))))
                 ;; A keyword named :allow-other-keys is too fubar to bother with.
                 (not (memq :allow-other-keys keywords)))
        `(&key ,nreq ,@keywords)))))

;;; Number of keywords below which we avoid using a bitmask to specify
;;; the values, instead preferring to pass an unbound-marker
(defconstant suppliedp-mask-min-keywords 4)

(defun keyword-xep-mask-count (nkeys)
  (if (>= nkeys suppliedp-mask-min-keywords)
      (ceiling nkeys sb-vm:n-fixnum-bits)
      0))

;;; Convert LAMBDA as the definition of the global function NAME. Return the
;;; function to install, and its specialized XEP if it gets one.
;;;
;;; This is one of the major places where the semantics of block
;;; compilation is handled. Substitution for global names is totally
;;; inhibited if (block-compile *compilation*) is NIL. And if
;;; (block-compile *compilation*) is true and entry points are
;;; specified, then we don't install global definitions for non-entry
;;; functions (effectively turning them into local lexical functions.)
(defun ir1-convert-defun (name lambda specialize)
  (flet ((convert (lambda &key (name name) (globalp t))
           (let ((*current-path* (ensure-source-path `(function ,lambda))))
             (ir1-convert-lambda lambda :source-name name
                                        :maybe-add-debug-catch t
                                        :allow-lambda-for-defun t
                                        :globalp globalp)))
         (specialized-name (specialization)
           `(specialized-xep ,name ,@specialization)))
    (let* ((block-compile (eq (block-compile *compilation*) t))
           (entry-points (and block-compile (entry-points *compilation*)))
           (lambda-list (second lambda))
           (unboxed (and specialize
                         (not block-compile)
                         (not (info :function :info name))
                         (unboxed-specialization name lambda-list))))
      (cond ((and entry-points (not (member name entry-points :test #'equal)))
             (convert lambda :globalp nil)
             nil)
            (unboxed
             (let* ((xep (convert lambda :name (specialized-name unboxed)))
                    (fun (convert `(lambda ,lambda-list
                                     (declare ,@(when (functional-top-level-defun-p xep)
                                                  '((top-level-form)))
                                              (muffle-conditions compiler-note))
                                     (multiple-value-prog1 (%funcall ,xep ,@lambda-list)
                                       ;; Avoid tail calls for unboxed returns.
                                       (values))))))
               (setf (functional-documentation fun) (functional-documentation xep)
                     (functional-inline-expansion fun) (functional-inline-expansion xep))
               (values fun xep)))
            (t
             (let* ((fun (convert lambda))
                    (keywords (and nil
                                   specialize
                                   (keyword-specialization lambda-list fun))))
               (values fun
                       (when keywords
                         (ir1-convert-keyword-xep fun (specialized-name keywords))))))))))

;;; %DEFUN is an ordinary function, but a compiled call to it also defines the
;;; function for the rest of the file, and the function may have two XEPs.
(defun ir1-convert-%defun (start next result form)
  (destructuring-bind (name fun &optional inline-lambda extra-info &rest rest) (cdr form)
    ;; Other callers can pass anything.
    (unless (and (typep fun '(cons (eql function) (cons (cons (eql lambda)) null)))
                 (constantp name)
                 (constantp extra-info))
      (return-from ir1-convert-%defun
        (ir1-convert start next result `(%funcall #'sb-impl::%defun ,@(cdr form)))))
    (aver (null rest))
    (let ((ctran (make-ctran))
          (fun-name (constant-form-value name)))
      (multiple-value-bind (fun xep)
          (ir1-convert-defun fun-name (second fun)
                             (not (or inline-lambda
                                      (keywordp (constant-form-value extra-info))
                                      (eq (info :function :inlinep fun-name) 'notinline))))
        (cond (fun
               (when (and (functional-top-level-defun-p fun) (producing-fasl-file))
                 (setf (gethash fun-name (or (specializations *compilation*)
                                             (setf (specializations *compilation*)
                                                   (make-hash-table :test 'equal))))
                       (and xep (cddr (leaf-source-name xep)))))
               (enclose start ctran (if xep (list fun xep) (list fun)))
               (ir1-convert ctran next result
                            `(%funcall #'sb-impl::%defun ,name ,fun
                                       ,@(when (or xep inline-lambda extra-info)
                                           (list inline-lambda))
                                       ,@(when (or xep extra-info) (list extra-info))
                                       ,@(when xep (list xep)))))
              (t
               (ir1-convert start next result name)))))))
(setf (info :function :ir1-convert 'sb-impl::%defun) #'ir1-convert-%defun)

;;; Convert a lambda for global inline expansion.
;;;
;;; Unless an INLINE function, we temporarily clobber the inline
;;; expansion. This prevents recursive inline expansion of
;;; opportunistic pseudo-inlines.
(defun ir1-convert-inline-expansion (var inlinep)
  (declare (type defined-fun var))
  (let ((var-expansion (defined-fun-inline-expansion var)))
    (unless (eq inlinep 'inline)
      (setf (defined-fun-inline-expansion var) nil))
    (let* ((name (leaf-source-name var))
           (fun (ir1-convert-inline-lambda var-expansion
                                           :source-name name
                                           :ftype (and
                                                   (eq (leaf-where-from var) :declared)
                                                   (leaf-type var)))))
      (setf (functional-inlinep fun) inlinep)
      (assert-new-definition var fun)
      (setf (defined-fun-inline-expansion var) var-expansion)
      fun)))


;;; Entry point utilities

;;; Return a function for the Nth entry point.
(defun optional-dispatch-entry-point-fun (dispatcher n)
  (declare (type optional-dispatch dispatcher)
           (type unsigned-byte n))
  (let ((*lexenv* (functional-lexenv dispatcher))
        (*current-path* (optional-dispatch-source-path dispatcher)))
    (force (nth n (optional-dispatch-entry-points dispatcher)))))

;;; Store INLINE-LAMBDA as the inline expansion of NAME.
;;; EXTRA-INFO is either a keyword denoting that NAME pertains to
;;; an auto-generated defstruct function, or else it is the list of
;;; funargs that could be auto-dxified.
(defun %set-inline-expansion (name defined-fun inline-lambda extra-info
                                   &aux (defstruct-snippet
                                          (when (keywordp extra-info)
                                            extra-info))
                                        (dxable-args
                                          (unless (keywordp extra-info)
                                            extra-info)))
  (declare (inline make-dxable-args make-inlining-data))
  (cond (defstruct-snippet
         ;; In this case, NAME is a system-generated function. Warn if blowing away
         ;; a previously existing inline expansion coming from an ordinary DEFUN.
         ;; FIXME: It's tricky to correctly warn about stomping on a constructor
         ;; because it might actually be the right inline lambda.
         ;; Probably should compare with EQUALP.
         ;; FIXME: what does the below KLUDGE mean ?
         (unless (eq defstruct-snippet :constructor)
           (let ((old (info :function :inlining-data name)))
           ;; KLUDGE: This is like (NTH-VALUE 1 (FUN-NAME-INLINE-EXPANSION))
           ;; but expressed in a way that doesn't crash in cold-init.
             (when (or (typep old 'inlining-data) (consp old))
             ;; Any inline expansion that existed can't be useful.
               (warn "structure ~(~A~) ~S clobbers inline function"
                     defstruct-snippet name)))))
        (t
         (let ((info (info :function :source-transform name)))
           ;; If NAME was a defstruct snippet, and now it isn't, then warn
           ;; and remove the transform.
           (when (consp info)
             (clear-info :function :source-transform name)
             ;; This is serious enough that you can get two warnings:
             ;; - one because you redefined a function at all,
             ;; - and one because the source-transform is erased.
             (warn "redefinition of ~S clobbers structure ~:[accessor~;~(~a~)~]"
                   name (symbolp (cdr info)) (cdr info))))))
  ;; says CLHS: "Only an implementation that was willing to be responsible
  ;; for recompiling f if the definition of g changed incompatibly could
  ;; legitimately stack allocate the list argument to g in f."
  ;; Yeah, well, we're not going be responsible for bupkis.
  ;; If you want to do something dangerous, then do it.
  ;; Of course it would be nice NOT to warn when we haven't actually baked-in
  ;; any assumptions about callees, but I don't feel like adding more metadata
  ;; to track when we assumed something.
  (let ((old (fun-name-dx-args name)))
    (when (and old (not (subsetp old dxable-args)))
      (warn "redefinition of ~S with differing DYNAMIC-EXTENT declarations ~
is potentially harmful to already-compiled callers."
            name)))
  (if (or inline-lambda dxable-args)
      (setf (info :function :inlining-data name)
            (if dxable-args
                (if inline-lambda
                    (make-inlining-data inline-lambda dxable-args)
                    (make-dxable-args dxable-args))
                inline-lambda))
      (clear-info :function :inlining-data name))
  (when (and inline-lambda defined-fun)
    (setf (defined-fun-inline-expansion defined-fun)
          inline-lambda)))

;;; DEFUNs in the file being compiled are recorded in *COMPILATION*
;;; and not in globaldb, because the running image might never load
;;; them. In addition, an unboxed XEP with a stale specialization may
;;; get loaded, so recheck that it is still valid.
(defun fname-call-specialization (name)
  (let ((table (and (boundp '*compilation*) (specializations *compilation*))))
    (multiple-value-bind (specialization found) (and table (gethash name table))
      (if found
          specialization
          (let ((specialization (fname-has-specialized-xep-p name)))
            (when (and specialization
                       (or (eq (car specialization) '&key)
                           (and (eq (info :function :where-from name) :declared)
                                (equal specialization
                                       (cdr (type-specifier (global-ftype name)))))))
              specialization))))))

;;; the even-at-compile-time part of DEFUN
;;;
;;; INLINE-LAMBDA is either (LAMBDA (...) ...) or (LAMBDA-WITH-LEXENV ...)
;;; EXTRA-INFO is one of:
;;; * a symbol in {:ACCESSOR, :PREDICATE, :COPIER, :CONSTRUCTOR} if the function
;;;   came from defstruct; or
;;; * a possibly empty list of dynamic extent arguments.
;;; The inline lambda will be NIL for a structure accessor, predicate, or copier
;;; since those can always be reconstructed from a defstruct description.
(defun %compiler-defun (name compile-toplevel &optional inline-lambda extra-info)
  (cond (compile-toplevel
         (let ((defined-fun nil))
           (with-single-package-locked-error
               (:symbol name "defining ~S as a function")
             (setf defined-fun (get-defined-fun name)))
           (when (boundp '*lexenv*)
             (aver (producing-fasl-file))
             (let ((names (fun-names-in-this-file *compilation*)))
               (if (hashset-find names name)
                   (warn 'duplicate-definition :name name)
                   (hashset-insert names name))))
           ;; I don't know why this is guarded by (WHEN compile-toplevel),
           ;; because regular old %DEFUN is going to call this anyway.
           (%set-inline-expansion name defined-fun inline-lambda extra-info)))
        ((boundp 'sb-fasl::*current-fasl-group*)
         (let ((names (sb-fasl::fasl-group-fun-names sb-fasl::*current-fasl-group*)))
           (if (hashset-find names name)
               (warn 'duplicate-definition :name name)
               (hashset-insert names name)))))

  (become-defined-fun-name name)

  (values))
