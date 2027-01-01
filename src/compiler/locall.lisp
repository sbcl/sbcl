;;;; This file implements local call analysis. A local call is a
;;;; function call between functions being compiled at the same time.
;;;; If we can tell at compile time that such a call is legal, then we
;;;; change the combination to call the correct lambda, mark it as
;;;; local, and add this link to our call graph. Once a call is local,
;;;; it is then eligible for let conversion, which places the body of
;;;; the function inline.
;;;;
;;;; We cannot always do a local call even when we do have the
;;;; function being called. Calls that cannot be shown to have legal
;;;; arg counts are not converted.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

;;; This function propagates information from the variables in the
;;; function FUN to the actual arguments in CALL. This is also called
;;; by the VALUES IR1 optimizer when it sleazily converts MV-BINDs to
;;; LETs.
;;;
;;; We flush all arguments to CALL that correspond to unreferenced
;;; variables in FUN. We leave NILs in the COMBINATION-ARGS so that
;;; the remaining args still match up with their vars.
;;;
;;; We also apply the declared variable type assertion to the argument
;;; lvars.
(defun propagate-to-args (call fun)
  (declare (type combination call) (type clambda fun))
  (do ((args (basic-combination-args call) (cdr args))
       (vars (lambda-vars fun) (cdr vars))
       (policy (lexenv-policy (node-lexenv call))))
      ((null args))
    (let* ((var (car vars))
           (arg (car args))
           (name (or (and (lambda-var-arg-info var)
                          (arg-info-key (lambda-var-arg-info var)))
                     (lambda-var-%source-name var)))
           (type (leaf-type var)))
      (assert-lvar-type arg
                        type
                        policy
                        (if (functional-kind-eq fun optional)
                            (make-local-call-context fun name)
                            name))
      (unless (leaf-refs var)
        (flush-dest (car args))
        (setf (car args) nil))))

  (values))

;;; Propagate FTYPE to references and to optional entries, keeping
;;; sets in mind, ftype only affects callers, not the whole
;;; extent of the variables.
;;; constraint-propagate will do a more thorough job but this is
;;; faster and earlier.
(defun propagate-xep-arg-types (fun)
  (unless (eq (leaf-defined-type fun) *universal-type*)
    (flet ((to-refs (var type)
             (unless (or (eq type *universal-type*)
                         (basic-var-sets var))
               (setf (leaf-type var) type)
               (let ((s-type (make-single-value-type type)))
                 (dolist (ref (leaf-refs var))
                   (derive-node-type ref s-type))))))
      (typecase fun
        (clambda
         (loop for var in (lambda-vars fun)
               for type = (leaf-defined-type var)
               do
               (to-refs var (leaf-defined-type var))))
        (optional-dispatch
         ;; optional defaults might hide sets, and tracking them down is difficult
         (unless (loop for var in (optional-dispatch-arglist fun)
                       for info = (lambda-var-arg-info var)
                       thereis (and info
                                    (arg-info-default-p info)
                                    (let ((default (arg-info-default info)))
                                      (or (not (constantp default))
                                          (eq default '+keyword-absent+)
                                          (eq default '+keyword-poison+)))))
           (loop for var in (optional-dispatch-arglist fun)
                 for info = (lambda-var-arg-info var)
                 for default-type = (and info
                                         (or (eq (arg-info-kind info) :optional)
                                             (eq (arg-info-kind info) :keyword))
                                         (if (arg-info-default-p info)
                                             (ctype-of (constant-form-value (arg-info-default info)))
                                             (specifier-type 'null)))
                 do (to-refs var (if default-type
                                     (type-union (leaf-defined-type var) default-type)
                                     (leaf-defined-type var))))))))))

;;; Given a local call CALL to FUN, set up the correct dynamic extent
;;; for the associated args of CALL corresponding to declared dynamic
;;; extent LAMBDA-VARs. We do this now so that we can find the right
;;; dynamic extent even when variables are substituted.
(defun mark-dynamic-extent-args (call fun)
  (declare (type combination call) (type clambda fun))
  (let (dynamic-extent)
    (loop for arg in (basic-combination-args call)
          for var in (lambda-vars fun)
          do (when (and arg (leaf-dynamic-extent var) (not (lvar-dynamic-extent arg)))
               (unless dynamic-extent
                 (setq dynamic-extent (insert-dynamic-extent call)))
               (setf (lvar-dynamic-extent arg) dynamic-extent)
               (push arg (dynamic-extent-values dynamic-extent)))))
  (values))

;;; This function handles merging the tail sets if CALL is potentially
;;; tail-recursive, and is a call to a function with a different
;;; TAIL-SET than CALL's FUN. This must be called whenever we alter
;;; IR1 so as to place a local call in what might be a tail-recursive
;;; context. Note that any call which returns its value to a RETURN is
;;; considered potentially tail-recursive, since any implicit MV-PROG1
;;; might be optimized away.
;;;
;;; We destructively modify the set for the calling function to
;;; represent both, and then change all the functions in callee's set
;;; to reference the first. If we do merge, we reoptimize the
;;; RETURN-RESULT lvar to cause IR1-OPTIMIZE-RETURN to recompute the
;;; tail set type.
(defun merge-tail-sets (call &optional (new-fun (combination-lambda call)))
  (declare (type basic-combination call) (type clambda new-fun))
  (let ((return (node-dest call)))
    (when (and (return-p return)
               (not (functional-kind-eq new-fun deleted zombie)))
      (let ((call-set (lambda-tail-set (node-home-lambda call)))
            (fun-set (lambda-tail-set new-fun)))
        (unless (eq call-set fun-set)
          (let ((funs (tail-set-funs fun-set)))
            (when (tail-set-optimistic-type fun-set)
              (dolist (fun funs)
                (dolist (ref (leaf-refs fun))
                  (let ((dest (node-dest ref)))
                    (when (combination-p dest)
                      (note-optimistic-change dest))))))
            (dolist (fun funs)
              (setf (lambda-tail-set fun) call-set))

            (setf (tail-set-funs call-set)
                  (nconc (tail-set-funs call-set) funs)
                  (tail-set-recursive-type call-set) nil
                  (tail-set-type call-set)
                  (values-type-union (tail-set-type call-set)
                                     (tail-set-type fun-set))))
          (reoptimize-lvar (return-result return))
          t)))))

;;; Convert a combination into a local call. We PROPAGATE-TO-ARGS, set
;;; the combination kind to :LOCAL, add FUN to the CALLS of the
;;; function that the call is in, call MERGE-TAIL-SETS, then replace
;;; the function in the REF node with the new function.
;;;
;;; We change the REF last, since changing the reference can trigger
;;; LET conversion of the new function, but will only do so if the
;;; call is local. Note that the replacement may trigger LET
;;; conversion or other changes in IR1. We must call MERGE-TAIL-SETS
;;; with NEW-FUN before the substitution, since after the substitution
;;; (and LET conversion), the call may no longer be recognizable as
;;; tail-recursive.
(defun convert-call (ref call fun)
  (declare (type ref ref) (type combination call) (type clambda fun))
  (propagate-to-args call fun)
  (setf (basic-combination-kind call) :local)
  (sset-adjoin fun (lambda-calls-or-closes (node-home-lambda call)))
  (mark-dynamic-extent-args call fun)
  (merge-tail-sets call fun)
  (change-ref-leaf ref fun)
  (values))

;;;; external entry point creation

;;; Return a LAMBDA form that can be used as the definition of the XEP
;;; for FUN.
;;;
;;; If FUN is a LAMBDA, then we check the number of arguments
;;; (conditional on policy) and call FUN with all the arguments.
;;;
;;; If FUN is an OPTIONAL-DISPATCH, then we dispatch off of the number
;;; of supplied arguments by doing do an = test for each entry-point,
;;; calling the entry with the appropriate prefix of the passed
;;; arguments.
;;;
;;; If there is a &MORE arg, then there are a couple of optimizations
;;; that we make (more for space than anything else):
;;; -- If MIN-ARGS is 0, then we make the more entry a T clause, since
;;;    no argument count error is possible.
;;; -- We can omit the = clause for the last entry-point, allowing the
;;;    case of 0 more args to fall through to the more entry.
;;;
;;; We don't bother to policy conditionalize wrong arg errors in
;;; optional dispatches, since the additional overhead is negligible
;;; compared to the cost of everything else going on.
;;;
;;; Note that if policy indicates it, argument type declarations in
;;; FUN will be verified. Since nothing is known about the type of the
;;; XEP arg vars, type checks will be emitted when the XEP's arg vars
;;; are passed to the actual function.
(defun make-xep-lambda-expression (fun)
  (declare (type functional fun))
  (etypecase fun
    (clambda
     (let* ((n-supplied (gensym))
            (nargs (length (lambda-vars fun)))
            (temps (make-gensym-list nargs))
            (name (functional-%source-name fun))
            (info (info :function :info name))
            (is-unboxed-xep (unboxed-specialized-xep-name-p name))
            (fun-type (cond (is-unboxed-xep
                             (specifier-type `(function ,@(cddr name))))
                            ((and info (ir1-attributep (fun-info-attributes info) fixed-args))
                             (info :function :type name))))
            (types (cond (fun-type
                          (loop for var in (lambda-vars fun)
                                for type in (fun-type-required fun-type)
                                for temp in temps
                                collect `(type ,(type-specifier type) ,temp)))
                         ((functional-alien-type fun)
                          (loop for var in (lambda-vars fun)
                                for temp in temps
                                collect `(type ,(type-specifier (lambda-var-type var))
                                               ,temp))))))
       (flet ((check-defined-types (temps)
                (loop for var in (lambda-vars fun)
                      for type = (leaf-defined-type var)
                      for temp in temps
                      collect (if (eq type *universal-type*)
                                  temp
                                  `(the* (,type
                                          :context ,(lambda-var-%source-name var))
                                         ,temp)))))
         `(lambda (,n-supplied ,@temps)
            (declare (type index ,n-supplied)
                     (ignore ,n-supplied)
                     ,@types)
            (%funcall ,fun ,@ (check-defined-types temps))))))
    (optional-dispatch
     ;; Force conversion of all entries
     (optional-dispatch-entry-point-fun fun 0)
     (let* ((min (optional-dispatch-min-args fun))
            (max (optional-dispatch-max-args fun))
            (more (optional-dispatch-more-entry fun))
            (n-supplied (gensym))
            (temps (make-gensym-list max))
            (main (optional-dispatch-main-entry fun))
            (vars (lambda-vars main))
            (optional-vars (nthcdr min vars))
            (keyp (optional-dispatch-keyp fun))
            (used-eps (nreverse
                       ;; Ignore only the entries at the tail, can't
                       ;; deal with the values being used by
                       ;; subsequent default forms at the moment
                       (loop with previous-unused = t
                             for last = t then nil
                             for promise in (reverse (optional-dispatch-entry-points fun))
                             for ep = (force promise)
                             for n downfrom max
                             for optional-n downfrom (- max min)
                             unless (and previous-unused
                                         (can-ignore-optional-ep optional-n optional-vars
                                                                 keyp))
                             collect (cons ep n)
                             and do (setf previous-unused (eq ep main))
                             else if (and last more)
                             collect (cons main (1+ n)))))
            (optional-checked 0))
       (flet ((check-types (n)
                (let ((vars vars))
                  (loop for i below n
                        for temp in temps
                        for var = (pop vars)
                        for info = (lambda-var-arg-info var)
                        for type = (and (>= i optional-checked)
                                        (cond ((and info
                                                    (eq (arg-info-kind info) :optional)
                                                    (neq (leaf-defined-type var) *universal-type*))
                                               ;; Don't delegate to propagate-to-args or
                                               ;; it will check default values too, but
                                               ;; FTYPEs are for calls and not definitions.
                                               (leaf-defined-type var))
                                              ((neq (leaf-type var) *universal-type*)
                                               (leaf-type var))))
                        when type
                        collect
                        `(the* (,type
                                :context ,(lambda-var-%source-name var))
                               ,temp)
                        when (and info
                                  (arg-info-supplied-p info))
                        do (pop vars)
                        finally (setf optional-checked n))))
              (check-required-types ()
                (loop repeat min
                      for var in vars
                      for type = (leaf-defined-type var)
                      for temp in temps
                      unless (eq type *universal-type*)
                      collect `(the* (,type
                                      :context ,(lambda-var-%source-name var))
                                     ,temp))))
         `(lambda (,n-supplied ,@temps)
            (declare (type index ,n-supplied)
                     (ignorable ,n-supplied))
            ,@(check-required-types)
            (cond
              ,@(loop for ((ep . n) . next) on used-eps
                      collect
                      (cond (next
                             `((progn
                                 ,@(check-types n)
                                 (eq ,n-supplied ,n))
                               (%funcall ,ep ,@(subseq temps 0 n))))
                            (more
                             (with-unique-names (n-context n-count)
                               `(t
                                 ,@(check-types n)
                                 ,(if (= max n)
                                      `(multiple-value-bind (,n-context ,n-count)
                                           (%more-arg-context ,n-supplied ,max)
                                         (%funcall ,more ,@temps ,n-context ,n-count))
                                      ;; The &rest var is unused, call the main entry point directly
                                      `(%funcall ,ep
                                                 ,@(loop for supplied-p = nil
                                                         then (and info
                                                                   (arg-info-supplied-p info))
                                                         with vars = temps
                                                         for x in (lambda-vars ep)
                                                         for info = (lambda-var-arg-info x)
                                                         collect
                                                         (cond (supplied-p
                                                                t)
                                                               ((and info
                                                                     (eq (arg-info-kind info)
                                                                         :more-count))
                                                                0)
                                                               (t
                                                                (pop vars)))))))))
                            (t
                             `(t
                               ,@(check-types n)
                               ;; Arg-count checking is performed before this step,
                               ;; arranged by INIT-XEP-ENVIRONMENT,
                               ;; perform the last action unconditionally,
                               ;; and without this the function derived type will be bad.
                               (%funcall ,ep ,@(subseq temps 0 n)))))))))))))

(defun can-ignore-optional-ep (n vars keyp)
  (let ((var (loop with i = n
                   for var in vars
                   when (and (lambda-var-arg-info var)
                             (minusp (decf i)))
                   return var)))
    (when (and var
               (not (lambda-var-refs var))
               (eq (leaf-defined-type var) *universal-type*) ;; ftype
               (eq (lambda-var-type var) *universal-type*))
      (let* ((info (lambda-var-arg-info var))
             (kind (arg-info-kind info)))
        (or (and (eq kind :optional)
                 (not (arg-info-supplied-p info))
                 (constantp (arg-info-default info)))
            (and (eq kind :rest)
                 (not keyp)))))))

;;; Make an external entry point (XEP) for FUN and return it. We
;;; convert the result of MAKE-XEP-LAMBDA in the correct environment,
;;; then associate this lambda with FUN as its XEP. After the
;;; conversion, we iterate over the function's associated lambdas,
;;; redoing local call analysis so that the XEP calls will get
;;; converted.
;;;
;;; We set REANALYZE and REOPTIMIZE in the component, just in case we
;;; discover an XEP after the initial local call analyze pass.
(defun make-xep (fun)
  (declare (type functional fun))
  (aver (null (functional-entry-fun fun)))
  (with-ir1-environment-from-node (lambda-bind (main-entry fun))
    (let* ((*lexenv* (if (neq (lexenv-policy (functional-lexenv fun))
                              (lexenv-policy *lexenv*))
                         (make-lexenv :policy (lexenv-policy (functional-lexenv fun)))
                         *lexenv*))
           (xep (ir1-convert-lambda (make-xep-lambda-expression fun)
                                    :debug-name (debug-name
                                                 'xep (leaf-debug-name fun)))))
      (setf (functional-kind xep) (functional-kind-attributes external)
            (leaf-ever-used xep) t
            (functional-entry-fun xep) fun
            (functional-entry-fun fun) xep
            (component-reanalyze *current-component*) t
            (leaf-type xep) (definition-type fun))
      (reoptimize-component *current-component* :maybe)
      (etypecase fun
        (clambda
         (locall-analyze-fun-1 fun))
        (optional-dispatch
         (dolist (ep (optional-dispatch-entry-points fun))
           (locall-analyze-fun-1 (force ep)))
         (when (optional-dispatch-more-entry fun)
           (locall-analyze-fun-1 (optional-dispatch-more-entry fun)))))
      (propagate-xep-arg-types fun)
      xep)))

;;; Notice a REF that is not in a local-call context. If the REF is
;;; already to an XEP, then do nothing, otherwise change it to the
;;; XEP, making an XEP if necessary.
;;;
;;; If REF is to a special :CLEANUP or :ESCAPE function, then we treat
;;; it as though it was not an XEP reference (i.e. leave it alone).
(defun reference-entry-point (ref)
  (declare (type ref ref))
  (let ((fun (ref-leaf ref)))
    (unless (or (xep-p fun)
                (functional-kind-eq fun escape cleanup zombie deleted))
      (change-ref-leaf ref (or (functional-entry-fun fun)
                               (make-xep fun))))))

;;; Attempt to convert all references to FUN to local calls. The
;;; reference must be the function for a call, and the function lvar
;;; must be used only once, since otherwise we cannot be sure what
;;; function is to be called. The call lvar would be multiply used if
;;; there is hairy stuff such as conditionals in the expression that
;;; computes the function.
;;;
;;; If we cannot convert a reference, then we mark the referenced
;;; function as an entry-point, creating a new XEP if necessary. We
;;; don't try to convert calls that are in error (:ERROR kind.)
;;;
;;; This is broken off from LOCALL-ANALYZE-COMPONENT so that people
;;; can force analysis of newly introduced calls. Note that we don't
;;; do LET conversion here.
(defun locall-analyze-fun-1 (fun)
  (declare (type functional fun))
  (let ((refs (leaf-refs fun)))
    (dolist (ref refs)
      (let* ((lvar (node-lvar ref))
             (dest (when lvar (lvar-dest lvar))))
        (unless (node-to-be-deleted-p ref)
          (cond ((and (basic-combination-p dest)
                      (eq (basic-combination-fun dest) lvar)
                      (eq (lvar-uses lvar) ref))

                 (convert-call-if-possible ref dest)
                 ;; It might have been deleted by CONVERT-CALL-IF-POSSIBLE
                 (when (functional-kind-eq fun deleted)
                   (return-from locall-analyze-fun-1))
                 (unless (eq (basic-combination-kind dest) :local)
                   (reference-entry-point ref)))
                (t
                 (reference-entry-point ref)))))))

  (values))

;;; We examine all NEW-FUNCTIONALS in COMPONENT, attempting to convert
;;; calls into local calls when it is legal. We also attempt to
;;; convert each LAMBDA to a LET. LET conversion is also triggered by
;;; deletion of a function reference, but functions that start out
;;; eligible for conversion must be noticed sometime.
;;;
;;; Note that there is a lot of action going on behind the scenes
;;; here, triggered by reference deletion. In particular, the
;;; COMPONENT-LAMBDAS are being hacked to remove newly deleted and LET
;;; converted LAMBDAs, so it is important that the LAMBDA is added to
;;; the COMPONENT-LAMBDAS when it is. Also, the
;;; COMPONENT-NEW-FUNCTIONALS may contain all sorts of drivel, since
;;; it is not updated when we delete functions, etc. Only
;;; COMPONENT-LAMBDAS is updated.
;;;
;;; COMPONENT-REANALYZE-FUNCTIONALS is treated similarly to
;;; COMPONENT-NEW-FUNCTIONALS, but we don't add lambdas to the
;;; LAMBDAS.
(defun locall-analyze-component (component)
  (declare (type component component))
  (loop
    (let* ((new (pop (component-new-functionals component)))
           (fun (or new (pop (component-reanalyze-functionals component)))))
      (unless fun
        (return))
      (setf (functional-reanalyze fun) nil)
      (let ((kind (functional-kind fun)))
        (cond ((or (functional-somewhat-letlike-p fun)
                   (logtest kind (functional-kind-attributes deleted zombie))))
              ((and (null (leaf-refs fun))
                    (eql kind (functional-kind-attributes nil))
                    (not (functional-entry-fun fun)))
               (delete-functional fun))
              (t
               (when (and new (lambda-p fun))
                 (push fun (component-lambdas component)))
               (locall-analyze-fun-1 fun)
               (when (lambda-p fun)
                 (or (maybe-let-convert fun component)
                     (maybe-convert-to-assignment fun))))))))
  (values))

(defun locall-analyze-clambdas-until-done (clambdas)
  (loop
   (let ((did-something nil))
     (dolist (clambda clambdas)
       (let* ((component (lambda-component clambda))
              (*all-components* (list component)))
         (when (or (component-new-functionals component)
                   (component-reanalyze-functionals component))
           (setf did-something t)
           (locall-analyze-component component))))
     (unless did-something
       (return))))
  ;; find-initial-dfo doesn't do a good job of ignoring unreachable
  ;; functions.
  (dolist (clambda clambdas)
    (let ((component (lambda-component clambda)))
      (find-dfo component t)
      (clear-flags component)))
  (values))

;;; If policy is auspicious and CALL is not in an XEP and we don't seem
;;; to be in an infinite recursive loop, then change the reference to
;;; reference a fresh copy. We return whichever function we decide to
;;; reference.
(defun maybe-expand-local-inline (original-functional ref call)
  (if (and (policy call
               (and (>= speed space)
                    (>= speed compilation-speed)))
           (not (functional-kind-eq (node-home-lambda call) external))
           (inline-expansion-ok call original-functional))
      (let* ((end (component-last-block (node-component call)))
             (pred (block-prev end)))
        (multiple-value-bind (losing-local-object converted-lambda)
            (catch 'locall-already-let-converted
              (with-ir1-environment-from-node call
                (let* ((*inline-expansions*
                         (register-inline-expansion original-functional call))
                       (functional-lexenv (functional-lexenv original-functional))
                       (call-policy (lexenv-policy (node-lexenv call)))
                       ;; The inline expansion should be converted
                       ;; with the policy in effect at this call site,
                       ;; not the policy saved in the original
                       ;; functional.
                       (*lexenv*
                         (if (eq (lexenv-policy functional-lexenv)
                                  call-policy)
                             functional-lexenv
                             (make-lexenv :default functional-lexenv
                                          :policy call-policy))))
                  (values nil
                          (ir1-convert-lambda
                           (functional-inline-expansion original-functional)
                           :debug-name (debug-name 'local-inline
                                                   (leaf-%source-name original-functional)))))))
          (cond (losing-local-object
                 (if (functional-p losing-local-object)
                     (let ((*compiler-error-context* call))
                       (compiler-notify "couldn't inline expand because expansion ~
                                         calls this LET-converted local function:~
                                         ~%  ~S"
                                        (leaf-debug-name losing-local-object)))
                     (let ((*compiler-error-context* call))
                       (compiler-notify "implementation limitation: couldn't inline ~
                                         expand because expansion refers to ~
                                         the optimized away object ~S."
                                        losing-local-object)))
                 (loop for block = (block-next pred) then (block-next block)
                       until (eq block end)
                       do (setf (block-delete-p block) t))
                 (loop for block = (block-next pred) then (block-next block)
                       until (eq block end)
                       do (delete-block block t))
                 original-functional)
                (t
                 (change-ref-leaf ref converted-lambda)
                 converted-lambda))))
      original-functional))

;;; Dispatch to the appropriate function to attempt to convert a call.
;;; REF must be a reference to a FUNCTIONAL. This is called in IR1
;;; optimization as well as in local call analysis. If the call is is
;;; already :LOCAL, we do nothing. If the call is already scheduled
;;; for deletion, also do nothing (in addition to saving time, this
;;; also avoids some problems with optimizing collections of functions
;;; that are partially deleted.)
;;;
;;; This is called both before and after FIND-INITIAL-DFO runs. When
;;; called on a :INITIAL component, we don't care whether the caller
;;; and callee are in the same component. Afterward, we must stick
;;; with whatever component division we have chosen.
;;;
;;; Before attempting to convert a call, we see whether the function
;;; is supposed to be inline expanded. Call conversion proceeds as
;;; before after any expansion.
;;;
;;; We bind *COMPILER-ERROR-CONTEXT* to the node for the call so that
;;; warnings will get the right context.
(defun convert-call-if-possible (ref call)
  (declare (type ref ref) (type basic-combination call))
  (let* ((block (node-block call))
         (component (block-component block))
         (original-fun (ref-leaf ref)))
    (aver (functional-p original-fun))
    (unless (or (member (basic-combination-kind call) '(:local :error))
                (node-to-be-deleted-p call)
                (functional-kind-eq original-fun toplevel-xep deleted))
      (let ((fun (if (xep-p original-fun)
                     (functional-entry-fun original-fun)
                     original-fun))
            (*compiler-error-context* call))

        (when (and (or (eq (functional-inlinep fun) 'inline)
                       (and (and (neq (component-kind component) :initial)
                                 (neq (node-component (lambda-bind (main-entry fun))) component))
                            ;; If it's in a different component then inline it anyway,
                            ;; othrewise it won't get any benefits of maybe-inline.
                            (eq (functional-inlinep fun) 'maybe-inline)))

                   (rest (leaf-refs original-fun))
                   ;; Some REFs are already unused bot not yet deleted,
                   ;; avoid unnecessary inlining
                   (> (count-if #'node-lvar (leaf-refs original-fun)) 1)
                   ;; Don't inline if the function is not going to be
                   ;; let-converted.
                   (let-convertable-p call fun))
          (setq fun (maybe-expand-local-inline fun ref call)))
        ;; Expanding inline might move it to the current component
        (when (or (eq (component-kind component) :initial)
                  (eq (node-component (lambda-bind (main-entry fun))) component))
          (aver (functional-kind-eq fun nil escape cleanup optional assignment))
          (cond ((mv-combination-p call)
                 (convert-mv-call ref call fun))
                ((lambda-p fun)
                 (convert-lambda-call ref call fun))
                (t
                 (convert-hairy-call ref call fun)))))))

  (values))

(defun let-convertable-p (call fun)
  (cond ((mv-combination-p call)
         (and (looks-like-an-mv-bind fun)
              (not (functional-entry-fun fun))))
        ((lambda-p fun)
         t)
        (t ;; Hairy
         (let ((min-args (optional-dispatch-min-args fun))
               (max-args (optional-dispatch-max-args fun))
               (call-args (length (combination-args call))))
           (cond ((< call-args min-args)
                  nil)
                 ((<= call-args max-args)
                  t)
                 ((optional-dispatch-more-entry fun)
                  (convert-more-call-p call fun)))))))

;;; Attempt to convert a multiple-value call. The only interesting
;;; case is a call to a function that LOOKS-LIKE-AN-MV-BIND, has
;;; exactly one reference and no XEP, and is called with one values
;;; lvar.
;;;
;;; We change the call to be to the last optional entry point and
;;; change the call to be local. Due to our preconditions, the call
;;; should eventually be converted to a let, but we can't do that now,
;;; since there may be stray references to the e-p lambda due to
;;; optional defaulting code.
;;;
;;; We also use variable types for the called function to construct an
;;; assertion for the values lvar.
;;;
;;; See CONVERT-CALL for additional notes on MERGE-TAIL-SETS, etc.
(defun convert-mv-call (ref call fun)
  (declare (type ref ref) (type mv-combination call) (type functional fun))
  (when (and (looks-like-an-mv-bind fun)
             (singleton-p (leaf-refs fun))
             (not (functional-entry-fun fun)))
    (let* ((*current-component* (node-component ref))
           (ep (optional-dispatch-entry-point-fun
                fun (optional-dispatch-max-args fun)))
           (args (basic-combination-args call)))
      (when (and (null (leaf-refs ep))
                 (or (singleton-p args)
                     (call-all-args-fixed-p call)))
        (aver (= (optional-dispatch-min-args fun) 0))
        (setf (basic-combination-kind call) :local)
        (sset-adjoin ep (lambda-calls-or-closes (node-home-lambda call)))
        (merge-tail-sets call ep)
        (change-ref-leaf ref ep)
        (let ((vars (lambda-vars ep))
              (policy (lexenv-policy (node-lexenv call))))
          (if (singleton-p args)
              (assert-lvar-type
               (first args)
               (make-short-values-type (mapcar #'leaf-type vars))
               policy)
              (loop for arg in args
                    while vars
                    do (assert-lvar-type
                        arg
                        (make-short-values-type
                         (loop repeat (nth-value 1 (values-types (lvar-derived-type arg)))
                               while vars
                               collect (leaf-type (pop vars))))
                        policy)))))))
  (values))

;;; Convenience function to mark local calls as known bad.
(defun transform-call-with-ir1-environment (node lambda default-name)
  (aver (combination-p node))
  (with-ir1-environment-from-node node
    (transform-call node lambda
                    (or (combination-fun-source-name node nil)
                        default-name)
                    nil)))

(defun warn-invalid-local-call (node count &rest warn-arguments)
  (declare (notinline warn)) ; See COMPILER-WARN for rationale
  (aver (combination-p node))
  (aver (typep count 'unsigned-byte))
  (apply 'warn warn-arguments) ; XXX: Should this be COMPILER-WARN?
  (transform-call-with-ir1-environment
   node
   `(lambda (&rest args)
      (declare (ignore args))
      (%local-arg-count-error ,count ',(combination-fun-debug-name node)))
   '%local-arg-count-error))

;;; Attempt to convert a call to a lambda. If the number of args is
;;; wrong, we give a warning and mark the call as :ERROR to remove it
;;; from future consideration. If the argcount is O.K. then we just
;;; convert it.
(defun convert-lambda-call (ref call fun)
  (declare (type ref ref) (type combination call) (type clambda fun))
  (let ((nargs (length (lambda-vars fun)))
        (n-call-args (length (combination-args call))))
    (cond ((= n-call-args nargs)
           (convert-call ref call fun))
          (t
           (warn-invalid-local-call call n-call-args
            'local-argument-mismatch
            :format-control
            "function called with ~R argument~:P, but wants exactly ~R"
            :format-arguments (list n-call-args nargs))))))

;;;; &OPTIONAL, &MORE and &KEYWORD calls

;;; This is similar to CONVERT-LAMBDA-CALL, but deals with
;;; OPTIONAL-DISPATCHes. If only fixed args are supplied, then convert
;;; a call to the correct entry point. If &KEY args are supplied, then
;;; dispatch to a subfunction. We don't convert calls to functions
;;; that have a &MORE (or &REST) arg.
(defun convert-hairy-call (ref call fun)
  (declare (type ref ref) (type combination call)
           (type optional-dispatch fun))
  (let ((min-args (optional-dispatch-min-args fun))
        (max-args (optional-dispatch-max-args fun))
        (call-args (length (combination-args call))))
    (cond ((< call-args min-args)
           (warn-invalid-local-call call call-args
            'local-argument-mismatch
            :format-control
            "function called with ~R argument~:P, but wants at least ~R"
            :format-arguments (list call-args min-args)))
          ((<= call-args max-args)
           (convert-call ref call
                         (let ((ep (let ((*current-component* (node-component ref)))
                                     (optional-dispatch-entry-point-fun
                                      fun (- call-args min-args)))))
                           ;; Going directly to an entry point can
                           ;; confuse constraint propagation, disable
                           ;; it until optional-dispatch is removed
                           ;; completely by delete-optional-dispatch
                           (setf (lambda-local-call-constraints ep) nil)
                           ep)))
          ((optional-dispatch-more-entry fun)
           ;; If there are multiple calls to a local function with &rest
           ;; and they all have the same number of arguments,
           ;; make a new local function with fixed arguments in which
           ;; the optional-dispatch entry will be inlined.
           (cond ((and (cdr (leaf-refs fun))
                       (or (not (functional-entry-fun fun))
                           (not (leaf-refs (functional-entry-fun fun))))
                       (not (functional-inlinep fun))
                       (loop for var in (optional-dispatch-arglist fun)
                             for info = (lambda-var-arg-info var)
                             thereis (and info
                                          (eq (arg-info-kind info) :rest)))
                       (let (lengths
                             unequal)
                         (block nil
                           (map-refs (lambda (dest lvar)
                                       (if (and (combination-p dest)
                                                (eq (combination-fun dest) lvar))
                                           (let ((length (length (combination-args dest))))
                                             (if lengths
                                                 (if (/= length lengths)
                                                     (setf unequal t))
                                                 (setf lengths length)))
                                           (return)))
                                     fun)
                           (unless unequal
                             (with-ir1-environment-from-node call
                               (let* ((vars (make-gensym-list lengths))
                                      (shim (ir1-convert-lambda
                                             `(lambda ,vars
                                                (%funcall ,fun ,@vars))
                                             :debug-name (lvar-fun-debug-name
                                                          (basic-combination-fun call))))
                                      (enclose (functional-enclose fun))
                                      (new-ref (car (leaf-refs fun))))
                                 ;; SHIM needs a closure if it is also
                                 ;; referenced outside of local calls.
                                 (when enclose
                                   (push shim (enclose-funs enclose))
                                   (setf (functional-enclose shim) enclose))
                                 (setf (leaf-dynamic-extent shim)
                                       (leaf-dynamic-extent fun))
                                 (substitute-leaf-if (lambda (x)
                                                       (not (eq x new-ref)))
                                                     shim fun)
                                 (locall-analyze-fun-1 fun)
                                 (locall-analyze-fun-1 shim)
                                 t)))))))
                 (t
                  (convert-more-call ref call fun))))
          (t
           (warn-invalid-local-call call call-args
            'local-argument-mismatch
            :format-control
            "function called with ~R argument~:P, but wants at most ~R"
            :format-arguments
            (list call-args max-args)))))
  (values))

;;; This function is used to convert a call to an entry point when
;;; complex transformations need to be done on the original arguments.
;;; ENTRY is the entry point function that we are calling. VARS is a
;;; list of variable names which are bound to the original call
;;; arguments. IGNORES is the subset of VARS which are ignored. ARGS
;;; is the list of arguments to the entry point function.
;;;
;;; In order to avoid gruesome graph grovelling, we introduce a new
;;; function that rearranges the arguments and calls the entry point.
;;; We analyze the new function and the entry point immediately so
;;; that everything gets converted during the single pass.
(defun convert-hairy-fun-entry (ref call entry vars ignores args)
  (declare (list vars ignores args) (type ref ref) (type combination call)
           (type clambda entry))
  (let ((new-fun
          (with-ir1-environment-from-node call
            (ir1-convert-lambda
             `(lambda ,vars
                (declare (ignorable ,@ignores))
                (%funcall ,entry ,@args))
             :debug-name (debug-name 'hairy-function-entry
                                     (lvar-fun-debug-name
                                      (basic-combination-fun call)))))))
    (convert-call ref call new-fun)
    (dolist (ref (leaf-refs entry))
      (let ((lvar (node-lvar ref)))
        (when lvar
          (convert-call-if-possible ref (lvar-dest lvar)))))))

;;; Use CONVERT-HAIRY-FUN-ENTRY to convert a &MORE-arg call to a known
;;; function into a local call to the MAIN-ENTRY.
;;;
;;; First we verify that all keywords are constant and legal. If there
;;; aren't, then we warn the user and don't attempt to convert the call.
;;;
;;; We massage the supplied &KEY arguments into the order expected
;;; by the main entry. This is done by binding all the arguments to
;;; the keyword call to variables in the introduced lambda, then
;;; passing these values variables in the correct order when calling
;;; the main entry. Unused arguments (such as the keywords themselves)
;;; are discarded simply by not passing them along.
;;;
;;; If there is a &REST arg, then we bundle up the args and pass them
;;; to LIST.
(defun convert-more-call (ref call fun)
  (declare (type ref ref) (type combination call) (type optional-dispatch fun))
  (let* ((max (optional-dispatch-max-args fun))
         (arglist (optional-dispatch-arglist fun))
         (args (combination-args call))
         (more (nthcdr max args))
         (flame (policy call (or (> speed inhibit-warnings)
                                 (> space inhibit-warnings))))
         (loser nil)
         (allowp nil)
         (allow-found nil)
         (temps (make-gensym-list max))
         (more-temps (make-gensym-list (length more))))
    (collect ((ignores)
              (supplied)
              (key-vars))

      (dolist (var arglist)
        (let ((info (lambda-var-arg-info var)))
          (when info
            (ecase (arg-info-kind info)
              (:keyword
               (key-vars var))
              ((:rest :optional))
              ((:more-context :more-count)
               (compiler-warn "can't local-call functions with &MORE args")
               (setf (basic-combination-kind call) :error)
               (return-from convert-more-call))))))

      (when (optional-dispatch-keyp fun)
        (when (oddp (length more))
          (compiler-warn "function called with odd number of ~
                          arguments in keyword portion")
          (transform-call-with-ir1-environment
           call
           `(lambda (&rest args)
              (declare (ignore args))
              (%odd-key-args-error))
           '%odd-key-args-error)
          (return-from convert-more-call))

        (do ((key more (cddr key))
             (temp more-temps (cddr temp)))
            ((null key))
          (let ((lvar (first key)))
            (unless (types-equal-or-intersect (lvar-type lvar)
                                              (specifier-type 'symbol))
              (compiler-warn "Argument of type ~s cannot be used as a keyword."
                             (type-specifier (lvar-type lvar))))
            (unless (constant-lvar-p lvar)
              (when flame
                (compiler-notify "non-constant keyword in keyword call"))
              (setf (basic-combination-kind call) :error)
              (return-from convert-more-call))

            (let ((name (lvar-value lvar))
                  (dummy (first temp))
                  (val (second temp)))
              (when (and (eq name :allow-other-keys) (not allow-found))
                (let ((val (second key)))
                  (cond ((constant-lvar-p val)
                         (setq allow-found t
                               allowp (lvar-value val)))
                        (t (when flame
                             (compiler-notify "non-constant :ALLOW-OTHER-KEYS value"))
                           (setf (basic-combination-kind call) :error)
                           (return-from convert-more-call)))))
              (dolist (var (key-vars)
                           (progn
                             (ignores dummy val)
                             (unless (eq name :allow-other-keys)
                               (setq loser (list name)))))
                (let ((info (lambda-var-arg-info var)))
                  (when (eq (arg-info-key info) name)
                    (ignores dummy)
                    (if (member var (supplied) :key #'car)
                        (ignores val)
                        (supplied (cons var val)))
                    (return)))))))

        (when (and loser (not (optional-dispatch-allowp fun)) (not allowp))
          (compiler-warn "function called with unknown argument keyword ~S"
                         (car loser))
          (transform-call-with-ir1-environment
           call
           `(lambda (&rest args)
              (declare (ignore args))
              (%unknown-key-arg-error ',(car loser) nil))
           '%unknown-key-arg-error)
          (return-from convert-more-call)))

      (collect ((call-args))
        (do ((var arglist (cdr var))
             (temp temps (cdr temp)))
            ((null var))
          (let ((info (lambda-var-arg-info (car var))))
            (if info
                (ecase (arg-info-kind info)
                  (:optional
                   (call-args (car temp))
                   (when (arg-info-supplied-p info)
                     (call-args (if (arg-info-supplied-used-p info)
                                    t
                                    1))))
                  (:rest
                   (call-args `(list ,@more-temps))
                   ;; &REST arguments may be accompanied by extra
                   ;; context and count arguments. We know this by
                   ;; the ARG-INFO-DEFAULT. Supply 0 and 0 or
                   ;; don't convert at all depending.
                   (let ((more (arg-info-default info)))
                     (when more
                       (unless (eq t more)
                         (destructuring-bind (context count &optional used) more
                           (declare (ignore context count))
                           (when used
                             ;; We've already converted to use the more context
                             ;; instead of the rest list.
                             (return-from convert-more-call))))
                       (call-args 0)
                       (call-args 0)
                       (setf (arg-info-default info) t)))
                   (return))
                  (:keyword
                   (return)))
                (call-args (car temp)))))

        (dolist (var (key-vars))
          (let ((info (lambda-var-arg-info var))
                (temp (cdr (assoc var (supplied)))))
            (if temp
                (call-args temp)
                (call-args (arg-info-default info)))
            (when (arg-info-supplied-p info)
              (call-args (cond ((arg-info-supplied-used-p info)
                                (not (null temp)))
                               (temp
                                1)
                               (t
                                0))))))

        (convert-hairy-fun-entry ref call (optional-dispatch-main-entry fun)
                                 (append temps more-temps)
                                 (ignores) (call-args)))))

  (values))

(defun convert-more-call-p (call fun)
  (let* ((max (optional-dispatch-max-args fun))
         (arglist (optional-dispatch-arglist fun))
         (args (combination-args call))
         (more (nthcdr max args))
         (loser nil)
         (allowp nil)
         (allow-found nil))
    (dolist (var arglist)
      (let ((info (lambda-var-arg-info var)))
        (when info
          (case (arg-info-kind info)
            ((:more-context :more-count)
             (return-from convert-more-call-p nil))))))

    (when (optional-dispatch-keyp fun)
      (when (oddp (length more))
        (return-from convert-more-call-p nil))

      (do ((key more (cddr key)))
          ((null key))
        (let ((lvar (first key)))
          (unless (constant-lvar-p lvar)
            (return-from convert-more-call-p nil))

          (let ((name (lvar-value lvar)))
            (when (and (eq name :allow-other-keys) (not allow-found))
              (let ((val (second key)))
                (cond ((constant-lvar-p val)
                       (setq allow-found t
                             allowp (lvar-value val)))
                      (t
                       (return-from convert-more-call-p nil)))))
            (dolist (var arglist
                         (unless (eq name :allow-other-keys)
                           (setq loser (list name))))
              (let ((info (lambda-var-arg-info var)))
                (when info
                  (case (arg-info-kind info)
                    (:keyword
                     (when (eq (arg-info-key info) name)
                       (return))))))))))

      (when (and loser (not (optional-dispatch-allowp fun)) (not allowp))
        (return-from convert-more-call-p nil)))
    t))

;;;; LET conversion
;;;;
;;;; Converting to a LET has differing significance to various parts
;;;; of the compiler:
;;;; -- The body of a LET is spliced in immediately after the
;;;;    corresponding combination node, making the control transfer
;;;;    explicit and allowing LETs to be mashed together into a single
;;;;    block. The value of the LET is delivered directly to the
;;;;    original lvar for the call, eliminating the need to
;;;;    propagate information from the dummy result lvar.
;;;; -- As far as IR1 optimization is concerned, it is interesting in
;;;;    that there is only one expression that the variable can be bound
;;;;    to, and this is easily substituted for.
;;;; -- LETs are interesting to environment analysis and to the back
;;;;    end because in most ways a LET can be considered to be "the
;;;;    same function" as its home function.
;;;; -- LET conversion has dynamic scope implications, since control
;;;;    transfers within the same environment are local. In a local
;;;;    control transfer, cleanup code must be emitted to remove
;;;;    dynamic bindings that are no longer in effect.

;;; Set up the control transfer to the called CLAMBDA. We split the
;;; call block immediately after the call, and link the head of
;;; CLAMBDA to the call block. The successor block after splitting
;;; (where we return to) is returned.
;;;
;;; If the lambda is is a different component than the call, then we
;;; call JOIN-COMPONENTS. This only happens in block compilation
;;; before FIND-INITIAL-DFO.
(defun insert-let-body (clambda call)
  (declare (type clambda clambda) (type basic-combination call))
  (let* ((call-block (node-block call))
         (bind-block (node-block (lambda-bind clambda)))
         (component (block-component call-block)))
    (let ((clambda-component (block-component bind-block)))
      (unless (eq clambda-component component)
        (aver (eq (component-kind component) :initial))
        (join-components component clambda-component)))
    (let ((*current-component* component))
      (node-ends-block call))
    (destructuring-bind (next-block)
        (block-succ call-block)
      (unlink-blocks call-block next-block)
      (link-blocks call-block bind-block)
      (unless (eq (car (ctran-source-path (node-prev call))) 'original-source-path)
        (setf (ctran-source-path (block-start bind-block))
              (ctran-source-path (node-prev call))))
      next-block)))

;;; Handle the environment semantics of LET conversion. We add CLAMBDA
;;; and its LETs to LETs for the CALL's home function. We merge the
;;; calls for CLAMBDA with the calls for the home function, removing
;;; CLAMBDA in the process. We also merge the ENTRIES.
;;;
;;; We also unlink the function head from the component head and set
;;; COMPONENT-REANALYZE to true to indicate that the DFO should be
;;; recomputed.
(defun merge-lets (clambda call)

  (declare (type clambda clambda) (type basic-combination call))

  (let ((component (node-component call)))
    (unlink-blocks (component-head component) (lambda-block clambda))
    (setf (component-lambdas component)
          (delete clambda (component-lambdas component)))
    (setf (component-reanalyze component) t))
  (setf (lambda-call-lexenv clambda) (node-lexenv call))
  (let ((tails (lambda-tail-set clambda)))
    (setf (tail-set-funs tails)
          (delete clambda (tail-set-funs tails))))
  (let* ((home (node-home-lambda call))
         (home-env (lambda-environment home))
         (env (lambda-environment clambda)))

    (aver (not (eq home clambda)))

    ;; CLAMBDA belongs to HOME now.
    (push clambda (lambda-lets home))
    (setf (lambda-home clambda) home)
    (setf (lambda-environment clambda) home-env)

    (when env
      (unless home-env
        (setf home-env (get-lambda-environment home)))
      (setf (environment-nlx-info home-env)
            (nconc (environment-nlx-info env)
                   (environment-nlx-info home-env))))

    ;; All of CLAMBDA's LETs belong to HOME now.
    (let ((lets (lambda-lets clambda)))
      (dolist (let lets)
        (setf (lambda-home let) home)
        (setf (lambda-environment let) home-env))
      (setf (lambda-lets home) (nconc lets (lambda-lets home))))
    ;; CLAMBDA no longer has an independent existence as an entity
    ;; which has LETs.
    (setf (lambda-lets clambda) nil)

    ;; HOME no longer calls CLAMBDA, and owns all of CLAMBDA's old
    ;; DFO dependencies.
    (sset-union (lambda-calls-or-closes home)
                (lambda-calls-or-closes clambda))
    (sset-delete clambda (lambda-calls-or-closes home))
    ;; CLAMBDA no longer has an independent existence as an entity
    ;; which calls things or has DFO dependencies.
    (setf (lambda-calls-or-closes clambda) nil)
    ;; Make sure the exits that are no longer non-local are deleted
    (loop for entry in (lambda-entries home)
          do (loop for exit in (entry-exits entry)
                   when (eq (node-home-lambda entry) home)
                   do (reoptimize-node exit)))
    ;; All of CLAMBDA's ENTRIES belong to HOME now.
    (setf (lambda-entries home)
          (nconc (lambda-entries clambda)
                 (lambda-entries home)))
    ;; All of CLAMBDA's DYNAMIC-EXTENTS belong to HOME now.
    (setf (lambda-dynamic-extents home)
          (nconc (lambda-dynamic-extents clambda)
                 (lambda-dynamic-extents home)))
    ;; CLAMBDA no longer has an independent existence as an entity
    ;; with ENTRIES.
    (setf (lambda-entries clambda) nil))

  (values))

;;; Handle the value semantics of LET conversion. Delete FUN's return
;;; node, and change the control flow to transfer to NEXT-BLOCK
;;; instead. Move all the uses of the result lvar to CALL's lvar.
;;;
;;; We also intersect the derived type of the CALL with the derived
;;; type of all the dummy continuation's uses. This serves mainly to
;;; propagate TRULY-THE through LETs.
(defun move-return-uses (fun call next-block)
  (declare (type clambda fun) (type basic-combination call)
           (type cblock next-block))
  (let* ((return (lambda-return fun))
         (return-block (progn
                         (ensure-block-start (node-prev return))
                         (node-block return))))
    (unlink-blocks return-block
                   (component-tail (block-component return-block)))
    (link-blocks return-block next-block)
    (unlink-node return)
    (delete-return return)
    (let ((result (return-result return))
          (lvar (if (node-tail-p call)
                    (return-result (lambda-return (node-home-lambda call)))
                    (node-lvar call)))
          (call-type (node-derived-type call)))
      ;; FIXME: Replace the call with unsafe CAST. -- APD, 2003-01-26
      (do-uses (use result)
        ;; CRETURN is an unknown value destination, now the
        ;; destination might be consuming just one value.
        ;; Reoptimize to help the VALUES transform, for example.
        (reoptimize-node use)
        (derive-node-type use call-type))
      (substitute-lvar-uses lvar result
                            (and lvar (eq (lvar-uses lvar) call)))))

  (values))

;;; The group of mutually tail recursive lambdas which is currently
;;; being converted to assignments, if any. See
;;; MAYBE-CONVERT-GROUP-TO-ASSIGNMENT.
(defvar *assignment-group* nil)

;;; We are converting FUN to be a LET when the call is in a non-tail
;;; position. Any previously tail calls in FUN are no longer tail
;;; calls, and must be restored to normal calls which transfer to
;;; NEXT-BLOCK (FUN's return point.) We can't do this by DO-USES on
;;; the RETURN-RESULT, because the return might have been deleted (if
;;; all calls were TR.)
(defun unconvert-tail-calls (fun call next-block)
  (let (maybe-terminate)
    (do-sset-elements (called (lambda-calls-or-closes fun))
      (when (lambda-p called)
        (dolist (ref (leaf-refs called))
          (let ((this-call (node-dest ref)))
            (when (and this-call
                       (node-tail-p this-call)
                       (not (node-to-be-deleted-p this-call))
                       (eq (node-home-lambda this-call) fun))
              (setf (node-tail-p this-call) nil)
              (functional-kind-ecase called
                ((nil cleanup optional)
                 (let ((block (node-block this-call))
                       (lvar (node-lvar call)))
                   (unlink-blocks block (first (block-succ block)))
                   (link-blocks block next-block)
                   (cond ((eq (node-derived-type this-call) *empty-type*)
                          ;; Delay terminating the block, because there may be more calls
                          ;; to be processed here and this may prematurely delete NEXT-BLOCK
                          ;; before we attach more preceding blocks to it.
                          ;; Although probably if one call to a function
                          ;; is derived to be NIL all other calls would
                          ;; be NIL too, but that may not be available at the same time.
                          ;; (Or something is smart in the future to
                          ;; derive different results from different
                          ;; calls.)
                          (push this-call maybe-terminate))
                         (lvar
                          (add-lvar-use this-call lvar)
                          (setf (lvar-%derived-type lvar) nil)
                          (assert-node-type this-call (node-derived-type call) **zero-typecheck-policy**)))))
                (deleted)
                ;; The called function might be an assignment in the
                ;; case where we are currently converting that function,
                ;; or another member of the group of mutually tail
                ;; recursive lambdas being converted along with it, or
                ;; one which has already been spliced into FUN's own
                ;; environment. In each case the callee's body transfers
                ;; to the same return point as FUN's, which is where
                ;; MOVE-RETURN-STUFF is about to redirect that return
                ;; point to, so the jump itself needs no fixing up. In
                ;; steady-state, assignments never appear as a called
                ;; function.
                (assignment
                 (aver (or (eq called fun)
                           (memq called *assignment-group*)
                           (eq (lambda-home called) fun))))))))))
    maybe-terminate))

;;; Deal with returning from a LET or assignment that we are
;;; converting. FUN is the function we are calling, CALL is a call to
;;; FUN, and NEXT-BLOCK is the return point for a non-tail call, or
;;; NULL if call is a tail call.
;;;
;;; If the call is not a tail call, then we must do
;;; UNCONVERT-TAIL-CALLS, since a tail call is a call which returns
;;; its value out of the enclosing non-let function. When call is
;;; non-TR, we must convert it back to an ordinary local call, since
;;; the value must be delivered to the receiver of CALL's value.
;;;
;;; We do different things depending on whether the caller and callee
;;; have returns left:

;;; -- If the callee has no return we just do MOVE-LET-CALL-CONT.
;;;    Either the function doesn't return, or all returns are via
;;;    tail-recursive local calls.
;;; -- If CALL is a non-tail call, or if both have returns, then
;;;    we delete the callee's return, move its uses to the call's
;;;    result lvar, and transfer control to the appropriate
;;;    return point.
;;; -- If the callee has a return, but the caller doesn't, then we
;;;    move the return to the caller.
(defun move-return-stuff (fun call next-block)
  (declare (type clambda fun) (type basic-combination call)
           (type (or cblock null) next-block))
  (let* ((maybe-terminate-calls (when next-block
                                  (unconvert-tail-calls fun call next-block)))
         (return (lambda-return fun))
         (call-fun (node-home-lambda call))
         (call-return (lambda-return call-fun)))
    (when (and call-return
               (block-delete-p (node-block call-return)))
      (flush-dest (return-result call-return))
      (delete-return call-return)
      (unlink-node call-return)
      (setq call-return nil))
    (cond ((not return))
          ((or next-block call-return)
           (unless (block-delete-p (node-block return))
             (unless next-block
               (ensure-block-start (node-prev call-return))
               (setq next-block (node-block call-return)))
             (move-return-uses fun call next-block)))
          (t
           (aver (node-tail-p call))
           (setf (lambda-return call-fun) return)
           (setf (return-lambda return) call-fun)
           (setf (lambda-return fun) nil)
           (let ((call-type (node-derived-type call)))
             (do-uses (use (return-result return))
               (derive-node-type use call-type)))))
    ;; Delayed because otherwise next-block could become deleted
    (dolist (call maybe-terminate-calls)
      (maybe-terminate-block call nil)))
  (delete-lvar-use call)      ; LET call does not have value semantics
  (values))

;;; Actually do LET conversion. We call subfunctions to do most of the
;;; work. We do REOPTIMIZE-LVAR on the args and CALL's lvar so that
;;; LET-specific IR1 optimizations get a chance. We blow away any
;;; entry for the function in (FREE-FUNS *IR1-NAMSPACE*) so that nobody
;;; will create new references to it.
(defun let-convert (fun call)
  (declare (type clambda fun) (type basic-combination call))
  (let* ((next-block (insert-let-body fun call))
         (next-block (if (node-tail-p call)
                         nil
                         next-block)))
    (move-return-stuff fun call next-block)
    (merge-lets fun call)
    (setf (node-tail-p call) nil)))

;;; Reoptimize all of CALL's args and its result.
(defun reoptimize-call (call)
  (declare (type basic-combination call))
  (dolist (arg (basic-combination-args call))
    (when arg
      (reoptimize-lvar arg)))
  (reoptimize-lvar (node-lvar call))
  (values))

;;; Are there any declarations in force to say FUN shouldn't be LET
;;; converted?
(defun declarations-suppress-let-conversion-p (fun)
  (declare (type clambda fun))
  ;; From the user's point of view, LET-converting something that has
  ;; a name is inlining it. (The user can't see what we're doing with
  ;; anonymous things, and suppressing inlining for such things can
  ;; easily give Python acute indigestion, so we don't.)
  (and (leaf-has-source-name-p fun)
       ;; If FUN is/was an entry point for an OPTIONAL-DISPATCH, then
       ;; INLINEP information is only recorded on the optional dispatch.
       (case (functional-inlinep (or (lambda-optional-dispatch fun) fun))
         ;; If the user specifically requests inlining, that takes
         ;; precedence over our general guess.
         (inline nil)
         ;; ANSI requires that explicit NOTINLINE be respected.
         (notinline t)
         (t (policy fun (or (= let-conversion 0) (= debug 3)))))))

;;; We also don't convert calls to named functions which appear in the
;;; initial component, delaying this until optimization. This
;;; minimizes the likelihood that we will LET-convert a function which
;;; may have references added due to later local inline expansion.
(defun ok-initial-convert-p (fun)
  (not (and (leaf-has-source-name-p fun)
            (or (declarations-suppress-let-conversion-p fun)
                (eq (component-kind (lambda-component fun))
                    :initial)))))

;;; ir1opt usually takes care of forwarding let-bound values directly
;;; to their destination when possible.  However, locall analysis
;;; greatly benefits from that transformation, and is executed in a
;;; distinct phase from ir1opt.  After let-conversion, variables
;;; bound to functional values are immediately substituted away.
;;;
;;; When called from locall, component is non-nil, and the functionals
;;; are marked for reanalysis when appropriate.
(defun substitute-let-funargs (call fun component)
  (declare (type combination call) (type clambda fun)
           (type (or null component) component))
  (loop for arg in (combination-args call)
        and var in (lambda-vars fun)
        ;; only do that in the absence of assignment
        when (and arg (null (lambda-var-sets var)))
        do
     (binding* ((use  (lvar-uses arg))
                (()   (ref-p use) :exit-if-null)
                (leaf (ref-leaf use))
                (done-something nil))
       ;; unlike propagate-let-args, we're only concerned with
       ;; functionals.
       (cond ((not (functional-p leaf)))
             ;; if the types match, we can mutate refs to point to
             ;;  the functional instead of var
             ((csubtypep (single-value-type (node-derived-type use))
                         (leaf-type var))
              (let ((use-component (node-component use)))
                (propagate-lvar-annotations-to-refs arg var)
                (propagate-ref-dx use arg var)
                (update-lvar-dependencies leaf arg)
                (substitute-leaf-if
                 (lambda (ref)
                   (when (eq (node-component ref) use-component)
                     (setf done-something t)))
                 leaf var)))
             ;; otherwise, we can still play LVAR-level tricks for single
             ;;  destination variables.
             ((and (singleton-p (leaf-refs var))
                   ;; Don't substitute single-ref variables on high-debug /
                   ;; low speed, to improve the debugging experience.
                   (not (preserve-single-use-debug-var-p call var)))
              (setf done-something t)
              (substitute-single-use-lvar arg var)))
       ;; if we've done something, the functional may now be used in
       ;; more analysis-friendly manners.  Enqueue it if we're in
       ;; locall.
       (when (and done-something
                  component
                  (not (functional-reanalyze leaf))
                  (member leaf (component-lambdas component)))
         (setf (functional-reanalyze leaf) t)
         (push leaf (component-reanalyze-functionals component)))))
  (values))

;;; This function is called when there is some reason to believe that
;;; CLAMBDA might be converted into a LET. This is done after local
;;; call analysis, and also when a reference is deleted. We return
;;; true if we converted.
;;;
;;; COMPONENT is non-nil during local call analysis.  It is used to
;;; re-enqueue functionals for reanalysis when they have been forwarded
;;; directly to destination nodes.
(defun maybe-let-convert (clambda &optional component)
  (declare (type clambda clambda)
           (type (or null component) component))
  (unless (declarations-suppress-let-conversion-p clambda)
    ;; We only convert to a LET when the function is a normal local
    ;; function, has no XEP, and is referenced in exactly one local
    ;; call. Conversion is also inhibited if the only reference is in
    ;; a block about to be deleted.
    ;;
    ;; These rules limiting LET conversion may seem unnecessarily
    ;; restrictive, since there are some cases where we could do the
    ;; return with a jump that don't satisfy these requirements. The
    ;; reason for doing things this way is that it makes the concept
    ;; of a LET much more useful at the level of IR1 semantics. The
    ;; :ASSIGNMENT function kind provides another way to optimize
    ;; calls to single-return/multiple call functions.
    ;;
    ;; We don't attempt to convert calls to functions that have an
    ;; XEP, since we might be embarrassed later when we want to
    ;; convert a newly discovered local call. Also, see
    ;; OK-INITIAL-CONVERT-P.
    (let ((refs (leaf-refs clambda)))
      (when (and refs
                 (null (rest refs))
                 (functional-kind-eq clambda nil)
                 (not (functional-entry-fun clambda)))
        (binding* ((ref (first refs))
                   (ref-lvar (node-lvar ref) :exit-if-null)
                   (dest (lvar-dest ref-lvar)))
          (when (and (basic-combination-p dest)
                     (eq (basic-combination-fun dest) ref-lvar)
                     (eq (basic-combination-kind dest) :local)
                     (not (node-to-be-deleted-p dest))
                     (not (block-delete-p (lambda-block clambda)))
                     (cond ((ok-initial-convert-p clambda) t)
                           (t
                            (reoptimize-lvar ref-lvar)
                            nil)))
            (when (eq clambda (node-home-lambda dest))
              ;; Only a self call remains
              (delete-lambda clambda)
              (return-from maybe-let-convert nil))
            (let-convert clambda dest)
            (reoptimize-call dest)
            (setf (functional-kind clambda)
                  (if (mv-combination-p dest)
                      (functional-kind-attributes mv-let)
                      (functional-kind-attributes let)))
            (when (combination-p dest)  ;  mv-combinations are too hairy
                                        ;  for me to handle - PK 2012-05-30
              (substitute-let-funargs dest clambda component))))
        t))))

;;; Convert assignments with only one call remaining to LETs. We
;;; assume that self-calling assignments have been deleted by now.
(defun let-convert-assignments (component)
  (declare (type component component))
  (dolist (home (component-lambdas component))
    (dolist (fun (lambda-lets home))
      (when (and (functional-kind-eq fun assignment)
                 (singleton-p (leaf-refs fun)))
        (let ((call (node-dest (first (leaf-refs fun)))))
          (aver (neq fun (lexenv-lambda (node-lexenv call))))
          (reoptimize-call call)
          (setf (functional-kind fun) (functional-kind-attributes let))
          (substitute-let-funargs call fun nil))))))

;;;; tail local calls and assignments

;;; Return T if there are no cleanups between BLOCK1 and BLOCK2, or if
;;; they definitely won't generate any cleanup code. Currently we
;;; recognize lexical entry points that are only used locally (if at
;;; all).
(defun only-harmless-cleanups (block1 block2)
  (declare (type cblock block1 block2))
  (or (eq block1 block2)
      (let ((cleanup2 (block-start-cleanup block2)))
        (do-nested-cleanups (cleanup block1 t)
          (when (eq cleanup cleanup2)
            (return t))
          (case (cleanup-kind cleanup)
            ((:block :tagbody)
             (when (entry-exits (cleanup-mess-up cleanup))
               (return nil)))
            (t (return nil)))))))

;;; Return the innermost cleanup enclosing NODE which is also CLEANUP
;;; or encloses it, if there is one.
(defun common-cleanup (cleanup node)
  (do-nested-cleanups (outer node)
    (do ((inner cleanup (node-enclosing-cleanup (cleanup-mess-up inner))))
        ((null inner))
      (when (eq inner outer)
        (return-from common-cleanup outer)))))

;;; If a potentially TR local call really is TR, then convert it to
;;; jump directly to the called function. We also call
;;; MAYBE-CONVERT-TO-ASSIGNMENT. The first value is true if we
;;; tail-convert. The second is the value of M-C-T-A.
(defun maybe-convert-tail-local-call (call)
  (declare (type combination call))
  (let ((return (lvar-dest (node-lvar call)))
        (fun (combination-lambda call)))
    (aver (return-p return))
    (when (and (not (node-tail-p call)) ; otherwise already converted
               ;; this is a tail call
               (immediately-used-p (return-result return) call)
               (only-harmless-cleanups (node-block call)
                                       (node-block return))
               ;; If the call is in an XEP, we might decide to make it
               ;; non-tail so that we can use known return inside the
               ;; component.
               (not (functional-kind-eq (node-home-lambda call) external))
               (not (block-delete-p (lambda-block fun))))
      (node-ends-block call)
      (let ((block (node-block call)))
        (setf (node-tail-p call) t)
        (unlink-blocks block (first (block-succ block)))
        (link-blocks block (lambda-block fun))
        (delete-lvar-use call)
        (values t (maybe-convert-to-assignment fun))))))

;;; Return T if FUN is eligible to be assignment converted. FUN must
;;; have no XEP and not be explicitly marked inline, as inlining
;;; allows more call-site specialization than assignment conversion
;;; does.
(defun assignment-candidate-p (fun)
  (declare (type clambda fun))
  (and (functional-kind-eq fun nil)
       (not (functional-entry-fun fun))
       (not (functional-inlinep fun))
       (not (block-delete-p (lambda-block fun)))))

;;; Return a list of lambdas which must be assignment converted
;;; together with FUN. This is the set of lambdas which all share the
;;; same common unique logical return point as FUN.
;;;
;;; Local tail calls return to wherever the caller returns, so lambdas
;;; which are mutually recursive through local tail calls all return
;;; to the same place and can be converted as a unit whenever the
;;; calls into the set from outside it agree on a return point.
;;;
;;; These lambdas must be converted as a unit, since splicing one of
;;; them into a caller's environment while leaving another with an
;;; environment of its own would leave the latter's tail call jumping
;;; into a body which no longer has a frame to call its own.
;;;
;;; The desired set is thus FUN's strongly connected component in the
;;; call graph whose vertices are eligible for assignment conversion
;;; and whose edges are local tail calls. We have easy access to the
;;; reverse edges of the call graph by scanning the REFs of each
;;; lambda, so we first collect the candidates which tail call into
;;; FUN transitively, and then keep only those of them which FUN in
;;; turn tail calls transitively. Both steps are computed via fixpoint
;;; iteration.
(defun assignment-group (fun)
  (declare (type clambda fun))
  (flet ((tail-caller (ref)
           ;; The home lambda of REF, if it is a local tail call which
           ;; could be assignment converted itself.
           (let ((dest (node-dest ref)))
             (when (and dest
                        (node-tail-p dest)
                        (not (node-to-be-deleted-p ref))
                        (not (node-to-be-deleted-p dest)))
               (let ((home (node-home-lambda ref)))
                 (and (assignment-candidate-p home) home))))))
    (let ((callers (list fun)))
      (loop
        (let ((did-something nil))
          (dolist (caller callers)
            (dolist (ref (leaf-refs caller))
              (let ((home (tail-caller ref)))
                (when (and home (not (memq home callers)))
                  (push home callers)
                  (setq did-something t)))))
          (unless did-something
            (return))))
      (if (null (rest callers))
          callers
          (let ((group (list fun)))
            (loop
              (let ((did-something nil))
                (dolist (caller callers)
                  (unless (memq caller group)
                    (dolist (ref (leaf-refs caller))
                      (when (memq (tail-caller ref) group)
                        (push caller group)
                        (setq did-something t)
                        (return)))))
                (unless did-something
                  (return))))
            group)))))

;;; The lambdas called by GROUP might have just had all of their callers
;;; merged into a single environment, which can make them convertible in
;;; turn, so arrange for them to be reconsidered. This has to run before
;;; the conversion, as MERGE-LETS hands the LAMBDA-CALLS-OR-CLOSES of
;;; each member over to its new home.
(defun reanalyze-assignment-callees (group)
  (declare (type list group))
  (dolist (fun group)
    (let ((component (lambda-component fun))
          (calls (lambda-calls-or-closes fun)))
      (when calls
        (do-sset-elements (called calls)
          (when (and (functional-p called)
                     (not (memq called group))
                     (not (functional-reanalyze called))
                     (assignment-candidate-p called))
            (setf (functional-reanalyze called) t)
            (push called (component-reanalyze-functionals component))))))))

;;; Splice the body of FUN, which has already been marked as an
;;; assignment, into the environment of its callers at each of CALLS,
;;; which all have to return to the same place. CLEANUP is the
;;; innermost cleanup common to the calls.
;;;
;;; The only time CALLS contains a mix of both tail and non-tail calls is
;;; when calls to FUN are derived to not return, in which case it doesn't
;;; matter whether a given call is tail, so there is no harm in the
;;; arbitrary choice here.
(defun convert-assignment-calls (fun calls cleanup)
  (declare (type clambda fun) (type list calls))
  (let ((first-call (first calls)))
    (let ((original-tail-p (node-tail-p first-call)))
      (let-convert fun first-call)
      ;; The other calls are not nested in FIRST-CALL's cleanup.
      (unless (eq (node-enclosing-cleanup first-call) cleanup)
        (setf (lambda-call-lexenv fun)
              (make-lexenv :default (node-lexenv first-call)
                           :lambda (node-home-lambda first-call)
                           :cleanup cleanup)))
      (unless original-tail-p
        (reoptimize-call first-call)))
    (dolist (call calls)
      ;; Splice in the other calls, without the rest of the let
      ;; converting return semantics machinery, since we've already let
      ;; converted the function.
      (unless (eq call first-call)
        (insert-let-body fun call))
      (delete-lvar-use call)
      ;; Make sure these calls are local converted as soon as possible,
      ;; to avoid having a window of time where there are :ASSIGNMENT
      ;; lambdas floating around which are still called by :FULL
      ;; combinations, as this confuses stuff like MAYBE-TERMINATE-BLOCK.
      (convert-call-if-possible (lvar-use (combination-fun call)) call)
      (unless (or (eq call first-call)
                  (node-tail-p call))
        (reoptimize-call first-call))
      (setf (node-tail-p call) nil))))

;;; Try to convert every function in GROUP to an assignment. We can convert
;;; when:
;;; -- The functions are normal, non-entry functions.
;;; -- All calls must return to the same place, so some may be tail
;;;    calls within the group. In fact, all internal calls within the
;;;    group must be tail calls.
;;; -- OK-INITIAL-CONVERT-P is true for every function.
;;;
;;; There may be any number of outside calls, and they need not be
;;; tail-recursive. The only constraint is that they return to the
;;; same place (i.e. have the same conceptual continuation), taking
;;; into account cleanup actions. Note that in particular, this is
;;; also satisfied when the calls are derived to not return at
;;; all. Since all tail local calls have already been converted to
;;; direct transfers, the only control semantics needed are to splice
;;; in the body at some non-tail call. If there is no non-tail call,
;;; then we need only merge the environments. Both cases are handled
;;; by LET-CONVERT.
(defun maybe-convert-group-to-assignment (group)
  (declare (type list group))
  (let ((fun-outside-calls nil) ; alist of (fun . outside-calls)
        (deferred nil)
        (return-ctran nil)
        (return-lvar nil)
        (return-env nil)
        (return-cleanup nil)
        (return-harmless nil))
    (flet ((return-point-agrees-p (call fun)
             (let ((ctran (if (node-tail-p call)
                              :tail
                              (or (node-next call)
                                  (block-start (first (block-succ (node-block call)))))))
                   (lvar (and (valued-node-p call)
                              (node-lvar call)))
                   (env (node-home-lambda call))
                   (cleanup (node-enclosing-cleanup call))
                   (harmless (only-harmless-cleanups (node-block call)
                                                     (lambda-block fun))))
               (aver env)
               (cond ((null return-env)
                      (setq return-ctran ctran
                            return-lvar lvar
                            return-env env
                            return-cleanup cleanup
                            return-harmless harmless)
                      t)
                     (t
                      ;; We can only convert multiple outside calls
                      ;; when they are all in the same environment, so
                      ;; we don't muck up tail sets. This is not a
                      ;; conceptual restriction though; it may be
                      ;; possible to lift this if things are reworked.
                      (and (or (eq (node-derived-type call) *empty-type*)
                               (and (eq return-ctran ctran)
                                    (eq return-lvar lvar)))
                           (eq return-env env)
                           (or (eq return-cleanup cleanup)
                               (when (and return-harmless harmless)
                                 (setq return-cleanup
                                       (common-cleanup return-cleanup call))
                                 t))))))))
      (dolist (fun group)
        (unless (ok-initial-convert-p fun)
          (return-from maybe-convert-group-to-assignment nil))
        (let ((outside-calls nil))
          (dolist (ref (leaf-refs fun))
            (let ((call (node-dest ref)))
              (when (or (not call)
                        (node-to-be-deleted-p ref)
                        (node-to-be-deleted-p call))
                (return-from maybe-convert-group-to-assignment nil))
              (cond ((memq (node-home-lambda ref) group)
                     (unless (node-tail-p call)
                       (return-from maybe-convert-group-to-assignment nil)))
                    ((return-point-agrees-p call fun)
                     (push call outside-calls))
                    (t
                     (return-from maybe-convert-group-to-assignment nil)))))
          ;; A member which is only ever called from inside GROUP has no
          ;; call site to be spliced in at yet, so leave it for last: once
          ;; the members which do have one are converted, the tail calls to
          ;; this one have become ordinary calls to it, and those are call
          ;; sites in the common environment. It cannot simply be dropped
          ;; from the group instead, as it would then keep a frame of its
          ;; own while tail calling members which no longer have one, and a
          ;; tail call to an assignment writes the callee's variables in
          ;; the environment the callee was merged into.
          (if outside-calls
              (push (cons fun outside-calls) fun-outside-calls)
              (push fun deferred)))))
    ;; If there are no outside calls into GROUP, then the group is
    ;; unreachable and eligible for code deletion, so bail.
    (unless fun-outside-calls
      (return-from maybe-convert-group-to-assignment nil))
    ;; Order the deferred members so that each is converted after at least
    ;; one of its callers, which is all it takes to leave it with a call
    ;; site: the calls out of an already converted member have been rehomed
    ;; to the common environment and now return to the group's return
    ;; point. Its remaining callers are members still to be converted, and
    ;; their calls to it are tail calls which UNCONVERT-TAIL-CALLS will
    ;; leave transferring into its body once their own turn comes. GROUP is
    ;; strongly connected, so walking the tail calls out of the members
    ;; which do have a call from outside reaches all of them, and the loop
    ;; below always finds an order.
    (when deferred
      (let ((ordered nil))
        (loop
          (let ((did-something nil))
            (dolist (fun deferred)
              (unless (memq fun ordered)
                (when (dolist (ref (leaf-refs fun))
                        (let ((home (node-home-lambda ref)))
                          (when (or (assoc home fun-outside-calls)
                                    (memq home ordered))
                            (return t))))
                  (push fun ordered)
                  (setq did-something t))))
            (unless did-something
              (return))))
        ;; We should always find an order if the group is reachable.
        (aver (= (length ordered) (length deferred)))
        (setq deferred (nreverse ordered))))
    (reanalyze-assignment-callees group)
    ;; Mark the members we are about to splice in before converting any
    ;; of them, so that UNCONVERT-TAIL-CALLS recognizes the tail calls
    ;; between them as ones which already transfer to the common return
    ;; point. The deferred members are deliberately left unmarked, since
    ;; it is precisely UNCONVERT-TAIL-CALLS rewriting the tail calls to
    ;; them which gives them a call site. Their calls have to have been
    ;; collected up front as well, since converting one member rehomes the
    ;; calls in its body, which are the inside calls of the others.
    (dolist (fun-outside-calls-1 fun-outside-calls)
      (let ((fun (car fun-outside-calls-1)))
        (setf (functional-kind fun) (functional-kind-attributes assignment))))
    (let ((*assignment-group* group))
      (dolist (fun-outside-calls-1 fun-outside-calls)
        (destructuring-bind (fun . outside-calls) fun-outside-calls-1
          (convert-assignment-calls fun outside-calls return-cleanup)))
      (dolist (fun deferred)
        ;; Only the calls which are already in the common environment need
        ;; splicing in. The others are tail calls out of members which are
        ;; still to be converted, and already transfer into FUN's body.
        (let ((calls nil))
          (dolist (ref (leaf-refs fun))
            (when (eq (node-home-lambda ref) return-env)
              (push (node-dest ref) calls)))
          ;; Guaranteed by the order the deferred members were put in.
          (aver calls)
          (setf (functional-kind fun) (functional-kind-attributes assignment))
          (convert-assignment-calls fun calls return-cleanup))))
    (dolist (fun group)
      (dolist (ref (leaf-refs fun))
        (setf (node-tail-p (node-dest ref)) nil)))
    t))

;;; This is called when we believe it might make sense to convert
;;; FUN to an assignment. All this function really does is
;;; determine when a function with more than one call can still be
;;; combined with the calling function's environment.
;;;
;;; When FUN can't be converted on its own, it may still be
;;; convertible as part of the set of lambdas it is mutually tail
;;; recursive with.
;;;
;;; I believe this analysis is maximal in the sense presented by Fluet
;;; and Weeks in "Contification using dominators" (ICFP 2001). We do
;;; so without the use of dominator trees by using the mutable nature
;;; of the IR and incremental fixpoint analysis to do equivalent
;;; bookkeeping. See the :assignment-convert test cases for
;;; transcriptions of their paper's examples.
(defun maybe-convert-to-assignment (fun)
  (declare (type clambda fun))
  (when (assignment-candidate-p fun)
    (or (maybe-convert-group-to-assignment (list fun))
        (let ((group (assignment-group fun)))
          (and (rest group)
               (maybe-convert-group-to-assignment group))))))
