;;;; the top level interfaces to the compiler

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

(defvar *block-compile-default* nil
  "The default value for the :BLOCK-COMPILE argument to COMPILE-FILE.")

;;; *BLOCK-COMPILE-ARGUMENT* holds the original value of the :BLOCK-COMPILE
;;; argument, which overrides any internal declarations.
(defvar *block-compile-argument*)
(declaim (type (member nil t :specified)
               *block-compile-default* *block-compile-argument*))

(defvar *entry-points-argument*)
(declaim (type list *entry-points-argument*))

(defvar *check-consistency* t)

;;; A list of all components currently being compiled. This is
;;; convenient for debugging the compiler as we can easily check IR
;;; consistency at any point.
(defvar *all-components*)

(defvar *compile-verbose* t
  "The default for the :VERBOSE argument to COMPILE-FILE.")
(defvar *compile-print* nil
  "The default for the :PRINT argument to COMPILE-FILE.")
(defvar *compile-progress* nil
  "When this is true, the compiler prints to *STANDARD-OUTPUT* progress
  information about the phases of compilation of each function. (This
  is useful mainly in large block-compilations.)")

(defvar *compile-file-pathname* nil
  "The defaulted pathname of the file currently being compiled, or NIL if not
  compiling.")
(defvar *compile-file-truename* nil
  "The TRUENAME of the file currently being compiled, or NIL if not
  compiling.")

(declaim (type (or pathname null)
               *compile-file-pathname*
               *compile-file-truename*))

;;; the SOURCE-INFO structure for the current compilation. This is
;;; null globally to indicate that we aren't currently in any
;;; identifiable compilation.
(defvar *source-info* nil)

;;; Mumble conditional on *COMPILE-PROGRESS*.
(defun maybe-mumble (&rest foo)
  (when *compile-progress*
    (apply #'compiler-mumble foo)))


(deftype object () '(or fasl-output #-sb-xc-host core-object null))

(defvar *compile-object* nil)
(declaim (type object *compile-object*))

(defvar *emit-cfasl* nil)

;;;; WITH-COMPILATION-UNIT and WITH-COMPILATION-VALUES

(defmacro with-compilation-unit (options &body body)
  "Affects compilations that take place within its dynamic extent. It is
intended to be e.g. wrapped around the compilation of all files in the
same system.

Following options are defined:

- :OVERRIDE `<boolean-form>`

    One of the effects of this form is to delay undefined warnings
    until the end of the form, instead of giving them at the end of
    each compilation. If OVERRIDE is NIL (the default), then the
    outermost WITH-COMPILATION-UNIT form grabs the undefined warnings.
    Specifying :OVERRIDE true causes that form to grab any enclosed
    warnings, even if it is enclosed by another WITH-COMPILATION-UNIT.

- :POLICY `<optimize-declaration-form>`

    Provides dynamic scoping for global compiler optimization
    qualities and restrictions, limiting effects of subsequent
    OPTIMIZE proclamations and calls to
    SB-EXT:RESTRICT-COMPILER-POLICY to the dynamic scope of BODY.

    If :OVERRIDE is false, the specified :POLICY is merged with
    current global policy. If :OVERRIDE is true, the current global
    policy, including any restrictions, is discarded in favor of the
    specified :POLICY.

    Supplying :POLICY NIL is equivalent to the option not being
    supplied at all, i.e. dynamic scoping of policy does not take
    place. If dynamic scoping without changing the current policy is
    desired, use `:POLICY '(OPTIMIZE)` with :OVERRIDE NIL.

    This option is an SBCL-specific experimental extension: Interface
    subject to change.

- :SOURCE-NAMESTRING `<namestring-form>`

    Attaches the value returned by `<namestring-form>` to the internal
    debug-source information as the namestring of the source file.
    Normally the namestring of the INPUT-FILE for COMPILE-FILE is
    used: this option can be used to provide source-file information
    for functions compiled using COMPILE, or to override the
    INPUT-FILE argument of COMPILE-FILE.

    Can be accessed using SB-INTROSPECT:DEFINITION-SOURCE-PATHNAME.

    If both an outer and an inner WITH-COMPILATION-UNIT provide a
    :SOURCE-NAMESTRING, the inner one takes precedence. Unaffected by
    :OVERRIDE.

    This is an SBCL-specific extension.

- :SOURCE-PLIST `<plist-form>`

    Attaches the value returned by `<plist-form>` to internal
    debug-source information of functions compiled in within the
    dynamic extent of BODY.

    Primarily for use by development environments, in order to e.g.
    associate function definitions with editor-buffers. Can be
    accessed using SB-INTROSPECT:DEFINITION-SOURCE-PLIST.

    If an outer WITH-COMPILATION-UNIT form also provide a
    SOURCE-PLIST, it is appended to the end of the provided
    SOURCE-PLIST. Unaffected by :OVERRIDE.

    This is an SBCL-specific extension.

Examples:

```
;; Prevent proclamations from the file leaking, and restrict
;; SAFETY to 3 -- otherwise uses the current global policy.
(with-compilation-unit (:policy '(optimize))
  (restrict-compiler-policy 'safety 3)
  (load \"foo.lisp\"))
```

```
;; Using default policy instead of the current global one,
;; except for DEBUG 3.
(with-compilation-unit (:policy '(optimize debug)
                        :override t)
  (load \"foo.lisp\"))
```

```
;; Same as if :POLICY had not been specified at all: SAFETY 3
;; proclamation leaks out from WITH-COMPILATION-UNIT.
(with-compilation-unit (:policy nil)
  (declaim (optimize safety))
  (load \"foo.lisp\"))
```"
  `(%with-compilation-unit (lambda () ,@body) ,@options))

(defvar *source-plist* nil)
(defvar *source-namestring* nil)

(defun %with-compilation-unit (fn &key override policy source-plist source-namestring)
  (declare (type function fn))
  (declare (dynamic-extent fn))
  (flet ((with-it ()
           (let ((succeeded-p nil)
                 (*source-plist* (append source-plist *source-plist*))
                 (*source-namestring*
                  (awhen (or source-namestring *source-namestring*)
                    (possibly-base-stringize it))))
             (if (and *compilation-unit* (not override))
                 ;; Inside another WITH-COMPILATION-UNIT, a WITH-COMPILATION-UNIT is
                 ;; ordinarily (unless OVERRIDE) basically a no-op.
                 (unwind-protect
                      (multiple-value-prog1 (funcall fn) (setf succeeded-p t))
                   (unless succeeded-p
                     (incf (cu-aborted-count *compilation-unit*))))
                 ;; (Were it not for UIOP+ASDF touching *undefined-warnings*, it should be an alist
                 ;; of hash-tables, the alist keys denoting the KINDs of warnings and the
                 ;; hash-table keys being the NAMEs that have been warned about of each KIND.
                 ;; Currently NOTE-NAME-DEFINED takes time proportional to the number of warnings
                 ;; issued, which may number in the hundredsd. Perhaps some trick with a SETF
                 ;; function will work to convert between pretend and actual representation)
                 (let ((*undefined-warnings* nil) ; UIOP both reads and writes this
                       *argument-mismatch-warnings* ; bound in SIMPLE-EVAL-LOCALLY also
                       (*compilation-unit* (make-compilation-unit)))
                   (handler-bind ((parse-unknown-type
                                    (lambda (c)
                                      (note-undefined-reference
                                       (parse-unknown-type-specifier c)
                                       :type))))
                     (unwind-protect
                          (multiple-value-prog1 (funcall fn) (setf succeeded-p t))
                       (unless succeeded-p
                         (incf (cu-aborted-count *compilation-unit*)))
                       (summarize-compilation-unit (not succeeded-p)))))))))
    (if policy
        (let ((*policy* (process-optimize-decl policy (unless override *policy*)))
              (*policy-min* (unless override *policy-min*))
              (*policy-max* (unless override *policy-max*)))
          (with-it))
        (with-it))))

;;; Is NAME something that no conforming program can rely on
;;; defining?
(defun name-reserved-by-ansi-p (name kind)
  (declare (ignorable name kind))
  #-sb-xc-host ; always return NIL in the cross-compiler
  (ecase kind
    (:function
     (eq (sb-xc:symbol-package (fun-name-block-name name))
         *cl-package*))
    (:type
     (let ((symbol (typecase name
                     (symbol name)
                     ((cons symbol) (car name))
                     (t (return-from name-reserved-by-ansi-p nil)))))
       (eq (sb-xc:symbol-package symbol) *cl-package*)))))

;;; This is to be called at the end of a compilation unit. It signals
;;; any residual warnings about unknown stuff, then prints the total
;;; error counts. ABORT-P should be true when the compilation unit was
;;; aborted by throwing out. ABORT-COUNT is the number of dynamically
;;; enclosed nested compilation units that were aborted.
(defun summarize-compilation-unit (abort-p)
  (let ((cu *compilation-unit*) summary)
    (unless abort-p
      (let ((undefs (sort *undefined-warnings* #'string<
                          :key (lambda (x)
                                 (let ((x (undefined-warning-name x)))
                                   (if (symbolp x)
                                       (symbol-name x)
                                       (prin1-to-string x))))))
            (*last-message-count* (list* 0 nil nil))
            (*last-error-context* nil))
        (handler-bind ((style-warning #'compiler-style-warning-handler)
                       (warning #'compiler-warning-handler))
          (report-key-arg-mismatches)
          (dolist (kind '(:variable :function :type))
            (let ((names (mapcar #'undefined-warning-name
                                 (remove kind undefs :test #'neq
                                                     :key #'undefined-warning-kind))))
              (when names (push (cons kind names) summary))))
          (dolist (undef undefs)
            (let ((name (undefined-warning-name undef))
                  (kind (undefined-warning-kind undef))
                  (warnings (undefined-warning-warnings undef))
                  (undefined-warning-count (undefined-warning-count undef)))
              (dolist (*compiler-error-context* warnings)
                (if (and (member kind '(:function :type))
                         (name-reserved-by-ansi-p name kind))
                    (ecase kind
                      (:function
                       (compiler-warn
                        "~@<The function ~S is undefined, and its name is ~
                            reserved by ANSI CL so that even if it were ~
                            defined later, the code doing so would not be ~
                            portable.~:@>" name))
                      (:type
                       (if (and (consp name) (eq 'quote (car name)))
                           (compiler-warn
                            "~@<Undefined type ~S. The name starts with ~S: ~
                             probably use of a quoted type name in a context ~
                             where the name is not evaluated.~:@>"
                            name 'quote)
                           (compiler-warn
                            "~@<Undefined type ~S. Note that name ~S is ~
                             reserved by ANSI CL, so code defining a type with ~
                             that name would not be portable.~:@>" name
                             name))))
                    (funcall
                     (if (eq kind :variable) #'compiler-warn #'compiler-style-warn)
                     (sb-format:tokens "undefined ~(~A~): ~/sb-ext:print-symbol-with-prefix/")
                     kind name)))
              (let ((warn-count (length warnings)))
                (when (and warnings (> undefined-warning-count warn-count))
                  (let ((more (- undefined-warning-count warn-count)))
                    (if (eq kind :variable)
                        (compiler-warn
                         "~W more use~:P of undefined ~(~A~) ~S"
                         more kind name)
                        (compiler-style-warn
                         "~W more use~:P of undefined ~(~A~) ~S"
                         more kind name))))))))))

    (unless (and (not abort-p)
                 (zerop (cu-aborted-count cu))
                 (zerop (cu-error-count cu))
                 (zerop (cu-warning-count cu))
                 (zerop (cu-style-warning-count cu))
                 (zerop (cu-note-count cu)))
      (fresh-line *error-output*)
      (pprint-logical-block (*error-output* nil :per-line-prefix "; ")
        (format *error-output* "~&compilation unit ~:[finished~;aborted~]"
                abort-p)
        (dolist (cell summary)
          (destructuring-bind (kind &rest names) cell
            (format *error-output*
                    "~&  Undefined ~(~A~)~p:~
                     ~%    ~{~<~% ~1:;~S~>~^ ~}"
                    kind (length names) names)))
        (format *error-output* "~[~:;~:*~&  caught ~W fatal ERROR condition~:P~]~
                                ~[~:;~:*~&  caught ~W ERROR condition~:P~]~
                                ~[~:;~:*~&  caught ~W WARNING condition~:P~]~
                                ~[~:;~:*~&  caught ~W STYLE-WARNING condition~:P~]~
                                ~[~:;~:*~&  printed ~W note~:P~]"
                (cu-aborted-count cu)
                (cu-error-count cu)
                (cu-warning-count cu)
                (cu-style-warning-count cu)
                (cu-note-count cu)))
      (terpri *error-output*)
      (force-output *error-output*))))

;;; Evaluate BODY, then return (VALUES BODY-VALUE WARNINGS-P
;;; FAILURE-P), where BODY-VALUE is the first value of the body, and
;;; WARNINGS-P and FAILURE-P are as in CL:COMPILE or CL:COMPILE-FILE.
(defmacro with-compilation-values ((&key just-values) &body body)
  (let ((gensym (gensym)))
    `(let ((*finite-sbs*
             (vector
              ,@(loop for sb across *backend-sbs*
                      unless (eq (sb-kind sb) :non-packed)
                        collect
                        (let ((size (sb-size sb)))
                          `(make-finite-sb
                            (make-array ,size :initial-element #())
                            (make-array ,size :initial-element #*)
                            (make-array ,size :initial-element nil)))))))
       (let ((*warnings-p* nil)
             (*failure-p* nil))
         (flet ((,gensym ()
                  (progn ,@body)))
           (if ,just-values
               (,gensym)
               (values (,gensym)
                       *warnings-p* *failure-p*)))))))

;;; THING is a kind of thing about which we'd like to issue a warning,
;;; but showing at most one warning for a given set of <THING,FMT,ARGS>.
;;; The compiler does a good job of making sure not to print repetitive
;;; warnings for code that it compiles, but this solves a different problem.
;;; Specifically, for a warning from PARSE-LAMBDA-LIST, there are three calls:
;;; - once in the expander for defmacro itself, as it calls MAKE-MACRO-LAMBDA
;;;   which calls PARSE-LAMBDA-LIST. This is the toplevel form processing.
;;; - again for :compile-toplevel, where the DS-BIND calls PARSE-LAMBDA-LIST.
;;;   If compiling in compile-toplevel, then *COMPILE-OBJECT* is a core object,
;;;   but if interpreting, then it is still a fasl.
;;; - once for compiling to fasl. *COMPILE-OBJECT* is a fasl.
;;; I'd have liked the data to be associated with the fasl, except that
;;; as indicated above, the second line hides some information.
(defun style-warn-once (thing fmt-or-condition &rest args)
  (declare (notinline style-warn)) ; See COMPILER-STYLE-WARN for rationale
  (let* ((source-info *source-info*)
         (file-info (and (source-info-p source-info)
                         (source-info-file-info source-info)))
         (file-compiling-p (file-info-p file-info)))
    (flet ((match-p (entry)
             (destructuring-bind (entry-thing entry-fmt &rest entry-args) entry
               ;; THING is compared by EQ, FMT mostly by STRING=.
               (and (eq entry-thing thing)
                    (cond ((typep entry-fmt 'condition)
                           (and (typep fmt-or-condition 'condition)
                                (string= (princ-to-string entry-fmt)
                                         (princ-to-string fmt-or-condition))))
                          ((typep fmt-or-condition 'condition)
                           nil)
                          ;; If at least one is a FMT-CONTROL-PROXY
                          ;; the two should be either EQ or a
                          ;; mismatch.
                          ((not (stringp entry-fmt))
                           (and (not (stringp fmt-or-condition))
                                (eq entry-fmt fmt-or-condition)))
                          ((string= entry-fmt fmt-or-condition)))
                    ;; We don't want to walk into default values,
                    ;; e.g. (&optional (b #<insane-struct))
                    ;; because #<insane-struct> might be circular.
                    (list-elts-eq entry-args args)))))
      (unless (and file-compiling-p
                   (find-if #'match-p
                            (file-info-style-warning-tracker file-info)))
        (when file-compiling-p
          (push (list* thing fmt-or-condition args)
                (file-info-style-warning-tracker file-info)))
        (apply 'style-warn fmt-or-condition args)))))

;;;; component compilation

(defparameter *max-optimize-iterations* 3 ; ARB
  "The upper limit on the number of times that we will consecutively do IR1
optimization that doesn't introduce any new code. A finite limit is
necessary, since type inference may take arbitrarily long to converge.")
(declaim (type (unsigned-byte 16) *max-optimize-iterations*)
         (always-bound *max-optimize-iterations*))

(defevent ir1-optimize-until-done "IR1-OPTIMIZE-UNTIL-DONE called")
(defevent ir1-optimize-maxed-out "hit *MAX-OPTIMIZE-ITERATIONS* limit")



;;; Repeatedly optimize COMPONENT until no further optimizations can
;;; be found or we hit our iteration limit. When we hit the limit, we
;;; clear the component and block REOPTIMIZE flags to discourage the
;;; next optimization attempt from pounding on the same code.
(defun ir1-optimize-until-done (component)
  (declare (type component component))
  (maybe-mumble "Opt")
  (event ir1-optimize-until-done)
  (let ((max-iterations *max-optimize-iterations*)
        (count 0)
        (cleared-reanalyze nil)
        (fastp nil)
        reoptimized
        (optimistic-count 0))
    (declare (fixnum count))
    (loop
      (when (component-reanalyze component)
        (setf count 0
              optimistic-count 0
              fastp nil
              cleared-reanalyze t
              (component-reanalyze component) nil))
      (setf (component-reoptimize component) nil)
      (ir1-optimize component fastp)
     (let ((walk-reoptimized (component-reoptimize component)))
       (unless walk-reoptimized
         (publish-optimistic-types component fastp))
       (cond ((not (component-reoptimize component))
              (return))
             ;; Go again
             ((and (<= optimistic-count max-iterations)
                   (not walk-reoptimized))
              (incf optimistic-count)
              (setf reoptimized t
                    count 0
                    fastp nil))
             (t
              (setf reoptimized t)
              ;; Don't count optimistic type publishing towards the
              ;; iteration budget, as it is cheaper than the rest of
              ;; ir1 optimization.
               (when walk-reoptimized
                 (incf count))
               (when (and (>= count max-iterations)
                          (not (component-reanalyze component))
                          (eq (component-reoptimize component) :maybe))
                 (maybe-mumble "*")
                 (event ir1-optimize-maxed-out)
                 (ir1-optimize-last-effort component)
                 (return)))))
      (when (setq fastp (>= count max-iterations))
        (ir1-optimize-last-effort component))
      (maybe-mumble (if fastp "-" ".")))
    (when cleared-reanalyze
      (setf (component-reanalyze component) t))
    (maybe-mumble " ")
    reoptimized))

(defparameter *constraint-propagate* t)

(defevent reoptimize-maxed-out
  "*REOPTIMIZE-AFTER-TYPE-CHECK-MAX* exceeded.")

;;; Iterate doing FIND-DFO until no new dead code is discovered.
(defun dfo-as-needed (component)
  (declare (type component component))
  (when (component-reanalyze component)
    (maybe-mumble "DFO")
    (loop
      (find-dfo component)
      (unless (component-reanalyze component)
        (maybe-mumble " ")
        (return))
      (maybe-mumble ".")))
  (values))

(defvar *ir1-transforms-after-constraints*)
(defvar *ir1-transforms-after-ir1-phases*)
(defparameter *reoptimize-limit* 10)

(defun ir1-optimize-phase-1 (component)
  (let ((loop-count 0)
        (constraint-propagate *constraint-propagate*)
        reoptimized
        *ir1-transforms-after-constraints*
        *ir1-transforms-after-ir1-phases*)
    (tagbody
     again
       (loop
        (setf reoptimized (ir1-optimize-until-done component))
        (setf (component-reoptimize-counter component)
              (mod (1+ (component-reoptimize-counter component)) most-positive-fixnum))
        (cond ((or (component-new-functionals component)
                   (component-reanalyze-functionals component))
               (maybe-mumble "Locall ")
               (locall-analyze-component component))
              ((and (>= loop-count 1)
                    (not (component-reanalyze component))
                    (not reoptimized))
               ;; Constraint propagation did something but that
               ;; information didn't lead to any new optimizations.
               ;; Don't run constraint-propagate again.
               (return)))
        (dfo-as-needed component)
        (let-convert-assignments component)
        (when constraint-propagate
          (maybe-mumble "Constraint ")
          (constraint-propagate component)
          (when (retry-delayed-ir1-transforms *ir1-transforms-after-constraints*)
            (reoptimize-component component :maybe)
            (setf loop-count 0) ;; otherwise nothing may get retried
            (maybe-mumble "Rtran ")))
        (setf *ir1-transforms-after-constraints* nil)
        (unless (or (component-reoptimize component)
                    (component-reanalyze component)
                    (component-new-functionals component)
                    (component-reanalyze-functionals component))
          (return))
        (when (> loop-count *reoptimize-limit*)
          (maybe-mumble "[Reoptimize Limit]")
          (event reoptimize-maxed-out)
          (return))
        (incf loop-count))
       (setf (component-phase-counter component)
             (mod (1+ (component-phase-counter component)) most-positive-fixnum))
       ;; Do it once more for the transforms that will produce code
       ;; that loses some information for further optimizations and
       ;; it's better to insert it at the last moment.
       ;; Such code shouldn't need constraint propagation, the slowest
       ;; part, so avoid it.
       (when (retry-delayed-ir1-transforms (shiftf *ir1-transforms-after-ir1-phases* nil))
         (reoptimize-component component :maybe)
         (setf loop-count 0
               constraint-propagate nil)
         (go again)))))

;;; Do all the IR1 phases for a non-top-level component.
(defun ir1-phases (component)
  (declare (type component component))
  (let ((*constraint-universe* (make-array 64 ; arbitrary, but don't make this 0
                                           :fill-pointer 0 :adjustable t))
        (*delayed-ir1-transforms* nil))
    (declare (special *constraint-universe* *delayed-ir1-transforms*))
    (index-rest-args component)
    (ir1-optimize-phase-1 component)
    (when *compiler-trace-output*
      (when (memq :checkgen *compile-trace-targets*)
        (describe-component component *compiler-trace-output*)))
    (loop while (progn
                  (maybe-mumble "Type ")
                  (generate-type-checks component))
          do
          (ir1-optimize-phase-1 component))
    ;; Join the blocks that were generated by GENERATE-TYPE-CHECKS
    ;; now that all the blocks have the same TYPE-CHECK attribute
    (join-blocks-if-possible component))

  (ir1-finalize component)
  (values))

#-immobile-code
(defun component-mem-space (component)
  (component-%mem-space component))

#+immobile-code
(progn
  (defun component-mem-space (component)
    (or (component-%mem-space component)
        #-sb-xc-host
        (setf (component-%mem-space component)
              (if (fasl-output-p *compile-object*)
                  (and (eq *compile-file-to-memory-space* :immobile)
                       (neq (component-kind component) :toplevel)
                       :immobile)
                  (if (core-object-ephemeral *compile-object*)
                      :dynamic
                      *compile-to-memory-space*)))))
  (defun code-immobile-p (thing)
    #+sb-xc-host (declare (ignore thing)) #+sb-xc-host t
    #-sb-xc-host
    (let ((component (etypecase thing
                       (vop  (node-component (vop-node thing)))
                       (node (node-component thing))
                       (component thing))))
      (eq (component-mem-space component) :immobile))))

(defun %compile-component (component)
  (maybe-mumble "GTN ")
  (gtn-analyze component)
  (maybe-mumble "LTN ")
  (ltn-analyze component)
  (dfo-as-needed component)

  (maybe-mumble "Control ")
  (control-analyze component)

  (report-code-deletion)

  (when (or (ir2-component-values-receivers (component-info component))
            (ir2-component-stack-allocates-p (component-info component)))
    (maybe-mumble "Stack ")
    (stack-analyze component)
    ;; Assign BLOCK-NUMBER for any cleanup blocks introduced by
    ;; stack analysis. There shouldn't be any unreachable code after
    ;; control, so this won't delete anything.
    (dfo-as-needed component))

  (maybe-mumble "IR2Tran ")
  (entry-analyze component)

  ;; Recompute dominators for GC store barriers. Must be done before
  ;; IR2-convert renumbers blocks according to forward emit order.
  (find-dominators component)

  (select-tagging component)

  (ir2-convert component)

  (when (policy *lexenv* (>= speed compilation-speed))
    (maybe-mumble "Copy ")
    (copy-propagate component))

  (ir2-optimize component)

  (select-representations component)

  (ir2-optimize component 'select-representations)

  (when *check-consistency*
    (maybe-mumble "Check2 ")
    (check-ir2-consistency component))

  (delete-unreferenced-tns component)

  (maybe-mumble "Life ")
  (lifetime-analyze component)

  (when *compile-progress*
    (compiler-mumble "")            ; Sync before doing more output.
    (pre-pack-tn-stats component *standard-output*))

  (when *check-consistency*
    (maybe-mumble "CheckL ")
    (check-life-consistency component))

  (maybe-mumble "Pack ")
  (sb-regalloc:pack component)

  (when *check-consistency*
    (maybe-mumble "CheckP ")
    (check-pack-consistency component))

  (ir2-optimize component 'regalloc)

  (when *compiler-trace-output*
    (when (memq :ir1 *compile-trace-targets*)
      (describe-component component *compiler-trace-output*))
    (when (memq :ir2 *compile-trace-targets*)
      (describe-ir2-component component *compiler-trace-output*)))

  (maybe-mumble "Code ")
  (let ((assembly
         (let ((*compiler-trace-output*
                (and (memq :vop *compile-trace-targets*)
                     *compiler-trace-output*)))
           (generate-code component))))

    #-sb-xc-host
    (when (and *compiler-trace-output* (memq :disassemble *compile-trace-targets*))
        (let ((ranges
                (maplist (lambda (list)
                           (cons (+ (car list)
                                    (ash sb-vm:simple-fun-insts-offset
                                         sb-vm:word-shift))
                                 (or (cadr list) (asm-text-length assembly))))
                         (asm-fun-table assembly))))
          (format *compiler-trace-output*
                  "~|~%Disassembly of code for ~S~2%" component)
          (sb-disassem:disassemble-assem-segment
           (asm-bytes assembly) ranges *compiler-trace-output*)))

    (let ((object *compile-object*))
      (funcall (etypecase object
                 (fasl-output (maybe-mumble "FASL") #'fasl-dump-component)
                 #-sb-xc-host         ; no compiling to core
                 (core-object (maybe-mumble "Core") #'make-core-component)
                 (null #'constantly-nil))
               component assembly object)))

  ;; We're done, so don't bother keeping anything around.
  (setf (component-info component) nil)

  (values))

;;; Delete components with no external entry points before we try to
;;; generate code. Unreachable closures can cause IR2 conversion to
;;; puke on itself, since it is the reference to the closure which
;;; normally causes the components to be combined.
(defun delete-if-no-entries (component)
  (dolist (fun (component-lambdas component) (delete-component component))
    (functional-kind-case fun
      (toplevel (return))
      (external
       (unless (every (lambda (ref)
                        (eq (node-component ref) component))
                      (leaf-refs fun))
         (return))))))

(defvar *compile-component-hook* nil)

(defun compile-component (component)
  (let* ((*component-being-compiled* component))

    (when *compile-progress*
      (compiler-mumble "~&")
      (pprint-logical-block (*standard-output* nil :per-line-prefix "; ")
        (compiler-mumble "Compiling ~A: " (component-name component))))

    ;; Record xref information before optimization. This way the
    ;; stored xref data reflects the real source as closely as
    ;; possible.
    (record-component-xrefs component)

    (ir1-phases component)

    ;; KLUDGE: We should instead set COMPONENT-REOPTIMIZE to T
    ;; whenever a REF gets deleted so that DFO-AS-NEEDED kicks in only
    ;; when needed, and we don't need this call to do a final
    ;; unreachable entry point scan.
    (find-dfo component)

    (dfo-as-needed component)
    (maybe-mumble "Dom ")
    (find-dominators component)
    (maybe-mumble "Loop ")
    (loop-analyze component)

    #|
    (when *compiler-trace-output*
      (labels ((print-blocks (block)
                 (format *compiler-trace-output* "    ~A~%" block)
                 (when (block-loop-next block)
                   (print-blocks (block-loop-next block))))
               (print-loop (loop)
                 (format *compiler-trace-output* "loop=~A~%" loop)
                 (print-blocks (loop-blocks loop))
                 (dolist (l (loop-inferiors loop))
                   (print-loop l))))
        (print-loop (component-outer-loop component))))
    |#

    (maybe-mumble "Env ")
    (environment-analyze component)
    (dfo-as-needed component)

    (delete-if-no-entries component)

    (if (eq (block-next (component-head component))
            (component-tail component))
        (report-code-deletion)
        (%compile-component component))
    (when *compile-component-hook*
      (funcall *compile-component-hook* component)))

  (when *check-consistency*
    ;; IR2 conversion renumbered the blocks in emit order.
    (find-dfo component)
    (maybe-mumble "Dom ")
    (find-dominators component)
    (maybe-mumble "Loop ")
    (loop-analyze component))

  (clear-constant-info)
  (values))

;;;; clearing global data structures
;;;;
;;;; FIXME: Is it possible to get rid of this stuff, getting rid of
;;;; global data structures entirely when possible and consing up the
;;;; others from scratch instead of clearing and reusing them?

;;; Clear the INFO in constants in the *IR1-NAMESPACE*, etc. In
;;; addition to allowing stuff to be reclaimed, this is required for
;;; correct assignment of constant offsets, since we need to assign a
;;; new offset for each component. We don't clear the FUNCTIONAL-INFO
;;; slots, since they are used to keep track of functions across
;;; component boundaries.
(defun clear-constant-info (&aux (ns *ir1-namespace*))
  (maphash (lambda (k v)
             (declare (ignore k))
             (setf (leaf-info v) nil))
           (eql-constants ns))
  (maphash (lambda (k v)
             (declare (ignore k))
             (when (constant-p v)
               (setf (leaf-info v) nil)))
           (free-vars ns))
  (values))

;;; Blow away the REFS for all global variables, and let COMPONENT
;;; be recycled.
(defun clear-ir1-info (component &aux (ns *ir1-namespace*))
  (declare (type component component))
  (labels ((blast (x)
             (maphash (lambda (k v)
                        (declare (ignore k))
                        (when (leaf-p v)
                          (setf (leaf-refs v)
                                (delete-if #'here-p (leaf-refs v)))
                          (when (basic-var-p v)
                            (setf (basic-var-sets v)
                                  (delete-if #'here-p (basic-var-sets v))))))
                      x))
           (here-p (x)
             (eq (node-component x) component)))
    (blast (free-vars ns))
    (blast (free-funs ns))
    ;; There can be more constants to blast when considering them by EQL rather
    ;; than similarity. But it's totally OK to visit a #<CONSTANT> twice.
    ;; Its refs will be scanned redundantly, which is harmless.
    (blast (eql-constants ns)))
  (values))

;;; Clear the global hash tables held in IR1-NAMESPACE.
(defun clear-ir1-namespace ()
  (when (boundp '*ir1-namespace*)
    (let ((ir1-namespace *ir1-namespace*))
      (clrhash (free-funs ir1-namespace))
      (clrhash (free-vars ir1-namespace))
      (clrhash (eql-constants ir1-namespace))
      (clrhash (similar-constants ir1-namespace)))))

;;;; trace output

;;; Print out some useful info about COMPONENT to STREAM.
(defun describe-component (component *standard-output*)
  (declare (type component component))
  (format t "~|~%;;;; component: ~S~2%" (component-name component))
  (print-all-blocks component)
  (values))

(defun describe-ir2-component (component *standard-output*)
  (let ((*print-readably* nil))
    (format t "~%~|~%;;;; IR2 component: ~S~2%" (component-name component))
    (format t "entries:~%")
    (dolist (entry (ir2-component-entries (component-info component)))
      (format t "~4TL~D: ~S~:[~; [closure]~]~%"
              (label-id (entry-info-offset entry))
              (entry-info-name entry)
              (entry-info-closure-tn entry)))
    (terpri)
    (pre-pack-tn-stats component *standard-output*)
    (terpri)
    (print-ir2-blocks component)
    (terpri)
    (values)))

;;; Leave this as NIL if you want modern, rational, correct, behavior,
;;; or switch it to T for legacy (CLHS-specified) bullshit a la
;;;  "During a call to compile-file, *compile-file-pathname* is bound to the pathname
;;;   denoted by the first argument to compile-file, merged against the defaults"
;;; The normal build sets it to T in make-target-2, despite that I think most people would
;;; prefer the nonstandard behavior. The standard behavior makes stored pathnames all wrong
;;; when files are physically moved. (Same problem as SBCL_HOME embedded into C pretty much)
(defglobal *merge-pathnames* nil)

;;; Given a pathname, return a SOURCE-INFO structure.
(defun make-file-source-info (file external-format &optional form-tracking-p)
  (make-source-info
   :file-info (make-file-info
               ;; becomes *COMPILE-FILE-PATHNAME*
               :pathname (if *merge-pathnames* (merge-pathnames file) file)
               :external-format external-format
               :subforms (if form-tracking-p (make-array 100 :fill-pointer 0 :adjustable t))
               :write-date (file-write-date file))))

;;; Return a SOURCE-INFO to describe the incremental compilation of FORM.
(defun make-lisp-source-info (form &key parent)
  (let ((file-info (make-file-info :%truename :lisp :positions '#(0))))
    (vector-push-extend form (file-info-forms file-info))
    (make-source-info
     :file-info file-info
     :parent parent)))

;;; Walk up the SOURCE-INFO list until we either reach a SOURCE-INFO
;;; with no parent (e.g., from a REPL evaluation) or until we reach a
;;; SOURCE-INFO whose FILE-INFO denotes a file.
(defun get-toplevelish-file-info (&optional (source-info *source-info*))
  (if source-info
      (do* ((sinfo source-info (source-info-parent sinfo))
            (finfo (source-info-file-info sinfo)
                   (source-info-file-info sinfo)))
           ((or (not (source-info-p (source-info-parent sinfo)))
                ;; :DEFER is as if satifsying PATHNAMEP
                (typep (file-info-%truename finfo) '(or (eql :defer) pathname)))
            finfo))))

;;; If STREAM is present, return it, otherwise open a stream to the
;;; current file. There must be a current file.
;;;
;;; FIXME: This is probably an unnecessarily roundabout way to do
;;; things now that we process a single file in COMPILE-FILE (unlike
;;; the old CMUCL code, which accepted multiple files). Also, the old
;;; comment said
;;;   When we open a new file, we also reset *PACKAGE* and policy.
;;;   This gives the effect of rebinding around each file.
;;; which doesn't seem to be true now. Check to make sure that if
;;; such rebinding is necessary, it's still done somewhere.
;;; FIXME: We will want to have a way to process multiple files again
;;; for the sake of block compilation.
(defun get-source-stream (info)
  (declare (type source-info info))
  (or (source-info-stream info)
      (let* ((file-info (source-info-file-info info))
             (pathname (file-info-pathname file-info))
             (external-format (file-info-external-format file-info)))
        (let ((stream
               (open pathname
                     :direction :input
                     :external-format external-format
                     ;; SBCL stream classes aren't available in the host
                     #-sb-xc-host :class
                     #-sb-xc-host 'form-tracking-stream)))
          ;; If you don't want merged pathnames embedded in your build artifacts,
          ;; then you surely don't want them in *COMPILE-FILE-PATHNAME* either.
          ;; [And can't we just bind this to PATHNAME is all cases? If anything,
          ;; it seems to me that asking the stream for its name is expressly backwards]
          (setf *compile-file-pathname* (if *merge-pathnames* (pathname stream) pathname)
                *compile-file-truename* (truename stream)
                (file-info-%truename file-info) *compile-file-truename*)
          (when (file-info-subforms file-info)
            (setf (form-tracking-stream-observer stream)
                  (make-form-tracking-stream-observer file-info)))
          (setf (source-info-stream info) stream)
          ;; This used to happen before opening the file, which
          ;; inhibited lazy computation of the truename, and was a
          ;; minor time-of-check-vs-time-of-use mistake. It doesn't
          ;; seem worthwhile to pass the verbose bit down from C-F,
          ;; however.
          (when *compile-verbose*
            (print-compile-start-note info))
          stream))))

;; Loop over forms read from INFO's stream, calling FUNCTION with each.
;; CONDITION-NAME is signaled if there is a reader error, and should be
;; a subtype of not-so-aptly-named INPUT-ERROR-IN-COMPILE-FILE.
(defun %do-forms-from-info (function info condition-name)
  (declare (function function))
  (declare (dynamic-extent function))
  (when (eq (file-info-%truename (source-info-file-info info)) :lisp)
    ;; special case for COMPILE-FORM-TO-FILE
    (return-from %do-forms-from-info
      (let* ((forms (file-info-forms (source-info-file-info info)))
             (form (shiftf (aref forms 0) nil)))
        (when form
          (funcall function form :current-index 0)))))
  (let* ((file-info (source-info-file-info info))
         (stream (get-source-stream info))
         (pos (file-position stream))
         (form
          ;; Return a form read from STREAM; or for EOF use the trick,
          ;; popularized by Kent Pitman, of returning STREAM itself.
          (handler-case
              (progn
                ;; Reset for a new toplevel form.
                (when (form-tracking-stream-p stream)
                  (setf (form-tracking-stream-form-start-char-pos stream) nil))
                (awhen (file-info-subforms file-info)
                  (setf (fill-pointer it) 0))
                (read-preserving-whitespace stream nil stream))
            (reader-error (condition)
              (compiler-error condition-name
                ;; We don't need to supply :POSITION here because
                ;; READER-ERRORs already know their position in the file.
                              :condition condition
                              :stream stream))
            ;; ANSI, in its wisdom, says that READ should signal END-OF-FILE
            ;; (and that this is not a READER-ERROR) when it encounters end of
            ;; file in the middle of something it's trying to read,
            ;; making it unfortunately indistinguishable from legal EOF.
            ;; Were it not for that, it would be more elegant to just
            ;; handle one more condition in the HANDLER-CASE.
            ((or end-of-file error) (condition)
              (compiler-error
               condition-name
               :condition condition
                ;; We need to supply :POSITION here because the END-OF-FILE
                ;; condition doesn't carry the position that the user
                ;; probably cares about, where the failed READ began.
               :position
               (or (and (form-tracking-stream-p stream)
                        (form-tracking-stream-form-start-byte-pos stream))
                   pos)
               :line/col
               (and (form-tracking-stream-p stream)
                    (line/col-from-charpos
                     stream
                     (form-tracking-stream-form-start-char-pos stream)))
               :stream stream)))))
    (unless (eq form stream) ; not EOF
      (funcall function form
               :current-index
               (let* ((forms (file-info-forms file-info))
                      (current-idx (fill-pointer forms)))
                 (vector-push-extend form forms)
                 (vector-push-extend pos (file-info-positions file-info))
                 current-idx))
      (%do-forms-from-info function info condition-name))))

;;; Loop over FORMS retrieved from INFO.  Used by COMPILE-FILE and
;;; LOAD when loading from a FILE-STREAM associated with a source
;;; file.  ON-ERROR is the name of a condition class that should
;;; be signaled if anything goes wrong during a READ.
(defmacro do-forms-from-info (((form &rest keys) info
                               &optional (on-error ''input-error-in-load))
                              &body body)
  (aver (symbolp form))
  `(%do-forms-from-info (lambda (,form &key ,@keys &allow-other-keys)
                          ,@body)
                        ,info ,on-error))

;;; Return the INDEX'th source form read from INFO and the position
;;; where it was read.
(defun find-source-root (index info)
  (declare (type index index) (type source-info info))
  (let ((file-info (source-info-file-info info)))
    (values (aref (file-info-forms file-info) index)
            (aref (file-info-positions file-info) index))))

;;;; processing of top level forms

;;; This is called by top level form processing when we are ready to
;;; actually compile something. If (BLOCK-COMPILE *COMPILATION*) is T,
;;; then we still convert the form, but delay compilation, pushing the result
;;; on (TOPLEVEL-LAMBDAS *COMPILATION*) instead.
;;;
;;; The policy at this time becomes the default policy for compiling
;;; the form. Any enclosed PROCLAIMs will affect only subsequent
;;; forms.
;;;
;;; Under *COMPILE-FOR-EFFECT-ONLY* (used by parallel / single-file make-host-2),
;;; this is a no-op: files preceding the one being compiled are scanned only for
;;; :COMPILE-TOPLEVEL effects (skipping both IR1 type derivation and codegen)
;;; so workers do not serialize on their FASLs. (See src/cold/compile-cold-sbcl)
(defun convert-and-maybe-compile (form path)
  (declare (list path))
  #+sb-xc-host
  (when sb-cold::*compile-for-effect-only*
    (return-from convert-and-maybe-compile))
  ;; Don't bother to compile simple objects that just sit there.
  (when (and form (or (symbolp form) (consp form)))
    (let* ((*lexenv* (make-lexenv
                      :policy *policy*
                      :handled-conditions *handled-conditions*
                      :disabled-package-locks *disabled-package-locks*))
           (tll (ir1-toplevel form path nil)))
      (if (eq (block-compile *compilation*) t)
          (let ((compilation *compilation*))
            (push tll (toplevel-lambdas compilation))
            (when (package-environment-changed compilation)
              (finish-block-compilation)
              (setf (block-compile compilation) t)
              (setf (package-environment-changed compilation) nil)))
          (compile-toplevel (list tll) nil))
      nil)))

;;; Macroexpand FORM in the current environment with an error handler.
;;; We only expand one level, so that we retain all the intervening
;;; forms in the source path. A compiler-macro takes precedence over
;;; an ordinary macro as specified in CLHS 3.2.3.1
;;; Note that this function is _only_ for processing of toplevel forms.
;;; Non-toplevel forms use IR1-CONVERT-FUNCTOID which considers compiler macros.
(defun preprocessor-macroexpand-1 (form)
  (when (listp form)
    (let ((expansion (expand-compiler-macro form)))
      (unless (eq expansion form)
        (return-from preprocessor-macroexpand-1
          (values expansion t)))))
  (handler-bind
      ((error (lambda (condition)
                (compiler-error "(during macroexpansion of ~A)~%~A"
                                (let ((*print-level* 2)
                                      (*print-length* 2))
                                  (format nil "~S" form))
                                condition))))
    (%macroexpand-1 form *lexenv*)))

;;; Process a PROGN-like portion of a top level form. FORMS is a list of
;;; the forms, and PATH is the source path of the FORM they came out of.
;;; COMPILE-TIME-TOO is as in ANSI "3.2.3.1 Processing of Top Level Forms".
(defun process-toplevel-progn (forms path compile-time-too)
  (declare (list forms) (list path))
  (dolist (form forms)
    (process-toplevel-form form path compile-time-too)))

;;; Process a top level use of LOCALLY, or anything else (e.g.
;;; MACROLET) at top level which has declarations and ordinary forms.
;;; We parse declarations and then recursively process the body.
(defun process-toplevel-locally (body path compile-time-too &key vars funs)
  (declare (list path))
  (multiple-value-bind (forms decls) (parse-body body nil t)
    (let* ((*lexenv* (process-decls decls vars funs))
           ;; FIXME: VALUES declaration
           ;;
           ;; Binding *POLICY* is pretty much of a hack, since it
           ;; causes LOCALLY to "capture" enclosed proclamations. It
           ;; is necessary because CONVERT-AND-MAYBE-COMPILE uses the
           ;; value of *POLICY* as the policy. The need for this hack
           ;; is due to the quirk that there is no way to represent in
           ;; a POLICY that an optimize quality came from the default.
           ;;
           ;; FIXME: Ideally, something should be done so that DECLAIM
           ;; inside LOCALLY works OK. Failing that, at least we could
           ;; issue a warning instead of silently screwing up.
           ;; Here's how to fix this: a POLICY object can in fact represent
           ;; absence of qualitities. Whenever we rebind *POLICY* (here and
           ;; elsewhere), it should be bound to a policy that expresses no
           ;; qualities. Proclamations should update SYMBOL-GLOBAL-VALUE of
           ;; *POLICY*, which can be seen irrespective of dynamic bindings,
           ;; and declarations should update the lexical policy.
           ;; The POLICY macro can be amended to merge the dynamic *POLICY*
           ;; (or whatever it came from, like a LEXENV) with the global
           ;; *POLICY*. COERCE-TO-POLICY can do the merge, employing a 1-line
           ;; cache so that repeated calls for any two fixed policy objects
           ;; return the identical value (since policies are immutable).
           (*policy* (lexenv-policy *lexenv*))
           ;; This is probably also a hack
           (*handled-conditions* (lexenv-handled-conditions *lexenv*))
           ;; ditto
           (*disabled-package-locks* (lexenv-disabled-package-locks *lexenv*)))
      (process-toplevel-progn forms path compile-time-too))))

;;; Parse an EVAL-WHEN situations list, returning three flags,
;;; (VALUES COMPILE-TOPLEVEL LOAD-TOPLEVEL EXECUTE), indicating
;;; the types of situations present in the list.
(defun parse-eval-when-situations (situations)
  (when (or (not (listp situations))
            (set-difference situations
                            '(:compile-toplevel
                              compile
                              :load-toplevel
                              load
                              :execute
                              eval)))
    (compiler-error "bad EVAL-WHEN situation list: ~S" situations))
  (let ((deprecated-names (intersection situations '(compile load eval))))
    (when deprecated-names
      (style-warn "using deprecated EVAL-WHEN situation names~{ ~S~}"
                  deprecated-names)))
  (values (intersection '(:compile-toplevel compile)
                        situations)
          (intersection '(:load-toplevel load) situations)
          (intersection '(:execute eval) situations)))

;;; Print some noise about FORM if *COMPILE-PRINT* is true.
(defun note-top-level-form (form)
  (when *compile-print*
    (multiple-value-bind (*print-length* *print-level*)
        (if (typep form '(cons (eql defmethod)))
            (values (loop for i from 1
                          for cdr on form
                          when (or (atom cdr)
                                   (listp (car cdr)))
                          return i)
                    5)
            (values 2 2))
      (let ((*print-pretty* nil))
        (with-compiler-io-syntax
          (compiler-mumble "~&; processing ~S" form))))))

;;; Handle the evaluation the a :COMPILE-TOPLEVEL body during
;;; compilation. Normally just evaluate in the appropriate
;;; environment, but also compile if outputting a CFASL.
(defun eval-compile-toplevel (body path)
  (let ((*compile-time-eval* t))
    (flet ((frob ()
             (eval-tlf `(progn ,@body) (source-path-tlf-number path) *lexenv*)
             (awhen (compile-toplevel-object *compilation*)
               (let ((*compile-object* it))
                 (convert-and-maybe-compile `(progn ,@body) path)))))
      (if (null *macro-policy*)
          (frob)
          ;; Macro policy is such a kludge. Most of the effect is conferred by
          ;; injecting declarations into any sexpr coming from MAKE-MACRO-LAMBDA.
          ;; But that's not enough - we need all code in EVAL-WHEN :COMPILE-TOPLEVEL
          ;; situations to run under the macro policy. This somewhat works by binding
          ;; *LEXENV*, but fails anywhere we use MAKE-NULL-LEXENV, which sees only
          ;; the policy in *POLICY* from the perspective of that lexenv.
          ;; So we have to change *POLICY* also, but without binding it, because
          ;; binding prevents toplevel DECLAIMs from taking effect.  As a workaround,
          ;; we assign *POLICY* but restore the original qualities whose values
          ;; were present in the macro policy.
          ;; e.g:
          ;;  - macro policy of (safety 3)
          ;;  - global policy of (safety 0) and (store-coverage-data 3)
          ;;  - some file wants to declaim (safety 1) (store-coverage-data 0)
          ;; So because the DECLAIM is an EVAL-WHEN :COMPILE-TOPLEVEL with a macro policy,
          ;; we would try to restore *POLICY* to (safety 0) (store-coverage-data 3)
          ;; immediately after eval'ing the DECLAIM, making it totally effectless.
          (let ((new-policy (process-optimize-decl
                             `(optimize ,@(policy-to-decl-spec *macro-policy*))
                             (lexenv-policy *lexenv*)))
                (old-policy *policy*))
            (unwind-protect
                 (let ((*lexenv* (make-lexenv :policy new-policy :default *lexenv*)))
                   (setf (saved-optimize-decls *compilation*) nil)
                   (setq *policy* new-policy)
                   (frob))
              ;; There are other ways to do this. e.g.: only save a declaim if it contained
              ;; a quality names intersecting with the ones in macro policy; then don't
              ;; restore everything to the start sate, merely undo changes from macro-policy,
              ;; but keeping the changes that were expressed by toplevel forms.
              ;; This is easiest and I really don't care to think about it.
              (let ((saved (saved-optimize-decls *compilation*))
                    (final-policy old-policy))
                (setf (saved-optimize-decls *compilation*) :none)
                (dolist (expr (nreverse saved)) ;; seldom anything here
                  (setq final-policy (process-optimize-decl expr final-policy)))
                (setq *policy* final-policy)
                (when (and saved (not (policy= old-policy final-policy)))
                  (record-fasl-note `(optimize . ,(policy-to-decl-spec final-policy)))))))))))

;;; Process a top level FORM with the specified source PATH.
;;;  * If this is a magic top level form, then do stuff.
;;;  * If this is a macro, then expand it.
;;;  * Otherwise, just compile it.
;;;
;;; COMPILE-TIME-TOO is as defined in ANSI
;;; "3.2.3.1 Processing of Top Level Forms".
(defun process-toplevel-form (form path compile-time-too)
  (declare (list path))

  (catch 'process-toplevel-form-error-abort
    (let* ((path (or (get-source-path form) (cons form path)))
           (*current-path* path)
           (*compiler-error-bailout*
            (lambda (&optional condition)
              (convert-and-maybe-compile
               (make-compiler-error-form condition form)
               path)
              (throw 'process-toplevel-form-error-abort nil)))
           (*top-level-form-p* t))
      (case (if (listp form) (car form))
        ((eval-when macrolet symbol-macrolet) ; things w/ 1 arg before body
         (unless (cdr form)
           (compiler-error "~S form is too short: ~S" (car form) form))
         (destructuring-bind (special-operator magic &rest body) form
           (ecase special-operator
             ((eval-when)
              ;; CT, LT, and E here are as in Figure 3-7 of ANSI
              ;; "3.2.3.1 Processing of Top Level Forms".
              (multiple-value-bind (ct lt e) (parse-eval-when-situations magic)
                (let ((new-compile-time-too (or ct (and compile-time-too e))))
                  (cond (lt
                         (process-toplevel-progn body path new-compile-time-too))
                        (new-compile-time-too
                         (eval-compile-toplevel body path))))))
             ((macrolet)
              (funcall-in-macrolet-lexenv
               magic
               (lambda (&optional funs)
                 (process-toplevel-locally body path compile-time-too :funs funs))
               :compile))
             ((symbol-macrolet)
              (funcall-in-symbol-macrolet-lexenv
               magic
               (lambda (&optional vars)
                 (process-toplevel-locally body path compile-time-too :vars vars))
               :compile)))))
        ((locally)
         (process-toplevel-locally (rest form) path compile-time-too))
        ((progn)
         (process-toplevel-progn (rest form) path compile-time-too))
        (t
         (let ((expanded (preprocessor-macroexpand-1 form)))
           (cond ((neq expanded form) ; macro -> take it from the top
                  (process-toplevel-form expanded path compile-time-too))
                 (t
                  (when compile-time-too
                    (eval-compile-toplevel (list form) path))
                  (let (*top-level-form-p*)
                    (convert-and-maybe-compile form path)))))))))

  (values))

;;;; load time value support
;;;;
;;;; (See EMIT-MAKE-LOAD-FORM.)

;;; Return T if we are currently producing a fasl file and hence
;;; constants need to be dumped carefully.
(declaim (inline producing-fasl-file))
(defun producing-fasl-file ()
  (fasl-output-p *compile-object*))

;;; Compile FORM and arrange for it to be called at load-time. Return
;;; the dumper handle and our best guess at the type of the object.
;;; TODO: We could use a bytecode compiler here to produce smaller
;;; code. Same goes for top level code.
(defun compile-load-time-value (form)
  (let* (*compiler-error-context*
         (lambda (compile-load-time-stuff form t)))
    (values (fasl-dump-load-time-value-lambda lambda *compile-object*)
            (let ((type (leaf-type lambda)))
              (if (fun-type-p type)
                  (single-value-type (fun-type-returns type))
                  *wild-type*)))))

;;; Compile the FORMS and arrange for them to be called (for effect,
;;; not value) at load time.
(defun compile-make-load-form-init-forms (forms)
  (let ((lambda (compile-load-time-stuff `(progn ,@forms) nil)))
    (fasl-dump-toplevel-lambda-call lambda *compile-object*)))

;;; Do the actual work of COMPILE-LOAD-TIME-VALUE or
;;; COMPILE-MAKE-LOAD-FORM-INIT-FORMS.
(defun compile-load-time-stuff (form for-value)
  ;; We want to force top level lambdas before any recursive IR1
  ;; namespacing happens. Therefore, we need to force here as well as
  ;; in EMIT-MAKE-LOAD-FORMS, since we could enter recursive IR1
  ;; namespacing through either function.
  (compile-toplevel-lambdas () t)
  (with-ir1-namespace
   (let* ((*lexenv* (make-null-lexenv))
          (lambda (ir1-toplevel form *current-path* for-value nil)))
     (compile-toplevel (list lambda) t)
     lambda)))

;;; This is called by COMPILE-TOPLEVEL when it was passed T for
;;; LOAD-TIME-VALUE-P (which happens in COMPILE-LOAD-TIME-STUFF). We
;;; don't try to combine this component with anything else and frob
;;; the name. If not in a :TOPLEVEL component, then don't bother
;;; compiling, because it was merged with a run-time component.
(defun compile-load-time-value-lambda (lambdas)
  (aver (null (cdr lambdas)))
  (let* ((lambda (car lambdas))
         (component (lambda-component lambda)))
    (when (eql (component-kind component) :toplevel)
      (setf (component-name component) (leaf-debug-name lambda))
      (compile-component component)
      (clear-ir1-info component))))


;;; The entry point for MAKE-LOAD-FORM support. When IR1 conversion
;;; finds a constant structure, it invokes this to arrange for proper
;;; dumping. If it turns out that the constant has already been
;;; dumped, then we don't need to do anything.
;;;
;;; If the constant hasn't been dumped, then we check to see whether
;;; we are in the process of creating it. We detect this by
;;; maintaining the special *CONSTANTS-BEING-CREATED* as a list of all
;;; the constants we are in the process of creating. Actually, each
;;; entry is a list of the constant and any init forms that need to be
;;; processed on behalf of that constant.
;;;
;;; It's not necessarily an error for this to happen. If we are
;;; processing the init form for some object that showed up *after*
;;; the original reference to this constant, then we just need to
;;; defer the processing of that init form. To detect this, we
;;; maintain *CONSTANTS-CREATED-SINCE-LAST-INIT* as a list of the
;;; constants created since the last time we started processing an
;;; init form. If the constant passed to emit-make-load-form shows up
;;; in this list, then there is a circular chain through creation
;;; forms, which is an error.
;;;
;;; If there is some intervening init form, then we blow out of
;;; processing it by throwing to the tag PENDING-INIT. The value we
;;; throw is the entry from *CONSTANTS-BEING-CREATED*. This is so the
;;; offending init form can be tacked onto the init forms for the
;;; circular object.
;;;
;;; If the constant doesn't show up in *CONSTANTS-BEING-CREATED*, then
;;; we have to create it. We call MAKE-LOAD-FORM and check if the
;;; result comes from MAKE-LOAD-FORM-SAVING-SLOTS, and if so we don't
;;; do anything. The dumper will eventually get its hands on the
;;; object and use the normal structure dumping noise on it.
;;;
;;; Otherwise, we bind *CONSTANTS-BEING-CREATED* and
;;; *CONSTANTS-CREATED-SINCE- LAST-INIT* and compile the creation form
;;; much the way LOAD-TIME-VALUE does. When this finishes, we tell the
;;; dumper to use that result instead whenever it sees this constant.
;;;
;;; Now we try to compile the init form. We bind
;;; *CONSTANTS-CREATED-SINCE-LAST-INIT* to NIL and compile the init
;;; form (and any init forms that were added because of circularity
;;; detection). If this works, great. If not, we add the init forms to
;;; the init forms for the object that caused the problems and let it
;;; deal with it.
(defvar *constants-being-created*)
(defvar *constants-created-since-last-init*)
(defun emit-make-load-form (constant &aux (constants-being-created
                                           (if (boundp '*constants-being-created*)
                                               *constants-being-created*))
                                          (constants-created-since-last-init
                                           (if (boundp '*constants-created-since-last-init*)
                                               *constants-created-since-last-init*))
                                          (fasl *compile-object*))
  (aver (fasl-output-p fasl))
  (unless (fasl-constant-already-dumped-p constant fasl)
    (let ((circular-ref (assoc constant constants-being-created :test #'eq)))
      (when circular-ref
        (when (find constant constants-created-since-last-init :test #'eq)
          (throw constant t))
        (throw 'pending-init circular-ref)))
    (multiple-value-bind (creation-form init-form)
        (handler-case (make-load-form constant (make-null-lexenv))
          (error (condition) (sb-c:compiler-error condition)))
      (cond
        ((and
          ;; MAKE-LOAD-FORM-SAVING-SLOTS on the cross-compiler needs
          ;; the type to be defined for the target.
          #+sb-xc-host
          (find-classoid (type-of constant) nil)
          (multiple-value-bind (ss-creation-form ss-init-form)
              (make-load-form-saving-slots constant)
            (cond
              ((and (typep constant 'structure-object)
                    (equal creation-form ss-creation-form)
                    (equal init-form ss-init-form))
               (fasl-validate-structure constant fasl)
               t)
              ((and (not (typep constant 'structure-object))
                    (equal creation-form ss-creation-form)
                    (subsetp (rest init-form) (rest ss-init-form) :test #'equal))
               (collect ((slot-names))
                 (dolist (init (rest init-form))
                   (when (eq (first init) 'setf)
                     (destructuring-bind (slot-value object 'slot-name)
                         (second init)
                       (declare (ignore slot-value object quote))
                       (slot-names slot-name))))
                 (fasl-note-instance-saves-slots constant (slot-names) fasl))
               t)))))
        (t
         (compile-toplevel-lambdas () t)
         (when (fasl-constant-already-dumped-p constant fasl)
           (return-from emit-make-load-form nil))
         ;; Allow dumping objects that can't be printed
         ;; Non-invocation of PRINT-OBJECT is tested by 'mlf.impure-cload.lisp'.
         (let* ((name #+sb-xc-host 'blobby ; the name means nothing
                      #-sb-xc-host
                      (format nil "the-~A-formerly-known-as-~X"
                              (type-of constant)
                              (get-lisp-obj-address constant)))
                (info (if init-form
                          (list constant name init-form)
                          (list constant))))
           (let ((*constants-being-created* (cons info constants-being-created))
                 (*constants-created-since-last-init*
                   (cons constant constants-created-since-last-init)))
             (when
                 (catch constant
                   (fasl-note-handle-for-constant
                    constant
                    (compile-load-time-value creation-form)
                    fasl)
                   nil)
               (compiler-error "circular references in creation form for ~S"
                               constant)))
           (when (cdr info)
             (let* ((*constants-created-since-last-init* nil)
                    (circular-ref
                      (catch 'pending-init
                        (loop for (nil form) on (cdr info) by #'cddr
                              collect form into forms
                              finally (compile-make-load-form-init-forms forms))
                        nil)))
               (when circular-ref
                 (setf (cdr circular-ref)
                       (append (cdr circular-ref) (cdr info)))))))
         nil)))))


;;;; COMPILE-FILE

;;; The maximum number of top-level lambdas we put in a single top-level
;;; component.
(defparameter top-level-lambda-max 20)

(defun object-call-toplevel-lambda (tll)
  (declare (type functional tll))
  (let ((object *compile-object*))
    (etypecase object
      (fasl-output (fasl-dump-toplevel-lambda-call tll object))
      #-sb-xc-host
      (core-object (core-call-toplevel-lambda      tll object))
      (null))))

;;; Add LAMBDAS to the pending lambdas. If this leaves more than
;;; TOP-LEVEL-LAMBDA-MAX lambdas in the list, or if FORCE-P is true,
;;; then smash the lambdas into a single component, compile it, and
;;; arrange for the resulting function to be called.
(defun sub-compile-toplevel-lambdas (lambdas force-p)
  (declare (list lambdas))
  (let ((compilation *compilation*))
    (setf (pending-toplevel-lambdas compilation)
          (append (pending-toplevel-lambdas compilation) lambdas))
    (let ((pending (pending-toplevel-lambdas compilation)))
      (when (and pending
                 (or (> (length pending) top-level-lambda-max)
                     force-p
                     (package-environment-changed compilation)))
        (multiple-value-bind (component tll)
            (merge-toplevel-lambdas pending)
          (setf (pending-toplevel-lambdas compilation) ())
          (compile-component component)
          (clear-ir1-info component)
          (object-call-toplevel-lambda tll))
        (setf (package-environment-changed compilation) nil))))
  (values))

;;; Compile top level code and call the top level lambdas. We pick off
;;; top level lambdas in non-top-level components here, calling
;;; SUB-c-t-l-l on each subsequence of normal top level lambdas.
(defun compile-toplevel-lambdas (lambdas force-p)
  (declare (list lambdas))
  (let ((len (length lambdas)))
    (flet ((loser (start)
             (or (position-if (lambda (x)
                                (not (eq (component-kind
                                          (node-component (lambda-bind x)))
                                         :toplevel)))
                              lambdas
                              ;; this used to read ":start start", but
                              ;; start can be greater than len, which
                              ;; is an error according to ANSI - CSR,
                              ;; 2002-04-25
                              :start (min start len))
                 len)))
      (do* ((start 0 (1+ loser))
            (loser (loser start) (loser start)))
           ((>= start len)
            (when force-p
              (sub-compile-toplevel-lambdas nil t)))
        (sub-compile-toplevel-lambdas (subseq lambdas start loser)
                                      (or force-p (/= loser len)))
        (unless (= loser len)
          (object-call-toplevel-lambda (elt lambdas loser))))))
  (values))

;;; Compile LAMBDAS (a list of CLAMBDAs for top level forms) into the
;;; object file. We loop doing local call analysis until it converges,
;;; since a single pass might miss something due to components being
;;; joined by let conversion.
(defun compile-toplevel (lambdas load-time-value-p)
  (declare (list lambdas))

  (maybe-mumble "Locall ")
  (locall-analyze-clambdas-until-done lambdas)

  (maybe-mumble "IDFO ")
  (multiple-value-bind (components top-components)
      (find-initial-dfo lambdas)
    (let ((*all-components* (append components top-components))
          (top-level-closure nil))
      (when *check-consistency*
        (maybe-mumble "[Check]~%")
        (check-ir1-consistency *all-components*))

      (dolist (component components)
        (compile-component component)
        (when (replace-toplevel-xeps component)
          (setq top-level-closure t)))

      (when *check-consistency*
        (maybe-mumble "[Check]~%")
        (check-ir1-consistency *all-components*))

      (if load-time-value-p
          (compile-load-time-value-lambda lambdas)
          (compile-toplevel-lambdas lambdas top-level-closure)))

    (dolist (component components)
      (clear-ir1-info component))
    (clear-ir1-namespace))
  (values))

;;; Actually compile any stuff that has been queued up for block
;;; compilation.
(defun finish-block-compilation ()
  (let ((compilation *compilation*))
    (when (block-compile compilation)
      (when (toplevel-lambdas compilation)
        (compile-toplevel (nreverse (toplevel-lambdas compilation)) nil)
        (setf (toplevel-lambdas compilation) nil))
      (setf (block-compile compilation) :specified)
      (setf (entry-points compilation) nil))))

(declaim (start-block handle-condition-p handle-condition-handler would-muffle-p))

(defun get-handled-conditions ()
  (if (boundp '*lexenv*)
      (let ((ctxt *compiler-error-context*))
        (etypecase ctxt
          (node
           (lexenv-handled-conditions (node-lexenv ctxt)))
          (lvar-annotation
           (lexenv-handled-conditions (lvar-annotation-lexenv ctxt)))
          (compiler-error-context
           (compiler-error-context-handled-conditions ctxt))
          ;; Is this right? I would think that if lexenv is null
          ;; we should look at *HANDLED-CONDITIONS*.
          ((or ctran list) (lexenv-handled-conditions *lexenv*))))
      *handled-conditions*))

(declaim (inline handle-p))
(defun handle-p (condition type)
  #+sb-xc-host (cl:typep condition type) ; TYPE is a sexpr
  #-sb-xc-host (%%typep condition type)) ; TYPE is a CTYPE

(defun handle-condition-p (condition)
  (dolist (muffle (get-handled-conditions) nil)
    (destructuring-bind (type . restart-name) muffle
      (when (and (handle-p condition type)
                 (find-restart restart-name condition))
        (return t)))))

(defun handle-condition-handler (condition)
  (let ((muffles (get-handled-conditions)))
    (aver muffles) ; FIXME: looks redundant with UNREACHABLE
    (dolist (muffle muffles (sb-impl::unreachable))
      (destructuring-bind (type . restart-name) muffle
        (when (handle-p condition type)
          (awhen (find-restart restart-name condition)
            (invoke-restart it)))))))

;;; WOULD-MUFFLE-P is called (incorrectly) only by
;;; NOTE-UNDEFINED-REFERENCE. It is not wrong per se, but as used, it
;;; is wrong, making it nearly impossible to muffle a subset of
;;; undefind warnings whose NAME and KIND slots match specific things
;;; tested by a user-defined predicate. Attempting to do that might
;;; muffle everything, depending on how your predicate responds to a
;;; vanilla WARNING. Consider e.g. (AND WARNING (NOT (SATISFIES
;;; HAIRYFN))) where HAIRYFN depends on the :FORMAT-CONTROL and
;;; :FORMAT-ARGUMENTS.
(defun would-muffle-p (condition)
  (let ((ctype (rassoc 'muffle-warning
                       (lexenv-handled-conditions *lexenv*))))
    (and ctype (handle-p condition (car ctype)))))

(declaim (end-block))

(defglobal *coverage-augmentation-hook* nil)

;;; Print some junk at the beginning and end of compilation.
(defun print-compile-start-note (source-info)
  (declare (type source-info source-info))
  (let ((file-info (source-info-file-info source-info)))
    #+sb-xc-host
    (compiler-mumble "~&; ~Aing file ~S:~%"
                     (if sb-cold::*compile-for-effect-only* "load" "x-compil")
                     (namestring (file-info-pathname file-info)))
    #-sb-xc-host
    (compiler-mumble "~&; compiling file ~S (written ~A):~%"
                     (namestring (file-info-pathname file-info))
                     (format-universal-time nil
                                            (file-info-write-date file-info)
                                            :style :government
                                            :print-weekday nil
                                            :print-timezone nil)))
  (values))

(defglobal *compile-elapsed-time* 0) ; nanoseconds
(defglobal *compile-file-elapsed-time* 0) ; nanoseconds

(declaim (start-block compile compile-file
                      compile-file-to-tempfile compile-form-to-file))

;;; Read all forms from INFO and compile them, with output to
;;; *COMPILE-OBJECT*. Return (VALUES ABORT-P WARNINGS-P FAILURE-P).
(defun sub-compile-file (info cfasl)
  (declare (type source-info info))
  (let ((*package* (sane-package))
        (*readtable* *readtable*)
        (*compile-file-pathname* nil) ; set by GET-SOURCE-STREAM
        (*compile-file-truename* nil) ; "
        (*policy* *policy*)
        (*macro-policy* *macro-policy*)
        (*source-info* info)

        (*compilation*
         (make-compilation
          ;; Whether to emit msan unpoisoning code depends on the runtime
          ;; value of the feature, not "#+msan", because we can use the target
          ;; compiler to compile code for itself which isn't sanitized,
          ;; *or* code for another image which is sanitized.
          ;; And we can also cross-compile assuming msan.
          (member :msan sb-xc:*features*)
          (make-hash-table :test 'equal)
          *block-compile-argument*
          *entry-points-argument*
          cfasl))

        (*handled-conditions* *handled-conditions*)
        (*disabled-package-locks* *disabled-package-locks*)
        (*lexenv* (make-null-lexenv))
        (*allow-instrumenting* nil)
        (*compiler-error-bailout*
         (lambda (&optional error)
           (declare (ignore error))
           (return-from sub-compile-file (values t t t))))
        (*current-path* nil)
        (sb-impl::*eval-source-info* nil)
        (sb-impl::*eval-tlf-index* nil)
        (sb-impl::*eval-source-context* nil))
    (handler-case
        (handler-bind (((satisfies handle-condition-p) 'handle-condition-handler))
          (with-compilation-values ()
            (with-compilation-unit ()
              (handler-bind ((compiler-error #'compiler-error-handler)
                             (style-warning #'compiler-style-warning-handler)
                             (warning #'compiler-warning-handler))
                (fasl-dump-partial-source-info info *compile-object*)

                (record-fasl-note `(optimize . ,(policy-to-decl-spec *policy*)))
                (let ((min (and *policy-min* (policy-to-decl-spec *policy-min*)))
                      (max (and *policy-max* (policy-to-decl-spec *policy-max*))))
                  (when (or min max)
                    (record-fasl-note `(restrict-compiler-policy ,min ,max))))
                (awhen (and *macro-policy* (policy-to-decl-spec *macro-policy*))
                  (record-fasl-note `(set-macro-policy . ,it)))

                (with-ir1-namespace
                  (with-source-paths
                    (do-forms-from-info ((form current-index) info
                                         'input-error-in-compile-file)
                      (clrhash *source-paths*)
                      (find-source-paths form current-index)
                      (note-top-level-form form)
                      (let ((*gensym-counter* 0))
                        (process-toplevel-form
                         form `(original-source-start 0 ,current-index) nil)))
                    (finish-block-compilation)
                    (compile-toplevel-lambdas () t)
                    (let ((object *compile-object*))
                      (etypecase object
                        (fasl-output (fasl-dump-source-info info object))
                        #-sb-xc-host
                        (core-object (fix-core-source-info info object))
                        (null)))))
                (let ((hash-table (coverage-records *compilation*)))
                  (unless (zerop (hash-table-count hash-table))
                    ;; Dump the code coverage records into the fasl.
                    (let ((records (make-array (hash-table-count hash-table)))
                          (i -1))
                      (dohash ((k v) hash-table)
                        (declare (ignore v))
                        (setf (aref records (incf i)) k))
                      (let ((extra (awhen *coverage-augmentation-hook*
                                     (funcall it (source-info-stream info) records))))
                      (dump-code-coverage-records records extra *compile-object*)))))
                nil))))
      ;; Some errors are sufficiently bewildering that we just fail
      ;; immediately, without trying to recover and compile more of
      ;; the input file.
      (fatal-compiler-error (condition)
       (signal condition)
       (fresh-line *error-output*)
       (pprint-logical-block (*error-output* nil :per-line-prefix "; ")
         (format *error-output*
                 "~@<~@:_compilation aborted because of fatal error: ~2I~_~A~@:_~:>"
                 (encapsulated-condition condition)))
       (finish-output *error-output*)
       (values t t t)))))

;;; Close the stream in INFO if it is open.
(defun close-source-info (info)
  (declare (type source-info info))
  (let ((stream (source-info-stream info)))
    (when stream (close stream)))
  (setf (source-info-stream info) nil)
  (values))

;;; Return a pathname for the named file. The file must exist.
(defun verify-source-file (pathname-designator)
  (let* ((pathname (pathname pathname-designator))
         (default-host (make-pathname :host (pathname-host pathname))))
    (labels ((fast-probe-file (x)
               #+sb-xc-host (probe-file x)
               #-sb-xc-host (sb-impl::query-file-system x :existence nil))
             (try-with-type (type)
               (let ((new (merge-pathnames
                           pathname (make-pathname :type type :defaults default-host))))
                 ;; This is more efficient than always calling (TRUENAME NEW)
                 ;; because the truename isn't actually needed yet, if at all -
                 ;; the call merely forces a FILE-DOES-NOT-EXIST error.
                 (cond ((fast-probe-file new) new)
                       (t (truename new))))))
      (declare (inline fast-probe-file))
      (cond ((typep pathname 'logical-pathname) (try-with-type "LISP"))
            ((fast-probe-file pathname) pathname)
            ((try-with-type "lisp"))))))

(defun get-thread-virtual-time ()
  #+(and linux sb-devel (not sb-xc-host))
  (return-from get-thread-virtual-time
    (sb-unix:clock-gettime sb-unix:clock-thread-cputime-id))
  (values 0 0))

(defun accumulate-compiler-time (symbol start-sec start-nsec)
  (declare (ignorable symbol start-sec start-nsec))
  #+(and linux (not sb-xc-host))
  (multiple-value-bind (stop-sec stop-nsec) (get-thread-virtual-time)
    (let* ((sec-diff (- stop-sec start-sec))
           (nsec-diff (- stop-nsec start-nsec))
           (total-nsec-diff (+ (* sec-diff (* 1000 1000 1000))
                               nsec-diff))
           (old (symbol-global-value symbol)))
      (loop
        ;; FIXME: should we define #'(CAS SYMBOL-GLOBAL-VALUE) ?
        ;; Probably want to get it working everywhere first.
        (let ((new (+ old total-nsec-diff)))
          (when (eq old (setq old
                              #-x86-64
                              (cas (symbol-value symbol) old new)
                              #+x86-64
                              (%cas-symbol-global-value symbol old new)))
            (return)))))))

(defun open-trace-file (trace-file fasl-output)
  (if (streamp trace-file)
      trace-file
      (open (merge-pathnames (if (eql trace-file t) "" trace-file)
                             (make-pathname :type "trace" :defaults
                                            (fasl-output-stream fasl-output)))
            :if-exists :supersede :direction :output)))

;;; NOTE: COMPILE may be slightly nonconforming regarding generic functions,
;;; but no more nonconforming than it was prior to the redefinition of
;;; COMPILED-FUNCTION to exclude GENERIC-FUNCTION.
;;; The concern stems from http://www.lispworks.com/documentation/HyperSpec/Issues/iss064_w.htm
;;; which says "(4) Clarify that COMPILE must produce an object of type COMPILED-FUNCTION."
;;;
;;; In the case where DEFINITION is given, we're fine: the compiler can only return
;;; a compiled function. But if only NAME is given, and it is fboundp to a generic-function,
;;; we don't do anything at all - we don't touch the GF's dispatch function (which is a closure
;;; over compiled code) and we don't touch the methods. But COMPILE doesn't return a function
;;; in that case, so it's not wrong that COMPILED-FUNCTION-P is false of the result,
;;; because the result is a symbol, not a function.

;;; Also note that we lack good regression tests setting expectations around what's supposed
;;; to happen when DEFINITION is supplied as a generic function. (Does it even make sense?)
#-sb-xc-host
(defun compile (name &optional (definition (or (and (symbolp name)
                                                    (macro-function name))
                                               (fdefinition name))
                                           defp))
  "Produce a compiled function from DEFINITION.

- If DEFINITION is a lambda-expression, it is coerced to a function.

- If DEFINITION is an interpreted function, it is compiled.

- If DEFINITION is already a compiled function, it is returned
  as-is. (Future versions of SBCL might try to recompile the existing
  definition, but this is not currently supported.)

If NAME is NIL, the compiled function is returned as the primary
value. Otherwise, the resulting compiled function replaces existing
function definition of NAME, and NAME is returned as primary value; if
NAME is a symbol that names a macro, its MACRO-FUNCTION is replaced
and NAME is returned as primary value.

Also returns a secondary value which is true if any conditions of type
WARNING occur during the compilation, and NIL otherwise.

Tertiary value is true if any conditions of type ERROR or WARNING that
are not STYLE-WARNINGs occur during compilation, and NIL otherwise."
  (binding*
      (((start-sec start-nsec) (get-thread-virtual-time))
       ((compiled-definition warnings-p failure-p)
        (if (or (compiled-function-p definition)
                (sb-pcl::generic-function-p definition))
            ;; We're not invoking COMPILE. If NAME isn't NIL then we need to
            ;; ensure that DEFINITION (if supplied) gets bound to NAME even if
            ;; (COMPILED-FUNCTION-P #'NAME) => NIL afterwards.
            ;; This is a minor bug if DEFINITION is a GENERIC-FUNCTION with
            ;; at least one interpreted method.
            (values (if (and name defp) definition (make-unbound-marker))
                    nil nil)
            (multiple-value-bind (sexpr lexenv)
                (if (not (typep definition 'interpreted-function))
                    (values (the cons definition) (make-null-lexenv))
                    #+(or sb-eval sb-fasteval)
                    (prepare-for-compile definition))
              (sb-vm:without-arena "compile"
                (compile-in-lexenv sexpr lexenv
                                   ;; A macro's expander isn't NAME's definition.
                                   (unless (and (symbolp name) (macro-function name))
                                     name)
                                   nil nil nil nil))))))
    (accumulate-compiler-time '*compile-elapsed-time* start-sec start-nsec)
    (values (cond (name
                   ;; Do NOT assign anything into the symbol if we did not
                   ;; actually invoke the compiler and DEFINITION was not given.
                   ;; In that case it's not observable whether NAME get reassigned,
                   ;; but since there is nonzero overhead to setting
                   ;; an fdefinition, don't do it if it has no effect.
                   (unless (unbound-marker-p compiled-definition)
                     (if (and (symbolp name) (macro-function name))
                         (setf (macro-function name) compiled-definition)
                         (setf (fdefinition name) compiled-definition)))
                   name)
                  ;; Didn't run the compiler
                  ((unbound-marker-p compiled-definition) definition)
                  (t compiled-definition))
            warnings-p
            failure-p)))

;;; Open some files and call SUB-COMPILE-FILE. If something unwinds
;;; out of the compile, then abort the writing of the output file, so
;;; that we don't overwrite it with known garbage.
(defun compile-file
    (input-file
     &key

       ;; ANSI options
       (output-file "" output-file-p)
       ;; We rebind the specials despite such behavior not being mentioned
       ;; in CLHS. Several other lisp implementations do this as well.
       ((:verbose *compile-verbose*) *compile-verbose*)
       ((:print *compile-print*) *compile-print*)
       (external-format :default)

       ;; extensions
       ((:progress *compile-progress*) *compile-progress*)
       (trace-file nil)
       ((:block-compile *block-compile-argument*)
        *block-compile-default*)
       ((:entry-points *entry-points-argument*) nil)
       (emit-cfasl *emit-cfasl*))
  "Compile INPUT-FILE, producing a corresponding fasl file and
returning its filename.

- :OUTPUT-FILE

    The name of the fasl to output. The returned pathname of the
    output file may differ from the pathname of the :OUTPUT-FILE
    parameter, e.g. when the latter is a designator for a directory.

- :VERBOSE

    If true, information indicating what file is being compiled is
    printed to *STANDARD-OUTPUT*.

- :PRINT

     If true, each top level form in the file is printed to *STANDARD-OUTPUT*.

- :EXTERNAL-FORMAT

    The external format to use when opening the source file. The
    default is :DEFAULT which uses the
    SB-EXT:*DEFAULT-SOURCE-EXTERNAL-FORMAT*.

The rest of the arguments are extensions to the standard:

- :BLOCK-COMPILE {NIL | :SPECIFIED | T}

    Determines whether multiple functions are compiled together as a
    unit, resolving function references at compile time. NIL means
    that global function names are never resolved at compilation time.
    :SPECIFIED means that names are resolved at compile-time when
    convenient (as in a self-recursive call), but the compiler doesn't
    combine top-level DEFUNs. With :SPECIFIED, an explicit START-BLOCK
    declaration will enable block compilation. A value of T indicates
    that all forms in the file(s) should be compiled as a unit. The
    default is the value of SB-EXT:*BLOCK-COMPILE-DEFAULT*, which is
    initially NIL. See SB-MANUAL:@BLOCK-COMPILATION.

- :ENTRY-POINTS

    This specifies a list of function names for functions in the
    file(s) that must be given global definitions. This only applies
    to block compilation and is useful mainly when :BLOCK-COMPILE T is
    specified on a file that lacks START-BLOCK declarations. If the
    value is NIL (the default), then all functions will be globally
    defined. See SB-MANUAL:@BLOCK-COMPILATION.

- :TRACE-FILE

    If given, internal data structures are dumped to the specified
    file, or if a value of T is given, to a file of `.trace` type
    derived from the input file name. See SB-MANUAL:@TRACE-FILES.

- :EMIT-CFASL

    (Experimental). If true, outputs the toplevel compile-time effects
    of this file into a separate `.cfasl` file."
  (binding*
      ((input-file (pathname input-file))
       (output-file-pathname
        ;; To avoid passing "" as OUTPUT-FILE when unsupplied, we exploit the fact
        ;; that COMPILE-FILE-PATHNAME allows random &KEY args.
        (compile-file-pathname input-file (when output-file-p :output-file) output-file))
       (fasl-output nil)
       (cfasl-pathname nil)
       (cfasl-output nil)
       (abort-p t)
       (warnings-p nil)
       (failure-p t) ; T in case error keeps this from being set later
       ((start-sec start-nsec) (get-thread-virtual-time))
       (input-pathname (verify-source-file input-file))
       (external-format (if (eq external-format :default)
                            sb-ext:*default-source-external-format*
                            external-format))
       (source-info
        (make-file-source-info input-pathname external-format
                               #-sb-xc-host t)) ; can't track, no SBCL streams
       (*last-message-count* (list* 0 nil nil))
       (*last-error-context* nil)
       (*compiler-trace-output* nil))   ; might be modified below
    (when (equal input-file output-file-pathname)
      (error "INPUT-FILE and OUTPUT-FILE refer to the same file: ~s" input-file))
    (labels ((print-compile-end-note ()
               (compiler-mumble "~&; compilation ~:[finished in~;aborted after~] ~A~&"
                                abort-p
                                (elapsed-time-to-string
                                 (- (get-internal-real-time)
                                    (source-info-start-real-time source-info)))))
             (elapsed-time-to-string (internal-time-delta)
               (multiple-value-bind (tsec remainder)
                   (truncate internal-time-delta internal-time-units-per-second)
                 (let ((ms (truncate remainder (/ internal-time-units-per-second 1000))))
                   (multiple-value-bind (tmin sec) (truncate tsec 60)
                     (multiple-value-bind (thr min) (truncate tmin 60)
                       (format nil "~D:~2,'0D:~2,'0D.~3,'0D" thr min sec ms)))))))
      (unwind-protect
           (progn
             (setq fasl-output (open-fasl-output output-file-pathname (namestring input-pathname)))
             (when emit-cfasl
               (setq cfasl-pathname (make-pathname :type "cfasl" :defaults output-file-pathname))
               (setq cfasl-output (open-fasl-output cfasl-pathname (namestring input-pathname))))
             (when trace-file
               (setq *compiler-trace-output* (open-trace-file trace-file fasl-output)))
             (let ((*compile-object* fasl-output))
               (setf (values abort-p warnings-p failure-p)
                     (sub-compile-file source-info cfasl-output))))

        (close-source-info source-info)
        (when fasl-output (close-fasl-output fasl-output abort-p))
        (when cfasl-output (close-fasl-output cfasl-output abort-p))
        ;; Don't nuke stdout if you use :trace-file *standard-output*
        (when (and trace-file (not (streamp trace-file)))
          (close *compiler-trace-output*))
        (when (and *compile-verbose* abort-p)
          (print-compile-end-note)))

      ;; In the normal case show the artifact names, then say we're done
      (when (and *compile-verbose* (not abort-p))
        (compiler-mumble "~2&; wrote ~A~%" (namestring output-file-pathname))
        (when cfasl-output (compiler-mumble "; wrote ~A~%" (namestring cfasl-pathname)))
        (print-compile-end-note)))

    (accumulate-compiler-time '*compile-file-elapsed-time* start-sec start-nsec)

    ;; CLHS says that the first value is NIL if the "file could not
    ;; be created". We interpret this to mean "a valid fasl could not
    ;; be created" -- which can happen if the compilation is aborted
    ;; before the whole file has been processed, due to e.g. a reader
    ;; error.
    (values (when (and (not abort-p) output-file)
              ;; Again, more bogosity. Why do PROBE-FILE here
              ;; when it achieves nothing other than to potentially disagree
              ;; with what COMPILE-FILE-PATHNAME returned.
              ;; I would guess that the intent of the spec was to not return
              ;; pathnames with a wild version component, but it never anticipated
              ;; that content-addressable storage would be a thing.
              ;; Unfortunately there's no way to give lossless information here
              ;; while remaining ANSI-compliant. So let's repurpose the secret
              ;; *MERGE-PATHNAMES* option to return pathnames that don't suck.
              (or (and *merge-pathnames* (probe-file output-file-pathname))
                  output-file-pathname))
            warnings-p
            failure-p)))

;;; Produce an anonymous fasl from INPUT-FILE
#-sb-xc-host
(defun compile-file-to-tempfile
    (input-file &key (external-format :default)
                     ((:block-compile *block-compile-argument*)
                      *block-compile-default*))
  (let* ((abort-p t)
         (warnings-p nil)
         (failure-p t) ; T in case error keeps this from being set later
         (input-pathname (verify-source-file input-file))
         (external-format (if (eq external-format :default)
                              sb-ext:*default-source-external-format*
                              external-format))
         (source-info (make-file-source-info input-pathname external-format t))
         (*last-message-count* (list* 0 nil nil))
         (*last-error-context* nil)
         (stdio-file (sb-unix:unix-tmpfile))
         (fasl-output (open-fasl-output
                       (sb-impl::stream-from-stdio-file stdio-file :output t)
                       (namestring input-pathname))))
    (unwind-protect
         (let ((*entry-points-argument* nil)
               (*compile-object* fasl-output))
           (setf (values abort-p warnings-p failure-p) (sub-compile-file source-info nil)))
      (when abort-p (sb-unix:unix-fclose stdio-file))
      (awhen (source-info-stream source-info) (close it))
      (close-fasl-output fasl-output abort-p))
    (values (unless abort-p stdio-file) warnings-p failure-p)))

;;; Produce a FASL named by OUTPUT-FILE from FORM.
;;; The accepted keywords are a subset of those to COMPILE-FILE.
;;; *COMPILE-VERBOSE* has no effect - this is silent in general.
#-sb-xc-host
(defun compile-form-to-file
    (form output-file &key ((:progress *compile-progress*) *compile-progress*)
                           (trace-file nil))
  ;; As a special case, if PATHNAME-DESIGNATOR is a STDIO-FILE, then we write _directly_ to
  ;; that. This allows treating Lisp STREAM subtypes as pathname designators in the ordinary
  ;; way they are treated, which deduces a name from the stream, versus directly utilizing
  ;; the OS resource for which the Lisp object is a proxy. The latter would have made sense
  ;; to me, but that's not what the language specifies to happen. In particular, the specified
  ;; behavior makes it really difficult to utilize temporary files, because the easiest-to-use
  ;; API is tmpfile() which does not require any name template, and returns a stdio stream,
  ;; but on Linux at least returns the file in an already-deleted-from-the-filesystem state.
  ;; You can see the name through /proc/self/fd and /dev/fd/n but SBCL is very reluctant
  ;; to operate on those magic filenames.
  (declare (type (or pathname-designator stdio-file) output-file))
  (binding*
      ((abort-p t)
       (warnings-p nil)
       (failure-p t)
       (source-info (make-lisp-source-info form))
       (*last-message-count* (list* 0 nil nil))
       (*last-error-context* nil)
       ((result fasl-output)
        (if (typep output-file 'stdio-file)
            (values output-file
                    (open-fasl-output (sb-impl::stream-from-stdio-file output-file :output t)
                                      "?"))
            (let ((pathname (compile-file-pathname "" :output-file output-file)))
              (values pathname (open-fasl-output pathname "?")))))
       (*compiler-trace-output*
        (when trace-file
          (open-trace-file trace-file fasl-output))))
    (unwind-protect
         (let ((*block-compile-argument* nil)
               (*entry-points-argument* nil)
               (*compile-object* fasl-output))
           (setf (values abort-p warnings-p failure-p) (sub-compile-file source-info nil)))
      (when fasl-output
        (close-fasl-output fasl-output abort-p))
      (when (and trace-file (not (streamp trace-file)))
        (close *compiler-trace-output*)))
    (values (unless abort-p result) warnings-p failure-p)))

(declaim (end-block))

;;; KLUDGE: Part of the ANSI spec for this seems contradictory:
;;;   If INPUT-FILE is a logical pathname and OUTPUT-FILE is unsupplied,
;;;   the result is a logical pathname. If INPUT-FILE is a logical
;;;   pathname, it is translated into a physical pathname as if by
;;;   calling TRANSLATE-LOGICAL-PATHNAME.
;;; So I haven't really tried to make this precisely ANSI-compatible
;;; at the level of e.g. whether it returns logical pathname or a
;;; physical pathname. Patches to make it more correct are welcome.
;;; -- WHN 2000-12-09
;;;
;;; Issues of logical-pathname handling aside, I checked some other lisps
;;; to see what they do with the following two examples:
;;;  (COMPILE-FILE "a/b/file.lisp :output-file "x/y/z/")
;;;  (COMPILE-FILE "a/b/file.lisp :output-file "x/y/out")
;;; and it turns out that they don't implement the spirit of the law,
;;; forget about the letter of the law. The spirit (intent) is that regardless
;;; of how pathnames are handled, COMPILE-FILE-PATHNAME should tell you exactly
;;; what pathname the compiler would write into given the input and output to
;;; COMPILE-FILE. But they can't even do that much correctly.
;;; So forget about how merging "should" work - it's a crap shoot at best.

;;; Clozure 1.10-r16196
;;; -------------------
;;; ? (COMPILE-FILE-PATHNAME "a/b/file.lisp" :output-file #p"x/y/z/")
;;;  => #P"a/b/x/y/z/file.lx64fsl" ; ok, so it thinks it merges input and output dirs
;;; let's confirm by actually compiling:
;;; ? (COMPILE-FILE "a/b/file.lisp" :output-file #p"x/y/z/")
;;; #P"/tmp/sbcl/x/y/z/file.lx64fsl" ; no, it didn't actually. it's what I want though
;;;
;;; ECL 16.1.3
;;; ----------
;;; (compile-file-pathname "a/b/file.lisp" :output-file #p"x/y/z/")
;;; #P"x/y/z/" ; ok, maybe it will do additional defaulting to get the name and type?
;;; (compile-file "a/b/file.lisp" :output-file #p"x/y/z/")
;;; Internal error:
;;;   ** Pathname without a physical namestring:
;;; Nope, it won't default them. However:
;;; (compile-file "a/b/file.lisp" :output-file #p"x/y/z/out")
;;; => #P"/tmp/sbcl/x/y/z/out"
;;; so it worked, but it failed to default the file type to '.fas'
;;; which it would have if nothing were specified.
;;;
;;; ABCL 1.7.1
;;; ----------
;;; (compile-file-pathname "a/b/file.lisp" :output-file #p"x/y/z/")
;;; #P"/tmp/sbcl/a/b/x/y/z/file.lisp" ; OK, so it says it merged input + output dirs
;;; but it didn't stick on a pathname-type. However
;;; (compile-file "a/b/file.lisp" :output-file #p"x/y/z/")
;;; ; Compiling /tmp/sbcl/a/b/file.lisp ...
;;; #<THREAD "interpreter" {E2B80EB}>: Debugger invoked on condition of type SIMPLE-ERROR
;;;   Pathname has no namestring:
;;; And now:
;;; (compile-file "a/b/file.lisp" :output-file #p"x/y/z/out.abcl")
;;; => #P"/tmp/sbcl/x/y/z/out.abcl" ; so it *didn't* actually merge dirs, which is fine
;;;
;;; But we try our best to give somewhat understandable semantics:
;;; * strongly prefer that all fasls have a pathname-type
;;;   whether or not the output was specified. However, if you are sadistic
;;;   (and/or enjoy being confusing to others), then :OUTPUT-FILE is permitted
;;;   to have :UNSPECIFIC as the type, and it will lack the '.fasl' suffix.
;;; * we can accept just a directory for the output (a namestring ending in "/"
;;;   on Unix) and will take the pathname-name from the input
;;; * we will never merge directories from the input to output
;;;
;;; It is unclear what should happen with
;;; (compile-file "sys:contrib;foo.lisp" :output-file "obj")
;;; Is "obj" on the logical host or the physical host?

(defun compile-file-pathname (input-file &key (output-file nil output-file-p)
                                         &allow-other-keys)
  "Return a pathname describing what file COMPILE-FILE would write to given
   these arguments."
  ;; ANSI: The defaults for the OUTPUT-FILE are taken from the pathname
  ;; that results from merging the INPUT-FILE with the value of
  ;; *DEFAULT-PATHNAME-DEFAULTS*, except that the type component should
  ;; default to the appropriate implementation-defined default type for
  ;; compiled files.
  (let* ((input (pathname input-file))
         (output (if output-file-p (pathname output-file)))
         (host/dev/dir
           (if (or (not output) (memq (pathname-directory output) '(nil :unspecific)))
               input output)))
    ;; Merging *D-P-D* here is ridiculous, because every pathname is eventually
    ;; merged against it.
    ;; Users can set it to #P"" around calling this to obtain a lossless answer.
    (merge-pathnames
     (flet ((pick (slot default &aux (specified (if output (funcall slot output))))
              ;; :unspecific is left alone, "as if the field were 'filled'"
              ;; (http://www.lispworks.com/documentation/HyperSpec/Body/19_bbbca.htm)
              ;; which makes little to zero sense at all for the PATHNAME-NAME
              ;; of a fasl file, but is allowable for its PATHNAME-TYPE.
              (cond ((or (not specified)
                         (and (eq specified :unspecific) (eq slot 'pathname-name)))
                     default)
                    (t
                     specified))))
       (make-pathname :host (pathname-host host/dev/dir)
                      :device (pathname-device host/dev/dir)
                      :directory (pathname-directory host/dev/dir)
                      :name (pick 'pathname-name (pathname-name input))
                      :type (pick 'pathname-type *fasl-file-type*))))))

;;; FIXME: find a better place for this.
(defun always-boundp (name node)
  (if (policy node (= debug 3))
      nil
      (case (info :variable :always-bound name)
        (:always-bound t)
        ;; Compiling to fasl considers a symbol always-bound if its
        ;; :always-bound info value is now T or will eventually be T.
        (:eventually (producing-fasl-file)))))

(defun default-gc-strategy ()
  ;; We can notionally cross-compile for a different GC if *FEATURES* override the runtime
  (cond ((member :gencgc sb-xc:*features*) :gencgc)
        ((member :mark-region-gc sb-xc:*features*) :mark-region-gc)
        (t
         #-sb-xc-host ; TODO: autogenerate constants
         (ecase (alien-funcall (extern-alien "lisp_gc_strategy_id" (function int)))
           (1 :gencgc)
           (2 :mark-region-gc))
         #+sb-xc-host (bug "c'est impossible"))))

;;; When compiling to file, you can inject diagnostic strings and metadata
;;; at any point in compiling for later study. As examples of what you could do:
;;; - record data for https://kythe.io/
;;; - produce a static profile of allocation sites more effectively than disassembling
;;; - record lint-type complaints separately from compiler warnings
;;; These could also go in a cfasl, but in-band data are easier to analyze.
(defun record-fasl-note (thing)
  (let ((o *compile-object*))
    (when (fasl-output-p o)
      (dump-object thing o)
      (dump-fop 'fop-annotate o))))
