;;;; This file implements the IR1 finalize phase, which checks for
;;;; various semantic errors.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

;;; Give the user grief about optimizations that we weren't able to
;;; do. It is assumed that the user wants to hear about this, or there
;;; wouldn't be any entries in the table. If the node has been deleted
;;; or is no longer a known call, then do nothing; some other
;;; optimization must have gotten to it.
(defun note-failed-optimization (node failures)
  (declare (type combination node) (list failures))
  (unless (or (node-deleted node)
              (not (eq :known (combination-kind node))))
    (let ((*compiler-error-context* node))
      (dolist (failure failures)
        (let ((what (cdr failure))
              (note (transform-note (car failure))))
          (cond
           ((consp what)
            (compiler-notify "~@<unable to ~2I~_~A ~I~_because: ~2I~_~?~:>"
                             note (first what) (rest what)))
           ((valid-fun-use node what
                           :argument-test (lambda (arg-type type)
                                            ;; Don't bother with LIST not matching (OR NULL ...)
                                            (unless (and (eq arg-type (specifier-type 'list))
                                                         (neq type (specifier-type 'list))
                                                         (and (union-type-p type)
                                                              (find (specifier-type 'null)
                                                                    (union-type-types type))))
                                              (types-equal-or-intersect arg-type type)))
                           :result-test #'values-types-equal-or-intersect)
            (collect ((messages))
              (flet ((give-grief (string &rest stuff)
                       (messages string)
                       (messages stuff)))
                (valid-fun-use node what
                               :unwinnage-fun #'give-grief
                               :lossage-fun #'give-grief))
              (compiler-notify "~@<unable to ~
                                ~2I~_~A ~
                                ~I~_due to type uncertainty: ~
                                ~2I~_~{~?~^~@:_~}~:>"
                             note (messages))))
           ;; As best I can guess, it's OK to fall off the end here
           ;; because if it's not a VALID-FUNCTION-USE, the user
           ;; doesn't want to hear about it. The things I caught when
           ;; I put ERROR "internal error: unexpected FAILURE=~S" here
           ;; didn't look like things we need to report. -- WHN 2001-02-07
           ))))))

;;; For each named function with an XEP, note the definition of that
;;; name, and add derived type information to the INFO environment. We
;;; also delete the FUNCTIONAL from (FREE-FUNS *IR1-NAMESPACE*) to eliminate the
;;; possibility that new references might be converted to it.
(defun finalize-xep-definition (fun)
  (let* ((leaf (functional-entry-fun fun))
         (ns *ir1-namespace*)
         (defined-ftype (definition-type leaf)))
    (setf (leaf-type leaf) defined-ftype)
    (when (and (leaf-has-source-name-p leaf)
               (eq (leaf-source-name leaf) (functional-debug-name leaf))
               (functional-top-level-defun-p leaf))
      (let ((source-name (leaf-source-name leaf)))
        (let* ((where (info :function :where-from source-name))
               (*compiler-error-context* (lambda-bind (main-entry leaf)))
               (global-def (gethash source-name (free-funs ns)))
               (global-p (defined-fun-p global-def)))
          (note-name-defined source-name :function)
          (when global-p
            (remhash source-name (free-funs ns)))
          (ecase where
            (:assumed
             (let ((approx-type (info :function :assumed-type source-name)))
               (when (and approx-type (fun-type-p defined-ftype))
                 (valid-approximate-type approx-type defined-ftype))
               ;; globaldb can't enforce invariants such as :assumed-type and
               ;; :type being mutually exclusive. For that reason it would have
               ;; made sense to use a single info-type holding either a true
               ;; function type or an approximate-fun-type. Regardless, it is
               ;; slightly preferable to clear the old before setting the new.
               (clear-info :function :assumed-type source-name)
               (setf (info :function :type source-name) defined-ftype))
             (setf (info :function :where-from source-name) :defined))
            ((:declared :defined-method)
             (let ((declared-ftype (global-ftype source-name)))
               (unless (defined-ftype-matches-declared-ftype-p
                         defined-ftype declared-ftype)
                 (compiler-style-warn
                  "~@<The previously declared FTYPE~
                   ~2I ~_~/sb-impl:print-type/~I ~_~
                   conflicts with the definition type ~
                   ~2I~_~/sb-impl:print-type/~:>"
                  declared-ftype defined-ftype))))
            (:defined
             (setf (info :function :type source-name) defined-ftype)))))))
  (values))

;;; Find all calls in COMPONENT to assumed functions and update the
;;; assumed type information. This is delayed until now so that we
;;; have the best possible information about the actual argument
;;; types.
(defun note-assumed-types (component name var)
  (when (and (eq (leaf-where-from var) :assumed)
             (not (and (defined-fun-p var)
                       (eq (defined-fun-inlinep var) 'notinline)))
             (eq (info :function :where-from name) :assumed)
             (eq (info :function :kind name) :function))
    (let ((atype (info :function :assumed-type name)))
      (dolist (ref (leaf-refs var))
        (let ((dest (node-dest ref)))
          (when (and (eq (node-component ref) component)
                     (combination-p dest)
                     (eq (lvar-uses (basic-combination-fun dest)) ref))
            (setq atype (note-fun-use dest atype)))))
      (setf (info :function :assumed-type name) atype))))

(defun ir1-finalize-nodes (component)
  (do-blocks-backwards (block component)
    (do-nodes-backwards (node lvar block :restart-p t)
      (let ((dest (when lvar (lvar-dest lvar))))
        ;; Merge CASTs with preceding/following nodes.
        (when (and (cast-p dest)
                   (not (cast-type-check dest)))
          (let ((dtype (node-derived-type node))
                (atype (node-derived-type dest)))
            (when (values-types-equal-or-intersect
                   dtype atype)
              ;; FIXME: We do not perform pathwise CAST->type-error
              ;; conversion, and type errors can later cause
              ;; backend failures. On the other hand, this version
              ;; produces less efficient code.
              ;;
              ;; This is sorta DERIVE-NODE-TYPE, but does not try
              ;; to optimize the node.
              (setf (node-derived-type node)
                    (values-type-intersection dtype atype)))))
        (typecase node
          (cast
           (cond
             ((eq (cast-type-check node) :external)
              (aver (basic-combination-p dest))
              (delete-filter node lvar (cast-value node)))
             ((and (not (delay-p node))
                   (not (cast-type-check node)))
              (let ((value (cast-value node))
                    (type (node-derived-type node)))
                (block stop
                  (do-uses (use value)
                    (let ((type (values-type-intersection (node-derived-type use) type)))
                      ;; Don't do anything if there are type
                      ;; mismatches, too late do delete anything
                      ;; properly
                      (when (eq type *empty-type*)
                        (return-from stop))
                      ;; don't confuse stack-analyze
                      (unless (only-harmless-cleanups (node-block use)
                                                      (node-block node))
                        (return-from stop))
                      (setf (node-derived-type use) type)))
                  (setf (lvar-%derived-type (cast-value node)) type)
                  (delete-filter node lvar (cast-value node)))))))
          (combination
           (when (eq (combination-kind node) :known)
             (ir1-optimize-functional-arguments node))))))))

(defglobal *two-arg-functions*
    `((* two-arg-*
         ,@(sb-c::unless-vop-existsp (:named sb-vm::*/signed=>integer)
             `((,(specifier-type 'fixnum) ,(specifier-type 'fixnum))
               multiply-fixnums)))
      (+ two-arg-+)
      (- two-arg--)
      (/ two-arg-/ (,(specifier-type 'integer) ,(specifier-type 'integer)) sb-kernel::integer-/-integer)
      (< two-arg-<)
      (= two-arg-=)
      (> two-arg->)
      (<= two-arg-<=)
      (>= two-arg->=)
      (char-equal two-arg-char-equal)
      (char-greaterp two-arg-char-greaterp)
      (char-lessp two-arg-char-lessp)
      (char-not-equal two-arg-char-not-equal)
      (char-not-greaterp two-arg-char-not-greaterp)
      (char-not-lessp two-arg-char-not-lessp)
      (gcd two-arg-gcd)
      (lcm two-arg-lcm)
      (logand two-arg-and)
      (logior two-arg-ior)
      (logxor two-arg-xor)
      (logeqv two-arg-eqv)
      (string= two-arg-string=)
      (string-equal two-arg-string-equal)
      (string< two-arg-string<)
      (string> two-arg-string>)
      (string<= two-arg-string<=)
      (string>= two-arg-string>=)
      (string/= two-arg-string/=)
      (string-lessp two-arg-string-lessp)
      (string-greaterp two-arg-string-greaterp)
      (string-not-lessp two-arg-string-not-lessp)
      (string-not-greaterp two-arg-string-not-greaterp)
      (string-not-equal two-arg-string-not-equal)))

(defmacro def-two-arg-fun (types function)
  (let ((name (symbolicate 'two-arg- function)))
    `(progn
       (defknown ,name ,types boolean ())
       (defun ,name (a b)
         (,function a b))
       (pushnew (list ',function ',name) *two-arg-functions* :key #'car))))

(defmacro def-two-arg-funs (types &body functions)
  `(progn
     ,@(loop for fun in functions
             collect `(def-two-arg-fun ,types ,fun))))

(def-two-arg-funs (character character)
  char= char/= char< char> char<= char>=)
(def-two-arg-funs (number number)
  /=)

;;; Unwrap predicates to enable tail calls
(defun unwrap-predicates (combination)
  (let ((info (combination-fun-info combination)))
    (when (and info
               (ir1-attributep (fun-info-attributes info) predicate))
      (let ((if (node-dest combination)))
        (when (and (if-p if)
                   (immediately-used-p (node-lvar combination) combination t))
          (let* ((con (if-consequent if))
                 (alt (if-alternative if))
                 (con-ref (next-node con :type :ref :single-predecessor t))
                 (alt-ref (next-node alt :type :ref :single-predecessor t)))
            (when (and con-ref alt-ref)
              (let ((ref-lvar (node-lvar con-ref))
                    (block (node-block if))
                    (next (next-node con-ref)))
                (when (and (constant-p (ref-leaf con-ref))
                           (constant-p (ref-leaf alt-ref))
                           (eq (constant-value (ref-leaf con-ref)) t)
                           (eq (constant-value (ref-leaf alt-ref)) nil)
                           (eq ref-lvar
                               (node-lvar alt-ref))
                           (eq next
                               (next-node alt-ref))
                           ;; Doesn't go to a cast without an lvar
                           (principal-lvar-end ref-lvar))
                  (let ((target (node-block next)))
                    (cond ((eq (ctran-kind (node-prev if)) :block-start)
                           (loop for pred in (block-pred block)
                                 do (change-block-successor pred block target)))
                          (t
                           (loop for succ in (block-succ block)
                                 do (unlink-blocks block succ))
                           (unlink-node if)
                           (link-blocks block target))))
                  (%delete-lvar-use combination)
                  (use-lvar combination ref-lvar)
                  (push "unwrap-predicates" (node-source-path con-ref))
                  (push "unwrap-predicates" (node-source-path alt-ref)))))))))))

;;; Convert function designators to functions in calls to known functions
;;; Also convert to TWO-ARG- variants
(defun ir1-optimize-functional-arguments (node)
  (unless (eq (lvar-fun-name (combination-fun node) t) 'reduce) ;; REDUCE can call with zero arguments.
    (when-vop-existsp (:named  sb-vm::move-conditional-result)
      (unwrap-predicates node))
    (map-callable-arguments
     (lambda (lvar args results &key no-function-conversion &allow-other-keys)
       (declare (ignore results))
       ;; Process annotations while the original values are still there.
       (process-annotations lvar)
       (unless no-function-conversion
         (let ((ref (lvar-uses lvar))
               (arg-count (length args)))
           (labels ((translate-two-args (name)
                      (and (eql arg-count 2)
                           (not (fun-lexically-notinline-p name (node-lexenv node)))
                           (cadr (assoc (uncross name) *two-arg-functions*))))
                    (translate (ref)
                      (let* ((leaf (ref-leaf ref))
                             (fun-name (and (constant-p leaf)
                                            (constant-value leaf)))
                             (replacement
                               (cond ((and fun-name (symbolp fun-name))
                                      (or (translate-two-args fun-name)
                                          (and (not (memq (info :function :kind fun-name)
                                                          '(:macro :special-form)))
                                               fun-name)))
                                     ((and (global-var-p leaf)
                                           (eq (global-var-kind leaf) :global-function))
                                      (translate-two-args (global-var-%source-name leaf)))))
                             (*compiler-error-context* node))
                        (and replacement
                             (prog1
                                 (find-global-fun replacement t)
                               (record-late-xref :calls replacement ref))))))
             (cond ((ref-p ref)
                    (let ((replacement (translate ref)))
                      (when replacement
                        (change-ref-leaf ref replacement))))
                   ((cast-p ref)
                    (let* ((cast ref)
                           (ref (lvar-uses (cast-value cast))))
                      (when (ref-p ref)
                        (let ((replacement (translate ref)))
                          (when replacement
                            (change-ref-leaf ref replacement :recklessly t)
                            (setf (node-derived-type cast)
                                  (lvar-derived-type (cast-value cast)))))))))))))
     node)
    (when-vop-existsp (:named sb-vm::load-other-pointer-widetag)
      (reorder-type-tests node))))

(defun change-full-call (combination new-fun-name &key recklessly
                                                       (full-call t))
  (let ((ref (lvar-uses (combination-fun combination))))
    (when (ref-p ref)
      (when (combination-fun-info combination)
        (let ((info (info :function :info new-fun-name)))
          (setf (combination-fun-info combination) info)
          (when (or (not (setf (combination-fun-info combination) info))
                    full-call)
            (setf (combination-kind combination) :full))))
      (change-ref-leaf
       ref
       (find-free-fun new-fun-name "")
       :recklessly recklessly)
      t)))

(macrolet ((def ()
             `(progn
                ,@(loop for (name two-arg types typed) in *two-arg-functions*
                        collect
                        (if typed
                            `(defoptimizer (,name rewrite-full-call) ((a b) node)
                               (if (and (csubtypep (lvar-type a) (specifier-type  ',(type-specifier (first types))))
                                        (csubtypep (lvar-type b) (specifier-type  ',(type-specifier (second types)))))
                                   ',typed
                                   ',two-arg))
                            `(defoptimizer (,name rewrite-full-call) ((a b) node)
                               ',two-arg))))))
  (def))

;;; If COMBINATION passes only keywords in KEYS after the first NREQ arguments,
;;; then make it pass them by position, as the XEP for KEYS expects.
;;; LTN-DEFAULT-CALL annotates the arguments which this drops.
(defun pass-keywords-by-position (combination nreq keys)
  (let* ((args (combination-args combination))
         (supplied (nthcdr nreq args))
         (nkeys (length keys))
         (nmasks (keyword-xep-mask-count nkeys))
         (masks (make-list nmasks :initial-element -1))
         (values (make-array nkeys :initial-element nil)))
    (flet ((ref (constant)
             (values (insert-ref-before constant combination))))
      (when (and (>= (length args) nreq)
                 (evenp (length supplied))
                 (loop for (key value) on supplied by #'cddr
                       for index = (and (constant-lvar-p key)
                                        (position (lvar-value key) keys))
                       always index
                       ;; The leftmost one wins.
                       do (unless (aref values index)
                            (setf (aref values index) value)
                            (when masks
                              (multiple-value-bind (word bit)
                                  (floor index sb-vm:n-fixnum-bits)
                                (setf (nth word masks)
                                      (logandc2 (nth word masks)
                                                (if (= bit sb-vm:n-positive-fixnum-bits)
                                                    most-negative-fixnum
                                                    (ash 1 bit)))))))))
        (setf (combination-args combination)
              (append (subseq args 0 nreq)
                      (mapcar (lambda (mask) (ref (find-constant mask))) masks)
                      (map 'list (lambda (value)
                                   (or value
                                       ;; Compiled references to these are
                                       ;; special, so find them by name.
                                       (ref (find-free-var (if masks
                                                               '+keyword-poison+
                                                               '+keyword-absent+)))))
                           values)))
        t))))

(defun rewrite-full-call (combination)
  (let ((info (combination-fun-info combination)))
    (cond ((not (memq (combination-kind combination) '(:known :full))))
          ((and info (fun-info-rewrite-full-call info))
           (let ((new (funcall (fun-info-rewrite-full-call info) combination)))
             (when new
               (change-full-call combination new :full-call nil))))
          ;; This won't be a real call.
          ((and info (fun-info-ir2-convert info)))
          ((ref-p (lvar-uses (combination-fun combination)))
           (let* ((combination-name (lvar-fun-name (combination-fun combination) t))
                  (specialization
                    (or (fname-call-specialization combination-name)
                        (let ((specialized-name (assoc 'specialized-xep
                                                       (lexenv-user-data (node-lexenv combination)))))
                          (when (eq (cadr specialized-name) combination-name)
                            (cddr specialized-name))))))
             (when (and specialization
                        (not (fun-lexically-notinline-p combination-name (node-lexenv combination)))
                        (if (eq (car specialization) '&key)
                            (and (not (policy combination (= insert-step-conditions 3)))
                                 (pass-keywords-by-position combination
                                                            (second specialization)
                                                            (cddr specialization)))
                            (= (length (combination-args combination))
                               (length (first specialization)))))
               (change-full-call combination
                                 `(specialized-xep ,combination-name ,@specialization))))))))

;;; The %other-pointer-subtype-p optimizer in ir2opt combines multiple
;;; checks for other-pointer into a single widetag load.
;;; Reorder type tests so that e.g.
;;; (typecase u
;;;   (double-float 0)
;;;   (single-float 1)
;;;   (bignum 2))
;;;
;;; gets turned into
;;; (typecase u
;;;  (double-float 0)
;;;  (bignum 2)
;;;  (single-float 1))
;;; for the ir2 optimization to get triggered.
(defun reorder-type-tests (node)
  (flet ((type-check-p (node other-pointer-p)
           (let ((name (combination-fun-source-name node nil)))
             (and
              (eq (and (getf sb-vm::*other-pointer-type-vops* name) t)
                  other-pointer-p)
              (gethash name *backend-predicate-types*))))
         (var (pred)
           (let* ((arg (car (combination-args pred)))
                  (use (lvar-uses arg)))
             (and (ref-p use)
                  (lambda-var-p (ref-leaf use))
                  (ref-leaf use)))))
    (when (type-check-p node t)
      (let* ((block (node-block node))
             (if (block-last block))
             (var (var node)))
        (when (and var
                   (if-p if)
                   (eq (if-test if) (node-lvar node)))
          (flet ((if-to-typecheck (if other-pointer-p)
                   (let* ((block (if-alternative if))
                          (next-if (block-last block))
                          fun-lvar
                          arg
                          result
                          type)
                     (when (and (if-p next-if)
                                (not (cdr (block-pred block)))
                                (only-harmless-cleanups (node-block if)
                                                        block))
                       (do-nodes (node lvar block)
                         (typecase node
                           (ref
                            (cond ((and (eq (ref-leaf node) var)
                                        (not arg))
                                   (setf arg lvar))
                                  ((not fun-lvar)
                                   (setf fun-lvar lvar))
                                  (t
                                   (return-from if-to-typecheck))))
                           (combination
                            (unless (and (eq (car (combination-args node)) arg)
                                         (eq (combination-fun node) fun-lvar)
                                         (setf type (type-check-p node other-pointer-p)))
                              (return-from if-to-typecheck))
                            (setf result (node-lvar node)))
                           (cif
                            (unless (eq (if-test node) result)
                              (return-from if-to-typecheck)))
                           (t
                            (return-from if-to-typecheck))))
                       (values block arg type)))))
            (multiple-value-bind (next-block next-lvar next-type) (if-to-typecheck if nil)
              (when next-block
                (let ((next-if (block-last next-block)))
                  (multiple-value-bind (next-next-block next-next-lvar next-next-type) (if-to-typecheck next-if t)
                    (when (and next-next-block
                               (not (types-equal-or-intersect next-type next-next-type)))
                      (let* ((next-next-if (block-last next-next-block))
                             (end (if-alternative next-next-if)))
                        (when (only-harmless-cleanups next-next-block end)
                          (change-block-successor block next-block next-next-block)
                          (change-block-successor next-next-block end next-block)
                          (change-block-successor next-block next-next-block end)
                          ;; A different type from constraint propagation.
                          ;; It's important to change the type if ir2
                          ;; doesn't optimize these series of type tests
                          ;; for some reason.
                          (derive-node-type (lvar-use next-next-lvar)
                                            (node-derived-type (lvar-use next-lvar))
                                            :from-scratch t)
                          ;; Both branches now might go to the same block
                          ;; this will delete the IF and the test.
                          (ir1-optimize-if next-if t)
                          (when (block-flush-p next-block)
                            (flush-dead-code next-block)))))))))))))))

;;; Do miscellaneous things that we want to do once all optimization
;;; has been done:
;;;  -- Record the derived result type before the back-end trashes the
;;;     flow graph.
;;;  -- Note definition of any entry points.
;;;  -- Note any failed optimizations.
(defun ir1-finalize (component)
  (declare (type component component))
  (dolist (fun (component-lambdas component))
    (functional-kind-case fun
      (external
       (finalize-xep-definition fun))
      ((nil toplevel)
       (setf (leaf-type fun) (definition-type fun)))))

  (maphash #'note-failed-optimization
           (component-failed-optimizations component))

  (maphash (lambda (k v)
             (note-assumed-types component k v))
           (free-funs *ir1-namespace*))

  (ir1-finalize-nodes component)
  (values))
