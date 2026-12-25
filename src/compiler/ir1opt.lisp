;;;; This file implements the IR1 optimization phase of the compiler.
;;;; IR1 optimization is a grab-bag of optimizations that don't make
;;;; major changes to the block-level control flow and don't use flow
;;;; analysis. These optimizations can mostly be classified as
;;;; "meta-evaluation", but there is a sizable top-down component as
;;;; well.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

;;;; interface for obtaining results of constant folding

;;; Return true for an LVAR whose sole use is a reference to a
;;; constant leaf.
(defun constant-lvar-p (lvar)
  (declare (type lvar lvar))
  (let* ((type (lvar-type lvar))
         (principal-lvar (principal-lvar lvar))
         (principal-use (lvar-uses principal-lvar))
         leaf)
    (or (and (ref-p principal-use)
             (constant-p (setf leaf (ref-leaf principal-use)))
             ;; Complex arrays get turned into simple arrays when compiling to a fasl.
             (not (typep (constant-value leaf) '(and array (not simple-array))))
             ;; LEAF may be a CONSTANT behind a cast that will
             ;; later turn out to be of the wrong type.
             ;; And ir1-transforms suffer from this because
             ;; they expect LVAR-VALUE to be of a restricted type.
             (or (ctypep (constant-value leaf) type)
                 ;; Don't return T for type-singleton-p, it may still mismatch.
                 (return-from constant-lvar-p)))
        ;; check for EQL types and singleton numeric types
        (values (type-singleton-p type)))))

(defun node-constant (node &optional ignore-types)
  (when node
    (let ((type (node-derived-type node))
          seen)
      (labels ((process-ref (ref)
                 (when (ref-p ref)
                   (let (leaf)
                     (cond ((constant-p (setf leaf (ref-leaf ref)))
                            (when (or ignore-types
                                      (ctypep (constant-value leaf) (single-value-type type)))
                              (values leaf ref)))
                           ((memq ref seen)
                            nil)
                           (t
                            (push ref seen)
                            (process-lvar (lambda-var-ref-lvar ref)))))))
               (process-lvar (lvar)
                 (when lvar
                   (process-ref (lvar-uses (principal-lvar lvar)))))
               (process-node (node)
                 (cond ((cast-p node)
                        (process-lvar (cast-value node)))
                       ((ref-p node)
                        (process-ref node)))))
        (process-node node)))))

(defun lvar-constant (lvar &optional ignore-types)
  (declare (type lvar lvar))
  (let ((type (lvar-type lvar))
        seen)
    (labels ((process-lvar (lvar)
               (when lvar
                 (let* ((principal-lvar (principal-lvar lvar))
                        (principal-use (lvar-uses principal-lvar))
                        leaf)
                   (when (ref-p principal-use)
                     (cond ((constant-p (setf leaf (ref-leaf principal-use)))
                            (when (or ignore-types
                                      (ctypep (constant-value leaf) type))
                              (values leaf principal-use)))
                           ((memq lvar seen)
                            nil)
                           (t
                            (push lvar seen)
                            (process-lvar (lambda-var-ref-lvar principal-use)))))))))
      (process-lvar lvar))))

(defun constant-node-p (node)
  (let* ((type (node-derived-type node))
         leaf)
    (if (and (ref-p node)
             (constant-p (setf leaf (ref-leaf node)))
             ;; Complex arrays get turned into simple arrays when compiling to a fasl.
             (not (typep (constant-value leaf) '(and array (not simple-array)))))
        (values t (constant-value leaf))
        ;; check for EQL types and singleton numeric types
        (type-singleton-p type))))

(defun constant-lvar-ignore-types-p (lvar &optional (singleton-types t))
  (declare (type lvar lvar))
  (or (let ((constant (lvar-constant lvar t)))
        (and constant
             ;; non-simple arrays will become simple when saving to a fasl.
             (not (typep (constant-value constant) '(and array (not simple-array))))))
      ;; check for EQL types and singleton numeric types
      (and singleton-types
           (values (type-singleton-p (lvar-type lvar))))))

;;; Are all the uses constant?
(defun constant-lvar-uses-p (lvar)
  (declare (type lvar lvar))
  (let* ((type (lvar-type lvar))
         (principal-lvar (principal-lvar lvar))
         (uses (lvar-uses principal-lvar))
         leaf)
    (when (consp uses)
      (loop for use in uses
            always
            (and (ref-p use)
                 (constant-p (setf leaf (ref-leaf use)))
                 ;; LEAF may be a CONSTANT behind a cast that will
                 ;; later turn out to be of the wrong type.
                 ;; And ir1-transforms suffer from this because
                 ;; they expect LVAR-VALUE to be of a restricted type.
                 (or (not (lvar-reoptimize principal-lvar))
                     (ctypep (constant-value leaf) type)))))))

;;; Return the constant value for an LVAR whose only use is a constant
;;; node.
(defun lvar-value (lvar &optional ignore-types)
  (declare (type lvar lvar))
  (let ((constant (lvar-constant lvar ignore-types)))
    (if constant
        (values (constant-value constant) constant)
        (multiple-value-bind (constantp value) (type-singleton-p (lvar-type lvar))
          (unless constantp
            (error "~S used on non-constant LVAR ~S" 'lvar-value lvar))
          (values value (find-constant value))))))

(declaim (inline lvar-value-is))
(defun lvar-value-is (lvar value)
  (and (constant-lvar-p lvar) (eql (lvar-value lvar) value)))

(defun lvar-value-equal (lvar value)
  (and (constant-lvar-p lvar)
       (equal (lvar-value lvar) value)))

;;; Return true if ARG is NIL, or is a constant-lvar whose
;;; value is NIL, false otherwise.
(defun unsupplied-or-nil (arg)
  (declare (type (or lvar null) arg))
  (or (not arg) (lvar-value-is arg nil)))

(defun lvar-uses-values (lvar)
  (declare (type lvar lvar))
  (let ((uses (principal-lvar-use lvar)))
    (loop for use in uses
          for leaf = (ref-leaf use)
          collect (constant-value leaf))))

(declaim (inline constant-ref-p))
(defun constant-ref-p (ref)
  (and (ref-p ref)
       (constant-p (ref-leaf ref))))

;;;; interface for obtaining results of type inference

;;; Our best guess for the type of this lvar's value. Note that this
;;; may be VALUES or FUNCTION type, which cannot be passed as an
;;; argument to the normal type operations. See LVAR-TYPE.
;;;
;;; The result value is cached in the LVAR-%DERIVED-TYPE slot. If the
;;; slot is true, just return that value, otherwise recompute and
;;; stash the value there.

;;; Above comment describes (defun lvar-derived-type ...)

(defmacro lvar-type-using (lvar accessor)
  `(let ((uses (lvar-uses ,lvar)))
     (cond ((null uses) *empty-type*)
           ((listp uses)
            (do ((res (,accessor (first uses))
                      (values-type-union (,accessor (first current))
                                         res))
                 (current (rest uses) (rest current)))
                ((or (null current) (eq res *wild-type*))
                 res)))
           (t
            (,accessor uses)))))

(defun %lvar-derived-type (lvar)
  (lvar-type-using lvar node-derived-type))

;;; Return the derived type for LVAR's first value. This is guaranteed
;;; not to be a VALUES or FUNCTION type.
(defun lvar-type (lvar)
  (declare (type lvar lvar) (values ctype &optional))
  (single-value-type (lvar-derived-type lvar)))

;;; LVAR-CONSERVATIVE-TYPE
;;;
;;; Certain types refer to the contents of an object, which can
;;; change without type derivation noticing: CONS types and ARRAY
;;; types suffer from this:
;;;
;;;  (let ((x (the (cons fixnum fixnum) (cons a b))))
;;;     (setf (car x) c)
;;;     (+ (car x) (cdr x)))
;;;
;;; Python doesn't realize that the SETF CAR can change the type of X -- so we
;;; cannot use LVAR-TYPE which gets the derived results. Worse, still, instead
;;; of (SETF CAR) we might have a call to a user-defined function FOO which
;;; does the same -- so there is no way to use the derived information in
;;; general.
;;;
;;; So, the conservative option is to use the derived type if the leaf
;;; has only a single ref -- in which case there cannot be a prior
;;; call that mutates it. Otherwise we punt to the most general type
;;; we know to be correct for sure.
(defun lvar-conservative-type (lvar)
  (let ((derived-type (lvar-type lvar))
        (t-type *universal-type*))
    ;; Recompute using NODE-CONSERVATIVE-TYPE instead of derived type if
    ;; necessary -- picking off some easy cases up front.
    (cond ((or (eq derived-type t-type)
               ;; Can't use CSUBTYPEP!
               (type= derived-type (specifier-type 'list))
               (type= derived-type (specifier-type 'null)))
           derived-type)
          ((and (cons-type-p derived-type)
                (eq t-type (cons-type-car-type derived-type))
                (eq t-type (cons-type-cdr-type derived-type)))
           derived-type)
          ((and (array-type-p derived-type)
                (or (not (array-type-complexp derived-type))
                    (let ((dimensions (array-type-dimensions derived-type)))
                      (or (eq '* dimensions)
                          (every (lambda (dim) (eq '* dim)) dimensions)))))
           derived-type)
          ((type-needs-conservation-p derived-type)
           (single-value-type (lvar-type-using lvar node-conservative-type)))
          (t
           derived-type))))

(defun node-conservative-type (node)
  (when (cast-p node)
    (setf node (principal-lvar-use (cast-value node))))
  (flet ((node-type (node)
           (let* ((derived-values-type (node-derived-type node))
                  (derived-type (single-value-type derived-values-type)))
             (if (ref-p node)
                 (let ((leaf (ref-leaf node)))
                   (if (and (basic-var-p leaf)
                            (cdr (leaf-refs leaf)))
                       (coerce-to-values (conservative-type derived-type))
                       derived-values-type))
                 derived-values-type))))
    (if (listp node)
        (reduce #'values-type-union node :key #'node-type)
        (node-type node))))

(defun conservative-type (type)
  (cond ((or (eq type *universal-type*)
             (eq type (specifier-type 'list))
             (eq type (specifier-type 'null)))
         type)
        ((cons-type-p type)
         (specifier-type 'cons))
        ((array-type-p type)
         (if (array-type-complexp type)
             (make-array-type
              ;; ADJUST-ARRAY may change dimensions, but rank stays same.
              (let ((old (array-type-dimensions type)))
                (if (eq '* old)
                    old
                    (mapcar (constantly '*) old)))
              ;; Complexity cannot change.
              :complexp (array-type-complexp type)
              ;; Element type cannot change.
              :element-type (array-type-element-type type)
              :specialized-element-type (array-type-specialized-element-type type))
             ;; Simple arrays cannot change at all.
             type))
        ((union-type-p type)
         ;; Conservative union type is an union of conservative types.
         (let ((res *empty-type*))
           (dolist (part (union-type-types type) res)
             (setf res (type-union res (conservative-type part))))))
        (t
         ;; Catch-all.
         ;;
         ;; If the type contains some CONS types, the conservative type contains all
         ;; of them.
         (when (types-equal-or-intersect type (specifier-type 'cons))
           (setf type (type-union type (specifier-type 'cons))))
         ;; Similarly for non-simple arrays -- it should be possible to preserve
         ;; more information here, but really...
         (let ((non-simple-arrays (specifier-type '(and array (not simple-array)))))
           (when (types-equal-or-intersect type non-simple-arrays)
             (setf type (type-union type non-simple-arrays))))
         type)))

(defun type-needs-conservation-p (type)
  (cond ((eq type *universal-type*)
         ;; Excluding T is necessary, because we do want type derivation to
         ;; be able to narrow it down in case someone (most like a macro-expansion...)
         ;; actually declares something as having type T.
         nil)
        ((or (cons-type-p type) (and (array-type-p type) (array-type-complexp type)))
         ;; Covered by the next case as well, but this is a quick test.
         t)
        ((types-equal-or-intersect type (specifier-type '(or cons (and array (not simple-array)))))
         t)))

;;;; interface routines used by optimizers

;;; This function is called by optimizers to indicate that something
;;; interesting has happened to the value of LVAR. Optimizers must
;;; make sure that they don't call for reoptimization when nothing has
;;; happened, since optimization will fail to terminate.
;;;
;;; We clear any cached type for the lvar and set the reoptimize flags
;;; on everything in sight.
(defun reoptimize-lvar (lvar)
  (declare (type (or lvar null) lvar))
  (when lvar
    (setf (lvar-%derived-type lvar) nil)
    (let ((dest (lvar-dest lvar)))
      (when dest
        (setf (lvar-reoptimize lvar) t)
        (setf (node-reoptimize dest) t)
        (binding* (;; Since this may be called during IR1 conversion,
                   ;; PREV may be missing.
                   (prev (node-prev dest) :exit-if-null)
                   (block (ctran-block prev))
                   (component (block-component block)))
          (when (valued-node-p dest)
            (let ((dest (node-dest dest)))
              (when (and (if-p dest)
                         (node-prev dest))
                (reoptimize-node dest))))
          (setf (block-reoptimize block) t)
          (reoptimize-component component :maybe))
        (dolist (node (lvar-dependent-nodes lvar))
          (cond ((lambda-p node)
                 ;; The optimistic types of its variables depend
                 ;; on LVAR.
                 (unless (functional-kind-eq node deleted zombie)
                   (note-optimistic-pending node)))
                ((or (not (node-p node))
                     (node-deleted node)))
                (t
                 (setf (node-reoptimize node) t)
                 (setf (block-reoptimize (node-block node)) t)
                 (reoptimize-component (node-component node) :maybe)))))))
  (values))

(defun reoptimize-node (node)
  (let* ((block (node-block node))
         (component (block-component block)))
    (setf (node-reoptimize node) t)
    (when (cast-p node)
      (do-uses (node (cast-value node))
        (reoptimize-node node)))
    (reoptimize-component component t)
    (setf (block-reoptimize block) t)))

;;; Annotate NODE to indicate that its result has been proven to be
;;; TYPEP to RTYPE. After IR1 conversion has happened, this is the
;;; only correct way to supply information discovered about a node's
;;; type. If you screw with the NODE-DERIVED-TYPE directly, then
;;; information may be lost and reoptimization may not happen.
;;;
;;; What we do is intersect RTYPE with NODE's DERIVED-TYPE. If the
;;; intersection is different from the old type, then we do a
;;; REOPTIMIZE-LVAR on the NODE-LVAR.
(defun derive-node-type (node rtype &key from-scratch (replace-constant-refs t))
  (declare (type valued-node node) (type ctype rtype))
  (let* ((initial-type (node-derived-type node))
         (node-type (if from-scratch
                        *wild-type*
                        initial-type)))
    (unless (eq initial-type rtype)
      (let ((int (values-type-intersection node-type rtype))
            (lvar (node-lvar node)))
        ;; Don't use type/=, it will return NIL on unknown types.
        ;; Instead of checking the second value just negate TYPE=
        (unless (type= initial-type int)
          ;; (when (and (eq int *empty-type*)
          ;;            (neq rtype *empty-type*))
          ;;   (break "~a ^ ~a" node-type rtype))
          ;; This assertion is easily legitimately violated by
          ;; transforms.
          #+(or)
          (when (and *check-consistency*
                     (eq int *empty-type*)
                     (not (eq rtype *empty-type*)))
            (aver (not from-scratch))
            (let ((*compiler-error-context* node))
              (compiler-warn
               "New inferred type ~S conflicts with old type:~
                ~%  ~S~%*** possible internal error? Please report this."
               (type-specifier rtype) (type-specifier node-type))))
          (setf (node-derived-type node) int)
          ;; If the new type consists of only one object, replace the
          ;; node with a constant reference.
          (when (and (ref-p node)
                     (lambda-var-p (ref-leaf node))
                     replace-constant-refs)
            (let ((type (single-value-type int)))
              (when (and (member-type-p type)
                         (eql (member-type-size type) 1)
                         (not (preserve-single-use-debug-var-p node (ref-leaf node))))
                (change-ref-leaf node (find-constant
                                       (first (member-type-members type)))))))
          (reoptimize-lvar lvar)
          int)))))

(defun type-asserted-p (lvar type)
  (or (values-subtypep (lvar-derived-type lvar) type)
      ;; Just doing values-subtypep is not enough since it may be an
      ;; intersection of types. Need to see if there's a cast that
      ;; actually checks that particular type.
      (do-uses (node lvar t)
        (unless (values-subtypep
                 (if (cast-p node)
                     (coerce-to-values (cast-asserted-type node))
                     (node-derived-type node))
                 type)
          (return)))))

;;; This is similar to DERIVE-NODE-TYPE, but asserts that it is an
;;; error for LVAR's value not to be TYPEP to TYPE. We implement it
;;; splitting off DEST a new CAST node; old LVAR will deliver values
;;; to CAST. If we improve the assertion, we set TYPE-CHECK to
;;; guarantee that the new assertion will be checked.
(defun assert-lvar-type (lvar type policy &optional context not-asserted)
  (declare (type lvar lvar) (type ctype type))
  (when (or not-asserted
            (not (type-asserted-p lvar type)))
    (let ((internal-lvar (make-lvar))
          (dest (lvar-dest lvar)))
      (substitute-lvar internal-lvar lvar)
      (let ((cast (insert-cast-before dest lvar type policy
                                      context)))
        (use-lvar cast internal-lvar)
        (maybe-terminate-block cast nil)
        cast))))

(defun assert-node-type (node type policy &optional context not-asserted)
  (declare (type node node) (type ctype type))
  (let ((lvar (node-lvar node)))
    (when (or not-asserted
              (not (type-asserted-p lvar type)))
      (let ((new-lvar (make-lvar)))
        (%delete-lvar-use node)
        (use-lvar node new-lvar)
        (let ((cast (insert-cast-after node new-lvar type policy
                                       context)))
          (use-lvar cast lvar)
          cast)))))


;;;; IR1-OPTIMIZE

(declaim (start-block ir1-optimize ir1-optimize-last-effort
                      flush-dead-code))

;;; Do one forward pass over COMPONENT, deleting unreachable blocks
;;; and doing IR1 optimizations. We can ignore all blocks that don't
;;; have the REOPTIMIZE flag set. If COMPONENT-REOPTIMIZE is true when
;;; we are done, then another iteration would be beneficial.
(defun ir1-optimize (component fastp)
  (declare (type component component))
  (loop with block = (block-next (component-head component))
        with tail = (component-tail component)
        for last-block = block
        until (eq block tail)
        do (cond
             ((not (block-type-check block)))
             ;; We delete blocks when there is either no predecessor or the
             ;; block is in a lambda that has been deleted. These blocks
             ;; would eventually be deleted by DFO recomputation, but doing
             ;; it here immediately makes the effect available to IR1
             ;; optimization.
             ((or (block-delete-p block)
                  (null (block-pred block)))
              (delete-block-lazily block)
              (setq block (clean-component component block)))
             ((functional-kind-eq (block-home-lambda block) deleted)
              ;; Preserve the BLOCK-SUCC invariant that almost every block has
              ;; one successor (and a block with DELETE-P set is an acceptable
              ;; exception).
              (mark-for-deletion block)
              (setq block (clean-component component block)))
             (t
              (loop
                 (let ((succ (block-succ block)))
                   (unless (singleton-p succ)
                     (return)))

                 (let ((last (block-last block)))
                   (typecase last
                     (cif
                      (flush-dest (if-test last))
                      (when (unlink-node last)
                        (return)))
                     (jump-table
                      (flush-dest (jump-table-index last))
                      (when (unlink-node last)
                        (return)))
                     (exit
                      (when (maybe-delete-exit last)
                        (return)))))

                 (unless (join-successor-if-possible block)
                   (return)))
              (remove-equivalent-blocks block)
              (when (and (block-reoptimize block) (block-component block))
                (aver (not (block-delete-p block)))
                (cond (fastp
                       (ir1-optimize-block-fast block))
                      (t
                       (ir1-optimize-block block)
                       ;; Force any preceding IFs to get reoptimized, since
                       ;; some optimizations depend on the shape of the
                       ;; consequent blocks, not just IF-TEST.
                       (when (block-reoptimize block)
                         (loop for pred in (block-pred block)
                               for last = (block-last pred)
                               when (and (block-type-check pred)
                                         (if-p last))
                               do (reoptimize-node last))))))

              (cond ((and (block-delete-p block) (block-component block))
                     (setq block (clean-component component block)))
                    ((and (block-flush-p block) (block-component block))
                     (flush-dead-code block)))))
        do (when (eq block last-block)
             (setq block (block-next block))))

  (values))

(defun ir1-optimize-last-effort (component)
  (declare (type component component))
  (loop while (shiftf (component-reoptimize component) nil)
        do
        (do-blocks (block component)
          (when (and (block-reoptimize block)
                     (block-type-check block))
            (ir1-optimize-block-fast block)))))

(defun ir1-optimize-block-fast (block)
  (declare (type cblock block))
  (setf (block-reoptimize block) nil)
  (do-nodes (node nil block :restart-p t)
    (when (node-reoptimize node)
      (setf (node-reoptimize node) nil)
      (typecase node
        (combination
         (ir1-optimize-combination-fast node))
        (mv-combination
         (when (eq (basic-combination-kind node) :local)
           (ir1-optimize-mv-combination node)))
        (cif
         ;; Don't want comparisons of constants against constants
         ;; from reaching the VOPs.
         (ir1-optimize-if node t))
        (cast
         ;; Simply clearing node-reoptimize will stop cast-type-check
         ;; from working.
         (when (and (cast-%type-check node)
                    (values-subtypep (lvar-derived-type (cast-value node))
                                     (cast-type-to-check node)))
           (setf (cast-%type-check node) nil)))))))

;;; Only handle constant folding, some VOPs do not work
;;; on constants.
(defun ir1-optimize-combination-fast (node)
  (let ((args (basic-combination-args node))
        (info (basic-combination-fun-info node))
        (kind (basic-combination-kind node)))
    (case kind
      (:known
       (cond ((constant-fold-call node))
             ((and (ir1-attributep (fun-info-attributes info) commutative)
                   (= (length args) 2)
                   (constant-lvar-p (first args))
                   (not (constant-lvar-p (second args))))
              (setf (basic-combination-args node) (nreverse args)))))
      (:full
       ;; Probably, this can only come from CUT-TO-WIDTH
       ;; otherwise normal ir1-convert would've called recognize-known-call.
       (recognize-known-call node nil nil nil)))))

;;; Loop over the nodes in BLOCK, acting on (and clearing) REOPTIMIZE
;;; flags.
;;;
;;; Note that although they are cleared here, REOPTIMIZE flags might
;;; still be set upon return from this function, meaning that further
;;; optimization is wanted (as a consequence of optimizations we did).
(defun ir1-optimize-block (block)
  (declare (type cblock block))
  ;; We clear the node and block REOPTIMIZE flags before doing the
  ;; optimization, not after. This ensures that the node or block will
  ;; be reoptimized if necessary.
  (setf (block-reoptimize block) nil)
  (do-nodes (node nil block :restart-p t)
    (when (node-reoptimize node)
      ;; As above, we clear the node REOPTIMIZE flag before optimizing.
      (setf (node-reoptimize node) nil)
      (typecase node
        (ref)
        (combination
         ;; With a COMBINATION, we call PROPAGATE-FUN-CHANGE whenever
         ;; the function changes, and call IR1-OPTIMIZE-COMBINATION if
         ;; any argument changes.
         (ir1-optimize-combination node))
        (cif
         (ir1-optimize-if node))
        (creturn
         ;; KLUDGE: We leave the NODE-OPTIMIZE flag set going into
         ;; IR1-OPTIMIZE-RETURN, since IR1-OPTIMIZE-RETURN wants to
         ;; clear the flag itself. -- WHN 2002-02-02, quoting original
         ;; CMUCL comments
         (setf (node-reoptimize node) t)
         (ir1-optimize-return node))
        (mv-combination
         (ir1-optimize-mv-combination node))
        (exit
         ;; With an EXIT, we derive the node's type from the VALUE's
         ;; type.
         (let ((value (exit-value node)))
           (when value
             (derive-node-type node (if (lvar-single-value-p (node-lvar node))
                                        (lvar-type value)
                                        (lvar-derived-type value))))))
        (cset
         (ir1-optimize-set node))
        (cast
         (ir1-optimize-cast node)))))

  (values))

;;; Delete any nodes in BLOCK whose value is unused and which have no
;;; side effects. We can delete sets of lexical variables when the set
;;; variable has no references.
(defun flush-dead-code (block)
  (declare (type cblock block))
  (setf (block-flush-p block) nil)
  (do-nodes-backwards (node lvar block :restart-p t)
    (if lvar
        (do-uses (other-node lvar)
          (when (and (neq node other-node)
                     (eq block (node-block other-node)))
            ;; This must be a preceding node and the current node will
            ;; overwrite the value, unlink the lvar and the node will
            ;; get a chance to be deleted on one of the next iterations
            (delete-lvar-use other-node)))
        (typecase node
          (ref
           (when (flushable-reference-p node)
             (delete-ref node)
             (unlink-node node)))
          (combination
           (when (and (not (node-tail-p node))
                      (flushable-combination-p node))
             (flush-combination node)))
          (mv-combination
           (when (eq (basic-combination-kind node) :local)
             (let ((fun (combination-lambda node)))
               (when (dolist (var (lambda-vars fun) t)
                       (when (or (leaf-refs var)
                                 (lambda-var-sets var))
                         (return nil)))
                 (mapc #'flush-dest (basic-combination-args node))
                 (delete-let fun)))))
          (exit
           (let ((value (exit-value node)))
             (when value
               (flush-dest value)
               (setf (exit-value node) nil))))
          (cset
           (let ((var (set-var node)))
             (when (and (lambda-var-p var)
                        (null (leaf-refs var)))
               (flush-dest (set-value node))
               (setf (basic-var-sets var)
                     (delq1 node (basic-var-sets var)))
               (unlink-node node))))
          (cast
           (unless (cast-type-check node)
             (flush-dest (cast-value node))
             (unlink-node node)))))))

(declaim (end-block))


;;;; local call return type propagation

;;; This function is called on RETURN nodes that have their REOPTIMIZE
;;; flag set. It iterates over the uses of the RESULT, looking for
;;; interesting stuff to update the TAIL-SET. If a use isn't a local
;;; call, then we union its type together with the types of other such
;;; uses. We assign to the RETURN-RESULT-TYPE the intersection of this
;;; type with the RESULT's asserted type. We can make this
;;; intersection now (potentially before type checking) because this
;;; assertion on the result will eventually be checked (if
;;; appropriate.)
;;;
;;; We call MAYBE-CONVERT-TAIL-LOCAL-CALL on each local non-MV
;;; combination, which may change the successor of the call to be the
;;; called function, and if so, checks if the call can become an
;;; assignment. If we convert to an assignment, we abort, since the
;;; RETURN has been deleted.
(defun find-result-type (node)
  (declare (type creturn node))
  (let ((result (return-result node)))
    (collect ((use-union *empty-type* values-type-union))
      (do-uses (use result)
        (let ((use-home (node-home-lambda use)))
          (cond ((or (functional-kind-eq use-home deleted)
                     (block-delete-p (node-block use))))
                ((cast-p use)
                 ;; Intersect in cast types.
                 (labels ((recurse (cast)
                            (let ((value (cast-value cast))
                                  (type *empty-type*))
                              (pushnew node (lvar-dependent-nodes value) :test #'eq)
                              (do-uses (use value)
                                (unless (or (node-deleted use)
                                            (and (basic-combination-p use)
                                                 (eq (basic-combination-kind use) :local)
                                                 (eq (lambda-tail-set (combination-lambda use))
                                                     (lambda-tail-set use-home))))
                                  (setf type (values-type-union
                                              type
                                              (if (cast-p use)
                                                  (recurse use)
                                                  (node-derived-type use))))))
                              (values-type-intersection type (node-derived-type cast)))))
                   (use-union (recurse use))))
                ((not (and (basic-combination-p use)
                           (eq (basic-combination-kind use) :local)))
                 (use-union (node-derived-type use)))
                ((or (functional-kind-eq (combination-lambda use) deleted)
                     (block-delete-p (lambda-block (combination-lambda use)))))
                (t
                 (aver (eq (lambda-tail-set use-home)
                           (lambda-tail-set (combination-lambda use))))
                 (when (combination-p use)
                   (when (nth-value 1 (maybe-convert-tail-local-call use))
                     (return-from find-result-type t)))))))
      (let ((int
             ;; (values-type-intersection
             ;; (continuation-asserted-type result) ; FIXME -- APD, 2002-01-26
             (use-union)
              ;; )
              ))
        (setf (return-result-type node) int))))
  nil)

;;; Do stuff to realize that something has changed about the value
;;; delivered to a return node. Since we consider the return values of
;;; all functions in the tail set to be equivalent, this amounts to
;;; bringing the entire tail set up to date. We iterate over the
;;; returns for all the functions in the tail set, reanalyzing them
;;; all (not treating NODE specially.)
;;;
;;; When we are done, we check whether the new type is different from
;;; the old TAIL-SET-TYPE. If so, we set the type and also reoptimize
;;; all the lvars for references to functions in the tail set. This
;;; will cause IR1-OPTIMIZE-COMBINATION to derive the new type as the
;;; results of the calls.
(defun ir1-optimize-return (node)
  (declare (type creturn node))
  (let ((lambda (return-lambda node))
        single-value-p)
    (when (and
           (singleton-p (tail-set-funs (lambda-tail-set lambda)))
           (dolist (ref (leaf-refs lambda)
                        (leaf-refs lambda))
             (let* ((lvar (node-lvar ref))
                    (combination (and lvar
                                      (lvar-dest lvar))))
               (unless (and (combination-p combination)
                            (eq (combination-kind combination) :local)
                            (eq (combination-fun combination) lvar)
                            (not (or (and (node-lvar combination)
                                          (not (setf single-value-p
                                                     (lvar-single-value-p (node-lvar combination)))))
                                     (node-tail-p combination))))
                 (return)))))
      ;; Delete the uses if the result is not used anywhere
      (let* ((lvar (return-result node))
             (combination (lvar-uses lvar)))
        (labels ((erase-types (type)
                   (dolist (ref (leaf-refs lambda))
                     (let ((combination (node-dest ref)))
                       (replace-node-type ref (values-specifier-type '(values function &optional)))
                       (setf (node-derived-type combination) type)
                       (principal-lvar-single-valuify (node-lvar combination))
                       (reoptimize-lvar (node-lvar combination))))
                   (let ((tail-set (lambda-tail-set lambda)))
                     (setf (return-result-type node) type
                           (tail-set-type tail-set) type
                           ;; What the functions return has changed
                           ;; from what this bound was found for.
                           (tail-set-recursive-type tail-set) nil))
                   (do-uses (use lvar)
                     (reoptimize-node use))
                   (let ((defined-fun (and (functional-inline-expanded lambda)
                                           (gethash (leaf-%source-name lambda)
                                                    (free-funs *ir1-namespace*)))))
                     (when (defined-fun-p defined-fun)
                       (setf (defined-fun-functional defined-fun) nil)))))
          (cond ((do-uses (node lvar)
                   (typecase node
                     (combination
                      ;; Don't unlink non flushable combinations
                      ;; because they can be tail called.
                      (unless (flushable-combination-p node)
                        (return t))))))
                (single-value-p
                 (unless (type-single-value-p (lvar-derived-type lvar))
                   (filter-lvar lvar (lambda (x) `(values ,x)))
                   (erase-types (make-single-value-type (lvar-type lvar)))
                   (return-from ir1-optimize-return)))
                ((not (and (combination-p combination)
                           (lvar-fun-is (combination-fun combination) '(values))
                           (null (combination-args combination))))
                 (let ((ctran (make-ctran))
                       (new-lvar (make-lvar node)))
                   (setf (ctran-next (node-prev node)) nil)
                   (flush-dest lvar)
                   (with-ir1-environment-from-node node
                     (ir1-convert (node-prev node) ctran new-lvar '(values)))
                   (setf (return-result node) new-lvar)
                   (link-node-to-previous-ctran node ctran)
                   (erase-types *wild-type*)
                   (return-from ir1-optimize-return)))))))
    (tagbody
     :restart
       (let* ((tails (lambda-tail-set lambda))
              (funs (tail-set-funs tails)))
         (collect ((res *empty-type* values-type-union))
           (dolist (fun funs)
             (let ((return (lambda-return fun)))
               (when return
                 (when (node-reoptimize return)
                   (setf (node-reoptimize return) nil)
                   (when (find-result-type return)
                     (go :restart)))
                 (res (return-result-type return)))))
           (update-tail-set-type tails (res)))))))

;;; Set the return type of all functions in TAIL-SET, as well as the
;;; type of their references.
(defun update-tail-set-type (tail-set type)
  (let ((bound (tail-set-recursive-type tail-set)))
    (when bound
      (setf type (values-type-intersection type bound))
      ;; Weaken numeric types here, so that iterated solving doesn't
      ;; accumulate unhelpful numeric types that have many excluded
      ;; points.
      (when (type-single-value-p type)
        (setf type (values-type-intersection
                    bound
                    (make-single-value-type
                     (weaken-numeric-union-type (single-value-type type))))))))
  (unless (type= type (tail-set-type tail-set))
    (setf (tail-set-type tail-set) type)
    (dolist (fun (tail-set-funs tail-set))
      (let* ((entry-type (fun-type-change-return (leaf-type fun) type))
             (ref-type (make-single-value-type entry-type)))
        (setf (leaf-type fun) entry-type)
        (dolist (ref (leaf-refs fun))
          (setf (node-derived-type ref) ref-type)
          (reoptimize-lvar (node-lvar ref)))))))

;;;; IF optimization

(declaim (start-block ir1-optimize-if kill-if-branch-1))

;;; Make the 0 branch go directly to 2
;;; (if (> (if x (length x) 0) 10)
;;;     1
;;;     2)
(defun bypass-if (if test block)
  (let ((combination (lvar-uses test)))
    (when (and (combination-p combination)
               (eq (combination-kind combination) :known))
      (let ((info (combination-fun-info combination)))
        (when (and info
                   (flushable-combination-p combination)
                   (skip-nodes-before-node-p block combination)
                   (immediately-used-p test combination))
          (loop for arg in (combination-args combination)
                for uses = (lvar-uses arg)
                for type = (lvar-type arg)
                when (consp uses)
                do
                (loop for use in uses
                      when (eq (next-block use) block)
                      do (let ((node-type (single-value-type (node-derived-type use))))
                           (when (type/= type node-type)
                             (let ((types (loop for arg2 in (combination-args combination)
                                                collect (if (eq arg arg2)
                                                            node-type
                                                            (lvar-type arg2)))))
                               (let ((derived (combination-derive-type-for-arg-types combination types)))
                                 (cond ((not derived))
                                       ((eq (setf derived (single-value-type derived))
                                            (specifier-type 'null))
                                        (change-block-successor (node-block use) block (if-alternative if))
                                        (delete-lvar-use use))
                                       ((not (types-equal-or-intersect derived (specifier-type 'null)))
                                        (change-block-successor (node-block use) block (if-consequent if))
                                        (delete-lvar-use use))))))))))))))

;;; (if boolean t nil)
(defun unwrap-boolean-if (test con alt)
  ;; This is similar to UNWRAP-PREDICATES
  (when (and (eq (lvar-type test) (specifier-type 'boolean))
             (equal (block-succ alt) (block-succ con))
             (let ((uses (lvar-uses test)))
               (and (atom uses) ;; leave  (if (if x t nil) t nil) for duplicate-if-if-1
                    (not (and (combination-p uses)
                              (let ((info (combination-fun-info uses)))
                                (and info
                                     (ir1-attributep (fun-info-attributes info) predicate))))))))
    (let ((ref-con (next-node con :type :ref :single-predecessor t))
          ref-alt
          tail-merge
          new-lvar)
      (when (and
             ref-con
             (setf ref-alt (next-node alt :type :ref :single-predecessor t))
             (setf new-lvar (node-lvar ref-con))
             (eq new-lvar (node-lvar ref-alt))
             (and (constant-p (ref-leaf ref-con))
                  (eq (constant-value (ref-leaf ref-con)) t))
             (and (constant-p (ref-leaf ref-alt))
                  (eq (constant-value (ref-leaf ref-alt)) nil))
             (lvar-almost-immediately-used-p test :flushable t))
        (when (return-p (lvar-dest new-lvar))
          (do-uses (use test)
            (when (and (basic-combination-p use)
                       (not (node-to-be-deleted-p use))
                       (eq (basic-combination-kind use) :local))
              (push use tail-merge))))
        (substitute-lvar-uses new-lvar test nil)
        (delete-lvar-use ref-con)
        (delete-lvar-use ref-alt)
        (dolist (use tail-merge)
          (merge-tail-sets use))))))

;;; Check whether the predicate is known to be true or false,
;;; deleting the IF node in favor of the appropriate branch when this
;;; is the case.
;;; Similarly, when both branches are equivalent, branch directly to either
;;; of them.
;;; Also, if the test has multiple uses, replicate the node when possible...
;;; in fact, splice in direct jumps to the right branch if possible.
(defun ir1-optimize-if (node &optional fast)
  (declare (type cif node))
  (let* ((test (if-test node))
         (block (node-block node))
         (type (lvar-type test))
         (consequent  (if-consequent  node))
         (alternative (if-alternative node))
         (victim
           (cond ((constant-lvar-p test)
                  (if (lvar-value test) alternative consequent))
                 ((not (types-equal-or-intersect type (specifier-type 'null)))
                  alternative)
                 ((type= type (specifier-type 'null))
                  consequent)
                 ((eq consequent alternative)
                  alternative)
                 ((unless fast
                    (unwrap-boolean-if test consequent alternative))
                  (return-from ir1-optimize-if))
                 ((and (not fast)
                       (or
                        (blocks-equivalent-p alternative consequent)
                        (if-test-redundant-p test consequent alternative)))
                  ;; Even if the references are the same they can have
                  ;; different derived types based on the TEST
                  ;; Don't lose the second type when killing it.
                  (let ((consequent-ref (block-start-node consequent)))
                    (derive-node-type consequent-ref
                                      (values-type-union
                                       (node-derived-type consequent-ref)
                                       (node-derived-type (block-start-node alternative)))
                                      :from-scratch t))
                  ;; Avoid code deletion notes
                  (setf (ctran-source-path (block-start alternative)) nil)
                  alternative))))
    (cond (victim
           (kill-if-branch-1 node test block victim))
          ((not fast)
           (bypass-if node test block)
           (tension-if-if-1 node test block)
           (duplicate-if-if-1 node test block)))))

;; When we know that we only have a single successor, kill the victim
;; ... unless the victim and the remaining successor are the same.
(defun kill-if-branch-1 (node test block victim)
  (declare (type cif node))
  (flush-dest test)
  (when (rest (block-succ block))
    (unlink-blocks block victim))
  (setf (component-reanalyze (node-component node)) t)
  (unlink-node node))

;; When if/if conversion would leave (if ... (if nil ...)) or
;; (if ... (if not-nil ...)), splice the correct successor right
;; in.
(defun tension-if-if-1 (node test block)
  (cond ((and (eq (block-start-node block) node)
              (listp (lvar-uses test)))
         (do-uses (use test)
           (when (immediately-used-p test use)
             (let* ((type (single-value-type (node-derived-type use)))
                    (target (if (type= type (specifier-type 'null))
                                (if-alternative node)
                                (multiple-value-bind (typep surep)
                                    (ctypep nil type)
                                  (and (not typep) surep
                                       (if-consequent node))))))
               (when target
                 (let ((pred (node-block use)))
                   (cond ((listp (lvar-uses test))
                          (change-block-successor pred block target)
                          (delete-lvar-use use))
                         (t
                          ;; only one use left. Just kill the now-useless
                          ;; branch to avoid spurious code deletion notes.
                          (aver (rest (block-succ block)))
                          (kill-if-branch-1
                           node test block
                           (if (eql target (if-alternative node))
                               (if-consequent node)
                               (if-alternative node)))
                          (return-from tension-if-if-1)))))))))
        ((ref-p (lvar-uses test))
         ;; TEST goes through a variable that is used by another IF
         ;; e.g. (or (and x y) z)
         (let* ((ref (lvar-uses test))
                (var (ref-leaf ref)))
           (when (and (lambda-var-p var)
                      (not (lambda-var-specvar var))
                      (functional-kind-eq (lambda-var-home var) let)
                      (let-var-immediately-used-p ref var test :flushable t :no-effect t)
                      ;; Rely on constraint propagation to determine
                      ;; that the var with the value of NIL is never
                      ;; used outside of the test itself.
                      ;; Otherwise would need to check if
                      ;; if-consequent is dominating the remaining references
                      (loop with null-type = (specifier-type 'null)
                            for other-ref in (leaf-refs var)
                            for lvar = (node-lvar other-ref)
                            always (or (eq other-ref ref)
                                       (not (types-equal-or-intersect (single-value-type (node-derived-type other-ref))
                                                                      null-type))
                                       (progn
                                         (and lvar
                                              ;; Make sure we get back here after node-derived-type
                                              (pushnew node (lvar-dependent-nodes lvar)
                                                       :test #'eq))
                                         nil))))
             (let* ((lvar (lambda-var-ref-lvar ref))
                    (lambda (lambda-var-home var))
                    (good-lambda-shape (= (length (lambda-vars lambda)) 1)))
               (when (and lvar
                          (listp (lvar-uses lvar)))
                 (do-uses (use lvar)
                   (when (and (immediately-used-p lvar use)
                              (type= (single-value-type (node-derived-type use))
                                     (specifier-type 'null))
                              (eq (block-last (node-block use)) use)
                              (or good-lambda-shape
                                  (setf good-lambda-shape (split-let var lambda))))
                     (let ((block (node-block use)))
                       (change-block-successor block
                                               (car (block-succ block))
                                               (if-alternative node))
                       (delete-lvar-use use)))))))))))

;;; Split the last variable into a separate lambda.
(defun split-let (var original-lambda)
  (let* ((ref (car (leaf-refs original-lambda)))
         (call (and ref
                    (node-lvar ref)
                    (lvar-dest (node-lvar ref))))
         (all-vars (lambda-vars original-lambda)))
    (when (and call
               (eq var (car (last all-vars)))
               (notany #'lambda-var-specvar all-vars))
      (or (= (count-if #'identity (combination-args call)) 1)
          (with-ir1-environment-from-node call
            (let* ((all-args (combination-args call))
                   (penultimate-arg (find-if #'identity all-args
                                             :from-end t
                                             :end (1- (length all-args))))
                   (penultimate (lvar-uses penultimate-arg))
                   (penultimate (if (consp penultimate)
                                    (car penultimate)
                                    penultimate))
                   (next-block (or (node-ends-block penultimate)
                                   (car (block-succ (node-block penultimate)))))
                   (ctran (make-ctran :block-start))
                   (new-block (make-block-key :start ctran
                                              :pred (block-pred next-block)
                                              :succ (list next-block)))
                   (bind (make-bind))
                   (vars (butlast all-vars))
                   (lambda (make-clambda :vars vars
                                        :kind (functional-kind-attributes let)
                                        :bind bind
                                        :home (lambda-home original-lambda)
                                        :%source-name 'split
                                        :%debug-name `(split ,(lambda-%debug-name original-lambda))))
                   (ref (make-ref lambda))
                   (args (butlast all-args)))
              (push lambda (lambda-lets (lambda-home original-lambda)))
              (push ref (lambda-refs lambda))
              (setf (combination-args call) (last all-args))
              (setf (lambda-vars original-lambda) (last all-vars)
                    (lambda-tail-set lambda) (make-tail-set (list lambda)))
              (setf (bind-lambda bind) lambda)
              (loop for var in vars
                    do (setf (lambda-var-home var) lambda))
              (setf (ctran-block ctran) new-block)
              (loop for pred in (block-pred next-block)
                    do (setf (block-succ pred)
                             (list new-block)))
              (setf (block-last new-block) bind)
              (setf (block-pred next-block) (list new-block))
              (add-to-dfo new-block (block-prev next-block))
              (link-node-to-previous-ctran bind ctran)
              (let* ((lambda-lvar (make-lvar))
                     (call (make-combination lambda-lvar)))
                (setf (node-reoptimize call) nil
                      (node-reoptimize ref) nil)
                (use-lvar ref lambda-lvar)
                (setf (lvar-dest lambda-lvar) call)
                (insert-node-before bind call)
                (setf (combination-kind call) :local
                      (combination-args call) args)
                (loop for arg in args
                      when arg
                      do (setf (lvar-dest arg) call))
                (insert-node-before call ref))
              t))))))

;; Finally, duplicate EQ-nil tests
(defun duplicate-if-if-1 (node test block)
  (when (and (eq (block-start-node block) node)
             (listp (lvar-uses test)))
    (do-uses (use test)
      (when (immediately-used-p test use)
        (convert-if-if use node)
        ;; leave the last use as is, instead of replacing
        ;; the (singly-referenced) CIF node with a duplicate.
        (when (not (listp (lvar-uses test))) (return))))))

;;; Create a new copy of an IF node that tests the value of the node
;;; USE. The test must have >1 use, and must be immediately used by
;;; USE. NODE must be the only node in its block (implying that
;;; block-start = if-test).
;;;
;;; This optimization has an effect semantically similar to the
;;; source-to-source transformation:
;;;    (IF (IF A B C) D E) ==>
;;;    (IF A (IF B D E) (IF C D E))
;;;
;;; We clobber the NODE-SOURCE-PATH of both the original and the new
;;; node so that dead code deletion notes will definitely not consider
;;; either node to be part of the original source. One node might
;;; become unreachable, resulting in a spurious note.
(defun convert-if-if (use node)
  (declare (type node use) (type cif node))
  (with-ir1-environment-from-node node
    (let* ((block (node-block node))
           (test (if-test node))
           (cblock (if-consequent node))
           (ablock (if-alternative node))
           (use-block (node-block use))
           (new-ctran (make-ctran))
           (new-lvar (make-lvar))
           (new-node (make-if new-lvar cblock ablock))
           (new-block (ctran-starts-block new-ctran)))
      (link-node-to-previous-ctran new-node new-ctran)
      (setf (lvar-dest new-lvar) new-node)
      (setf (block-last new-block) new-node)

      (unlink-blocks use-block block)
      (%delete-lvar-use use)
      (add-lvar-use use new-lvar)
      (link-blocks use-block new-block)

      (link-blocks new-block cblock)
      (link-blocks new-block ablock)

      (push "<IF Duplication>" (node-source-path node))
      (push "<IF Duplication>" (node-source-path new-node))

      (reoptimize-lvar test)
      (reoptimize-lvar new-lvar)
      (setf (component-reanalyze *current-component*) t)))
  (values))

(declaim (end-block))


;;;; exit IR1 optimization

;;; This function attempts to delete an exit node, returning true if
;;; it deletes the block as a consequence:
;;; -- If the exit is degenerate (has no ENTRY), then we don't do
;;;    anything, since there is nothing to be done.
;;; -- If the exit node and its ENTRY have the same home lambda then
;;;    we know the exit is local, and can delete the exit. We change
;;;    uses of the Exit-Value to be uses of the original lvar,
;;;    then unlink the node. If the exit is to a TR context, then we
;;;    must do MERGE-TAIL-SETS on any local calls which delivered
;;;    their value to this exit.
;;; -- If there is no value (as in a GO), then we skip the value
;;;    semantics.
;;;
;;; This function is also called by environment analysis, since it
;;; wants all exits to be optimized even if normal optimization was
;;; omitted.
(defun maybe-delete-exit (node)
  (declare (type exit node))
  (let ((value (exit-value node))
        (entry (exit-entry node)))
    (when (and entry
               (eq (node-home-lambda node) (node-home-lambda entry)))
      (setf (entry-exits entry) (delq1 node (entry-exits entry)))
      (cond (value
             ;; The number of consumed values is now known, reoptimize the users.
             ;; The VALUES transform in particular benefits from this.
             (let ((type (node-derived-type node)))
               (do-uses (use value)
                 (reoptimize-node use)
                 (derive-node-type use type)))
             (delete-filter node (node-lvar node) value))
            (t
             (unlink-node node))))))


;;;; combination IR1 optimization

(declaim (start-block ir1-optimize-combination maybe-terminate-block
                      validate-call-type recognize-known-call
                      derive-combination-type))

(defun check-important-result (node info)
  (when (and (ir1-attributep (fun-info-attributes info) important-result)
             (or (null (node-lvar node))
                 (null (principal-lvar-end (node-lvar node))))
             ;; A constant might be propagated directly, disconnecting the lvar
             (not (type-singleton-p (single-value-type (node-derived-type node))))
             (neq (combination-info node) :important-result-discarded))
    (when (lvar-fun-is (combination-fun node) '(adjust-array))
      (let ((type (lvar-type (car (combination-args node)))))
        ;; - if the array is simple, then result is important
        ;; - if non-simple, then result is not important
        ;; - if not enough information, then don't warn
        (when (or (not (array-type-p type)) (array-type-complexp type)) ; T or :MAYBE
          (return-from check-important-result))))
    (let ((*compiler-error-context* node))
      (setf (combination-info node) :important-result-discarded)
      (compiler-style-warn
       "The return value of ~A should not be discarded."
       (lvar-fun-name (basic-combination-fun node) t)))))

(defun check-proper-sequences (combination info)
  (when (fun-info-annotation info)
    (map-combination-args-and-types
     (lambda (lvar type lvars annotations)
       (declare (ignore type lvars))
       (when (constant-lvar-p lvar)
         (loop with value = (lvar-value lvar)
               for annotation in annotations
               when (improper-sequence-p annotation value)
               do
               (setf (combination-kind combination) :error)
               (return-from check-proper-sequences))))
     combination :info info)))

(defun derive-combination-type (combination &optional (show *show-transforms-p*))
  (let* ((info (basic-combination-fun-info combination))
         (fun (fun-info-derive-type info)))
    (when fun
      (let ((res (funcall fun combination)))
        (when res
          (when (eq show :derive-type)
            (show-type-derivation combination res))
          (coerce-to-values res))))))

(defun collect-lvar-vars (lvar)
  (declare (type lvar lvar))
  (let ((use (principal-lvar-use lvar)))
    (cond ((ref-p use)
           (let ((leaf (ref-leaf use)))
             (when (lambda-var-p leaf)
               (list leaf))))
          ((combination-p use)
           (mapcan #'collect-lvar-vars (basic-combination-args use)))
          (t nil))))

(defun find-active-let-lambda (node)
  (declare (type node node))
  (let ((home (node-home-lambda node)))
    (loop for env = (node-lexenv node) then (lexenv-parent env)
          while env
          do (let ((l (lexenv-lambda env)))
               (when l
                 (unless (eq (lambda-home l) home)
                   (return nil))
                 (when (functional-kind-eq l let)
                   (return l)))))))

(defun add-variable-to-let-lambda (let-lambda v)
  (declare (type clambda let-lambda)
           (type lambda-var v))
  (setf (lambda-var-home v) let-lambda)
  (setf (lambda-vars let-lambda) (append (lambda-vars let-lambda) (list v)))
  ;; Update the call to the LET lambda
  (let* ((ref (car (leaf-refs let-lambda)))
         (call (and ref
                    (node-lvar ref)
                    (lvar-dest (node-lvar ref)))))
    (when (and call (combination-p call))
      (let ((dummy-lvar (make-lvar)))
        (setf (lvar-dest dummy-lvar) call)
        (setf (basic-combination-args call)
              (append (basic-combination-args call) (list dummy-lvar)))
        (setf (lvar-dest dummy-lvar) call)))))

;; Reuse of SYMBOL-VALUE of a special var would be nice,
;; but SYMBOL-VALUE it is not represented as a call in IR1
(define-load-time-global *elidable-memory-loads*
    '(car cdr %instance-ref %raw-instance-ref/word %raw-instance-ref/signed-word
      sap-ref-16 signed-sap-ref-16 sb-sys::%sap-ref-16-indexed sb-sys::%signed-sap-ref-16-indexed
      sap-ref-32 signed-sap-ref-32 sb-sys::%sap-ref-32-indexed sb-sys::%signed-sap-ref-32-indexed
      sap-ref-64 signed-sap-ref-64 sb-sys::%sap-ref-64-indexed sb-sys::%signed-sap-ref-64-indexed
      sb-alien:deref
      sb-alien:alien-sap))

;;; Look for any node equivalent to MATCH consdering nodes in reverse starting at FROM.
;;; Memory loads from the same object+slot or SAP+offset could be equivalent.
;;; Nothing else can be equivalent (until I enhance this)
(defun find-equivalent-node-backwards (match from)
  (labels ((lvar-equivalent-p (l1 l2)
             (declare (type lvar l1 l2))
             (cond ((eq l1 l2) t)
                   ((and (constant-lvar-p l1) (constant-lvar-p l2))
                    (eql (lvar-value l1) (lvar-value l2)))
                   (t
                    (let ((u1 (principal-lvar-use l1))
                          (u2 (principal-lvar-use l2)))
                      (cond ((and (ref-p u1) (ref-p u2))
                             (eq (ref-leaf u1) (ref-leaf u2)))
                            ((and (combination-p u1) (combination-p u2)
                                  (eq (basic-combination-kind u1) :known)
                                  (eq (basic-combination-kind u2) :known))
                             (combination-equivalent-p u1 u2))
                            (t nil))))))
           (combination-equivalent-p (c1 c2)
             (declare (type combination c1 c2))
             (and (eq (basic-combination-fun-info c1) (basic-combination-fun-info c2))
                  (let ((args1 (basic-combination-args c1))
                        (args2 (basic-combination-args c2)))
                    (and (= (length args1) (length args2))
                         (every #'lvar-equivalent-p args1 args2))))))
    (do ((node from (ctran-use (node-prev node)))) ((null node))
      (when (and (combination-p node)
                 (eq (combination-kind node) :known)
                 (node-lvar node)
                 (combination-equivalent-p node match))
        (return node))
      (typecase node
        ((or cset ref cast combination cif))
        (t
         ;; Return :FAIL to abort quickly. This could choose to fail if a non-flushable
         ;; combination is seen, but for now I'm deferring that soundness check.
         (return-from find-equivalent-node-backwards :fail))))))

;;; Attmpt to find a COMBINATION equivalent to THIS preceding it in node order, the value
;;; of which can be substituted for the call to THIS, actually making the substitution.
;;; Looking backwards at most a few blocks tends to work well enough, and inportantly
;;; limits the work. Scanning only the current block is inadequate as the example
;;; in :LOOP-OVER-DEREF shows. The immediate predecessor is still not enough, because the
;;; predecessor could have been split, leaving a tiny block where the only node is
;;; a trivial operation.
(defun try-reuse-expr-value (this)
  (declare (type combination this))
  (binding*
      ((home-lambda (find-active-let-lambda this) :exit-if-null)
       (lookback 0)
       (c1
        ;; In this block, explicitly go back a node so that FIND-BACKWARDS doesn't consider THIS
        ;; as equivalent to itself. Failing that, try predecessor blocks, but only as long as
        ;; pred is unique since we have no information about nodes that dominate THIS.
        (or (find-equivalent-node-backwards this (ctran-use (node-prev this)))
            (do ((pred (block-pred (node-block this))))
                ((or (> lookback 3) (not (singleton-p pred))))
              (incf lookback)
              (let ((node (block-last (car pred))))
                (when (null node) (return))
                (awhen (find-equivalent-node-backwards this node) (return it))
                (setq pred (block-pred (node-block node))))))
        :exit-if-null)
       (vars ; can't use :exit-if-null here because VARS can be and usually is NIL
        (unless (eq c1 :fail)
          (mapcan #'collect-lvar-vars (basic-combination-args c1)))))
    (when (eq c1 :fail)
      (return-from try-reuse-expr-value nil))
    (labels ((all-flushable (ctran end-node)
               (declare (ctran ctran) (type (or node null) end-node))
               (loop (let ((node (ctran-next ctran)))
                       (cond ((eq node end-node) (return t))
                             ((not (ok-to-flush node)) (return nil))
                             ((and (not end-node) (not (node-next node))) (return t)))
                       (setq ctran (node-next node)))))
             (ok-to-flush (node)
               (cond ((set-p node) (not (member (set-var node) vars)))
                     ((combination-p node) (flushable-combination-p node))
                     ((basic-combination-p node) nil)
                     ((ref-p node)
                      (let ((leaf (ref-leaf node)))
                        (if (and (global-var-p leaf)
                                 (member (global-var-kind leaf) '(:special :global))
                                 (not (always-boundp (leaf-source-name leaf) node))
                                 (policy node (= safety 3)))
                            nil
                            t)))
                     (t t)))) ; anything else the backwards search allowed is ok
      ;; When lookback>0 it's possible for the equivalent node to be the final node
      ;; of its block, in which case its NODE-NEXT is null.
      (let* ((this-block (node-block this))
             (pred (car (block-pred this-block))))
        (unless (if (= lookback 0)
                    (all-flushable (node-next c1) this)
                    (and
                     ;; Check prev block from C1 to its end of block, and current block up to THIS
                     (acond ((node-next c1) (all-flushable it nil)) (t t))
                     (all-flushable (block-start this-block) this)
                     ;; All check all of one or both intervening blocks
                     (or (< lookback 2)
                         (all-flushable (block-start pred) nil))
                     (or (< lookback 3)
                         (all-flushable (block-start (car (block-pred pred))) nil))))
          (return-from try-reuse-expr-value nil))))
    ;; Substitute C1's result in for THIS
    (binding* ((lvar-c1 (node-lvar c1) :exit-if-null)
               (consumer-1 (lvar-dest lvar-c1) :exit-if-null)
               (c2 this)
               (lvar-c2 (node-lvar c2) :exit-if-null)
               (v (make-lambda-var (gensym "REUSED-VAL")
                                   :type (single-value-type (node-derived-type c1))))
               (lvar-new (make-lvar)))
      (add-variable-to-let-lambda home-lambda v)

      ;; 1. Redirect consumer-1 to read from lvar-new
      (substitute-lvar lvar-new lvar-c1)

      (with-ir1-environment-from-node c1
        ;; 2. Make C1 write to a new LVAR, and link it to a CSET on V
        (let ((lvar-c1-new (make-lvar)))
          (%delete-lvar-use c1)
          (use-lvar c1 lvar-c1-new)
          ;; 3. Create S1 (set V = lvar-c1-new) and insert after C1
          (let ((s1 (make-set v lvar-c1-new)))
            (setf (lvar-dest lvar-c1-new) s1)
            (push s1 (basic-var-sets v))
            (insert-node-after c1 s1))))

      ;; 4. Insert ref1 before consumer-1, writing to lvar-new
      (insert-ref-before v consumer-1 lvar-new)
      ;; 5. Insert ref2 before C2, stealing C2's lvar
      (insert-ref-before v c2 t)
      ;; C2 is now dead and will be flushed by the caller!
      t)))

;;; Do IR1 optimizations on a COMBINATION node.
(defun ir1-optimize-combination (node &optional (src-transform t) &aux (show *show-transforms-p*))
  (declare (type combination node))
  (when (lvar-reoptimize (basic-combination-fun node))
    (propagate-fun-change node src-transform)
    (when (node-deleted node)
      (return-from ir1-optimize-combination))
    (maybe-terminate-block node nil))
  (let ((args (basic-combination-args node))
        (info (basic-combination-fun-info node))
        (kind (basic-combination-kind node)))
    (flet ((clear-reoptimize-args ()
             (dolist (arg args)
               (when arg
                 (setf (lvar-reoptimize arg) nil))))
           (process-info ()
             (check-important-result node info)
             (check-proper-sequences node info)
             (if (eq kind :unknown-keys)
                 (when (ir1-attributep (fun-info-attributes info) mv-deriver)
                   (let* ((count (combination-info node))
                          (known-types
                            (when (fixnump count)
                              (loop repeat count
                                    for arg in args
                                    collect (lvar-derived-type arg)))))
                     (when known-types
                       (let ((type (combination-derive-type-for-arg-types node known-types t)))
                         (when type
                           (derive-node-type node type))))))
                 (let ((type (derive-combination-type node show)))
                   (when type
                     (derive-node-type node type)
                     (when (eq (node-derived-type node) *empty-type*)
                       (if (node-deleted node)
                           (return-from ir1-optimize-combination))
                       (maybe-terminate-block node nil)))))))
      (ecase kind
        (:local
         (let ((fun (combination-lambda node)))
           (unless (functional-kind-eq fun deleted zombie)
             (accumulate-optimistic-arg-types node fun)
             (if (functional-kind-eq fun let)
                 (propagate-let-args node fun)
                 (propagate-local-call-args node fun)))))
        (:error
         (clear-reoptimize-args))
        ((:full :unknown-keys)
         (clear-reoptimize-args)
         (cond ((and info
                     (eq kind :full))
                ;; This is a known function marked NOTINLINE
                (process-info))
               (t
                (when info
                  (process-info))
                ;; Check against the DEFINED-TYPE unless TYPE is already good.
                (let* ((fun (basic-combination-fun node))
                       (uses (lvar-uses fun))
                       (leaf (when (ref-p uses) (ref-leaf uses))))
                  (cond ((consp uses)
                         (loop with union
                               for use in uses
                               do
                               (if (ref-p use)
                                   (let ((type (node-fun-type use)))
                                     (if (fun-type-p type)
                                         (let ((return (fun-type-returns type)))
                                           (setf union
                                                 (if union
                                                     (values-type-union union return)
                                                     return)))
                                         (return)))
                                   (return))
                               finally (derive-node-type node union)))
                        (t
                         (multiple-value-bind (type defined-type)
                             (cond ((global-var-p leaf)
                                    (values (leaf-type leaf) (leaf-defined-type leaf)))
                                   ((eq kind :unknown-keys)
                                    (values (lvar-fun-type fun t t) nil))
                                   (t
                                    (values nil nil)))
                           (when (or (and (eq kind :unknown-keys)
                                          (fun-type-p type))
                                     (and (fun-type-p defined-type)
                                          (not (fun-type-p type))))
                             (validate-call-type node type leaf)))
                         (unless (eq (basic-combination-kind node) kind)
                           (ir1-optimize-combination node src-transform))))))))
        (:known
         (aver info)
         (clear-reoptimize-args)
         (process-info)
         (unless (eq (combination-kind node) :error) ;; caused by derive-type
           (cond ((constant-fold-call node)
                  (return-from ir1-optimize-combination))
                 ((not (flushable-combination-p node)))
                 ((and (not (node-tail-p node))
                       (not (node-lvar node)))
                  (return-from ir1-optimize-combination (flush-node node)))
                 ((fold-call-derived-to-constant node)
                  (return-from ir1-optimize-combination)))
           (when (and (ir1-attributep (fun-info-attributes info) commutative)
                      (= (length args) 2)
                      (constant-lvar-p (first args))
                      (not (constant-lvar-p (second args))))
             (setf (basic-combination-args node) (nreverse args)))
           (let ((optimizer (fun-info-optimizer info)))
             (if (and optimizer (funcall optimizer node))
                 (when (and (node-reoptimize node)
                            (not (node-deleted node)))
                   (setf (node-reoptimize node) nil)
                   (ir1-optimize-combination node src-transform))
                 (dolist (x (fun-info-transforms info))
                   (when (eq show :all)
                     (let* ((lvar (basic-combination-fun node))
                            (fname (lvar-fun-name lvar t)))
                       (format *trace-output*
                               "~&trying transform ~s for ~s"
                               (transform-type x) fname)))
                   (unless (ir1-transform node x show)
                     (when (eq show :all)
                       (format *trace-output*
                               "~&quitting because IR1-TRANSFORM result was NIL"))
                     (return)))))))))))

(defun xep-tail-combination-p (node)
  (and (combination-p node)
       (let* ((lvar (combination-lvar node))
              (dest (when (lvar-p lvar) (lvar-dest lvar)))
              (lambda (when (return-p dest) (return-lambda dest))))
         (and (lambda-p lambda)
              (functional-kind-eq lambda external)))))

;;; If NODE doesn't return (i.e. return type is NIL), then terminate
;;; the block there, and link it to the component tail.
;;;
;;; Except when called during IR1 convertion, we delete the
;;; continuation if it has no other uses. (If it does have other uses,
;;; we reoptimize.)
;;;
;;; Termination on the basis of a continuation type is
;;; inhibited when:
;;; -- The continuation is deleted (hence the assertion is spurious), or
;;; -- We are in IR1 conversion (where THE assertions are subject to
;;;    weakening.) FIXME: Now THE assertions are not weakened, but new
;;;    uses can(?) be added later. -- APD, 2003-07-17
;;;
;;; Why do we need to consider LVAR type? -- APD, 2003-07-30
(defun maybe-terminate-block (node ir1-converting-not-optimizing-p)
  (declare (type node node))
  (when (eq (node-derived-type node) *empty-type*)
    (let* ((block (node-block node))
           (ctran (node-next node))
           (tail (component-tail (block-component block)))
           (succ (first (block-succ block))))
      (unless (or (and (eq node (block-last block)) (eq succ tail))
                  (block-delete-p block)
                  (node-tail-p node)
                  ;; Even if the combination will never return, don't
                  ;; terminate if this is the tail call of a XEP: doing
                  ;; that would inhibit TCO.
                  (xep-tail-combination-p node)
                  ;; Do not consider the block for termination if this
                  ;; is a LET-like combination, since the successor of
                  ;; this node is the body of the LET.
                  (and (combination-p node)
                       (eq (combination-kind node) :local)
                       (functional-somewhat-letlike-p (combination-lambda node))))
        (cond (ir1-converting-not-optimizing-p
               (cond
                 ((block-last block)
                  (aver (eq (block-last block) node)))
                 (t
                  (setf (block-last block) node)
                  (setf (ctran-use ctran) nil)
                  (setf (ctran-kind ctran) :unused)
                  (setf (ctran-block ctran) nil)
                  (setf (node-next node) nil)
                  (link-blocks block (ctran-starts-block ctran)))))
              (t
               (node-ends-block node)))

        (let ((succ (first (block-succ block))))
          (unlink-blocks block succ)
          (setf (component-reanalyze (block-component block)) t)
          (aver (not (block-succ block)))
          (link-blocks block tail)
          (cond (ir1-converting-not-optimizing-p
                 (%delete-lvar-use node))
                (t (delete-lvar-use node)
                   (when (null (block-pred succ))
                     (mark-for-deletion succ)))))
        t))))

;;; This is called both by IR1 conversion and IR1 optimization when
;;; they have verified the type signature for the call, and are
;;; wondering if something should be done to special-case the call. If
;;; CALL is a call to a global function, then see whether it defined
;;; or known:
;;; -- If a DEFINED-FUN should be inline expanded, then convert
;;;    the expansion and change the call to call it. Expansion is
;;;    enabled if INLINE or if SPACE=0. If the FUNCTIONAL slot is
;;;    true, we never expand, since this function has already been
;;;    converted. Local call analysis will duplicate the definition
;;;    if necessary. We claim that the parent form is LABELS for
;;;    context declarations, since we don't want it to be considered
;;;    a real global function.
;;; -- If it is a known function, mark it as such by setting the KIND.
;;;
;;; We return the leaf referenced (NIL if not a leaf) and the
;;; FUN-INFO assigned.
(defun recognize-known-call (call ir1-converting-not-optimizing-p
                             &optional unknown-keys (inline t))
  (declare (type combination call))
  (let* ((ref (lvar-uses (basic-combination-fun call)))
         (leaf (when (ref-p ref) (ref-leaf ref)))
         (inlinep (if (defined-fun-p leaf)
                      (defined-fun-inlinep leaf)
                      'no-chance)))
    (cond
      ((eq (basic-combination-kind call) :error)
       (values nil nil))
      (unknown-keys
       (setf (basic-combination-kind call) :unknown-keys)
       (when leaf
         (let ((info (info :function :info (leaf-%source-name leaf))))
           (when info
             (setf (basic-combination-fun-info call) info
                   (basic-combination-info call) unknown-keys)))) ;; first unknown arg
       (values leaf nil))
      ((eq inlinep 'notinline)
       (let ((info (info :function :info (leaf-source-name leaf))))
         (when info
           (setf (basic-combination-fun-info call) info))
         (values nil nil)))
      ((not (and (global-var-p leaf)
                 (eq (global-var-kind leaf) :global-function)))
       (values leaf nil))
      ((and inline
            (ecase inlinep
              (inline t)
              (no-chance nil)
              ((nil maybe-inline) (policy call (zerop space))))
            (defined-fun-p leaf)
            (defined-fun-inline-expansion leaf)
            (inline-expansion-ok call leaf))
       ;; Inline: if the function has already been converted at another call
       ;; site in this component, we point this REF to the functional. If not,
       ;; we convert the expansion.
       ;;
       ;; For INLINE case local call analysis will copy the expansion later,
       ;; but for MAYBE-INLINE and NIL cases we only get one copy of the
       ;; expansion per component.
       (with-ir1-environment-from-node call
         (let ((fun (defined-fun-functional leaf)))
           (cond ((or (not fun)
                      ;; Type propagation might have already made
                      ;; changes to the previously inlined function.
                      ;; Don't try to detect whether something has
                      ;; changed and inline again.
                      (boundp '*component-being-compiled*)
                      ;; It has already been processed by locall,
                      ;; inline again.
                      (not (functional-kind-eq fun nil)))
                  (when (eq (car *current-path*) 'original-source-start)
                    (setf (ctran-source-path (node-prev call)) *current-path*))
                  ;; Convert.
                  (let* ((*inline-expansions*
                           (register-inline-expansion leaf call))
                         (res (catch 'ir1-error-abort
                                (let ((*compiler-error-bailout*
                                        (lambda (&optional condition)
                                          (declare (ignore condition))
                                          (throw 'ir1-error-abort nil))))
                                  (ir1-convert-inline-expansion leaf inlinep)))))
                    (when res
                      (when (or (eq inlinep 'maybe-inline)
                                (policy call
                                    (or (< speed space)
                                        (< speed compilation-speed))))
                        ;; Expand once
                        (setf (defined-fun-functional leaf) res))
                      (change-ref-leaf ref res)
                      (unless ir1-converting-not-optimizing-p
                        (locall-analyze-component *current-component*)))))
                 (t
                  ;; If we've already converted, change ref to the converted
                  ;; functional.
                  (maybe-reanalyze-functional fun)
                  (change-ref-leaf ref fun)))))
       (values (ref-leaf ref) nil))
      (t
       (let ((info (info :function :info (leaf-source-name leaf))))
         (if info
             (values leaf
                     (setf (basic-combination-kind call) :known
                           (basic-combination-fun-info call) info))
             (values leaf nil)))))))

(declaim (declaration maybe-inline))
#-sb-xc-host
(setf (documentation 'maybe-inline 'declaration)
      "Syntax: `(SB-EXT:MAYBE-INLINE &REST FUNCTION-NAMES)`

The MAYBE-INLINE declaration is similar to INLINE but indicates that
inline expansion may sometimes be desirable, rather than saying that
inline expansion should almost always be done. When used in a global
declaration, it causes the expansions for the named functions to be
recorded by DEFUN.

When its expansion is recorded, a call to a function that is
MAYBE-INLINE is semi-inlined if SPACE is `0`, where both the
MAYBE-INLINE declaration and the value of the SPACE optimization
quality is at the call site. If SPACE is non-zero, then the call is
not inlined.")

;;; Check whether CALL satisfies TYPE. If so, apply the type to the
;;; call, and do MAYBE-TERMINATE-BLOCK and return the values of
;;; RECOGNIZE-KNOWN-CALL. If an error, set the combination kind and
;;; return NIL, NIL. If the type is just FUNCTION, then skip the
;;; syntax check, arg/result type processing, but still call
;;; RECOGNIZE-KNOWN-CALL, since the call might be to a known lambda,
;;; and that checking is done by local call analysis.
(defun validate-call-type (call type fun &optional ir1-converting-not-optimizing-p (trusted t))
  (declare (type combination call) (type ctype type))
  (let* ((where (when fun (leaf-where-from fun)))
         (same-file-p (memq where '(:defined-here :declared-verify))))
    (cond ((not (fun-type-p type))
           ;; Using the defined-type too early is a bit of a waste: during
           ;; conversion we cannot use the untrusted ASSERT-CALL-TYPE, etc.
           (when (and fun (not ir1-converting-not-optimizing-p))
             (let ((defined-type (leaf-defined-type fun)))
               (when (and (fun-type-p defined-type)
                          (neq fun (combination-type-validated-for-leaf call)))
                 ;; Don't validate multiple times against the same leaf --
                 ;; it doesn't add any information, but may generate the same warning
                 ;; multiple times.
                 (setf (combination-type-validated-for-leaf call) fun)
                 (when (and (valid-fun-use call defined-type
                                           :argument-test nil
                                           :result-test nil
                                           :lossage-fun (if same-file-p
                                                            #'compiler-warn
                                                            #'compiler-style-warn)
                                           :unwinnage-fun #'compiler-notify)
                            same-file-p)
                   (assert-call-type call defined-type nil where)
                   (maybe-terminate-block call ir1-converting-not-optimizing-p)))))
           (recognize-known-call call ir1-converting-not-optimizing-p))
          (t
           (multiple-value-bind (valid unwinnage unknown-keys)
               (valid-fun-use call type
                              :argument-test nil
                              :result-test nil
                              :lossage-fun #'compiler-warn
                              :unwinnage-fun #'compiler-notify)
             (declare (ignore unwinnage))
             (cond (valid
                    (assert-call-type call type trusted where)
                    (maybe-terminate-block call ir1-converting-not-optimizing-p)
                    (cond ((eq (combination-kind call) :error)
                           (values nil nil))
                          (t
                           (setf (combination-kind call) :full)
                           (recognize-known-call call ir1-converting-not-optimizing-p unknown-keys))))
                   (t
                    (setf (combination-kind call) :error)
                    (values nil nil))))))))

;;; This is called by IR1-OPTIMIZE when the function for a call has
;;; changed. If the call is local, we try to LET-convert it, and
;;; derive the result type. If it is a :FULL call, we validate it
;;; against the type, which recognizes known calls, does inline
;;; expansion, etc. If a call to a predicate in a non-conditional
;;; position or to a function with a source transform, then we
;;; reconvert the form to give IR1 another chance.
(defun propagate-fun-change (call &optional (source-transform t))
  (declare (type combination call))
  (let ((*compiler-error-context* call)
        (fun-lvar (basic-combination-fun call)))
    (setf (lvar-reoptimize fun-lvar) nil)
    (case (combination-kind call)
      (:local
       (let ((fun (combination-lambda call)))
         (or (maybe-let-convert fun)
             (maybe-convert-to-assignment fun))
         (unless (functional-kind-eq fun let assignment deleted)
           (derive-node-type call (tail-set-type (lambda-tail-set fun))))))
      (:full
       (multiple-value-bind (leaf info)
           (multiple-value-bind (type name leaf asserted) (lvar-fun-type fun-lvar)
             (declare (ignorable name asserted))
             (when (and (functional-p leaf)
                        (cast-p (lvar-uses fun-lvar))
                        (atom (lvar-uses (cast-value (lvar-uses fun-lvar)))))
               ;; Delete the cast for the call to be inlined,
               ;; validate-call-type will transfer the types onto the arguments.
               (setf (leaf-where-from leaf) :declared-verify)
               (delete-cast (lvar-uses fun-lvar)))
             (validate-call-type call type leaf nil
                                 (or asserted
                                     (policy call (zerop type-check))
                                     #+sb-xc-host t
                                     ;; Trust types coming from the system structures
                                     (let ((source (lvar-uses fun-lvar)))
                                       (and (combination-p source)
                                            (lvar-fun-is (combination-fun source) '(%instance-ref))
                                            (let ((type (lvar-type (car (combination-args source)))))
                                              (and (structure-classoid-p type)
                                                   (let ((package (sb-xc:symbol-package (classoid-name type))))
                                                     (or (eq package *cl-package*)
                                                         (and package (system-package-p package)))))))))))
         (cond ((listp (lvar-uses fun-lvar))
                (loop for use in (lvar-uses fun-lvar)
                      do (when (ref-p use)
                           (let* ((leaf (ref-leaf use))
                                  (type (leaf-type leaf)))
                             (when (and (fun-type-p type)
                                        (lambda-p leaf)
                                        (functional-kind-eq leaf external)
                                        (let ((arg-count (length (combination-args call))))
                                          (block nil
                                            (map-callers (lambda (caller)
                                                           (unless (= arg-count (length (combination-args caller)))
                                                             (return)))
                                                         leaf
                                                         :not-a-caller (lambda () (return)))
                                            t)))
                               (disable-arg-count-checking leaf type (length (combination-args call))))))))
               ((functional-p leaf)
                (let ((component (node-component call)))
                  (convert-call-if-possible
                   (lvar-uses (basic-combination-fun call))
                   call)
                  (when (or (component-new-functionals component)
                            (component-reanalyze-functionals component))
                    (locall-analyze-component component))))
               ((not leaf))
               ((and (global-var-p leaf)
                     (eq (global-var-kind leaf) :global-function)
                     (leaf-has-source-name-p leaf)
                     (or (not (defined-fun-p leaf))
                         (not (eq (defined-fun-inlinep leaf) 'notinline)))
                     (or (and source-transform
                              (setf source-transform
                                    (info :function :source-transform (leaf-%source-name leaf))))
                         (and info
                              (ir1-attributep (fun-info-attributes info)
                                              predicate)
                              (let ((lvar (node-lvar call)))
                                (and lvar (not (if-p (lvar-dest lvar))))))))
                (let ((name (leaf-%source-name leaf))
                      (dummies (make-gensym-list
                                (length (combination-args call)))))
                  (if (functionp source-transform)
                      (let ((form `(,name ,@dummies)))
                        (multiple-value-bind (transformed give-up)
                            (funcall source-transform form (node-lexenv call))
                          (cond (give-up)
                                (t
                                 (when (show-transform-p *show-transforms-p* name)
                                   (show-transform "src" name transformed))
                                 (ir1-transform-call call transformed nil dummies dummies name)))))
                      (transform-call call
                                      `(lambda ,dummies
                                         (,@(if (symbolp name)
                                                `(,name)
                                                `(funcall #',name))
                                          ,@dummies))
                                      (leaf-source-name leaf)
                                      nil)))))))))
  (values))

;;;; known function optimization

;;; Add a failed optimization note to FAILED-OPTIMZATIONS for NODE,
;;; FUN and ARGS. If there is already a note for NODE and TRANSFORM,
;;; replace it, otherwise add a new one.
(defun record-optimization-failure (node transform args)
  (declare (type combination node) (type transform transform)
           (type (or fun-type list) args))
  (let* ((table (component-failed-optimizations *component-being-compiled*))
         (found (assoc transform (gethash node table))))
    (if found
        (setf (cdr found) args)
        (push (cons transform args) (gethash node table))))
  (values))

;;; Modify the combination directly if the resulting transform is a simple form,
;;; without the costly ir1-convert-lambda and subsequent let-conversions.
;;; Simple:
;;; changing the function name
;;; rearranging arguments
;;; returning a constant
;;; returning an argument
(defun ir1-transform-call (node new-form declarations lambda-list vars fun-name)
  (let* ((lvar (node-lvar node))
         (lambda
             (cond ((when (consp new-form)
                      (flet ((transform-fun (name new-form declarations lambda-list vars)
                               (cond ((eq name 'if)
                                      (let ((if (and lvar
                                                     (lvar-dest lvar))))
                                        (when (and (if-p if)
                                                   (not (listp (lvar-uses (if-test if)))))
                                          (destructuring-bind (test con &optional alt) (cdr new-form)
                                            (when (cond ((and (eq con nil)
                                                              (eq alt t))
                                                         (rotatef (if-consequent if)
                                                                  (if-alternative if))
                                                         t)
                                                        ((and (eq con t)
                                                              (eq alt nil))))
                                              (replace-node-type node *wild-type*)
                                              (return-from ir1-transform-call
                                                (ir1-transform-call node test declarations lambda-list vars fun-name)))))))
                                     ((eq name 'and)
                                      ;; TYPEP likes transforming to single-element ANDs
                                      (let ((forms (cdr new-form)))
                                        (return-from ir1-transform-call
                                          (ir1-transform-call node
                                                              (cond ((not forms))
                                                                    ((cdr forms)
                                                                     (macroexpand-1 new-form))
                                                                    ((car forms)))
                                                              declarations lambda-list vars fun-name))))
                                     ((eq name 'or)
                                      (let ((forms (cdr new-form)))
                                        (return-from ir1-transform-call
                                          (ir1-transform-call node
                                                              (cond ((not forms)
                                                                     nil)
                                                                    ((cdr forms)
                                                                     (sb-impl::expand-or forms (cond ((not lvar))
                                                                                                     ((if-p (lvar-dest lvar))
                                                                                                      (replace-node-type node *wild-type*)
                                                                                                      t))))
                                                                    (t
                                                                     (car forms)))
                                                              declarations lambda-list vars fun-name))))
                                     ((not (symbolp name)) nil)
                                     ((and (eq (info :function :kind name) :function)
                                           (let ((st (info :function :source-transform name)))
                                             (cond ((not st))
                                                   ((functionp st)
                                                    (multiple-value-bind (transformed give-up)
                                                        (funcall st new-form (node-lexenv node))
                                                      (cond (give-up)
                                                            (t
                                                             (when (show-transform-p *show-transforms-p* name)
                                                               (show-transform "src" name transformed))
                                                             (return-from ir1-transform-call
                                                               (ir1-transform-call node transformed declarations lambda-list vars fun-name))))))))
                                           (not (info :function :inlining-data name))
                                           (loop for (arg . rest) on (cdr new-form)
                                                 always (or
                                                         (constantp arg)
                                                         (and (symbolp arg)
                                                              (member arg vars)
                                                              ;; duplicates need to go through a LET
                                                              (not (member arg rest))))))
                                      (let* ((args (combination-args node))
                                             (same-args-p
                                               (loop with ll = lambda-list
                                                     with c-args = args
                                                     for arg in (cdr new-form)
                                                     always (and ll
                                                                 (eq arg (pop ll)))
                                                     do (pop c-args)
                                                     finally (return (not c-args)))))
                                        (block outer
                                          (cond (same-args-p
                                                 (change-full-call node name)
                                                 (return-from ir1-transform-call (ir1-optimize-combination node nil)))
                                                (t
                                                 (let (defaults)
                                                   (when (loop for p in lambda-list
                                                               if (memq p '(&rest &more)) do (return-from outer)
                                                               thereis (memq p '(&optional &key)))
                                                     (setf (values lambda-list args defaults) (%transform-&args lambda-list node t))
                                                     (aver lambda-list))
                                                   (let ((new-args (loop for arg in (cdr new-form)
                                                                         for pos = (position arg lambda-list)
                                                                         collect (if pos
                                                                                     (nth pos args)
                                                                                     (let ((value (if (constantp arg)
                                                                                                      (constant-form-value arg)
                                                                                                      (loop for default in defaults
                                                                                                            do (cond ((eq default arg)
                                                                                                                      (return nil))
                                                                                                                     ((listp default)
                                                                                                                      (when (eq (car default) arg)
                                                                                                                        (return (cadr default)))))
                                                                                                            finally (error "No default for ~s found" arg)))))
                                                                                       (when (producing-fasl-file)
                                                                                         (let ((*current-path* (node-source-path node)))
                                                                                           (maybe-emit-make-load-forms value)))
                                                                                       (insert-ref-before (find-constant value) node))))))
                                                     (loop for arg in args
                                                           unless (memq arg new-args)
                                                           do (flush-dest arg))
                                                     (setf (combination-args node) new-args)
                                                     (cond ((eq name fun-name)
                                                            (when (eq (node-derived-type node) *wild-type*)
                                                              (let ((type (lvar-fun-type (combination-fun node))))
                                                                (when (fun-type-p type)
                                                                  (derive-node-type node
                                                                                    (fun-type-returns type))))))
                                                           (t
                                                            (change-full-call node name)))
                                                     (return-from ir1-transform-call (ir1-optimize-combination node nil))))))))))))
                        (let ((name (car new-form)))
                          (cond ((eq name 'lambda)
                                 (let* ((rest (cdr new-form))
                                        (ll (pop rest)))
                                   (when (loop for v in ll
                                               never (memq v lambda-list-keywords))
                                     (multiple-value-bind (body decls) (parse-body rest t t)
                                       (when (and (not (cdr body))
                                                  (loop for (nil . decl) in decls
                                                        always (loop for d in decl
                                                                     always (typep d '(cons (eql ignore))))))
                                         (let ((new-form (car body)))
                                           (when (consp new-form)
                                             (transform-fun (car new-form) new-form nil ll ll)))))))
                                 new-form)
                                (t
                                 (transform-fun name new-form declarations lambda-list vars)))))))
                   ((and (constantp new-form)
                         ;; symbol-value on constants goes here
                         (not (and (symbolp new-form)
                                   (info :variable :deprecated new-form))))
                    (replace-combination-with-constant (constant-form-value new-form) node)
                    (return-from ir1-transform-call))
                   ((and (symbolp new-form)
                         (block nil
                           (cond ((not lvar)
                                  (flush-combination node)
                                  (return-from ir1-transform-call))
                                 (t
                                  (let* ((args (combination-args node))
                                         (arg
                                           (loop with ll = lambda-list
                                                 while args
                                                 do (let ((var (pop ll)))
                                                      (cond ((eq var new-form)
                                                             (return (pop args)))
                                                            ((eq var '&optional))
                                                            ((eq var '&rest)
                                                             (return))
                                                            ((eq var '&key)
                                                             (loop named inner
                                                                   for (key value) on args by #'cddr
                                                                   when (string= (lvar-value key) new-form)
                                                                   do (return value)))
                                                            (t
                                                             (pop args))))))
                                         erase)
                                    (unless arg
                                      (unless (eq (info :variable :kind new-form) :unknown)
                                        (return))
                                      (error "Can't find ~s in ~s" new-form lambda-list))
                                    (when (and (lvar-almost-immediately-used-p arg)
                                               (or (type-single-value-p (lvar-derived-type arg))
                                                   (and (lvar-single-value-p lvar)
                                                        (setf erase t))))
                                      (let ((original-type (lvar-type lvar)))
                                        (collect ((merges))
                                          (when (return-p (lvar-dest lvar))
                                            (do-uses (use arg)
                                              (when (and (basic-combination-p use)
                                                         (not (node-to-be-deleted-p use))
                                                         (eq (basic-combination-kind use) :local))
                                                (merges use))))
                                          (substitute-lvar-uses lvar arg t)
                                          (flush-combination node)
                                          (when erase
                                            (erase-lvar-single-value lvar))
                                          (assert-lvar-type lvar original-type **zero-typecheck-policy**)
                                          (dolist (merge (merges))
                                            (merge-tail-sets merge)))
                                        (return-from ir1-transform-call)))))))))
                   (t
                    `(lambda ,lambda-list
                       (declare (ignorable ,@vars))
                       ,@declarations
                       ,new-form)))))
    (transform-call node lambda fun-name)))

;;; Attempt to transform NODE using TRANSFORM-FUNCTION, subject to the
;;; call type constraint TRANSFORM-TYPE. If we are inhibited from
;;; doing the transform for some reason and FLAME is true, then we
;;; make a note of the message in FAILED-OPTIMIZATIONS for IR1
;;; finalize to pick up. We return true if the transform failed, and
;;; thus further transformation should be attempted. We return false
;;; if either the transform succeeded or was aborted.
(defun ir1-transform (node transform show)
  (declare (type combination node) (type transform transform))
  (declare (notinline warn))         ; See COMPILER-WARN for rationale
  (let* ((type (transform-type transform))
         (fun (transform-function transform))
         (constrained (fun-type-p type))
         (table (component-failed-optimizations *component-being-compiled*))
         (flame (and (transform-important transform)
                     (policy node (> speed inhibit-warnings))))
         (*compiler-error-context* node)
         (policy-test (transform-policy transform)))
    (cond ((and policy-test
                (not (funcall policy-test node))))
          ((or (not constrained)
               (valid-transform-fun node type #'csubtypep #'values-subtypep))
           (multiple-value-bind (severity args)
               (catch 'give-up-ir1-transform
                 (multiple-value-bind (new-form declarations lambda-list vars) (funcall fun node)
                   (let ((fun-name (combination-fun-source-name node)))
                     (when (show-transform-p show fun-name)
                       (show-transform "ir" fun-name new-form node transform))
                     (ir1-transform-call node new-form declarations lambda-list vars fun-name)))
                 (values :none nil))
             (ecase severity
               (:none
                (remhash node table)
                nil)
               (:aborted
                (setf (combination-kind node) :error)
                (when args
                  (apply #'warn args))
                (remhash node table)
                nil)
               (:failure
                (if args
                    (when flame
                      (record-optimization-failure node transform args))
                    (setf (gethash node table)
                          (remove transform (gethash node table) :key #'car)))
                t)
               (:delayed
                t))))
          ((and flame
                (valid-transform-fun node type
                                     #'types-equal-or-intersect
                                     #'values-types-equal-or-intersect))
           (record-optimization-failure node transform type)
           t)
          (t
           t))))

(declaim (end-block))

;;; When we don't like an IR1 transform, we throw the severity/reason
;;; and args.
;;;
;;; GIVE-UP-IR1-TRANSFORM is used to throw out of an IR1 transform,
;;; aborting this attempt to transform the call, but admitting the
;;; possibility that this or some other transform will later succeed.
;;; If arguments are supplied, they are format arguments for an
;;; efficiency note.
;;;
;;; ABORT-IR1-TRANSFORM is used to throw out of an IR1 transform and
;;; force a normal call to the function at run time. No further
;;; optimizations will be attempted.
;;;
;;; DELAY-IR1-TRANSFORM is used to throw out of an IR1 transform, and
;;; delay the transform on the node until later. REASONS specifies
;;; when the transform will be later retried. The :IR1-PHASES reason
;;; causes the transform to be delayed until after the current
;;; IR1-OPTIMIZE-PHASE-1 optimization pass. The :CONSTRAINT reason
;;; causes the transform to be delayed until after constraint
;;; propagation.
(defun give-up-ir1-transform (&rest args)
  (throw 'give-up-ir1-transform (values :failure args)))
(defun abort-ir1-transform (&rest args)
  (throw 'give-up-ir1-transform (values :aborted args)))

;;; Wait for the next component-reoptimize-counter
(defun delay-ir1-optimizer (node reason)
  (let* ((delay (basic-combination-delay-to node))
         (component *component-being-compiled*)
         (reoptimize-counter (component-reoptimize-counter component))
         (phase-counter (component-phase-counter component)))
    (aver (eq component (node-component node)))
    (ecase reason
      (:constraint
       (unless (> phase-counter 0) ;; There will be no more constraint-propagate
         (let ((constraint-delay (ldb (byte 8 0) delay)))
           (cond ((= constraint-delay 255)
                  (push node *ir1-transforms-after-constraints*)
                  (setf (basic-combination-delay-to node)
                        (dpb reoptimize-counter (byte 8 0) delay))
                  t)
                 ((= constraint-delay reoptimize-counter))))))
      (:ir1-phases
       (let ((ir1-phases-delay (ldb (byte 8 8) delay)))
         (cond ((= ir1-phases-delay 255)
                (push node *ir1-transforms-after-ir1-phases*)
                (setf (basic-combination-delay-to node)
                      (dpb phase-counter (byte 8 8) delay))
                t)
               ((= ir1-phases-delay phase-counter))))))))

(defun delay-ir1-transform (node reason)
  (when (delay-ir1-optimizer node reason)
    (throw 'give-up-ir1-transform :delayed)))

;;; Poor man's catching and resignalling
;;; Implicit %GIVE-UP macrolet will resignal the give-up "condition"
(defmacro catch-give-up-ir1-transform ((form &optional args) &body gave-up-body)
  (let ((block (gensym "BLOCK"))
        (kind (gensym "KIND"))
        (args (or args (gensym "ARGS"))))
    `(block ,block
       (multiple-value-bind (,kind ,args)
           (catch 'give-up-ir1-transform
             (return-from ,block ,form))
         (ecase ,kind
           (:delayed
            (throw 'give-up-ir1-transform :delayed))
           ((:failure :aborted)
            (macrolet ((%give-up ()
                         `(throw 'give-up-ir1-transform (values ,',kind
                                                                ,',args))))
              ,@gave-up-body)))))))

(defun retry-delayed-ir1-transforms (nodes)
  (let ((reoptimize nil))
    (dolist (node nodes)
      (unless (node-deleted node)
        (setf reoptimize t)
        (setf (node-reoptimize node) t)
        (let ((block (node-block node)))
          (setf (block-reoptimize block) t))))
    reoptimize))

;;; Take the lambda-expression RES, IR1 convert it in the proper
;;; environment, and then install it as the function for the call
;;; NODE. We do local call analysis so that the new function is
;;; integrated into the control flow.
;;;
;;; We require the original function source name in order to generate
;;; a meaningful debug name for the lambda we set up. (It'd be
;;; possible to do this starting from debug names as well as source
;;; names, but as of sbcl-0.7.1.5, there was no need for this
;;; generality, since source names are always known to our callers.)
(defun transform-call (call res source-name &optional (reoptimize-combination t))
  (declare (type combination call) (list res))
  (aver (and (legal-fun-name-p source-name)
             (not (eql source-name '.anonymous.))))
  (node-ends-block call)
  (augment-lexenv-policy (combination-lexenv call)
                         ;; The internal variables of a transform are not going to be
                         ;; interesting to the debugger, so there's no sense in
                         ;; suppressing the substitution of variables with only one use
                         ;; (the extra variables can slow down constraint propagation).
                         preserve-single-use-debug-variables
                         0)
  (with-ir1-environment-from-node call
    (with-component-last-block (*current-component*
                                (block-next (node-block call)))
      (unless (or (memq 'transformed *current-path*)
                  (memq 'inlined *current-path*))
        (setf (ctran-source-path (node-prev call)) *current-path*))
      (multiple-value-bind (res new-args) (transform-&args res call)
        (let* ((*transforming* (1+ *transforming*))
               (new-fun (ir1-convert-inline-lambda
                         res
                         :debug-name (debug-name 'transform-for source-name)))
               (type (node-derived-type call))
               (ref (lvar-use (combination-fun call))))
          (when new-args
            (setf (combination-args call) new-args))
          (change-ref-leaf ref new-fun)
          (setf (combination-kind call) :full)
          ;; Don't lose the original derived type
          (let ((return (lambda-return (main-entry new-fun))))
            (when return
              (do-uses (node (return-result
                              (lambda-return (main-entry new-fun))))
                (derive-node-type node type)))))))
    ;; Must be done outside of WITH-COMPONENT-LAST-BLOCK
    ;; otherwise REMOVE-FROM-DFO might remove that block
    ;; but new code still will get attached to it.
    (locall-analyze-component *current-component*))
  (when reoptimize-combination
    ;; This is mainly to call PROPAGATE-LET-ARGS so that the
    ;; newly converted code gets to better types sooner.
    (setf (node-reoptimize call) nil)
    (ir1-optimize-combination call nil)))

;;; Remove &key and &optional args,
;;; which would normally be done by convert-more-call but after
;;; generating arg-parsing entry points which are discarded.
(defun transform-&args (lambda call)
  (let ((lambda-list (cadr lambda)))
    (when (loop for p in lambda-list
                thereis (memq p '(&optional &key)))
      (multiple-value-bind (new-ll args) (%transform-&args lambda-list call)
        (when new-ll
          (return-from transform-&args
            (values `(,(car lambda) ,new-ll
                                    ,@(cddr lambda))
                    args)))))
    (values lambda nil)))

(defun %transform-&args (lambda-list call &optional return-defaults)
  (flet ((ensure-car (x)
           (if (consp x)
               (car x)
               x))
         (ensure-cadr (x)
           (if (consp x)
               (cadr x)
               x)))
    (multiple-value-bind (llks required optional rest/more keys aux)
        (parse-lambda-list lambda-list)
      (declare (ignore llks))
      (unless rest/more
        (let ((args (combination-args call))
              (new-args)
              (new-ll required))
          (loop for p in required
                do (push (pop args) new-args))
          (let (new-optional)
            (loop while (and args optional)
                  do
                  (let ((opt (pop optional)))
                    (push (pop args) new-args)
                    (push (ensure-car opt) new-optional)))
            (setf new-ll (append new-ll (nreverse new-optional)))
            (when optional
              (setf aux (append optional aux))))
          (let (new-keys)
            (loop for (key* value) on args by #'cddr
                  for key = (lvar-value key*)
                  for param = (find key keys :key (lambda (x)
                                                    (ensure-car (ensure-car x)))
                                             :test #'string=)
                  do (flush-dest key*)
                  if param
                  do (push value new-args)
                     (push (ensure-cadr (ensure-car param)) new-keys)
                     (setf keys (remove param keys :test #'eq))
                  else
                  do (flush-dest value))
            ;; default left-over values
            (when keys
              (setf aux (nconc (loop for key in keys
                                     collect (if (consp key)
                                                 (list (ensure-cadr (car key))
                                                       (cadr key))
                                                 key))
                               aux)))
            (setf new-ll (nconc new-ll (nreverse new-keys)
                                (and aux
                                     (not return-defaults)
                                     (list* '&aux aux))))
            (values new-ll (nreverse new-args)
                    (and return-defaults
                         aux))))))))

(defun constant-fold-arg-p (name)
  (typecase name
    (null
     t)
    ((or symbol cons)
     (let* ((info (info :function :info name))
            (attributes (and info
                             (fun-info-attributes info))))
       (and info
            (ir1-attributep attributes foldable)
            (not (ir1-attributep attributes call)))))))

(defun constant-fold-call (combination)
  (when (node-lvar combination)
    (let* ((info (basic-combination-fun-info combination))
           (attr (fun-info-attributes info))
           (args (basic-combination-args combination)))
      (cond ((not (or (ir1-attributep attr foldable)
                      (and (ir1-attributep attr foldable-read-only)
                           ;; (car (list 1)) => (car '(1))
                           (block nil
                             (map-refs
                              (lambda (dest lvar)
                                (unless (and (combination-p dest)
                                             (eq (combination-kind dest) :known)
                                             (let* ((info (combination-fun-info dest))
                                                    (read-only (fun-info-read-only-args info)))
                                               (when read-only
                                                 (logbitp (position lvar (combination-args dest))
                                                          read-only))))
                                  (return)))
                              (node-lvar combination)
                              :leaf-set (lambda () (return))
                              :cast t)
                             t))))
             nil)
            ((ir1-attributep attr call)
             (map-combination-args-and-types
              (lambda (arg type lvars &optional annotation)
                (declare (ignore type lvars))
                (unless (if (eql (car annotation) 'function-designator)
                            (let ((fun (or (lvar-fun-name arg t)
                                           (and (constant-lvar-ignore-types-p arg)
                                                (lvar-value arg t)))))
                              (and fun
                                   (constant-fold-arg-p fun)))
                            (constant-lvar-ignore-types-p arg))
                  (return-from constant-fold-call)))
              combination
              :info info
              :unknown-keys-fun
              (lambda (lvars)
                (declare (ignore lvars))
                (return-from constant-fold-call)))
             (%constant-fold-call combination))
            (t
             (let (mu-constant
                   mv-bind
                   mv-bind-nth)
               (when (loop for arg in args
                           for uses = (lvar-uses arg)
                           always (cond ((atom uses)
                                         (or (constant-lvar-ignore-types-p arg)
                                             (and (not mu-constant)
                                                  (ref-p uses)
                                                  (not (cdr (leaf-refs (ref-leaf uses))))
                                                  (multiple-value-bind (uses nth-value) (mv-principal-lvar-ref-use arg t t)
                                                    (when (and nth-value
                                                               (listp uses)
                                                               (loop for use in uses
                                                                     always (and (combination-is use '(values))
                                                                                 (constant-ref-p
                                                                                  (lvar-uses (nth nth-value (combination-args use)))))))
                                                      (setf mu-constant arg
                                                            mv-bind uses
                                                            mv-bind-nth nth-value))))))
                                        ((and (not mu-constant)
                                              (loop for use in uses
                                                    always (constant-ref-p use)))
                                         (setf mu-constant arg))))
                 (if mu-constant
                     (%constant-fold-call-multiple-uses combination mu-constant mv-bind mv-bind-nth)
                     (%constant-fold-call combination)))))))))

(defun constant-args-match-types (call args)
  (map-combination-args-and-types
   (lambda (arg type lvars &optional annotation)
     (declare (ignore annotation))
     (let ((value (loop for lvar in lvars
                        for value in args
                        when (eq arg lvar)
                        return value)))
       (unless (ctypep value type)
         (return-from constant-args-match-types))))
   call)
  t)

;;; Replace a call to a foldable function of constant arguments with
;;; the result of evaluating the form. If there is an error during the
;;; evaluation, we give a warning and leave the call alone, making the
;;; call a :ERROR call.
;;;
;;; If there is more than one value, then we transform the call into a
;;; VALUES form.
(defun %constant-fold-call (call)
  (flet ((value (lvar)
           (if (lvar-p lvar)
               (let ((name (lvar-fun-name lvar t)))
                 (if name
                     (fdefinition name)
                     (lvar-value lvar t)))
               lvar)))
    (let* ((fun-name (lvar-fun-name (combination-fun call) t))
           (type (info :function :type fun-name))
           (lvar-args (let ((args (combination-args call)))
                        (if (fun-type-p type)
                            (resolve-key-args args type)
                            args)))
           (args (mapcar #'value lvar-args))
           (info (combination-fun-info call))
           (folder (fun-info-folder info))
           (fold-p (fun-info-fold-p info)))
      (when (and (or (not fold-p)
                     (apply fold-p args))
                 (constant-args-match-types call args))
       (multiple-value-bind (values win ignore) (careful-call (or folder
                                                           fun-name)
                                                       args)
         (when *show-transforms-p*
           (show-transform '%constant-fold-call fun-name values call))
         (cond ((not win)
                ;; Ignore errors from dedicated folders, in lieu of adding fun-info-fold-p.
                (unless (or folder
                            ignore)
                  (setf (combination-kind call) :error
                        (combination-info call)
                        (list #'compiler-style-warn "Lisp error during constant folding:~%~A" values))
                  t))
               ((and (proper-list-of-length-p values 1))
                (replace-combination-with-constant (first values) call))
               (t
                (let ((dummies (make-gensym-list (length args))))
                  (transform-call
                   call
                   `(lambda ,dummies
                      (declare (ignore ,@dummies))
                      (values ,@(mapcar (lambda (x)
                                          (let ((lvar
                                                  (find x lvar-args :key #'value)))
                                            ;; Don't lose any annotations
                                            (if (and lvar
                                                     (lvar-annotations lvar))
                                                `(with-annotations ,(lvar-annotations lvar) ',x)
                                                `',x)))
                                        values)))
                   fun-name))
                t)))))))
;; fold
;; (1+ (if a 1 2))
;; to
;; (if a 2 3)
(defun %constant-fold-call-multiple-uses (call multi-use-lvar mv-bind nth-value)
  (flet ((value (lvar)
           (if (lvar-p lvar)
               (let ((name (lvar-fun-name lvar t)))
                 (if name
                     (fdefinition name)
                     (lvar-value lvar t)))
               lvar))
         (ref-value (ref)
           (let ((name (ref-fun-name ref t)))
             (if name
                 (fdefinition name)
                 (constant-value (ref-leaf ref))))))
    (with-ir1-environment-from-node call
      (let* ((fun-name (lvar-fun-name (combination-fun call) t))
             (args (combination-args call))
             (info (combination-fun-info call))
             (fun-info-folder (fun-info-folder info))
             (folder (or fun-info-folder fun-name))
             (fold-p (fun-info-fold-p info))
             mv
             single-value-mv
             (single-value-p (lvar-single-value-p (node-lvar call)))
             (values (loop for use in (or mv-bind
                                          (lvar-uses multi-use-lvar))
                           for constants = (loop for arg in args
                                                 collect (if (eq arg multi-use-lvar)
                                                             (if mv-bind
                                                                 (value (nth nth-value (combination-args use)))
                                                                 (ref-value use))
                                                             (value arg)))
                           do
                           (unless (and (or (not fold-p)
                                            (apply fold-p constants))
                                        (constant-args-match-types call constants))
                             (return-from %constant-fold-call-multiple-uses))
                           collect
                           (multiple-value-bind (values win) (careful-call folder constants)
                             (unless win
                               (return-from %constant-fold-call-multiple-uses))
                             (cond ((= (length values) 1))
                                   (single-value-p
                                    (setf single-value-mv t))
                                   (mv-bind
                                    (return-from %constant-fold-call-multiple-uses))
                                   (t
                                    (setf mv t)))
                             (cons
                              values
                              (list* fun-name constants))))))
        (cond (mv
               (when (loop for ref in (lvar-uses multi-use-lvar)
                           always (almost-immediately-used-p multi-use-lvar ref :flushable t
                                                                                :no-multiple-value-lvars t))
                 (when *show-transforms-p*
                   (show-transform '%constant-fold-call-multiple-uses fun-name values call))
                 (loop for ref in (lvar-uses multi-use-lvar)
                       for (value) in values
                       do
                       (replace-node ref `(values ,@(loop for v in value
                                                          collect (list 'quote v))))
                       (delete-ref ref))
                 (let ((type (node-derived-type call)))
                   (erase-lvar-type multi-use-lvar)
                   (let ((cast (insert-cast-after call multi-use-lvar *wild-type* **zero-typecheck-policy** nil t)))
                     (use-lvar cast (node-lvar call))
                     (setf (node-derived-type cast) type)
                     (flush-dest (combination-fun call))
                     (dolist (arg args)
                       (unless (eq arg multi-use-lvar)
                         (flush-dest arg)))
                     (unlink-node call)))
                 t))
              (t
               (when *show-transforms-p*
                 (show-transform '%constant-fold-call-multiple-uses fun-name values call))
               (cond (mv-bind
                      (loop for (use . more) on mv-bind
                            for values-arg = (nth nth-value (combination-args use))
                            for ref = (lvar-uses values-arg)
                            for ((value) . source) in values
                            do
                            (push source (node-source-path ref))
                            (change-ref-leaf ref (find-constant value)
                                             :recklessly t)
                            (erase-lvar-type values-arg nil nil
                                             ;; Avoid turning refs from mv-bind into constants,
                                             ;; not all types have yet been erased and a constant
                                             ;; will become unreachable to erase-lvar-type.
                                            (not more))))
                     (t
                      (loop for ref in (lvar-uses multi-use-lvar)
                            for ((value) . source) in values
                            do (push source (node-source-path ref))
                               (change-ref-leaf ref (find-constant value)
                                                :recklessly t))
                      (erase-lvar-type multi-use-lvar)))
               (when single-value-mv
                 (replace-node-type call (lvar-derived-type multi-use-lvar))
                 (principal-lvar-single-valuify (node-lvar call)))
               (let ((ll (make-gensym-list (length args))))
                 (transform-call call
                                 `(lambda ,ll
                                    (declare (ignorable ,@ll))
                                    ,(nth (position multi-use-lvar args) ll))
                                 fun-name))
               t))))))

(defun fold-call-derived-to-constant (call)
  (let ((type (node-derived-type call)))
    (cond ((type-single-value-p type)
           (multiple-value-bind (single-p value) (type-singleton-p (single-value-type type))
             (when single-p
               (replace-combination-with-constant value call))))
          ((and (values-type-p type)
                (not (values-type-rest type))
                (null (values-type-optional type))
                (not (combination-is call '(values)))
                (every #'type-singleton-p (values-type-required type)))
           (transform-call call `(lambda (&rest args)
                                   (declare (ignore args))
                                   (values ,@(loop for vt in (values-type-required type)
                                                   for value = (nth-value 1 (type-singleton-p vt))
                                                   collect `',value)))
                           'constant)
           t))))

;;;; local call optimization

(declaim (start-block ir1-optimize-set constant-reference-p delete-let
                      propagate-let-args propagate-local-call-args
                      propagate-to-refs propagate-from-sets
                      converged-types widen-numeric-bounds converged-var-type
                      weaken-numeric-union-type
                      ir1-optimize-mv-combination
                      substitute-single-use-lvar))

;;; Propagate TYPE to LEAF and its REFS, marking things changed.
;;;
;;; If the leaf type is a function type, then just leave it alone, since TYPE
;;; is never going to be more specific than that (and TYPE-INTERSECTION would
;;; choke.)
;;;
;;; Also, if the type is one requiring special care don't touch it if the leaf
;;; has multiple references -- otherwise LVAR-CONSERVATIVE-TYPE is screwed.
(defun propagate-to-refs (leaf type)
  (declare (type leaf leaf) (type ctype type))
  (let ((var-type (leaf-type leaf))
        (refs (leaf-refs leaf)))
    (unless (or (fun-type-p var-type)
                (and (cdr refs)
                     (eq :declared (leaf-where-from leaf))
                     (type-needs-conservation-p var-type)))
      (let ((int (type-intersection var-type type)))
        ;; Can't use type/=, which gives up on hairy types.
        (unless (type= int var-type)
          (setf (leaf-type leaf) int)
          (let ((s-int (make-single-value-type int)))
            (dolist (ref refs)
              (derive-node-type ref s-int)
              (maybe-terminate-block ref nil)
              ;; KLUDGE: LET var substitution
              (let* ((lvar (node-lvar ref)))
                (when (and lvar (combination-p (lvar-dest lvar)))
                  (reoptimize-lvar lvar)))))))
      (values))))

;;; Turn (or (integer 1 1) (integer 3 3)) to (integer 1 3)
(defun weaken-numeric-union-type (type)
  (if (numeric-union-type-p type)
      (sb-kernel::weaken-numeric-union type)
      type))

;;; Weaken the numeric type of each kind of number type in a union.
(defun numeric-hulls (type)
  (if (union-type-p type)
      (apply #'type-union (mapcar #'weaken-numeric-union-type
                                  (union-type-types type)))
      (weaken-numeric-union-type type)))

;;; Drop the numeric bounds of the single value NEW that differ from
;;; those of OLD, for each kind of number separately.
(defun widen-numeric-bounds (old new)
  (if (and (type-single-value-p old)
           (type-single-value-p new))
      (let ((old-parts (let ((old (single-value-type old)))
                         (if (union-type-p old) (union-type-types old) (list old)))))
        (flet ((widen (new)
                 (let* ((old (and (numeric-union-type-p new)
                                  (find-if (lambda (old)
                                             (and (numeric-union-type-p old)
                                                  (eq (numeric-type-class old)
                                                      (numeric-type-class new))
                                                  (eq (numeric-type-format old)
                                                      (numeric-type-format new))
                                                  (eq (numeric-type-complexp old)
                                                      (numeric-type-complexp new))))
                                           old-parts)))
                        (old-hull (and old (weaken-numeric-union-type old)))
                        (new-hull (weaken-numeric-union-type new)))
                   (if (and old
                            (numeric-type-p old-hull)
                            (numeric-type-p new-hull))
                       (type-union
                        new
                        (modified-numeric-type
                         new-hull
                         :low (and (equal (numeric-type-low old-hull) (numeric-type-low new-hull))
                                   (numeric-type-low new-hull))
                         :high (and (equal (numeric-type-high old-hull) (numeric-type-high new-hull))
                                    (numeric-type-high new-hull))))
                       new))))
          (let ((new (single-value-type new)))
            (make-single-value-type
             (if (union-type-p new)
                 (apply #'type-union (mapcar #'widen (union-type-types new)))
                 (widen new))))))
      new))

;;; Arbitrary. In principal it would be better to not have a depth
;;; cutoff and to iterate types to fixpoint.
(defparameter *optimistic-solve-depth* 8)

;;; Arbitrary.
(defparameter *type-convergence-limit* 4)

;;; Starting from INITIAL-TYPES, call DERIVE and widen numeric bounds
;;; repeatedly until we hit a fixpoint. Since this widening can
;;; potentially drop non-trivial bounds entirely, we try to recover
;;; them by iterating one final time without widening, in case this
;;; would also be a fixpoint. Return NIL if we hit
;;; *TYPE-CONVERGENCE-LIMIT* before a fixpoint is reached.
;;;
;;; A fixpoint is needed in the presence of cyclic dataflow, as a
;;; value's type may propagate to itself in such a
;;; situation. Therefore, a type convergence limit is also needed,
;;; since even if we can achieve a fixpoint in a finite number of
;;; iterations, it may take a long time to do so. Widening serves to
;;; speed up convergence and allows us to avoid giving up entirely.
(defun converged-types (initial-types derive)
  (declare (function derive))
  (declare (dynamic-extent derive))
  (flet ((next (types)
           (mapcar #'values-type-union initial-types (funcall derive types))))
    (let ((types (next initial-types)))
      (dotimes (widened *type-convergence-limit*)
        (let ((derived (funcall derive types)))
          (when (every #'values-subtypep derived types)
            (return
              (if (plusp widened)
                  (let ((narrowed
                          (mapcar (lambda (type next)
                                    (if (and (type-single-value-p type)
                                             (type-single-value-p next))
                                        (make-single-value-type
                                         (type-intersection
                                          (single-value-type type)
                                          (numeric-hulls (single-value-type next))))
                                        type))
                                  types (next types))))
                    (if (every #'values-subtypep (funcall derive narrowed) narrowed)
                        narrowed
                        types))
                  types)))
          (setf types (mapcar (lambda (type derived)
                                (widen-numeric-bounds
                                 type (values-type-union type derived)))
                              types derived)))))))

;;; Return the type VAR converges to starting from INITIAL-TYPE given
;;; that VAR takes on VALUES. The type of each value may itself depend
;;; on the type of VAR, so this computation is optimistic in
;;; nature. We reoptimize DEPENDENTS if some intermediate type
;;; computation changed. SAME is a list of variables which are aliased
;;; to VAR. Return NIL if computing the type this way does not
;;; converge, or the initial type is empty.
(defun converged-var-type (var initial-type values &optional dependent same)
  (when (eq initial-type *empty-type*)
    (return-from converged-var-type))
  (flet ((derive (types)
           (let ((type (single-value-type (car types))))
             (labels ((same-p (leaf)
                        (or (eq leaf var) (memq leaf same)))
                      (assumed-type (node)
                        (and (ref-p node)
                             (same-p (ref-leaf node))
                             type)))
               (declare (dynamic-extent #'assumed-type))
               (collect ((derived *empty-type* type-union))
                 (dolist (value values)
                   (do-uses (use value)
                     ;; Ignore the type from VAR itself so we don't
                     ;; poison it with a more conservative type.
                     (unless (and (ref-p use)
                                  (same-p (ref-leaf use)))
                       (let ((use-type (numeric-hulls
                                        (single-value-type
                                         (node-derived-type use))))
                             (type (node-optimistic-type
                                    use *optimistic-solve-depth*
                                    #'assumed-type
                                    (or dependent (lvar-dest value)))))
                         (derived (if type
                                      (type-intersection type use-type)
                                      use-type))))))
                 (list (make-single-value-type (derived))))))))
    (let ((types (converged-types (list (make-single-value-type initial-type))
                                  #'derive)))
      (and types
           (single-value-type (car types))))))

;;; Figure out the type of a LET variable that has sets. We compute
;;; the union of the initial value TYPE and the types of all the set
;;; values and do a PROPAGATE-TO-REFS with this type.
(defun propagate-from-sets (var type)
  (collect ((res type type-union))
    (dolist (set (lambda-var-sets var))
      (res (lvar-type (set-value set))))
    (propagate-to-refs var (or (converged-var-type
                                var type (mapcar #'set-value
                                                 (lambda-var-sets var)))
                               (res))))
  (values))

;;; If a LET variable, find the initial value's type and do
;;; PROPAGATE-FROM-SETS. We also derive the VALUE's type as the node's
;;; type.
(defun ir1-optimize-set (node)
  (declare (type cset node))
  (let ((var (set-var node)))
    (when (and (lambda-var-p var) (leaf-refs var))
      (let ((home (lambda-var-home var)))
        (let ((initial-type
                (cond ((functional-kind-eq home let)
                       (let ((initial-value (let-var-initial-value var)))
                         (setf (lvar-reoptimize initial-value) nil)
                         (lvar-type initial-value)))
                      ((and (eq (leaf-type var) *universal-type*)
                            (neq (leaf-defined-type var) *universal-type*))
                       (leaf-defined-type var)))))
          (when initial-type
            (propagate-from-sets var initial-type)))
        (when (lambda-var-optimistic-type var)
          (note-optimistic-pending home)))))
  (derive-node-type node (make-single-value-type
                          (lvar-type (set-value node))))
  (values))

;;; Return true if the value of REF will always be the same (and is
;;; thus legal to substitute.)
(defun constant-reference-p (ref)
  (declare (type ref ref))
  (let ((leaf (ref-leaf ref)))
    (typecase leaf
      ((or constant functional) t)
      (lambda-var
       (null (lambda-var-sets leaf)))
      (defined-fun
       (not (eq (defined-fun-inlinep leaf) 'notinline)))
      (global-var
       (case (global-var-kind leaf)
         (:global-function
          (let ((name (leaf-source-name leaf)))
            (or (eq (sb-xc:symbol-package (fun-name-block-name name)) *cl-package*)
                (info :function :info name)
                (and (not (fun-lexically-notinline-p name (node-lexenv ref)))
                     (or
                      (info :function :source-transform name)
                      (eq (info :function :inlinep name) 'inline)))))))))))

;;; If we have a non-set LET var with a single use, then (if possible)
;;; replace the variable reference's LVAR with the arg lvar.
;;;
;;; We change the REF to be a reference to NIL with unused value, and
;;; let it be flushed as dead code. A side effect of this substitution
;;; is to delete the variable.
(defun substitute-single-use-lvar (arg var)
  (declare (type lvar arg) (type lambda-var var))
  (binding* ((ref (first (leaf-refs var)))
             (lvar (node-lvar ref) :exit-if-null)
             (dest (lvar-dest lvar))
             (dest-lvar (when (valued-node-p dest) (node-lvar dest))))
    (when (and
           ;; Consider
           ;; (let ((x (the integer x))
           ;;       (y (the integer y)))
           ;;   (print (if c x y)))
           ;; If both substituted X and Y will write to the same LVAR
           ;; before C is checked.
           (or (eq (lvar-uses lvar) ref)
               ;; But if ARG is used just before the LET
               ;; and then VAR is used immediately,
               ;; the lvar can be substituted.
               (let-var-immediately-used-p ref var arg))
           (not (block-delete-p (node-block ref)))
           ;; If the destinatation is dynamic extent, don't substitute unless
           ;; the source is as well.
           (or (not dest-lvar)
               (not (lvar-dynamic-extent dest-lvar))
               (lvar-dynamic-extent lvar))
           (typecase dest
             ;; we should not change lifetime of unknown values lvars
             (cast
              (and (type-single-value-p (lvar-derived-type arg))
                   (or
                    (let-var-immediately-used-p ref var arg)
                    (multiple-value-bind (pdest pprev)
                        (principal-lvar-end lvar)
                      (declare (ignore pdest))
                      (lvar-single-value-p pprev)))
                   ;; CASTs and EXITs can disappear, don't substitute if
                   ;; DEST-LVAR has other uses
                   (block nil
                     (map-lvar-dest-casts-or-exits
                      (lambda (node)
                        (let ((lvar (node-lvar node)))
                          (when (and lvar
                                     (consp (lvar-uses lvar)))
                            (return))))
                      lvar)
                     t)))
             (mv-combination
              (or (eq (basic-combination-fun dest) lvar)
                  (and (eq (basic-combination-kind dest) :local)
                       (type-single-value-p (lvar-derived-type arg)))))
             ((or creturn exit)
              ;; This use has to produce a single value,
              ;; because binding a variable is how multiple values are
              ;; turned into a single value.
              (and (type-single-value-p (lvar-derived-type arg))
                   ;; Intervening nodes may produce non local exits with the same destination,
                   ;; generating unknown values or otherwise complicating stack-analyze.
                   ;; Due to inlining and other substitutions
                   ;; only (let ((x non-inlinable-call)) x) can be transformed
                   (almost-immediately-used-p lvar (lambda-bind (lambda-var-home var)))
                   ;; Nothing else exits from here
                   (singleton-p (block-pred (node-block dest)))
                   ;; Nothing happens between the call and the return
                   (lvar-almost-immediately-used-p arg)))
             (t
              (aver (lvar-single-value-p lvar))
              t))
           (eq (node-home-lambda ref)
               (lambda-home (lambda-var-home var))))
      (let ((ref-type (single-value-type (node-derived-type ref))))
        (cond ((csubtypep (single-value-type (lvar-type arg)) ref-type)
               (substitute-lvar-uses lvar arg
                                     ;; Really it is (EQ (LVAR-USES LVAR) REF):
                                     t)
               (delete-lvar-use ref))
              (t
               (let* ((value (make-lvar))
                      (cast (insert-cast-before ref value ref-type
                                                **zero-typecheck-policy**)))
                 (setf (cast-%type-check cast) nil
                       (cast-silent-conflict cast) t)
                 (substitute-lvar-uses value arg t)
                 (%delete-lvar-use ref)
                 (add-lvar-use cast lvar)))))
      (let ((substituted (lvar-substituted-var arg)))
        (cond (substituted
               (note-var-copy var substituted)
               (setf (lvar-substituted-var lvar) substituted))
              (t
               (setf (lvar-substituted-var lvar) var))))
      (delete-ref ref)
      (unlink-node ref)
      (when (return-p dest)
        (do-uses (use lvar)
          (when (and (basic-combination-p use)
                     (eq (basic-combination-kind use) :local))
            (merge-tail-sets use))))
      (reoptimize-lvar lvar)
      t)))

;;; Delete a LET, removing the call and bind nodes, and warning about
;;; any unreferenced variables. Note that FLUSH-DEAD-CODE will come
;;; along right away and delete the REF and then the lambda, since we
;;; flush the FUN lvar.
(defun delete-let (fun)
  (declare (type clambda fun))
  (aver (functional-somewhat-letlike-p fun))
  (note-unreferenced-fun-vars fun)
  (let ((bind (lambda-bind fun)))
    (when (eq (car (node-source-path bind)) 'original-source-start)
      (setf (ctran-source-path (node-prev (car (leaf-refs fun))))
            (node-source-path bind)))
    (unlink-node bind)
    (setf (lambda-bind fun) nil))
  (dolist (ref (leaf-refs fun))
    (let ((call (node-dest ref)))
      (when call
        (flush-dest (basic-combination-fun call))
        (unlink-node call))))
  (setf (functional-kind fun) (functional-kind-attributes zombie))
  (let ((home (lambda-home fun)))
    (setf (lambda-lets home) (delq1 fun (lambda-lets home))))
  (values))

;;; This function is called when one of the arguments to a LET
;;; changes. We look at each changed argument. If the corresponding
;;; variable is set, then we call PROPAGATE-FROM-SETS. Otherwise, we
;;; consider substituting for the variable, and also propagate
;;; derived-type information for the arg to all the VAR's refs.
;;;
;;; Substitution is inhibited when the arg leaf's derived type isn't a
;;; subtype of the argument's leaf type. This prevents type checking
;;; from being defeated, and also ensures that the best representation
;;; for the variable can be used.
;;;
;;; Substitution of individual references is inhibited if the
;;; reference is in a different component from the home. This can only
;;; happen with closures over top level lambda vars. In such cases,
;;; the references may have already been compiled, and thus can't be
;;; retroactively modified.
;;;
;;; If all of the variables are deleted (have no references) when we
;;; are done, then we delete the LET.
;;;
;;; Note that we are responsible for clearing the LVAR-REOPTIMIZE
;;; flags.
(defun propagate-let-args (call fun)
  (declare (type basic-combination call) (type clambda fun))
  (map-combination-arg-var
   (lambda (arg var type)
     (when (and arg (lvar-substituted-var arg) (null (lambda-var-sets var)))
       (note-var-copy (lvar-substituted-var arg) var))
     (cond
       ((lambda-var-deleted var))
       ((lambda-var-sets var)
        (propagate-from-sets var type))
       ((and arg
             (let ((use (lvar-uses arg)))
               (when (ref-p use)
                 (let ((leaf (ref-leaf use)))
                   (when (and (constant-reference-p use)
                              (csubtypep (leaf-type leaf)
                                         ;; (NODE-DERIVED-TYPE USE) would
                                         ;; be better -- APD, 2003-05-15
                                         (leaf-type var)))

                     (propagate-to-refs var type)
                     ;; Don't substitute lvars with type annotations,
                     ;; which might cause type conflicts in new refs.
                     ;; This might make some things opaque, but type-annotations
                     ;; are used only in very specific cases, and preserving
                     ;; control flow with casts or combinations will be just as opaque.
                     (unless (or (preserve-single-use-debug-var-p call var)
                                 (find-if #'lvar-type-annotation-p (lvar-annotations arg)))
                       (propagate-lvar-annotations-to-refs arg var)
                       (update-lvar-dependencies leaf arg)
                       (propagate-ref-dx use arg var)
                       (note-var-copy var leaf)
                       (let ((use-component (node-component use)))
                         (substitute-leaf-if
                          (lambda (ref)
                            ;; Some unreachable function may be in a different component,
                            ;; don't worry about it
                            (eq (node-component ref) use-component))
                          leaf var)))
                     t))))))
       ((and arg
             (null (rest (leaf-refs var)))
             (not (preserve-single-use-debug-var-p call var))
             (substitute-single-use-lvar arg var)))
       (t
        (propagate-to-refs var type))))
   call
   :reoptimize t)

  (when (every #'not (basic-combination-args call))
    (delete-let fun))

  (values))

;;; This function is called when one of the args to a non-LET local
;;; call changes. For each changed argument corresponding to an unset
;;; variable, we compute the union of the types across all calls and
;;; propagate this type information to the var's refs.
;;;
;;; If the function has an XEP, then we don't do anything, since we
;;; won't discover anything.
;;;
;;; If the function is an ASSIGNMENT whose variables have all been
;;; deleted, it binds nothing, so we delete it like a LET.

;;; We can clear the LVAR-REOPTIMIZE flags for arguments in all calls
;;; corresponding to changed arguments in CALL, since the only use in
;;; IR1 optimization of the REOPTIMIZE flag for local call args is
;;; right here.
(defun propagate-local-call-args (call fun)
  (declare (type combination call) (type clambda fun))
  (when (and (functional-kind-eq fun assignment)
             (lambda-vars fun)
             (every #'lambda-var-deleted (lambda-vars fun)))
    (delete-let fun)
    (return-from propagate-local-call-args))
  (unless (or (functional-entry-fun fun)
              (let ((optional (lambda-optional-dispatch fun)))
                (and optional
                     (not (functional-kind-eq optional deleted))
                     (let ((entry (functional-entry-fun optional)))
                       ;; If no references can turn this into a local
                       ;; call then optional dispacthes can propagate
                       ;; their default args.
                       (unless (or (not entry)
                                   (and
                                    (fun-type-p (leaf-defined-type optional))
                                    (loop for ref in (leaf-refs entry)
                                          always (combination-is (node-dest ref) '(sb-impl::%defun)))))
                         ;; We can still make sure &REST is known to be a list.
                         (loop for var in (lambda-vars fun)
                               do (let ((info (lambda-var-arg-info var)))
                                    (when (and info (eq :rest (arg-info-kind info)))
                                      (propagate-from-sets var (specifier-type 'list)))))
                         t)))))
    (let* ((vars (lambda-vars fun))
           (union (mapcar (lambda (arg)
                            (when (and arg
                                       (lvar-reoptimize arg))
                              (list (lvar-type arg))))
                          (basic-combination-args call)))
           (this-ref (lvar-use (basic-combination-fun call))))

      (dolist (arg (basic-combination-args call))
        (when arg
          (setf (lvar-reoptimize arg) nil)))
      (dolist (ref (leaf-refs fun))
        (let ((dest (node-dest ref)))
          (unless (or (eq ref this-ref) (not dest))
            (setq union
                  (mapcar (lambda (this-arg old)
                            (when (and this-arg old)
                              (setf (lvar-reoptimize this-arg) nil)
                              (cons (lvar-type this-arg) old)))
                          (basic-combination-args dest)
                          union)))))

      (loop for var in vars
            and type in union
            when type do
            (let ((type (sb-kernel::%type-union type)))
              (cond ((basic-var-sets var)
                     (setf (leaf-defined-type var) type))
                    ;; If we are still optimistically solving for the
                    ;; type of VAR, do not propagate the conservative
                    ;; type to its refs yet.
                    ((lambda-var-optimistic-type var))
                    (t
                     (propagate-to-refs var type)))))))
  (values))

;;;; multiple values optimization

;;; Do stuff to notice a change to a MV combination node. There are
;;; two main branches here:
;;;  -- If the call is local, then it is already a MV let, or should
;;;     become one. Note that although all :LOCAL MV calls must eventually
;;;     be converted to :MV-LETs, there can be a window when the call
;;;     is local, but has not been LET converted yet. This is because
;;;     the entry-point lambdas may have stray references (in other
;;;     entry points) that have not been deleted yet.
;;;  -- The call is full. This case is somewhat similar to the non-MV
;;;     combination optimization: we propagate return type information and
;;;     notice non-returning calls. We also have an optimization
;;;     which tries to convert MV-CALLs into MV-binds.
(defun ir1-optimize-mv-combination (node)
  (let ((fun (basic-combination-fun node)))
    (unless (and (node-p (lvar-uses fun))
                 (node-to-be-deleted-p (lvar-uses fun)))
      (ecase (basic-combination-kind node)
        (:local
         (let ((lambda (combination-lambda node)))
           (when (lvar-reoptimize fun)
             (setf (lvar-reoptimize fun) nil)
             (or (maybe-let-convert lambda)
                 (maybe-convert-to-assignment lambda)))
           (cond ((not (functional-kind-eq lambda mv-let))
                  (loop for arg in (basic-combination-args node)
                        do
                        (setf (lvar-reoptimize arg) nil)))
                 ((convert-mv-bind-to-let node))
                 (t
                  (propagate-let-args node lambda)))))
        (:full
         (let* ((fun-changed (lvar-reoptimize fun))
                (name (lvar-fun-name fun))
                (args (basic-combination-args node)))
           (loop for arg in args
                 do
                 (setf (lvar-reoptimize arg) nil))
           (when fun-changed
             (setf (lvar-reoptimize fun) nil)
             (let ((info (info :function :info name)))
               (let ((type (lvar-fun-type fun t t)))
                 (when (fun-type-p type)
                   (derive-node-type node (fun-type-returns type))))
               (when (and info
                          (ir1-attributep (fun-info-attributes info) mv-deriver))
                 (let* ((known-types
                          (loop for arg in args
                                append
                                (multiple-value-bind (types count) (values-types (lvar-derived-type arg))
                                  (cond ((eq count :unknown)
                                         (loop-finish))
                                        (t
                                         types))))))
                   (when known-types
                     (setf (basic-combination-fun-info node) info)
                     (let ((type (combination-derive-type-for-arg-types node known-types)))
                       (when type
                         (derive-node-type node type)))))))
             (maybe-terminate-block node nil)
             (let ((use (lvar-uses fun)))
               (when (and (ref-p use) (functional-p (ref-leaf use)))
                 (let ((component (node-component node)))
                   (convert-call-if-possible use node)
                   (when (or (component-new-functionals component)
                             (component-reanalyze-functionals component))
                     (locall-analyze-component component)))
                 (when (eq (basic-combination-kind node) :local)
                   (or (maybe-let-convert (ref-leaf use))
                       (maybe-convert-to-assignment (ref-leaf use)))))))
           (unless (or (eq (basic-combination-kind node) :local)
                       (eq name '%throw))
             (ir1-optimize-mv-call node))))
        (:error))))

  (values))

(declaim (end-block))

;;;; types of local call arguments that flow in a cycle

;;;; Ordinary forward type propagation in IR1 as in
;;;; PROPAGATE-LOCAL-CALL-ARGS starts at T and iteratively unions and
;;;; narrows across call sites. While these intermediate types are
;;;; conservative and hence always sound, this presents a precision
;;;; problem in the presence of cyclical dataflow. For example, in
;;;; local functions whose parameters end up eventually feeding
;;;; arguments of calls to themselves, the union of the argument types
;;;; stays fixed at T nd nothing further can be derived. This is
;;;; particularly harmful for loops expressed as recursive functions
;;;; which frequently take this shape.
;;;;
;;;; To solve this impasse, we track optimistic types on parameter
;;;; variables which start out as holding the empty type. Such types
;;;; are pushed around the flow graphand and iterated upward to the
;;;; least fixpoint and must not be propagated elsewhere or published
;;;; until then, as these intermediate types underapproximate the
;;;; real type and are not sound.

;;; True if we can tell what FUN's parameters might be just by looking
;;; at its local calls. We can't do anything when FUN has an XEP.
(defun optimistic-type-propagatable-fun-p (fun)
  (declare (type clambda fun))
  (and (not (functional-kind-eq fun deleted zombie))
       (not (functional-entry-fun fun))
       (not (lambda-optional-dispatch fun))
       (let ((vars (lambda-vars fun))
             (refs (leaf-refs fun)))
         (and refs
              ;; &OPTIONAL, &REST and &KEY parameters are not filled in
              ;; from the argument list position by position.
              (notany #'lambda-var-arg-info vars)
              (dolist (ref refs t)
                (let ((dest (node-dest ref)))
                  (unless (and (combination-p dest)
                               (eq (combination-kind dest) :local)
                               (eq (basic-combination-fun dest) (node-lvar ref))
                               (= (length (basic-combination-args dest))
                                  (length vars)))
                    (return nil))))))))

;;; Return whether VAR is eligible for optimistic type inference. If
;;; it is, initialize the optimistic type of VAR to the empty type if
;;; needed.
(defun init-variable-optimistic-type (var)
  (declare (type lambda-var var))
  (or (lambda-var-optimistic-type var)
      (let ((home (lambda-var-home var)))
        (when (and home
                   (not (lambda-var-deleted var))
                   (optimistic-type-propagatable-fun-p home)
                   (let ((component (lambda-component home)))
                     (every (lambda (set) (eq (node-component set) component))
                            (lambda-var-sets var))))
          (setf (lambda-var-optimistic-type var) *empty-type*)
          (note-optimistic-pending home)
          t))))

;;; Note that the optimistic types of the variables of FUN are pending
;;; for reanalysis, and reoptimize FUN's local calls.
(defun note-optimistic-pending (fun)
  (setf (lambda-optimistic-pending fun) t)
  (dolist (ref (leaf-refs fun))
    (let ((dest (node-dest ref)))
      (when (and (combination-p dest)
                 (eq (combination-kind dest) :local)
                 (eq (basic-combination-fun dest) (node-lvar ref))
                 (node-prev dest)
                 (block-type-check (node-block dest)))
        (reoptimize-node dest)))))

;;; Return the lambda variable referenced by USE if it is eligible for
;;; optimistic type inference.
(defun optimistic-var (use)
  (and (ref-p use)
       (let ((leaf (ref-leaf use)))
         (and (lambda-var-p leaf)
              (init-variable-optimistic-type leaf)
              leaf))))

;;; Return VAR if it is bound to several leafs and never set, or
;;; otherwise return the unique leaf it is bound to.
(defun optimistic-var-leaf (var)
  (let ((leaf (lambda-var-optimistic-leaf var)))
    (if (and (eq leaf :many)
             (not (lambda-var-sets var)))
        var
        leaf)))

;;; The leaf whose value ARG delivers to VAR, following the leaves of
;;; optimistic variables. NIL if ARG only passes VAR's own value along
;;; or that of a variable nothing reaches yet.
(defun lvar-optimistic-leaf (arg var)
  (let ((use (and arg (lvar-uses arg))))
    (if (ref-p use)
        (let ((optimistic-var (optimistic-var use)))
          (cond (optimistic-var
                 (let ((leaf (optimistic-var-leaf optimistic-var)))
                   (unless (eq leaf var)
                     leaf)))
                ((and (typep (ref-leaf use) '(or constant lambda-var))
                      (constant-reference-p use))
                 (ref-leaf use))
                (t
                 :many)))
        :many)))

;;; Join two optimistic leaves.
(defun join-optimistic-leaves (leaf1 leaf2)
  (cond ((null leaf1) leaf2)
        ((or (null leaf2) (eq leaf1 leaf2)) leaf1)
        (t :many)))

;;; Arbitrary. The number of times the type assumed to be returned by
;;; recursive functions can change before it stops following changes.
(defparameter *optimistic-result-change-limit* 8)

;;; Return the optimistic type of LVAR computed from the optimistic
;;; types of its uses, or NIL if it doesn't depend on them. Known
;;; functions, casts and LET variables are looked through to a DEPTH,
;;; which is zero for the arguments of local calls, as
;;; NOTE-OPTIMISTIC-CHANGE notes the changes of those only.
;;; ASSUMED-TYPE returns the type assumed for the value of a variable
;;; reference or local call, or NIL if there is none. DEPENDENT-NODE, if
;;; any, is reoptimized when a derived type used in place of looking
;;; further changes, as the optimistic type can change with it even
;;; when the types of the nodes looked through don't.
(defun lvar-optimistic-type (lvar &optional (depth 0)
                                            (assumed-type #'optimistic-assumed-node-type)
                                            dependent-node)
  (declare (function assumed-type))
  (declare (dynamic-extent assumed-type))
  (let ((type nil)
        (dependent nil))
    (do-uses (use lvar)
      (let ((use-type (node-optimistic-type use depth assumed-type
                                            dependent-node)))
        (cond (use-type
               (setf dependent t))
              (t
               (when dependent-node
                 (pushnew dependent-node (lvar-dependent-nodes lvar) :test #'eq))
               (setf use-type (single-value-type (node-derived-type use)))))
        (setf type (if type (type-union type use-type) use-type))))
    (and dependent type)))

;;; The optimistic type of an optimistic variable reference or of a
;;; call to a recursive function.
(defun optimistic-assumed-node-type (node)
  (typecase node
    (ref
     (and (optimistic-var node)
          (lambda-var-optimistic-type (ref-leaf node))))
    (combination
     (let* ((tail-set (lambda-tail-set (combination-lambda node)))
            (type (and tail-set
                       (or (tail-set-optimistic-type tail-set)
                           (and (recursive-tail-set-p tail-set)
                                (setf (tail-set-optimistic-type tail-set)
                                      *empty-type*))))))
       (and type
            (type-intersection (single-value-type type)
                               (single-value-type (node-derived-type node))))))))

(defun node-optimistic-type (node depth assumed-type dependent-node)
  (declare (function assumed-type))
  (typecase node
    (ref
     (let ((var (ref-leaf node)))
       (when (lambda-var-p var)
         (if (and (plusp depth)
                  (not (lambda-var-sets var))
                  (functional-kind-eq (lambda-var-home var) let))
             (lvar-optimistic-type (let-var-initial-value var) (1- depth)
                                   assumed-type dependent-node)
             (funcall assumed-type node)))))
    (combination
     (case (combination-kind node)
       (:local
        (funcall assumed-type node))
       (:known
        (when (plusp depth)
          ;; Type derivers may look at the arguments themselves, such
          ;; as whether they are constant, so only make up the ones
          ;; that depend on the optimistic types.
          (let* ((dependent nil)
                 (args (loop for arg in (combination-args node)
                             for type = (lvar-optimistic-type arg (1- depth)
                                                              assumed-type
                                                              dependent-node)
                             when type
                               do (setf dependent t)
                             collect (or type arg))))
            (when dependent
              ;; Type derivers expect the types the function accepts.
              (map-combination-args-and-types
               (lambda (arg type lvars &optional annotation)
                 (declare (ignore lvars annotation))
                 (let ((cell (nthcdr (position arg (combination-args node)) args)))
                   (when (ctype-p (car cell))
                     (setf (car cell) (type-intersection (car cell) type)))))
               node)
              (single-value-type
               (cond ((member *empty-type* args)
                      *empty-type*)
                     ((combination-derive-type-for-arg-types node args))
                     (t
                      (when dependent-node
                        (pushnew dependent-node (lvar-dependent-nodes (node-lvar node))
                                 :test #'eq))
                      (node-derived-type node))))))))))
    (cast
     (let ((type (and (plusp depth)
                      (lvar-optimistic-type (cast-value node) (1- depth)
                                            assumed-type dependent-node))))
       (and type
            (type-intersection type
                               (single-value-type (cast-asserted-type node))))))))

;;; True if all the values VAR can take on are known, either by
;;; binding or assignment.
(defun lambda-var-values-known-p (var)
  (declare (type lambda-var var))
  (let ((home (lambda-var-home var)))
    (and home
         (not (lambda-var-deleted var))
         (or (functional-kind-eq home let)
             (optimistic-type-propagatable-fun-p home)))))

;;; Call FUN on each lvar that VAR can take on, either by binding or
;;; assignment.
(defun map-lambda-var-values (fun var)
  (declare (function fun)
           (dynamic-extent fun)
           (type lambda-var var))
  (let* ((home (lambda-var-home var))
         (n (position var (lambda-vars home))))
    (dolist (ref (leaf-refs home))
      (unless (node-to-be-deleted-p ref)
        (let ((dest (node-dest ref)))
          (when dest
            (funcall fun (nth n (combination-args dest)))))))
    (dolist (set (lambda-var-sets var))
      (funcall fun (set-value set)))))

;;; Like MAP-LAMBDA-VAR-VALUES, but recursive on the lambda vars. If
;;; DEPENDENT, a function, is analyzed from the values of the variables
;;; looked through, it is noted as depending on them.
(defun map-lambda-var-values* (fun value seen &optional dependent)
  (declare (function fun)
           (dynamic-extent fun)
           (type (or null lvar) value))
  (let* ((use (and value (lvar-uses value)))
         (other (and (ref-p use) (ref-leaf use))))
    (cond ((memq other seen))
          ((and (lambda-var-p other)
                (lambda-var-values-known-p other))
           (push other seen)
           (map-lambda-var-values
            (lambda (value)
              (when (and dependent value)
                (pushnew dependent (lvar-dependent-nodes value) :test #'eq))
              (setf seen (map-lambda-var-values* fun value seen dependent)))
            other))
          (t
           (funcall fun value))))
  seen)

;;; Return true if ARG carries VAR forward from its own previous value
;;; rather than delivering an unrelated one. SAME is a list of
;;; variables which are aliased to VAR.
(defun optimistic-step-p (arg var &optional same)
  (flet ((assumed-type (node)
           (and (ref-p node)
                (let ((leaf (ref-leaf node)))
                  (or (eq leaf var) (memq leaf same)))
                *universal-type*)))
    (declare (dynamic-extent #'assumed-type))
    (and arg
         (lvar-optimistic-type arg *optimistic-solve-depth* #'assumed-type)
         t)))

;;; Return the optimistic type of VAR, given BASE, the union of what
;;; its arguments contribute outright, and STEPS, the lvars of the
;;; arguments that step it from its own previous value.
(defun optimistic-assumed-type (var base steps &optional same)
  (or (and steps
           ;; The steps may be values of variables VAR is a copy of,
           ;; so it is VAR's function which has to be solved again
           ;; when they change.
           (converged-var-type var base steps (lambda-var-home var) same))
      (let ((type base))
        (dolist (step steps type)
          (setf type (type-union type (lvar-type step)))))))

;;; Note that anything affected by the optimistic type of the value of
;;; NODE is pending for reanalysis.
(defun note-optimistic-change (node)
  (let* ((lvar (node-lvar node))
         (dest (and lvar (lvar-dest lvar))))
    (cond ((combination-p dest)
           (when (and (eq (combination-kind dest) :local)
                      (neq lvar (basic-combination-fun dest))
                      (not (node-to-be-deleted-p dest)))
             (let ((callee (combination-lambda dest)))
               (when callee
                 (setf (lambda-optimistic-pending callee) t)))
             (reoptimize-lvar lvar)))
          ((set-p dest)
           (let ((var (set-var dest)))
             (when (and (lambda-var-p var)
                        (lambda-var-optimistic-type var))
               (setf (lambda-optimistic-pending (lambda-var-home var)) t)))
           (reoptimize-lvar lvar)))))

;;; Compute the union of the optimistic types of every variable of FUN
;;; across all calls and update those types whenever there is a reason
;;; to do so, along with the leaves the values come from. If any types
;;; or leaves changed, we note that things have changed. Set variables
;;; are handled similarly by treating their set values like call
;;; arguments.
(defun accumulate-optimistic-arg-types (call fun)
  (declare (type basic-combination call) (type clambda fun))
  (let* ((vars (lambda-vars fun))
         (requested (shiftf (lambda-optimistic-pending fun) nil)))
    (when (and (or requested
                   (some (lambda (arg) (and arg (lvar-reoptimize arg)))
                         (basic-combination-args call))
                   (some (lambda (var) (null (lambda-var-optimistic-type var)))
                         vars))
               (optimistic-type-propagatable-fun-p fun))
      (dolist (var vars)
        (init-variable-optimistic-type var))
      (loop for var in vars
            when (lambda-var-optimistic-type var)
              do (let ((values '())
                       (same (list var))
                       (base *empty-type*)
                       (steps '())
                       (leaf nil))
                   (map-lambda-var-values
                    (lambda (arg)
                      (setf leaf (join-optimistic-leaves
                                  leaf (lvar-optimistic-leaf arg var)))
                      ;; Look through copies of other variables to
                      ;; their values.
                      (setf same (map-lambda-var-values*
                                  (lambda (value) (push value values))
                                  arg same fun)))
                    var)
                   (dolist (value values)
                     (if (optimistic-step-p value var same)
                         (push value steps)
                         (setf base (type-union base
                                                (cond ((null value) *universal-type*)
                                                      ((lvar-optimistic-type value))
                                                      (t (lvar-type value)))))))
                   (let ((new (optimistic-assumed-type var base steps same)))
                     (unless (and (type= new (lambda-var-optimistic-type var))
                                  (eq leaf (lambda-var-optimistic-leaf var)))
                       (setf (lambda-var-optimistic-type var) new
                             (lambda-var-optimistic-leaf var) leaf)
                       (mapc #'note-optimistic-change (leaf-refs var))))))))
  (values))

;;; If optimistic propagation discovers that VAR is bound to only one
;;; LEAF, then substitute it for VAR on suitable policy. LET variables
;;; are left to PROPAGATE-LET-ARGS.
(defun substitute-optimistic-leaf (var)
  (declare (type lambda-var var))
  (let ((leaf (lambda-var-optimistic-leaf var))
        (home (lambda-var-home var)))
    (when (and (leaf-p leaf)
               (leaf-refs var)
               (not (lambda-var-sets var))
               (not (and (lambda-var-p leaf)
                         (lambda-var-deleted leaf)))
               (csubtypep (leaf-type leaf) (leaf-type var))
               (let ((bind (lambda-bind home)))
                 (functional-kind-case home
                   ((let mv-let) nil)
                   (assignment (not (preserve-single-use-debug-var-p bind var)))
                   (t (policy bind (> speed debug)))))
               ;; As in PROPAGATE-LET-ARGS, don't substitute lvars
               ;; with annotations or dynamic extent.
               (let ((n (position var (lambda-vars home))))
                 (dolist (ref (leaf-refs home) t)
                   (let* ((dest (node-dest ref))
                          (arg (and (combination-p dest)
                                    (nth n (combination-args dest)))))
                     (when (or (not arg)
                               (lvar-annotations arg)
                               (lvar-dynamic-extent arg))
                       (return nil))))))
      (note-var-copy var leaf)
      (let ((component (lambda-component home)))
        (substitute-leaf-if (lambda (ref)
                              (eq (node-component ref) component))
                            leaf var)))))

;;; Solve for the result types of recursive functions in COMPONENT,
;;; and check whether any functions in COMPONENT are still waiting for
;;; the optimistic types of any of their variables to reach
;;; fixpoint. If the types have settled, publish them by propagating
;;; them to their corresponding variable refs and the references to
;;; the functions (which in turn may cause reoptimization of the
;;; component).
;;;
;;; If the optimistic type of a variable is empty, its function must
;;; be unreachable and will be cleaned up later. If the variable is
;;; only bound to one leaf, we substitute it for the variable.
(defun publish-optimistic-types (component fastp)
  (declare (type component component))
  (flet ((check (fun)
           (when (lambda-optimistic-pending fun)
             ;; Fast walks go past its calls without reanalyzing them,
             ;; so go back to them once walks are full again.
             (unless fastp
               (note-optimistic-pending fun))
             (return-from publish-optimistic-types nil)))
         (propagate (fun)
           (unless (functional-kind-eq fun deleted zombie)
             (dolist (var (lambda-vars fun))
               (let ((type (lambda-var-optimistic-type var)))
                 (when (and type (neq type *empty-type*))
                   ;; It shouldn't be possible for FUN to acquire an
                   ;; XEP once we've decided its parameters are
                   ;; eligible for optimistic type propagation.
                   (aver (not (functional-entry-fun fun)))
                   (propagate-to-refs var type)
                   (substitute-optimistic-leaf var)))))))
    (solve-optimistic-result-types component)
    (dolist (fun (component-lambdas component))
      (check fun)
      (mapc #'check (lambda-lets fun)))
    (dolist (fun (component-lambdas component))
      (propagate fun)
      (mapc #'propagate (lambda-lets fun))
      (let* ((tail-set (lambda-tail-set fun))
             (type (and tail-set (tail-set-optimistic-type tail-set))))
        (unless (member type (list nil *empty-type* *wild-type*))
          (let ((old (tail-set-recursive-type tail-set)))
            (setf (tail-set-recursive-type tail-set)
                  (if old (values-type-intersection old type) type))
            (update-tail-set-type tail-set (tail-set-type tail-set)))))))
  (values))

;;;; types of results of recursive functions

;;;; We solve for tail set types of non-tail recursive functions
;;;; optimistically so that the types are not instantly poisoned by
;;;; *WILD-TYPE*. That means starting at the empty type and
;;;; fixpointing upwards towards the least fixpoint by propagating the
;;;; type through the dataflow and widening interval types which do
;;;; not immediately converge. This is done in tandem with the
;;;; optimistic solve of the parameter types as the result type and
;;;; parameter types may depend on each other. Once the fixpoint is
;;;; reached, it is safe to publish the optimistic type.

;;; Return true if the functions of TAIL-SET use the value of a call to
;;; one of them, possibly through other functions.
(defun recursive-tail-set-p (tail-set)
  (let ((seen '()))
    (labels ((recursive-p (callee)
               (dolist (fun (tail-set-funs callee))
                 (dolist (ref (leaf-refs fun))
                   (let ((call (node-dest ref)))
                     (when (and (combination-p call)
                                (eq (combination-kind call) :local)
                                (node-lvar call)
                                (not (return-p (node-dest call))))
                       (let ((caller (lambda-tail-set (node-home-lambda call))))
                         (cond ((eq caller tail-set)
                                (return-from recursive-tail-set-p t))
                               ((and caller (not (memq caller seen)))
                                (push caller seen)
                                (recursive-p caller))))))))))
      (recursive-p tail-set)
      nil)))

;;; Solve for the types returned by recursive functions in COMPONENT
;;; and note the calls whose types changed. The results are converged
;;; starting from those without the recursive calls. If they don't
;;; converge, they are *WILD-TYPE*.
(defun solve-optimistic-result-types (component)
  (let ((tail-sets '()))
    (dolist (fun (component-lambdas component))
      (let ((tail-set (lambda-tail-set fun)))
        (when tail-set
          (pushnew tail-set tail-sets :test #'eq))))
    (let ((old (mapcar #'tail-set-optimistic-type tail-sets))
          (recursive (remove-if-not #'recursive-tail-set-p tail-sets)))
      (labels ((result-type (tail-set)
                 (let ((type *empty-type*))
                   (dolist (fun (tail-set-funs tail-set) type)
                     (let ((return (lambda-return fun)))
                       (when return
                         (let ((result-type (return-result-type return)))
                           (setf type (values-type-union
                                       type
                                       (acond ((and (or (eq result-type *empty-type*)
                                                        (type-single-value-p result-type))
                                                    (lvar-optimistic-type (return-result return)
                                                                          *optimistic-solve-depth*))
                                               (make-single-value-type it))
                                              (t
                                               result-type))))))))))
               (derive (types)
                 ;; The result types if the recursive calls return TYPES.
                 (loop for tail-set in recursive
                       for type in types
                       do (setf (tail-set-optimistic-type tail-set) type))
                 (mapcar #'result-type recursive)))
        (dolist (tail-set tail-sets)
          (setf (tail-set-optimistic-type tail-set) nil))
        (let ((types (converged-types
                      (derive (make-list (length recursive)
                                         :initial-element *empty-type*))
                      #'derive)))
          (loop for tail-set in recursive
                for type in (or types
                                (make-list (length recursive)
                                           :initial-element *wild-type*))
                for previous = (nth (position tail-set tail-sets) old)
                do (setf (tail-set-optimistic-type tail-set)
                         ;; Widen result types to guarantee convergence.
                         (let ((changes (tail-set-optimistic-changes tail-set)))
                           (cond ((or (null previous)
                                      (eq previous *empty-type*)
                                      (and (values-subtypep type previous)
                                           (values-subtypep previous type)))
                                  type)
                                 ((values-subtypep type previous)
                                  (cond ((< changes *optimistic-result-change-limit*)
                                         (incf (tail-set-optimistic-changes tail-set))
                                         type)
                                        (t
                                         previous)))
                                 ((< changes *optimistic-result-change-limit*)
                                  (incf (tail-set-optimistic-changes tail-set))
                                  (if (zerop changes)
                                      (values-type-union previous type)
                                      (widen-numeric-bounds
                                       previous
                                       (values-type-union previous type))))
                                 (t
                                  *wild-type*)))))))
      (loop for tail-set in tail-sets
            for type in old
            for new = (tail-set-optimistic-type tail-set)
            unless (if (and type new) (type= type new) (eq type new))
              do (dolist (fun (tail-set-funs tail-set))
                   (dolist (ref (leaf-refs fun))
                     (let ((call (node-dest ref)))
                       (when (combination-p call)
                         (note-optimistic-change call)))))))))

(defun count-values (call &optional min butlast)
  (loop for (arg . next) on (basic-combination-args call)
        for nvals = (nth-value 1 (values-types (lvar-derived-type arg)))
        until (and butlast (not next))
        if (eq nvals :unknown)
        do (unless min
             (return))
        else
        sum nvals))

(defun check-mv-call-arguments (call)
  (let* ((*compiler-error-context* call)
         (fun (basic-combination-fun call))
         (min-args (count-values call t)))
    (when min-args
      (multiple-value-bind (min-accepted max-accepted) (fun-type-nargs (lvar-fun-type fun))
        (when (or (not min-accepted)
                  (and max-accepted
                       (> min-args max-accepted)))
          (assert-lvar-type fun
                            (specifier-type (list 'function
                                                  (append (make-list min-args :initial-element 't)
                                                          '(&rest t))))
                            (lexenv-policy (node-lexenv call))
                            :mv-call)))
      (map-combination-args-and-types
       (lambda (arg type lvars &optional annotation)
         (declare (ignore lvars annotation))
         ;; This disturbs the order of stack pushes
         ;; (when (apply-type-annotation name arg type
         ;;                              lvars policy annotation)
         ;;   (reoptimize-lvar arg))
         (add-annotation arg
                         (make-lvar-type-annotation :type type
                                                    :source-path
                                                    (list 'detail
                                                          (lvar-all-sources arg)
                                                          (node-source-path call)))))
       call
       :defined-here t
       :unknown-keys-fun (lambda (lvars)
                           (dolist (lvar lvars)
                             (unless (types-equal-or-intersect (lvar-type lvar)
                                                               (specifier-type 'symbol))
                               (setf (basic-combination-kind call) :error)
                               (compiler-warn "Argument of type ~s cannot be used as a keyword."
                                              (type-specifier (lvar-type lvar))))))))))

;;; Return the name of a function that receives a &REST arg pre-bundled into a list.
;;; ** Using define-function-name-syntax, I may decide to rename all of these
;;;    so that (APPLY&REST FN) is consistently the name of the thing that applies FN
;;;    to an already-listified &REST arg. ***
(defun mv-call-list-helper-for-name (name node)
  (case name
    (append 'sb-impl::append-lists)
    (nconc (if (policy node (= safety 0))
               'sb-impl::nconc-lists/unsafe
               'sb-impl::nconc-lists))
    (vector 'sb-vm::apply-vector)
    (max 'sb-kernel::max-list)
    (min 'sb-kernel::min-list)
    (+ 'sb-kernel::+-list)
    (* 'sb-kernel::*-list)
    (= 'sb-kernel::=-list)
    (< 'sb-kernel::<-list)
    (> 'sb-kernel::>-list)
    (<= 'sb-kernel::<=-list)
    (>= 'sb-kernel::>=-list)))

;;; Return generalized boolean if NODE can be transformed from (APPLY #'somefun arg1 ... argN)
;;; into approximately (SOMEFUN-list `(,arg1 ,arg2 ... ,@argN)) - but without the consing
;;; implied by use of backquote in the preceding formulation.
(defun mv-call-list-transform-p (node)
  (let* ((fun (basic-combination-fun node))
         (uses (lvar-uses fun))
         (name (and (ref-p uses) (lvar-fun-name fun))))
    (mv-call-list-helper-for-name name node)))

;;; Build a form that passes LEADING-TEMPS followed by TAIL-TEMP as a single
;;; list to CALL-FN.  This is needed for situations where the user's code resembles
;;; (apply #'append arg1 arg2 other-args) - we need to construct a single list that can
;;; be passed to APPEND-LISTS.
(defun wrap-leading-apply-args (leading-temps tail-temp call-fn)
  (if leading-temps
      (let ((bundle (gensym)))
        ;; LEADING-TEMPS and TAIL-TEMP are bound outside this DX-LET,
        ;; so dynamic-extent applies only to the wrapper cons cells.
        `(dx-let ((,bundle (list* ,@leading-temps ,tail-temp)))
           ,(funcall call-fn bundle)))
      (funcall call-fn tail-temp)))

(defun ir1-optimize-mv-call-known-fun (node)
  (binding* ((helper (mv-call-list-transform-p node) :exit-if-null)
             (leading-count (count-values node nil t) :exit-if-null)
             (last-arg (car (last (basic-combination-args node))) :exit-if-null)
             (last-use (lvar-uses last-arg))
             (() (and (combination-p last-use)
                      (not (node-to-be-deleted-p last-use))
                      (ref-p (lvar-uses (combination-fun last-use)))
                      (eq (lvar-fun-name (combination-fun last-use)) 'values-list)
                      (singleton-p (combination-args last-use)))
                 :exit-if-null)
             (list-lvar (first (combination-args last-use)))
             (list-type (lvar-type list-lvar))
             (() (neq list-type *empty-type*) :exit-if-null))
    ;; Drop the synthetic LIST cast inserted by VALUES-LIST's call-type check
    ;; so the helper signals VALUES-LIST-ARGUMENT-ERROR (with its CONTINUE
    ;; restart) rather than a caller-side OBJECT-NOT-LIST-ERROR.
    (let ((list-use (lvar-uses list-lvar)))
      (when (and (cast-p list-use)
                 (null (cast-context list-use))
                 (eq (node-source-path list-use) (node-source-path last-use))
                 (type= (single-value-type (cast-asserted-type list-use))
                        (specifier-type 'list)))
        (delete-cast list-use nil)
        (setf list-type (lvar-type list-lvar))))
    ;; Replace (values-list lists) with (values lists), preserving primary-value
    ;; truncation of LISTS while giving NODE a fixed argument count.
    (change-ref-leaf (lvar-uses (combination-fun last-use))
                     (find-free-fun 'values "VALUES-LIST"))
    (setf (combination-kind last-use) :full)
    (derive-node-type last-use (make-single-value-type list-type) :from-scratch t)
    (reoptimize-node last-use)
    (with-ir1-environment-from-node node
      (let* ((leading-temps (make-gensym-list leading-count))
             (tail-temp (gensym "LIST"))
             (ignore (gensym))
             (body (wrap-leading-apply-args
                    leading-temps tail-temp
                    (lambda (arg) `(,helper ,arg))))
             (new-fun (ir1-convert-inline-lambda
                       `(lambda (&optional ,@leading-temps ,tail-temp &rest ,ignore)
                          (declare (ignore ,ignore))
                          ,body))))
        (change-ref-leaf (lvar-uses (basic-combination-fun node)) new-fun)
        (aver (eq (basic-combination-kind node) :full))
        (locall-analyze-component *current-component*)
        (aver (eq (basic-combination-kind node) :local))
        t))))

(defun ir1-optimize-mv-call (node)
  (let* ((fun (basic-combination-fun node))
         (uses (lvar-uses (basic-combination-fun node)))
         (count (count-values node)))
    (if count
        (with-ir1-environment-from-node node
          (let* ((dums (make-gensym-list count))
                 (ignore (gensym))
                 (ref-p (ref-p uses))
                 (new-fun (ir1-convert-lambda
                           `(lambda (&optional ,@dums &rest ,ignore)
                              (declare (ignore ,ignore))
                              ;; REFERENCE-LEAF does a better job referencing
                              ;; DEFINED-FUNs than just using the LVAR.
                              ,(cond (ref-p
                                      `(%funcall ,(ref-leaf uses) ,@dums))
                                     (t
                                      `(%funcall-lvar ,fun ,@dums)))))))
            (cond (ref-p
                   (change-ref-leaf uses new-fun))
                  (t
                   (reoptimize-lvar fun)
                   (setf (basic-combination-fun node)
                         (insert-ref-before new-fun node))))
            (aver (eq (basic-combination-kind node) :full))
            (locall-analyze-component *current-component*)
            (aver (eq (basic-combination-kind node) :local))))
        ;; The total argument count is not known, but try rewriting known
        ;; variadic APPLYs to constant-stack helpers; otherwise check the
        ;; known values for conflicts.
        (unless (ir1-optimize-mv-call-known-fun node)
          (check-mv-call-arguments node))))
  (values))

;;; m-v-bind where the form's lvar has multiple uses cannot be
;;; converted to LET in general, see SUBSTITUTE-SINGLE-USE-LVAR for an
;;; example why.
;;; But removing unused variables allows some optimizations to proceed.
;;;
;;; UNKNOWN-VALUES means some of the uses produce something other
;;; than a single value. Don't remove any values from the VALUES
;;; calls, but replace them with NILs in that case.
(defun remove-unused-vars-in-mv-bind (uses fun &optional unknown-values)
  (let ((vars (lambda-vars fun)))
    (loop for use in uses
          do
          (flet ((make-nil (&optional (lvar (make-lvar use)))
                   ;; Reference NIL for unsupplied arguments
                   (with-ir1-environment-from-node use
                     (let* ((node-prev (node-prev use))
                            (ctran (make-ctran)))
                       (setf (ctran-next node-prev) nil)
                       (reference-constant node-prev ctran lvar nil)
                       (link-node-to-previous-ctran use ctran)
                       lvar))))
            (cond ((and (combination-p use)
                        (eq (lvar-fun-name (combination-fun use))
                            'values))
                   (let* ((vars vars)
                          (args (combination-args use))
                          (new-args
                            (loop while (or vars args)
                                  when
                                  (let ((arg (pop args))
                                        (var (pop vars)))
                                    (cond ((not arg)
                                           (make-nil))
                                          ((and var
                                                (leaf-refs var))
                                           arg)
                                          (t
                                           (flush-dest arg)
                                           (if unknown-values
                                               (make-nil)
                                               nil))))
                                  collect it)))
                     (setf (combination-args use) new-args)
                     (derive-node-type use
                                       (make-values-type (mapcar #'lvar-type new-args))
                                       :from-scratch t)
                     (reoptimize-node use)))
                  ;; Doesn't return a single value, nothing can be done about that
                  ((and unknown-values
                        (not (type-single-value-p (node-derived-type use)))))
                  ;; single-value returning forms
                  ((leaf-refs (car vars))) ;; the first value is used, nothing to do
                  ((exit-p use)
                   (let ((value (exit-value use)))
                     (flush-dest value)
                     (setf (exit-value use) (make-nil))
                     (replace-node-type use (values-specifier-type '(values null &optional)))))
                  (t
                   ;; A single NIL will do
                   (let ((lvar (node-lvar use)))
                     (delete-lvar-use use)
                     (make-nil lvar))))))
    (unless unknown-values
      (setf (lambda-vars fun)
            (remove-if-not #'leaf-refs (lambda-vars fun))))))

;;; If we see:
;;;    (multiple-value-bind
;;;     (x y)
;;;     (values xx yy)
;;;      ...)
;;; Convert to:
;;;    (let ((x xx)
;;;          (y yy))
;;;      ...)
;;; (multiple-value-bind (unused y) (if c (values 1 2) (values 3 4)))
;;; to (let ((y (if c (values 2) (values 4)))))
;;;
;;; (multiple-value-bind (unused y z) (if c (values 1 2 3) (values 4 5)))
;;; to
;;; (multiple-value-bind (y z) (if c (values 2 3) (values 5 nil)))
;;;
;;; (multiple-value-bind (unused y) (if c unknown (values 3 4)))
;;; to
;;; (multiple-value-bind (unused y) (if c unknown (values nil 4)))
(defun convert-mv-bind-to-let (call)
  (declare (type mv-combination call))
  (let* ((args (basic-combination-args call))
         (uses (ensure-list (lvar-uses (first args))))
         (fun-lvar (mv-combination-fun call))
         (fun (ref-leaf (lvar-uses fun-lvar)))
         (vars (lambda-vars fun))
         (n-used-vars (count-if #'leaf-refs vars))
         (nvars (length vars))
         (multiple-uses (cdr uses))
         unknown-values)
    (cond ((or (cdr args)
               (not
                (if multiple-uses
                    (loop with known-values
                          for use in uses
                          do (if (or (and (combination-p use)
                                          (eq (lvar-fun-name (combination-fun use))
                                              'values))
                                     (type-single-value-p (node-derived-type use)))
                                 (setf known-values t)
                                 (setf unknown-values t))
                             ;; At least some values have to be known,
                             ;; otherwise there's nothing to remove.
                          finally (return known-values))
                    (loop for use in uses
                          always (or (and (combination-p use)
                                          (eq (lvar-fun-name (combination-fun use))
                                              'values))
                                     (type-single-value-p (node-derived-type use))))))
               ;; TODO: make mv-combination functions handle replacing
               ;; unused variables with NIL and then this can work
               ;; properly.
               unknown-values)
           nil)
          ((and multiple-uses
                (or unknown-values
                    (/= nvars n-used-vars 1)))
           (remove-unused-vars-in-mv-bind uses fun unknown-values))
          ((or (not multiple-uses)
               (= n-used-vars 1))
           (with-ir1-environment-from-node call
             (let* ((new-call (make-combination fun-lvar))
                    (new-lvars (loop repeat (if multiple-uses
                                                1
                                                nvars)
                                     collect (make-lvar new-call))))
               (setf (functional-kind fun) (functional-kind-attributes let))
               (setf (combination-kind new-call) :local)
               (setf (combination-args new-call) new-lvars)
               (setf (lvar-dest fun-lvar) new-call)
               (insert-node-before call new-call)
               (unlink-node call)
               (cond (multiple-uses
                      (remove-unused-vars-in-mv-bind uses fun)
                      (substitute-lvar-uses (car new-lvars) (car args) nil))
                     ((flet ((handle (use args types)
                               (let ((lvars new-lvars))
                                 (loop while (and args lvars)
                                       do
                                       (let ((arg (pop args))
                                             (new-lvar (pop lvars))
                                             (type (pop types)))
                                         (when (and type
                                                    (not (type-asserted-p arg type)))
                                           ;; Propagate derived types from the VALUES call to its args:
                                           ;; transforms can leave the VALUES call with a better type
                                           ;; than its args have, so make sure not to throw that away.
                                           (do-uses (node arg)
                                             (derive-node-type node type)))
                                         (substitute-lvar-uses new-lvar arg nil)))
                                 ;; Discard unused arguments
                                 (loop for arg in args
                                       do (flush-dest arg))
                                 ;; Reference NIL for unsupplied arguments
                                 (when lvars
                                   (with-ir1-environment-from-node use
                                     (let ((node-prev (node-prev use)))
                                       (setf (node-prev use) nil)
                                       (setf (ctran-next node-prev) nil)
                                       (loop for lvar in lvars
                                             for prev = node-prev then ctran
                                             for ctran = (make-ctran)
                                             do
                                             (reference-constant prev ctran lvar nil)
                                             finally
                                             (link-node-to-previous-ctran use ctran))))))))
                        (loop for use in uses
                              do
                              (cond ((and (combination-p use)
                                          (eq (lvar-fun-name (combination-fun use))
                                              'values))
                                     (handle use (combination-args use)
                                             (values-type-types (node-derived-type use)))
                                     (flush-dest (combination-fun use))
                                     (unlink-node use))
                                    (t
                                     (handle use args nil)))))))
               (propagate-to-args new-call fun)
               (reoptimize-call new-call)))
           t))))

;;; TODO:
;;; - CAST chains;
(defun delete-cast (cast &optional (derive-use-types t))
  (declare (type cast cast))
  (let ((value (cast-value cast))
        (lvar (cast-lvar cast)))
    (when (and derive-use-types
               (not (array-index-cast-p cast)))
      ;; Normally the types are the same, as the cast gets its derived
      ;; type from the lvar, but it may get a different type when an
      ;; inlined function with a derived type is let-converted.
      (let ((type (node-derived-type cast)))
        (do-uses (node value)
          (derive-node-type node type))))
    (delete-filter cast lvar value)
    (when lvar
      (reoptimize-lvar lvar)
      (when (lvar-single-value-p lvar)
        (note-single-valuified-lvar lvar)))
    (values)))

(defun compile-time-type-error-context (context cast)
  (declare (ignorable cast))
  #+sb-xc-host context
  #-sb-xc-host
  (source-to-string
   ;; DEFUN FOO => FOO. This loses a bit of context
   ;; if FOO was redefined but the error is much easier to
   ;; comprehend. We should do something similar for local functions
   ;; once their source form is something more informative than (NAME
   ;; LAMBDA-LIST BODY).
   (let* ((lambda (node-home-lambda cast))
          (fun (or (lambda-optional-dispatch lambda) lambda)))
     (if (and (typep context '(cons (eql function) (cons t null)))
              (eq (second context) (functional-inline-expansion fun))
              (leaf-has-source-name-p fun))
         (leaf-source-name fun)
         context))))

;;; Delete or move around casts when possible
(defun maybe-delete-cast (cast)
  (let ((lvar (cast-lvar cast))
        (value (cast-value cast))
        (asserted (cast-asserted-type cast)))
    (cond ((delay-p cast)
           (unless (policy cast (>= insert-debug-catch 2)) ;; used to defeat TCO
             (when (do-uses (use value t)
                     (unless (and (immediately-used-p value use)
                                  (not (and (combination-p use)
                                            (unboxed-specialized-return-p (combination-fun-debug-name use)))))
                       (return)))
               (delete-cast cast)
               t)))
          ((or (values-subtypep (lvar-derived-type value) asserted)
               (and (fun-type-p asserted)
                    (let ((uses (lvar-uses value)))
                      (when (ref-p uses)
                        (let ((fun (ref-leaf uses)))
                          (when (and (functional-p fun)
                                     (functional-entry-fun fun))
                            ;; FIXME: is it important to compute this once?
                            (csubtypep (definition-type (functional-entry-fun fun))
                                       asserted)))))))
           (delete-cast cast)
           t)
          ((and (listp (lvar-uses value))
                (not (eq (cast-type-to-check cast) *wild-type*)))
           ;; Turn (the vector (if x y #())) into
           ;; (if x (the vector y) #())
           (let ((ctran (node-next cast))
                 (dest (and lvar
                            (lvar-dest lvar)))
                 next-block
                 good-types-not-immediately-used
                 bad-use
                 multiple-bad-uses)
             (collect ((merges))
               (do-uses (use value)
                 (let ((type (node-derived-type use)))
                   (when (and (or (and (neq type *empty-type*)
                                       (values-subtypep type asserted))
                                  (progn (if bad-use
                                             (setf multiple-bad-uses t)
                                             (setf bad-use use))
                                         nil))
                              (or (immediately-used-p value use)
                                  (progn (when (almost-immediately-used-p value use :flushable t)
                                           (setf good-types-not-immediately-used t))
                                         nil)))
                     (unless next-block
                       (when ctran (ensure-block-start ctran))
                       (setq next-block (first (block-succ (node-block cast))))
                       (ensure-block-start (node-prev cast))
                       (reoptimize-lvar lvar)
                       (setf (lvar-%derived-type value) nil))
                     (%delete-lvar-use use)
                     (add-lvar-use use lvar)
                     (unlink-blocks (node-block use) (node-block cast))
                     (link-blocks (node-block use) next-block)
                     ;; At least one use is good, downgrade any possible
                     ;; type conflicts to style warnings.
                     (setf (cast-silent-conflict cast) :style-warning)
                     (when (and (return-p dest)
                                (basic-combination-p use)
                                (eq (basic-combination-kind use) :local))
                       (merges use)))))
               (dolist (use (merges))
                 (merge-tail-sets use)))
             ;; Can't move a use with a fitting type directly after
             ;; the cast if there are intermediate nodes between the
             ;; use and the cast. But if only one use has a bad type the
             ;; cast can be moved to that use.
             (when (and good-types-not-immediately-used
                        (not multiple-bad-uses))
               (let* ((new-type (values-type-intersection (if (exit-p bad-use)
                                                              (lvar-derived-type (exit-value bad-use))
                                                              (lvar-derived-type value))
                                                          asserted))
                      (new-cast (cond ((exit-p bad-use)
                                       (setf (node-derived-type bad-use) new-type)
                                       (assert-lvar-type (exit-value bad-use) asserted (lexenv-policy (node-lexenv cast))
                                                         (cast-context cast)
                                                         t))
                                      (t
                                       (assert-node-type bad-use asserted (lexenv-policy (node-lexenv cast))
                                                         (cast-context cast)
                                                         t)))))
                 (setf (cast-silent-conflict new-cast) :style-warning
                       (node-source-path new-cast) (node-source-path cast)
                       (node-derived-type new-cast) new-type))
               (delete-filter cast lvar value)
               t))))))

(defun ir1-optimize-cast (cast)
  (declare (type cast cast))
  (unless (maybe-delete-cast cast)
    (let* ((value (cast-value cast))
           (atype (cast-asserted-type cast))
           (value-type (lvar-derived-type value))
           (int (values-type-intersection value-type atype)))
      (derive-node-type cast int)
      (cond ((or (neq int *empty-type*)
                 (eq value-type *empty-type*))
             (when (fun-type-p atype)
               (let ((use (lvar-uses value)))
                 (when (ref-p use)
                   (let ((lambda (ref-leaf use)))
                     (when (functional-p lambda)
                       (let ((entry (or (functional-entry-fun lambda)
                                        lambda)))
                         (when (not (eq (leaf-where-from entry) :declared))
                           (assert-definition-type entry (fun-type-from-lambda atype entry))
                           (setf (leaf-where-from entry) :declared)))))))))
            ((and (eq atype *empty-type*)
                  (basic-combination-p (lvar-uses value)))
             (insert-code cast `(nil-fun-returned-error ',(combination-fun-debug-name (lvar-uses value))))
             (setf (cast-%type-check cast) nil))
            (t
             (let* ((source-form (node-source-form cast))
                    (detail (lvar-all-sources (cast-value cast)))
                    (context (cast-context cast))
                    (context (if (local-call-context-p context)
                                 (local-call-context-var context)
                                 context))
                    (lvar (node-lvar cast))
                    (bad-type value-type)
                    bad-uses)
               ;; Is the mismatch coming from some inlined function which has good uses?
               (when (and lvar
                          (eq (cast-silent-conflict cast) :style-warning)
                          (block common
                            (do-uses (bad-use value)
                              (unless (cast-ignore-nil-use bad-use atype)
                                (do-uses (good-use lvar)
                                  (unless (eq good-use cast)
                                    (let ((common (common-inline-point bad-use good-use)))
                                      (unless (and common
                                                   (cast-mismatch-from-inlined-p cast common))
                                        (push bad-use bad-uses)))))))
                            t))
                 (cond (bad-uses
                        (setf detail (lvar-uses-all-sources bad-uses)
                              bad-type (reduce #'values-type-union bad-uses :key #'node-derived-type)))
                       (t
                        (setf (cast-silent-conflict cast) t))))
               (when (or (not (cast-silent-conflict cast))
                         (and (eq (cast-silent-conflict cast) :style-warning)
                              (not (cast-single-value-p cast))
                              (setf context :multiple-values)))
                 (filter-lvar
                  value
                  (if (cast-single-value-p cast)
                      (lambda (dummy) `(list ,dummy))
                      (lambda (dummy) `(multiple-value-call #'list ,dummy)))))

               (when (typep context '(cons (eql :restart)))
                 ;; FIXME: Can't restart because the error calls do not return.
                 (pop context))

               (filter-lvar
                (cast-value cast)
                (if (cast-silent-conflict cast)
                    (lambda (dummy)
                      (let ((dummy-sym (gensym)))
                        `(let ((,dummy-sym ,dummy))
                           ,@(and (eq (cast-silent-conflict cast) :style-warning)
                                  `((%compile-time-type-style-warn ,dummy-sym
                                                                   ',(type-specifier atype)
                                                                   ',(type-specifier bad-type)
                                                                   ',detail
                                                                   ',(compile-time-type-error-context source-form cast)
                                                                   ',context)))
                           ,(internal-type-error-call dummy-sym atype context)
                           ,dummy-sym)))
                    (lambda (dummy)
                      `(%compile-time-type-error ,dummy
                                                 ',(type-specifier atype)
                                                 ',(type-specifier value-type)
                                                 ',detail
                                                 ',(compile-time-type-error-context source-form cast)
                                                 ',context))))
               ;; maybe-terminate-block during ir1-convert (in filter-lvar) doesn't
               ;; properly terminate blocks for NIL returning functions, do it manually here.
               (setq value (cast-value cast))
               (derive-node-type (lvar-uses value) *empty-type*)
               (maybe-terminate-block (lvar-uses value) nil))
             (return-from ir1-optimize-cast)))
      (when (eq (node-derived-type cast) *empty-type*)
        (maybe-terminate-block cast nil))

      (when (and (cast-%type-check cast)
                 (values-subtypep value-type
                                  (cast-type-to-check cast)))
        (setf (cast-%type-check cast) nil))
      (setf (node-reoptimize cast) nil))))

(defun cast-type-check (cast)
  (declare (type cast cast))
  (let ((check (cast-%type-check cast)))
    (if (and check
             (node-reoptimize cast)
             (values-subtypep (lvar-derived-type (cast-value cast))
                              (cast-type-to-check cast)))
        (setf (cast-%type-check cast) nil)
        check)))
