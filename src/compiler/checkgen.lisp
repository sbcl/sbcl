;;;; This file implements type check generation. This is a phase that
;;;; runs at the very end of IR1. If a type check is too complex for
;;;; the back end to directly emit in-line, then we transform the check
;;;; into an explicit conditional using TYPEP.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

(defun weaken-integer-type (type &key range-only)
  ;; FIXME: Our canonicalization isn't quite ideal for this. We get
  ;; types such as:
  ;;
  ;;      (OR (AND (SATISFIES FOO) (INTEGER -100 -50))
  ;;          (AND (SATISFIES FOO) (INTEGER 100 200)))
  ;;
  ;; here, and weakening that into
  ;;
  ;;     (AND (SATISFIES FOO) (INTEGER -100 200))
  ;;
  ;; is too much work to do here ... but if we canonicalized things
  ;; differently, we could get it for free with trivial changes here.
  (labels ((weaken-integer-type-part (type base)
             (cond ((intersection-type-p type)
                    (let ((new (specifier-type base)))
                      (dolist (part (intersection-type-types type))
                        (when (if range-only
                                  (numeric-type-p part)
                                  (not (unknown-type-p part)))
                          (setf new (type-intersection
                                     new (weaken-integer-type-part part t)))))
                      new))
                   ((union-type-p type)
                    (let ((low t) (high t) (rest *empty-type*))
                      (flet ((maximize (bound)
                               (if (and bound high)
                                   (setf high (if (eq t high)
                                                  bound
                                                  (max high bound)))
                                   (setf high nil)))
                             (minimize (bound)
                               (if (and bound low)
                                   (setf low (if (eq t low)
                                                 bound
                                                 (min low bound)))
                                   (setf low nil))))
                        (dolist (part (union-type-types type))
                          (let ((weak (weaken-integer-type-part part t)))
                            (cond ((numeric-type-p weak)
                                   (minimize (numeric-type-low weak))
                                   (maximize (numeric-type-high weak)))
                                  ((not range-only)
                                   (setf rest (type-union rest weak)))))))
                      (if (eq t low)
                          rest
                          (type-union rest
                                      (make-numeric-type 'integer low high)))))
                   (t
                    type))))
    (weaken-integer-type-part type 'integer)))

(defun-cached
    (weaken-type :hash-bits 7 :hash-function #'sb-kernel::type-%bits)
    ((type eq))
  (declare (type ctype type))
  (cond ((named-type-p type)
         type)
        ((csubtypep type (specifier-type 'integer))
         ;; Simple range checks are not that expensive, and we *don't*
         ;; want to accidentally lose e.g. array bounds checks due to
         ;; weakening, so for integer types we simply collapse all
         ;; ranges into one.
         (weaken-integer-type type))
        #+sb-unicode
        ((csubtypep type (specifier-type 'base-char))
         ;; Don't want to be putting CHARACTERs into BASE-STRINGs.
         (specifier-type 'base-char))
        (t
         type)))

(defun weaken-values-type (type)
  (declare (type ctype type))
  (cond ((eq type *wild-type*) type)
        ((not (values-type-p type))
         (weaken-type type))
        (t
         (make-values-type (mapcar #'weaken-type (values-type-required type))
                           (mapcar #'weaken-type (values-type-optional type))
                           (acond ((values-type-rest type) (weaken-type it)))))))

;;;; checking strategy determination

;;; Return the type we should test for when we really want to check
;;; for TYPE. If type checking policy is "fast", then we return a
;;; weaker type if it is easier to check. First we try the defined
;;; type weakenings, then look for any predicate that is cheaper.
(defun maybe-weaken-check (type policy)
  (declare (type ctype type))
  (let ((policy (policy policy type-check)))
    (if (zerop policy)
        *wild-type*
        (typecase type
          ;; Can't do much functional type checking at run-time
          (fun-designator-type
           (specifier-type 'function-designator))
          (fun-type
           (specifier-type 'function))
          (t
           (ecase policy
             (2 (weaken-values-type type))
             (3 type)))))))

(defun lvar-types-to-check (types original-types n-required)
  (loop for type in types
        for original in original-types
        for i from 0
        collect (list (if (>= i n-required)
                          (type-union original (specifier-type 'null))
                          original)
                      type)))

;;; Determine if CAST can be checked.
;;; We may check only fixed number of values; in any case the number
;;; of generated values is trusted. If we know the number of produced
;;; values, all of them are checked; otherwise if we know the number
;;; of consumed -- only they are checked; otherwise the check is not
;;; performed.

;;; In the types are checkable it returns :SIMPLE and the second value
;;; of the form:
;;;    (NOT-P TYPE ORIGINAL-TYPE)
;;;
;;; If true, the NOT-P flag indicates a test that the corresponding
;;; value is *not* of the specified TYPE. ORIGINAL-TYPE is the type
;;; asserted on this value in the lvar, for use in error
;;; messages. When NOT-P is true, this will be different from TYPE.
;;;
;;; This allows us to take what has been proven about CAST's argument
;;; type into consideration. If it is cheaper to test for the
;;; difference between the derived type and the asserted type, then we
;;; check for the negation of this type instead.
(defun cast-check-types (cast)
  (declare (type cast cast))
  (let* ((ctype (coerce-to-values (cast-type-to-check cast)))
         (atype (coerce-to-values (cast-asserted-type cast)))
         (dtype (node-derived-type cast))
         (lvar (node-lvar cast))
         (value (cast-value cast))
         (dest (and lvar (lvar-dest lvar)))
         mv-vars
         (n-required (if (values-type-p dtype)
                         (length (values-type-required dtype))
                         (return-from cast-check-types
                           (values :simple (aver (eq dtype *empty-type*))))))
         (optional-p (or (values-type-optional atype)
                         (and (values-type-rest atype)
                              (not (eq (values-type-rest atype) *universal-type*)))))
         (n-asserted (length (values-type-required atype)))
         (fixed-dtype (and (null (values-type-optional dtype))
                          (not (values-type-rest dtype))))
         (mismatching-uses
           (and fixed-dtype
                (or (and (plusp n-required)
                         (listp (lvar-uses value))
                         (do-uses (use value nil)
                           (let ((type (node-derived-type use)))
                             (when (and (values-type-p type)
                                        (null (values-type-optional type))
                                        (not (values-type-rest type))
                                        (not (eql (length (values-type-required type))
                                                  n-required)))
                               (return t)))))
                    ;; An optional was erased due to an incompatible type
                    (and optional-p
                         (let ((type (lvar-derived-type value)))
                           (and (values-type-p type)
                                (or (values-type-optional type)
                                    (values-type-rest type)))))))))
    (aver (not (eq ctype *wild-type*)))
    (labels ((null-accepting (type)
               (types-equal-or-intersect type (specifier-type 'null)))
             (unsupplied-ok ()
               (or (not optional-p)
                   (and (every #'null-accepting
                               (values-type-optional atype))
                        (or (not (values-type-rest atype))
                            (eq (values-type-rest atype) *universal-type*))))))
      (cond ((and fixed-dtype
                  (not mismatching-uses))
             ;; we [almost] know how many values are produced
             (values :simple
                     (lvar-types-to-check (values-type-out ctype n-required)
                                          (values-type-out atype n-required)
                                          n-required)))
            ((and (lvar-single-value-p lvar)
                  (unsupplied-ok))
             ;; exactly one value is consumed
             (principal-lvar-single-valuify lvar)
             (if (and (= n-asserted 1)
                      (not optional-p))
                 (values :simple (lvar-types-to-check (list (single-value-type ctype))
                                                      (list (single-value-type atype))
                                                      n-required))
                 (let ((n (+ n-asserted
                             (length (values-type-optional atype)))))
                   (values :simple (lvar-types-to-check (values-type-out ctype n)
                                                        (values-type-out atype n)
                                                        n)))))
            ((and (unsupplied-ok)
                  (mv-combination-p dest)
                  (eq (basic-combination-kind dest) :local)
                  (lvar-uses (mv-combination-fun dest))
                  (singleton-p (mv-combination-args dest))
                  (let ((fun-ref (lvar-use (mv-combination-fun dest))))
                    (setf mv-vars (lambda-vars (ref-leaf fun-ref)))))
             (let* ((n-bound (length mv-vars))
                    (n (max n-bound
                            (+ n-asserted
                               (length (values-type-optional atype))))))
               ;; we know the number of consumed values
               (values :simple (lvar-types-to-check (values-type-out ctype n)
                                                    (values-type-out atype n)
                                                    n))))
            (t
             (values :hairy (list ctype atype)))))))

(defun call-full-like-p (call)
  (declare (type basic-combination call))
  (let ((kind (basic-combination-kind call)))
    (or (eq kind :full)
        (eq kind :unknown-keys)
        (and (eq kind :known)
             (let ((info (basic-combination-fun-info call)))
               (or (eq (fun-info-externally-checkable-type info) :full)
                   (and
                    (not (fun-info-ir2-convert info))
                    (not (fun-info-ltn-annotate info))
                    (dolist (template (fun-info-templates info) t)
                      (when (eq (template-ltn-policy template) :fast-safe)
                        (when (valid-fun-use call (template-type template))
                          (return)))))
                   (and (eq (lvar-fun-name (basic-combination-fun call) t) '%%primitive)
                        (let* ((vop-info (lvar-value (car (basic-combination-args call))))
                               (mask (vop-info-check-type vop-info)))
                          (when (plusp mask)
                           (values mask
                                   (car (vop-info-translate vop-info))))))))))))

;;; If LVAR is an argument of a function, return a type which the
;;; function checks LVAR for.
(defun lvar-externally-checkable-type (lvar context)
  (declare (type lvar lvar))
  (let ((dest (lvar-dest lvar)))
    (when (basic-combination-p dest)
      (multiple-value-bind (full-p %%primitive-name) (call-full-like-p dest)
        (cond (%%primitive-name
               (unless context
                 (let ((arg (1- (position lvar (basic-combination-args dest)))))
                   (when (logbitp arg full-p)
                     (return-from lvar-externally-checkable-type
                       (coerce-to-values
                        (nth arg (fun-type-required (info :function :type %%primitive-name)))))))))
              (full-p
               (let ((info (and (eq (basic-combination-kind dest) :known)
                                (basic-combination-fun-info dest))))
                 (when (and info
                            (functionp (fun-info-externally-checkable-type info)))
                   (let ((type (funcall (fun-info-externally-checkable-type info) dest lvar context)))
                     (unless (eq type :next)
                       (return-from lvar-externally-checkable-type
                         (if type
                             (coerce-to-values type)
                             *wild-type*)))))
                 (unless context
                  (map-combination-args-and-types
                   (lambda (arg type &rest args)
                     (declare (ignore args))
                     (when (eq arg lvar)
                       (return-from lvar-externally-checkable-type
                         (coerce-to-values type))))
                   dest
                   :defined-here t :asserted-type t)))))))
    *wild-type*))

;;; Return T is the cast appears to be from the declaration of the callee,
;;; and should be checked externally -- that is, by the callee and not the caller.
(defun cast-externally-checkable-p (cast)
  (declare (type cast cast))
  (multiple-value-bind (dest lvar ref) (immediately-used-let-dest cast :single-ref t)
    (let* ((context
             ;; Don't remove casts with a context
             (and
              (cast-context cast)
              (policy cast (or (> debug 1)
                               (and (> debug 0)
                                    (>= debug speed))))
              (cast-context cast)))
           (checkable
             (cond ((and (basic-combination-p dest)
                         ;; Unboxed XEPs don't check their arguments.
                         (let ((specialization
                                 (fname-call-specialization
                                  (lvar-fun-name (basic-combination-fun dest)))))
                           (or (not specialization)
                               (eq (car specialization) '&key)))
                         (or (not (basic-combination-fun-info dest))
                             ;; fixed-args functions do not check their arguments.
                             (not (ir1-attributep (fun-info-attributes (basic-combination-fun-info dest))
                                                  fixed-args
                                                  always-translatable))))
                    (unless (and (policy dest (= debug 3)) ;; don't trust declared types if debug=3
                                 (let ((leaf (nth-value 2 (lvar-fun-type (basic-combination-fun dest)))))
                                   (and leaf
                                        (memq (leaf-where-from leaf) '(:declared-verify :defined-here)))))
                      (values-subtypep (lvar-externally-checkable-type lvar context)
                                       (cast-type-to-check cast))))
                   ;; Two consecutive casts
                   ((and (not context)
                         (cast-p dest)
                         (cast-type-check dest)
                         (atom (lvar-uses (node-lvar cast)))
                         (atom (lvar-uses (cast-value dest))))
                    (flet ((compatible-length-p (type1 type2)
                             (cond ((and (values-type-p type1)
                                         (values-type-p type2)
                                         (= (length (values-type-required type1))
                                            (length (values-type-required type2)))
                                         (= (length (values-type-optional type1))
                                            (length (values-type-optional type2)))
                                         (eql (values-type-rest type1)
                                              (values-type-rest type2)))
                                    'values)
                                   ((not (or (values-type-p type1)
                                             (values-type-p type2)))))))
                     (let* ((asserted-type (cast-asserted-type cast))
                            (dest-asserted-type (cast-asserted-type dest))
                            (compatible-p (compatible-length-p asserted-type dest-asserted-type))
                            (subtypep
                              (case compatible-p
                                (values
                                 (values-subtypep dest-asserted-type asserted-type))
                                ((t)
                                 (csubtypep dest-asserted-type asserted-type)))))
                       (cond (subtypep
                              ;; Turn (the fixnum (the integer x)) into (the fixnum x)
                              (or (cast-externally-checkable-p dest)
                                  (setf (cast-asserted-type cast) (cast-asserted-type dest)
                                        (cast-type-to-check cast) (cast-type-to-check dest)
                                        (cast-%type-check dest) nil)))
                             (compatible-p
                              ;; Turn (the integer (the (real 0 5))) into (the (integer 0 5))
                              (let ((int (case compatible-p
                                           (values
                                            (values-type-intersection dest-asserted-type asserted-type))
                                           ((t)
                                            (type-intersection dest-asserted-type asserted-type)))))
                                (unless (or (eq int *empty-type*)
                                            (not (compatible-length-p int dest-asserted-type))
                                            (not (compatible-length-p int asserted-type)))
                                  (setf (cast-asserted-type cast) int
                                        (cast-type-to-check cast) int
                                        (node-derived-type cast) (node-derived-type dest)
                                        (cast-%type-check dest) nil)))))))))))
      (when checkable
        (when ref
          ;; If it's a VOP that does the type check then it might not do anything if the incoming
          ;; lvar has the right type.
          ;; Which happens for a cast fed through a variable.
          (replace-node-type cast (lvar-derived-type (cast-value cast)))
          (replace-node-type ref (make-single-value-type (lvar-type (cast-lvar cast)))))
        checkable))))

;; Type specifiers handled by the general-purpose MAKE-TYPE-CHECK-FORM are often
;; trivial enough to have an internal error number assigned to them that can be
;; used in lieu of OBJECT-NOT-TYPE-ERROR. On x86-64 this saves 16 bytes: 1 word
;; for the symbol in the function's constant area, a MOV instruction to load it,
;; and an SC+OFFSET in the error trap.
(defglobal **type-spec-interr-symbols**
    (let* ((entries
            ;; read-time-eval so that during cold-init we can recreate the
            ;; table using the target's sxhash function, but without relying
            ;; on readiness of the type system for parsing/unparsing specifiers.
            #.(map 'vector
                   (lambda (entry)
                     (cons (type-specifier (specifier-type (car entry)))
                           (cadr entry)))
                   (remove-if (lambda (spec)
                                (or (stringp spec)
                                    (typep spec '(cons (eql or)))))
                              sb-c:+backend-internal-errors+
                              :key #'car)))
           ;; This is effectively a compact read-only binned hashtable.
           (hashtable (make-array (logior (length entries) 1)
                                  :initial-element nil)))
        (map nil
             (lambda (entry)
               (let* ((canon-type (car entry))
                      (bucket (mod (cl:sxhash canon-type) (length hashtable))))
                 (push entry (svref hashtable bucket))))
             entries)
      hashtable))

(defglobal **type-spec-unions-interr-symbols**
    #.(map 'vector
           (lambda (entry)
             (cons (type-specifier (specifier-type (car entry)))
                   (cadr entry)))
           (remove-if-not (lambda (spec)
                            (typep spec '(cons (eql or))))
                          sb-c:+backend-internal-errors+
                          :key #'car)))
(declaim (simple-vector **type-spec-unions-interr-symbols**))

;;; Different order of elements in (OR ...) specs make the hash-table
;;; approach inssuficient.
(defun %interr-symbol-for-union-type-spec (spec)
  (let* ((spec (cdr spec))
         (length (length spec))
         (bit-map (if (> length sb-vm:n-fixnum-bits)
                      (return-from %interr-symbol-for-union-type-spec)
                      (1- (ash 1 (truly-the (integer 1 #.sb-vm:n-fixnum-bits)
                                            length))))))
    (declare (list spec))
    (loop for entry across **type-spec-unions-interr-symbols**
          when
          (let ((current-map bit-map))
            ;; Check that each element is present and mark it in the bit map,
            ;; at the end if the map is zero the specs match.
            (declare (type fixnum current-map))
            (loop for element in (cdar entry)
                  for position = (position element spec :test #'equal)
                  always position
                  do
                  (setf (ldb (byte 1 (truly-the (integer 0 (#.sb-vm:n-fixnum-bits))
                                                position))
                             current-map)
                        0))
            (zerop current-map))
          return (cdr entry))))

(defun %interr-symbol-for-type-spec (spec)
  (let ((table **type-spec-interr-symbols**))
    (if (typep spec '(cons (eql or)))
        (%interr-symbol-for-union-type-spec spec)
        (cdr (assoc spec (svref table (rem (cl:sxhash spec) (length table)))
                    :test #'equal)))))
#+nil ; some meta-analysis to decide what types should be in "generic/interr"
(progn
  (defvar *checkgen-used-types* (make-hash-table :test 'equal))
  (defun interr-symbol-for-type-spec (spec)
    (let ((answer (%interr-symbol-for-type-spec spec))
          (meta (gethash spec *checkgen-used-types*)))
      ;; spec -> (count . primitive-p)
      (if meta
          (incf (car meta))
          (setf (gethash spec *checkgen-used-types*) (cons 1 answer)))
      answer)))

(defun internal-type-error-call (var type &optional context)
  (let* ((external-spec (if (ctype-p type)
                            (type-specifier type)
                            type))
         (interr-symbol
           (%interr-symbol-for-type-spec external-spec)))
    (if interr-symbol
        `(%type-check-error/c ,var ',interr-symbol ',context)
        `(%type-check-error
          ,var
          ',(typecase type
              ;; These are already loaded into the constants vector
              (structure-classoid
               ;; Can't use CLASSOID-LAYOUT as it may mismatch due to redefinition
               (info :type :compiler-layout (classoid-name type)))
              (standard-classoid
               (find-classoid-cell (classoid-name type) :create t))
              (t
               external-spec))
          ',context))))

;;; Return a lambda form that we can convert to do a type check
;;; of the specified TYPES. TYPES is a list of the format returned by
;;; CAST-CHECK-TYPES.
;;;
;;; Note that we don't attempt to check for required values being
;;; unsupplied. Such checking is impossible to efficiently do at the
;;; source level because our fixed-values conventions are optimized
;;; for the common MV-BIND case.
(defun make-type-check-form (types cast)
  (let* ((temps (make-gensym-list (length types)))
         (context (cast-context cast))
         (restart (and (typep context '(cons (eql :restart)))
                       (setf context (cons (make-restart-location)
                                           (cdr context))))))
    (lambda (dummy)
      `(multiple-value-bind ,temps ,dummy
         ,@(loop for temp in temps
                 for (type-to-check type-to-report) in types
                 unless (eq type-to-check *universal-type*)
                 collect
                 `(progn
                    (unless (typep ,temp ',(type-specifier type-to-check t))
                      ,(internal-type-error-call temp
                                                 (if (fun-designator-type-p type-to-report)
                                                     ;; Simplify
                                                     (specifier-type 'function-designator)
                                                     type-to-report)
                                                 context))
                    ,@(and restart
                           `((restart-point ,(car restart))))))
         (values ,@temps)))))

;;; Splice in explicit type check code immediately before CAST. This
;;; code receives the value(s) that were being passed to CAST-VALUE,
;;; checks the type(s) of the value(s), then passes them further.
(defun convert-type-check (cast types)
  (declare (type cast cast) (type list types))
  (filter-lvar (cast-value cast)
               (make-type-check-form types cast))
  (setf (cast-%type-check cast) nil))

(defun convert-hairy-type-check (cast types)
  (filter-lvar (cast-value cast)
               (make-hairy-type-check-form types cast))
  (setf (cast-%type-check cast) nil))

(defun make-hairy-type-check-form (types cast)
  (let* ((ctype (first types))
         (atype (second types))
         (context (cast-context cast))
         (n-required (length (values-type-required ctype))))
    (multiple-value-bind (types rest-type) (values-type-types ctype nil)
      (multiple-value-bind (report-types report-rest-type) (values-type-types atype nil)
        (let ((length (length types)))
          (flet ((check (type report-type index)
                   `(let ((value ,(if (or (eq index 'i)
                                          (>= index n-required))
                                      `(fast-&rest-nth ,index args)
                                      `(if (> length ,index)
                                           (fast-&rest-nth ,index args)))))
                      (unless (typep value
                                     ',(type-specifier type t))
                        ,(internal-type-error-call 'value
                                                   (if (fun-designator-type-p report-type)
                                                       ;; Simplify
                                                       (specifier-type 'function-designator)
                                                       report-type)
                                                   context)))))
            (lambda (dummy)
              `(flet ((values-type-check (&rest args)
                        (prog ((length (length args)))
                           (cond
                             ,@(loop for n downfrom length to (1+ n-required)
                                     collect `((>= length ,n) (go ,n)))
                             (t
                              (go ,(if (plusp n-required)
                                       'required
                                       'none))))
                           ,@(loop for type-to-check in (reverse types)
                                   for type-to-report in (reverse report-types)
                                   for n downfrom length
                                   when (= n n-required)
                                   collect 'required
                                   collect n
                                   collect (check type-to-check type-to-report (1- n)))
                         none
                           ,@(when (and rest-type
                                        (neq rest-type *universal-type*))
                               `((loop for i from ,length below length
                                       do
                                       ,(check rest-type report-rest-type 'i)))))
                        (values-list args)))
                 (multiple-value-call #'values-type-check ,dummy)))))))))

(defun cast-ignore-nil-use (use type)
  (labels ((ref (use)
             (and (ref-p use)
                  (constant-p (ref-leaf use))
                  (null (constant-value (ref-leaf use)))))
           (refs (lvar)
             (do-uses (use lvar t)
               (unless (ref use)
                 (return)))))
    (or (ref use)
        (and (exit-p use)
             (refs (exit-value use)))
        (and (combination-is use '(values))
             (let ((new-type (make-values-type
                              (loop for arg in (combination-args use)
                                    for arg-type = (lvar-type arg)
                                    collect (if (and (eq arg-type (specifier-type 'null))
                                                     (refs arg))
                                                *universal-type*
                                                arg-type)))))
               (values-types-equal-or-intersect new-type type))))))

;;; Check all possible arguments of CAST and emit type warnings for
;;; those with type errors. If the value of USE is being used for a
;;; variable binding, we figure out which one for source context. If
;;; the value is a constant, we print it specially.
(defun cast-check-uses (cast)
  (declare (type cast cast))
  (let* ((lvar (node-lvar cast))
         (dest (and lvar (lvar-dest lvar)))
         (value (cast-value cast))
         (atype (cast-asserted-type cast))
         bad)
    (do-uses (use value)
      (unless (or (values-types-equal-or-intersect (node-derived-type use) atype)
                  (cast-ignore-nil-use use atype))
        (push use bad)))
    (loop for use in bad
          for path = (source-path-before-transforms use)
          ;; Are all uses from the same transform bad?
          when (or (not path)
                   (and
                    (do-uses (use value t)
                      (unless (or (memq use bad)
                                  (neq path (source-path-before-transforms use)))
                        (return)))
                    ;; maybe-delete-cast may have hoisted out a good use
                    lvar
                    (or (atom (lvar-uses lvar))
                        (do-uses (use lvar t)
                          (unless (eq path (source-path-before-transforms use))
                            (return))))))
          do
          (let* ((*compiler-error-context* use)
                 (dtype (node-derived-type use))
                 (what (when (and (combination-p dest)
                                  (eq (combination-kind dest) :local))
                         (let ((lambda (combination-lambda dest))
                               (pos (position-or-lose
                                     lvar (combination-args dest))))
                           (format nil "~:[A possible~;The~] binding of ~S"
                                   (and (lvar-has-single-use-p lvar)
                                        (functional-kind-eq lambda let))
                                   (leaf-source-name (elt (lambda-vars lambda)
                                                          pos)))))))
            (cond ((and (ref-p use) (constant-p (ref-leaf use)))
                   (warn 'type-style-warning
                         :format-control "~:[This~;~:*~A~] is not a ~
                       ~<~%~9T~:;~/sb-impl:print-type/:~>~% ~S"
                         :format-arguments
                         (list what atype (constant-value (ref-leaf use)))))
                  (t
                   (warn 'type-style-warning
                         :format-control
                         "~:[Result~;~:*~A~] is a ~/sb-impl:print-type/, ~
                       ~<~%~9T~:;not a ~/sb-impl:print-type/.~>"
                         :format-arguments (list what dtype atype)))))))
  (values))

;;; Loop over all blocks in COMPONENT that have TYPE-CHECK set,
;;; looking for CASTs with TYPE-CHECK T. We do two mostly unrelated
;;; things: detect compile-time type errors and determine if and how
;;; to do run-time type checks.
;;;
;;; If there is a compile-time type error, then we mark the CAST and
;;; emit a warning if appropriate. This part loops over all the uses
;;; of the continuation, since after we convert the check, the
;;; :DELETED kind will inhibit warnings about the types of other uses.
;;;
;;; If the cast is too complex to be checked by the back end, or is
;;; better checked with explicit code, then convert to an explicit
;;; test. Assertions that can checked by the back end are passed
;;; through. Assertions that can't be tested are flamed about and
;;; marked as not needing to be checked.
;;;
;;; If we determine that a type check won't be done, then we set
;;; TYPE-CHECK to :NO-CHECK. In the non-hairy cases, this is just to
;;; prevent us from wasting time coming to the same conclusion again
;;; on a later iteration. In the hairy case, we must indicate to LTN
;;; that it must choose a safe implementation, since IR2 conversion
;;; will choke on the check.
;;;
;;; The generation of the type checks is delayed until all the type
;;; check decisions have been made because the generation of the type
;;; checks creates new nodes whose derived types aren't always updated
;;; which may lead to inappropriate template choices due to the
;;; modification of argument types.
(defun generate-type-checks (component)
  (let (generated)
    (collect ((casts))
      (do-blocks (block component)
        (when (and (block-type-check block)
                   (not (block-delete-p block)))
          ;; CAST-EXTERNALLY-CHECKABLE-P wants the backward pass
          (do-nodes-backwards (node nil block)
            (when (and (cast-p node)
                       (cast-type-check node))
              (cast-check-uses node)
              (let ((external (cast-externally-checkable-p node)))
                (cond (external
                       (setf (cast-%type-check node) :external))
                      (t
                       ;; it is possible that NODE was marked :EXTERNAL by
                       ;; the previous pass
                       (setf (cast-%type-check node) t)
                       (casts node))))))
          (setf (block-type-check block) nil)))
      (dolist (cast (casts))
        ;; Disabled by cast-externally-checkable-p of a different cast.
        (when (cast-type-check cast)
          (multiple-value-bind (check types) (cast-check-types cast)
            (ecase check
              (:simple
               (convert-type-check cast types)
               (setf generated t))
              (:hairy
               (when (policy cast (> speed inhibit-warnings))
                 (let* ((*compiler-error-context* cast)
                        (type (cast-asserted-type cast))
                        (value-type (coerce-to-values type)))
                   (compiler-notify
                    "Type assertion too complex to check efficiently:~@
                    ~/sb-impl:print-type/.~a"
                    type
                    (cond ((values-type-rest value-type)
                           (format nil
                                   "~%It allows an unknown number of values, consider using~@
                                    ~/sb-impl:print-type/."
                                   (make-values-type (values-type-required value-type)
                                                     (values-type-optional value-type))))
                          ((values-type-optional value-type)
                           (format nil
                                   "~%It allows a variable number of values, consider using~@
                                    ~/sb-impl:print-type/."
                                   (make-values-type (append (values-type-required value-type)
                                                             (values-type-optional value-type)))))
                          ("")))))
               (convert-hairy-type-check cast types)
               (setf generated t)))))))
    generated))
