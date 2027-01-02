;;;; This file contains stuff that implements the portable IR1
;;;; semantics of type tests and coercion. The main thing we do is
;;;; convert complex type operations into simpler code that can be
;;;; compiled inline.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

;;;; type predicate translation
;;;;
;;;; We maintain a bidirectional association between type predicates
;;;; and the tested type. The presence of a predicate in this
;;;; association implies that it is desirable to implement tests of
;;;; this type using the predicate. These are either predicates that
;;;; the back end is likely to have special knowledge about, or
;;;; predicates so complex that the only reasonable implentation is
;;;; via function call.
;;;;
;;;; Some standard types (such as ATOM) are best tested by letting the
;;;; TYPEP source transform do its thing with the expansion. These
;;;; types (and corresponding predicates) are not maintained in this
;;;; association. In this case, there need not be any predicate
;;;; function unless it is required by the Common Lisp specification.
;;;;
;;;; The mapping between predicates and type structures is considered
;;;; part of the backend; different backends can support different
;;;; sets of predicates.

;;; Establish an association between the type predicate NAME and the
;;; corresponding TYPE. This causes the type predicate to be
;;; recognized for purposes of optimization.
(defmacro define-type-predicate (name type)
  `(%define-type-predicate ',name ',type))
(defun %define-type-predicate (name specifier)
  (let ((type (specifier-type specifier)))
    (setf (gethash name *backend-predicate-types*) type)
    (setf *backend-type-predicates*
          (cons (cons type name)
                (remove name *backend-type-predicates*
                        :key #'cdr)))
    (%deftransform name nil '(function (t) *) #'fold-type-predicate)))


(define-source-transform typep (object spec &optional env)
  (if (and (not env)
           (typep spec '(cons (eql quote) (cons t null))))
      (with-current-source-form (spec)
        ;; Decline to do the source transform when seeing an unknown
        ;; type immediately while block converting, since it may be
        ;; defined later. By waiting for the deftransform to fire
        ;; during block compilation, we give ourselves a better chance
        ;; at open-coding the type test.
        (let ((type (cadr spec)))
          ;;
          #+collect-typep-regression-dataset
          (let ((parse (specifier-type type)))
            ;; alien types aren't externalizable as trees of symbols,
            ;; and some classoid types aren't defined at the start of warm build,
            ;; making it impossible to re-parse a dump produced late in the build.
            ;; Luckily there are no cases involving compund types and classoids.
            (unless (or (involves-alien-p parse)
                        (or (classoid-p parse)
                            (and (cons-type-p parse)
                                 (classoid-p (cons-type-car-type parse)))))
              (let ((table *interesting-types*))
                (unless (hash-table-p table)
                  (setq table (dump/restore-interesting-types 'read)))
                (setf (gethash type table) t))))
          (or (%source-transform-typep-simple object type)
              (values nil t))))
      (values nil t)))

(deftransform typep ((object type &optional env) * * :node node)
  (unless (constant-lvar-p type)
    (give-up-ir1-transform "can't open-code test of non-constant type"))
  (unless (unsupplied-or-nil env)
    (give-up-ir1-transform "environment argument present and not null"))
  (let* ((type (lvar-value type))
         (ctype (handler-bind ((parse-unknown-type #'muffle-warning))
                  (ir1-transform-specifier-type type)))
         (object-type (lvar-type object)))
    (prog1
        (cond ((csubtypep object-type ctype)
               t)
              ((not (types-equal-or-intersect object-type ctype))
               nil)
              (t
               (transform-typep 'object object type ctype node)))
      (check-deprecated-type type))))

(sb-xc:deftype other-pointer ()
  '(or array
    (and number (not (or fixnum #+64-bit single-float)))
    fdefn (and symbol (not null))
    weak-pointer system-area-pointer code-component
    #+sb-simd-pack simd-pack
    #+sb-simd-pack-256 simd-pack-256
    #+sb-simd-pack-512 simd-pack-512
    #+sb-simd-pack-512 simd-pack-512-mask))

(defun type-other-pointer-p (type)
  (csubtypep type (specifier-type 'other-pointer)))

(defun type-not-other-pointer-p (type)
  (csubtypep type (specifier-type '(not other-pointer))))

(defun type-other-pointer-widetags (type)
  (let ((type (type-intersection type (specifier-type 'other-pointer))))
    (macrolet ((expand ()
                 `(cond ,@(loop for classoid in sb-kernel::*builtin-classoids*
                                when
                                (destructuring-bind (name &key codes &allow-other-keys) classoid
                                  (let ((ctype (specifier-type name)))
                                   (when (and codes
                                              (csubtypep ctype (specifier-type 'other-pointer))
                                              (not (csubtypep ctype (specifier-type '(or complex array)))))
                                     `((eq type (specifier-type ',name))
                                       ',codes))))
                                collect it)
                        ((eq type (specifier-type 'array))
                         ',sb-vm::+array-widetags+)
                        ((eq type (specifier-type 'simple-array))
                         ',sb-vm::+simple-array-widetags+)
                        ((eq type (specifier-type '(simple-array * (*))))
                         ',sb-vm::+simple-rank-1-array-widetags+)
                        ((eq type (specifier-type 'vector))
                         ',sb-vm::+vector-widetags+)
                        ((eq type (specifier-type 'string))
                         ',sb-vm::+string-widetags+)
                        ((eq type (specifier-type '(and rational other-pointer)))
                         '(,sb-vm:bignum-widetag ,sb-vm:ratio-widetag))
                        ((eq type (specifier-type '(and real other-pointer)))
                         '(,sb-vm:bignum-widetag
                           #-64-bit ,sb-vm:single-float-widetag
                           ,sb-vm:double-float-widetag
                           ,sb-vm:ratio-widetag))
                        ((eq type (specifier-type '(and number other-pointer)))
                         '(,sb-vm:bignum-widetag
                           #-64-bit ,sb-vm:single-float-widetag
                           ,sb-vm:double-float-widetag
                           ,sb-vm:ratio-widetag
                           ,sb-vm:complex-rational-widetag
                           ,sb-vm:complex-single-float-widetag
                           ,sb-vm:complex-double-float-widetag)))))
      (expand))))

;;; If the lvar OBJECT definitely is or isn't of the specified
;;; type, then return T or NIL as appropriate.
(defun ir1-transform-type-predicate (object type node)
  (declare (type lvar object) (type ctype type))
  (let ((otype (lvar-type object)))
    (cond ((not (types-equal-or-intersect otype type))
           (return-from ir1-transform-type-predicate nil))
          ((csubtypep otype type)
           (return-from ir1-transform-type-predicate t))
          ((eq type *empty-type*)
           (return-from ir1-transform-type-predicate nil)))
    (let ((intersect (type-intersection type otype))
          (current-predicate (combination-fun-source-name node)))
      (flet ((memory-type-test-p (type)
               (and (types-equal-or-intersect
                     type
                     (specifier-type
                      '(not (or fixnum #+64-bit single-float
                                       boolean character
                             function list))))
                    (not (type= type (specifier-type 'instance))))))
        (cond ((eq current-predicate 'fixnump)
               ;; Get get cheaper than a fixnum test.
               (give-up-ir1-transform))
              ((type= otype (type-union (specifier-type 'null) type))
               ;; If the object type is known to be (OR NULL <type>),
               ;; it is almost always cheaper to test for not EQ to NIL.
               `(if object t nil))
              ((typep type 'alien-type-type)
               ;; We don't transform alien type tests until here, because
               ;; once we do that the rest of the type system can no longer
               ;; reason about them properly -- so we'd miss out on type
               ;; derivation, etc.
               (delay-ir1-transform node :ir1-phases)
               (let ((alien-type (alien-type-type-alien-type type)))
                 ;; If it's a lisp-rep-type, the CTYPE should be one already.
                 (aver (not (compute-lisp-rep-type alien-type)))
                 `(sb-alien::alien-value-typep object ',alien-type)))
              ((and (neq current-predicate 'arrayp)
                    (csubtypep intersect (specifier-type 'array))
                    (not (types-equal-or-intersect (type-difference otype type)
                                                   (specifier-type 'array))))
               `(arrayp object))
              ((and (neq current-predicate 'simple-array-p)
                    (neq current-predicate 'arrayp)
                    (neq current-predicate '%other-pointer-subtype-p)
                    (csubtypep intersect (specifier-type 'simple-array))
                    (not (types-equal-or-intersect (type-difference otype type)
                                                   (specifier-type 'simple-array))))
               `(simple-array-p object))
              ((and (eq current-predicate 'vectorp)
                    (vop-existsp :translate array-rank=)
                    (and (csubtypep otype (specifier-type 'array))))
               `(array-rank= object 1))
              ;; (typep (the (or list fixnum) x) 'integer) =>
              ;; (typep x 'fixnum)
              ((let ((new-predicate
                       (or
                        (backend-type-predicate intersect)
                        ;; Remove bounds from numeric types
                        (and (csubtypep intersect (specifier-type 'real))
                             (macrolet ((up (&rest types)
                                          `(cond ,@(loop for (type predicate) on types by #'cddr
                                                         collect
                                                         `((and (csubtypep intersect (specifier-type ',type))
                                                                (csubtypep (specifier-type ',type) type))
                                                           ',predicate)))))
                               (up fixnum fixnump
                                   integer integerp
                                   rational rationalp
                                   single-float single-float-p
                                   double-float double-float-p
                                   float floatp
                                   real realp))))))
                 (when (and new-predicate
                            (neq new-predicate current-predicate)
                            ;; Some subtypes are more expensive to check
                            (not (and (eq current-predicate 'listp)
                                      (eq new-predicate 'consp)))
                            (not (and (eq current-predicate 'functionp)
                                      (eq new-predicate 'compiled-function-p)))
                            (not (eq current-predicate 'characterp))
                            (not (eq current-predicate 'arrayp))
                            (not (eq current-predicate 'simple-array-p))
                            (not (and (eq current-predicate 'non-null-symbol-p)
                                      (eq new-predicate 'keywordp)))
                            (not (eq new-predicate #+64-bit 'signed-byte-64-p
                                                   #-64-bit 'signed-byte-32-p))
                            (not (eq new-predicate #+64-bit 'unsigned-byte-64-p
                                                   #-64-bit 'unsigned-byte-32-p)))
                   `(,new-predicate object))))
              ((let ((new-predicate
                       ;; (typep (the (or (mod 5) (integer #.(expt 2 65))) x) '(unsigned-byte 64))
                       ;; => (fixnump x)
                       (macrolet ((up (&rest types)
                                    `(cond ,@(loop for (type exclude predicate) on types by #'cdddr
                                                   collect
                                                   `((and (not (member current-predicate ',exclude))
                                                          (eq intersect
                                                              (type-intersection otype (specifier-type ',type))))
                                                     ',predicate)))))
                         (up fixnum nil fixnump
                             sb-vm:signed-word (bignump integerp) #+64-bit signed-byte-64-p #-64-bit signed-byte-32-p
                             word (bignump integerp) #+64-bit unsigned-byte-64-p #-64-bit unsigned-byte-32-p
                             character nil characterp))))
                 (when (and new-predicate
                            (neq new-predicate current-predicate))
                   `(,new-predicate object))))
              ;; (typep (the float x) 'double-float) =>
              ;; (not (typep x 'single-float))
              ((let* ((diff (type-difference otype type))
                      (pred (and (or (eq current-predicate 'sequencep) ;; always expensive
                                     (not (memory-type-test-p diff)))
                                 (or (backend-type-predicate diff)
                                     ;; Remove bounds from numeric types
                                     (and (csubtypep diff (specifier-type 'real))
                                          (macrolet ((up (&rest types)
                                                       `(cond ,@(loop for (type predicate) on types by #'cddr
                                                                      collect
                                                                      `((and (csubtypep diff (specifier-type ',type))
                                                                             (not (types-equal-or-intersect type (specifier-type ',type))))
                                                                        ',predicate)))))
                                            (up fixnum fixnump
                                                integer integerp
                                                rational rationalp
                                                single-float single-float-p
                                                double-float double-float-p
                                                float floatp
                                                real realp)))))))
                 (cond ((and pred
                             ;; Testing for fixnum is usually the cheapest
                             (or (eq pred 'fixnump)
                                 (and (eq type (specifier-type 'instance))
                                      (eq pred 'null))
                                 (memory-type-test-p type)))
                        `(not (,pred object)))
                       ((and (memory-type-test-p type)
                             (cond ((and (type-not-other-pointer-p diff)
                                         (type-other-pointer-p type))
                                    `(%other-pointer-p object))
                                   ((and (type-other-pointer-p diff)
                                         (type-not-other-pointer-p type))
                                    `(not (%other-pointer-p object)))
                                   ((and (csubtypep diff (specifier-type 'instance))
                                         (not (types-equal-or-intersect type (specifier-type 'instance))))
                                    `(not (%instancep object)))))))))
              ;; (typep (or float (unsigned-byte 64)) '(unsigned-byte 64)) => integerp
              ((and (not (member current-predicate '(integerp bignump)))
                    (csubtypep type (specifier-type 'integer))
                    (csubtypep (type-difference otype (specifier-type '(not integer))) type))
               (if (csubtypep intersect (specifier-type 'fixnum))
                   `(fixnump object)
                   `(integerp object)))
              ((and (csubtypep type (specifier-type 'unsigned-byte))
                    (csubtypep (type-difference otype (specifier-type '(not unsigned-byte))) type))
               `(typep object 'unsigned-byte))
              (t
               (give-up-ir1-transform)))))))

;;; Flush %TYPEP tests whose result is known at compile time.
(deftransform %typep ((object type) * * :node node)
  (unless (constant-lvar-p type)
    (give-up-ir1-transform))
  (ir1-transform-type-predicate
   object
   (ir1-transform-specifier-type (lvar-value type))
   node))

;;; This is the IR1 transform for simple type predicates. It checks
;;; whether the single argument is known to (not) be of the
;;; appropriate type, expanding to T or NIL as appropriate.
(deftransform fold-type-predicate ((object) * * :node node :defun-only t)
  (let ((ctype (gethash (leaf-source-name
                         (ref-leaf
                          (lvar-uses
                           (basic-combination-fun node))))
                        *backend-predicate-types*)))
    (aver ctype)
    (ir1-transform-type-predicate object ctype node)))

;;; If FIND-CLASSOID is called on a constant class, locate the
;;; CLASSOID-CELL at load time.
(deftransform find-classoid ((name) ((constant-arg symbol)) *)
  (let* ((name (lvar-value name))
         (cell (find-classoid-cell name :create t)))
    `(or (classoid-cell-classoid ',cell)
         (error "Class not yet defined: ~S" name))))

(deftransform %type-constraint ((x type) * * :node node)
  (delay-ir1-transform node :constraint)
  nil)

(defoptimizer (%type-constraint constraint-propagate) ((x type) node gen)
  (let ((var (ok-lvar-lambda-var x gen)))
    (when var
      (let ((type (lvar-value type)))
        (list (list 'typep var
                    (if (ctype-p type)
                        type
                        (handler-case (careful-specifier-type type)
                          (t () nil)))
                    nil))))))

;;;; standard type predicates, i.e. those defined in package COMMON-LISP,
;;;; plus at least one oddball (%INSTANCEP)
;;;;
;;;; Various other type predicates (e.g. low-level representation
;;;; stuff like SIMPLE-ARRAY-SINGLE-FLOAT-P) are defined elsewhere.

;;; FIXME: This function is only called once, at top level. Why not
;;; just expand all its operations into toplevel code?
(defun !define-standard-type-predicates ()
  (define-type-predicate arrayp array)
  ; (The ATOM predicate is handled separately as (NOT CONS).)
  (define-type-predicate bit-vector-p bit-vector)
  (define-type-predicate characterp character)
  #+(and sb-unicode (or x86-64 arm64)) ;; others have a source-transform
  (define-type-predicate base-char-p base-char)
  (define-type-predicate compiled-function-p compiled-function)
  (define-type-predicate complexp complex)
  (define-type-predicate complex-rational-p (complex rational))
  (define-type-predicate complex-float-p (complex float))
  (define-type-predicate consp cons)
  (define-type-predicate floatp float)
  (define-type-predicate functionp function)
  (define-type-predicate integerp integer)
  (define-type-predicate keywordp keyword)
  (define-type-predicate listp list)
  (define-type-predicate null null)
  (define-type-predicate numberp number)
  (define-type-predicate rationalp rational)
  (define-type-predicate realp real)
  (define-type-predicate sequencep sequence)
  (define-type-predicate extended-sequence-p extended-sequence)
  (define-type-predicate simple-bit-vector-p simple-bit-vector)
  (define-type-predicate simple-string-p simple-string)
  (define-type-predicate simple-vector-p simple-vector)
  (define-type-predicate stringp string)
  (define-type-predicate %instancep instance)
  (define-type-predicate simple-fun-p simple-fun)
  (define-type-predicate closurep closure)
  (define-type-predicate funcallable-instance-p funcallable-instance)
  (define-type-predicate symbolp symbol)
  (define-type-predicate vectorp vector))
(!define-standard-type-predicates)

;;;; transforms for type predicates not implemented primitively
;;;;
;;;; See also VM dependent transforms.

(define-source-transform atom (x)
  `(not (consp ,x)))

#+(and sb-unicode (not (or x86-64 arm64)))
(define-source-transform base-char-p (x)
  `(typep ,x 'base-char))
;; CONS is implemented as (and list (not (eql nil))) where the 'and' is
;; built-in to the consp vop. Reduce to just LISTP if possible.
(deftransform consp ((x) ((not null)) * :important nil)
  '(listp x))

;;; If X is known non-nil, then testing SYMBOLP can skip the "= NIL" part.
(deftransform symbolp ((x) ((not null)) * :important nil)
  '(non-null-symbol-p x))
(deftransform non-null-symbol-p ((object) (symbol) * :important nil)
  `(not (eq object nil)))
;;; CLHS: http://www.lispworks.com/documentation/HyperSpec/Body/t_symbol.htm#symbol
;;;   "The consequences are undefined if an attempt is made to alter the home package
;;;    of a symbol external in the COMMON-LISP package or the KEYWORD package."
;;; Therefore, we can constant-fold if the symbol-package is one of those two.
;;; Interestingly, we don't need any transform for (NOT SYMBOL)
;;; because IR1-TRANSFORM-TYPE-PREDICATE knows that the intersection of the type
;;; implied by KEYWORDP with any type that does not intersect SYMBOL is NIL.
(deftransform keywordp ((x) ((constant-arg symbol)))
  (let ((pkg (sb-xc:symbol-package (lvar-value x))))
    (cond ((eq pkg *cl-package*) 'nil)
          ((eq pkg *keyword-package*) 't)
          (t (give-up-ir1-transform)))))

;;;; TYPEP source transform

;;; Return a form that tests the variable N-OBJECT for being in the
;;; binds specified by TYPE. BASE is the name of the base type, for
;;; declaration.
(defun transform-numeric-bound-test (n-object type base)
  (declare (type numeric-type type))
  (let ((low (numeric-type-low type))
        (high (numeric-type-high type)))
    (flet ((gen (low high)
             `(and ,@(when low
                       (if (consp low)
                           `((> (truly-the ,base ,n-object) ,(car low)))
                           (if (memq base '(integer rational))
                               `((not (< (truly-the ,base ,n-object) ,low)))
                               `((>= (truly-the ,base ,n-object) ,low)))))
                   ,@(when high
                       (if (consp high)
                           `((< (truly-the ,base ,n-object) ,(car high)))
                           (if (memq base '(integer rational))
                               `((not (> (truly-the ,base ,n-object) ,high)))
                               `((<= (truly-the ,base ,n-object) ,high))))))))
      (cond ((or (eql high -0d0)
                 (eql high -0f0))
             (wrap-if low (gen low nil)
                      `(float-sign-bit-set-p ,n-object)))
            ((or (eql low 0d0)
                 (eql low 0f0))
             (wrap-if high (gen nil high)
                      `(not (float-sign-bit-set-p ,n-object))))
            (t
             (multiple-value-bind (low high zero)
                 (sb-kernel::float-type-split-zeros low high)
               (if zero
                   (let ((zero `(eql ,n-object ,zero)))
                     (if (or low high)
                         `(or ,zero
                              ,(gen low high))
                         zero))
                   (gen low high))))))))

;;; Do source transformation of a test of a known numeric type. We can
;;; assume that the type doesn't have a corresponding predicate, since
;;; those types have already been picked off. In particular, CLASS
;;; must be specified, since it is unspecified only in NUMBER and
;;; COMPLEX. Similarly, we assume that COMPLEXP is always specified.
;;;
;;; For non-complex types, we just test that the number belongs to the
;;; base type, and then test that it is in bounds. When CLASS is
;;; INTEGER, we check to see whether the range is no bigger than
;;; FIXNUM. If so, we check for FIXNUM instead of INTEGER. This allows
;;; us to use fixnum comparison to test the bounds.
;;;
;;; For complex types, we must test for complex, then do the above on
;;; both the real and imaginary parts. When CLASS is float, we need
;;; only check the type of the realpart, since the format of the
;;; realpart and the imagpart must be the same.
(defun source-transform-numeric-typep (object type)
  (let* ((class (numeric-type-class type))
         (base (ecase class
                 (integer (containing-integer-type
                           (if (numeric-type-complexp type)
                               (modified-numeric-type type
                                                      :complexp :real)
                               type)))
                 (rational (if (csubtypep type (specifier-type 'ratio))
                               'ratio
                               'rational))
                 (float (or (numeric-type-format type) 'float))
                 ((nil) 'real)))
         (low (numeric-type-low type))
         (high (numeric-type-high type)))
    (ecase (numeric-type-complexp type)
      (:real
       (or (when (eql (numeric-type-class type) 'integer)
             (cond ((and (vop-existsp :translate check-range<=)
                         (fixnump low)
                         (fixnump high))
                    `(check-range<= ,low ,object ,high))
                   ((type= type (specifier-type '(or word sb-vm:signed-word)))
                    `(or (typep ,object 'sb-vm:signed-word)
                         (typep ,object 'word)))
                   ;; (unsigned-byte x>n-word-bits)
                   ((and (vop-existsp :translate unsigned-byte-x-p)
                         (eql low 0)
                         high
                         (= (logcount (1+ high)) 1)
                         (> high most-positive-word))
                    `(unsigned-byte-x-p ,object ,(integer-length high)))
                   ;; (signed-byte x>n-word-bits)
                   ((and
                     low
                     (eql high (- -1 low))
                     (= (logcount (1+ high)) 1)
                     (> high (ash most-positive-word -1))
                     `(signed-byte-x-p ,object ,(1+ (integer-length high)))))))
           `(and (typep ,object ',base)
                 ,(transform-numeric-bound-test object type base))))
      (:complex
       (let ((part-type (second (type-specifier type))))
         `(and (typep ,object '(complex ,(case base
                                           ((double-float single-float rational) base)
                                           (t (if (eq class 'integer)
                                                  'rational
                                                  '*)))))
               (typep (realpart ,object) ',part-type)
               (typep (imagpart ,object) ',part-type)))))))

;;; Do the source transformation for a test of a hairy type.
;;; SATISFIES is converted into the obvious. Otherwise, we convert
;;; to CACHED-TYPEP an possibly print an efficiency note.
(defun source-transform-hairy-typep (object type node)
  (declare (type hairy-type type))
  (let ((spec (hairy-type-specifier type)))
    (cond ((and (unknown-type-p type)
                (symbolp spec)
                (eq (info :type :kind spec) :forthcoming-defclass-type))
           ;; Knowing that it was DEFCLASSed is enough to emit a CLASSOID-CELL-TYPEP test.
           ;; Combinators involving this - e.g. (OR A-NEW-CLASS OTHER-CLASS) -
           ;; are handled correctly, because we don't punt on everything in the expression
           ;; as soon as any unknown is present.
           `(classoid-cell-typep ,(find-classoid-cell spec :create t) ,object))
          ((unknown-type-p type)
           `(let ((object ,object)
                  (cache (load-time-value (cons #'sb-kernel::cached-typep ',spec)
                                          t)))
              (truly-the (values t &optional)
                         (funcall (truly-the function (car (truly-the cons cache)))
                                  cache object))))
          (t
           (ecase (first spec)
             (satisfies
              (let* ((name (second spec))
                     (expansion (fun-name-inline-expansion name)))
                (check-global-fun name nil)
                ;; Lambda without lexenv can easily be handled here.
                ;; This fixes the issue that LEGAL-FUN-NAME-P which is
                ;; just a renaming of VALID-FUNCTION-NAME-P would not
                ;; be inlined when testing the FUNCTION-NAME type.
                `(if ,(if (and (typep expansion '(cons (eql lambda)))
                               (not (fun-lexically-notinline-p name (node-lexenv node))))
                          `(,expansion ,object)
                          `(funcall (global-function ,name) ,object))
                     t nil))))))))

(defun source-transform-negation-typep (object type)
  (declare (type negation-type type))
  (let ((spec (type-specifier (negation-type-type type))))
    `(not (typep ,object ',spec))))

;;; Check the type of a group of equally specialized but of
;;; different length simple arrays once
(defun group-vector-type-length-tests (object types)
  (let (groups
        any-grouped)
    (loop for type in types
          do
          (if (and (array-type-p type)
                   (not (array-type-complexp type))
                   (typep (array-type-dimensions type) '(cons integer null))
                   (or (eq (array-type-element-type type) *wild-type*)
                       (neq (array-type-specialized-element-type type) *wild-type*)))
              (push type
                    (getf groups
                          (array-type-specialized-element-type type)))
              (push type (getf groups :other))))
    (loop for (el-type types) on groups by #'cddr
          do
          (cond ((eq el-type :other))
                ((> (length types) 1)
                 (setf any-grouped t))
                (t
                 (push (car types)
                       (getf groups :other)))))
    (when any-grouped
      (let ((other (getf groups :other)))
        `(or
          ,@(loop for (el-type types) on groups by #'cddr
                  when (and (neq el-type :other)
                            (> (length types) 1))
                  collect `(and (typep ,object
                                       '(simple-array ,(type-specifier el-type) (*)))
                                (typep (vector-length
                                        (truly-the (simple-array * (*)) ,object))
                                       '(member ,@(loop for type in types
                                                        collect (car (array-type-dimensions type)))))))
          ,@(and
             other
             `((typep ,object '(or ,@(mapcar #'type-specifier other))))))))))

;;; Test the length of multiple arrays types once
(defun group-vector-length-type-tests (object types)
  (let (groups
        any-grouped)
    (loop for type in types
          do
          (if (and (array-type-p type)
                   (typep (array-type-dimensions type) '(cons integer null)))
              (push type (getf groups (car (array-type-dimensions type))))
              (push type (getf groups :other))))
    (loop for (length types) on groups by #'cddr
          do
          (cond ((eq length :other))
                ((> (length types) 1)
                 (setf any-grouped t))
                (t
                 (push (car types)
                       (getf groups :other)))))
    (when any-grouped
      (let ((other (getf groups :other)))
        `(or
          ,@(loop for (length types) on groups by #'cddr
                  for any-complex = nil
                  for any-simple = nil
                  when (and (neq length :other)
                            (> (length types) 1))
                  collect `(and (typep ,object
                                       '(or
                                         ,@(loop for type in types
                                                 for complex = (array-type-complexp type)
                                                 do (cond (complex
                                                           (setf any-complex t)
                                                           (when (eq complex :maybe)
                                                             (setf any-simple t)))
                                                          (t
                                                           (setf any-simple t)))

                                                 collect
                                                 (type-specifier
                                                  (make-array-type '(*)
                                                                   :complexp complex
                                                                   :element-type
                                                                   (array-type-element-type type)
                                                                   :specialized-element-type
                                                                   (array-type-specialized-element-type type))))))
                                ,(cond
                                   ((not any-complex)
                                    `(= (vector-length (truly-the (simple-array * (*)) ,object))
                                        ,length))
                                   ((not any-simple)
                                    `(= (%array-dimension (truly-the vector ,object) 0)
                                        ,length))
                                   (t
                                    `(= (if (array-header-p (truly-the vector ,object))
                                            (%array-dimension (truly-the vector ,object) 0)
                                            (vector-length (truly-the vector ,object)))
                                        ,length)))))
          ,@(and
             other
             `((typep ,object '(or ,@(mapcar #'type-specifier other))))))))))

(defun group-array-element-type-tests (object types &optional (object-type *universal-type*))
  (let (groups other any-grouped)
    (dolist (type types)
      (if (and (array-type-p type)
               (not (unknown-type-p (array-type-element-type type)))
               (neq (array-type-specialized-element-type type) *wild-type*)
               ;; Exclude complex vectors with dedicated widetags
               (not (and (equal (array-type-dimensions type) '(*))
                         (or (not (array-type-complexp type))
                             (and (eq (array-type-complexp type) t)
                                  (sb-vm:saetp-complex-typecode
                                   (find-saetp-by-ctype
                                    (array-type-specialized-element-type type))))))))
          (let* ((key (cons (array-type-dimensions type)
                            (array-type-complexp type)))
                 (entry (assoc key groups :test #'equal)))
            (if entry
                (push type (cdr entry))
                (push (list key type) groups)))
          (push type other)))
    (dolist (entry groups)
      (if (cddr entry)
          (setf any-grouped t)
          (push (cadr entry) other)))
    (when any-grouped
      (values
       `(or
         ,@(loop for ((dims . complexp) . sub-types) in groups
                 when (cdr sub-types)
                 collect
                 (let* ((typecodes
                          (loop for type in sub-types
                                collect (sb-vm:saetp-typecode
                                         (find-saetp-by-ctype
                                          (array-type-specialized-element-type type)))))
                        (match `(or ,@(loop for tc in typecodes
                                            collect `(eq widetag ,tc))))
                        (base-type (unless (eq dims '*)
                                     (make-array-type dims :complexp complexp
                                                           :element-type *wild-type*)))
                        (not-vector-p (not (types-equal-or-intersect
                                            (if base-type
                                                (type-intersection base-type object-type)
                                                object-type)
                                            (specifier-type 'vector))))
                        (test
                          (if complexp
                              `(and ,@(unless base-type
                                        (if (eq complexp t)
                                            `((%other-pointer-subtype-p
                                               ,object
                                               '(,sb-vm:complex-base-string-widetag
                                                 #+sb-unicode ,sb-vm:complex-character-string-widetag
                                                 ,sb-vm:complex-bit-vector-widetag
                                                 ,sb-vm:complex-vector-widetag
                                                 ,sb-vm:complex-array-widetag)))
                                            `((%other-pointer-p ,object))))
                                    (let ((data ,(if (eq complexp t)
                                                     `(%array-data (truly-the array ,object))
                                                     object)))
                                      (loop
                                       (let ((widetag (%other-pointer-widetag data)))
                                         (if ,match
                                             (return t)
                                             (if (or (eq widetag sb-vm:simple-array-widetag)
                                                     (>= widetag sb-vm:complex-base-string-widetag))
                                                 (setf data (%array-data (truly-the array data)))
                                                 (return nil)))))))
                              `(and ,@(unless base-type
                                        (if not-vector-p
                                            `((%other-pointer-subtype-p ,object '(,sb-vm:simple-array-widetag)))
                                            `((%other-pointer-p ,object))))
                                    ,(if not-vector-p
                                         `(let ((widetag (%other-pointer-widetag
                                                          (%array-data (truly-the simple-array ,object)))))
                                            ,match)
                                         `(let ((widetag (%other-pointer-widetag ,object)))
                                            (when (eq widetag sb-vm:simple-array-widetag)
                                              (setq widetag
                                                    (%other-pointer-widetag
                                                     (%array-data (truly-the simple-array ,object)))))
                                            ,match))))))
                   (if base-type
                       `(and (typep ,object ',(type-specifier base-type)) ,test)
                       test)))
         ,@(and other
                `((typep ,object '(or ,@(mapcar #'type-specifier other))))))
       (null other)))))

(defun source-transform-union-numeric-typep (object types)
  (cond ((not (every #'numeric-type-p types))
         nil)
        ((and (= (length types) 2)
              ;; (or (integer * fixnum-x) (integer fixnum-y))
              ;; only check for bignump and not its value.
              (destructuring-bind (b a) types
                (and (integer-type-p a)
                     (integer-type-p b)
                     (flet ((check (a b)
                              (let* ((a-hi (numeric-type-high a))
                                     (a-lo (numeric-type-low a))
                                     (b-hi (numeric-type-high b))
                                     (b-lo (numeric-type-low b)))
                                (when (and (fixnump a-hi)
                                           (fixnump b-lo)
                                           (not a-lo)
                                           (not b-hi))
                                  `(or (and (fixnump ,object)
                                            (or (>= ,object ,b-lo)
                                                (<= ,object ,a-hi)))
                                       (bignump ,object))))))
                       (or (check a b)
                           (check b a)))))))
        ((and (= (length types) 2)
              ;; (and subtype-of-integer (not (eql x)))
              ;; don't test a range.
              ;; (and subtype-of-integer (not (integer x y)))
              (destructuring-bind (b a) types
                (and (integer-type-p a)
                     (integer-type-p b)
                     (flet ((check (a b)
                              (let* ((a-hi (numeric-type-high a))
                                     (a-lo (numeric-type-low a))
                                     (b-hi (numeric-type-high b))
                                     (b-lo (numeric-type-low b)))
                                (when (and a-hi b-lo
                                           (not (eql a-lo a-hi))
                                           (not (eql b-lo b-hi))
                                           (> b-lo a-hi))
                                  (let* (typecheck
                                         (a
                                           `(typep object '(integer ,(or a-lo '*) ,(or b-hi '*))))
                                         (b `(not
                                              ,(cond ((= (1+ a-hi)
                                                         (1- b-lo))
                                                      `(eql ,object ,(1+ a-hi)))
                                                     (t
                                                      (setf typecheck t)
                                                      `(typep object '(integer (,a-hi) (,b-lo))))))))
                                    (if typecheck
                                        `(and ,a ,b)
                                        `(and ,b ,a)))))))
                       (or (check a b)
                           (check b a)))))))))

;; If TYPE is a strict subtype of a frozen classoid specified as
;; (AND someclassoid (NOT somesubclassoid)) then return the "exact" set
;; of classoids is is. i.e. pretend that membership in the resulting set
;; is determined by the classoid of an object being EQ to one of the classoids
;; and that the SUBTYPEP relation is irrelevant. Practically speaking: the
;; instance-layout of a candidate object must be EQ to the layout for one
;; of the classoids in the answer.  The consumer of this output should not
;; take a union of the set for purposes of constructing a type.
(defun frozen-struct-classoid-carve-out (type)
  (flet ((matchp (a b) ; does this type match (AND (NOT a) B)
           (and (negation-type-p a)
                (structure-classoid-p b)
                (structure-classoid-p (negation-type-type a))
                (eq (classoid-state (negation-type-type a)) :sealed)
                (eq (classoid-state b) :sealed)
                ;; I think this has gotta be true. Why would the type algebra
                ;; leave it in if it weren't possible? It would just delete the
                ;; negation, and not represent it as an intersection at all.
                (csubtypep (negation-type-type a) b)))
         (difference (super sub)
           (set-difference (classoid-all-subclassoids super)
                           (classoid-all-subclassoids (negation-type-type sub)))))
    (when (intersection-type-p type)
      (let ((types (compound-type-types type)))
        ;; We could try to match C - c1 - c2 - ... cN but I don't care to do it.
        (when (= (length types) 2)
          (let ((first (first types)) (second (second types)))
            ;; intersection is commutative so try both ways
            (cond ((matchp first second) (difference second first))
                  ((matchp second first) (difference first second)))))))))

(defun transform-frozen-struct-union-typep (object types)
  ;; If at least 4 sealed structs (before accounting for hierarchy), try to use
  ;; a test based on layout-clos-hash.
  (let ((count 0))
    (dolist (type types)
      (incf count
            (if (and (structure-classoid-p type) (eq (classoid-state type) :sealed))
                1
                (length (frozen-struct-classoid-carve-out type)))))
    (when (< count 4)
      (return-from transform-frozen-struct-union-typep nil)))
  (collect ((structs) (other))
    (flet ((add (list)
             (dolist (type list)
               (unless (member type (structs)) (structs type)))))
      (dolist (type types)
        (acond ((and (structure-classoid-p type) (eq (classoid-state type) :sealed))
                (add (classoid-all-subclassoids type)))
               ((frozen-struct-classoid-carve-out type)
                (add it))
               (t (other type)))))
    (flet ((typehash (x) (ldb (byte 32 0) (layout-clos-hash (classoid-layout x)))))
      (let* ((hashes (map '(array (unsigned-byte 32) 1) #'typehash (structs)))
             (lexpr (or (make-perfect-hash-lambda hashes)
                        (return-from transform-frozen-struct-union-typep nil)))
             (phashfun (compile-perfect-hash lexpr hashes))
             (min-size (length (structs)))
             (pow2-size (power-of-two-ceiling min-size))
             (deficit (- pow2-size min-size))
             ;; number of elts we're willing to waste in the table to avoid a range check
             (rangecheck (> deficit 2)) ; probably should base this on percentage of min-size
             (array (make-array (if rangecheck min-size pow2-size) :initial-element 0)))
        (dolist (type (structs))
          (let ((h (funcall phashfun (typehash type))))
            (setf (aref array h) (classoid-layout type))))
        (let ((test `(and (%instancep ,object)
                          (let* ((l (%instance-layout ,object))
                                 (h (,lexpr (ldb (byte 32 0) (layout-clos-hash l)))))
                            ,(if rangecheck
                                 `(and (< h ,(length array)) (eq (aref ,array h) l))
                                 `(eq (aref ,array h) l))))))
          (if (other)
              `(or ,test (typep ,object '(or ,@(mapcar #'type-specifier (other)))))
              test))))))

;;; Do source transformation for TYPEP of a known union type. If a
;;; union type contains LIST, then we pull that out and make it into a
;;; single LISTP call.
(defun source-transform-union-typep (object object-lvar type)
  (let* ((otype (lvar-type object-lvar))
         (intersect (type-intersection type otype))
         (not-predicate (backend-type-predicate (type-difference otype type))))
    (cond (not-predicate
           ;; (typep number '(and number (not float))) => (not float)
           `(not (,not-predicate ,object)))
          ((let* ((real-intersect (type-intersection intersect (specifier-type 'real)))
                  (real-type (type-intersection type (specifier-type 'real)))
                  (predicate
                    ;; Remove bounds from numeric types
                    (and (neq real-intersect *empty-type*)
                         (not (numeric-type-without-bounds-p real-type))
                         (not (eq real-type (specifier-type 'fixnum)))
                         (macrolet ((up (&rest types)
                                      `(cond ,@(loop for (type predicate) on types by #'cddr
                                                     collect
                                                     `((eq real-intersect
                                                           (type-intersection otype (specifier-type ',type)))
                                                       ',predicate)))))
                           (up integer integerp
                               rational rationalp
                               single-float single-float-p
                               double-float double-float-p
                               float floatp
                               real realp)))))
             (when predicate
               (let ((remaining (type-difference intersect
                                                 (specifier-type 'real))))
                 (if (eq remaining *empty-type*)
                     `(,predicate ,object)
                     `(or (,predicate ,object)
                          (typep ,object ',(type-specifier remaining))))))))
          (;; Handle (and real (not fixnum)) without comparisons
           ;; by doing (and (not (fixnump x)) (realp x))
           (when (or (numeric-union-type-p type)
                     (find-if #'numeric-union-type-p (union-type-types type)))
             (flet ((numeric-p (type)
                      (or (numeric-union-type-p type)
                          ;; (eql complex) goes to a member type
                          (csubtypep type (specifier-type 'number))
                          (and (negation-type-p type)
                               (csubtypep (negation-type-type type) (specifier-type 'number))))))
               (let ((numeric-type (if (numeric-union-type-p type)
                                       type
                                       (let ((numeric (remove-if-not #'numeric-p (union-type-types type))))
                                         (when numeric
                                           (sb-kernel::%type-union numeric))))))
                 (when (and numeric-type
                            (not (csubtypep numeric-type (specifier-type 'integer))))
                   (flet ((add-missing (whole test &optional lowered)
                            (when (csubtypep numeric-type whole)
                              (let ((diff (type-difference whole numeric-type)))
                                (when (or (member-type-p diff)
                                          (and (numeric-union-type-p diff)
                                               (not (numeric-type-without-bounds-p diff))
                                               (or (not lowered)
                                                   (numeric-type-p diff)
                                                   (csubtypep diff lowered))))
                                  `(or (and (not (typep ,object ',(type-specifier diff)))
                                            (,test ,object))
                                       ,@(when (union-type-p type)
                                           (let ((left (remove-if #'numeric-p (union-type-types type))))
                                             (and left
                                                  `((typep ,object '(or ,@(mapcar #'type-specifier left)))))))))))))
                     (or (add-missing (specifier-type 'real) 'realp)
                         (add-missing (specifier-type 'number) 'numberp)
                         (add-missing (specifier-type 'rational) 'rationalp
                                      (specifier-type 'integer)))))))))
          ;; Turn disjoint singleton numeric types into a single
          ;; call to MEMBER
          ((flet ((transform-numeric (type)
                    ;; Check for rationals and integer separately if they do not have the same bounds
                    (cond ((and (eq (numeric-type-class type) 'rational)
                                (let ((integer (type-intersection type (specifier-type 'integer))))
                                  (when (numeric-type-p integer)
                                    (let ((rest (sb-kernel::numeric-union-remove-integers type)))
                                      (unless (eq rest type)
                                        `(boolean-or
                                          (typep ,object ',(type-specifier integer))
                                          (typep ,object ',(type-specifier rest)))))))))
                          ((and (eq (numeric-type-complexp type) :real)
                                (not (member (numeric-type-format type) '(double-float #-64-bit single-float))))
                           (let (singletons left-over)
                             (sb-kernel::map-numeric-union-ranges
                              (lambda (low high class)
                                (if (and low
                                         (eql low high))
                                    (push low singletons)
                                    (push
                                     (let ((bounds (list (or low '*) (or high '*))))
                                       (if (eq class 'ratio)
                                           `(and (rational ,@bounds) (not integer))
                                           (list* class bounds)))
                                     left-over)))
                              type)
                             (when singletons
                               `(boolean-or (member ,object '(,@singletons))
                                            ,@(and left-over
                                                   `((typep ,object '(or ,@left-over)))))))))))
             (if (numeric-union-type-p type)
                 (transform-numeric type)
                 (let (tests
                       tested)
                   (loop for type in (union-type-types type)
                         when (numeric-union-type-p type)
                         do (let ((test (transform-numeric type)))
                              (when test
                                (push test tests)
                                (push type tested))))
                   (when tests
                     (let ((left-over (mapcar #'type-specifier
                                              (set-difference (union-type-types type) tested))))
                       `(boolean-or ,@tests
                                    ,@(and left-over
                                           `((typep ,object
                                                    '(or ,@left-over)))))))))))
          (t
           (let* ((types (sb-kernel::flatten-numeric-union-types type))
                  (type-cons (specifier-type 'cons))
                  (type-symbol (specifier-type 'symbol))
                  (mtype (find-if #'member-type-p types))
                  (members (when mtype (member-type-members mtype))))
             (cond ((and mtype
                         (memq nil members)
                         (memq type-cons types))
                    `(or (listp ,object)
                         (typep ,object
                                '(or ,@(mapcar #'type-specifier
                                        (remove type-cons
                                         (remove mtype types)))
                                  (member ,@(remove nil members))))))
                   ((and (memq type-cons types)
                         (memq type-symbol types))
                    `(or (listp ,object)
                         (non-null-symbol-p ,object)
                         (typep ,object
                                '(or ,@(mapcar #'type-specifier
                                        (remove type-cons
                                         (remove type-symbol types)))))))
                   ;; Check for NULL before consp, then consp can be reduced to listp.
                   ((and mtype
                         (memq nil members)
                         (find-if #'cons-type-p types))
                    `(or (null ,object)
                         (typep ,object
                                '(or ,@(mapcar #'type-specifier
                                        (remove mtype types))
                                  (member ,@(remove nil members))))))
                   ;; The same as above but for all symbols
                   ((and (find (specifier-type 'symbol) types)
                         (find-if #'cons-type-p types))
                    `(or (symbolp ,object)
                         (typep ,object
                                '(or ,@(mapcar #'type-specifier (remove (specifier-type 'symbol) types))))))
                   ((transform-frozen-struct-union-typep object types))
                   ((group-vector-type-length-tests object types))
                   ((group-vector-length-type-tests object types))
                   ((group-array-element-type-tests object types otype))
                   ((source-transform-union-numeric-typep object types))
                   ;; Check for CONSP/SINGLE/DOUBLE-FLOAT-P once.
                   ((let* (single-floats
                           double-floats
                           conses)
                      (loop for type in types
                            do
                            (cond
                              ((numeric-type-p type)
                               (cond ((numtype-aspects-eq type (specifier-type 'double-float))
                                      (push type double-floats))
                                     ((numtype-aspects-eq type (specifier-type 'single-float))
                                      (push type single-floats))))
                              ((cons-type-p type)
                               (push type conses))))
                      (when (or (cdr single-floats)
                                (cdr double-floats)
                                (cdr conses))
                        (flet ((check (sub-types test)
                                 (when (cdr sub-types)
                                   `((and (,test ,object)
                                          (or
                                           ,@(loop for type in sub-types
                                                   do (setf types (remove type types :test #'eq :count 1))
                                                   collect `(typep ,object ',(type-specifier type)))))))))
                          `(boolean-or
                            ,@(and #+64-bit
                                   (not (every #'type-singleton-p single-floats)) ;; tested using EQL
                                   (check single-floats 'single-float-p))
                            ,@(check double-floats 'double-float-p)
                            ,@(check conses 'consp)
                            ,@(loop for type in types
                                    collect `(typep ,object ',(type-specifier type))))))))
                   (t
                    (multiple-value-bind (widetags more-types)
                        (sb-kernel::widetags-from-union-type types)
                      (multiple-value-bind (predicate more-union-types)
                          (split-union-type-tests types)
                        (cond ((and predicate
                                    (< (length more-union-types)
                                       (length more-types)))
                               `(boolean-or (,predicate ,object)
                                            (typep ,object '(or ,@(mapcar #'type-specifier more-union-types)))))
                              (widetags
                               `(boolean-or
                                 (typep ,object '(or ,@(mapcar #'type-specifier more-types)))
                                 ,(or (and (singleton-p widetags)
                                           (loop for (predicate widetag) on sb-vm::*other-pointer-type-vops* by #'cddr
                                                 when (equal widetags widetag)
                                                 return `(,predicate ,object)))
                                      `(%other-pointer-subtype-p ,object ',widetags))))
                              ((and (cdr more-types)
                                    (every #'intersection-type-p more-types)
                                    (let ((common (intersection-type-types (car more-types))))
                                      (loop for type in (cdr more-types)
                                            for types = (intersection-type-types type)
                                            for int = (intersection common types :test #'type=)
                                            always int
                                            do (setf common int)
                                            finally
                                            (let* ((not-vector (specifier-type '(not vector)))
                                                   (rest-ctypes
                                                     (loop for type in more-types
                                                           collect (sb-kernel::%type-intersection
                                                                    (ordered-set-difference (intersection-type-types type) common)))))
                                              ;; (and (or (simple-array t) (simple-array fixnum)) (not vector))
                                              (when (and (member not-vector common)
                                                         (every (lambda (x)
                                                                  (and (array-type-p x)
                                                                       (not (array-type-complexp x))))
                                                                rest-ctypes))
                                                (multiple-value-bind (grouped all-grouped-p)
                                                    (group-array-element-type-tests
                                                     object rest-ctypes (type-intersection otype not-vector))
                                                  (when (and grouped all-grouped-p)
                                                    (let ((rem (remove not-vector common)))
                                                      (return (if rem
                                                                  `(and (typep ,object '(and ,@(mapcar #'type-specifier rem)))
                                                                        ,grouped)
                                                                  grouped))))))
                                              (let ((common-test `(typep ,object '(and ,@(mapcar #'type-specifier common))))
                                                    (rest-test `(typep ,object '(or ,@(mapcar #'type-specifier rest-ctypes)))))
                                                (return
                                                  (if (every (lambda (x)
                                                               (and (negation-type-p x)
                                                                    (not (sb-kernel::hairy-type-p (negation-type-type x)))))
                                                             common)
                                                      `(and ,rest-test ,common-test)
                                                      `(and ,common-test ,rest-test)))))))))
                              (t
                               `(boolean-or
                                 ,@(mapcar (lambda (x)
                                             `(typep ,object ',(type-specifier x)))
                                           more-types)))))))))))))

(defun source-transform-intersection-typep (object type object-type)
  (let (types
        negated)
    ;; Group negated types into a union type which might be better
    ;; handled by source-transform-union-typep above.
    (loop for type in (intersection-type-types type)
          do
          (cond ((hairy-type-p type)
                 ;; These might impose some sort of an order.
                 (setf negated nil)
                 (return))
                ((typep type 'negation-type)
                 (push (negation-type-type type) negated))
                (t
                 (push type types))))
    (cond (negated
           (flet ((test (types negated)
                    `(and ,@(and types
                                 `((typep ,object
                                          '(and ,@(mapcar #'type-specifier types)))))
                          (not
                           (typep ,object
                                  '(or ,@(mapcar (lambda (x) (if (ctype-p x)
                                                                 (type-specifier x)
                                                                 x))
                                          negated))))))
                  (maybe-exactly-struct-type (type negated)
                    ;; If it is "exactly" an ancestral type, it is always more efficient
                    ;; to test LAYOUT= of the type rather than using STRUCTURE-IS-A
                    ;; and then ruling out descendant types individually.
                    (let ((whole (classoid-all-subclassoids type))
                          leftover)
                      (labels ((subtract-neg (neg)
                                 (cond ((typep neg 'structure-classoid)
                                        (dolist (remove (classoid-all-subclassoids neg))
                                          (if (member remove whole)
                                              (setq whole (remove remove whole))
                                              (return-from maybe-exactly-struct-type nil)))) ; just give up
                                       ((union-type-p neg)
                                        (mapc #'subtract-neg (union-type-types neg)))
                                       (t
                                        (push neg leftover)))))
                        (mapc #'subtract-neg negated))
                      (when (singleton-p whole) ; a winner
                        (let* ((layout (info :type :compiler-layout (classoid-name (car whole))))
                               ;; funcallable structures should never get here.
                               (layout-test
                                 `(and (%instancep ,object)
                                       ,(if (vop-existsp :translate layout-eq)
                                            `(layout-eq ,object ,layout ,sb-vm:instance-pointer-lowtag)
                                            `(eq (%instance-layout ,object) ,layout)))))
                          (if leftover
                              `(and ,layout-test
                                    (not (typep ,object
                                                '(or ,@(mapcar #'type-specifier (nreverse leftover))))))
                              layout-test))))))

             (cond
               ((and (eq (car negated) (specifier-type 'vector))
                     (not (cdr negated))
                     (let ((type (and (not (cdr types))
                                      (car types))))
                       (cond ((eq type (specifier-type 'array))
                              ;; (and array (not vector))
                              `(%other-pointer-subtype-p ,object '(,sb-vm:simple-array-widetag ,sb-vm:complex-array-widetag)))
                             ((eq type (specifier-type 'simple-array))
                              ;; All non-vector simple-arrays have the same widetag
                              `(%other-pointer-subtype-p ,object '(,sb-vm:simple-array-widetag)))
                             ((array-type-p type)
                              (test-array-element-type-not-vector object type object-type))))))
               ;; Extract (and symbol (not null))
               ((and (memq (specifier-type 'symbol) types)
                     (let* ((mtype (find-if #'member-type-p negated))
                            (members (when mtype (member-type-members mtype))))
                       (when (member nil members)
                         `(and (non-null-symbol-p ,object)
                               ,(test (delq1 (specifier-type 'symbol) types)
                                      (append (delq1 mtype negated)
                                              (let ((rem (remove nil members)))
                                                (when rem
                                                  `((member ,@rem)))))))))))
               ((and (typep types '(cons structure-classoid null))
                     (eq (classoid-state (car types)) :sealed)
                     (maybe-exactly-struct-type (car types) negated)))
               (t
                (test types negated)))))
          (t
           `(and ,@(mapcar (lambda (x)
                             `(typep ,object ',(type-specifier x)))
                           (intersection-type-types type)))))))

;;; If necessary recurse to check the cons type.
(defun source-transform-cons-typep
    (object type &aux (car-type (cons-type-car-type type))
                      (cdr-type (cons-type-cdr-type type))
                      (car-test-p (not (type= car-type *universal-type*)))
                      (cdr-test-p (not (type= cdr-type *universal-type*))))
   ;; CONSP can be safely weakened to LISTP if either of the CAR
   ;; or CDR test (or both) can distinguish LIST from CONS
   ;; by never returning T when given an input of NIL.
   (labels ((safely-weakened (ctype)
              (typecase ctype
                (member-type
                 (not (member nil (member-type-members ctype))))
                (classoid
                 ;; can't weaken if the specifier is (CONS SYMBOL)
                 (not (ctypep nil ctype)))
                ;; these are disjoint from NIL
                ((or cons-type numeric-type array-type character-set-type)
                 t)
                (intersection-type
                 ;; at least one of them must not spuriously return T
                 (some #'safely-weakened (compound-type-types ctype)))
                (union-type
                 ;; require that none spuriously return T
                 (every #'safely-weakened (compound-type-types ctype)))
                (hairy-type
                 ;; hack - (CONS KEYWORD) is weakenable
                 ;; because NIL is not a keyword.
                 (equal (hairy-type-specifier ctype)
                        '(satisfies keywordp))))))
     (cond
       ((and (not car-test-p) (not cdr-test-p))
        `(consp ,object))
       ((and (not cdr-test-p)
             (member-type-p car-type)
             (vop-existsp :translate car-eq-if-listp)
             (type-singleton-p car-type)
             (typep (first (member-type-members car-type)) '(and symbol (not null))))
        `(car-eq-if-listp ,object ',(first (member-type-members car-type))))
       (t
        (let ((car-test
               (and car-test-p
                    `((typep (car ,object) ',(type-specifier car-type)))))
              (cdr-test
               (and cdr-test-p
                    `((typep (cdr ,object) ',(type-specifier cdr-type))))))
          ;; Being paranoid, perform the safely weakenable test first
          ;; so that the other part doesn't execute on an object that
          ;; it would not have gotten, were the CONSP test not weakened.
          (cond ((and car-test-p (safely-weakened car-type))
                 `(and (listp ,object) ,@car-test ,@cdr-test))
                ((and cdr-test-p (safely-weakened cdr-type))
                 `(and (listp ,object) ,@cdr-test ,@car-test))
                (t
                 `(and (consp ,object) ,@car-test ,@cdr-test))))))))

(defoptimizer (car-eq-if-listp derive-type) ((cons car))
  (unless (types-equal-or-intersect (lvar-type cons) (specifier-type 'cons))
    (specifier-type 'null)))

(defun source-transform-character-set-typep (object type)
  (let ((pairs (character-set-type-pairs type)))
    (or (and (= (length pairs) 1)
             (= (caar pairs) 0)
             (cond
               #+(and sb-unicode (or x86-64 arm64))
               ((= (cdar pairs) (1- base-char-code-limit))
                `(base-char-p ,object))
               ((= (cdar pairs) (1- char-code-limit))
                `(characterp ,object))))
        (let ((n-code (gensym "CODE")))
          `(and (characterp ,object)
                (let ((,n-code (char-code ,object)))
                  (or
                   ,@(loop for pair in pairs
                           collect
                           `(<= ,(car pair) ,n-code ,(cdr pair))))))))))

#+sb-simd-pack
(defun source-transform-simd-pack-typep (object type)
  (let ((mask (simd-pack-type-tag-mask type)))
    (if (= mask sb-kernel::+simd-pack-wild+)
      `(simd-pack-p ,object)
      `(and (simd-pack-p ,object)
            ,(if (= (logcount mask) 1)
                 `(eql (%simd-pack-tag ,object) ,(sb-kernel::simd-pack-mask->tag mask))
                 `(logbitp (%simd-pack-tag ,object) ,mask))))))

#+sb-simd-pack-256
(defun source-transform-simd-pack-256-typep (object type)
  (let ((mask (simd-pack-256-type-tag-mask type)))
    (if (= mask sb-kernel::+simd-pack-wild+)
        `(simd-pack-256-p ,object)
        `(and (simd-pack-256-p ,object)
              ,(if (= (logcount mask) 1)
                   `(eql (%simd-pack-256-tag ,object) ,(sb-kernel::simd-pack-mask->tag mask))
                   `(logbitp (%simd-pack-256-tag ,object) ,mask))))))

#+sb-simd-pack-512
(defun source-transform-simd-pack-512-typep (object type)
  (let ((mask (simd-pack-512-type-tag-mask type)))
    (if (= mask sb-kernel::+simd-pack-wild+)
        `(simd-pack-512-p ,object)
        `(and (simd-pack-512-p ,object)
              ,(if (= (logcount mask) 1)
                   `(eql (%simd-pack-512-tag ,object) ,(sb-kernel::simd-pack-mask->tag mask))
                   `(logbitp (%simd-pack-512-tag ,object) ,mask))))))

;;; Return the predicate and type from the most specific entry in
;;; *TYPE-PREDICATES* that is a supertype of TYPE.
(defun find-supertype-predicate (type)
  (declare (type ctype type))
  (let ((res nil)
        (res-type nil))
    (dolist (x *backend-type-predicates*)
      (let ((stype (car x)))
        (when (and (csubtypep type stype)
                   (or (not res-type)
                       (csubtypep stype res-type)))
          (setq res-type stype)
          (setq res (cdr x)))))
    (values res res-type)))

;;; Return forms to test that OBJ has the rank and dimensions
;;; specified by TYPE, where STYPE is the type we have checked against
;;; (which is the same but for dimensions and element type).
;;;
;;; Secondary return value is true if passing the generated tests implies that
;;; the array has a header.
(defun test-array-dimensions (original-obj type stype simple-array-header-p object-type)
  (declare (type array-type type stype))
  (let ((dims (array-type-dimensions type)))
    (unless (or (eq dims '*)
                (equal dims (array-type-dimensions stype)))
     (let* ((obj `(truly-the ,(type-specifier stype) ,original-obj))
            (header-test (if simple-array-header-p
                             `(simple-array-header-p ,original-obj)
                             `(array-header-p ,original-obj)))
            (object-dims (let ((int (type-intersection object-type (specifier-type 'array))))
                           (if (eq int *empty-type*)
                               '*
                               (ctype-array-dimensions int))))
            (object-rank (unless (eq object-dims '*)
                           (length object-dims))))
       (cond ((cdr dims)
              (values `(,@(cond ((not (eql object-rank (length dims)))
                                 (if (and simple-array-header-p
                                          (vop-existsp :translate simple-array-header-of-rank-p)
                                          (eq (array-type-dimensions stype) '*))
                                     `((simple-array-header-of-rank-p ,original-obj ,(length dims)))
                                     `(,(if simple-array-header-p
                                            `(simple-array-header-p ,original-obj)
                                            `(arrayp ,original-obj))
                                       ,@(when (eq (array-type-dimensions stype) '*)
                                           (if (vop-existsp :translate array-rank=)
                                               `((array-rank= ,obj ,(length dims)))
                                               `((= (array-rank ,obj) ,(length dims))))))))
                                ((not (csubtypep object-type
                                                 (if simple-array-header-p
                                                     (specifier-type 'simple-array)
                                                     (specifier-type 'array))))
                                 `((,(if simple-array-header-p 'simple-array-p 'arrayp)
                                    ,original-obj))))
                        ,@(loop for d in dims
                                for i from 0
                                unless (or (eq '* d)
                                           (and (listp object-dims)
                                                (eql (nth i object-dims) d)))
                                collect `(= (%array-dimension ,obj ,i) ,d)))
                      t))
             ((not dims)
              (values `(,header-test
                        (= (array-rank ,obj) 0))
                      t))
             ((not (array-type-complexp type))
              (if (csubtypep stype (specifier-type 'vector))
                  (values (unless (eq '* (car dims))
                            `((= (vector-length ,obj) ,@dims)))
                          nil)
                  (values (if (eq '* (car dims))
                              `((simple-rank-1-array-*-p ,original-obj))
                              `((simple-rank-1-array-*-p ,original-obj)
                                (= (vector-length (truly-the (simple-array * (*)) ,original-obj)) ,@dims)))
                          nil
                          nil
                          t)))
             (t
              (values (unless (eq '* (car dims))
                        `((= (if ,header-test
                                 (%array-dimension ,obj 0)
                                 (vector-length ,obj))
                             ,@dims)))
                      nil
                      (car dims))))))))

;;; Return forms to test that OBJ has the element-type specified by type
;;; specified by TYPE, where STYPE is the type we have checked against (which
;;; is the same but for dimensions and element type). If HEADERP is true, OBJ
;;; is guaranteed to be an array-header.
(defun test-array-element-type (obj type stype headerp pred length object-type)
  (declare (type array-type type stype))
  (let ((eltype (array-type-specialized-element-type type)))
    (unless (or (type= eltype (array-type-specialized-element-type stype))
                (eq eltype *wild-type*)
                (csubtypep object-type
                           (make-array-type '*
                                            :element-type eltype
                                            :specialized-element-type eltype)))
      (let* ((typecode (sb-vm:saetp-typecode (find-saetp-by-ctype eltype)))
             (complexp (array-type-complexp type))
             (headerp (or headerp
                          (not (types-equal-or-intersect object-type
                                                         (specifier-type 'vector))))))
        (cond ((and headerp (not complexp))
               (let ((obj `(truly-the ,(type-specifier stype) ,obj)))
                 ;; If we know OBJ is an array header, and that the array is
                 ;; simple, we also know there is exactly one indirection to
                 ;; follow.
                 `(#-x86-64
                   (eq (%other-pointer-widetag (%array-data ,obj)) ,typecode)
                   #+x86-64
                   (widetag= (%array-data ,obj) ,typecode))))
              ((not complexp)
               (values
                `((and (%other-pointer-p ,obj)
                       (let ((widetag (%other-pointer-widetag object)))
                         (eq ,typecode
                             (if (eq widetag sb-vm:simple-array-widetag)
                                 (%other-pointer-widetag (%array-data object))
                                 widetag)))))
                ;; skip checking for array.
                t))
              (t
               (ecase pred
                 (arrayp
                  (values `((and (%other-pointer-p ,obj)
                                 (let ((data ,obj))
                                   (and
                                    ,@(when (eq complexp t)
                                        `((/= (%other-pointer-widetag data)
                                              ,@(unless headerp
                                                  `(,typecode))
                                              sb-vm:simple-array-widetag)))
                                    (loop
                                     (let ((widetag (%other-pointer-widetag data)))
                                       (if (eq widetag ,typecode)
                                           (return t)
                                           (if (or (eq widetag sb-vm:simple-array-widetag)
                                                   (>= widetag sb-vm:complex-base-string-widetag))
                                               (setf data (%array-data data))
                                               (return nil)))))))))
                          t))
                 (vectorp
                  (if length
                      (values `((and (%other-pointer-p ,obj)
                                     (let ((widetag (%other-pointer-widetag ,obj)))
                                       (,@(if (eq complexp t)
                                              '(progn)
                                              `(if (eq widetag ,typecode)
                                                   (= (vector-length (truly-the (simple-array * (*)) ,obj)) ,length)))
                                        (and (= widetag sb-vm:complex-vector-widetag)
                                             (= (%array-dimension (truly-the (and (array * (*))
                                                                                  (not simple-array)) ,obj) 0)
                                                ,length)
                                             (let ((data ,obj))
                                               (loop
                                                (setf data (%array-data data))
                                                (let ((widetag (%other-pointer-widetag data)))
                                                  (if (eq widetag ,typecode)
                                                      (return t)
                                                      (unless (or (eq widetag sb-vm:simple-array-widetag)
                                                                  (>= widetag sb-vm:complex-vector-widetag))
                                                        (return nil)))))))))))
                              t
                              t)
                      (values `((and (%other-pointer-p ,obj)
                                     (let ((widetag (%other-pointer-widetag ,obj)))
                                       (,@(if (eq complexp t)
                                              '(progn)
                                              `(if (eq widetag ,typecode)
                                                   t))
                                           (and (= widetag sb-vm:complex-vector-widetag)
                                                (let ((data ,obj))
                                                  (loop
                                                   (setf data (%array-data data))
                                                   (let ((widetag (%other-pointer-widetag data)))
                                                     (if (eq widetag ,typecode)
                                                         (return t)
                                                         (unless (or
                                                                  (eq widetag sb-vm:simple-array-widetag)
                                                                  (>= widetag sb-vm:complex-vector-widetag))
                                                           (return nil)))))))))))
                              t))))))))))

(defun test-array-element-type-not-vector (obj type object-type)
  (declare (type array-type type))
  (let ((eltype (array-type-specialized-element-type type)))
    (unless (or (eq eltype *wild-type*)
                (csubtypep object-type
                           (make-array-type '*
                                            :element-type eltype
                                            :specialized-element-type eltype)))
      (let* ((typecode (sb-vm:saetp-typecode (find-saetp-by-ctype eltype)))
             (complexp (array-type-complexp type)))
        (cond ((not complexp)
               `(and (%other-pointer-p ,obj)
                     (let ((widetag (%other-pointer-widetag object)))
                       (and (eq widetag sb-vm:simple-array-widetag)
                            (eq ,typecode (%other-pointer-widetag (%array-data object))))))))))))

;;; If we can find a type predicate that tests for the type without
;;; dimensions, then use that predicate and test for dimensions.
;;; Otherwise, just do %TYPEP.
(defun source-transform-array-typep (object type object-type)
  ;; Intercept (SIMPLE-ARRAY * (*)) because otherwise it tests
  ;; (AND SIMPLE-ARRAY (NOT ARRAY-HEADER)) to weed out rank 0 and >1.
  ;; By design the simple arrays of of rank 1 occupy a contiguous
  ;; range of widetags, and unlike the arbitrary-widetags code for unions,
  ;; this nonstandard predicate can be generically defined for all backends.
  (let ((dims (array-type-dimensions type))
        (et (array-type-element-type type)))
    (cond ((and (not (array-type-complexp type))
                (eq et *wild-type*)
                (equal dims '(*)))
           `(simple-rank-1-array-*-p ,object))
          ((let ((int (type-intersection type object-type)))
             (when (and (array-type-p int)
                        (not (array-type-complexp int))
                        (neq (array-type-specialized-element-type int) *wild-type*))
               (cond
                 ;; (typep vector '(simple-array double-float)) =>
                 ;; (typep x '(simple-array double-float (*)), which is a single widetag check.
                 ((and (eq dims '*)
                       (typep (array-type-dimensions int) '(cons t null)))
                  `(typep ,object ',(type-specifier
                                     (make-array-type '(*)
                                                      :element-type (array-type-element-type int)
                                                      :specialized-element-type (array-type-specialized-element-type int)
                                                      :complexp nil))))
                 ;; (typep simple-array '(array double-float (* *)) =>
                 ;; (typep x '(simple-array double-float (* *))), without checking for displaced arrays.
                 ((and (eq (array-type-complexp type) :maybe)
                       (not (array-type-complexp int)))
                  `(typep ,object ',(type-specifier
                                     (make-array-type dims
                                                      :element-type et
                                                      :specialized-element-type (array-type-specialized-element-type type)
                                                      :complexp nil))))))))
          ;; Don't check dimensions if they are already matching
          ((and (not (eq dims '*))
                (equal dims
                       (let ((int (type-intersection object-type (specifier-type 'array))))
                         (if (eq int *empty-type*)
                             '*
                             (ctype-array-dimensions int)))))
           `(typep ,object ',(type-specifier
                              (make-array-type '*
                                               :element-type et
                                               :specialized-element-type (array-type-specialized-element-type type)
                                               :complexp (array-type-complexp type)))))
          (t
           (multiple-value-bind (pred stype) (find-supertype-predicate type)
             (if (and (array-type-p stype)
                      ;; (If the element type hasn't been defined yet, it's
                      ;; not safe to assume here that it will eventually
                      ;; have (UPGRADED-ARRAY-ELEMENT-TYPE type)=T, so punt.)
                      (not (unknown-type-p (array-type-element-type type)))
                      (or (eq (array-type-complexp stype) (array-type-complexp type))
                          (and (eql (array-type-complexp stype) :maybe)
                               (eql (array-type-complexp type) t))))
                 (let ((complex-tag (and
                                     (eql (array-type-complexp type) t)
                                     (singleton-p dims)
                                     (and (neq et *wild-type*)
                                          (sb-vm:saetp-complex-typecode
                                           (find-saetp-by-ctype (array-type-element-type type))))))
                       (simple-array-header-p
                         (and (null (array-type-complexp stype))
                              (listp dims)
                              (cdr dims)))
                       (complexp (and (eql (array-type-complexp stype) :maybe)
                                      (eql (array-type-complexp type) t))))
                   (if complex-tag
                       `(and (%other-pointer-p ,object)
                             (eq (%other-pointer-widetag ,object) ,complex-tag)
                             ,@(unless (eq (car dims) '*)
                                 `((= (%array-dimension ,object 0) ,(car dims)))))
                       (multiple-value-bind (dim-tests headerp length no-check-for-array1)
                           (test-array-dimensions object type stype simple-array-header-p object-type)
                         (multiple-value-bind (type-test no-check-for-array2 length-checked)
                             (test-array-element-type object type stype headerp pred length object-type)
                           (if (or no-check-for-array1 no-check-for-array2)
                               `(and ,@type-test
                                     ,@(unless length-checked
                                         dim-tests))
                               `(and
                                 ,@(cond ((and (eql pred 'vectorp)
                                               complexp)
                                          `((%other-pointer-subtype-p ,object
                                                                      ',(list sb-vm:complex-base-string-widetag
                                                                              #+sb-unicode sb-vm:complex-character-string-widetag
                                                                              sb-vm:complex-bit-vector-widetag
                                                                              sb-vm:complex-vector-widetag))))
                                         ((and (eql pred 'arrayp)
                                               complexp)
                                          `((%other-pointer-subtype-p ,object
                                                                      ',(list sb-vm:complex-base-string-widetag
                                                                              #+sb-unicode sb-vm:complex-character-string-widetag
                                                                              sb-vm:complex-bit-vector-widetag
                                                                              sb-vm:complex-vector-widetag
                                                                              sb-vm:complex-array-widetag))))
                                         (t
                                          `(,@(unless (or (and headerp (eql pred 'arrayp))
                                                          simple-array-header-p)
                                                ;; ARRAY-HEADER-P from DIM-TESTS will test for that
                                                `((,pred ,object)))
                                            ,@(when complexp
                                                `((typep ,object '(not simple-array)))))))
                                 ,@dim-tests
                                 ,@type-test))))))
                 `(%typep ,object ',(type-specifier type))))))))

;;; Transform a type test against some instance type. The type test is
;;; flushed if the result is known at compile time. If not properly
;;; named, error. If sealed and has no subclasses, just test for
;;; layout-EQ. If a structure then test for layout-EQ and then a
;;; general test based on layout-inherits. Otherwise, look up the indirect
;;; class-cell and call CLASS-CELL-TYPEP at runtime.
(deftransform %instance-typep ((object spec) * * :node node)
  (aver (constant-lvar-p spec))
  (let* ((spec (lvar-value spec))
         (class (specifier-type spec))
         (name (classoid-name class))
         (otype (lvar-type object)))
    (cond
      ;; Flush tests whose result is known at compile time.
      ((not (types-equal-or-intersect otype class))
       nil)
      ((csubtypep otype class)
       t)
      ;; If not properly named, error.
      ((not (and name (eq (find-classoid name) class)))
       (compiler-error "can't compile TYPEP of anonymous or undefined ~
                        class:~%  ~S"
                       class))
      ((eq class (type-intersection otype (specifier-type 'instance)))
       `(%instancep object))
      (t
       ;; Delay the type transform to give type propagation a chance.
       (delay-ir1-transform node :ir1-phases)
       (transform-instance-typep class)))))

;;; Notice that there are some instance types for which it is almost impossible
;;; to create. One such is SEQUENCE, viz: (make-instance 'sequence) =>
;;;   "Cannot allocate an instance of #<BUILT-IN-CLASS SEQUENCE>."
;;; We should not need to check for that, just the 'inherits' vector.
;;; However, bootstrap code does a sleazy thing, making an instance of
;;; the abstract base type which is impossible for user code to do.
;;;
;;; Preferably the prototype instance for SEQUENCE would be one that could
;;; exist, so it would be a STANDARD-OBJECT and SEQUENCE. But it's not.
;;; Hence we would have to check for a layout that no code using the documented
;;; sequence API would ever see, just to get the boundary case right.
;;; The for STREAM and FILE-STREAM.
;;; But there was precedent for builtin class prototype instances
;;; failing their type predicate, i.e. (TYPEP (CLASS-PROTOTYPE X) X) => NIL
;;; which was fixed in git rev d60a6d30.
;;; Also for what it's worth, some builtins use a prototype object that is strictly
;;; deeper than layout of the named class because it is indeed the case that no
;;; object's layout can ever be EQ to that of the ancestor.
;;; e.g. a fixnum as representative of class REAL.
;;; So in actual practice, you can't make something that is a pure STREAM, etc.

;;; TODOs:
;;; 1. There is an additional tweak that can potentially return false in one fewer
;;;    conditional branch if the layout being tested has depthoid 8 (or 9 if #+64-bit).
;;;    In that scenario, if the ID word of the candidate structure's layout does not
;;;    exist, then it's the 0th bitmap word and safe to read always. Therefore
;;;    STRUCTURE-IS-A and depthoid can be tested in that order. If there is no ID match,
;;;    there's no depthoid test. If there is an ID match, it's the same as before.
;;; 2. Since all backends implement STRUCTURE-IS-A, is there any reason that the
;;;    depthoid test is in the transform's expansion and not baked into that vop?
;;;    Putting it in the vop could be better for some backends,
;;;    and would eliminate the ad-hoc LAYOUT-DEPTHOID-GE vop.

#-(or x86 x86-64) ; vop-translated for these 2
(defmacro layout-depthoid-ge (layout depthoid)
  `(>= (layout-depthoid ,layout) ,depthoid))
(symbol-macrolet ((get-hash 'layout-clos-hash)
                  (get-flags 'layout-flags))
(defun transform-instance-typep (classoid)
  (binding*
      ((name (classoid-name classoid))
       (layout (let ((res (info :type :compiler-layout name)))
                 (when (and res (not (layout-invalid res))) res)))
       ((lowtag lowtag-test slot-reader lowtag-type)
        (cond ((csubtypep classoid (specifier-type 'funcallable-instance))
               (values sb-vm:fun-pointer-lowtag
                       '(function-with-layout-p (truly-the funcallable-instance object))
                       '(%fun-layout (truly-the funcallable-instance object))
                       'funcallable-instance))
              ((csubtypep classoid (specifier-type 'instance))
               (values sb-vm:instance-pointer-lowtag
                       '(%instancep (truly-the instance object))
                       '(%instance-layout (truly-the instance object))
                       'instance))))
       (depthoid (if layout (layout-depthoid layout) -1))
       (type (make-symbol "TYPE")))
    (declare (ignorable layout))

    (acond
    ;; Easiest case first: single bit test.
          ((sb-vm::struct-typep-bit-test-p name)
            (if (vop-existsp :translate structure-typep)
                `(structure-typep object ,layout)
                `(and (%instancep object)
                      (logtest (,get-flags (%instance-layout (truly-the instance object)))
                               ,it))))

          ;; Next easiest: Sealed and no subtypes. Typically for DEFSTRUCT only.
          ;; Even if you don't seal a DEFCLASS, we're allowed to assume that things
          ;; won't change, as per CLHS 3.2.2.3 on Semantic Constraints:
          ;;  "Classes defined by defclass in the compilation environment must be defined
          ;;  at run time to have the same superclasses and same metaclass."
          ;; I think that means we should know the lowtag always. Nonetheless, this isn't
          ;; an important scenario, and only if you _do_ seal a class could this case be
          ;; reached; users rarely seal their classes since the standard doesn't say how.
          ((and layout
                (eq (classoid-state classoid) :sealed)
                (not (classoid-subclasses classoid)))
           (cond ((and (eq lowtag sb-vm:instance-pointer-lowtag)
                       (vop-existsp :translate structure-typep))
                  `(structure-typep object ,layout))
                 (lowtag-test
                  `(and ,lowtag-test
                        ,(if (vop-existsp :translate layout-eq)
                             `(layout-eq (truly-the ,lowtag-type object) ,layout ,lowtag)
                             `(eq ,slot-reader ,layout))))
                 (t
                  ;; `(eq ,layout
                  ;;      (if-vop-existsp (:translate %instanceoid-layout)
                  ;;        (%instanceoid-layout object)
                  ;;        ;; Slightly quicker than LAYOUT-OF. See also %PCL-INSTANCE-P
                  ;;        (cond ((%instancep object) (%instance-layout (truly-the instance object)))
                  ;;              ((funcallable-instance-p object) (%fun-layout (truly-the funcallable-instance object)))
                  ;;              (t ,(find-layout 't)))))
                  (bug "Unexpected metatype for ~S" layout))))

          ;; All other structure types
          ((and (typep classoid 'structure-classoid) layout)
            ;; structure type tests; hierarchical layout depths
            (aver (eql lowtag sb-vm:instance-pointer-lowtag))
            ;; we used to check for invalid layouts here, but in fact that's both unnecessary and
            ;; wrong; it's unnecessary because structure classes can't be redefined, and it's wrong
            ;; because it is quite legitimate to pass an object with an invalid layout
            ;; to a structure type test.
           (if (vop-existsp :translate structure-typep)
               ;; A single VOP is easier to optimize later
               `(structure-typep object ,layout)
               `(and (%instancep object)
                     ,(if (<= depthoid sb-kernel::layout-id-vector-fixed-capacity)
                          `(%structure-is-a (%instance-layout (truly-the instance object)) ,layout)
                          `(let ((,type (%instance-layout (truly-the instance object))))
                             (and (layout-depthoid-ge ,type ,depthoid)
                                  (%structure-is-a ,type ,layout)))))))

          ((> depthoid 0)
           ;; fixed-depth ancestors of non-structure types:
           ;; STREAM, FILE-STREAM, STRING-STREAM, and SEQUENCE.
            #+sb-xc-host (when (typep classoid 'static-classoid)
                           ;; should have use :SEALED code above
                           (bug "Non-frozen static classoids ~S" name))
            (let ((guts `((when (zerop (,get-hash ,type))
                            (setq ,type (update-object-layout object)))
                          ,(ecase name
                            (stream
                             `(logtest (,get-flags ,type) ,+stream-layout-flag+))
                            (file-stream
                             `(logtest (,get-flags ,type) ,+file-stream-layout-flag+))
                            (string-stream
                             `(logtest (,get-flags ,type) ,+string-stream-layout-flag+))
                            ;; Testing the type EXTENDED-SEQUENCE tests for #<LAYOUT of SEQUENCE>.
                            ;; It can only arise from a direct invocation of TRANSFORM-INSTANCE-TYPEP,
                            ;; because the lisp type is not a classoid. It's done this way to define
                            ;; the logic once only, instead of both here and src/code/pred.lisp.
                            (sequence
                             `(logtest (,get-flags ,type) ,+sequence-layout-flag+))))))
              (if lowtag-test
                  `(and ,lowtag-test (let ((,type ,slot-reader)) ,@guts))
                  (if-vop-existsp (:translate %instanceoid-layout)
                    `(let ((,type (%instanceoid-layout object))) ,@guts)
                    `(block typep
                       (let ((,type (cond ((%instancep object)
                                           (%instance-layout (truly-the instance object)))
                                          ((funcallable-instance-p object)
                                           (%fun-layout (truly-the funcallable-instance object)))
                                          (t (return-from typep nil)))))
                         ,@guts))))))

          (t
           `(classoid-cell-typep ',(find-classoid-cell name :create t)
                                 object))))))

;;; Transform to backend predicates without delaying, they have their
;;; own optimizers and are visible to constraints.
;;; Should evaluate OBJECT once.
(defun %source-transform-typep-simple (object type &optional ctype)
  (let ((ctype (or ctype
                   (handler-bind
                       ((sb-kernel::parse-deprecated-type
                          (lambda (c)
                            c
                            (return-from %source-transform-typep-simple))))
                     (careful-specifier-type type)))))
    (when ctype
      (or
       (cond ((eq ctype *universal-type*) `(progn ,object t))
             ((eq ctype *empty-type*) `(progn ,object nil)))
       (and (not (intersection-type-p ctype))
            (multiple-value-bind (constantp value) (type-singleton-p ctype)
              (and constantp
                   `(eql ,object ',value))))
       (handler-case
           (or
            (when (eq ctype (specifier-type 'boolean))
              `(let ((object ,object))
                 (if (eq object nil)
                     t
                     (eq object t))))
            (let ((pred (backend-type-predicate ctype)))
              (when pred `(,pred ,object)))
            (let* ((negated (type-negation ctype))
                   (pred (backend-type-predicate negated)))
              (cond (pred
                     `(not (,pred ,object)))
                    ((numeric-type-p negated)
                     `(not (typep ,object ',(type-specifier negated))))))
            (when (classoid-p ctype)
              `(%instance-typep ,object ',type)))
         #+sb-xc-host
         (sb-kernel::cross-type-warning
             nil))))))

;;; If the specifier argument is a quoted constant, then we consider
;;; converting into a simple predicate or other stuff. If the type is
;;; constant, but we can't transform the call, then we convert to
;;; %TYPEP. We only pass when the type is non-constant. This allows us
;;; to recognize between calls that might later be transformed
;;; successfully when a constant type is discovered. We don't give an
;;; efficiency note when we pass, since the IR1 transform will give
;;; one if necessary and appropriate.
;;;
;;; If the type is TYPE= to a type that has a predicate, then expand
;;; to that predicate. Otherwise, we dispatch off of the type's type.
;;; These transformations can increase space, but it is hard to tell
;;; when, so we ignore policy and always do them.
(defun transform-typep (object object-lvar type ctype node)
  (or
   (%source-transform-typep-simple object type ctype)
   (progn
     (delay-ir1-transform node :constraint)
     (typecase ctype
       (hairy-type
        (source-transform-hairy-typep object ctype node))
       (negation-type
        (source-transform-negation-typep object ctype))
       (numeric-type
        (source-transform-numeric-typep object ctype))
       ((or union-type numeric-union-type)
        (source-transform-union-typep object object-lvar ctype))
       (intersection-type
        (source-transform-intersection-typep object ctype (lvar-type object-lvar)))
       (member-type
        (let ((members (member-type-members ctype)))
          (if (<= (length members) 3) ;; Transform a test for BOOLEAN quicker
              `(boolean-or ,@(loop for m in members
                                   collect `(eql ,object ',m)))
              `(if (member ,object ',members) t))))
       (args-type
        (compiler-warn "illegal type specifier for TYPEP: ~S" type)
        (return-from transform-typep (values nil t)))
       (array-type
        (source-transform-array-typep object ctype (lvar-type object-lvar)))
       (cons-type
        (source-transform-cons-typep object ctype))
       (character-set-type
        (source-transform-character-set-typep object ctype))
       #+sb-simd-pack
       (simd-pack-type
        (source-transform-simd-pack-typep object ctype))
       #+sb-simd-pack-256
       (simd-pack-256-type
        (source-transform-simd-pack-256-typep object ctype))
       #+sb-simd-pack-512
       (simd-pack-512-type
        (source-transform-simd-pack-512-typep object ctype))
       (t nil)))
   `(%typep ,object ',type)))

;;; These things will be removed by the tree shaker, so no #+ needed.
(defvar *interesting-types* nil)
(defun involves-alien-p (ctype)
  (sb-kernel::map-type
   (lambda (type)
     (when (alien-type-type-p type) (return-from involves-alien-p t)))
   ctype))
(defun dump/restore-interesting-types (op)
  (declare (ignorable op))
  #+collect-typep-regression-dataset
  (ecase op
   (write
    (when *interesting-types*
      (let ((list (sort (loop for k being each hash-key of *interesting-types* collect k)
                        #'string< :key #'write-to-string)))
        (with-open-file (f "interesting-types.lisp-expr" :direction :output
                         :if-exists :supersede  :if-does-not-exist :create)
          (let ((*package* #+sb-xc-host (find-package "XC-STRICT-CL")
                           #-sb-xc-host #.(find-package "SB-KERNEL"))
                (*print-pretty* nil)
                (*print-length* nil)
                (*print-level* nil)
                (*print-readably* t))
            (dolist (item list)
              (write (uncross item) :stream f)
              (terpri f)))))))
   (read
    (unless (hash-table-p *interesting-types*)
      (setq *interesting-types* (make-hash-table :test 'equal :synchronized t)))
    (with-open-file (f "interesting-types.lisp-expr" :if-does-not-exist nil)
      (when f
        (let ((*package* (find-package "SB-KERNEL")))
          (loop (let ((expr (read f nil f)))
                  (when (eq expr f) (return))
                  (format t "Read ~a~%" expr)
                  (setf (gethash expr *interesting-types*) t))))))
    *interesting-types*)))

;;;; coercion

;;; Constant-folding.
;;;
#-sb-xc-host
(defoptimizer (coerce optimizer) ((x type) node)
  (when (and (constant-lvar-p x) (constant-lvar-p type))
    (let ((value (lvar-value x)))
      (when (or (numberp value) (characterp value))
        (%constant-fold-call node)
        t))))

;;; Drops dimension information from vector types.
;;; Returns four values
;;; * vector ctype
;;; * upgraded-element ctype or requsted element
;;; * T if the upgraded-element is upgraded, i.e. it
;;;   does not contain any unknown types.
;;; * T if there were any dimensions
(defun simplify-vector-type (type)
  (labels ((process-compound-type (types)
             (let (array-types
                   element-types
                   (upgraded t)
                   dimensions-removed)
               (dolist (type types)
                 (unless (or (hairy-type-p type)
                             (negation-type-p type))
                   (multiple-value-bind (type et upgraded dimensions) (simplify type)
                     (push type array-types)
                     (push et element-types)
                     (when dimensions
                       (setf dimensions-removed t))
                     (unless upgraded
                       (setf upgraded nil)))))
               (values (apply #'type-union array-types)
                       (if (member *wild-type* element-types)
                           *wild-type*
                           (apply #'type-union element-types))
                       upgraded
                       dimensions-removed)))
           (simplify (type)
             (cond ((and (array-type-p type)
                         (singleton-p (array-type-dimensions type)))
                    (let* ((upgraded t)
                           (et (array-type-specialized-element-type type))
                           (et (cond ((neq et *wild-type*)
                                      et)
                                     ((eq (array-type-element-type type) *wild-type*)
                                      et)
                                     (t
                                      (setf upgraded nil)
                                      (array-type-element-type type)))))
                      (values (specifier-type
                               (list (if (array-type-complexp type)
                                         'array
                                         'simple-array)
                                     (type-specifier et)
                                     '(*)))
                              et
                              upgraded
                              (not (eq (car (array-type-dimensions type)) '*)))))
                   ((union-type-p type)
                    (process-compound-type (union-type-types type)))
                   ((intersection-type-p type)
                    (process-compound-type (intersection-type-types type)))
                   ((member-type-p type)
                    (process-compound-type
                     (mapcar #'ctype-of (member-type-members type))))
                   (t
                    (error "~a is not a subtype of VECTOR." type)))))
    (simplify type)))

(defun strip-array-dimensions-and-complexity (type &optional simple strip-et)
  (labels ((process-compound-type (types)
             (let (array-types)
               (dolist (type types)
                 (unless (or (hairy-type-p type)
                             (sb-kernel::negation-type-p type))
                   (push (strip type) array-types)))
               (apply #'type-union array-types)))
           (strip (type)
             (cond ((array-type-p type)
                    (let ((dim (array-type-dimensions type)))
                      (multiple-value-bind (et set)
                          (if strip-et
                              (values *wild-type* *wild-type*)
                              (values (array-type-element-type type)
                                      (array-type-specialized-element-type type)))
                       (make-array-type
                        (if (eq dim '*)
                            dim
                            (make-list (length dim)
                                       :initial-element '*))
                        :complexp (if simple
                                      nil
                                      :maybe)
                        :element-type et
                        :specialized-element-type set))))
                   ((union-type-p type)
                    (process-compound-type (union-type-types type)))
                   ((intersection-type-p type)
                    (process-compound-type (intersection-type-types type)))
                   ((member-type-p type)
                    (process-compound-type
                     (mapcar #'ctype-of (member-type-members type))))
                   (t
                    (error "~a is not a subtype of ARRAY." type)))))
    (strip type)))

(defun check-coerce (value-type to-type type-specifier node)
  (flet ((fail ()
           (compiler-warn "Cannot coerce ~s to ~s"
                          (type-specifier value-type)
                          (type-specifier to-type))
           (setf (combination-kind node) :error)
           (give-up-ir1-transform)))
    (cond ((eq to-type *empty-type*)
           (fail))
          ((types-equal-or-intersect value-type to-type))
          ((csubtypep to-type (specifier-type 'sequence))
           (unless (types-equal-or-intersect value-type (specifier-type 'sequence))
             (fail)))
          ((eql type-specifier 'character)
           (unless (types-equal-or-intersect value-type
                                             (specifier-type '(or symbol (simple-string 1) (and string (not simple-string)))))
             (fail)))
          ((csubtypep to-type (specifier-type 'complex))
           (unless (types-equal-or-intersect value-type
                                             (specifier-type 'number))
             (fail)))

          ((csubtypep to-type (specifier-type 'float))
           (unless (types-equal-or-intersect value-type
                                             (specifier-type 'real))
             (fail)))
          ((eq type-specifier 'function)
           (unless (types-equal-or-intersect value-type
                                             (specifier-type '(or symbol cons)))
             (fail)))
          (t
           (fail)))))

(deftransform coerce ((x type) * * :node node)
  (unless (constant-lvar-p type)
    (give-up-ir1-transform))
  (let* ((tval (lvar-value type))
         (tspec (ir1-transform-specifier-type tval))
         (value-type (lvar-type x)))
    (check-coerce value-type tspec tval node)
    ;; Note: The THE forms we use to wrap the results make sure that
    ;; specifiers like (SINGLE-FLOAT 0.0 1.0) can raise a TYPE-ERROR.
    (cond
      ((csubtypep value-type tspec)
       'x)
      ((csubtypep tspec (specifier-type 'double-float))
       `(the ,tval (%double-float x)))
      ((csubtypep tspec (specifier-type 'single-float))
       `(the ,tval (%single-float x)))
      ;; FIXME: #+long-float (t ,(error "LONG-FLOAT case needed"))
      ((csubtypep tspec (specifier-type 'float))
       (if (types-equal-or-intersect value-type (specifier-type 'float))
           `(the ,tval (if (floatp x)
                           x
                           (let ((r (the* (real :silent-conflict t) x)))
                             (declare (muffle-conditions code-deletion-note))
                             (sb-kernel:%single-float r))))
           `(the ,tval (%single-float x))))
      ((csubtypep tspec (specifier-type 'complex))
       (multiple-value-bind (part-type result-type)
           (cond ((and (numeric-type-p tspec)
                       (numeric-type-format tspec))) ; specific FLOAT type
                 ((csubtypep tspec (specifier-type '(complex float)))
                  ;; unspecific FLOAT type
                  'float)
                 ((csubtypep tspec (specifier-type '(complex rational)))
                  (values 'rational `(or ,tval rational)))
                 (t
                  (values t `(or ,tval rational))))
         (let ((result-type (or result-type tval)))
           `(cond
              ((not (typep x 'complex))
               (the ,result-type (complex (coerce x ',part-type))))
              ((typep x ',tval)
               x)
              (t         ; X is COMPLEX, but not of the requested type
               ,(if (eq part-type 'rational)
                    ;; Can't coerce non-rational to a rational and
                    ;; CHECK-COERCE will warn, so just full call
                    ;; COERCE and let it signal an error.
                    `(locally (declare (notinline coerce))
                       (coerce x ',tval))
                    `(the ,result-type
                          (complex (coerce (realpart x) ',part-type)
                                   (coerce (imagpart x) ',part-type)))))))))
      ((eq tval 'character)
       `(character x))
      ;; Handle specialized element types for 1D arrays.
      ((multiple-value-bind (result already-type-p dimension specialization)
           (cond ((and (array-type-p tspec)
                       (neq (array-type-complexp tspec) t) ; :MAYBE and NIL are good
                       (not (contains-unknown-type-p (array-type-element-type tspec)))
                       ;; just for requesting (array nil (*)), you lose
                       (neq (array-type-specialized-element-type tspec) *empty-type*)
                       (typep (array-type-dimensions tspec) '(cons t null)))
                  (values tspec
                          `(typep x ',(type-specifier tspec))
                          (car (array-type-dimensions tspec))
                          (let ((et (array-type-specialized-element-type tspec)))
                            (unless (or (eq et *universal-type*) ; don't need
                                        ;; * is illegal as :element-type; in this context
                                        ;; it means to produce a SIMPLE-VECTOR
                                        (eq et *wild-type*))
                              `(:element-type ',(type-specifier et))))))
                 ;; Check for string types.  This loses on (STRING 1) and such.
                 #+sb-unicode
                 ((type= tspec (specifier-type 'simple-string))
                  (values 'simple-string '(simple-string-p x) '* '(:element-type 'character)))
                 #+sb-unicode
                 ((type= tspec (specifier-type 'string))
                  (values 'string '(stringp x) '* '(:element-type 'character))))
         (when result
           ;; If the dimension is in the type, we check the input length if safety > 0,
           ;; though technically CLHS would allow not checking in safety < 3.
           ;; And if mismatch occurs in unsafe code, the results accords with the
           ;; specifier, NOT the dimension of the input. This is a rational choice
           ;; because one could not argue that incorrect code should have taken the
           ;; bad input's length when COERCE was asked for an exact type of output.
           (or
            (and (eq dimension '*)
                 (cmatch (node)
                   ((coerce (:lvar lvar (reverse x)) *)
                    (when (lvar-almost-immediately-used-p lvar :flushable t)
                      `(truly-the ,result
                                  ;; The make-array transform can handle this
                                  (make-array (length x) ,@specialization :initial-contents (reverse x)))))
                   ((coerce (nreverse x) *)
                    `(truly-the ,result
                                (if ,already-type-p
                                    (nreverse x)
                                    (make-array (length x) ,@specialization :initial-contents (reverse x)))))
                   (t
                    nil)))
            `(truly-the ,result
                        (if ,already-type-p
                            x
                            ,(cond ((eq dimension '*)
                                    #+ubsan
                                    ;; Passing :INITIAL-CONTENTS avoids allocating ubsan shadow bits,
                                    ;; but redundantly checks the length of the input in MAKE-ARRAY's
                                    ;; transform because we don't or can't infer that LENGTH gives the
                                    ;; same answer each time it is called on X. There may be a way to
                                    ;; extract more efficiency - at least eliminate the unreachable
                                    ;; error-signaling code on mismatch - but I don't care to try.
                                    `(make-array (length x) ,@specialization :initial-contents x)
                                    #-ubsan ; better: do not generate a redundant LENGTH check
                                    `(replace (make-array (length x) ,@specialization) x))
                                   ((policy node (= safety 0)) ; Disregard the input length
                                    `(replace (make-array ,dimension ,@specialization) x))
                                   (t
                                    `(make-array ,dimension ,@specialization :initial-contents x)))))))))
      ((type= tspec (specifier-type 'list))
       `(coerce-to-list x))
      ((csubtypep tspec (specifier-type 'extended-sequence))
       (let ((class (and (symbolp tval) (find-class tval nil))))
         (if (null class)
             (give-up-ir1-transform)
             `(coerce-to-extended-sequence x (load-time-value (find-class ',tval) t)))))
      ((type= tspec (specifier-type 'function))
       (if (csubtypep (lvar-type x) (specifier-type 'symbol))
           `(coerce-symbol-to-fun x)
           ;; if X can later be derived as FUNCTION then we don't want
           ;; to call COERCE-TO-FUN, because there's no smartness
           ;; that can undo that and see that it's really (IDENTITY X).
           (progn (delay-ir1-transform node :constraint)
                  `(coerce-to-fun x))))
      ((multiple-value-bind (p really)
           (csubtypep tspec
                      (specifier-type '(or sequence character complex float function)))
         (and really
              (not p)))
       `(the* (,tspec :context coerce-context) x))
      (t
       (give-up-ir1-transform
        "~@<open coding coercion to ~S not implemented.~:@>"
        tval)))))

(when-vop-existsp (:translate unsigned-byte-x-p)
  (deftransform unsigned-byte-x-p ((object x) (t t) * :important nil :node node)
    (ir1-transform-type-predicate object (make-numeric-type 'unsigned-byte (lvar-value x)) node)))

(deftransform signed-byte-x-p ((object x) (t t) * :important nil :node node)
  (block nil
    (catch 'give-up-ir1-transform
      (return (ir1-transform-type-predicate object
                                            (make-numeric-type 'signed-byte (lvar-value x)) node)))
    (delay-ir1-transform node :ir1-phases)
    (let ((x (lvar-value x))
          (unsigned (lvar-subtypep object unsigned-byte)))
      (multiple-value-bind (q r) (truncate x sb-vm:n-word-bits)
        `(if (fixnump object)
             t
             (if (bignump object)
                 ,(if (zerop r)
                      `(<= (%bignum-length (truly-the bignum object)) ,q)
                      (multiple-value-bind (digits left) (truncate (1- x) sb-vm:n-word-bits)
                        `(let ((len (%bignum-length (truly-the bignum object))))
                           (cond
                             ((< len ,(1+ digits)) t)
                             ((> len ,(1+ digits)) nil)
                             (t
                              (let ((digit (sb-bignum:%bignum-ref (truly-the bignum object) ,digits)))
                                ,(if unsigned
                                     (if (zerop left)
                                         `(eq digit 0)
                                         `(typep digit '(unsigned-byte ,left)))
                                     `(typep (mask-signed-field sb-vm:n-word-bits digit)
                                             '(signed-byte ,(1+ left))))))))))))))))

(deftransform %other-pointer-p ((object))
  (let ((type (lvar-type object)))
    (cond ((not (types-equal-or-intersect type (specifier-type 'other-pointer)))
           nil)
          ((or (csubtypep type (specifier-type 'other-pointer))
               ;; It doesn't negate to this type, so check both
               (csubtypep type (specifier-type '(not (or fixnum #+64-bit single-float
                                                                list function instance character)))))
           t)
          ((give-up-ir1-transform)))))

;;; BIGNUMP is simpler than INTEGERP, so if we can rule out FIXNUM then ...
(deftransform integerp ((x) ((not fixnum)) * :important nil) '(bignump x))

(deftransform structure-typep ((object type) (t t) * :node node)
  (if (types-equal-or-intersect (lvar-type object) (specifier-type 'instance))
      (give-up-ir1-transform)
      nil))

(deftransform structure-typep ((object type) (t (constant-arg t)))
  (let* ((layout (lvar-value type))
         (type (layout-classoid layout))
         (diff (type-difference (lvar-type object) type))
         (pred (backend-type-predicate diff)))
    (cond ((not (types-equal-or-intersect (lvar-type object) type))
           nil)
          ((csubtypep (lvar-type object) type)
           t)
          (pred
           `(not (,pred object)))
          (t
           (give-up-ir1-transform)))))

(deftransform classoid-cell-typep ((cell object) ((constant-arg t) t))
  (let* ((type (specifier-type (classoid-cell-name (lvar-value cell))))
         (diff (type-difference (lvar-type object) type))
         (pred (backend-type-predicate diff)))
    (if pred
        `(not (,pred object))
        (give-up-ir1-transform))))

(when-vop-existsp (:translate signed-byte-8-p)
  (macrolet ((def (bits)
               `(deftransform ,(symbolicate "SIGNED-BYTE-" (princ-to-string bits) "-P")
                    ((x) (unsigned-byte) * :important nil)
                  '(typep x '(unsigned-byte ,(1- bits))))))
    (def 8)
    (def 16)
    #+64-bit
    (def 32)))

;;; source-transform-union-typep would generate the same thing but
;;; it's too complicated to be optimized later, hence the delay.
(deftransform string-designator-p ((x) * * :node node)
  (delay-ir1-transform node :constraint)
  `(or (%other-pointer-subtype-p x '(,sb-vm:symbol-widetag ,@sb-vm::+string-widetags+))
       (null (truly-the (not (or (and symbol (not null)) string)) x))
       (characterp (truly-the (not (or symbol string)) x))))

(defoptimizer (check-type-error-trap derive-type) ((place place-value type/string))
  (when (constant-lvar-p type/string)
    (let ((type (lvar-value type/string)))
      (if (stringp type)
          (careful-specifier-type (cdr (lvar-value place)))
          (careful-specifier-type type)))))

(deftransform sequencep ((x) ((not extended-sequence)))
  `(typep x '(or list vector)))

(deftransform simple-array-p ((x) ((not vector)) * :important nil)
  `(%other-pointer-subtype-p x '(,sb-vm:simple-array-widetag)))

;;; See if we can strength-reduce (EQ (TYPE-OF A) (TYPE-OF B)) on structure-objects.
;;; This transform is not valid if the objects could be STANDARD-OBJECT because
;;; an obsolete instance should invoke the obsolete trap.
(defun can-optimize-eq-types-of (node x y)
  (let ((require (specifier-type 'structure-object))
        (x-use (lvar-uses x))
        (y-use (lvar-uses y))
        (x-fun)
        (y-fun))
    (unless (and (combination-p x-use) (combination-p y-use))
      (return-from can-optimize-eq-types-of nil))
    (setq x-fun (combination-fun x-use)
          y-fun (combination-fun y-use))
    (unless (and (or (and (lvar-fun-is x-fun '(class-of)) (lvar-fun-is y-fun '(class-of)))
                     (and (lvar-fun-is x-fun '(type-of)) (lvar-fun-is y-fun '(type-of))))
                 ;; At least 1 arg has to be the required type. Ideally both are
                 (or (csubtypep (lvar-type (first (combination-args x-use))) require)
                     (csubtypep (lvar-type (first (combination-args y-use))) require))
                 ;; X is not immediately used, because a call to TYPE-OF on Y intercedes
                 ;; between TYPE-OF X and calling EQ, and it's not an "uninteresting node"
                 ;; so after some more tests, we check if X,X-USE is acceptable.
                 (almost-immediately-used-p y y-use))
      (return-from can-optimize-eq-types-of nil))
    ;;
    ;; look for the following shape of IR
    ;; + combination +    +--- Ref ---+    +- Ref -+    + combination +    + combination -+
    ;; |             |    |           |    |       |    |             |    |              |
    ;; |             | -> | #'type-of | -> |   ?   | -> |  lv2,lv3    | -> |  lv?,lv1,lv4 |
    ;  | (type-of )  |    |           |    |       |    |  (type-of ) |    |  (eq ...)    |
    ;; +-------------+    +-----------+    +-------+    +-------------+    +--------------+
    ;;   \                  \               \             \
    ;;    -> lv1=X           -> lv2          -> lv3        -> lv4=Y
    ;;
    ;; This could probably be slightly more relaxed but it's cautiously correct
    (flet ((successor (node) (ctran-next (node-next node))))
      (let ((next (successor x-use)) next2 next3)
        (unless (and (eq (lvar-uses (combination-fun y-use)) next)
                     (eq (lvar-uses (first (combination-args y-use)))
                         (setq next2 (successor next)))
                     (eq y-use (setq next3 (successor next2)))
                     (eq node (successor next3)))
          (return-from can-optimize-eq-types-of nil))))
    t))

(deftransform type-of ((object) (structure-object) * :node node :important nil)
  (delay-ir1-transform node :ir1-phases)
  `(classoid-name (layout-classoid (%instance-layout object))))

(deftransform class-of ((object) (structure-object) * :node node :important nil)
  (delay-ir1-transform node :ir1-phases)
  `(classoid-pcl-class (layout-classoid (%instance-layout object))))

(defun widetag-ctype (widetag)
  (declare (type (unsigned-byte 8) widetag))
  (svref
   (load-time-value
    (let ((table (make-array 64 :initial-element nil)))
      (flet ((def (widetag specifier)
               (setf (svref table (ash widetag -2))
                     (specifier-type specifier))))
        (def sb-vm:bignum-widetag 'bignum)
        (def sb-vm:ratio-widetag 'ratio)
        (def sb-vm:single-float-widetag 'single-float)
        (def sb-vm:double-float-widetag 'double-float)
        (def sb-vm:complex-rational-widetag '(complex rational))
        (def sb-vm:complex-single-float-widetag '(complex single-float))
        (def sb-vm:complex-double-float-widetag '(complex double-float))

        (def sb-vm:symbol-widetag '(and symbol (not null)))
        (def sb-vm:sap-widetag 'system-area-pointer)
        (def sb-vm:code-header-widetag 'code-component)
        (def sb-vm:instance-widetag 'instance)
        (def sb-vm:funcallable-instance-widetag 'funcallable-instance)
        (def sb-vm:character-widetag 'character)
        (def sb-vm:weak-pointer-widetag 'weak-pointer)
        (def sb-vm:fdefn-widetag 'fdefn)
        #+sb-simd-pack
        (def sb-vm:simd-pack-widetag 'simd-pack)
        #+sb-simd-pack-256
        (def sb-vm:simd-pack-256-widetag 'simd-pack-256)
        #+sb-simd-pack-512
        (def sb-vm:simd-pack-512-widetag 'simd-pack-512)
        #+sb-simd-pack-512
        (def sb-vm:simd-pack-512-mask-widetag 'simd-pack-512-mask)

        (def sb-vm:simple-array-widetag '(and simple-array (not vector)))

        (def sb-vm:simple-array-nil-widetag '(simple-array nil (*)))
        (def sb-vm:simple-vector-widetag '(simple-array t (*)))
        (def sb-vm:simple-bit-vector-widetag '(simple-array bit (*)))
        (def sb-vm:simple-array-unsigned-byte-2-widetag
             '(simple-array (unsigned-byte 2) (*)))
        (def sb-vm:simple-array-unsigned-byte-4-widetag
             '(simple-array (unsigned-byte 4) (*)))
        (def sb-vm:simple-array-unsigned-byte-7-widetag
             '(simple-array (unsigned-byte 7) (*)))
        (def sb-vm:simple-array-unsigned-byte-8-widetag
             '(simple-array (unsigned-byte 8) (*)))
        (def sb-vm:simple-array-unsigned-byte-15-widetag
             '(simple-array (unsigned-byte 15) (*)))
        (def sb-vm:simple-array-unsigned-byte-16-widetag
             '(simple-array (unsigned-byte 16) (*)))
        (def sb-vm:simple-array-unsigned-byte-31-widetag
             '(simple-array (unsigned-byte 31) (*)))
        (def sb-vm:simple-array-unsigned-byte-32-widetag
             '(simple-array (unsigned-byte 32) (*)))
        (def sb-vm:simple-array-unsigned-fixnum-widetag
             `(simple-array (unsigned-byte ,sb-vm:n-positive-fixnum-bits) (*)))
        #+64-bit
        (def sb-vm:simple-array-unsigned-byte-63-widetag
             '(simple-array (unsigned-byte 63) (*)))
        #+64-bit
        (def sb-vm:simple-array-unsigned-byte-64-widetag
             '(simple-array (unsigned-byte 64) (*)))
        (def sb-vm:simple-array-signed-byte-8-widetag
             '(simple-array (signed-byte 8) (*)))
        (def sb-vm:simple-array-signed-byte-16-widetag
             '(simple-array (signed-byte 16) (*)))
        (def sb-vm:simple-array-signed-byte-32-widetag
             '(simple-array (signed-byte 32) (*)))
        (def sb-vm:simple-array-fixnum-widetag
             '(simple-array fixnum (*)))
        #+64-bit
        (def sb-vm:simple-array-signed-byte-64-widetag
             '(simple-array (signed-byte 64) (*)))
        (def sb-vm:simple-array-single-float-widetag
             '(simple-array single-float (*)))
        (def sb-vm:simple-array-double-float-widetag
             '(simple-array double-float (*)))
        (def sb-vm:simple-array-complex-single-float-widetag
             '(simple-array (complex single-float) (*)))
        (def sb-vm:simple-array-complex-double-float-widetag
             '(simple-array (complex double-float) (*)))

        (def sb-vm:simple-base-string-widetag '(simple-array base-char (*)))
        #+sb-unicode
        (def sb-vm:simple-character-string-widetag
             '(simple-array character (*)))

        (def sb-vm:complex-base-string-widetag
             '(and (vector base-char) (not simple-array)))
        #+sb-unicode
        (def sb-vm:complex-character-string-widetag
             '(and (vector character) (not simple-array)))
        (def sb-vm:complex-bit-vector-widetag
             '(and bit-vector (not simple-array)))
        (def sb-vm:complex-vector-widetag
             '(and vector
                   (not simple-array)
                   (not (vector base-char))
                   #+sb-unicode (not (vector character))
                   (not bit-vector)))
        (def sb-vm:complex-array-widetag
             '(and array (not vector) (not simple-array))))
      table)
    t)
   (ash widetag -2)))

(defun type-from-widetags (widetags)
  (let (result)
    (loop for w in widetags
          for type = (or (widetag-ctype w)
                         (return-from type-from-widetags))
          do (setf result
                   (if result
                       (type-union result type)
                       type)))
    result))

(deftransform %other-pointer-subtype-p ((object widetags) (t (constant-arg cons)) * :important nil :node node)
  (ir1-transform-type-predicate object
                                (or (type-from-widetags (lvar-value widetags))
                                    (give-up-ir1-transform))
                                node))

(deftransform array-header-p ((object) (t) * :important nil :node node)
  (ir1-transform-type-predicate object
                                (specifier-type '(and array (not (simple-array * (*)))))
                                node))

(deftransform simple-array-header-p ((object) (t) * :important nil :node node)
  (ir1-transform-type-predicate object
                                (specifier-type '(and simple-array (not vector)))
                                node))
