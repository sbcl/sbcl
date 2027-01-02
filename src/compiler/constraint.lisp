;;;; This file implements the constraint propagation phase of the
;;;; compiler, which uses global flow analysis to obtain dynamic type
;;;; information.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

;;; TODO:
;;;
;;; -- documentation
;;;
;;; -- MV-BIND
;;;
;;; Note: The functions in this file that accept constraint sets are
;;; actually receiving the constraint sets associated with nodes,
;;; blocks, and lambda-vars.  It might be make CP easier to understand
;;; and work on if these functions traded in nodes, blocks, and
;;; lambda-vars directly.

(in-package "SB-C")

;;; *CONSTRAINT-UNIVERSE* gets bound in IR1-PHASES to a fresh,
;;; zero-length, non-zero-total-size vector-with-fill-pointer.
(declaim (type (and (vector t) (not simple-array)) *constraint-universe*))
(defvar *constraint-universe*)
(defvar *blocks-to-terminate*)
(defvar *sets-to-delete*)
(defvar *constraint-blocks-pending*)

(defstruct (vector-length-constraint
            (:constructor %make-vector-length-constraint (var))
            (:copier nil))
  (var nil :type lambda-var :read-only t))

#+sb-devel
(defprinter (vector-length-constraint)
            (var :prin1 (lambda-var-%source-name var)))

(deftype constraint-y () '(or ctype lvar lambda-var constant
                           vector-length-constraint cset))

(defstruct (constraint
            (:include sset-element)
            (:constructor make-constraint (number kind x y not-p))
            (:copier nil))
  ;; the kind of constraint we have:
  ;;
  ;; TYPEP
  ;;     X is a LAMBDA-VAR and Y is a CTYPE. The value of X is
  ;;     constrained to be of type Y.
  ;;
  ;; >, <, >=, <=, or =
  ;;     X is a lambda-var and Y is a CTYPE. The relation holds
  ;;     between X and some object of type Y.
  ;;
  ;; EQL
  ;;     X is a LAMBDA-VAR and Y is a LVAR, a LAMBDA-VAR or a CONSTANT.
  ;;     The relation is asserted to hold.
  ;;
  ;; EQUALITY
  ;;     Relations between two variables.
  ;;
  ;; SET
  ;;    A set indicating that the initial binding is not in effect.
  (kind nil :type (member typep < > = >= <= eql equality set))
  ;; The operands to the relation.
  (x nil :type (or lambda-var vector-length-constraint))
  (y nil :type constraint-y)
  ;; If true, negates the sense of the constraint, so the relation
  ;; does *not* hold.
  (not-p nil :type boolean))

(defstruct (equality-constraint
            (:include constraint)
            (:constructor make-equality-constraint
                (number operator x y not-p &optional (amount 0)
                 &aux (kind 'equality))))
  (operator nil :type symbol)
  (amount 0 :type integer))

;;; The basic interval type. It can handle open and closed intervals.
;;; A bound is open if it is a list containing a number, just like
;;; Lisp says. NIL means unbounded.
(defstruct (interval (:constructor %make-interval (low high))
                     #+sb-devel
                     (:constructor default-make-interval)
                     (:copier nil))
  low high)
(declaim (freeze-type interval))


;;; Historically, CMUCL and SBCL have used a sparse set implementation
;;; for which most operations are O(n) (see sset.lisp), but at the
;;; cost of at least a full word of pointer for each constraint set
;;; element.  Using bit-vectors instead of pointer structures saves a
;;; lot of space and thus GC time (particularly on 64-bit machines),
;;; and saves time on copy, union, intersection, and difference
;;; operations; but makes iteration slower.  Circa September 2008,
;;; switching to bit-vectors gave a modest (5-10%) improvement in real
;;; compile time for most Lisp systems, and as much as 20-30% for some
;;; particularly CP-dependent systems.

;;; It's bad to leave commented code in files, but if some clever
;;; person comes along and makes SSETs better than bit-vectors as sets
;;; for constraint propagation, or if bit-vectors on some XC host
;;; really lose compared to SSETs, here's the conset API as a wrapper
;;; around SSETs:
#-bitmapped-conset
(progn
  (deftype conset () 'sset)
  (declaim (ftype (sfunction (conset) boolean) conset-empty))
  (declaim (ftype (sfunction (conset) conset) copy-conset))
  (declaim (ftype (sfunction (constraint conset) boolean) conset-member))
  (declaim (ftype (sfunction (constraint conset) boolean) conset-adjoin))
  (declaim (ftype (sfunction (conset conset) boolean) conset=))
  (declaim (ftype (sfunction (conset conset) (values)) conset-union))
  (declaim (ftype (sfunction (conset conset) (values)) conset-intersection))
  (declaim (ftype (sfunction (conset conset) (values)) conset-difference))
  (defun make-conset () (make-sset))
  (defmacro do-conset-elements ((constraint conset &optional result) &body body)
    `(do-sset-elements (,constraint ,conset ,result) ,@body))
  (defun conset-empty (conset) (sset-empty conset))
  (defun copy-conset (conset) (copy-sset conset))
  (defun conset-member (constraint conset) (sset-member constraint conset))
  (defun conset-adjoin (constraint conset) (sset-adjoin constraint conset))
  (defun conset-delete (constraint conset) (sset-delete constraint conset))
  (defun conset= (conset1 conset2) (sset= conset1 conset2))
  ;; Note: CP doesn't need the boolean result from {union, intersection, difference}
  ;; indicating whether CONSET1 actually changed due to the operation.
  ;; Hence we return 0 values to explicitly discard the result of the SSET call.
  ;; The #+bitmapped-conset approach doesn't even try to compute a similar result.
  ;; (This is an important degree of freedom, since some ways of implementing sets
  ;; suffer in performance when algebraic operations are required to compute
  ;; a truth value based on whether the operation had an effect.)
  (defun conset-union (conset1 conset2)
    (sset-union conset1 conset2) (values))
  (defun conset-intersection (conset1 conset2)
    (sset-intersection conset1 conset2) (values))
  (defun conset-difference (conset1 conset2)
    (sset-difference conset1 conset2) (values)))

#+bitmapped-conset
(locally
    ;; This is performance critical for the compiler, and benefits
    ;; from the following declarations.  Probably you'll want to
    ;; disable these declarations when debugging consets.
    (declare #-sb-xc-host (optimize (speed 3) (safety 0) (space 0)))
  (declaim (inline %constraint-number))
  (defun %constraint-number (constraint)
    (sset-element-number constraint))
  (defstruct (conset
              (:constructor make-conset ())
              (:copier %copy-conset))
    (vector #* :type simple-bit-vector)
    ;; Bit-vectors win over lightweight hashes for copy, union,
    ;; intersection, difference, but lose for iteration if you iterate
    ;; over the whole vector.  Tracking extrema helps a bit.
    (min 0 :type fixnum)
    (max 0 :type fixnum))

  #+sb-devel
  (defprinter (conset)
    vector)

  (defun conset-empty (conset)
    (or (= (conset-min conset) (conset-max conset))
        (not (find 1 (conset-vector conset)
                   :start (conset-min conset)
                   :end (conset-max conset)))))

  (defun copy-conset (conset)
    (let* ((ret (%copy-conset conset))
           (vector (conset-vector conset))
           (size (align-up (conset-max conset)
                           (* 2 sb-vm:n-word-bits))))
      (setf (conset-vector ret)
            (if (< size (length vector))
                (subseq vector 0 size)
                (copy-seq vector)))
      ret))

  (defun %conset-grow (conset new-size)
    (declare (type index new-size))
    (setf (conset-vector conset)
          (replace (the simple-bit-vector
                      (make-array (align-up new-size (* 2 sb-vm:n-word-bits))
                                  :element-type 'bit :initial-element 0))
                   (conset-vector conset))))

  (declaim (inline conset-grow))
  (defun conset-grow (conset new-size)
    (declare (type index new-size))
    (when (< (length (conset-vector conset)) new-size)
      (%conset-grow conset new-size))
    (values))

  (declaim (inline conset-member))
  (defun conset-member (constraint conset)
    (let ((number (%constraint-number constraint))
          (vector (conset-vector conset)))
      (when (< number (length vector))
        (plusp (sbit vector number)))))

  (defun conset-adjoin (constraint conset)
    (let ((number (%constraint-number constraint)))
      (conset-grow conset (1+ number))
      (setf (sbit (conset-vector conset) number) 1)
      (cond
        ((eql (conset-min conset) (conset-max conset)) ; it must be empty if so
         (setf (conset-min conset) number
               (conset-max conset) (1+ number)))
        (t
         (setf (conset-min conset) (min number (conset-min conset)))
         (when (>= number (conset-max conset))
           (setf (conset-max conset) (1+ number))))))
    conset)

  (defun conset-delete (constraint conset)
    (setf (sbit (conset-vector conset) (%constraint-number constraint)) 0)
    conset)

  (defun conset= (conset1 conset2)
    (let* ((vector1 (conset-vector conset1))
           (vector2 (conset-vector conset2))
           (length1 (length vector1))
           (length2 (length vector2)))
      (if (= length1 length2)
          ;; When the lengths are the same, we can rely on EQUAL being
          ;; nicely optimized on bit-vectors.
          (equal vector1 vector2)
          (multiple-value-bind (shorter longer)
              (if (< length1 length2)
                  (values vector1 vector2)
                  (values vector2 vector1))
            ;; FIXME: make MISMATCH fast on bit-vectors.
            (dotimes (index (length shorter))
              (when (/= (sbit vector1 index) (sbit vector2 index))
                (return-from conset= nil)))
            (if (find 1 longer :start (length shorter))
                nil
                t)))))

  (macrolet
      ((defconsetop (name bit-op)
           `(defun ,name (conset-1 conset-2)
              (declare (optimize (speed 3) (safety 0)))
              (let* ((size-1 (length (conset-vector conset-1)))
                     (size-2 (length (conset-vector conset-2)))
                     (new-size (max size-1 size-2)))
                (conset-grow conset-1 new-size)
                (conset-grow conset-2 new-size))
              (let ((vector1 (conset-vector conset-1))
                    (vector2 (conset-vector conset-2)))
                (declare (simple-bit-vector vector1 vector2))
                (setf (conset-vector conset-1) (,bit-op vector1 vector2 t))
                ;; Update the extrema.
                ,(ecase name
                   ((conset-union)
                    `(let ((empty1 (= (conset-min conset-1) (conset-max conset-1)))
                           (empty2 (= (conset-min conset-2) (conset-max conset-2))))
                       (cond (empty2) ; conset-2 is empty. Leave conset-1 bounds unchanged
                             (empty1  ; conset-1 is empty, inherit conset-2 bounds
                              (setf (conset-min conset-1) (conset-min conset-2)
                                    (conset-max conset-1) (conset-max conset-2)))
                             (t ; Both nonempty
                              (setf (conset-min conset-1)
                                    (min (conset-min conset-1) (conset-min conset-2))
                                    (conset-max conset-1)
                                    (max (conset-max conset-1) (conset-max conset-2)))))))
                   ((conset-intersection)
                    `(let ((start (max (conset-min conset-1)
                                       (conset-min conset-2)))
                           (end (min (conset-max conset-1)
                                     (conset-max conset-2))))
                       (setf (conset-min conset-1)
                             (if (> start end)
                                 0
                                 (or (position 1 (conset-vector conset-1)
                                               :start start :end end)
                                     0))
                             (conset-max conset-1)
                             (if (> start end)
                                 0
                                 (let ((position
                                        (position
                                         1 (conset-vector conset-1)
                                         :start start :end end :from-end t)))
                                   (if position
                                       (1+ position)
                                       0))))))
                   ((conset-difference)
                    `(setf (conset-min conset-1)
                           (or (position 1 (conset-vector conset-1)
                                         :start (conset-min conset-1)
                                         :end (conset-max conset-1))
                               0)
                           (conset-max conset-1)
                           (let ((position
                                  (position
                                   1 (conset-vector conset-1)
                                   :start (conset-min conset-1)
                                   :end (conset-max conset-1)
                                   :from-end t)))
                             (if position
                                 (1+ position)
                                 0))))))
              conset-1)))
    (defconsetop conset-union bit-ior)
    (defconsetop conset-intersection bit-and)
    (defconsetop conset-difference bit-andc2)))

;;; [the remark about types not being hash-consed is actually obsolete]
;;; Constraints are hash-consed. Unfortunately, types aren't, so we have
;;; to over-approximate and then linear search through the potential hits.
;;; LVARs can only be found in EQL (not-p = NIL) constraints, while constant
;;; and lambda-vars can only be found in EQL constraints.
;;;
;;; *Not* checking the type of Y on entry to FIND-CONSTRAINT is a performance improvement.
;;; On one hand, this is no different from EXPLICIT-CHECK in a defknown of a function that
;;; dispatches internally, but on the other it would be nicer if the compiler could figure
;;; out that it's doing a ton of duplicated work in first asserting Y's type and then doing
;;; an ETYPECASE on it which covers everything (and omits VECTOR-LENGTH-CONSTRAINT).
;;; So it will correctly fail on bad inputs. But also, the asm code for the check for the
;;; type CONSTRAINT-Y is particularly lousy for some reason, namely:
;;;   (disassemble '(lambda (y) (the constraint-y y))) => about 25 instructions (100 bytes)
;;; versus the types individually:
;;;   (disassemble '(lambda (y) (the ctype y))) => hierarchical test, about 5 instructions
;;;   (disassemble '(lambda (y) (the lvar y))) => layout EQ test, about 5 instructions
;;;   (disassemble '(lambda (y) (the (or constant lambda-var) y))) => similarly quick
;;;
;;; Unfortunately, given the complete set of types to check for CONSTRAINT-Y, the compiler
;;; chooses to use an MPH-based lookup which only makes sense in theory - in practice it's
;;; both redundant and worse. This function's asm code got 15% smaller by omitting the decl.
(defun find-constraint (kind x y not-p)
  (declare (type lambda-var x) #|(type constraint-y y)|# (type boolean not-p))
  (etypecase y
    (ctype
       (awhen (lambda-var-ctype-constraints x)
         (dolist (con (gethash y it) nil)
           (when (and (eq (constraint-kind con) kind)
                      (eq (constraint-not-p con) not-p))
             (return-from find-constraint con)))
         nil))
    ((or lvar cset)
       (awhen (lambda-var-eq-constraints x)
         (gethash y it)))
    ((or constant lambda-var)
       (awhen (lambda-var-eq-constraints x)
         (let ((cache (gethash y it)))
           (declare (type list cache))
           (if not-p (cdr cache) (car cache)))))))

;;; The most common operations on consets are iterating through the constraints
;;; that are related to a certain variable in a given conset.  Storing the
;;; constraints related to each variable in vectors allows us to easily iterate
;;; through the intersection of such constraints and the constraints in a conset.
;;;
;;; EQL-var constraints assert that two lambda-vars are EQL.
;;; Inheritable constraints are constraints that may be propagated to EQL
;;; lambda-vars (along with EQL-var constraints).
;;;
;;; Lambda-var -- lvar EQL constraints only serve one purpose: remember whether
;;; an lvar is (only) written to by a ref to that lambda-var, and aren't ever
;;; propagated.
;;;
;;; Finally, the lambda-var conset is only used to track the whole set of
;;; constraints associated with a given lambda-var, and thus easily delete
;;; such constraints from a conset.
(defun register-constraint (x con y)
  (declare (type lambda-var x) (type constraint con) (type constraint-y y))
  (conset-adjoin con (lambda-var-constraints x))
  (macrolet ((ensuref (place default)
               `(or ,place (setf ,place ,default)))
             (ensure-hash (place)
               `(ensuref ,place (make-hash-table :test #'eq)))
             (ensure-vec (place)
               `(ensuref ,place (make-array 8 :adjustable t :fill-pointer 0))))
    (etypecase y
      (ctype
       (let ((index (ensure-hash (lambda-var-ctype-constraints x)))
             (vec   (ensure-vec  (lambda-var-inheritable-constraints x))))
         (push con (gethash y index))
         (vector-push-extend con vec)))
      ((or lvar cset)
       (let ((index (ensure-hash (lambda-var-eq-constraints x))))
         (setf (gethash y index) con)))
      ((or constant lambda-var)
       (let* ((index (ensure-hash (lambda-var-eq-constraints x)))
              (cons  (ensuref (gethash y index) (list nil))))
         (if (constraint-not-p con)
             (setf (cdr cons) con)
             (setf (car cons) con)))
       (typecase y
         (constant
          (let ((vec (ensure-vec (lambda-var-inheritable-constraints x))))
            (vector-push-extend con vec)))
         (lambda-var
          (let ((vec (if (constraint-not-p con)
                         (ensure-vec (lambda-var-inheritable-constraints x))
                         (ensure-vec (lambda-var-eql-var-constraints x)))))
            (vector-push-extend con vec)))))))
  nil)

;;; Return a constraint for the specified arguments. We only create a
;;; new constraint if there isn't already an equivalent old one,
;;; guaranteeing that all equivalent constraints are EQ. This
;;; shouldn't be called on LAMBDA-VARs with no CONSTRAINTS set.
(defun find-or-create-constraint (kind x y not-p)
  ;; See FIND-CONSTRAINT about why it's best not to assert the type of Y here
  (declare (type lambda-var x) #|(type constraint-y y)|# (type boolean not-p))
  (or (find-constraint kind x y not-p)
      (let ((new (make-constraint (length *constraint-universe*)
                                  ;; MAKE-CONSTRAINT will type-check Y
                                  kind x y not-p)))
        (vector-push-extend new *constraint-universe*
                            (1+ (length *constraint-universe*)))
        (register-constraint x new y)
        (when (lambda-var-p y)
          (register-constraint y new x))
        new)))

(defun type-for-constraints-p (type)
  (cond ((eq type *universal-type*)
         (values nil nil))
        ((opaque-type-p type)
         (cond ((intersection-type-p type)
                (if (find-if-not #'opaque-type-p (intersection-type-types type))
                    (let* (pruned-p
                           (pruned (remove-if (lambda (x)
                                                (and (opaque-type-p x)
                                                     (not (eq x (specifier-type '(satisfies keywordp))))
                                                     (setf pruned-p t)))
                                              (intersection-type-types type))))
                      (if pruned-p
                          (values (sb-kernel::%type-intersection pruned) nil)
                          (values type t)))
                    (values nil nil)))
               ((union-type-p type)
                (let ((exact-p t)
                      new)
                  (loop for part in (union-type-types type)
                        do (multiple-value-bind (part-type part-exact-p)
                               (type-for-constraints-p part)
                             (if part-type
                                 (push part-type new)
                                 (return-from type-for-constraints-p (values nil nil)))
                             (unless part-exact-p
                               (setf exact-p nil))))
                  (if exact-p
                      (values type t)
                      (let ((union (sb-kernel::%type-union new)))
                        (values (unless (eq union *universal-type*)
                                  union)
                                nil)))))
               (t
                (values nil nil))))
        (t
         (values type t))))

;;; Actual conset interface
;;;
;;; Constraint propagation needs to iterate over the set of lambda-vars known to
;;; be EQL to a given variable (including itself), via DO-EQL-VARS.
;;;
;;; It also has to iterate through constraints that are inherited by EQL variables
;;; (DO-INHERITABLE-CONSTRAINTS), and through constraints used by
;;; CONSTRAIN-REF-TYPE (to derive the type of a REF to a lambda-var).
;;;
;;; Consets must keep track of which lvars are EQL to a given lambda-var (result
;;; from a REF to the lambda-var): CONSET-LVAR-LAMBDA-VAR-EQL-P and
;;; CONSET-ADD-LVAR-LAMBDA-VAR-EQL.  This, as all other constraints, must of
;;; course be cleared when a lambda-var's constraints are dropped because of
;;; assignment.
;;;
;;; Consets must be able to add constraints to a given lambda-var
;;; (CONSET-ADD-CONSTRAINT), and to the set of variables EQL to a given
;;; lambda-var (CONSET-ADD-CONSTRAINT-TO-EQL).
;;;
;;; When a lambda-var is assigned to, all the constraints involving that variable
;;; must be dropped: constraint propagation is flow-sensitive, so the constraints
;;; relate to the variable at a given range of program point.  In such cases,
;;; constraint propagation calls CONSET-CLEAR-LAMBDA-VAR.
;;;
;;; Finally, one of the main strengths of constraint propagation in SBCL is the
;;; tracking of EQL variables to help constraint propagation.  When two variables
;;; are known to be EQL (e.g. after a branch), ADD-EQL-VAR-VAR-CONSTRAINT is
;;; called to add the EQL constraint, but also have each equality class inherit
;;; the other's (inheritable) constraints.
;;;
;;; On top of that, we have the usual bulk set operations: intersection, copy,
;;; equality or emptiness testing.  There's also union, but that's only an
;;; optimisation to avoid useless copies in ADD-TEST-CONSTRAINTS and
;;; FIND-BLOCK-TYPE-CONSTRAINTS.
#+bitmapped-conset
(defmacro do-conset-elements ((constraint conset &optional result) &body body)
  (let ((index '#:index) ; gensym considered harmful
        (conset-vector '#:conset-vector)
        (universe '#:universe)
        (word '#:word)
        (minword '#:min)
        (maxword '#:max))
    (declare (ignorable word minword maxword))
    `(let ((,conset-vector (conset-vector ,conset))
           (,universe
             #-sb-xc-host (the simple-vector (sb-kernel:%array-data *constraint-universe*))
             #+sb-xc-host *constraint-universe*))
       (declare (optimize speed))
       ;; Some backends do not implement either count-leading-zeros or count-trailing-zeros
       ;; efficiently. For those, iterating over all bits of a simple-bit-vector
       ;; uses potentially fewer cycles than scanning for just the 1 bits.
       ;; - Sparc added LZCNT no earlier than V9, but not on all V9 implementations
       ;; - Risc-v only implements something if the Zbb extension is supported
       #+(and (not sb-xc-host) (not (or sparc riscv)))
       ;; Aligning to word boundaries is valid because MIN and MAX are merely hints about where
       ;; nonzero bits exist.
       (let ((,minword (floor (conset-min ,conset) sb-vm:n-word-bits))
             (,maxword (floor (1- (conset-max ,conset)) sb-vm:n-word-bits)))
         (aver (< (1- (conset-max ,conset)) (length ,universe)))
         (loop for ,index of-type index-or-minus-1 from ,minword to ,maxword
             do (let ((,word (%vector-raw-bits ,conset-vector ,index)))
                  (declare (sb-vm:word ,word))
                  (do-anonymous () ((= ,word 0)) ; no NIL block, so RETURN in body gets totally out
                    (let ((,constraint
                           (locally (declare (optimize (insert-array-bounds-checks 0)))
                             (aref ,universe
                                   ;; COUNT-TRAILING-ZEROS produces slightly better code than
                                   ;; INTEGER-LENGTH.  Either iteration direction is ok.
                                   (logior (let ((bit
                                                   (sb-c::if-vop-existsp (:translate count-trailing-zeros)
                                                     (prog1 (count-trailing-zeros ,word)
                                                       ;; Clear the lowest 1 bit via the Brian Kernighan
                                                       ;; technique (allegedly)
                                                       (setq ,word (logand ,word (sb-vm::+-mod64 ,word -1))))
                                                     (let ((bit (1- (integer-length ,word))))
                                                       (setq ,word (logxor ,word (ash 1 bit)))
                                                       bit))))
                                             #+little-endian bit
                                             #+big-endian (- sb-vm:n-word-bits 1 bit))
                                           (* ,index sb-vm:n-word-bits))))))
                      ,@body)))
             finally (return ,result)))
       #-(and (not sb-xc-host) (not (or sparc riscv)))
       (loop for ,index from (conset-min ,conset) below (conset-max ,conset)
             do (when (plusp (sbit ,conset-vector ,index))
                  (let ((,constraint (aref ,universe ,index)))
                    ,@body))
             finally (return ,result)))))

(defmacro do-conset-constraints-intersection ((symbol (conset constraints) &optional result)
                                              &body body)
  (let ((min (gensym "MIN"))
        (max (gensym "MAX"))
        (vect '#:v)
        (i '#:i))
    (declare (ignorable min max))
    (once-only ((conset conset)
                (constraints constraints))
      `(progn
         (when ,constraints
           (let (#+bitmapped-conset (,min (conset-min ,conset))
                 #+bitmapped-conset (,max (conset-max ,conset))
                 (,vect  #-sb-xc-host (truly-the simple-vector (%array-data ,constraints))
                         #+sb-xc-host ,constraints))
             #-sb-xc-host (declare (optimize (insert-array-bounds-checks 0)))
             ;; CONSTRAINTS has a fill-pointer. DOVECTOR would wrongly visit the
             ;; entirety of the underlying simple-vector.
             (loop for ,i below (length ,constraints)
                   for ,symbol = (truly-the constraint (aref ,vect ,i))
                   when #+bitmapped-conset
                        (let ((n (truly-the index (constraint-number ,symbol))))
                          (and (<= ,min n) (< n ,max) (conset-member ,symbol ,conset)))
                        #-bitmapped-conset (conset-member ,symbol ,conset)
                   do (progn ,@body))))
         ,result))))

(defmacro do-eql-vars ((symbol (var constraints) &optional result) &body body)
  (once-only ((var         var)
              (constraints constraints))
    `(flet ((body-fun (,symbol)
              ,@body))
       (body-fun ,var)
       (do-conset-constraints-intersection
           (con (,constraints (lambda-var-eql-var-constraints ,var)) ,result)
         (let ((x (constraint-x con))
               (y (constraint-y con)))
           (body-fun (if (eq ,var x) y x)))))))

(defmacro do-inheritable-constraints ((symbol (conset variable) &optional result)
                                      &body body)
  (once-only ((conset   conset)
              (variable variable))
    `(block nil
       (flet ((body-fun (,symbol)
                ,@body))
         (do-conset-constraints-intersection
             (con (,conset (lambda-var-inheritable-constraints ,variable)))
           (body-fun con))
         (do-conset-constraints-intersection
             (con (,conset (lambda-var-eql-var-constraints ,variable)) ,result)
           (body-fun con))))))

(defmacro do-propagatable-constraints ((symbol (conset variable) &optional result)
                                       &body body)
  (once-only ((conset conset)
              (variable variable))
    `(block nil
       (flet ((body-fun (,symbol)
                ,@body))
         (do-conset-constraints-intersection
             (con (,conset (lambda-var-eql-var-constraints ,variable)))
           (body-fun con))
         (do-conset-constraints-intersection
             (con (,conset (lambda-var-inheritable-constraints ,variable)) ,result)
           (body-fun con))))))

(declaim (inline conset-lvar-lambda-var-eql-p conset-add-lvar-lambda-var-eql))
(defun conset-lvar-lambda-var-eql-p (conset lvar lambda-var)
  (let ((constraint (find-constraint 'eql lambda-var lvar nil)))
    (and constraint
         (conset-member constraint conset))))

(defun conset-add-lvar-lambda-var-eql (conset lvar lambda-var)
  (let ((constraint (find-or-create-constraint 'eql lambda-var lvar nil)))
    (conset-adjoin constraint conset)))

(declaim (inline conset-add-constraint conset-add-constraint-to-eql))
(defun conset-add-constraint (conset kind x y not-p)
  (declare (type conset conset)
           (type lambda-var x))
  (conset-adjoin (find-or-create-constraint kind x y not-p)
                 conset))

(defun conset-add-constraint-to-eql (conset kind x y not-p &optional (target conset))
  (declare (type conset target conset)
           (type lambda-var x))
  (do-eql-vars (x (x conset))
    (conset-add-constraint target kind x y not-p)))

(declaim (inline conset-clear-lambda-var))
(defun conset-clear-lambda-var (conset var)
  (conset-difference conset (lambda-var-constraints var)))

;;; Copy all CONSTRAINTS involving FROM-VAR - except the (EQL VAR
;;; LVAR) ones - to all of the variables in the VARS list.
(defun inherit-constraints (vars from-var constraints target)
  (do-inheritable-constraints (con (constraints from-var))
    (let ((eq-x (eq from-var (constraint-x con)))
          (eq-y (eq from-var (constraint-y con))))
      (dolist (var vars)
        (let ((x (if eq-x var (constraint-x con)))
              (y (if eq-y var (constraint-y con))))
          (unless (eq x y)
            (conset-add-constraint target
                                   (constraint-kind con)
                                   x
                                   y
                                   (constraint-not-p con)))))))
  (inherit-equality-constraints vars from-var constraints target))

(defun inherit-constraints-excluding (vars from-var exclude constraints target)
  (do-inheritable-constraints (con (constraints from-var))
    (let ((eq-x (eq from-var (constraint-x con)))
          (eq-y (eq from-var (constraint-y con))))
      (dolist (var vars)
        (let ((x (if eq-x var (constraint-x con)))
              (y (if eq-y var (constraint-y con))))
          (unless (or (eq x y)
                      (member-if (lambda (c)
                                   (and (not (eq c var))
                                        (or (eq c x)
                                            (eq c y))))
                                 exclude))
            (conset-add-constraint target
                                   (constraint-kind con)
                                   x
                                   y
                                   (constraint-not-p con)))))))
  (inherit-equality-constraints-excluding vars from-var exclude constraints target))

;; Add an (EQL LAMBDA-VAR LAMBDA-VAR) constraint on VAR1 and VAR2 and
;; inherit each other's constraints.
(defun add-eql-var-var-constraint (var1 var2 constraints
                                   &optional (target constraints))
  (let ((constraint (find-or-create-constraint 'eql var1 var2 nil)))
    (unless (conset-member constraint target)
      (conset-adjoin constraint target)
      (collect ((eql1) (eql2))
        (do-eql-vars (var1 (var1 constraints))
          (eql1 var1))
        (do-eql-vars (var2 (var2 constraints))
          (eql2 var2))
        (inherit-constraints (eql1) var2 constraints target)
        (inherit-constraints (eql2) var1 constraints target))
      t)))

(declaim (inline ok-lambda-var))
(defun ok-lambda-var (lambda-var)
  (when (and (lambda-var-p lambda-var)
             (lambda-var-constraints lambda-var))
    lambda-var))

;;; If REF is to a LAMBDA-VAR with CONSTRAINTs (i.e. we can do flow
;;; analysis on it), then return the LAMBDA-VAR, otherwise NIL.
(declaim (inline ok-ref-lambda-var))
(defun ok-ref-lambda-var (ref)
  (declare (type ref ref))
  (ok-lambda-var (ref-leaf ref)))

;;; See if LVAR's single USE is a REF to a LAMBDA-VAR and they are EQL
;;; according to CONSTRAINTS. Return LAMBDA-VAR if so.
(defun ok-lvar-lambda-var (lvar constraints)
  (declare (type lvar lvar))
  (let ((use (lvar-uses lvar)))
    (cond ((ref-p use)
           (let ((lambda-var (ok-ref-lambda-var use)))
             (and lambda-var
                  (conset-lvar-lambda-var-eql-p constraints lvar lambda-var)
                  lambda-var)))
          ((cast-p use)
           (ok-lvar-lambda-var (cast-value use) constraints))
          ((set-p use)
           (let ((leaf (set-var use)))
             (when (and (lambda-var-p leaf)
                        (lambda-var-constraints leaf))
               (and leaf
                    (conset-lvar-lambda-var-eql-p constraints lvar leaf)
                    leaf)))))))
;;;; Searching constraints

;;; Add the indicated test constraint to TARGET.
(declaim (inline precise-add-test-constraint))
(defun precise-add-test-constraint (fun x y not-p constraints target)
  (if (and (eq 'eql fun) (lambda-var-p y) (not not-p))
      (add-eql-var-var-constraint x y constraints target)
      (conset-add-constraint-to-eql constraints fun x y not-p target))
  (values))

(defun add-test-constraint (quick-p fun x y not-p constraints target)
  (cond (quick-p
         (conset-add-constraint target fun x y not-p))
        (t
         (precise-add-test-constraint fun x y not-p constraints target))))
;;; Add complementary constraints to the consequent and alternative
;;; blocks of IF. We do nothing if X is NIL.
(declaim (inline quick-add-complement-constraints))
(defun precise-add-complement-constraints (fun x y not-p constraints
                                           consequent-constraints
                                           alternative-constraints)
  (when x
    (precise-add-test-constraint fun x y not-p constraints
                                consequent-constraints)
    (precise-add-test-constraint fun x y (not not-p) constraints
                                 alternative-constraints))
  (values))

(defun quick-add-complement-constraints (fun x y not-p
                                         consequent-constraints
                                         alternative-constraints)
  (when x
    (conset-add-constraint consequent-constraints fun x y not-p)
    (conset-add-constraint alternative-constraints fun x y (not not-p)))
  (values))

(defun add-complement-constraints (quick-p fun x y not-p constraints
                                   consequent-constraints
                                   alternative-constraints)
  (if quick-p
      (quick-add-complement-constraints fun x y not-p
                                        consequent-constraints
                                        alternative-constraints)
      (precise-add-complement-constraints fun x y not-p constraints
                                          consequent-constraints
                                          alternative-constraints)))

(defun add-combination-test-constraints (use constraints
                                         consequent-constraints
                                         alternative-constraints
                                         quick-p &optional (nth-value 0))
  (flet ((add (fun lvar y &optional no-complement)
           (let ((x (ok-lvar-lambda-var lvar constraints)))
             (if no-complement
                 (when x
                   (add-test-constraint quick-p
                                        fun x y nil
                                        constraints
                                        consequent-constraints))
                 (add-complement-constraints quick-p
                                             fun x y nil
                                             constraints
                                             consequent-constraints
                                             alternative-constraints)))
           (constraint-propagate-back lvar fun y constraints consequent-constraints
                                      (and (not no-complement)
                                           alternative-constraints)))
         (prop (triples target)
           (map nil (lambda (constraint)
                      (cond ((not constraint))
                            ((eq (car constraint) 'equality)
                             (destructuring-bind (op x y) (cdr constraint)
                               (add-equality-constraint op x y constraints target nil)))
                            (t
                             (destructuring-bind (kind x y &optional not-p)
                                 constraint
                               (when (and kind x y)
                                 (let ((x (if (lvar-p x)
                                              (ok-lvar-lambda-var x constraints)
                                              x)))
                                   (when x
                                     (add-test-constraint quick-p
                                                          kind x y
                                                          not-p constraints
                                                          target))))))))
                triples)))
    (when (eq (combination-kind use) :known)
      (binding* ((info (combination-fun-info use) :exit-if-null)
                 (propagate (fun-info-constraint-propagate-if info) :exit-if-null))
        (multiple-value-bind (lvar type if else no-complement)
            (funcall propagate use constraints nth-value)
          (prop if consequent-constraints)
          (prop else alternative-constraints)
          (when (and lvar type)
            (add 'typep lvar type no-complement)
            (return-from add-combination-test-constraints)))))
    (let* ((name (lvar-fun-name
                  (basic-combination-fun use)))
           (args (basic-combination-args use))
           (ptype (gethash name *backend-predicate-types*)))
      (when (and ptype
                 (or (not (opaque-type-p ptype))
                     (eq ptype (specifier-type 'keyword))))
        (add 'typep (first args) ptype)))))

;;; Add test constraints to the consequent and alternative blocks of
;;; the test represented by USE.
(defun add-test-constraints (use if constraints)
  (declare (type node use) (type cif if))
  ;; Note: Even if we do (IF test exp exp) => (PROGN test exp)
  ;; optimization, the *MAX-OPTIMIZE-ITERATIONS* cutoff means that we
  ;; can't guarantee that the optimization will be done, so we still
  ;; need to avoid barfing on this case.
  (unless (eq (if-consequent if) (if-alternative if))
    (let ((consequent-constraints (make-conset))
          (alternative-constraints (make-conset))
          (quick-p (policy if (> compilation-speed speed))))
      (labels ((add (fun x y not-p &optional lvar)
                 (add-complement-constraints quick-p
                                             fun x y not-p
                                             constraints
                                             consequent-constraints
                                             alternative-constraints)
                 (when lvar
                   (constraint-propagate-back lvar fun y constraints consequent-constraints alternative-constraints)))
               (add-no-complement (fun x y not-p &optional lvar)
                 (when (and x y)
                   (add-test-constraint quick-p
                                        fun x y not-p
                                        constraints
                                        consequent-constraints))
                 (when lvar
                   (constraint-propagate-back lvar fun y constraints consequent-constraints nil)))
               (process-node (node)
                 (typecase node
                   (ref
                    (add 'typep (ok-lvar-lambda-var (ref-lvar node) constraints)
                         (specifier-type 'null) t)
                    (let ((use (principal-lvar-ref-use (ref-lvar use))))
                      (if use
                          (unless (ref-p use)
                            (process-node use))
                          (multiple-value-bind (node nth-value) (mv-principal-lvar-ref-use (ref-lvar node))
                            (when (combination-p node)
                              (add-combination-test-constraints node constraints
                                                                consequent-constraints
                                                                alternative-constraints
                                                                quick-p
                                                                nth-value))))))
                   (combination
                    (unless (eq (combination-kind node) :error)
                      (let ((name (uncross
                                   (lvar-fun-name
                                    (basic-combination-fun node))))
                            (args (basic-combination-args node)))
                        (add-equality-constraints name args
                                                  constraints consequent-constraints alternative-constraints)
                        (case name
                          ((typep %typep %instance-typep)
                           (let ((type (second args)))
                             (when (constant-lvar-p type)
                               (let* ((val (lvar-value type))
                                      (ctype (if (ctype-p val)
                                                 val
                                                 (block nil
                                                   (handler-bind ((parse-unknown-type
                                                                    (lambda (c) c (return))))
                                                     (careful-specifier-type val))))))
                                 (when ctype
                                   (multiple-value-bind (ctype complement) (type-for-constraints-p ctype)
                                     (when ctype
                                       (let ((var (ok-lvar-lambda-var (first args) constraints)))
                                         (if complement
                                             (add 'typep var ctype nil (first args))
                                             (add-no-complement 'typep var ctype nil (first args)))))))))))
                          ((eq eql)
                           (let* ((arg1 (first args))
                                  (var1 (ok-lvar-lambda-var arg1 constraints))
                                  (arg2 (second args))
                                  (var2 (ok-lvar-lambda-var arg2 constraints)))
                             ;; The code below assumes that the constant is the
                             ;; second argument in case of variable to constant
                             ;; comparison which is sometimes true (see source
                             ;; transformations for EQ, EQL and CHAR=). Fixing
                             ;; that would result in more constant substitutions
                             ;; which is not a universally good thing, thus the
                             ;; unnatural asymmetry of the tests.
                             (cond ((not var1)
                                    (when var2
                                      (add-no-complement 'typep var2 (type-for-constraints-p (lvar-type arg1)) nil)))
                                   (var2
                                    (if (or (eq name 'eql)
                                            (eq-comparable-type-p (lvar-type arg2)))
                                        (add 'eql var1 var2 nil)
                                        (add-no-complement 'eql var1 var2 nil)))
                                   ((constant-lvar-p arg2)
                                    (multiple-value-bind (value constant) (lvar-value arg2)
                                      (if (or (eq name 'eql)
                                              (ctypep value (specifier-type 'eq-comparable-type)))
                                          (add 'eql var1 constant nil arg1)
                                          (add-no-complement 'eql var1 constant nil arg1))))
                                   (t
                                    (add-no-complement 'typep var1 (type-for-constraints-p (lvar-type arg2)) nil)))))
                          ((< >)
                           (when (= (length args) 2)
                             (let* ((arg1 (first args))
                                    (var1 (ok-lvar-lambda-var arg1 constraints))
                                    (arg2 (second args))
                                    (var2 (ok-lvar-lambda-var arg2 constraints)))
                               (when var1
                                 (add name var1 (lvar-type arg2) nil))
                               (when var2
                                 (add (if (eq name '<) '> '<) var2 (lvar-type arg1) nil)))))
                          ((<= >=)
                           (when (= (length args) 2)
                             (let* ((arg1 (first args))
                                    (var1 (ok-lvar-lambda-var arg1 constraints))
                                    (arg2 (second args))
                                    (var2 (ok-lvar-lambda-var arg2 constraints)))
                               (when var1
                                 (add name var1 (lvar-type arg2) nil))
                               (when var2
                                 (add (if (eq name '<=) '>= '<=) var2 (lvar-type arg1) nil)))))
                          (=
                           (when (= (length args) 2)
                             (let* ((arg1 (first args))
                                    (var1 (ok-lvar-lambda-var arg1 constraints))
                                    (arg2 (second args))
                                    (var2 (ok-lvar-lambda-var arg2 constraints)))
                               (when var1
                                 (add name var1 (lvar-type arg2) nil))
                               (when var2
                                 (add name var2 (lvar-type arg1) nil)))))
                          (t
                           (add-combination-test-constraints node constraints
                                                             consequent-constraints
                                                             alternative-constraints
                                                             quick-p)))))))))
        (process-node use))
      (values consequent-constraints alternative-constraints))))

;;; Like add-test-constraints but already has a name
(defun add-if-constraint (name x y gen consequent &optional alternative)
  (labels ((add (fun x y not-p &optional lvar)
             (cond (alternative
                    (add-complement-constraints nil
                                                fun x y not-p
                                                gen
                                                consequent
                                                alternative)
                    (when lvar
                      (constraint-propagate-back lvar fun y gen consequent alternative)))
                   (t
                    (add-no-complement fun x y not-p lvar))))
           (add-no-complement (fun x y not-p &optional lvar)
             (when x
               (add-test-constraint nil fun x y not-p gen consequent))
             (when lvar
               (constraint-propagate-back lvar fun y gen consequent nil))))
    (unless (eq name 'typep)
      (add-equality-constraint name x y gen consequent alternative))
    (case name
      (typep
       (multiple-value-bind (ctype complement) (type-for-constraints-p y)
         (when ctype
           (let ((var (ok-lvar-lambda-var x gen)))
             (if complement
                 (add 'typep var ctype nil x)
                 (add-no-complement 'typep var ctype nil x))))))
      ((eq eql)
       (let* ((var1 (ok-lvar-lambda-var x gen))
              (var2 (ok-lvar-lambda-var y gen)))
         (cond ((not var1)
                (when var2
                  (add-no-complement 'typep var2 (lvar-type x) nil)))
               (var2
                (if (or (eq name 'eql)
                        (eq-comparable-type-p (lvar-type y)))
                    (add 'eql var1 var2 nil)
                    (add-no-complement 'eql var1 var2 nil)))
               ((constant-lvar-p y)
                (multiple-value-bind (value constant) (lvar-value y)
                  (if (or (eq name 'eql)
                          (ctypep value (specifier-type 'eq-comparable-type)))
                      (add 'eql var1 constant nil x)
                      (add-no-complement 'eql var1 constant nil x))))
               (t
                (add-no-complement 'typep var1 (lvar-type y) nil)))))
      ((< >)
       (let ((var1 (ok-lvar-lambda-var x gen))
             (var2 (ok-lvar-lambda-var y gen)))
         (when var1
           (add name var1 (lvar-type y) nil))
         (when var2
           (add (if (eq name '<) '> '<) var2 (lvar-type x) nil))))
      ((<= >=)
       (let ((var1 (ok-lvar-lambda-var x gen))
              (var2 (ok-lvar-lambda-var y gen)))
         (when var1
           (add name var1 (lvar-type y) nil))
         (when var2
           (add (if (eq name '<=) '>= '<=) var2 (lvar-type x) nil))))
      (=
       (let ((var1 (ok-lvar-lambda-var x gen))
              (var2 (ok-lvar-lambda-var y gen)))
         (when var1
           (add name var1 (lvar-type y) nil))
         (when var2
           (add name var2 (lvar-type x) nil)))))))

;;;; Applying constraints

;;; Return true if X is an integer NUMERIC-TYPE.
(defun integer-type-p (x)
  (and (numeric-type-p x)
       (eq (numeric-type-class x) 'integer)
       (eq (numeric-type-complexp x) :real)))

(defun integer-union-type-p (x)
  (and (numeric-union-type-p x)
       (eq (numeric-type-class x) 'integer)
       (eq (numeric-type-complexp x) :real)))

(defun rational-type-p (x)
  (and (numeric-type-p x)
       (memq (numeric-type-class x) '(integer rational))
       (eq (numeric-type-complexp x) :real)))

(defun complex/rational-type-p (x)
  (and (numeric-type-p x)
       (memq (numeric-type-class x) '(integer rational))))

(defun float-type-p (x)
  (and (numeric-type-p x)
       (eq (numeric-type-class x) 'float)
       (eq (numeric-type-complexp x) :real)))

(defun ratio-type-p (x)
  (and (numeric-type-p x)
       (eq (numeric-type-class x) 'rational)
       (eq (numeric-type-complexp x) :real)
       (csubtypep x (specifier-type 'ratio))))

;;; Given that an inequality holds on values of type X and Y, return a
;;; new type for X. If GREATER is true, then X was greater than Y,
;;; otherwise less. If OR-EQUAL is true, then the inequality was
;;; inclusive, i.e. >=.
;;;
;;; If GREATER (or not), then we max (or min) in Y's lower (or upper)
;;; bound into X and return that result. If not OR-EQUAL, we can go
;;; one greater (less) than Y's bound.
(defun constrain-integer-type (x y greater or-equal)
  (declare (type numeric-type x y))
  (flet ((exclude (x)
           (cond ((not x) nil)
                 (or-equal x)
                 (greater (1+ x))
                 (t (1- x))))
         (bound (x)
           (if greater (numeric-type-low x) (numeric-type-high x))))
    (let* ((x-bound (bound x))
           (y-bound (exclude (bound y)))
           (new-bound (cond ((not x-bound) y-bound)
                            ((not y-bound) x-bound)
                            (greater (max x-bound y-bound))
                            (t (min x-bound y-bound)))))
      (if greater
          (modified-numeric-type x :low new-bound)
          (modified-numeric-type x :high new-bound)))))

;;; Exactly the same as CONSTRAIN-INTEGER-TYPE, but for float numbers.
;;;
;;; In contrast to the integer version, here the input types can have
;;; open bounds in addition to closed ones and we don't increment or
;;; decrement a bound to honor OR-EQUAL being NIL but put an open bound
;;; into the result instead, if appropriate.
(defun constrain-float-type (x y greater or-equal)
  (declare (type numeric-type x y))
  (aver (eql (numeric-type-class x) 'float))
  (aver (eql (numeric-type-class y) 'float))
  (labels ((exclude (x)
             (cond ((not x) nil)
                   ((sb-xc:= (type-bound-number x) 0)
                    (if (or (not or-equal) (consp x))
                        (list (float (if greater 0.0 -0.0)
                                     (type-bound-number x)))
                        (float (if greater -0.0 0.0) x)))
                   (or-equal x)
                   ((consp x) x)
                   (t (list x))))
           (bound (x)
             (if greater (numeric-type-low x) (numeric-type-high x)))
           (tighter-p (x ref)
             (cond ((null x) nil)
                   ((null ref) t)
                   ((sb-xc:= (type-bound-number x) (type-bound-number ref))
                    ;; X is tighter if X is an open bound and REF is not
                    (and (consp x) (not (consp ref))))
                   (greater
                    (sb-xc:< (type-bound-number ref) (type-bound-number x)))
                   (t
                    (sb-xc:> (type-bound-number ref) (type-bound-number x))))))
    (let* ((x-bound (bound x))
           (y-bound (exclude (bound y)))
           (format (numeric-type-format x))
           (new-bound (cond ((not x-bound)
                             (coerce-for-bound y-bound format))
                            ((not y-bound)
                             x-bound)
                            ((let ((y-bound (coerce-for-bound y-bound format)))
                               (and (tighter-p y-bound x-bound)
                                    y-bound)))
                            (t
                             x-bound))))
      (if greater
          (modified-numeric-type x :low new-bound :normalize-zeros nil)
          (modified-numeric-type x :high new-bound :normalize-zeros nil)))))

(defun constrain-real-to-integer (y greater or-equal)
  (declare (type numeric-type y))
  (flet ((exclude (x)
           (cond ((not x) nil)
                 (or-equal x)
                 (t (list x))))
         (bound (x)
           (if greater
               (numeric-type-low x)
               (numeric-type-high x))))
    (let ((bound (exclude (bound y))))
      (when bound
        (if greater
            (make-numeric-union-type :low bound)
            (make-numeric-union-type :high bound))))))

(defun constrain-real (y greater or-equal)
  (let ((int (type-approximate-interval y)))
    (when int
      (flet ((exclude (x)
               (cond ((not x) nil)
                     (or-equal x)
                     ((consp x) x)
                     (t (list x))))
             (bound (x)
               (if greater
                   (interval-low x)
                   (interval-high x))))
        (let ((bound (exclude (bound int))))
          (when bound
            (if greater
                (make-numeric-union-type :low bound)
                (make-numeric-union-type :high bound))))))))

;;; Compute the tightest type possible for a variable given a set of
;;; CONSTRAINTS.
(defun type-from-constraints (variable constraints initial-type &optional ref)
  ;; KLUDGE: The NOT-SET and NOT-FPZ here are so that we don't need to
  ;; cons up endless union types when propagating large number of EQL
  ;; constraints -- e.g. from large CASE forms -- instead we just
  ;; directly accumulate one XSET, and a set of fp zeroes, which we at
  ;; the end turn into a MEMBER-TYPE.
  ;;
  ;; Since massive symbol cases are an especially atrocious pattern
  ;; and the (NOT (MEMBER ...ton of symbols...)) will never turn into
  ;; a more useful type, don't propagate their negation except for NIL
  ;; unless SPEED > COMPILATION-SPEED.
  (let ((type        initial-type)
        (constrain-symbols
          (and ref
               (policy ref (or (> speed compilation-speed)
                               (> debug 1)))))
        (not-type    *empty-type*)
        (not-xset     nil)
        (not-numeric nil)
        not-characters
        set)
    (flet ((note-not (x)
             (when (or constrain-symbols (null x) (not (symbolp x)))
               (when (null not-xset)
                 (setf not-xset (alloc-xset)))
               (add-to-xset x not-xset)))
           (intersect-result (other-type)
             (setf type (type-intersection type other-type))))
      (declare (inline intersect-result))
      (do-propagatable-constraints (con (constraints variable))
        (let* ((kind (constraint-kind con))
               (x (constraint-x con))
               (y (constraint-y con))
               (not-p (constraint-not-p con))
               (other (if (eq x variable) y x)))
          (case kind
            (typep
             (cond ((not not-p)
                    (intersect-result other))
                   ((member-type-p other)
                    (mapc-member-type-members #'note-not other))
                   (t
                    (setq not-type (type-union not-type other)))))
            (eql
             (let ((other-type (type-for-constraints-p (leaf-type other))))
               (cond ((not other-type))
                     ((not not-p)
                      (when (and ref
                                 (constant-p other))
                        (change-ref-leaf ref other)
                        (when (eq (node-derived-type ref) *empty-type*)
                          (pushnew ref *blocks-to-terminate*))
                        (return-from type-from-constraints))
                      (intersect-result other-type))
                     ((constant-p other)
                      (cond ((member-type-p other-type)
                             (note-not (constant-value other)))
                            ;; Numeric types will produce interesting
                            ;; negations, other than just "not equal"
                            ;; which can be handled by the equality
                            ;; constraints.
                            ((numeric-type-p other-type)
                             (when (null not-numeric)
                               (setf not-numeric (alloc-xset)))
                             (add-to-xset (constant-value other) not-numeric))
                            ((typep other-type 'character-set-type)
                             (push (constant-value other) not-characters)))))))
            ((< > <= >= =)
             (let ((after (type-after-comparison kind not-p type y)))
               (when after
                 (setf type after))))
            (set
             (setf set t))))))
    (cond ((and ref
                (and (if-p (node-dest ref))
                     (not (lvar-annotations (node-lvar ref)))
                     (or (and not-xset
                              (xset-member-p nil not-xset))
                         (csubtypep (specifier-type 'null) not-type))))
           (setf (node-derived-type ref) *wild-type*)
           (change-ref-leaf ref (find-constant t)))
          (t
           (let* ((not-union not-type)
                  (not-union (if not-xset
                                 (type-union not-union (make-member-type not-xset))
                                 not-union))
                  (numeric (when not-numeric
                             (sb-kernel::numeric-type-from-xset not-numeric)))
                  (not-union (if numeric
                                 (type-union not-union numeric)
                                 not-union))
                  (not-union (if not-characters
                                 (type-union not-union
                                             (sb-kernel::character-set-type-from-characters not-characters))
                                 not-union)))
             (values (if (eq not-union *empty-type*)
                         type
                         (type-difference type not-union))
                     set))))))

(defun type-after-comparison (operator not-p current-type type)
  (case operator
    ((= eq)
     (multiple-value-bind (lo hi)
         (if (numeric-type-p type)
             (values (numeric-type-low type)
                     (numeric-type-high type))
             ;; Doesn't handle infinities
             (let ((int (type-approximate-interval type)))
               (and int
                    (values
                     (interval-low int)
                     (interval-high int)))))
       (if not-p
           (when (and (realp lo)
                      (realp hi)
                      (sb-xc:= lo hi))
             (type-difference current-type
                              (make-numeric-union-type :low lo
                                                       :high hi
                                                       ;; Don't exclude the whole single-float
                                                       ;; if the bounds do not fit
                                                       :exclude-unbounded t)))
           (let ((new-type (when (or lo hi)
                             (type-intersection current-type
                                                (type-union (make-numeric-union-type :low lo
                                                                                     :high hi
                                                                                     ;; Don't include the whole single-float
                                                                                     :exclude-unbounded t)
                                                            (specifier-type 'complex)))))
                 (include (cond ((not (eq operator '=))
                                 nil)
                                ((csubtypep type (specifier-type 'integer))
                                 (specifier-type '(and number (not ratio) (not (complex rational)))))
                                ((csubtypep type (specifier-type 'ratio))
                                 (specifier-type '(and number (not integer) (not (complex rational)))))
                                ((csubtypep type (specifier-type 'real))
                                 (specifier-type '(and number (not (complex rational)))))
                                ((eq type (specifier-type '(complex rational)))
                                 (specifier-type '(and number (not real)))))))
             (if include
                 (type-intersection (or new-type current-type) include)
                 new-type)))))
    (t
     (multiple-value-bind (greater equal)
         (if not-p
             (case operator
               (> (values nil t))
               (< (values t t))
               (>= (values nil nil))
               (<= (values t nil)))
             (case operator
               (> (values t nil))
               (< (values nil nil))
               (>= (values t t))
               (<= (values nil t))))
       (cond
         ((and (integer-type-p current-type) (integer-type-p type))
          (constrain-integer-type current-type type greater equal))
         ((and (float-type-p current-type) (float-type-p type))
          (constrain-float-type current-type type greater equal))
         ((integer-type-p type)
          (let ((type (constrain-real-to-integer type greater equal)))
            (when type
              (type-intersection current-type type))))
         (t
          (let ((type (constrain-real type greater equal)))
            (when type
              (type-intersection current-type type)))))))))

;;;; Threshold widening

;;; Widening thresholds computed on demand.
(defvar *widening-thresholds*)

;;; Grovel over all constants in the COMPONENT and collect any
;;; relevant threshold values (i.e. those constants, and integer
;;; constants +/- 1) into a list of increasing order. We also collect
;;; power of two bounds since those are quite common (as in the types
;;; INDEX, FIXNUM, (UNSIGNED-BYTE N)).
(defun component-widening-thresholds (component)
  (let ((constants '())
        (thresholds (copy-list
                     '#.(loop for k to sb-vm:n-word-bits
                              for x = (ash 1 k)
                              nconc (list (- x) (1- x) x)))))
    (dohash ((value constant) (eql-constants *ir1-namespace*))
      (when (and (realp value)
                 (loop for ref in (leaf-refs constant)
                       thereis (eq (node-component ref) component)))
        (flet ((process (value)
                 (cond ((integerp value)
                        (push (1- value) thresholds)
                        (push value thresholds)
                        (push (1+ value) thresholds)
                        (push value constants))
                       ((floatp value)
                        (unless (float-nan-p value)
                          (push value thresholds)
                          (push value constants)))
                       ((ratiop value)
                        (push value thresholds)
                        (push value constants)))))
          (process value)
          (cond ((rationalp value)
                 (process (coerce-for-bound value 'double-float))
                 (process (coerce-for-bound value 'single-float))
                 (when (zerop value)
                   (process -0f0)
                   (process -0d0)))
                ((single-float-p value)
                 (unless (float-nan-p value)
                   (process (coerce value 'double-float))
                   (unless (float-infinity-p value)
                     (process (rational value)))
                   (cond ((eql value -0f0)
                          (process 0f0)
                          (process 0d0))
                         ((eql value 0f0)
                          (process -0f0)
                          (process -0d0)))))
                ((double-float-p value)
                 (unless (float-nan-p value)
                   (process (coerce-for-bound value 'single-float))
                   (unless (float-infinity-p value)
                     (process (rational value))
                     (cond ((eql value -0d0)
                            (process 0d0)
                            (process 0f0))
                           ((eql value 0d0)
                            (process -0d0)
                            (process -0f0))))))))))
    (flet ((sorted-set (numbers)
             (let ((sorted (sort numbers #'sb-xc:<)))
               (loop for tail on sorted do
                     (loop while (and (cdr tail) (eql (car tail) (cadr tail))) do
                           (setf (cdr tail) (cddr tail))))
               sorted)))
      (cons (sorted-set thresholds) (sorted-set constants)))))

;;; Move BOUND, a numeric bound, out to the nearest threshold satisfying
;;; USABLE-P, above it if ABOVE and below it otherwise, but not beyond
;;; OLD-BOUND.
(defun widen-numeric-bound (bound old-bound usable-p above)
  (declare (function usable-p))
  (flet ((value (bound)
           (if (consp bound) (car bound) bound)))
    (when bound
      (let* ((value (value bound))
             (threshold (if above
                            (find-if (lambda (x)
                                       (and (funcall usable-p x) (sb-xc:<= value x)))
                                     (car *widening-thresholds*))
                            (find-if (lambda (x)
                                       (and (funcall usable-p x) (sb-xc:>= value x)))
                                     (car *widening-thresholds*)
                                     :from-end t))))
        (if (and threshold
                 (or (not old-bound)
                     (if above
                         (sb-xc:< threshold (value old-bound))
                         (sb-xc:> threshold (value old-bound)))))
            threshold
            old-bound)))))

;;; Return the type between NEW and its supertype OLD where the bounds
;;; of each kind of real number in NEW are moved out to the nearest
;;; threshold of that kind within the bounds of that kind in OLD,
;;; excluding only the integer thresholds that NEW itself excludes.
(defun widen-numeric-type (old new component)
  (let ((old-parts (if (union-type-p old) (union-type-types old) (list old)))
        (widened nil))
    (labels ((real-p (type)
               (and (numeric-union-type-p type)
                    (eq (numeric-type-complexp type) :real)))
             (same-kind-p (type1 type2)
               (and (real-p type1)
                    (real-p type2)
                    (eq (numeric-type-class type1) (numeric-type-class type2))
                    (eq (numeric-type-format type1) (numeric-type-format type2))))
             (widen (new)
               (let* ((old (find new old-parts :test #'same-kind-p))
                      (old-hull (and old (weaken-numeric-union-type old)))
                      (new-hull (and old (weaken-numeric-union-type new))))
                 (unless (and old-hull
                              (numeric-type-p old-hull)
                              (numeric-type-p new-hull))
                   (return-from widen new))
                 (unless *widening-thresholds*
                   (setq *widening-thresholds*
                         (component-widening-thresholds component)))
                 (let* ((format (numeric-type-format new-hull))
                        (usable-p (case (numeric-type-class new-hull)
                                    (integer #'integerp)
                                    (rational #'rationalp)
                                    (t (lambda (x) (sb-xc:typep x format))))))
                   (setf widened t)
                   (modified-numeric-type
                    new-hull
                    :low (widen-numeric-bound (numeric-type-low new-hull)
                                              (numeric-type-low old-hull)
                                              usable-p nil)
                    :high (widen-numeric-bound (numeric-type-high new-hull)
                                               (numeric-type-high old-hull)
                                               usable-p t))))))
      (when (eq old new)
        (return-from widen-numeric-type new))
      (let ((parts (if (union-type-p new)
                       (mapcar #'widen (union-type-types new))
                       (list (widen new)))))
        (unless widened
          (return-from widen-numeric-type new))
        (let ((result (type-intersection old (apply #'type-union parts))))
          (dolist (x (cdr *widening-thresholds*) result)
            (when (and (ctypep x result)
                       (not (ctypep x new)))
              (let ((type (etypecase x
                            (rational
                             (make-numeric-type 'rational x x))
                            (single-float
                             (make-numeric-type 'single-float x x nil))
                            (double-float
                             (make-numeric-type 'double-float x x nil)))))
                (setf result (type-difference result type))))))))))


;;; Given the set of CONSTRAINTS for a variable and the current set of
;;; restrictions from flow analysis IN, set the type for REF
;;; accordingly. To improve the convergence speed of constraint
;;; propagation, we widen numeric types after a ref is narrowed for
;;; the first time. Otherwise, the interplay of IR1 optimization and
;;; CP will cause the types of expressions in loops such as (LOOP
;;; (WHEN (ZEROP I) (RETURN)) (SETQ I (- I 2))) where I is initially
;;; non-negative to create overly precise types which keep adding
;;; excluded points and do not contribute anything useful until the
;;; reoptimize limit is hit.
(defun constrain-ref-type (ref in)
  (declare (type ref ref) (type conset in))
  (let* ((leaf (ref-leaf ref))
         (old-type (single-value-type (node-derived-type ref))))
    (dolist (set (lambda-var-sets leaf))
      (let ((con (find-constraint 'set leaf set t)))
        (unless (and con (conset-member con in))
          (setf (set-reached set) t))))
    (multiple-value-bind (type set)
        (type-from-constraints leaf in old-type ref)
      (when type
        (unless set
          (setf (lambda-var-unused-initial-value leaf) nil))
        ;; CHANGE-CLASS can change the type,
        ;; type propagation for classes is not as important anyway.
        (cond ((logtest sb-kernel::ctype-contains-class
                        (sb-kernel::type-flags type)))
              (t
               (when (ref-constraint-narrowed-p ref)
                 (setq type (widen-numeric-type old-type type
                                                (node-component ref))))
               (let ((new (derive-node-type ref (make-single-value-type type))))
                 (when new
                   (setf (ref-constraint-narrowed-p ref) t)
                   (when (eq new *empty-type*)
                     ;; Terminating blocks early may leave loops with
                     ;; just one entry point, resulting in
                     ;; monotonically growing variables without a
                     ;; starting point which will propagate new
                     ;; constraints for each increment.
                     (pushnew ref *blocks-to-terminate*)))))))
      ;; Find unchanged eql refs to a set variable.
      (when (lambda-var-sets leaf)
        (let (mark
              (old-mark (ref-same-refs ref))
              (eq (lambda-var-eq-constraints leaf))
              ;; It's cheap to compute but not cheap to reoptimize
              ;; everything if it's not needed.
              ;; Some transforms ask for same-leaf-ref-p after :ir1-phases.
              (compute (lambda-var-compute-same-refs leaf))
              reoptimize)
          (when eq
            (loop for other-ref in (leaf-refs leaf)
                  unless (or (eq other-ref ref)
                             (and (node-lvar other-ref)
                                  ;; Can't tell refs apart if they share an LVAR
                                  (listp (lvar-uses (node-lvar other-ref)))))
                  do (let ((constraint (gethash (ref-lvar other-ref) eq)))
                       (when (and constraint
                                  (conset-member constraint in))
                         (unless mark
                           (setf mark (list 0))
                           (setf (ref-same-refs ref) mark))
                         (when (and compute
                                    (not (and old-mark
                                              (eq old-mark (ref-same-refs other-ref)))))
                           (setf reoptimize t)

                           (reoptimize-lvar (node-lvar other-ref)))
                         (setf (ref-same-refs other-ref) mark)))))
          (when reoptimize
            ;; Don't do reoptimize-lvar, the type hasn't changed and
            ;; skip casts, they don't request same-refs and without
            ;; new types they don't reoptimize their lvars.
            (let ((dest (principal-lvar-end (node-lvar ref))))
              (when dest
                (reoptimize-node dest)))))))))

(defun delete-redundant-set (set in)
  (let ((var (set-var set)))
    (when (and (lambda-var-p var)
               (lambda-var-eq-constraints var))
      (or (member set *sets-to-delete*)
          (let* ((value (set-value set))
                 (ref (principal-lvar-use value)))
            (when (and (ref-p ref)
                       (eq (ref-leaf ref) var))
              (let ((constraint (gethash (node-lvar ref)
                                         (lambda-var-eq-constraints var))))
                (when (and constraint
                           (conset-member constraint in))
                  ;; Don't delete here because it might lead to block
                  ;; deletion and disturb the computed constraints
                  (push set *sets-to-delete*)
                  t))))))))

;;;; Flow analysis

(defun maybe-add-eql-var-lvar-constraint (ref gen)
  (let ((lvar (ref-lvar ref))
        (leaf (ref-leaf ref)))
    (when (and (lambda-var-p leaf) lvar)
      (conset-add-lvar-lambda-var-eql gen lvar leaf))))

;; Add an (EQL LAMBDA-VAR LAMBDA-VAR) constraint on VAR and LVAR's
;; LAMBDA-VAR if possible.
(defun maybe-add-eql-var-var-constraint (var lvar constraints
                                         &optional (target constraints))
  (declare (type lambda-var var) (type lvar lvar))
  (let ((lambda-var (ok-lvar-lambda-var lvar constraints)))
    (when lambda-var
      (add-eql-var-var-constraint var lambda-var constraints target))))

;;; This function adds appropriate constraints on VARS from a local
;;; call with arguments ARGS into the conset TARGET. Since local calls
;;; can participate in recursive dataflow, we clear any variable
;;; constraints before adding new ones.
(defun constraint-propagate-from-args (args vars constraints target)
  (loop for var in vars
        for val in args
        when (and val (lambda-var-constraints var))
          do (let ((new (add-set-constraints var val constraints)))
               (conset-clear-lambda-var target var)
               (clear-var-sets var target nil)
               (when new
                 (conset-union target new))

               (let* ((arg-var (ok-lvar-lambda-var val constraints))
                      (type (type-for-constraints-p
                             (if arg-var
                                 ;; Not strictly necessary to grab the
                                 ;; type from constraints here straight
                                 ;; away, but speeds up convergence.
                                 (type-from-constraints arg-var constraints (lvar-type val))
                                 (lvar-type val)))))
                 (when type
                   (conset-add-constraint target 'typep var type nil))
                 (when arg-var
                   ;; Don't inherit constraints that have one of the
                   ;; lambda vars, it would be about the value it's
                   ;; bound around the call, not what it will be at
                   ;; the bind site.
                   (inherit-constraints-excluding (list var) arg-var
                                                  vars
                                                  constraints target))
                 (add-eq-constraint var val target)
                 (add-var-result-constraints var val target target)))))

(defun clear-var-sets (var conset except)
  (dolist (s (lambda-var-sets var))
    (unless (eq s except)
      (conset-adjoin (find-or-create-constraint 'set var s t) conset))))

;;; Local propagation
;;; -- [TODO: For any LAMBDA-VAR ref with a type check, add that
;;;    constraint.]
;;; -- For any LAMBDA-VAR set, delete all constraints on that var; add
;;;    a type constraint based on the new value type.
(declaim (ftype (function (cblock conset boolean)
                          conset)
                constraint-propagate-in-block))
(defun constraint-propagate-in-block (block gen preprocess-refs-p)
  (do-nodes (node nil block)
    (typecase node
      (bind
       (let ((fun (bind-lambda node)))
         (dolist (var (lambda-vars fun))
           (when (and (lambda-var-constraints var)
                      (lambda-var-sets var))
             (clear-var-sets var gen nil)))))
      (ref
       (when (ok-ref-lambda-var node)
         (maybe-add-eql-var-lvar-constraint node gen)
         (when preprocess-refs-p
           (constrain-ref-type node gen))))
      (delay)
      (cast
       (let* ((lvar (cast-value node))
              (var (ok-lvar-lambda-var lvar gen))
              (atype (type-for-constraints-p (single-value-type (cast-derived-type node)))))
         (when atype
           (when var
             (conset-add-constraint-to-eql gen 'typep var atype nil))
           (constraint-propagate-back lvar 'typep atype gen gen nil))))
      (cset
       (unless (and preprocess-refs-p
                    (delete-redundant-set node gen))
         (binding* ((var (set-var node))
                    (nil (lambda-var-p var) :exit-if-null)
                    (nil (lambda-var-constraints var) :exit-if-null))
           (when (policy node (or (and (= speed 3) (> speed compilation-speed))
                                  (> debug 1)))
             (let ((type (type-for-constraints-p (lambda-var-type var))))
               (when type
                 (do-eql-vars (other (var gen))
                   (unless (eql other var)
                     (conset-add-constraint gen 'typep other type nil))))))

           (let ((new (add-set-constraints var (set-value node) gen)))
             (conset-clear-lambda-var gen var)
             (when new
               (conset-union gen new)))

           (let ((type (type-for-constraints-p (lvar-type (set-value node)))))
             (when type
               (conset-add-constraint gen 'typep var type nil)))
           (unless (policy node (> compilation-speed speed))
             (maybe-add-eql-var-var-constraint var (set-value node) gen))
           (add-eq-constraint var (set-value node) gen)
           (conset-add-constraint gen 'set var var nil)
           (clear-var-sets var gen node)
           (when (node-lvar node)
             (conset-add-lvar-lambda-var-eql gen (node-lvar node) var)))))
      (basic-combination
       (case (basic-combination-kind node)
         (:known
          (unless (and preprocess-refs-p
                       (try-equality-constraint node gen))
            (let ((lvar (node-lvar node)))
              (when lvar
                (add-var-result-constraints lvar lvar gen)))
            (binding* ((info (combination-fun-info node) :exit-if-null)
                       (propagate (fun-info-constraint-propagate info)
                                  :exit-if-null)
                       (constraints (funcall propagate node gen))
                       (register (if (policy node
                                         (> compilation-speed speed))
                                     #'conset-add-constraint
                                     #'conset-add-constraint-to-eql)))
              (map nil (lambda (constraint)
                         (destructuring-bind (kind x y &optional not-p) constraint
                           (when (and kind x y)
                             (funcall register gen
                                      kind x y
                                      not-p))))
                   constraints))))
         (:local
          (let* ((fun (combination-lambda node))
                 (vars (lambda-vars fun))
                 (args (basic-combination-args node)))
            (functional-kind-case fun
              ((let)
               (loop for var in vars
                     for val in args
                     when (and val (lambda-var-constraints var))
                       do (let ((type (type-for-constraints-p (lvar-type val))))
                            (when type
                              (conset-add-constraint gen 'typep var type nil)))
                          (maybe-add-eql-var-var-constraint var val gen)
                          (add-var-result-constraints var val gen)))
              ((assignment)
               ;; TODO: mv-combinations are too hairy.
               (when (combination-p node)
                 (constraint-propagate-from-args args vars (copy-conset gen) gen)))
              ((nil optional cleanup)
               ;; TODO: mv-combinations are too hairy.
               (when (and (combination-p node)
                          (lambda-local-call-constraints fun))
                 (let ((new (copy-conset gen))
                       (call-in (combination-constraints-in node)))
                   (constraint-propagate-from-args args vars gen new)
                   (unless (and call-in (conset= call-in new))
                     (setf (combination-constraints-in node) new)
                     (enqueue-block-for-constraints (lambda-block fun))))))
              ((mv-let)
               (add-mv-let-result-constraints vars args gen)))))))))
  gen)

(defun constraint-propagate-if (block gen)
  (let ((node (block-last block)))
    (when (if-p node)
      (let ((use (lvar-uses (if-test node))))
        (when (node-p use)
          (add-test-constraints use node gen))))))

;;; Starting from IN compute OUT and (consequent/alternative
;;; constraints if the block ends with an IF). Return the list of
;;; successors that may need to be recomputed.
(defun find-block-type-constraints (block final-pass-p)
  (declare (type cblock block))
  (unless (eq (block-in block) :pending-call)
    (let ((gen (constraint-propagate-in-block
                block
                (if (and final-pass-p
                         #+sb-devel
                         (not (and *compiler-trace-output*
                                   (memq :constraints *compile-trace-targets*))))
                    (block-in block)
                    (copy-conset (block-in block)))
                final-pass-p)))
      (multiple-value-bind (consequent-constraints alternative-constraints)
          (constraint-propagate-if block gen)
        (if consequent-constraints
            (let* ((node (block-last block))
                   (old-consequent-constraints (if-consequent-constraints node))
                   (old-alternative-constraints (if-alternative-constraints node))
                   (no-consequent (conset-empty consequent-constraints))
                   (no-alternative (conset-empty alternative-constraints))
                   (succ ()))
              ;; Add the consequent and alternative constraints to GEN.
              (cond ((and no-consequent no-alternative)
                     (setf (if-consequent-constraints node) gen)
                     (setf (if-alternative-constraints node) gen))
                    (t
                     (setf (if-consequent-constraints node) (copy-conset gen))
                     (unless no-consequent
                       (conset-union (if-consequent-constraints node)
                                     consequent-constraints))
                     (setf (if-alternative-constraints node) gen)
                     (unless no-alternative
                       (conset-union (if-alternative-constraints node)
                                     alternative-constraints))))
              ;; Has the consequent been changed?
              (unless (and old-consequent-constraints
                           (conset= (if-consequent-constraints node)
                                    old-consequent-constraints))
                (push (if-consequent node) succ))
              ;; Has the alternative been changed?
              (unless (and old-alternative-constraints
                           (conset= (if-alternative-constraints node)
                                    old-alternative-constraints))
                (push (if-alternative node) succ))
              succ)
            ;; There is no IF.
            (unless (and (block-out block)
                         (not (eq (block-out block) :pending-call))
                         (conset= gen (block-out block)))
              (setf (block-out block) gen)
              (block-succ block)))))))

;;; Deliver the results of constraint propagation to REFs in BLOCK.
;;; During this pass, we also do local constraint propagation by
;;; adding in constraints as we see them during the pass through the
;;; block.
(defun use-result-constraints (block)
  (declare (type cblock block))
  (unless (eq (block-in block) :pending-call)
    (constraint-propagate-in-block block (block-in block) t)))

;;; Give an empty constraints set to any var that doesn't have one and
;;; isn't a set closure var. Since a var that we previously rejected
;;; looks identical to one that is new, so we optimistically keep
;;; hoping that vars stop being closed over or lose their sets.
(defun init-var-constraints (component)
  (declare (type component component))
  (dolist (fun (component-lambdas component))
    (flet ((frob (x)
             (dolist (var (lambda-vars x))
               (unless (or (lambda-var-constraints var)
                           (lambda-var-no-constraints var))
                 (when (or (null (lambda-var-sets var))
                           (not (closure-var-p var)))
                   (setf (lambda-var-constraints var) (make-conset))))
               (when (and (lambda-var-constraints var)
                          (lambda-var-sets var))
                 (when (block-type-check (lambda-block fun))
                   ;; This is optimistic, make sure it's going to be
                   ;; processed.
                   (unless (policy fun (= debug 3))
                     (setf (lambda-var-unused-initial-value var) t)
                     (loop for set in (lambda-var-sets var)
                           do (setf (set-reached set) nil))))))))
      (frob fun)
      (dolist (let (lambda-lets fun))
        (frob let)))))

;;; Return the constraints that flow from PRED to SUCC. This is
;;; BLOCK-OUT unless PRED ends with an IF and test constraints were
;;; added.
(defun block-out-for-successor (pred succ)
  (declare (type cblock pred succ))
  (let ((last (block-last pred)))
    (or (when (if-p last)
          (cond ((eq succ (if-consequent last))
                 (if-consequent-constraints last))
                ((eq succ (if-alternative last))
                 (if-alternative-constraints last))))
        (block-out pred))))

;;; Join the constraints coming from the predecessors of BLOCK on
;;; every constrained variable into the constraint set IN, their
;;; intersection. A predecessor with no other constraints on a variable
;;; than those in IN bounds the types in the others, so the variable is
;;; only joined if every predecessor has other constraints on it.
(defun join-type-constraints (in block predecessor-outs all-previous-outs-computed)
  (let ((vars '())
        (equality-vars))
    (flet ((find-vars (out)
             (do-conset-elements (con out)
               (let ((kind  (constraint-kind con))
                     (y     (constraint-y con)))
                 (when (member kind '(typep < > = >= <= eql))
                   (pushnew (constraint-x con) vars))
                 (when (and (equality-constraint-p con)
                            (memq (equality-constraint-operator con)
                                  '(> <  <= >=)))
                   (pushnew (constraint-x con) equality-vars :test #'eq)
                   (when (lambda-var/vector-length-p y)
                     (pushnew y equality-vars)))))))
      (find-vars (car predecessor-outs)))
    (dolist (var vars)
      (let ((in-var-type *empty-type*))
        (dolist (out predecessor-outs)
          (setq in-var-type
                (type-union in-var-type
                            (type-from-constraints var out *universal-type*)))
          (when (eq in-var-type *universal-type*)
            (return)))
        (let ((in-var-type (type-for-constraints-p in-var-type)))
          (when in-var-type
            ;; Remove existing typep constraints so that overlapping
            ;; TYPEPs do not cause any loops
            (do-propagatable-constraints (con (in var))
              (when (and (eq (constraint-kind con) 'typep)
                         (not (constraint-not-p con)))
                (conset-delete con in)))
            (conset-adjoin (find-or-create-constraint 'typep
                                                      var
                                                      in-var-type
                                                      nil)
                           in)))))
    (dolist (var equality-vars)
      (join-equality-constraints var block in predecessor-outs all-previous-outs-computed))))

(defun compute-block-in (block)
  (let ((in nil)
        (bind (block-start-node block))
        (all-previous-outs-computed t)
        outs)
    (cond
      ;; Use constraints from the local calls to this function
      ((and (bind-p bind)
            ;; LETs and ASSIGNMENTs have first order control flow
            ;; (their function heads are no longer linked to the
            ;; component head) so don't need special treatment here.
            (let ((fun (bind-lambda bind)))
              (and (functional-kind-eq fun nil optional cleanup)
                   (lambda-local-call-constraints fun))))
       (let ((fun (bind-lambda bind)))
         (loop for ref in (lambda-refs fun)
               for call = (node-dest ref)
               for call-in = (and call
                                  (combination-constraints-in call))
               do (cond (call-in
                         (if in
                             (conset-intersection in call-in)
                             (setf in (copy-conset call-in)))
                         (push call-in outs))
                        (call
                         (setf all-previous-outs-computed nil))))
         ;; A local function for which a call hasn't yet been observed
         ;; doesn't have any other predecessors but it may jump into
         ;; the middle of some other block sequence, for which some
         ;; constraints are already computed, an intersection of these
         ;; consets will be empty and will never be fully recovered.
         ;; Stop until at least one call has been seen.
         (unless (or in
                     all-previous-outs-computed) ;; dead function
           (return-from compute-block-in
             (setf (block-out block) :pending-call)))))
      (t
       (let (pending)
         (dolist (pred (block-pred block))
           ;; If OUT has not been calculated, assume it to be the universal
           ;; set.
           (let ((out (block-out-for-successor pred block)))
             (cond ((not out)
                    (setf all-previous-outs-computed nil))
                   ((eq out :pending-call)
                    (setf pending t))
                   (t
                    (push out outs)
                    (if in
                        (conset-intersection in out)
                        (setq in (copy-conset out)))))))
         (when (and pending
                    (not in))
           (return-from compute-block-in
             (setf (block-out block) :pending-call))))))
    (when (rest outs)
      (join-type-constraints in block (nreverse outs) all-previous-outs-computed))
    (or in (make-conset))))

(defun update-block-in (block)
  (let ((in (compute-block-in block))
        (old-in (block-in block)))
    (cond ((eq in :pending-call)
           (setf (block-in block) in)
           nil)
          ((and old-in
                (not (eq old-in :pending-call))
                (conset= in old-in))
           nil)
          (t
           ;; (format t "~a~%" block)
           ;; (print-conset-difference in old-in)
           (setf (block-in block) in)))))

;;; This is like BLOCK-PRED but includes blocks of local calls to
;;; lambda entry point blocks.
(defun constraint-predecessors (block)
  (let ((bind (block-start-node block)))
    (if (and (bind-p bind)
             (let ((fun (bind-lambda bind)))
               (and (functional-kind-eq fun nil optional cleanup)
                    (lambda-local-call-constraints fun))))
        (collect ((pred))
          (dolist (ref (lambda-refs (bind-lambda bind)))
            (let ((call (node-dest ref)))
              (when call
                (pred (node-block call)))))
          (pred))
        (block-pred block))))

;;; Return the strongly connected components of the constraint flow
;;; graph of COMPONENT in topological order by running Tarjan's
;;; algorithm on the constraint predecessor relation. The blocks of
;;; the SCCs are themselves also sorted in topological order.
(defun constraint-sccs (component)
  (do-blocks (block component)
    (setf (block-scc-index block) nil
          (block-scc block) nil))
  (let ((index 0)
        (stack '())
        (sccs '()))
    (labels ((visit (block)
               (setf (block-scc-index block) index
                     (block-scc-lowlink block) index)
               (incf index)
               (push block stack)
               (dolist (pred (constraint-predecessors block))
                 (unless (eq pred (component-head component))
                   (cond ((not (block-scc-index pred))
                          (visit pred)
                          (setf (block-scc-lowlink block)
                                (min (block-scc-lowlink block)
                                     (block-scc-lowlink pred))))
                         ((not (block-scc pred))
                          (setf (block-scc-lowlink block)
                                (min (block-scc-lowlink block)
                                     (block-scc-index pred)))))))
               (when (= (block-scc-lowlink block)
                        (block-scc-index block))
                 (let ((scc (list nil)))
                   (loop
                     (let ((member (pop stack)))
                       (setf (block-scc member) scc)
                       (when (eq member block)
                         (return))))
                   (push scc sccs)))))
     (do-blocks (root component)
       (unless (block-scc-index root)
         (visit root)))
     (do-blocks (block component)
       (push block (car (block-scc block))))
     (dolist (scc sccs)
       (setf (car scc) (nreverse (car scc))))
     (nreverse sccs))))

(defun enqueue-block-for-constraints (block)
  (when (block-type-check block)
    (setf (block-worklist-flag block) t)
    (setq *constraint-blocks-pending* t)))

;;; Propagate constraints through a cyclic strongly connected
;;; component to a fixpoint.
(defun propagate-constraints-in-scc (blocks)
  (let ((pending-calls 0))
    (declare (fixnum pending-calls))
    (loop
     (setq *constraint-blocks-pending* nil)
     (dolist (block blocks)
       (when (block-worklist-flag block)
         (setf (block-worklist-flag block) nil)
         (cond ((and (not (block-delete-p block))
                     (update-block-in block))
                (mapc #'enqueue-block-for-constraints
                      (find-block-type-constraints block nil)))
               (t
                (when (eq (block-in block) :pending-call)
                  (incf pending-calls))))))
     ;; Tend to pending calls before going again
     (loop for current = pending-calls
           while (plusp pending-calls)
           do (dolist (block blocks)
                (when (and (block-worklist-flag block)
                           (eq (block-in block) :pending-call))
                  (setf (block-worklist-flag block) nil)
                  (cond ((update-block-in block)
                         (decf pending-calls)
                         (mapc #'enqueue-block-for-constraints
                               (find-block-type-constraints block nil))))))
           when (= current pending-calls)
           do
           ;; Nothing got resolved which means the lambdas are not connected to anything,
           ;; don't propagate any constraints for them
           (return-from propagate-constraints-in-scc))

     (unless *constraint-blocks-pending*
       (return))))
  (dolist (block blocks)
    (unless (block-delete-p block)
      (use-result-constraints block))))

;;; Propagate constraints through the strongly connected components of
;;; COMPONENT in topological order. This order allows us to fixpoint
;;; on each SCC independently, and acyclic components only need to be
;;; processed once.
(defun find-and-propagate-constraints (component)
  (let ((*constraint-blocks-pending* nil))
    (dolist (scc (constraint-sccs component))
      (let* ((scc (car scc))
             (blocks (remove-if-not (lambda (block)
                                      (block-type-check block))
                                    scc)))
        (cond ((null blocks))
              ((or (cdr scc)
                   (let ((block (first scc)))
                     (memq block (constraint-predecessors block))))
               (propagate-constraints-in-scc blocks))
              (t
               (let ((block (car blocks)))
                 (setf (block-worklist-flag block) nil)
                 (unless (block-delete-p block)
                   (setf (block-in block) (compute-block-in block))
                   (find-block-type-constraints block t)))))))))

(defun constraint-propagate (component)
  (declare (type component component))
  (setf (block-out (component-head component)) (make-conset))
  (init-var-constraints component)
  ;; Previous results can confuse propagation and may loop forever
  (do-blocks (block component)
    (setf (block-out block) nil
          (block-in block) nil
          (block-worklist-flag block) t)
    (let ((last (block-last block))
          (start (block-start-node block)))
      (when (bind-p start)
        (let ((fun (bind-lambda start)))
          (when (and (functional-kind-eq fun nil optional cleanup)
                     (lambda-local-call-constraints fun))
            (dolist (ref (lambda-refs fun))
              (let ((call (node-dest ref)))
                (when (combination-p call)
                  (setf (combination-constraints-in call) nil)))))))

      (when (if-p last)
        (setf (if-alternative-constraints last) nil)
        (setf (if-consequent-constraints last) nil))))

  (let (*blocks-to-terminate*
        *sets-to-delete*
        (*widening-thresholds* nil))
    (find-and-propagate-constraints component)
    #+sb-devel
    (when (and *compiler-trace-output*
               (memq :constraints *compile-trace-targets*))
      (print-all-constraints component))
    (flet ((find-dead-sets (x)
             (dolist (var (lambda-vars x))
               (when (and (lambda-var-constraints var)
                          (not (debug-environment-var-p var)))
                 (dolist (set (lambda-var-sets var))
                   (unless (or (set-reached set)
                               (member set *sets-to-delete*))
                     (delete-set set)))))))
      (dolist (fun (component-lambdas component))
        (find-dead-sets fun)
        (dolist (let (lambda-lets fun))
          (find-dead-sets let))))
    (mapc #'delete-set *sets-to-delete*)
    (loop for node in *blocks-to-terminate*
          do (maybe-terminate-block node nil)))
  (values))
