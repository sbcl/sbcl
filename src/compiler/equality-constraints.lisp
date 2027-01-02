;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

(declaim (inline constraint-var))
(defun constraint-var (thing)
  (if (vector-length-constraint-p thing)
      (vector-length-constraint-var thing)
      thing))

(defun invert-operator (operator)
  (case operator
    (< '>)
    (> '<)
    (<= '>=)
    (>= '<=)
    (t operator)))

(defun not-operator (operator)
  (case operator
    (> '<=)
    (< '>=)
    (>= '<)
    (<= '>)))

(defmacro do-equality-constraints ((con op not-p &optional amount constraint) var constraints &body body)
  (once-only ((var var)
              (constraints constraints))
    (let ((constraint (or constraint con)))
      `(do-conset-constraints-intersection
           (,constraint
            (,constraints (lambda-var-equality-constraints (constraint-var ,var))))
         (flet ((body (,con ,op ,@(and amount (list amount)) ,not-p) ,@body))
           (cond ((eq (constraint-x ,constraint) ,var)
                  (body (constraint-y ,constraint)
                        (equality-constraint-operator ,constraint)
                        ,@(and amount
                               `((equality-constraint-amount ,constraint)))
                        (equality-constraint-not-p ,constraint)))
                 ((eq (constraint-y ,constraint) ,var)
                  (body (constraint-x ,constraint)
                        (invert-operator (equality-constraint-operator ,constraint))
                        ,@(and amount
                               `((equality-constraint-amount ,constraint)))
                        (equality-constraint-not-p ,constraint)))))))))

(defun find-equality-constraint (operator amount x x-var y not-p)
  (let ((constraints (lambda-var-equality-constraints-hash x-var)))
    (when constraints
      (let ((constraints (gethash y constraints)))
        (loop for con in constraints
              when (and (eq (equality-constraint-operator con) operator)
                        (eq (constraint-not-p con) not-p)
                        (eq (constraint-x con) x)
                        (eq (constraint-y con) y)
                        (eql (equality-constraint-amount con) amount))
              return con)))))

(defun find-or-create-equality-constraint (operator x y not-p &optional (amount 0))
  (unless amount
    (setf amount 0))
  ;; Normalize
  (cond ((and (vector-length-constraint-p x)
              (lambda-var-p y))
         (setf operator (invert-operator operator))
         (rotatef x y))
        ((and (lambda-var-p x)
              (vector-length-constraint-p y)))
        ((and (lambda-var/vector-length-p x)
              (lambda-var/vector-length-p y))
         (case operator
           (>
            (rotatef x y)
            (setf operator '<))
           (>=
            (rotatef x y)
            (setf operator '<=)))))
  (let ((x-var (constraint-var x)))
    (or (find-equality-constraint operator amount x x-var y not-p)
        (and (member operator '(eq eql =))
             (and (lambda-var/vector-length-p y)
                  (find-equality-constraint operator amount y (constraint-var y) x not-p)))
        (let ((new (make-equality-constraint (length *constraint-universe*)
                                             operator
                                             x y not-p
                                             amount)))
          (vector-push-extend new *constraint-universe* (1+ (length *constraint-universe*)))
          (flet ((add (var)
                   (conset-adjoin new (lambda-var-constraints var))
                   (macrolet ((ensure-vec (place)
                                `(or ,place
                                     (setf ,place
                                           (make-array 8 :adjustable t :fill-pointer 0)))))
                     (vector-push-extend new (ensure-vec (lambda-var-equality-constraints var))))))
            (add x-var)
            (let ((hash (or (lambda-var-equality-constraints-hash x-var)
                            (setf (lambda-var-equality-constraints-hash x-var)
                                  (make-hash-table :test #'eq)))))
              (push new (gethash y hash)))
            (let ((y (constraint-var y)))
              (when (lambda-var-p y)
                (add y))))
          new))))

(defun conset-add-equality-constraint (conset operator x y not-p &optional (amount 0))
  (conset-adjoin (find-or-create-equality-constraint operator x y not-p amount)
                 conset))

(defun add-eq-constraint (var lvar gen)
  (let ((var2 (ok-lvar-lambda-var lvar gen)))
    (when var2
      (conset-add-equality-constraint gen 'eq var var2 nil))))

(defun make-vector-length-constraint (var)
  (or (lambda-var-vector-length-constraint var)
      (setf (lambda-var-vector-length-constraint var)
            (%make-vector-length-constraint var))))

(defun vector-length-var-p (lvar constraints &optional simple)
  (let* ((use (principal-lvar-use lvar))
         (array-lvar
           (and (combination-p use)
                (lvar-fun-is (combination-fun use)
                             '(vector-length length
                               ;; vector-length-constraint can also be
                               ;; used for multidimensional arrays in
                               ;; some cases, like accessing via
                               ;; ROW-MAJOR-AREF.
                               %array-available-elements))
                (car (combination-args use))))
         (array-var (and array-lvar
                         (or (not simple)
                             (csubtypep (lvar-type array-lvar) (specifier-type 'simple-array)))
                         (ok-lvar-lambda-var array-lvar constraints))))
    (and array-var
         (make-vector-length-constraint array-var))))

(defun ok-lvar-lambda-var/vector-length (lvar constraints &optional simple)
  (or (vector-length-var-p lvar constraints simple)
      (ok-lvar-lambda-var lvar constraints)))

(defun lambda-var/vector-length-p (x)
  (or (lambda-var-p x)
      (vector-length-constraint-p x)))

(defconstant-eqx +eq-ops+ '(eq eql =) #'equal)

(declaim (inline equality-constraint-gaps))
;;; Return the lower bounds of X - Y and Y - X for some relation OP
;;; given AMOUNT.
(defun equality-constraint-gaps (op not-p amount)
  (when not-p
    (unless (eql amount 0)
      (return-from equality-constraint-gaps (values nil nil)))
    (setf op (not-operator op)))
  (case op
    (< (values (max amount 1) nil))
    (<= (values 0 nil))
    (> (values nil (max amount 1)))
    (>= (values nil 0))
    (#.+eq-ops+ (values 0 0))
    (t (values nil nil))))

(defun inherit-equality-p (new from not-p &optional (min-amount 0) max-amount (from-amount 0))
  (unless min-amount
    (setf min-amount 0))
  (unless from-amount
    (setf from-amount 0))
  (case new
    (eq
     (unless not-p
       (values from from-amount)))
    ((char= eql)
     (unless not-p
       (values (if (eq from 'eq) new from) from-amount)))
    (char-equal
     (unless not-p
       (case from
         ((char-equal char= eq eql) (values 'char-equal from-amount)))))
    (=
     (unless not-p
       (case from
         ((= eq eql) (values '= from-amount))
         ((< <= > >=) (values from from-amount)))))
    (<
     (if not-p
         (case from
           ((> >=) (values '< (+ from-amount min-amount))))
         (case from
           ((< <= . #.+eq-ops+) (values '< (+ from-amount min-amount)))
           (>
            (when max-amount
              (let ((diff (- from-amount max-amount)))
                (cond ((> diff 0)
                       (values '> diff)))))))))
    (>
     (if not-p
         (case from
           ((< <=) (values '> (+ from-amount min-amount))))
         (case from
           ((> >= . #.+eq-ops+) (values '> (+ from-amount min-amount)))
           (<
            (when max-amount
              (let ((diff (- from-amount max-amount)))
                (cond ((> diff 0)
                       (values '< diff)))))))))
    (<=
     (if not-p
         (case from
           ((> >=) '<=))
         (case from
           (< '<)
           ((<= . #.+eq-ops+) '<=))))
    (>=
     (if not-p
         (case from
           ((< <=) '>=))
         (case from
           ((>) '>)
           ((>= . #.+eq-ops+) '>=))))))

(defun add-equality-constraint (operator first second constraints consequent-constraints alternative-constraints
                                &optional (min-amount 0) max-amount)
  (case operator
    ((vector-length vector-length<= vector-length>=)
     (let ((var (if (lambda-var-p first)
                    first
                    (lvar-dest-var first))))
       (when (and var
                  (lambda-var-constraints var))
         (add-equality-constraint (case operator
                                    (vector-length<= '<=)
                                    (vector-length>= '>=)
                                    (t 'eq))
                                  (make-vector-length-constraint var) second
                                  constraints consequent-constraints alternative-constraints))))
    (t
     (let* ((x (cond ((lambda-var/vector-length-p first)
                      first)
                     ((ok-lvar-lambda-var/vector-length first constraints))
                     (t
                      first)))
            (y (cond ((ctype-p second)
                      second)
                     ((lambda-var/vector-length-p second)
                      second)
                     ((ok-lvar-lambda-var/vector-length second constraints))
                     (t
                      second)))
            (x-type (etypecase first
                      (lvar (lvar-type first))
                      (lambda-var (lambda-var-type first))
                      (vector-length-constraint (specifier-type 'index))))
            (y-type (etypecase second
                      (lvar (lvar-type second))
                      (lambda-var (lambda-var-type second))
                      (vector-length-constraint (specifier-type 'index))
                      (ctype
                       second))))
       (when (lvar-p first)
         (constraint-propagate-back first operator second
                                    constraints
                                    consequent-constraints
                                    alternative-constraints))
       (unless (lambda-var/vector-length-p x)
         (unless (lambda-var/vector-length-p y)
           (return-from add-equality-constraint))
         (rotatef first second)
         (rotatef x y)
         (rotatef x-type y-type)
         (setf operator (invert-operator operator)))
       (flet ((replace-var (var with)
                (cond ((eq var with)
                       var)
                      ((vector-length-constraint-p var)
                       (make-vector-length-constraint with))
                      (t
                       with)))
              (good-type-p (type)
                (not (or (eq type *universal-type*)
                         (numeric-type-without-bounds-p type))))
              (add (x y &key (operator operator)
                             (consequent consequent-constraints)
                             (alternative alternative-constraints)
                             (amount min-amount))
                (when (eq x y)
                  (return-from add))
                (when (ctype-p y))
                (unless (lambda-var/vector-length-p x)
                  (unless (lambda-var/vector-length-p y)
                    (return-from add))
                  (rotatef x y)
                  (setf operator (invert-operator operator)))
                (conset-add-equality-constraint consequent operator x y nil amount)
                (when alternative
                  (conset-add-equality-constraint alternative operator x y t amount))))
         (do-eql-vars (eql-x ((constraint-var x) constraints))
           (let ((x (replace-var x eql-x)))
             (when (good-type-p y-type)
               (add x y-type :amount 0))
             (if (lambda-var/vector-length-p y)
                 (do-eql-vars (eql-y ((constraint-var y) constraints))
                   (let ((y (replace-var y eql-y)))
                     (add x y)
                     (when (good-type-p x-type)
                       (add x-type y :amount 0))))
                 (add x y))
             (add x y)))
         (flet ((inherit (x y x-type operator)
                  (when (lambda-var/vector-length-p y)
                    (do-equality-constraints (in-y in-op in-not-p in-amount) y constraints
                      (unless (eq in-y y)
                        (flet ((add (operator target)
                                 (multiple-value-bind (inherit inherit-amount)
                                     (inherit-equality-p operator in-op in-not-p min-amount max-amount in-amount)
                                   (when (and inherit
                                              (not (and (ctype-p in-y) ;; don't perform type arithmetic here
                                                        inherit-amount
                                                        (/= inherit-amount 0))))
                                     (add x in-y :operator inherit
                                                 :amount inherit-amount
                                                 :consequent target
                                                 :alternative nil)
                                     (when (good-type-p x-type)
                                       (add x-type in-y :operator inherit
                                                        :alternative nil
                                                        :consequent target
                                                        :amount 0))))))
                          (add operator consequent-constraints)
                          (when alternative-constraints
                            (add (not-operator operator) alternative-constraints))))))))
           (inherit x y x-type operator)
           (inherit y x y-type (invert-operator operator))
           (when (lvar-p y)
             (loop for (in-op in-lvar in-min-amount) in (lvar-result-constraints y constraints)
                   do
                   (unless (eq in-lvar first)
                     (flet ((add (operator target)
                              (multiple-value-bind (inherit inherit-amount)
                                  (inherit-equality-p operator in-op nil min-amount max-amount in-min-amount)
                                (when inherit
                                  (add-equality-constraint inherit x in-lvar
                                                           constraints target nil inherit-amount)))))
                       (add operator consequent-constraints)
                       (when alternative-constraints
                         (add (not-operator operator) alternative-constraints))))))))))))

(defun add-equality-constraints (operator args constraints
                                 consequent-constraints
                                 alternative-constraints)
  (case operator
    ((char= char-equal > <  <= >=
            . #.+eq-ops+)
     (when (= (length args) 2)
       (add-equality-constraint operator (first args) (second args)
                                constraints consequent-constraints alternative-constraints)))))

(defun inherit-equality-constraints (vars from-var constraints target)
  (do-conset-constraints-intersection
      (con (constraints (lambda-var-equality-constraints from-var)))
    (let ((replace-x (if (eq from-var (constraint-var (constraint-x con)))
                         t
                         (aver (eq from-var (constraint-var (constraint-y con)))))))
      (dolist (var vars)
        (flet ((replace-var (var with)
                 (if (vector-length-constraint-p var)
                     (make-vector-length-constraint with)
                     with)))
          (conset-add-equality-constraint target (equality-constraint-operator con)
                                          (if replace-x
                                              (replace-var (constraint-x con) var)
                                              (constraint-x con))
                                          (if replace-x
                                              (constraint-y con)
                                              (replace-var (constraint-y con) var))
                                          (constraint-not-p con)
                                          (equality-constraint-amount con)))))))

(defun inherit-equality-constraints-excluding (vars from-var exclude constraints target)
  (do-conset-constraints-intersection
      (con (constraints (lambda-var-equality-constraints from-var)))
    (let ((replace-x (if (eq from-var (constraint-var (constraint-x con)))
                         t
                         (aver (eq from-var (constraint-var (constraint-y con)))))))
      (dolist (var vars)
        (flet ((replace-var (var with)
                 (if (vector-length-constraint-p var)
                     (make-vector-length-constraint with)
                     with)))
          (multiple-value-bind (x y)
              (if replace-x
                  (values (replace-var (constraint-x con) var) (constraint-y con))
                  (values (constraint-x con) (replace-var (constraint-y con) var)))
            (unless (member-if (lambda (c)
                                 (and (not (eq var c))
                                      (or (eq c (constraint-var (constraint-x con)))
                                          (eq c (constraint-var (constraint-y con))))))
                               exclude)
              (conset-add-equality-constraint target (equality-constraint-operator con)
                                              x y
                                              (constraint-not-p con)
                                              (equality-constraint-amount con)))))))))

;;; A relation (OP VAR Y NOT-P) being joined by
;;; JOIN-EQUALITY-CONSTRAINTS. INDEX is the last predecessor it was
;;; found in, AMOUNT the joined amount so far, and PREVIOUS-AMOUNT the
;;; joined amount before that predecessor.
(defstruct (joined-equality
            (:constructor make-joined-equality (y op not-p amount))
            (:copier nil)
            (:predicate nil))
  (y nil :read-only t)
  (op nil :read-only t)
  (not-p nil :read-only t)
  (index 0 :type index)
  (amount 0 :type integer)
  (previous-amount nil :type (or null integer)))

;;; Join the equality constraints on VAR in PRED-OUTS into IN. A
;;; relation holds after the join if it holds in every predecessor,
;;; with the smallest of the largest amounts found in each.
(defun join-equality-constraints (var block in pred-outs all-previous-outs-computed)
  (let ((joined '())
        (last-index (1- (length pred-outs))))
    (flet ((find-joined (y op not-p)
             (dolist (j joined)
               (when (and (eq (joined-equality-y j) y)
                          (eq (joined-equality-op j) op)
                          (eq (joined-equality-not-p j) not-p))
                 (return j)))))
      (loop for out in pred-outs
            for i from 0
            do (do-equality-constraints (y op not-p amount) var out
                 (let ((j (find-joined y op not-p)))
                   (cond ((null j)
                          (when (= i 0)
                            (push (make-joined-equality y op not-p amount) joined)))
                         ((= (joined-equality-index j) (1- i))
                          ;; First found in this predecessor.
                          (let ((previous (joined-equality-amount j)))
                            (setf (joined-equality-index j) i
                                  (joined-equality-previous-amount j) previous
                                  (joined-equality-amount j) (min amount previous))))
                         ((= (joined-equality-index j) i)
                          ;; Maximize the current block value while
                          ;; not exceeding the overall minimal amount.
                          (let ((previous (joined-equality-previous-amount j))
                                (block-max (max amount (joined-equality-amount j))))
                            (setf (joined-equality-amount j)
                                  (if previous
                                      (min block-max previous)
                                      block-max))))))))
      (when (and all-previous-outs-computed
                 (block-in block)
                 (not (eq (block-in block) :pending-call)))
        ;; If the amount has changed from the previous computation then
        ;; it's probably being changed in a loop, remove that constraint
        (do-equality-constraints (y op not-p amount) var (block-in block)
          (let ((j (find-joined y op not-p)))
            (when (and j
                       (= (joined-equality-index j) last-index)
                       (/= (joined-equality-amount j) amount))
              (setf (joined-equality-amount j)
                    (if (> (joined-equality-amount j) amount)
                        ;; Stop growing
                        amount
                        ;; Decrease directly to zero
                        0))))))
      ;; In the order they were found in the first predecessor.
      (dolist (j (nreverse joined))
        (when (= (joined-equality-index j) last-index)
          (let ((j-op (joined-equality-op j))
                (j-y (joined-equality-y j))
                (j-not-p (joined-equality-not-p j))
                (j-amount (joined-equality-amount j)))
            (do-equality-constraints (y op not-p nil constraint) var in
              (when (and (eql y j-y)
                         (eql op j-op)
                         (eql not-p j-not-p))
                (conset-delete constraint in)))
           (conset-add-equality-constraint in j-op var j-y j-not-p j-amount)))))))

(defun try-equality-constraint (call gen)
  (let ((constraint (fun-info-equality-constraint (basic-combination-fun-info call)))
        (lvar (node-lvar call)))
    (when constraint
      (let ((result (funcall constraint call gen)))
        (unless (eq result :give-up)
          (when lvar
            (replace-combination-with-constant result call))
          t)))))

(defun map-equality-constraints (lvar-x lvar-y constraints function)
  (let* ((x (cond ((lambda-var/vector-length-p lvar-x)
                   lvar-x)
                  ((ok-lvar-lambda-var/vector-length lvar-x constraints t))
                  (t
                   lvar-x)))
         (y (cond ((ok-lvar-lambda-var/vector-length lvar-y constraints t))
                  (t
                   lvar-y)))
         (invert))
    (unless (lambda-var/vector-length-p x)
      (unless (lambda-var/vector-length-p y)
        (return-from map-equality-constraints))
      (rotatef x y)
      (rotatef lvar-x lvar-y)
      (setf invert t))
    (do-equality-constraints (in-y op not-p) x constraints
      (when (or (eq in-y y)
                (and (ctype-p in-y)
                     (lvar-p lvar-y)
                     (or (and (type-singleton-p in-y)
                              (type= in-y (lvar-type lvar-y)))
                         (let ((interval-in-y (type-approximate-interval in-y))
                               (interval-y (type-approximate-interval (lvar-type lvar-y))))
                           (when (and interval-y
                                      interval-in-y)
                             (let* ((a interval-in-y)
                                    (b interval-y))
                               (case op
                                 (< (unless not-p
                                      (interval-< a b)))
                                 (> (unless not-p
                                      (interval-< b a)))
                                 (eq
                                  (unless not-p
                                    (cond ((interval-< b a)
                                           (setf op '>))))))))))))
        (funcall function (if invert
                              (invert-operator op)
                              op)
                 not-p)))))

(defoptimizer (eql equality-constraint) ((x y) node gen)
  (block nil
    (map-equality-constraints x y gen
                              (lambda (op not-p)
                                (case op
                                  ((eql char=)
                                   (return (not not-p)))
                                  (eq
                                   (unless not-p
                                     (return t)))
                                  ((> <)
                                   (unless not-p
                                     (return nil)))
                                  ((= <= >= char-equal)
                                   (when not-p
                                     (return nil))))))
    :give-up))

(defoptimizer (eq equality-constraint) ((x y) node gen)
  (block nil
    (map-equality-constraints x y gen
                              (lambda (op not-p)
                                (case op
                                  ((eq char=)
                                   (return (not not-p)))
                                  ((> <)
                                   (unless not-p
                                     (return nil)))
                                  ((= <= >= char-equal eql)
                                   (when not-p
                                     (return nil))))))
    :give-up))

(defoptimizer (equal equality-constraint) ((x y) node gen)
  (block nil
    (map-equality-constraints x y gen
                              (lambda (op not-p)
                                (case op
                                  ((eq eql)
                                   (unless not-p
                                     (return t))))))
    :give-up))

(setf (fun-info-equality-constraint (fun-info-or-lose 'equalp))
      #'equal-equality-constraint-optimizer)

(defoptimizer (= equality-constraint) ((x y) node gen)
  (block nil
    (map-equality-constraints x y gen
                              (lambda (op not-p)
                                (case op
                                  (=
                                   (return (not not-p)))
                                  ((eq eql)
                                   (unless not-p
                                     (return t)))
                                  ((< >)
                                   (unless not-p
                                     (return nil)))
                                  ((<= >=)
                                   (when not-p
                                     (return nil))))))
    :give-up))

(defoptimizer (char= equality-constraint) ((x y) node gen)
  (block nil
    (map-equality-constraints x y gen
                              (lambda (op not-p)
                                (case op
                                  ((char= eq eql)
                                   (return (not not-p)))
                                  (char-equal
                                   (when not-p
                                     (return nil))))))
    :give-up))

(defoptimizer (char-equal equality-constraint) ((x y)  node gen)
  (block nil
    (map-equality-constraints x y gen
                              (lambda (op not-p)
                                (case op
                                  (char-equal
                                   (return (not not-p)))
                                  ((char= eq eql)
                                   (unless not-p
                                     (return t))))))
    :give-up))

;;; Query CONSTRAINTS for lower bounds on X - Y and Y - X.
(defun lvar-gaps (x y constraints)
  (let ((below nil)
        (above nil))
    (map-equality-constraints
     x y constraints
     (lambda (op not-p)
       (multiple-value-bind (op-below op-above)
           (equality-constraint-gaps op not-p 0)
         (when (and op-below
                    (not (and below (>= below op-below))))
           (setf below op-below))
         (when (and op-above
                    (not (and above (>= above op-above))))
           (setf above op-above)))))
    (values below above)))

(macrolet ((def (name true-above true-below)
             ;; True if X is above Y by at least TRUE-ABOVE, or Y
             ;; above X by at least TRUE-BELOW, and false if it's
             ;; the other way around by more than that.
             `(defoptimizer (,name equality-constraint) ((x y) node gen)
                (multiple-value-bind (below above) (lvar-gaps x y gen)
                  (cond ((if ,true-above
                             (and above (>= above ,true-above))
                             (and below (>= below ,true-below)))
                         t)
                        ((if ,true-above
                             (and below (> below (- ,true-above)))
                             (and above (> above (- ,true-below))))
                         nil)
                        (t
                         :give-up))))))
  (def > 1 nil)
  (def >= 0 nil)
  (def < nil 1)
  (def <= nil 0))

(defoptimizer (- equality-constraint) ((x y) node gen)
  (when (and (csubtypep (lvar-type x) (specifier-type 'integer))
             (csubtypep (lvar-type y) (specifier-type 'integer)))
    (multiple-value-bind (below above) (lvar-gaps x y gen)
      (when (or below above)
        (derive-node-type node (make-numeric-type 'integer
                                                  above
                                                  (and below (- below)))))))
  :give-up)

(defoptimizer (%check-bound constraint-propagate) ((array dimension index) node gen)
  (add-equality-constraint '< index dimension gen gen nil)
  (let ((var (ok-lvar-lambda-var index gen))
        (type (if (constant-lvar-p dimension)
                  (make-numeric-type 'mod (lvar-value dimension))
                  (specifier-type 'index))))
    (when var
      (list (list 'typep var type nil)))))

(defoptimizer (%check-bound equality-constraint) ((array dimension index) node gen)
  (let ((array-var (ok-lvar-lambda-var array gen)))
    (when (and array-var
               (csubtypep (lvar-type array) (specifier-type 'simple-array))
               (let ((above (nth-value 1 (lvar-gaps (make-vector-length-constraint array-var)
                                                    index gen))))
                 (and above (>= above 1))))
      (reoptimize-node node)
      (setf (combination-info node) 'array-in-bounds-p)))
  :give-up)

(deftransform %check-bound ((array dimension index) (simple-array t t) * :node node)
  (if (or (eq (combination-info node) 'array-in-bounds-p)
          (let ((index (type-approximate-interval (lvar-type index)))
                (dim (type-approximate-interval (lvar-type dimension))))
            (and index dim
                 (interval-< index dim))))
      ;; It's in bounds but it may be of the wrong type
      `(progn (the (and fixnum unsigned-byte) index)
              (values))
      (give-up-ir1-transform)))


(defun vector-constraint-length (vector gen)
  (let (type
        (vector-var (ok-lvar-lambda-var vector gen)))
    (when (and vector-var
               (csubtypep (lvar-type vector) (specifier-type 'simple-array)))
      (block nil
        (do-equality-constraints (y op not-p) (make-vector-length-constraint vector-var) gen
          (let ((constant (and (constant-p y)
                               (constant-value y))))
            (cond ((integerp constant)
                   (case op
                     (eq
                      (unless not-p
                        (setf type (specifier-type `(eql ,constant)))
                        (return)))
                     (>
                      (let ((p (specifier-type (if not-p
                                                   `(integer 0 ,constant)
                                                   `(integer (,constant))))))
                        (setf type
                              (if type
                                  (type-intersection type p)
                                  p))))
                     (<
                      (let ((p (specifier-type (if not-p
                                                   `(integer ,constant)
                                                   `(integer 0 (,constant))))))
                        (setf type
                              (if type
                                  (type-intersection type p)
                                  p))))))
                  (t
                   (when (ctype-p y)
                     (setf type
                           (type-after-comparison op not-p (or type (specifier-type 'index)) y))))))))
      type)))

(defoptimizer (vector-length equality-constraint) ((vector) node gen)
  (let ((type (vector-constraint-length vector gen)))
    (when type
      (when (eq (derive-node-type node type) *empty-type*)
        (pushnew node *blocks-to-terminate*))))
  :give-up)

(deftransform %in-bounds-constraint ((vector length) * * :node node)
  (delay-ir1-transform node :ir1-phases)
  nil)

(defoptimizer (%in-bounds-constraint constraint-propagate) ((vector length) node gen)
  (let ((var (ok-lvar-lambda-var vector gen)))
    (when var
      (add-equality-constraint '>= (make-vector-length-constraint var) length gen gen nil)))
  nil)

(defun lvar-result-constraints (lvar constraints)
  (let ((uses (lvar-uses lvar)))
    (cond ((combination-p uses)
           (binding* ((info (combination-fun-info uses) :exit-if-null)
                      (propagate (fun-info-constraint-propagate-result info)
                                 :exit-if-null))
             (funcall propagate uses constraints)))
          ((proper-list-of-length-p uses 2)
           (let (r)
             ;; Detect MIN/MAX variables.
             (destructuring-bind (ref1 ref2) uses
               (when (and (ref-p ref1) (ref-p ref2))
                 (let ((var1 (ok-ref-lambda-var ref1))
                       (var2 (ok-ref-lambda-var ref2)))
                   (when (and var1 var2
                              (not (lambda-var-sets var1))
                              (not (lambda-var-sets var2)))
                     (labels ((normalize-not (op not)
                                (if not
                                    (case op
                                      (< '>=)
                                      (> '<=))
                                    op))
                              (relations (x y con)
                                (cond ((eq (constraint-x con) x)
                                       (and (eq (constraint-y con) y)
                                            (normalize-not (equality-constraint-operator con)
                                                           (equality-constraint-not-p con))))
                                      ((eq (constraint-y con) x)
                                       (and (eq (constraint-x con) y)
                                            (normalize-not (invert-operator (equality-constraint-operator con))
                                                           (equality-constraint-not-p con)))))))
                       (let ((constraints1 (block-out (node-block ref1)))
                             (constraints2 (block-out (node-block ref2))))
                         (when (and constraints1 constraints2
                                    (not (eq constraints1 :pending-call))
                                    (not (eq constraints2 :pending-call)))
                           (block nil
                             (do-conset-constraints-intersection (con (constraints1
                                                                       (lambda-var-equality-constraints var1)))
                               (let ((op1 (relations var1 var2 con)))
                                 (when op1
                                   (do-conset-constraints-intersection (con (constraints2
                                                                             (lambda-var-equality-constraints var2)))
                                     (let ((op2 (relations var2 var1 con)))
                                       (when op2
                                         (case op1
                                           ((< <=)
                                            (when (memq op2 '(<= <))
                                              (push (list '<= var1) r)
                                              (push (list '<= var2) r)
                                              (return)))
                                           ((> >=)
                                            (when (memq op2 '(> >=))
                                              (push (list '>= var1) r)
                                              (push (list '>= var2) r)
                                              (return))))))))))))))))

                 r)))))))

(defun add-var-result-constraints (var lvar constraints &optional (target constraints))
  (loop for (operator second min-amount max-amount) in (lvar-result-constraints lvar constraints)
        do
        (add-equality-constraint operator var second constraints target nil min-amount max-amount))
  (when (lambda-var-p var)
    (let ((vector-length (vector-length-var-p lvar constraints t)))
      (when vector-length
        (add-equality-constraint 'eq var vector-length constraints target nil)))))

(defun add-mv-let-result-constraints (vars lvars constraints &optional (target constraints))
  (when (= (length lvars) 1)
    (loop for (nth-value operator second min-amount max-amount) in (nth-value 1 (lvar-result-constraints (car lvars) constraints))
          do (add-equality-constraint operator (elt vars nth-value) second constraints target nil min-amount max-amount))))

;;; Need a separate function because a set clears the constraints of the var
(defun add-set-constraints (var lvar constraints)
  (let (gen)
    (loop for (operator second min-amount max-amount) in (lvar-result-constraints lvar constraints)
          do
          (if (or (vector-length-constraint-p second)
                  (ctype-p second))
              (conset-add-equality-constraint (or gen
                                                  (setf gen (make-conset)))
                                              operator var second nil min-amount)
              (let ((y (cond ((lambda-var-p second)
                              second)
                             (t
                              (ok-lvar-lambda-var second constraints)))))
                (when y
                  (do-eql-vars (eql-y (y constraints))
                    (when (eq eql-y var)
                      (do-equality-constraints (in-y in-op in-not-p in-amount) var constraints
                        (unless (eq in-y var)
                          (multiple-value-bind (inherit inherit-amount)
                              (inherit-equality-p operator in-op in-not-p min-amount max-amount in-amount)
                            (when (and inherit
                                       (not (and (ctype-p in-y) ;; don't perform type arithmetic here
                                                 inherit-amount
                                                 (/= inherit-amount 0))))
                              (conset-add-equality-constraint (or gen
                                                                  (setf gen (make-conset)))
                                                              inherit var in-y nil
                                                              inherit-amount)))))))))))
    gen))

(defoptimizer (- constraint-propagate-result) ((a b) node)
  (when (csubtypep (lvar-type a) (specifier-type 'integer))
    (cond ((csubtypep (lvar-type b) (specifier-type '(integer 0)))
           (let ((interval (type-approximate-interval (lvar-type b))))
             (when interval
               (let ((low (interval-low interval)))
                 (list (if (> low 0)
                           (list '< a low (interval-high interval))
                           (list '<= a)))))))
          ((csubtypep (lvar-type b) (specifier-type '(integer * -1)))
           (let ((interval (type-approximate-interval (lvar-type b))))
             (when interval
               (let* ((interval (interval-neg interval))
                      (low (interval-low interval)))
                 (list (if (> low 0)
                           (list '> a low (interval-high interval))
                           (list '>= a))))))))))

(defoptimizer (+ constraint-propagate-result) ((x y) node)
  (let (r)
    (flet ((try (a b)
             (when (csubtypep (lvar-type a) (specifier-type 'integer))
               (cond ((csubtypep (lvar-type b) (specifier-type '(integer 0)))
                      (let ((interval (type-approximate-interval (lvar-type b))))
                        (when interval
                          (let ((low (interval-low interval)))
                            (push (if (> low 0)
                                      (list '> a low (interval-high interval))
                                      (list '>= a))
                                  r)))))
                     ((csubtypep (lvar-type b) (specifier-type '(integer * -1)))
                      (let ((interval (type-approximate-interval (lvar-type b))))
                        (when interval
                          (let* ((interval (interval-neg interval))
                                 (low (interval-low interval)))
                            (push
                             (if (> low 0)
                                 (list '< a low (interval-high interval))
                                 (list '<= a))
                             r)))))))))
      (try x y)
      (try y x))
    r))

;;; (ash x -y) <= x
(defoptimizer (ash constraint-propagate-result) ((x y) node)
  (cond ((and (csubtypep (lvar-type x) (specifier-type '(integer 1)))
              (csubtypep (lvar-type y) (specifier-type '(integer * -1))))
         (list (list '< x)))
        ((and (csubtypep (lvar-type x) (specifier-type '(integer 0)))
              (csubtypep (lvar-type y) (specifier-type '(integer * 0))))
         (list (list '<= x)))))

;;; (/ positive-x positive-y) <= positive-x
(defun div-constraints (x y)
  (when (csubtypep (lvar-type y) (specifier-type 'rational))
    (cond ((and (csubtypep (lvar-type x) (specifier-type '(integer 1)))
                (csubtypep (lvar-type y) (specifier-type '(integer (1)))))
           (list (list '< x)))
          ((and (csubtypep (lvar-type x) (specifier-type '(integer 0)))
                (csubtypep (lvar-type y) (specifier-type '(integer 0))))
           (list (list '<= x))))))

(defoptimizer (truncate constraint-propagate-result) ((x y) node)
  (div-constraints x y))

(defoptimizer (/ constraint-propagate-result) ((x y) node)
  (div-constraints x y))

(defoptimizer (allocate-vector constraint-propagate-result) ((#+ubsan poisoned type length words) node)
  (list (list 'vector-length length)))

(defoptimizer (%make-array constraint-propagate-result) ((length &rest args) node)
  (when (csubtypep (lvar-type length) (specifier-type 'integer))
    (list (list 'vector-length length))))

(defoptimizer (make-sequence constraint-propagate-result) ((type length &rest args) node)
  (list (list 'vector-length length)))

(defoptimizers constraint-propagate-result (remove delete remove-if delete-if remove-if-not delete-if-not
                                            copy-remove copy-remove-if-not copy-remove-if)
    ((x sequence &rest args &key from-end test test-not start end count key) node gen)
  (let (c)
    (let ((var (ok-lvar-lambda-var sequence gen)))
      (when var
        (push (list 'vector-length<= (make-vector-length-constraint var)) c)))
    (let ((length (vector-length-type (lvar-type sequence))))
      (when length
       (push (list 'vector-length<= length)
             c)))
    c))

(defoptimizer (random constraint-propagate-result) ((num &optional state) node)
  (list (list '< num)))

(defun subseq-bounds (sequence start end gen)
  (let* ((null-p (types-equal-or-intersect (lvar-type end) (specifier-type 'null)))
         (end (if null-p
                  (type-union (type-intersection (or (vector-length-type (lvar-type sequence))
                                                     *universal-type*)
                                                 (or (vector-constraint-length sequence gen)
                                                     *universal-type*))
                              (type-intersection (lvar-type end) (specifier-type 'integer)))
                  (lvar-type end)))
         (int-s (type-approximate-interval (lvar-type start)))
         (int-e (type-approximate-interval end)))
    (if (and int-s int-e)
        (let* ((length (interval-sub int-e int-s))
               (l (interval-low length))
               (h (interval-high length)))
          (values (if (typep l 'unsigned-byte)
                      l
                      0)
                  h))
        (values 0 nil))))

(defoptimizer (vector-subseq constraint-propagate-result) ((sequence start end) node gen)
  (let (c
        (null-p (types-equal-or-intersect (lvar-type end) (specifier-type 'null))))
    (when (eql (lvar-type start) (specifier-type '(eql 0)))
      (if null-p
          (when (eql (lvar-type end) (specifier-type 'null))
            (let ((seq-var (ok-lvar-lambda-var sequence gen)))
              (when seq-var
                (push (list 'vector-length (make-vector-length-constraint seq-var)) c))))
          (push (list 'vector-length end) c)))
    (multiple-value-bind (l h) (subseq-bounds sequence start end gen)
      (when (or h
                (> l 0))
        (push (list 'vector-length (make-numeric-type 'integer l h))
              c)))
    c))

(defun concatenate-constraints (args gen &optional subseq)
  (let ((min-sum 0)
        (max t)
        (max-sum 0)
        r)
    (loop while args
          do (let ((arg (pop args)))
               (cond ((and subseq
                           (constant-lvar-p arg)
                           (eq (lvar-value arg) 'sb-impl::%subseq))
                      (multiple-value-bind (l h) (subseq-bounds (pop args) (pop args)
                                                                (pop args) gen)
                        (incf min-sum l)
                        (if h
                            (incf max-sum h)
                            (setf max nil))))
                     ((and subseq
                           (constant-lvar-p arg)
                           (eq (lvar-value arg) 'sb-impl::%splice))
                      (let ((n (lvar-value (pop args))))
                        (incf min-sum n)
                        (incf max-sum n)
                        (loop repeat n
                              do (pop args))))
                     ((and subseq
                           (constant-lvar-p arg)
                           (eq (lvar-value arg) 'sb-impl::%repeat))
                      (let* ((length (pop args))
                             (int (type-approximate-interval (lvar-type length))))
                        (cond (int
                               (incf min-sum (or (interval-low int) 0))
                               (if (interval-high int)
                                   (incf max-sum (interval-high int))
                                   (setf max nil)))
                              (t
                               (setf max nil))))
                      (pop args))
                     (t
                      (let ((int (type-approximate-interval (type-intersection (or (vector-length-type (lvar-type arg))
                                                                                   *universal-type*)
                                                                               (or (vector-constraint-length arg gen)
                                                                                   *universal-type*)))))
                        (cond (int
                               (incf min-sum (or (interval-low int) 0))
                               (if (interval-high int)
                                   (incf max-sum (interval-high int))
                                   (setf max nil)))
                              (t
                               (setf max nil))))))))
    (when (plusp min-sum)
      (push (list 'vector-length>= (make-numeric-type 'eql min-sum))
            r))
    (when (and max
               (plusp max-sum))
      (push (list 'vector-length<= (make-numeric-type 'eql max-sum))
            r))
    r))

(defoptimizers constraint-propagate-result
    (%concatenate-to-simple-vector %concatenate-to-string %concatenate-to-base-string)
    ((&rest seqs) node gen)
  (concatenate-constraints seqs gen))

(defoptimizers constraint-propagate-result
    (%concatenate-to-vector)
    ((widetag &rest seqs) node gen)
  (concatenate-constraints seqs gen))

(defoptimizers constraint-propagate-result
    (%concatenate-to-string-subseq %concatenate-to-base-string-subseq %concatenate-to-simple-vector-subseq)
    ((&rest seqs) node gen)
  (concatenate-constraints seqs gen t))

(defoptimizers constraint-propagate-result
    (%concatenate-to-vector-subseq)
    ((type &rest seqs) node gen)
  (concatenate-constraints seqs gen t))

(defoptimizer (read-sequence constraint-propagate-result) ((seq stream &key start end) node gen)
  (let ((var (ok-lvar-lambda-var seq gen)))
    (when var
      (list (list '<= (make-vector-length-constraint var))))))

(defoptimizer (floor constraint-propagate-result) ((x y) node)
  (when (and (node-subtypep node rational
                            :asserted t
                            :nth-value 1)
             (lvar-subtypep y (real 0)))
    (values nil
            (list (list 1 '< y)))))

(defoptimizers constraint-propagate-if (car cdr) ((list))
  (values list (specifier-type 'cons) nil nil t))

(defun find-position-item-type (sequence key test &optional test-not)
  (let ((type *universal-type*))
    (flet ((fun-accepts-type (fun-lvar argument)
             (when fun-lvar
               (let ((fun-type (lvar-fun-type fun-lvar t t)))
                 (when (fun-type-p fun-type)
                   (let ((arg (nth argument (fun-type-n-arg-types (1+ argument) fun-type))))
                     (when arg
                       (setf type
                             (type-intersection type arg)))))))))
      (fun-accepts-type test 0)
      (fun-accepts-type test-not 0)
      (when (and (or (not test)
                     (lvar-fun-is test '(eq eql)))
                 (not test-not))
        (setf type
              (type-intersection type (sequence-element-type sequence key)))))
    type))

(defun sequence-type-from-item (item-type)
  (if (or (not item-type)
          (types-equal-or-intersect item-type (specifier-type '(or number character))))
      (specifier-type '(not null))
      (specifier-type '(and (not null) (or (not array) (vector t))))))

(defoptimizer (%find-position constraint-propagate-if) ((item sequence from-end start end key test) node gen nth-value)
  (let ((type (find-position-item-type sequence key test)))
    (values nil nil
            (list (list 'typep item (if (and (= nth-value 0)
                                             (lvar-fun-is key '(identity))
                                             (lvar-fun-is test '(eq eql equal equalp)))
                                        (type-intersection type (specifier-type '(not null)))
                                        type))
                  (list 'typep sequence
                        (sequence-type-from-item (single-value-type (node-derived-type node))))
                  (let ((var (ok-lvar-lambda-var sequence gen)))
                    (when var
                      (list 'equality '> (make-vector-length-constraint var) (specifier-type '(eql 0)))))))))

(defoptimizers constraint-propagate-if (position) ((item sequence &key key test test-not &allow-other-keys) node gen)
  (values nil nil (list (list 'typep item (find-position-item-type sequence key test test-not))
                        (list 'typep sequence
                              (sequence-type-from-item (find-derive-type item sequence key test nil nil nil test-not)))
                        (let ((var (ok-lvar-lambda-var sequence gen)))
                          (when var
                            (list 'equality '> (make-vector-length-constraint var) (specifier-type '(eql 0))))))))

(defoptimizers constraint-propagate-if (find) ((item sequence &key key test test-not &allow-other-keys) node gen)
  (let ((type (find-position-item-type sequence key test test-not)))
    (values nil nil (list (list 'typep item
                                (if (and (not key)
                                         (not test-not)
                                         (or (not test)
                                             (lvar-fun-is test '(eq eql equal equalp))))
                                    (type-intersection type (specifier-type '(not null)))
                                    type))
                          (list 'typep sequence
                                (sequence-type-from-item (single-value-type (node-derived-type node))))
                          (let ((var (ok-lvar-lambda-var sequence gen)))
                            (when var
                              (list 'equality '> (make-vector-length-constraint var) (specifier-type '(eql 0)))))))))

(defoptimizers constraint-propagate-if (%member %member-eq %member-if %member-if-not) ((x list))
  (values list (specifier-type 'cons) nil nil t))

(defoptimizers constraint-propagate-if
    (%member-key %member-key-eq) ((item list key))
  (values nil nil (list (list 'typep list (specifier-type 'cons))
                        (list 'typep item (find-position-item-type list key nil)))))

(defoptimizers constraint-propagate-if
    (%member-test %member-test-not) ((item list test))
  (values nil nil (list (list 'typep list (specifier-type 'cons))
                        (list 'typep item (find-position-item-type list nil test)))))

(defoptimizers constraint-propagate-if
    (%member-if-key %member-if-not-key) ((x list test))
  (values list (specifier-type 'cons) nil nil t))

(defoptimizers constraint-propagate-if (%member-key-test-not) ((item list key test))
  (values nil nil (list (list 'typep list (specifier-type 'cons))
                        (list 'typep item (find-position-item-type list key nil test)))))

(defoptimizers constraint-propagate-if (%member-key-test) ((item list key test))
  (values nil nil (list (list 'typep list (specifier-type 'cons))
                        (list 'typep item (find-position-item-type list key test)))))

(defun equal-length-constraints (x y gen)
  (let ((x-var (ok-lvar-lambda-var x gen))
        (y-var (ok-lvar-lambda-var y gen))
        constraints)
    (when (and x-var y-var)
      (push (list 'equality 'eq (make-vector-length-constraint x-var)
             (make-vector-length-constraint y-var))
            constraints))
    (flet ((lvar-type (var lvar)
             (when var
               (let ((type (lvar-type lvar)))
                 (when (csubtypep type (specifier-type 'vector))
                   (let ((type (vector-length-type type)))
                     (when type
                       (push (list 'equality 'eq (make-vector-length-constraint var) type) constraints))))))))
      (lvar-type x-var y)
      (lvar-type y-var x))
    constraints))

(defun equality-length-constraints (op x y gen)
  (let ((x-var (ok-lvar-lambda-var x gen))
        (y-var (ok-lvar-lambda-var y gen))
        constraints)
    (when (and x-var y-var)
      (push (list 'equality op (make-vector-length-constraint x-var)
                  (make-vector-length-constraint y-var))
            constraints))
    (flet ((lvar-type (op var lvar)
             (when var
               (let ((type (lvar-type lvar)))
                 (when (csubtypep type (specifier-type 'vector))
                   (let ((type (vector-length-type type)))
                     (when type
                       (push (list 'equality op (make-vector-length-constraint var) type) constraints))))))))
      (lvar-type op x-var y)
      (lvar-type (invert-operator op) y-var x))
    constraints))

(defun equal/p-constraints (type-fun x y gen)
  (declare (function type-fun))
  (let ((x-type (funcall type-fun (lvar-type x)))
        (y-type (funcall type-fun (lvar-type y))))
    (let ((intersection (type-for-constraints-p (type-intersection x-type y-type))))
      (unless (or (not intersection)
                  (eq intersection *empty-type*)
                  (eq intersection *universal-type*))
        (let (constraints)
          (push (list 'typep x intersection) constraints)
          (push (list 'typep y intersection) constraints)
          (setf constraints (nconc constraints
                                   (equal-length-constraints x y gen)))
          constraints)))))

(defoptimizers constraint-propagate-if (equal char=) ((x y) node gen)
  (values nil nil (equal/p-constraints #'equal-type x y gen)))

(defoptimizers constraint-propagate-if (bit-vector-= sb-impl::array-equalp) ((x y) node gen)
  (values nil nil (equal/p-constraints #'equalp-type x y gen)))

(defoptimizers constraint-propagate-if (equalp) ((x y) node gen)
  (let ((then (equal/p-constraints #'equalp-type x y gen))
        else)
    (flet ((try (x-type y)
             (when (csubtypep x-type (specifier-type 'number))
               (push (list '= y x-type) then)
               (push (list '= y x-type t) else))))
      (try (lvar-type x) y)
      (try (lvar-type y) x))
    (values nil nil then else)))

(defun character-set-range (lvar)
  (if (constant-lvar-p lvar)
      (let ((code (char-code (lvar-value lvar))))
        (values code code))
      (let ((type (lvar-type lvar)))
        (if (typep type 'character-set-type)
            (loop for (lo . hi) in (character-set-type-pairs type)
                  minimize lo into min
                  maximize hi into max
                  finally (return (values min max)))
            (values 0 (1- char-code-limit))))))

(defun char<-constraints (char1 char2)
  (multiple-value-bind (min2 max2) (character-set-range char2)
    (values (list 'typep char1 (if (zerop max2)
                                   *empty-type*
                                   (specifier-type `(character-set ((0 . ,(1- max2)))))))
            (list 'typep char1 (specifier-type `(character-set ((,min2 . #.(1- char-code-limit)))))))))

(defun char>-constraints (char1 char2)
  (multiple-value-bind (min2 max2) (character-set-range char2)
    (values (list 'typep char1 (if (= min2 (1- char-code-limit))
                                   *empty-type*
                                   (specifier-type `(character-set ((,(1+ min2) . #.(1- char-code-limit)))))))
            (list 'typep char1 (specifier-type `(character-set ((0 . ,max2))))))))

(defoptimizer (char< constraint-propagate-if)
    ((char1 char2))
  (multiple-value-bind (if1 then1)
      (char<-constraints char1 char2)
    (multiple-value-bind (if2 then2)
        (char>-constraints char2 char1)
      (values nil nil (list if1 if2) (list then1 then2)))))

(defoptimizer (char> constraint-propagate-if)
    ((char1 char2))
  (multiple-value-bind (if1 then1)
      (char>-constraints char1 char2)
    (multiple-value-bind (if2 then2)
        (char<-constraints char2 char1)
      (values nil nil (list if1 if2) (list then1 then2)))))

(defun sequence-min-length (sequence start end)
  (let* ((length (nth-value 1 (sequence-lvar-dimensions sequence)))
         (start-int (and start
                         (type-approximate-interval (lvar-type start))))
         (end-int (and end
                       (type-approximate-interval (lvar-type end))))
         (start (if start
                    (and start-int
                         (interval-high start-int))
                    0))
         (end (if (or (not end)
                      (eq (lvar-type end) (specifier-type 'null)))
                  length
                  (and end-int
                       (interval-low end-int)))))
    (when (and start end)
      (- end start))))

(defoptimizers constraint-propagate-if (string=* #+sb-unicode simple-character-string= simple-base-string=)
    ((string1 string2 start1 end1 start2 end2) node gen)
  (let ((min1 (sequence-min-length string1 start1 end1))
        (min2 (sequence-min-length string2 start2 end2))
        constraints)
    (when (and min1
               (> min1 1))
      (push (list 'typep string2 (specifier-type '(not character))) constraints))
    (when (and min2
               (> min2 1))
      (push (list 'typep string1 (specifier-type '(not character))) constraints))
    (when (and (eql (lvar-type start1) (specifier-type '(eql 0)))
               (eql (lvar-type start2) (specifier-type '(eql 0)))
               (eql (lvar-type end1) (specifier-type 'null))
               (eql (lvar-type end2) (specifier-type 'null)))
     (setf constraints (nconc constraints
                              (equal-length-constraints string1 string2 gen))))
    (values nil nil constraints)))

(defoptimizer (string-equal constraint-propagate-if) ((string1 string2 &key start1 end1 start2 end2) node gen)
  (let ((min1 (sequence-min-length string1 start1 end1))
        (min2 (sequence-min-length string2 start2 end2))
        constraints)
    (when (and min1
               (> min1 1))
      (push (list 'typep string2 (specifier-type '(not character))) constraints))
    (when (and min2
               (> min2 1))
      (push (list 'typep string1 (specifier-type '(not character))) constraints))
    (unless (or start1 start2 end1 end2)
      (setf constraints (nconc constraints
                               (equal-length-constraints string1 string2 gen))))
    (values nil nil constraints)))

(defoptimizer (search constraint-propagate-if) ((sub-sequence1 main-sequence2
                                                               &key from-end test test-not key start1 start2 end1 end2)
                                                node gen)
  (let (constraints)
    (unless (or start1 start2 end1 end2)
      (setf constraints (equality-length-constraints '<= sub-sequence1 main-sequence2 gen)))
    (values nil nil constraints)))

(defoptimizer (%other-pointer-p constraint-propagate-if) ((x))
  (values x (specifier-type 'other-pointer)))

(defoptimizer (array-rank= constraint-propagate-if) ((x n))
  (values x (specifier-type `(array * ,(lvar-value n)))))

(defoptimizer (array-dimensions-equal constraint-propagate-if) ((array1 array2))
  (let* ((array1-type (lvar-conservative-type array1))
         (array2-type (lvar-conservative-type array2))
         (dims1 (array-type-dimensions-or-give-up array1-type nil))
         (dims2 (array-type-dimensions-or-give-up array2-type nil)))
    (flet ((try (dims1 dims2)
             (when (consp dims1)
               (let* ((new-dims (if (consp dims2)
                                    (loop for dim1 in dims1
                                          for dim2 in dims2
                                          collect (if (eq dim1 '*)
                                                      dim2
                                                      dim1))
                                    dims1))
                      (new (make-array-type (if (or (conservative-array-type-complexp array1-type)
                                                    (conservative-array-type-complexp array2-type))
                                                (make-list (length new-dims) :initial-element '*)
                                                new-dims)
                                            :element-type *wild-type*)))
                 (list (list 'typep array1 new)
                       (list 'typep array2 new))))))
      (values nil nil (or (try dims1 dims2)
                          (try dims2 dims1))))))

(defoptimizer (array-dimensions-equal-list constraint-propagate-if) ((array1 list))
  (when (constant-lvar-p list)
    (let ((dims2 (lvar-value list)))
      (when (and (proper-list-p dims2)
                 (every #'integerp dims2))
        (let* ((array1-type (lvar-conservative-type array1))
               (new (make-array-type (if (conservative-array-type-complexp array1-type)
                                         (make-list (length dims2) :initial-element '*)
                                         dims2)
                                     :element-type *wild-type*)))
          (values array1 new nil nil t))))))

(defoptimizer (array-dimension constraint-propagate) ((array axis) node gen)
  (unless (types-equal-or-intersect (lvar-type axis) (specifier-type '(eql 0)))
    (let ((var (ok-lvar-lambda-var array gen)))
      (when var
        (list (list 'typep var
                    (specifier-type '(and array (not vector)))
                    nil))))))

;;; (setf (aref x i) 'y) => x can only be a T vector
(defoptimizers constraint-propagate
    (hairy-data-vector-set hairy-data-vector-set/check-bounds)
    ((vector index value) node gen)
  (let ((var (ok-lvar-lambda-var vector gen)))
    (when var
      (unless (lvar-intersectp value (or number character))
        (list (list 'typep var (specifier-type '(array t)) nil))))))

(defoptimizer (vector-fill constraint-propagate) ((vector item start end) node gen)
  (let ((item-var (ok-lvar-lambda-var item gen))
        (vector-var (ok-lvar-lambda-var vector gen))
        constraints)
    (when item-var
      (let ((et (type-array-element-type (lvar-type vector))))
        (unless (or (eq et *universal-type*)
                    (eq et *wild-type*))
          (push (list 'typep item-var et nil) constraints))))
    (when vector-var
      (unless (lvar-intersectp item (or number character))
        (push (list 'typep vector-var (specifier-type '(vector t)) nil) constraints)))
    constraints))

(defoptimizer (fill constraint-propagate) ((sequence item &key &allow-other-keys) node gen)
  (let ((sequence-var (ok-lvar-lambda-var sequence gen)))
    (when sequence-var
      (unless (lvar-intersectp item (or number character))
        (list (list 'typep sequence-var (specifier-type '(or list (vector t))) nil))))))
