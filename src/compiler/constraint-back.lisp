;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

(defun constraint-propagate-back (lvar kind constraint gen consequent alternative)
  (flet ((try (kind lvar constraint)
           (multiple-value-bind (node nth-value) (mv-principal-lvar-ref-use lvar)
             (when (combination-p node)
               (binding* ((info (combination-fun-info node) :exit-if-null)
                          (propagate (fun-info-constraint-propagate-back info)
                                     :exit-if-null))
                 (funcall propagate node nth-value kind constraint gen consequent alternative)
                 t)))))
    (or (try kind lvar constraint)
        (when (and (lvar-p constraint)
                   (memq kind '(eq < >)))
          (try (invert-operator kind) constraint lvar)))))

(defun add-back-constraint (gen kind x y target &optional not-p)
  (when x
    (let ((var (if (lambda-var-p x)
                   x
                   (ok-lvar-lambda-var x gen))))
      (if var
          (conset-add-constraint-to-eql gen kind var y not-p target)
          (constraint-propagate-back x kind y gen target not-p)))))

(defun numeric-contagion-constraint-back (x y gen constraint consequent alternative &key
                                                                                      complex-p
                                                                                      integer
                                                                                      same-leaf-not-complex
                                                                                      (x-type (lvar-type x))
                                                                                      (y-type (lvar-type y)))
  (flet ((add (lvar type)
           (add-back-constraint gen 'typep lvar type consequent))
         (add-alt (lvar type)
           (add-back-constraint gen 'typep lvar type alternative)))
    (let ((real-type (if complex-p
                         ;; (* 0 complex-rational) => rational
                         ;; (/ 0 complex-rational) => 0
                         (specifier-type '(and real (not (eql 0))))
                         (specifier-type 'real))))
      (cond ((csubtypep constraint (specifier-type 'rational))
             (when (and alternative
                        x-type)
               (cond ((and integer
                           (eq constraint (specifier-type 'integer)))
                      (cond ((csubtypep x-type (specifier-type 'integer))
                             (add-alt y (specifier-type '(not integer))))
                            ((csubtypep y-type (specifier-type 'integer))
                             (add-alt x (specifier-type '(not integer))))))
                     ((eq constraint (specifier-type 'rational))
                      (cond ((csubtypep x-type (specifier-type 'rational))
                             (add-alt y (specifier-type '(not rational))))
                            ((csubtypep y-type (specifier-type 'rational))
                             (add-alt x (specifier-type '(not rational))))))))
             (cond ((not consequent))
                   ((or (and x-type
                             (csubtypep x-type real-type))
                        (csubtypep y-type real-type)
                        (and x
                             same-leaf-not-complex
                             (same-leaf-ref-p x y)))
                    (add x (specifier-type 'rational))
                    (add y (specifier-type 'rational)))
                   (t
                    (add x (specifier-type '(or rational (complex rational))))
                    (add y (specifier-type '(or rational (complex rational)))))))
            ((and (csubtypep constraint (specifier-type 'double-float))
                  (cond ((not x)
                         (add y (specifier-type 'double-float))
                         t)
                        (t
                         (when (and alternative
                                    (eq constraint (specifier-type 'double-float)))
                           (let ((x-real (csubtypep x-type (specifier-type 'real)))
                                 (y-real (csubtypep y-type (specifier-type 'real))))
                             (cond ((and x-real y-real)
                                    (add-alt x (specifier-type '(not double-float)))
                                    (add-alt y (specifier-type '(not double-float))))
                                   ((csubtypep x-type (specifier-type 'double-float))
                                    (add-alt y (specifier-type 'complex)))
                                   ((csubtypep y-type (specifier-type 'double-float))
                                    (add-alt x (specifier-type 'complex)))
                                   (x-real
                                    (add-alt y (specifier-type '(not double-float))))
                                   (y-real
                                    (add-alt x (specifier-type '(not double-float)))))))
                         (let ((x-double (types-equal-or-intersect x-type (specifier-type 'double-float)))
                               (y-double (types-equal-or-intersect y-type (specifier-type 'double-float))))
                           (or (when (and x-double
                                          (not y-double)
                                          (not (csubtypep x-type (specifier-type 'double-float))))
                                 (add x (specifier-type 'double-float))
                                 t)
                               (when (and y-double
                                          (not x-double)
                                          (not (csubtypep y-type (specifier-type 'double-float))))
                                 (add y (specifier-type 'double-float))
                                 t)
                               (when (and same-leaf-not-complex
                                          (same-leaf-ref-p x y))
                                 (add x (specifier-type 'double-float))
                                 t)))))))
            ((and (csubtypep constraint (specifier-type 'single-float))
                  (cond ((not x)
                         (add y (specifier-type 'single-float))
                         t)
                        ((and same-leaf-not-complex
                              (same-leaf-ref-p x y))
                         (add x (specifier-type 'single-float)))
                        (t
                         (when (and alternative
                                    (eq constraint (specifier-type 'single-float)))
                           (cond ((csubtypep x-type (specifier-type 'single-float))
                                  (add-alt y (specifier-type '(not (or single-float rational)))))
                                 ((csubtypep y-type (specifier-type 'single-float))
                                  (add-alt x (specifier-type '(not (or single-float rational)))))
                                 ((csubtypep x-type (specifier-type 'rational))
                                  (add-alt y (specifier-type '(not single-float))))
                                 ((csubtypep y-type (specifier-type 'rational))
                                  (add-alt x (specifier-type '(not single-float))))))
                         (let ((x-double (types-equal-or-intersect x-type (specifier-type 'double-float)))
                               (y-double (types-equal-or-intersect y-type (specifier-type 'double-float))))
                           (when x-double
                             (add x (specifier-type '(not double-float))))
                           (when y-double
                             (add y (specifier-type '(not double-float))))
                           nil)))))
            ((and (csubtypep constraint (specifier-type 'float))
                  (progn
                    (when (and alternative
                               x
                               (eq constraint (specifier-type 'float)))
                      (cond ((csubtypep x-type (specifier-type 'float))
                             (add-alt y (specifier-type '(not real))))
                            ((csubtypep y-type (specifier-type 'float))
                             (add-alt x (specifier-type '(not real))))
                            ((csubtypep x-type (specifier-type 'rational))
                             (add-alt y (specifier-type '(not float))))
                            ((csubtypep y-type (specifier-type 'rational))
                             (add-alt x (specifier-type '(not float))))))
                    (cond
                      ((or
                        (not x)
                        (and same-leaf-not-complex
                             (same-leaf-ref-p x y))
                        (not (types-equal-or-intersect x-type (specifier-type 'float))))
                       (add y (specifier-type 'float))
                       t)
                      ((not (types-equal-or-intersect y-type (specifier-type 'float)))
                       (add x (specifier-type 'float))
                       t)))))
            ((and (not x)
                  (csubtypep constraint (specifier-type 'complex)))
             (add y (specifier-type 'complex)))
            ((and x-type
                  (csubtypep constraint (specifier-type 'real)))
             (let ((x-realp (csubtypep x-type real-type))
                   (y-realp (csubtypep y-type real-type)))
               (when (and alternative
                          (eq constraint (specifier-type 'real)))
                 (cond (x-realp
                        (add-alt y (specifier-type '(not real))))
                       (y-realp
                        (add-alt x (specifier-type '(not real))))))
               (cond ((and x-realp
                           (not y-realp))
                      (add y (specifier-type 'real)))
                     ((and y-realp
                           (not x-realp))
                      (add x (specifier-type 'real)))
                     ((and (not x-realp)
                           x
                           same-leaf-not-complex
                           (same-leaf-ref-p x y))
                      (add x (specifier-type 'real))))))))))

(defoptimizer (+ constraint-propagate-back) ((x y) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value))
  (case kind
    (typep
     ;; (integerp (+ integer y)) means Y is an integer too.
     ;; (integerp (+ y-real x-real)) means X and Y are rational.
     (flet ((add (lvar type)
              (add-back-constraint gen 'typep lvar type consequent)))
       (cond ((and (csubtypep constraint (specifier-type 'integer))
                   (let ((x-integerp (csubtypep (lvar-type x) (specifier-type 'integer)))
                         (y-integerp (csubtypep (lvar-type y) (specifier-type 'integer))))
                     (flet ((int (c-interval x y)
                              (let* ((y-interval (type-approximate-interval (lvar-type y) t))
                                     (int (and c-interval y-interval
                                               (interval-sub c-interval y-interval))))
                                (add x (interval-to-type int 'integer)))))
                       (when (or y-integerp x-integerp)
                         (let ((interval (type-approximate-interval constraint t)))
                           (int interval y x)
                           (int interval x y))
                         t))))
              (numeric-contagion-constraint-back x y gen constraint nil alternative :integer t
                                                                                    :same-leaf-not-complex t))
             (t
              (numeric-contagion-constraint-back x y gen constraint consequent alternative
                                                 :integer t
                                                 :same-leaf-not-complex t)))))
    (<
     (when (and (lvar-subtypep x (integer 0))
                (lvar-subtypep y (integer 0)))
       (add-if-constraint '< x constraint gen consequent)
       (add-if-constraint '< y constraint gen consequent)))))

(defun -constraint-propagate-back (x y x-type y-type kind constraint gen consequent alternative)
  (case kind
    (typep
     (flet ((add (lvar type)
              (add-back-constraint gen 'typep lvar type consequent)))
       (cond ((and (csubtypep constraint (specifier-type 'integer))
                   (let ((x-integerp (csubtypep x-type (specifier-type 'integer)))
                         (y-integerp (csubtypep y-type (specifier-type 'integer))))
                     (when (or y-integerp x-integerp)
                       (let ((c-interval (type-approximate-interval constraint t)))
                         (let* ((y-interval (type-approximate-interval y-type t))
                                (int (and c-interval
                                          y-interval
                                          (interval-add c-interval y-interval))))
                           (add x (interval-to-type int 'integer)))
                         (let* ((x-interval (type-approximate-interval x-type t))
                                (int (and c-interval
                                          x-interval
                                          (interval-sub x-interval c-interval))))
                           (add y (interval-to-type int 'integer))))
                       t)))
              (numeric-contagion-constraint-back x y gen constraint nil alternative
                                                 :x-type x-type :y-type y-type
                                                 :integer t))
             (t
              (numeric-contagion-constraint-back x y gen constraint consequent alternative
                                                 :x-type x-type :y-type y-type
                                                 :integer t)))))))

(defoptimizer (- constraint-propagate-back) ((x y) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value))
  (-constraint-propagate-back x y (lvar-type x) (lvar-type y) kind constraint gen consequent alternative))

(defoptimizer (* constraint-propagate-back) ((x y) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value))
  (case kind
    (typep
     (flet ((add (lvar type)
              (add-back-constraint gen 'typep lvar type consequent)))
       (let ((complex-p (or (lvar-intersectp x complex)
                            (lvar-intersectp y complex))))
         (cond ((and
                 (csubtypep constraint (specifier-type 'integer))
                 (let* ((rational-type (if complex-p
                                           (specifier-type '(and rational (not (eql 0))))
                                           (specifier-type 'rational)))
                        (x-rationalp (csubtypep (lvar-type x) rational-type))
                        (y-rationalp (csubtypep (lvar-type y) rational-type)))
                   (flet ((int (c-interval x y)
                            (let* ((y-interval (type-approximate-interval (lvar-type y) 'rational))
                                   (int (and c-interval
                                             y-interval
                                             (interval-div c-interval y-interval))))
                              (add x (specifier-type (if int
                                                         `(rational ,(or (interval-low int) '*)
                                                                    ,(or (interval-high int) '*))
                                                         'rational))))))
                     (cond ((or y-rationalp x-rationalp)
                            (let ((interval (type-approximate-interval constraint t))
                                  (x-zerop (types-equal-or-intersect (lvar-type x) (specifier-type '(eql 0))))
                                  (y-zerop (types-equal-or-intersect (lvar-type y) (specifier-type '(eql 0)))))
                              (cond ((not interval)
                                     nil)
                                    ((and (interval-contains-p 0 interval)
                                          (or x-zerop y-zerop))
                                     ;; If one is not zero the other must include a zero
                                     (if x-zerop
                                         (add y (specifier-type 'rational))
                                         (int interval y x))
                                     (if y-zerop
                                         (add x (specifier-type 'rational))
                                         (int interval x y))
                                     t)
                                    (t
                                     (int interval y x)
                                     (int interval x y)
                                     t))))
                           ((same-leaf-ref-p x y)
                            (add x (if (csubtypep constraint (specifier-type 'unsigned-byte))
                                       (specifier-type 'integer)
                                       (specifier-type '(or integer (complex rational))))))))))
                (numeric-contagion-constraint-back x y gen constraint nil alternative :integer t))
               (t
                (numeric-contagion-constraint-back x y gen constraint consequent alternative :complex-p complex-p
                                                                                             :integer t))))))))

(defoptimizer (/ constraint-propagate-back) ((x y) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value))
  (case kind
    (typep
     (numeric-contagion-constraint-back x y gen constraint consequent alternative
                                        :complex-p (lvar-intersectp y complex)))))

(defoptimizers constraint-propagate-back (car cdr) ((x) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value alternative))
  (let ((var (ok-lvar-lambda-var x gen)))
    (when (and var
               (case kind
                 (typep
                  (not (types-equal-or-intersect constraint (specifier-type 'null))))
                 ((eq eql) ;; TODO: somehow add EQUAL, EQUALP
                  (typecase constraint
                    (lvar
                     (not (lvar-intersectp constraint null)))
                    (constant
                     (constant-value constraint))))))
      (conset-add-constraint-to-eql gen 'typep var (specifier-type '(not null)) nil consequent))))

;;; If the remainder is non-zero then X can't be zero.
;;; And the divisor is (not (integer -1 1))
(defoptimizer (truncate constraint-propagate-back) ((x d) node nth-value kind constraint gen consequent alternative)
  (let ((var (ok-lvar-lambda-var x gen))
        (divisor-var (ok-lvar-lambda-var d gen)))
    (cond
      ((and var
            (eql nth-value 1)
            (lvar-subtypep x integer)
            (lvar-subtypep d integer))
       (flet ((derive-quot (target &optional sign)
                ;; If the remainder is non-zero then the divisor is at least 2
                (let* ((q (first (mv-bind-vars (node-lvar node))))
                       (q-var (and (ok-lambda-var q)
                                   ;; In lieu of knowing if it's still EQ
                                   (not (lambda-var-sets q))
                                   q)))
                  (when q-var
                    (let* ((x-type (lvar-type x))
                           (x-int (type-approximate-interval x-type t))
                           (d-type (type-intersection
                                    (lvar-type d)
                                    (specifier-type '(and integer (not (integer -1 1))))))
                           (min (or (multiple-value-bind (left right)
                                        (if (numeric-union-type-p d-type)
                                            (sb-kernel::numeric-union-min-abs-bounds d-type)
                                            (values -2 2))
                                      (cond ((and left right)
                                             (min (abs left)
                                                  (abs right)))
                                            (left
                                             (abs left))
                                            (right
                                             (abs right)))))))
                      (when x-int
                        ;; Not interested in even bounds
                        (let ((new-low (and (interval-low x-int)
                                            (< (interval-low x-int) 0)
                                            (zerop (rem (interval-low x-int) min))
                                            (1+ (interval-low x-int))))
                              (new-high (and (interval-high x-int)
                                             (> (interval-high x-int) 0)
                                             (zerop (rem (interval-high x-int) min))
                                             (1- (interval-high x-int)))))
                          (when (or new-low new-high)
                            (setf x-type
                                  (make-numeric-type 'integer
                                                     (or new-low
                                                         (interval-low x-int))
                                                     (or new-high
                                                         (interval-high x-int)))))))

                      (when sign
                        (setf x-type (type-intersection x-type sign)))
                      (let ((type (%two-arg-derive-type x-type d-type
                                                        #'truncate-derive-type-quot-aux)))
                        (when (and type
                                   (not (numeric-type-without-bounds-p type)))
                          (conset-add-constraint-to-eql gen 'typep q-var
                                                        type
                                                        nil target))))))))
         (case kind
           (eql
            (when (and (constant-p constraint)
                       (eql (constant-value constraint) 0)
                       alternative)
              (conset-add-constraint-to-eql gen 'typep var (specifier-type '(and integer (not (eql 0)))) nil alternative)
              (derive-quot alternative)
              (when divisor-var
                (conset-add-constraint-to-eql gen 'typep divisor-var (specifier-type '(and integer (not (integer -1 1)))) nil alternative))))
           (>
            (when (lvar-subtypep constraint (integer 0))
              (conset-add-constraint-to-eql gen 'typep var (specifier-type '(integer 1)) nil consequent)
              (derive-quot consequent (specifier-type '(integer 1)))
              (when divisor-var
                (conset-add-constraint-to-eql gen 'typep divisor-var (specifier-type '(and integer (not (integer -1 1)))) nil consequent))))
           (<
            (when (lvar-subtypep constraint (integer * 0))
              (conset-add-constraint-to-eql gen 'typep var (specifier-type '(integer * -1)) nil consequent)
              (derive-quot consequent (specifier-type '(integer * -1)))
              (when divisor-var
                (conset-add-constraint-to-eql gen 'typep divisor-var (specifier-type '(and integer (not (integer -1 1)))) nil consequent)))))))
      ((eq kind 'typep)
       (if (eql nth-value 1)
           (cond ((and (csubtypep constraint (specifier-type 'integer))
                       (csubtypep (lvar-type d) (specifier-type 'integer)))
                  (add-back-constraint gen 'typep x (specifier-type 'integer) consequent))
                 (t
                  (numeric-contagion-constraint-back x d gen constraint consequent alternative)))
           (cond ((and
                   (csubtypep constraint (specifier-type 'integer))
                   (csubtypep (lvar-type x) (specifier-type 'integer))
                   (csubtypep (lvar-type d) (specifier-type 'integer)))
                  (flet ((add (lvar type)
                           (add-back-constraint gen 'typep lvar type consequent)))
                    (let ((c-interval (type-approximate-interval constraint t))
                          (d-interval (type-approximate-interval (lvar-type d) t)))
                      (when (and c-interval d-interval
                                 (interval-low c-interval) (interval-high c-interval)
                                 (interval-low d-interval) (interval-high d-interval))
                        (let ((m (interval-untruncate c-interval d-interval)))
                          (add x (interval-to-type m 'integer))))))))))
      ((and (or (not nth-value)
                (eql nth-value 0))
            (lvar-subtypep x (integer 0))
            (lvar-subtypep d (integer 0)))
       (case kind
         ((eq eql)
          (when (constant-p constraint)
            (let ((val (constant-value constraint)))
              ;; if the quotient is zero than the number is less than the divisor
              (cond ((eql val 0)
                     (when consequent
                       (add-if-constraint '< x d gen consequent alternative))))))))))))

(defoptimizer (unary-truncate constraint-propagate-back) ((x) node nth-value kind constraint gen consequent alternative)
  (case kind
    (typep
     (cond ((not (eql nth-value 1)))
           ((csubtypep constraint (specifier-type 'integer))
            (add-back-constraint gen 'typep x (specifier-type 'integer) consequent))
           (t
            (numeric-contagion-constraint-back nil x gen constraint consequent alternative :x-type nil))))))

(defoptimizer (%negate constraint-propagate-back) ((x) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value))
  (case kind
    (<
     (when (and (csubtypep (lvar-type x) (specifier-type 'rational))
                (csubtypep (lvar-type constraint) (specifier-type 'rational)))
       (let ((range (type-approximate-interval (lvar-type constraint))))
         (when (and range
                    (numberp (interval-high range)))
           (add-back-constraint gen 'typep x
                                (make-numeric-type 'rational (list (- (interval-high range))))
                                consequent)))))
    (typep
     (-constraint-propagate-back nil x (specifier-type '(eql 0)) (lvar-type x) kind constraint gen consequent alternative))))

(defoptimizer (abs constraint-propagate-back) ((x) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value alternative))
  (case kind
    (typep
     (flet ((add (lvar type)
              (add-back-constraint gen 'typep lvar type consequent)))
       (cond ((csubtypep constraint (specifier-type 'integer))
              (let ((int (type-approximate-interval constraint t)))
                (add x (if (and int
                                (typep (interval-high int) 'unsigned-byte))
                           (make-numeric-type 'integer
                                              (- (interval-high int)) (interval-high int))
                           (specifier-type 'integer)))
                t))
             ((csubtypep constraint (specifier-type 'rational))
              (add x (specifier-type 'rational)))
             ((csubtypep constraint (specifier-type 'float))
              (add x (specifier-type '(or complex float)))))))))

(defoptimizer (char-code constraint-propagate-back) ((x) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value))
  (case kind
    ((< > eq)
     (when (csubtypep (lvar-type constraint) (specifier-type 'rational))
       (let ((range (type-approximate-interval (lvar-type constraint)))
             (var (ok-lvar-lambda-var x gen)))
         (when (and range var)
           (let ((low (interval-low range))
                 (high (interval-high range)))
             (flet ((add (type &optional (target consequent) not-p)
                      (when (and type target)
                        (conset-add-constraint-to-eql gen 'typep var type not-p target)))
                    (range-type (min max)
                      (cond ((> min max) *empty-type*)
                            ((or (> min 0) (< max (1- char-code-limit)))
                             (specifier-type `(character-set ((,min . ,max))))))))
               (case kind
                 (<
                  (when high
                    (let* ((h (if (consp high) (car high) high))
                           (type (range-type 0 (1- (ceiling h)))))
                      (add type)))
                  (when (and alternative low)
                    (let* ((min (if (consp low)
                                    (1+ (floor (car low)))
                                    (ceiling low)))
                           (type (range-type min (1- char-code-limit))))
                      (add type alternative))))
                 (>
                  (when low
                    (let* ((l (if (consp low) (car low) low))
                           (type (range-type (1+ (floor l)) (1- char-code-limit))))
                      (add type)))
                  (when (and alternative high)
                    (let* ((max (if (consp high)
                                    (1- (ceiling (car high)))
                                    (floor high)))
                           (type (range-type 0 max)))
                      (add type alternative))))
                 (eq
                  (let* ((min (cond ((not low) 0)
                                    ((consp low) (1+ (floor (car low))))
                                    (t (ceiling low))))
                         (max (cond ((not high) (1- char-code-limit))
                                    ((consp high) (1- (ceiling (car high))))
                                    (t (floor high))))
                         (type (range-type (max 0 min)
                                           (min (1- char-code-limit) max))))
                    (when type
                      (add type)
                      (when (and alternative
                                 (fixnump low)
                                 (eql low high)
                                 (<= 0 low #.(1- char-code-limit)))
                        (add type alternative t))))))))))))))

(defoptimizer (length constraint-propagate-back) ((x) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value))
  (case kind
    (>
     (when (csubtypep (lvar-type constraint) (specifier-type '(real 0)))
       (let ((var (ok-lvar-lambda-var x gen)))
         (when var
           (conset-add-constraint-to-eql gen 'typep var (specifier-type '(not null))
                                         nil consequent)
           (when (and alternative
                      (csubtypep (lvar-type constraint) (specifier-type '(real 0 (1)))))
             (conset-add-constraint-to-eql gen 'typep var (specifier-type '(not cons))
                                           nil alternative))))))
    (<
     (when (csubtypep (lvar-type constraint) (specifier-type '(real (0))))
       (let ((var (ok-lvar-lambda-var x gen)))
         (when var
           (when (csubtypep (lvar-type constraint) (specifier-type '(real 0 1)))
             (conset-add-constraint-to-eql gen 'typep var (specifier-type '(not cons))
                                           nil consequent))
           (when alternative
             (conset-add-constraint-to-eql gen 'typep var (specifier-type '(not null))
                                           nil alternative))))))
    (eq
     (cond ((not (types-equal-or-intersect (lvar-type constraint) (specifier-type '(eql 0))))
            (let ((var (ok-lvar-lambda-var x gen)))
              (when var
                (conset-add-constraint-to-eql gen 'typep var (specifier-type '(not null))
                                              nil consequent))))
           ((eq (lvar-type constraint) (specifier-type '(eql 0)))
            (let ((var (ok-lvar-lambda-var x gen)))
              (when var
                (conset-add-constraint-to-eql gen 'typep var (specifier-type '(not cons))
                                              nil consequent)
                (when alternative
                  (conset-add-constraint-to-eql gen 'typep var (specifier-type '(not null))
                                                nil alternative)))))))))

(defoptimizer (array-rank constraint-propagate-back) ((x) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value))
  (case kind
    (>
     (when (csubtypep (lvar-type constraint) (specifier-type '(integer 1)))
       (let ((var (ok-lvar-lambda-var x gen)))
         (when var
           (conset-add-constraint-to-eql gen 'typep var (specifier-type '(and array (not vector)))
                                         nil consequent)))))
    (eq
     (let ((rank (nth-value 1 (type-singleton-p (lvar-type constraint)))))
       (cond (rank
              (let ((var (ok-lvar-lambda-var x gen))
                    (type (make-array-type (make-list rank :initial-element '*)
                                           :element-type *wild-type*)))
                (when var
                  (conset-add-constraint-to-eql gen 'typep var type
                                                nil consequent)
                  (when alternative
                    (conset-add-constraint-to-eql gen 'typep var (type-difference (specifier-type 'array)
                                                                                  type)
                                                  nil alternative)))))
             ((not (types-equal-or-intersect (lvar-type constraint) (specifier-type '(eql 1))))
              (let ((var (ok-lvar-lambda-var x gen)))
                (when var
                  (conset-add-constraint-to-eql gen 'typep var (specifier-type '(and array (not vector)))
                                                nil consequent)))))))))

(defun constraint-bounds (constraint)
  (flet ((type-bounds (type)
           (let ((int (type-approximate-interval type)))
             (when int
               (values (interval-low int) (interval-high int))))))
    (typecase constraint
      (lvar (type-bounds (lvar-type constraint)))
      (ctype (type-bounds constraint))
      (constant (let ((val (constant-value constraint)))
                  (when (realp val) (values val val)))))))

(defoptimizer (logcount constraint-propagate-back) ((x) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value))
  (let ((var (ok-lvar-lambda-var x gen)))
    (when var
      (multiple-value-bind (lo hi) (constraint-bounds constraint)
        (labels ((top-bits (v n)
                   (let ((k (integer-length v)))
                     (if (<= k n)
                         v
                         (min v (ash (1- (ash 1 n)) (- k n))))))
                 (bound (b strict upper-p)
                   (let ((num (type-bound-number b)))
                     (when (and (realp num) (<= 0 num 4096))
                       (cond ((or strict (listp b))
                              (if upper-p
                                  (1- (ceiling num))
                                  (1+ (floor num))))
                             (upper-p (floor num))
                             (t (ceiling num))))))
                 (lo-type (b strict)
                   (let ((n (bound b strict nil)))
                     (when (and n (plusp n))
                       (type-union (make-numeric-type 'integer nil (ash -1 n))
                                   (make-numeric-type 'integer (1- (ash 1 n)))))))
                 (hi-type (b strict)
                   (let ((n (bound b strict t)))
                     (cond ((not n) nil)
                           ((zerop n)
                            (specifier-type '(integer -1 0)))
                           ((plusp n)
                            (let ((type (lvar-type x)))
                              (when (integer-union-type-p type)
                                (let* ((low (numeric-union-type-low type))
                                       (high (numeric-union-type-high type))
                                       (new-low (and low (minusp low)
                                                     (let ((v (lognot (top-bits (lognot low) n))))
                                                       (and (/= v low) v))))
                                       (new-high (and high (not (minusp high))
                                                      (let ((v (top-bits high n)))
                                                        (and (/= v high) v)))))
                                  (when (or new-low new-high)
                                    (make-numeric-type 'integer new-low new-high)))))))))
                 (add (type target)
                   (when (and type target)
                     (add-back-constraint gen 'typep var type target))))
          (case kind
            ((typep = eq eql)
             (let ((lt (lo-type lo nil))
                   (ht (hi-type hi nil)))
               (add (if (and lt ht)
                        (type-intersection lt ht)
                        (or lt ht))
                    consequent))
             (when (and alternative
                        (fixnump lo)
                        (eql lo hi)
                        (<= 1 lo 4096))
               ;; Exclude the first multiplier,
               ;; probably only useful knowning that it's not 1
               (add (type-union (make-numeric-type 'integer nil (1- (ash -1 lo)))
                                (make-numeric-type 'integer (1+ (ash -1 lo)) (- (ash 1 lo) 2))
                                (make-numeric-type 'integer (ash 1 lo)))
                    alternative)))
            (>
             (when consequent
               (add (lo-type lo t) consequent))
             (when alternative
               (add (hi-type hi nil) alternative)))
            (<
             (when consequent
               (add (hi-type hi t) consequent))
             (when alternative
               (add (lo-type lo nil) alternative)))))))))

(defoptimizer (integer-length constraint-propagate-back)
    ((x) node nth-value kind constraint gen consequent alternative)
  (declare (ignore nth-value))
  (let ((var (ok-lvar-lambda-var x gen)))
    (when var
      (multiple-value-bind (lo hi) (constraint-bounds constraint)
        (let ((lo-num (type-bound-number lo))
              (hi-num (type-bound-number hi)))
          (flet ((lower (strict)
                   (when lo-num
                     (let ((n (if (or strict (listp lo))
                                  (1+ (floor lo-num))
                                  (ceiling lo-num))))
                       (when (<= 1 n 4096)
                         n))))
                 (upper (strict)
                   (when hi-num
                     (let ((m (if (or strict (listp hi))
                                  (1- (ceiling hi-num))
                                  (floor hi-num))))
                       (when (<= m 4096)
                         m))))
                 (add (target n m)
                   (when (and target
                              (or n m))
                     (let ((type (cond ((and m
                                             (or (< m 0)
                                                 (and n (> n m))))
                                        *empty-type*)
                                       (t
                                        (multiple-value-bind (pos-lo neg-hi)
                                            (if n
                                                (let ((p (ash 1 (1- n))))
                                                  (values p (lognot p)))
                                                (values 0 -1))
                                          (multiple-value-bind (pos-hi neg-lo)
                                              (if m
                                                  (let ((p (ash 1 m)))
                                                    (values (1- p) (- p))))
                                            (type-union (make-numeric-type 'integer neg-lo neg-hi)
                                                        (make-numeric-type 'integer pos-lo pos-hi))))))))
                       (add-back-constraint gen 'typep var type target)
                       type))))
            (case kind
              ((= eq eql typep)
               (let ((conseq (add consequent (lower nil) (upper nil))))
                 (when (and alternative
                            conseq
                            (neq conseq *empty-type*)
                            (or (not lo-num) (<= lo-num 4096))
                            (or (not hi-num) (<= hi-num 4096))
                            (if (eq kind 'typep)
                                (and (numeric-type-p constraint) ;; no gaps
                                     (rational-type-p constraint))
                                (and lo-num hi-num
                                     (= lo-num hi-num)
                                     (not (listp lo))
                                     (not (listp hi))
                                     (if (eq kind '=)
                                         (= lo-num (floor lo-num))
                                         (fixnump lo-num)))))
                   (add-back-constraint gen 'typep var conseq alternative t))))
              (>
               (add consequent (lower t) nil)
               (add alternative nil (upper nil)))
              (<
               (add consequent nil (upper t))
               (add alternative (lower nil) nil)))))))))
