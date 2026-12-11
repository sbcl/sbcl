;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-C")

(defglobal *combination-match-aliases* (make-hash-table :test #'eq))

(defmacro def-combination-match-alias (name ll &body body)
  `(pushnew ',(if (integerp ll)
                  (cons ll body)
                  `(lambda (.form.)
                     (when (= (length .form.)
                              ,(length ll))
                       (destructuring-bind ,ll .form.
                         ,@body))))
            (gethash ',name *combination-match-aliases*)
            :test #'equalp))


(def-combination-match-alias lognot (x)
  `((- -1 ,x)))

(def-combination-match-alias - (a)
  (values
   `((%negate ,a))
   t)) ;; don't include (- x)

(def-combination-match-alias aref (a i)
  (values `((data-vector-ref ,a ,i))
          t))

#+x86-64
(def-combination-match-alias data-vector-ref (a i)
  (values `((data-vector-ref-with-offset ,a ,i 0))
          t))

(defstruct cm-operator
  (names nil :type list)
  (name-var nil :type symbol)
  (commutative nil :type boolean)
  (call nil))

(defstruct cm-operand
  (kind :var :type (member :wildcard :var :type :constant :plus :literal :combination :or))
  (name nil :type symbol)
  (type nil :type t)
  (value nil :type t)
  (lvar-var nil)
  (sub-combinations nil :type list)
  (sub-operands nil :type list)
  (immediately nil :type boolean))

(defstruct cm-combination
  (operator nil :type (or null cm-operator))
  (operands nil :type list)
  (arg-count 0 :type fixnum)
  (variable nil :type (or null fixnum))
  (plus nil :type (or null fixnum))
  (rest-var nil :type symbol)
  (casts nil :type t)
  (nth-value nil :type (or null index))
  (inverted nil :type boolean))

(defun cm-invert-relation (op)
  (case op
    (< '>)
    (> '<)
    (<= '>=)
    (>= '<=)))

(defun parse-cm-spec (spec unravel-casts)
  (let ((this-level nil))
    (labels ((clean-name-spec (list)
               (loop for tail = list then (cdr tail)
                     while tail
                     if (eq (car tail) :name)
                     do (setf tail (cdr tail))
                     else collect (car tail)))
             (extract-name-var (op)
               (and (consp op)
                    (second (member :name op))))
             (equal-spec (a b)
               (cond ((eq a b))
                     ((symbolp a)
                      (and (symbolp b) (eq a b)))
                     ((typep a '(cons (member :type :constant)))
                      (equal a b))
                     ((and (consp a) (consp b))
                      (and (equal (car a) (car b))
                           (= (length a) (length b))
                           (every #'equal-spec a b)))))
             (invert-name-spec (name-spec)
               (cond ((symbolp name-spec)
                      (cm-invert-relation name-spec))
                     ((consp name-spec)
                      (let* ((name-var (extract-name-var name-spec))
                             (names (clean-name-spec (if (eq (car name-spec) :or)
                                                         (cdr name-spec)
                                                         name-spec))))
                        (when (some #'cm-invert-relation names)
                          (let ((inverted-names
                                  (loop for n in names
                                        for inv = (cm-invert-relation n)
                                        when inv
                                        collect inv)))
                            (if (or name-var (cdr inverted-names))
                                `(:or ,@inverted-names ,@(when name-var `(:name ,name-var)))
                                (car inverted-names))))))))
             (commutative-name-p (n)
               (and (symbolp n)
                    (not (keywordp n))
                    (let ((info (info :function :info n)))
                      (and info
                           (ir1-attributep (fun-info-attributes info) commutative)))))
             (call-name-p (n)
               (and (symbolp n)
                    (not (keywordp n))
                    (let ((info (info :function :info n)))
                      (and info
                           (ir1-attributep (fun-info-attributes info) call)))))
             (invertible-p (s)
               (and (consp s)
                    (invert-name-spec (car s))
                    (= (length (cdr s)) 2)
                    (not (equal-spec (first (cdr s)) (second (cdr s))))))
             (invert-spec (s)
               (list (invert-name-spec (car s))
                     (second (cdr s))
                     (first (cdr s))))
             (ensure-or (x)
               (if (typep x '(cons (eql :or)))
                   (clean-name-spec (cdr x))
                   (list x)))
             (expand-aliases (specs &optional exclude)
               (loop for spec in specs
                     when (when (listp spec)
                            (destructuring-bind (names . rest) spec
                              (let (name-aliases
                                    full-aliases
                                    (name-var (extract-name-var names))
                                    (names (ensure-or names))
                                    (excluded exclude))
                                (loop for name in names
                                      do (let ((aliases (gethash name *combination-match-aliases*)))
                                           (loop for alias in aliases
                                                 do (if (typep alias '(cons integer))
                                                        (when (= (first alias) (length rest))
                                                          (push (second alias) name-aliases))
                                                        (multiple-value-bind (new exclude)
                                                            (funcall (eval alias) rest)
                                                          (when new
                                                            (if exclude (setf excluded t))
                                                            (setf full-aliases
                                                                  (append (expand-aliases new) full-aliases))))))))
                                (let ((spec (if name-aliases
                                                `((:or ,@names ,@name-aliases ,@(when name-var `(:name ,name-var))) . ,rest)
                                                spec)))
                                  (append full-aliases
                                          (unless excluded
                                            (list spec)))))))
                     append it
                     else collect spec))
             (parse-operand (s expected-type level)
               (cond ((typep s '(cons (eql :or)))
                      (make-cm-operand :kind :or
                                       :sub-operands (loop for sub in (clean-name-spec (cdr s))
                                                           collect (parse-operand sub expected-type level))))
                     ((typep s '(cons (eql :type)))
                      (make-cm-operand :kind :type
                                       :type (second s)
                                       :name (third s)))
                     ((typep s '(cons (eql :constant)))
                      (make-cm-operand :kind :constant
                                       :name (second s)
                                       :type (or (third s) expected-type)))
                     ((typep s '(cons (eql :+)))
                      (make-cm-operand :kind :plus
                                       :name (second s)))
                     ((typep s '(cons (eql :lvar)))
                      (destructuring-bind (lvar-name s) (cdr s)
                        (let ((op (parse-operand s expected-type level)))
                          (setf (cm-operand-lvar-var op) lvar-name)
                          op)))
                     ((typep s '(cons (eql :immediately)))
                      (destructuring-bind (s) (cdr s)
                        (let ((op (parse-operand s expected-type level)))
                          (setf (cm-operand-immediately op) t)
                          op)))
                     ((eq s '*)
                      (make-cm-operand :kind :wildcard))
                     ((symbolp s)
                      (make-cm-operand :kind :var
                                       :name s))
                     ((atom s)
                      (make-cm-operand :kind :literal
                                       :value s))
                     ((consp s)
                      (make-cm-operand :kind :combination
                                       :sub-combinations (recurse s level)))))
             (parse-combination (raw level &optional inverted)
               (destructuring-bind (name-spec . args) raw
                 (when (eq name-spec :this)
                   (aver (or (not this-level)
                             (eq level this-level)))
                   (setf this-level level))
                 (if (eq name-spec 'nth-value)
                     (let ((nth (the unsigned-byte (first args)))
                           (parse (parse-combination (second args) level)))
                       (setf (cm-combination-nth-value parse) nth)
                       parse)
                     (let* ((plus (position-if (lambda (x) (typep x '(cons (eql :+)))) args))
                            (variable (or plus (position '&rest args)))
                            (rest-var (and (not plus) (second (member '&rest args))))
                            (arg-count (if plus (length args) (or variable (length args))))
                            (name-var (extract-name-var name-spec))
                            (names (ensure-or name-spec))
                            (arg-types
                              (when (singleton-p names)
                                (let ((fun-type (info :function :type (car names))))
                                  (and (fun-type-p fun-type)
                                       (fun-type-n-arg-types arg-count fun-type)))))
                            (commutative
                              (and (not plus)
                                   (or (find :commutative names)
                                       (loop for name in names
                                             always (unless (memq name '(:* :this))
                                                      (commutative-name-p name))))
                                   (not (or (integerp (car (last args)))
                                            (typep (car (last args)) '(cons (eql :constant)))
                                            (equal-spec (first args) (second args))))))
                            (casts (and unravel-casts
                                        arg-types
                                        (find *universal-type* arg-types :test-not #'eq)
                                        `(load-time-value
                                          (list ,@(loop for type in arg-types
                                                        collect `(specifier-type ',(type-specifier type)))))))
                            (arg-type-specifiers
                              (loop for type in arg-types
                                    collect (and type
                                                 (not (eq type *universal-type*))
                                                 (type-specifier type))))
                            (names (loop for name in names
                                         collect (if (typep name '(cons (eql :commutative)))
                                                     (second name)
                                                     name)))
                            (call (loop for name in names
                                              when (call-name-p name)
                                              collect name))
                            (op (make-cm-operator :names names
                                                  :name-var name-var
                                                  :commutative commutative
                                                  :call call))
                            (positional-args (subseq args 0 arg-count))
                            (operands (loop for arg in positional-args
                                            for expected-type = (pop arg-type-specifiers)
                                            collect (parse-operand arg expected-type level))))
                       (make-cm-combination :operator op
                                            :operands operands
                                            :arg-count arg-count
                                            :variable variable
                                            :plus plus
                                            :rest-var rest-var
                                            :casts casts
                                            :inverted inverted)))))
             (recurse (spec level)
               (let ((specs (if (typep spec '(cons (eql :or)))
                                (clean-name-spec (cdr spec))
                                (list spec))))
                 (loop for s in specs
                       append (expand-aliases (list s)) into normal-specs
                       when (invertible-p s)
                       append (expand-aliases (list (invert-spec s))) into inverted-specs
                       finally
                       (return (nconc (loop for s in normal-specs
                                            collect (parse-combination s (1+ level) nil))
                                      (loop for s in inverted-specs
                                            collect (parse-combination s (1+ level) t))))))))
      (values (recurse spec -1) this-level))))

(defun ordered-set-difference (set1 set2)
  (loop for v in set1
        unless (member v set2)
        collect v))

(defmacro cmatch ((node &key (transform t) (unravel-casts t)) &body clauses)
  (let (bound-vars
        otherwise)
    (labels ((collect-cm-pattern-vars (combinations)
               (let (vars
                     excluded)
                 (labels ((var-p (s)
                            (and s
                                 (symbolp s)
                                 (not (keywordp s))
                                 (not (eq s '*))
                                 (not (eq s '&rest))))
                          (add (s)
                            (when (var-p s)
                              (pushnew s vars)))
                          (excluded (s)
                            (when (var-p s)
                              (pushnew s excluded)
                              (pushnew s vars)))
                          (walk-operand (op)
                            (excluded (cm-operand-lvar-var op))
                            (case (cm-operand-kind op)
                              ((:var :constant :type)
                               (add (cm-operand-name op)))
                              (:plus
                               (push :plus vars)
                               (add (cm-operand-name op)))
                              (:combination
                               (mapc #'walk-combination (cm-operand-sub-combinations op)))
                              (:or
                               (mapc #'walk-operand (cm-operand-sub-operands op)))))
                          (walk-combination (comb)
                            (let ((op (cm-combination-operator comb)))
                              (excluded (cm-operator-name-var op)))
                            (mapc #'walk-operand (cm-combination-operands comb))
                            (when (cm-combination-rest-var comb)
                              (push '&rest vars)
                              (add (cm-combination-rest-var comb)))))
                   (mapc #'walk-combination combinations)
                   (values (nreverse vars) excluded))))

             (expand-combinations (lvars operands combs body)
               (let ((old-bound-vars bound-vars))
                 (labels ((gen (&optional sub)
                            (let* ((comb (pop combs))
                                   (op (cm-combination-operator comb))
                                   (op-names (cm-operator-names op))
                                   (name-var (cm-operator-name-var op))
                                   (commutative (cm-operator-commutative op))
                                   (call (cm-operator-call op))
                                   (inverted (cm-combination-inverted comb))
                                   (arg-operands (cm-combination-operands comb))
                                   (arg-count (cm-combination-arg-count comb))
                                   (variable (cm-combination-variable comb))
                                   (plus (cm-combination-plus comb))
                                   (rest-var (cm-combination-rest-var comb))
                                   (casts (cm-combination-casts comb))
                                   (vars (loop for op in arg-operands
                                               collect (or (cm-operand-lvar-var op)
                                                           (gensym "ARG"))))
                                   (bind-vars (if rest-var
                                                  (append vars (list rest-var))
                                                  vars)))
                              (setf bound-vars old-bound-vars)
                              (when name-var
                                (push name-var bound-vars))
                              (let* ((inner-body
                                       (lambda ()
                                         (let ((old-bound-vars bound-vars))
                                           (cond (commutative
                                                  (assert (= (length vars) 2))
                                                  (flet ((wrap-imm (v-list form)
                                                           (let ((checks (loop for op in arg-operands
                                                                               for v in v-list
                                                                               when (cm-operand-immediately op)
                                                                               collect `(arg-almost-immediately-used-p ,v))))
                                                             (if checks
                                                                 `(when (and ,@checks) ,form)
                                                                 form))))
                                                    `(or ,(wrap-imm vars
                                                                    (expand-operands vars arg-operands body))
                                                         ,(progn
                                                            (setf bound-vars old-bound-vars)
                                                            (wrap-imm (list (second vars) (first vars))
                                                                      (expand-operands (list (second vars) (first vars))
                                                                                       arg-operands body))))))
                                                 (t
                                                  (expand-operands vars arg-operands body))))))
                                     (match-args
                                       (expand-operands lvars operands
                                                        (if name-var
                                                            (lambda ()
                                                              `(let ((,name-var ,(if inverted
                                                                                     `(case .name.
                                                                                        ,@(loop for n in op-names
                                                                                                for inv = (cm-invert-relation n)
                                                                                                when inv
                                                                                                collect `((,n) ',inv))
                                                                                        (t .name.))
                                                                                     '.name.)))
                                                                 ,(funcall inner-body)))
                                                            inner-body)))
                                     (movable-check
                                       (when call
                                         (if (= (length call) (length op-names))
                                             `(move-call-combination-p combination .top-node.)
                                             `(or (not (memq .name. ',call))
                                                  (move-call-combination-p combination .top-node.)))))
                                     (immediately-checks
                                       (unless commutative
                                         (loop for op in arg-operands
                                               for var in vars
                                               when (cm-operand-immediately op)
                                               collect `(arg-almost-immediately-used-p ,var))))
                                     (branch-form
                                       `(or (multiple-value-bind ,bind-vars
                                                ,(if casts
                                                     (cond (plus (error "todo"))
                                                           (variable
                                                            `(check-typed-min-args .args. ,casts ,arg-count))
                                                           (t
                                                            `(check-typed-args .args. ,casts ,arg-count)))
                                                     (cond (plus
                                                            `(check-min-args .args. ,arg-count ,plus))
                                                           (variable
                                                            `(check-min-args .args. ,arg-count))
                                                           (t
                                                            `(check-args .args. ,arg-count))))
                                              (declare (ignorable ,@bind-vars))
                                              (when ,(let ((checks `(,@(when movable-check (list movable-check))
                                                                     ,@immediately-checks)))
                                                       (cond ((not vars)
                                                              (aver rest-var)
                                                              (cond ((cdr checks) `(and ,@checks))
                                                                    (checks (car checks))
                                                                    (t t)))
                                                             (checks
                                                              `(and ,(car vars) ,@checks))
                                                             (t
                                                              (car vars))))
                                                ,match-args))
                                            ,@(unless sub
                                                (loop while (and combs
                                                                 (subsetp (cm-operator-names (cm-combination-operator (car combs)))
                                                                          op-names))
                                                      collect
                                                      `(cond
                                                         ,@(cases-to-cond (list (gen t)))))))))
                                `(,op-names ,branch-form)))))
                   (loop while combs collect (gen)))))
             (cases-to-cond (cases)
               (loop for (names . body) in cases
                     collect
                     `((or ,@(loop for name in names
                                   collect (case name
                                             (:this
                                              `(eq combination .node.))
                                             (:* '.name.)
                                             (t
                                              `(eq .name. ',name)))))
                       ,@body)))
             (expand-operands (lvars operands body)
               (if lvars
                   (let ((lvar (car lvars))
                         (op (car operands)))
                     (flet ((match-var (name &optional allow-empty constant constant-type)
                              (cond ((or (eq name '*)
                                         (and allow-empty (not name)))
                                     (expand-operands (cdr lvars) (cdr operands) body))
                                    ((member name bound-vars)
                                     `(when ,(if constant
                                                 `(eql ,name (lvar-value ,lvar))
                                                 `(same-leaf-ref-p ,name ,lvar))
                                        ,(expand-operands (cdr lvars) (cdr operands) body)))
                                    (t
                                     (push name bound-vars)
                                     (let ((expanded (expand-operands (cdr lvars) (cdr operands) body)))
                                       `(let ((,name ,(if constant `(lvar-value ,lvar) lvar)))
                                          ,(if constant-type
                                               `(when (typep ,name ',constant-type)
                                                  ,expanded)
                                               expanded)))))))
                       (case (cm-operand-kind op)
                         (:type
                          `(when (csubtypep (lvar-type ,lvar) (specifier-type ',(cm-operand-type op)))
                             ,(match-var (cm-operand-name op) t)))
                         (:constant
                          `(when (constant-lvar-p ,lvar)
                             ,(match-var (cm-operand-name op) t t (cm-operand-type op))))
                         (:plus
                          (match-var (cm-operand-name op)))
                         (:var
                          (match-var (cm-operand-name op)))
                         (:wildcard
                          (expand-operands (cdr lvars) (cdr operands) body))
                         (:literal
                          `(when (lvar-value-is ,lvar ',(cm-operand-value op))
                             ,(expand-operands (cdr lvars) (cdr operands) body)))
                         (:combination
                          `(multiple-value-bind (.name. combination .args.)
                               ,(let ((nth-value (cm-combination-nth-value (car (cm-operand-sub-combinations op)))))
                                  (if (and nth-value
                                           (loop for op in (cdr (cm-operand-sub-combinations op))
                                                 always (eql (cm-combination-nth-value op) nth-value)))
                                      `(mv-combination/cast-name-args ,lvar ,nth-value)
                                      `(lvar-combination/cast-name-args ,lvar)))
                             (declare (ignorable .name.)
                                      (notinline lvar-value-is))
                             (when combination
                               (cond
                                 ,@(cases-to-cond
                                    (expand-combinations (cdr lvars) (cdr operands)
                                                         (cm-operand-sub-combinations op)
                                                         body))))))
                         (:or
                          (if (some (lambda (o) (not (eq (cm-operand-kind o) :or))) (cdr operands))
                              (expand-operands (append (cdr lvars) (list lvar))
                                               (append (cdr operands) (list op))
                                               body)
                              (let ((old-bound-vars bound-vars))
                                `(or ,@(loop for sub-op in (cm-operand-sub-operands op)
                                             collect (progn
                                                       (setf bound-vars old-bound-vars)
                                                       (let ((expanded (expand-operands lvars (cons sub-op (cdr operands)) body)))
                                                         (if (cm-operand-immediately sub-op)
                                                             `(when (arg-almost-immediately-used-p ,lvar)
                                                                ,expanded)
                                                             expanded)))))))))))
                   (funcall body)))

             (gen-1 (clauses node)
               (let (flets
                     by-level)
                 (dolist (clause clauses)
                   (destructuring-bind (spec &body body) clause
                     (cond ((eq spec t)
                            (setf otherwise (or body '(t))))
                           (t
                            (setf bound-vars nil)
                            (multiple-value-bind (parsed-combs this-level) (parse-cm-spec spec unravel-casts)
                              (multiple-value-bind (pattern-vars* excluded)
                                  (collect-cm-pattern-vars parsed-combs)
                                (let* ((top-name-var (cm-operator-name-var (cm-combination-operator (first parsed-combs))))
                                       (pattern-vars (remove :plus pattern-vars*))
                                       (without-plus (loop for prev = a
                                                           for a in pattern-vars*
                                                           unless (or (eq a :plus)
                                                                      (eq prev :plus))
                                                           collect a))
                                       (restp (member '&rest pattern-vars))
                                       (body-fun (gensym "MATCH-BODY"))
                                       (var-names (if restp
                                                      (remove '&rest pattern-vars)
                                                      pattern-vars))
                                       (matched (lambda ()
                                                  `(,@(if restp
                                                          `(apply #',body-fun)
                                                          `(,body-fun))
                                                    combination .args. ,@var-names)))
                                       (branches (expand-combinations nil nil parsed-combs matched)))
                                  (push `(,body-fun (combination .args. ,@pattern-vars)
                                                    (declare (ignorable combination .args. ,@var-names))
                                                    (let (,@(when (and top-name-var (not (member top-name-var pattern-vars)))
                                                              `((,top-name-var .name.)))
                                                          (new (progn ,@body)))
                                                      (when new
                                                        ,(if transform
                                                             `(,@(if restp
                                                                     '(apply #'combination-match-transform)
                                                                     '(combination-match-transform))
                                                               .top-node.
                                                               ',(ordered-set-difference (if restp
                                                                                             (butlast without-plus)
                                                                                             without-plus)
                                                                                         excluded)
                                                               new ,@(ordered-set-difference var-names excluded))
                                                             `(return-from .combination-match. new)))))
                                        flets)
                                  (let* ((existing (getf by-level this-level)))
                                    (loop for branch in branches
                                          for intersect = (find (car branch) existing :key #'car :test #'intersection)
                                          do (if intersect
                                                 (setf (cdr (last (cadr intersect)))
                                                       (if (equal (car branch) (car intersect))
                                                           (cdr branch)
                                                           `((cond ,@(cases-to-cond (list branch))))))
                                                 (setf existing (append existing (list branch)))))
                                    (setf (getf by-level this-level) existing)))))))))
                 `(let* ((.node. ,node)
                         (.top-node. .node.))
                    (declare (ignorable .top-node.))
                    (flet ,flets
                      ,@(loop for (level branches) on by-level  by #'cddr
                              collect
                              `(multiple-value-bind (.name. combination .args.)
                                   (combination/cast-name-args  ,(if level
                                                                     `(setf .top-node. (up-n-dests ,level .node.))
                                                                     `.node.))
                                 (declare (ignorable combination .name. .args.))
                                 (cond
                                   ,@(cases-to-cond branches)))))))))
      (let ((dest (member :dest clauses)))
        (let ((before (ldiff clauses dest))
              (after (and dest (cdr dest))))
          `(progn
             (block .combination-match.
               ,@(when before
                   `(,(gen-1 before node)))
               ,@(when after
                   `(,(gen-1 after `(node-dest ,node)))))
             ,@(or otherwise
                   (and transform
                        `((delay-ir1-transform ,node :ir1-phases)
                          (give-up-ir1-transform))))))))))

(defun combination/cast-name (node &optional cast-type)
  (typecase node
    (combination
     (let* ((fun (combination-fun node))
            (name (lvar-fun-name fun)))
       (values name node)))
    (cast
     (when (and cast-type
                (let ((type (cast-type-to-check node)))
                  (if (functionp cast-type)
                      (funcall cast-type type)
                      (eq type cast-type))))
       (combination/cast-name (lvar-uses (cast-value node)))))))

(defun up-n-dests (n node)
  (loop repeat n
        while node
        do (let ((dest (node-dest node)))
             (setf node
                   (if (mv-combination-p dest)
                       (mv-bind-dest (node-lvar node) nil
                                     :single-use t
                                     :closure nil)
                       dest))))
  node)

(defun generate-combination-tree (lvar)
  (let ((vars '(a b c d e f g h i j k l m n o p q r s t u v w x y z))
        (lvar-count 0))
    (labels ((gen-lvar (lvar)
               (labels ((gen-use (node)
                          (multiple-value-bind (name combination) (combination/cast-name node)
                            (cond (combination
                                   (list* name
                                          (mapcar #'gen-lvar (combination-args combination))))
                                  ((ref-p node)
                                   (let ((leaf (ref-leaf node)))
                                     (if (constant-p leaf)
                                         (constant-value leaf)
                                         (pop vars))))
                                  ((cast-p node)
                                   (list 'the (type-specifier (cast-asserted-type node)) (gen-lvar (cast-value node))))
                                  (t
                                   (cons (format nil "LVAR~a" (incf lvar-count))
                                         (type-specifier (single-value-type (node-derived-type node)))))))))
                 (when lvar
                   (let ((uses (lvar-uses lvar)))
                     (if (listp uses)
                         (list* 'or (mapcar #'gen-use uses))
                         (gen-use uses)))))))
      (if (node-p lvar)
          (gen-lvar (node-lvar lvar))
          (gen-lvar lvar)))))

(declaim (ftype (function * (values t (or null combination) list &optional t))
                lvar-combination/cast-name-args combination/cast-name-args))
(defun lvar-combination/cast-name-args (lvar &optional cast-type)
  (if lvar
      (multiple-value-bind (name combination) (combination/cast-name (lvar-uses lvar) cast-type)
        (if name
            (values name combination (combination-args combination))
            (values nil nil nil)))
      (values nil nil nil)))

(defun combination/cast-name-args (combination)
  (if (lvar-p combination)
      (lvar-combination/cast-name-args combination)
      (multiple-value-bind (name combination) (combination/cast-name combination)
        (if name
            (values name combination (combination-args combination))
            (values nil nil nil)))))

(defun mv-combination/cast-name-args (lvar nth-value &optional cast-type)
  (labels ((recurse (lvar)
             (let ((use (lvar-uses lvar)))
               (typecase use
                 (ref
                  (let ((var (ref-leaf use)))
                    (when (and (lambda-var-p var)
                               (not (cdr (leaf-refs var)))
                               (null (lambda-var-sets var)))
                      (let ((fun (lambda-var-home var)))
                        (functional-kind-case fun
                          (mv-let
                           (when (loop for i from 0
                                       for v in (lambda-vars fun)
                                       always (if (= i nth-value)
                                                  (eq v var)
                                                  (not (leaf-refs v))))
                             (let ((dest (node-dest (car (leaf-refs fun)))))
                               (when (mv-combination-p dest)
                                 (let ((args (basic-combination-args dest)))
                                   (when (null (cdr args))
                                     (lvar-combination/cast-name-args (car args))))))))
                          (let
                              (recurse (lambda-var-ref-lvar use))))))))
                 (cast
                  (when cast-type
                    (recurse (cast-value use))))))))
    (recurse lvar)))

(defun check-args (args n-args)
  (when (= (length args) n-args)
    (values-list args)))

(defun check-min-args (args n-args &optional plus-pos)
  (when (>= (length args) n-args)
    (if plus-pos
        (let ((n-after (- n-args plus-pos 1)))
          (values-list
           (append (subseq args 0 plus-pos)
                   (list (subseq args plus-pos (- (length args) n-after)))
                   (last args n-after))))
        (values-list
         (append (subseq args 0 n-args)
                 (list (nthcdr n-args args)))))))

(defun unravel-casts-typed (lvar type)
  (labels ((rec (lvar)
             (let ((use (lvar-uses lvar)))
               (if (and (cast-p use)
                        (cast-type-check use)
                        (csubtypep type (single-value-type (cast-type-to-check use))))
                   (rec (cast-value use))
                   lvar))))
    (rec lvar)))

(defun check-typed-args (args types n-args)
  (when (= (length args) n-args)
    (values-list (loop for arg in args
                       for type in types
                       collect (unravel-casts-typed arg type)))))


(defun check-typed-min-args (args types n-args &optional plus-pos)
  (when (>= (length args) n-args)
    (if plus-pos
        (let ((n-after (- n-args plus-pos 1)))
          (values-list
           (append (subseq args 0 plus-pos)
                   (list (subseq args plus-pos (- (length args) n-after)))
                   (last args n-after))))
        (values-list
         (flet ((check-arg ()
                  (let ((arg (pop args))
                        (type (pop types)))
                    (if type
                        (unravel-casts-typed arg type)
                        arg))))
          (append (loop repeat n-args
                        while args
                        collect (check-arg))
                  (list (loop while args
                              collect (check-arg)))))))))

(defun combination-match-transform (combination vars form &rest lvars)
  (when *show-transforms-p*
    (show-transform :combination-match (generate-combination-tree (node-lvar combination)) form combination))
  ;; Handle &rest/:plus by finding literal LVARs and replacing them with variables
  (let ((restp (position '&rest vars))
        (plus))
    (setf lvars
          (loop for lvar in lvars
                if (listp lvar)
                append lvar into lists
                else
                collect lvar
                finally (setf plus lists)))
    (when (or restp plus)
      (let ((lists (append
                    plus
                    (and restp
                         (nthcdr restp lvars))))
            (added-vars))
        (when restp
          (setf vars (subseq vars 0 restp)))
        (labels ((walk (form)
                   (cond ((listp form)
                          (mapcar #'walk form))
                         ((lvar-p form)
                          (or (getf added-vars form)
                              (let ((var (gensym)))
                                (aver (member form lists))
                                (setf (getf added-vars form) var)
                                (push var vars)
                                (push form lvars)
                                var)))
                         (t
                          form))))
          (setf form (walk form))))))
  (labels ((skip-cast (lvar)
             (let ((dest (lvar-dest lvar)))
               (if (cast-p dest)
                   (skip-cast (node-lvar dest))
                   lvar))))
    (loop for var in vars
          for lvar in lvars
          when (lvar-p lvar) ;; ignore constants
          collect (skip-cast lvar) into lvars*
          and
          collect var into vars*
          finally (setf vars vars*
                        lvars lvars*)))
  (let ((old-args (combination-args combination)))
    (loop for lvar in lvars
          do
          (steal-lvar lvar combination lvars)
          (setf (lvar-dest lvar) combination))
    (loop for arg in old-args
          unless (member arg lvars :test #'eq)
          do (flush-dest arg))
    (setf (combination-args combination)
          lvars)
    (transform-call combination
                    `(lambda ,vars
                       (declare (ignorable ,@vars))
                       ,(unless (eq form :nil)
                          form))
                    'cmatch))
  (throw 'give-up-ir1-transform :none))

(defun steal-lvar (lvar final-node all-lvars)
  (let ((dest (lvar-dest lvar)))
    (unless (eq final-node dest)
      (cond ((mv-combination-p dest)
             (let ((lambda (combination-lambda dest)))
               (let (var)
                 (loop for v in (lambda-vars lambda)
                       do
                       (cond ((not (leaf-refs v)))
                             (t
                              (aver (not var))
                              (setf var v))))
                 (let* ((refs (leaf-refs var))
                        (ref (car refs))
                        (next-lvar (node-lvar ref)))
                   (aver (not (cdr refs)))
                   (%delete-lvar-use dest)
                   (%delete-lvar-use ref)
                   (delete-ref ref)
                   (unlink-node dest)
                   (unlink-node ref)
                   (steal-lvar next-lvar final-node all-lvars)))))
            ((and (combination-p dest)
                  (eq (combination-kind  dest) :local))
             (let* ((lambda (combination-lambda dest))
                    (var (nth (position-or-lose lvar (combination-args dest))
                              (lambda-vars lambda))))
               (aver (functional-kind-eq lambda let))
               (setf (combination-args dest)
                     (subst nil lvar (combination-args dest)))
               (let* ((refs (leaf-refs var))
                      (ref (car refs))
                      (next-lvar (node-lvar ref)))
                 (aver (not (cdr refs)))
                 (%delete-lvar-use dest)
                 (%delete-lvar-use ref)
                 (delete-ref ref)
                 (unlink-node ref)
                 (steal-lvar next-lvar final-node all-lvars))))
            (t
             (let ((next-lvar (node-lvar dest)))
               (when next-lvar
                 (%delete-lvar-use dest)
                 (cond ((cast-p dest)
                        (unlink-node dest))
                       (t
                        (setf (combination-args dest)
                              (remove-if (lambda (l) (memq l all-lvars))
                                         (combination-args dest)))
                        (flush-combination dest)))
                 (steal-lvar next-lvar final-node all-lvars))))))))

;;; Are two lvars the same or one is coming from a cast?
(defun lvar-from-lvar-p (lvar casted-lvar)
  (or (eq lvar casted-lvar)
      (let ((cast (lvar-uses casted-lvar)))
        (when (cast-p cast)
          (lvar-from-lvar-p lvar (cast-value cast))))))

(defun arg-almost-immediately-used-p (lvar)
  (do-uses (use lvar t)
    (unless (and (almost-immediately-used-p lvar use
                                            :flushable t)
                 (or (not (cast-p use))
                     (arg-almost-immediately-used-p (cast-value use))))
      (return))))

;;; If a combination calls something can the calls observe movement
(defun move-call-combination-p (combination dest)
  (let ((lvar (node-lvar combination)))
    (or (and (eq (principal-lvar-end lvar t) dest)
             (lvar-almost-immediately-used-p lvar :no-closures t
                                                  :no-effect t))
        (and (eq (combination-kind combination) :known)
             (let ((info (combination-fun-info combination)))
               (flushable-combination-args-p combination info nil))))))
