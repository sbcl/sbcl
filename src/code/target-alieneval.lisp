;;;; This file contains parts of the Alien implementation that
;;;; are not part of the compiler.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-ALIEN")

(/show0 "target-alieneval.lisp 15")

;;;; alien variables

;;; Make a string out of the symbol, converting all uppercase letters to
;;; lower case and hyphens into underscores.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun guess-alien-name-from-lisp-name (lisp-name)
    (declare (type symbol lisp-name))
    (nsubstitute #\_ #\- (string-downcase (symbol-name lisp-name)))))

;;; The opposite of GUESS-ALIEN-NAME-FROM-LISP-NAME. Make a symbol out
;;; of the string, converting all lowercase letters to uppercase and
;;; underscores into hyphens.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun guess-lisp-name-from-alien-name (alien-name)
    (declare (type simple-string alien-name))
    (intern (nsubstitute #\- #\_ (string-upcase alien-name)))))

;;; Extract the Lisp and alien names from NAME. If only one is given,
;;; guess the other.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun pick-lisp-and-alien-names (name)
    (flet ((oops ()
             (error "~@<~:IMalformed alien name. Acceptable formats are:~
                     ~:@_  (\"alien_name\" LISP-NAME)~
                     ~:@_  FOO-BAR                - equivalent to (\"foo_bar\" FOO-BAR)~
                     ~:@_  \"foo_bar\"              - equivalent to (\"foo_bar\" FOO-BAR)~:@>")))
      (typecase name
       (string
        (values (guess-lisp-name-from-alien-name name)
                (coerce name 'simple-string)))
       (symbol
        (values name (guess-alien-name-from-lisp-name name)))
       (list
        (unless (and (proper-list-of-length-p name 2)
                     (symbolp (second name))
                     (stringp (first name)))
          (oops))
        (values (second name) (coerce (first name) 'simple-string)))
       (t
        (oops))))))

(defmacro define-alien-variable (name type &environment env)
  "Define NAME as an external alien variable of type TYPE.
  Neither is evaluated.

  In its full form, NAME is `(<ALIEN-NAME-STRING>
  <LISP-NAME-SYMBOL>)`. If NAME is just a symbol or string, then the
  other name is guessed from the one supplied as described
  SB-MANUAL:@EXTERNAL-FOREIGN-VARIABLES.

  The Lisp name of the variable becomes a global alien variable.
  Global alien variables are effectively \"global symbol macros\"; a
  reference to the variable fetches the contents of the external
  variable. Similarly, setting the variable stores new contents -- the
  new contents must be of the declared TYPE. Someday, they may well be
  implemented using the ANSI DEFINE-SYMBOL-MACRO mechanism, but as of
  SBCL 0.7.5, they are still implemented using an older more-or-less
  parallel mechanism inherited from CMUCL.

  When the value is accessed, UNDEFINED-ALIEN-ERROR is signaled if the
  external variable does not exist.

  For example, to access a C-level counter `foo`, one could write

      (define-alien-variable \"foo\" int)
      ;; Now it is possible to get the value of the C variable foo simply by
      ;; referencing that Lisp variable:
      (print foo)
      (setf foo 14)
      (incf foo)"
  (multiple-value-bind (lisp-name alien-name) (pick-lisp-and-alien-names name)
    (with-auxiliary-alien-types env
      (let ((alien-type (parse-alien-type type env)))
        `(eval-when (:compile-toplevel :load-toplevel :execute)
           ,@(when *new-auxiliary-types*
               `((%def-auxiliary-alien-types ',*new-auxiliary-types*
                                             (sb-c:source-location))))
           (%define-alien-variable ',lisp-name
                                   ',alien-name
                                   ',alien-type
                                   (sb-c:source-location)))))))

;;; Do the actual work of DEFINE-ALIEN-VARIABLE.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %define-alien-variable (lisp-name alien-name type location)
    (setf (info :variable :kind lisp-name) :alien)
    (setf (info :variable :where-from lisp-name) :defined)
    (setf (info :variable :alien-info lisp-name)
          (make-heap-alien-info :type type
                                :alien-name alien-name
                                :datap t))
    (setf (info :source-location :variable lisp-name) location)
    lisp-name))

(defun alien-value (symbol)
  "Return the value of the alien variable bound to SYMBOL. Signals an
error if SYMBOL is not bound to an alien variable, or if the alien
variable is undefined."
  (%heap-alien (or (info :variable :alien-info symbol)
                   (error 'unbound-variable :name symbol))))

(defmacro extern-alien (name type &environment env)
  "Return the value of the external alien variable NAME of TYPE
  without having to define it with DEFINE-ALIEN-VARIABLE. Signals
  UNDEFINED-ALIEN-ERROR if the external variable does not exist.
  SETFable."
  (let* ((name (if (and env (constantp name env)) (constant-form-value name env) name))
         (alien-name (possibly-base-stringize
                      (etypecase name
                        (symbol (guess-alien-name-from-lisp-name name))
                        (string name))))
         (alien-type (parse-alien-type type env))
         (datap (not (alien-fun-type-p alien-type))))
    `(%alien-value (foreign-symbol-sap ,alien-name ,datap) 0 ',alien-type)))

#-sb-thread
(defvar sb-c:*alien-stack-pointer* 0)

;;; Allow callback struct returns to signal that inner WITH-ALIEN
;;; forms should defer *alien-stack-pointer* cleanup. When a callback
;;; returns a struct by value, the struct is typically constructed
;;; using WITH-ALIEN. Without this mechanism, the WITH-ALIEN cleanup
;;; would run before the struct data is copied to the return area,
;;; causing corruption.
;;;
;;; WITH-OUTER-ALIEN-STACK-CLEANUP establishes a lexical marker (via
;;; symbol-macrolet) that WITH-ALIEN detects during its macroexpansion
;;; using macroexpand-1.
(defmacro with-outer-alien-stack-cleanup (&body body)
  "Establish an outer *alien-stack-pointer* binding and signal to inner WITH-ALIEN
   forms that they should skip their own cleanup. Used by callback struct returns."
  `(symbol-macrolet ((%in-outer-alien-stack-cleanup-context% t))
     (let ((sb-c:*alien-stack-pointer* sb-c:*alien-stack-pointer*))
       ,@body)))

#+(or x86-64 arm64)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun maybe-extract-alien-funcall-into (form alien-type var env)
    "Transform (alien-funcall func args...) to (alien-funcall-into func sap args...).
   Returns transformed form or NIL if not applicable."
    (declare (ignore env))
    ;; Form must be (alien-funcall func-expr args...)
    (when (and (consp form)
               (eq (car form) 'alien-funcall)
               (alien-record-type-p alien-type))
      (let ((func-expr (second form))
            (args (cddr form)))
        `(alien-funcall-into ,func-expr ,var ,@args)))))

(defmacro with-alien (bindings &body body &environment env)
  "Establish some local alien variables of dynamic extent.
  Each of BINDINGS is of the form:

       VAR TYPE [ ALLOCATION ] [ INITIAL-VALUE | EXTERNAL-NAME ]

   `ALLOCATION` should be one of:

     - :LOCAL (the default): The alien is allocated on the stack, and
       has dynamic extent.

     - :EXTERN: No alien is allocated, but `VAR` is established as a
       local name for the external alien given by `EXTERNAL-NAME`.

  `VAR`s are established as symbol-macros; the bindings have lexical
  scope, and may be assigned with SETQ or SETF.

  The WITH-ALIEN macro also establishes a new scope for named
  structures and unions. Any TYPE specified for a variable may contain
  named structure or union types with the slots specified. Within the
  lexical scope of the binding specifiers and body, a locally defined
  foreign structure type `FOO` can be referenced by its name using
  `(STRUCT FOO)`.

  When a foreign function returns a structure by value, using
  ALIEN-FUNCALL as the `INITIAL-VALUE` allows the returned struct to
  be stack-allocated directly into the local variable's storage,
  avoiding heap allocation:

      (with-alien ((result (struct point)
                           (alien-funcall
                            (extern-alien \"make_point\"
                                          (function (struct point) double double))
                            1.0d0 2.0d0)))
        (values (slot result 'x) (slot result 'y)))"
  ;; FIXME:
  ;;      :STATIC
  ;;        The alien is allocated on the heap, and has infinite extent. The alien
  ;;        is allocated at load time, so the same piece of memory is used each time
  ;;        this form executes.
  (let (bind-alien-stack-pointer)
    (with-auxiliary-alien-types env
      (dolist (binding (reverse bindings))
        (destructuring-bind
            (symbol type &optional opt1 (opt2 nil opt2p))
            binding
          (let* ((alien-type (parse-alien-type type env))
                 (datap (not (alien-fun-type-p alien-type))))
            (multiple-value-bind (allocation initial-value)
                (if opt2p
                    (values opt1 opt2)
                    (case opt1
                      (:extern
                       (values opt1 (guess-alien-name-from-lisp-name symbol)))
                      (:static
                       (values opt1 nil))
                      (t
                       (values :local opt1))))
              (setf body
                    (ecase allocation
                      #+nil
                      (:static
                       (let ((sap
                               (make-symbol (concatenate 'string "SAP-FOR-"
                                                         (symbol-name symbol)))))
                         `((let ((,sap (load-time-value (%make-alien ...))))
                             (declare (type system-area-pointer ,sap))
                             (symbol-macrolet
                                 ((,symbol (sap-alien ,sap ,type)))
                               ,@(when initial-value
                                   `((setq ,symbol ,initial-value)))
                               ,@body)))))
                      (:extern
                       `((symbol-macrolet
                             ((,symbol
                                (%alien-value
                                 (foreign-symbol-sap ,initial-value ,datap) 0 ,alien-type)))
                           ,@body)))
                      (:local
                       (let* ((var (gensym "VAR"))
                              (info (make-local-alien-info :type alien-type))
                              ;; Try to optimize alien-funcall initializer
                              (funcall-into-form
                               #+(or x86-64 arm64)
                               (and initial-value
                                    (maybe-extract-alien-funcall-into
                                     initial-value alien-type var env))
                               #-(or x86-64 arm64)
                               nil)
                              (initval (if (and initial-value (not funcall-into-form))
                                           (gensym "INITVAL")))
                              (inner-body
                                `((note-local-alien-type ',info ,var)
                                  (symbol-macrolet ((,symbol (local-alien ',info ,var)))
                                    ,@(cond
                                        (funcall-into-form
                                         `(,funcall-into-form ,@body))
                                        (initial-value
                                         `((setq ,symbol ,initval) ,@body))
                                        (t body)))))
                              (body-forms
                                (if initval
                                    `((let ((,initval ,initial-value))
                                        ,@inner-body))
                                    inner-body)))
                         (setf bind-alien-stack-pointer t)
                         `((let ((,var (make-local-alien ',info)))
                             ,@body-forms))))))))))
      (verify-local-auxiliaries-okay)
      `(symbol-macrolet ((&auxiliary-type-definitions&
                           ,(append *new-auxiliary-types*
                                    (auxiliary-type-definitions env))))
         ,@(cond
             ;; When in callback struct return context, skip the binding.
             ;; The outer WITH-OUTER-ALIEN-STACK-CLEANUP already established
             ;; a single *alien-stack-pointer* binding that will clean up all
             ;; allocations after the struct is copied to the result area.
             ;; Detect this by checking for the %in-outer-alien-stack-cleanup-context%
             ;; symbol-macrolet marker in the lexical environment.
             ((and bind-alien-stack-pointer
                   (nth-value 1 (macroexpand-1 '%in-outer-alien-stack-cleanup-context% env)))
              body)
             (bind-alien-stack-pointer
              ;; The LET IR1-translator will actually turn this into
              ;; RESTORING-NSP on #-c-stack-is-control-stack to avoid
              ;; expanding into non-standard special forms.
              ;; And the LET has to look exactly like this, not LET*
              ;; and no other bindings.
              `((let ((sb-c:*alien-stack-pointer* sb-c:*alien-stack-pointer*))
                  ,@body)))
             (t
              body))))))

;;;; runtime C values that don't correspond directly to Lisp types

(defmethod print-object ((value alien-value) stream)
  ;; Don't use ":TYPE T" here - TYPE-OF isn't what we want.
  (print-unreadable-object (value stream)
    (format stream "~S ~S #X~8,'0X ~S ~/sb-impl:print-type-specifier/"
            'alien-value
            :sap (sap-int (alien-value-sap value))
            :type (unparse-alien-type (alien-value-type value)))))

(declaim (inline null-alien))
(defun null-alien (alien)
  "See if ALIEN (which must be an alien pointer) is `\\\\NULL`."
  (zerop (sap-int (alien-sap alien))))

(defmacro sap-alien (sap type &environment env)
  "Convert the SYSTEM-AREA-POINTER SAP to an ALIEN of the specified
  TYPE (not evaluated). TYPE must be pointer-like (foreign pointer,
  array, or record type)."
  (let ((alien-type (parse-alien-type type env)))
    (if (eq (compute-alien-rep-type alien-type) 'system-area-pointer)
        `(%sap-alien ,sap ',alien-type)
        (error "cannot make an alien of type ~S out of a SAP" type))))

(defun alien-sap (alien)
  "Return a SYSTEM-AREA-POINTER pointing to ALIEN's data.
  ALIEN must be of some foreign pointer, array, or record type."
  (declare (type alien-value alien))
  (alien-value-sap alien))

;;;; allocation/deallocation of heap aliens

(defmacro make-alien (type &optional size &environment env)
  "Allocate an alien of type TYPE in foreign heap, and return an alien
pointer to it. The allocated memory is not initialized, and may
contain garbage. The memory is allocated using `malloc(3)`, so it can
be passed to foreign functions which use `free(3)`, or released using
FREE-ALIEN.

For alien stack allocation, see macro WITH-ALIEN.

The TYPE argument is not evaluated. If SIZE is supplied, how it is
interpreted depends on TYPE:

* When TYPE is a foreign array type, an array of that type is
  allocated, and a pointer to it is returned. Note that you must use
  DEREF to first access the array through the pointer.

    If supplied, SIZE is used as the first dimension for the array.

* When TYPE is any other foreign type, then an object for that type is
  allocated, and a pointer to it is returned. So
  (MAKE-ALIEN INT) returns a (* INT).

    If SIZE is specified, then a block of that many objects is
    allocated, with the result pointing to the first one.

Examples:

    (defvar *foo* (make-alien (array char 10)))
    (type-of *foo*)                   ; => (alien (* (array (signed 8) 10)))
    (setf (deref (deref *foo*) 0) 10) ; => 10

    (make-alien char 12)              ; => (alien (* (signed 8)))"
  (let ((alien-type (if (alien-type-p type)
                        type
                        (parse-alien-type type env))))
    (multiple-value-bind (size-expr element-type)
        (if (alien-array-type-p alien-type)
            (let ((dims (alien-array-type-dimensions alien-type)))
              (cond
                (size
                 (unless dims
                   (error
                    "cannot override the size of zero-dimensional arrays"))
                 (when (constantp size)
                   (setf alien-type
                         (make-alien-array-type
                          :dimensions (cons (constant-form-value size) (cdr dims))
                          :element-type (alien-array-type-element-type alien-type)
                          :bits (alien-type-bits alien-type)
                          :alignment (alien-type-alignment alien-type)))))
                (dims
                 (setf size (car dims)))
                (t
                 (setf size 1)))
              (values `(* ,size ,@(cdr dims))
                      (alien-array-type-element-type alien-type)))
            (values (or size 1) alien-type))
      (let ((bits (alien-type-bits element-type))
            (alignment (alien-type-alignment element-type)))
        (unless bits
          (error "The size of ~S is unknown."
                 (unparse-alien-type element-type)))
        (unless alignment
          (error "The alignment of ~S is unknown."
                 (unparse-alien-type element-type)))
        ;; This is the one place where the %SAP-ALIEN note is quite
        ;; undesirable, in most uses of MAKE-ALIEN the %SAP-ALIEN
        ;; cannot be optimized away.
        `(locally (declare (muffle-conditions compiler-note))
           ;; FIXME: Do we really need the ASH/+7 here after ALIGN-OFFSET?
           (%sap-alien (%make-alien (* ,(ash (+ 7 (align-offset bits alignment)) -3)
                                       (the index ,size-expr)))
                       ',(make-alien-pointer-type :to alien-type)))))))

(defun malloc-error (bytes)
  (error 'simple-storage-condition
         :format-control "~A: malloc() of ~S bytes failed."
         :format-arguments (list (strerror (get-errno)) bytes)))

;;; Allocate a block of memory at least BYTES bytes long and return a
;;; system area pointer to it.
(declaim (inline %make-alien))
(defun %make-alien (bytes)
  (declare (type index bytes)
           (optimize (sb-c:alien-funcall-saves-fp-and-pc 0)))
  (let ((sap (alien-funcall (extern-alien "malloc"
                                          (function system-area-pointer size-t))
                            bytes)))
    (if (and (eql 0 (sap-int sap)) (not (eql 0 bytes)))
        (malloc-error bytes)
        sap)))

#+c-stack-is-control-stack
(declaim (inline invoke-with-saved-fp))
;;; On :c-stack-is-control-stack platforms, this DEFUN must appear prior to the
;;; first cross-compile-time use of ALIEN-FUNCALL, the transform of which is
;;; an invocation of INVOKE-WITH-SAVED-FP, which should be inlined.
#+c-stack-is-control-stack
(defun invoke-with-saved-fp (fn)
  (declare (muffle-conditions compiler-note)
           (optimize (speed 3)))
  ;; No need to link to the previous value, it can be fetched from the binding stack.
  (let ((*saved-fp* (sb-c::current-fp-fixnum)))
    (funcall fn)))

(declaim (inline free-alien))
(defun free-alien (alien)
  "Dispose of the storage pointed to by ALIEN. The ALIEN must have been
allocated by MAKE-ALIEN, MAKE-ALIEN-STRING or `malloc(3)`."
  (alien-funcall (extern-alien "free" (function (values) system-area-pointer))
                 (alien-sap alien))
  nil)

(declaim (type (function * (values system-area-pointer index))
               %make-alien-string))
(defun %make-alien-string (string &key (start 0) end
                                       (external-format :default)
                                       (null-terminate t))
  ;; FIXME: This is slow. We want a function to get the length of the
  ;; encoded string so we can allocate the foreign memory first and
  ;; encode directly there.
  (let* ((octets (string-to-octets string
                                   :start start :end end
                                   :external-format external-format
                                   :null-terminate null-terminate))
         (count (length octets))
         (buf (%make-alien count)))
    (sb-kernel:copy-ub8-to-system-area octets 0 buf 0 count)
    (values buf count)))

(defun make-alien-string (string &rest rest
                                 &key (start 0) end
                                      (external-format :default)
                                      (null-terminate t))
  "Copy part of STRING delimited by START and END into freshly
allocated foreign memory, freeable using `free(3)` or FREE-ALIEN.
Returns the allocated string as a (* CHAR) alien, and the number of
bytes allocated as secondary value.

The string is encoded using EXTERNAL-FORMAT. If NULL-TERMINATE is
true (the default), the alien string is terminated by an additional
null byte."
  (declare (ignore start end external-format null-terminate))
  (multiple-value-bind (sap bytes)
      (apply #'%make-alien-string string rest)
    (values (%sap-alien sap (parse-alien-type '(* char) nil))
            bytes)))

(define-compiler-macro make-alien-string (&rest args)
  `(multiple-value-bind (sap bytes) (%make-alien-string ,@args)
     (values (%sap-alien sap ',(parse-alien-type '(* char) nil))
             bytes)))

;;;; the SLOT operator

;;; Find the field named SLOT, or die trying.
(defun slot-or-lose (type slot)
  (declare (type alien-record-type type)
           (type symbol slot))
  (or (find slot (alien-record-type-fields type)
            :key #'alien-record-field-name)
      (error "There is no slot named ~S in ~S." slot type)))

;;; Extract the value from the named slot from the record ALIEN. If
;;; ALIEN is actually a pointer, then DEREF it first.
(defun slot (alien slot)
  "Extract the value of the slot named SLOT from a foreign STRUCT or
  UNION ALIEN. If ALIEN is a pointer to a structure or union, then it
  is automatically dereferenced. SETFable.

  Note that SLOT is evaluated, and need not be a compile-time
  constant (but only constant slot accesses are efficiently compiled)."
  (declare (type alien-value alien)
           (type symbol slot))
  (let ((type (alien-value-type alien)))
    (etypecase type
      (alien-pointer-type
       (slot (deref alien) slot))
      (alien-record-type
       (let ((field (slot-or-lose type slot)))
         (%alien-value (alien-value-sap alien)
                       (alien-record-field-offset field)
                       (alien-record-field-type field)))))))

;;; Deposit the value in the specified slot of the record ALIEN. If
;;; the ALIEN is really a pointer, DEREF it first. The compiler uses
;;; this when it can't figure out anything better.
(defun %set-slot (alien slot value)
  (declare (type alien-value alien)
           (type symbol slot))
  (let ((type (alien-value-type alien)))
    (etypecase type
      (alien-pointer-type
       (%set-slot (deref alien) slot value))
      (alien-record-type
       (let ((field (slot-or-lose type slot)))
         (setf (%alien-value (alien-value-sap alien)
                             (alien-record-field-offset field)
                             (alien-record-field-type field))
               value))))))

;;; Compute the address of the specified slot and return a pointer to it.
(defun %slot-addr (alien slot)
  (declare (type alien-value alien)
           (type symbol slot))
  (let ((type (alien-value-type alien)))
    (etypecase type
      (alien-pointer-type
       (%slot-addr (deref alien) slot))
      (alien-record-type
       (let* ((field (slot-or-lose type slot))
              (offset (alien-record-field-offset field))
              (field-type (alien-record-field-type field)))
         (%sap-alien (sap+ (alien-sap alien) (/ offset sb-vm:n-byte-bits))
                     (make-alien-pointer-type :to field-type)))))))

;;;; the DEREF operator

;;; This function does most of the work of the different DEREF
;;; methods. It returns two values: the type and the offset (in bits)
;;; of the referred-to alien.
(defun deref-guts (alien indices)
  (declare (type alien-value alien)
           (type list indices)
           (values alien-type integer))
  (let ((type (alien-value-type alien)))
    (etypecase type
      (alien-pointer-type
       (when (cdr indices)
         (error "too many indices when DEREF'ing ~S: ~W"
                type
                (length indices)))
       (let ((element-type (alien-pointer-type-to type)))
         (values element-type
                 (if indices
                     (* (align-offset (alien-type-bits element-type)
                                      (alien-type-alignment element-type))
                        (car indices))
                     0))))
      (alien-array-type
       (unless (= (length indices) (length (alien-array-type-dimensions type)))
         (error "incorrect number of indices when DEREF'ing ~S: ~W"
                type (length indices)))
       (labels ((frob (dims indices offset)
                  (if (null dims)
                      offset
                      (frob (cdr dims) (cdr indices)
                        (+ (if (zerop offset)
                               0
                               (* offset (car dims)))
                           (car indices))))))
         (let ((element-type (alien-array-type-element-type type)))
           (values element-type
                   (* (align-offset (alien-type-bits element-type)
                                    (alien-type-alignment element-type))
                      (frob (alien-array-type-dimensions type)
                        indices 0)))))))))

;;; Dereference the alien and return the results.
(defun deref (alien &rest indices)
  "Dereference an ALIEN pointer or array. When dereferencing a pointer,
  an optional single index can be specified to give the equivalent of
  C pointer arithmetic; this index is scaled by the size of the type
  pointed to. When dereferencing an array, the number of indices must
  be the same as the number of dimensions in the array type. SETFable."
  (declare (type alien-value alien)
           (type list indices))
  (multiple-value-bind (target-type offset) (deref-guts alien indices)
    (%alien-value (alien-value-sap alien)
                  offset
                  target-type)))

(defun %set-deref (alien value &rest indices)
  (declare (type alien-value alien)
           (type list indices))
  (multiple-value-bind (target-type offset) (deref-guts alien indices)
    (setf (%alien-value (alien-value-sap alien)
                        offset
                        target-type)
          value)))

(defun %deref-addr (alien &rest indices)
  (declare (type alien-value alien)
           (type list indices))
  (multiple-value-bind (target-type offset) (deref-guts alien indices)
    (%sap-alien (sap+ (alien-value-sap alien) (/ offset sb-vm:n-byte-bits))
                (make-alien-pointer-type :to target-type))))

;;;; accessing heap alien variables

(defun %heap-alien (info)
  (declare (type heap-alien-info info))
  (%alien-value (heap-alien-info-sap info)
                0
                (heap-alien-info-type info)))

(defun %set-heap-alien (info value)
  (declare (type heap-alien-info info))
  (setf (%alien-value (heap-alien-info-sap info)
                      0
                      (heap-alien-info-type info))
        value))

(defun %heap-alien-addr (info)
  (declare (type heap-alien-info info))
  (%sap-alien (heap-alien-info-sap info)
              (make-alien-pointer-type :to (heap-alien-info-type info))))

;;;; accessing local aliens

(defun make-local-alien (info)
  ;; Without the compiler, every local alien is in memory.
  (setf (local-alien-info-force-to-memory-p info) t)
  (let* ((type (local-alien-info-type info))
         (alien-sap (%make-alien (ceiling (alien-type-bits type) 8)))
         (alien (%sap-alien alien-sap (make-alien-pointer-type :to type))))
    (finalize
     alien
     (lambda ()
       (alien-funcall
        (extern-alien "free" (function (values) system-area-pointer))
        alien-sap))
     :dont-save t)
    alien))

(defun note-local-alien-type (info alien)
  (declare (ignore info alien))
  nil)

(defun local-alien (info alien)
  (declare (ignore info))
  (deref alien))

(defun %set-local-alien (info alien value)
  (declare (ignore info))
  (setf (deref alien) value))

(define-setf-expander local-alien (&whole whole info alien)
  (let ((value (gensym))
        (info-var (gensym))
        (alloc-tmp (gensym))
        (info (if (and (consp info)
                       (eq (car info) 'quote))
                  (second info)
                  (error "Something is wrong; local-alien-info not found: ~S"
                         whole))))
    (values nil
            nil
            (list value)
            `(if (%local-alien-forced-to-memory-p ',info)
                 (%set-local-alien ',info ,alien ,value)
                   (let* ((,info-var ',(local-alien-info-type info))
                          (,alloc-tmp (deport-alloc ,value ,info-var)))
                     (maybe-with-pinned-objects (,alloc-tmp) (,(local-alien-info-type info))
                       (setf ,alien (deport ,alloc-tmp ,info-var)))))
            whole)))

(defun %local-alien-forced-to-memory-p (info)
  (local-alien-info-force-to-memory-p info))

(defun %local-alien-addr (info alien)
  (declare (type local-alien-info info))
  (unless (local-alien-info-force-to-memory-p info)
    (error "~S isn't forced to memory. Something went wrong." alien))
  alien)


;;;; the ADDR macro

(defmacro addr (expr &environment env)
  "Return an Alien pointer to the data addressed by EXPR,
  which must be a foreign variable, a call to DEREF or SLOT, or a use
  of EXTERN-ALIEN."
  (let ((form (%macroexpand expr env)))
    (or (typecase form
          (cons
           (case (car form)
             (slot
              (cons '%slot-addr (cdr form)))
             (deref
              (cons '%deref-addr (cdr form)))
             (%heap-alien
              (cons '%heap-alien-addr (cdr form)))
             (local-alien
              (let ((info (let ((info-arg (second form)))
                            (and (consp info-arg)
                                 (eq (car info-arg) 'quote)
                                 (second info-arg)))))
                (unless (local-alien-info-p info)
                  (error "Something is wrong, LOCAL-ALIEN-INFO not found: ~S"
                         form))
                (setf (local-alien-info-force-to-memory-p info) t))
              (cons '%local-alien-addr (cdr form)))))
          (symbol
           (let ((kind (info :variable :kind form)))
             (when (eq kind :alien)
               `(%heap-alien-addr ',(info :variable :alien-info form))))))
        (error "~S is not a valid L-value." form))))

(push '("SB-ALIEN" define-alien-type-class define-alien-type-method)
      *!removable-symbols*)


;;;; the CAST macro

(defmacro cast (alien type &environment env)
  "Convert ALIEN to an Alien of the specified TYPE (not evaluated).
  Both types must be Alien array, pointer or function types.

  Note that the resulting Lisp foreign variable object is not EQ to
  the argument, but it points to the same foreign memory address."
  `(%cast ,alien ',(parse-alien-type type env)))

(defun %cast (alien target-type)
  (declare (type alien-value alien)
           (type alien-type target-type)
           (optimize (safety 2)))
  (if (or (alien-pointer-type-p target-type)
          (alien-array-type-p target-type)
          (alien-fun-type-p target-type))
      (let ((alien-type (alien-value-type alien)))
        (if (or (alien-pointer-type-p alien-type)
                (alien-array-type-p alien-type)
                (alien-fun-type-p alien-type))
            (naturalize (alien-value-sap alien) target-type)
            (error "~S cannot be casted." alien)))
      (error "cannot cast to alien type ~S" (unparse-alien-type target-type))))

;;;; the ALIEN-SIZE macro

(defmacro alien-size (type &optional (units :bits) &environment env)
  "Return the size of the alien type TYPE. UNITS specifies the units to
   use and can be either :BITS, :BYTES, or :WORDS."
  (let* ((alien-type (parse-alien-type type env))
         (bits (alien-type-bits alien-type)))
    (if bits
        (values (ceiling bits
                         (ecase units
                           (:bits 1)
                           (:bytes sb-vm:n-byte-bits)
                           (:words sb-vm:n-word-bits))))
        (error "unknown size for alien type ~S"
               (unparse-alien-type alien-type)))))

;;;; NATURALIZE, DEPORT, EXTRACT-ALIEN-VALUE, DEPOSIT-ALIEN-VALUE

;;; There is little cost to making an interpreted function,
;;; however it is even better if we can share the function object,
;;; especially with sb-fasteval which avoids work on repeated invocations.
;;; sb-eval doesn't optimize its IR in the same way,
;;; but this is still a boon from a memory consumption stance.
;;;
;;; GLOBALDB-SXHASHOID serves as a nice hash function for this purpose anyway.
;;; Arguably we could key the cache off the internalized alien-type object
;;; which induced creation of an interpreted lambda, rather than the s-expr,
;;; but we'd need to get the TYPE and the method {NATURALIZE, DEPORT, etc} here,
;;; so it would be a more invasive change.
;;;
(defun-cached (coerce-to-interpreted-function
               :hash-bits 8 :hash-function #'globaldb-sxhashoid)
    ((lambda-form equal))
  (let (#+(or sb-eval sb-fasteval)
        (*evaluator-mode* :interpret))
    (coerce lambda-form 'function)))

(defun naturalize (alien type)
  (declare (type alien-type type))
  (funcall (coerce-to-interpreted-function (compute-naturalize-lambda type))
           alien type))

(defun deport (value type)
  (declare (type alien-type type))
  (funcall (coerce-to-interpreted-function (compute-deport-lambda type))
           value type))

(defun deport-alloc (value type)
  (declare (type alien-type type))
  (funcall (coerce-to-interpreted-function (compute-deport-alloc-lambda type))
           value type))

(defun %alien-value (sap offset type)
  (declare (type system-area-pointer sap)
           (type unsigned-byte offset)
           (type alien-type type))
  (funcall (coerce-to-interpreted-function (compute-extract-lambda type))
           sap offset type))

(defun (setf %alien-value) (value sap offset type)
  (declare (type system-area-pointer sap)
           (type unsigned-byte offset)
           (type alien-type type))
  (funcall (coerce-to-interpreted-function (compute-deposit-lambda type))
           value sap offset type))

;;;; ALIEN-FUNCALL, DEFINE-ALIEN-ROUTINE

(defun alien-funcall (alien &rest args)
  "Call the foreign function ALIEN with ARGS and return its C return value
  as a Lisp value. ALIEN's foreign type specifies the argument and
  result types. ALIEN is typically an EXTERN-ALIEN or a value defined
  with DEFINE-ALIEN-ROUTINE.

  The type of ALIEN must be `(ALIEN (FUNCTION ...))` or `(ALIEN
  (* (FUNCTION ...)))`. The function type is used to determine how to
  call the function (as though it was declared with a prototype). The
  type need not be known at compile time, but only known-type calls
  are efficiently compiled.

  On x86-64 and ARM64 systems, structures may be passed and returned
  by value. The implementation follows the System V AMD64 / Microsoft
  x64 and AAPCS64 specifications, respectively.

  Here is an example which allocates a `(STRUCT FOO)`, calls a foreign
  function to initialize it, then returns a Lisp vector of all
  the `(* (STRUCT FOO))` objects filled in by the foreign call:

      ;; Allocate a foo on the stack.
      (with-alien ((f (struct foo)))
        ;; Call some C function to fill in foo fields.
        (alien-funcall (extern-alien \"mangle_foo\" (function void (* foo)))
                       (addr f))
        ;; Find how many foos to use by getting the A field.
        (let* ((num (slot f 'a))
               (result (make-array num)))
          ;; Get a pointer to the array so that we don't have to keep extracting it:
          (with-alien ((a (* (array (* (struct foo)) 100)) (addr (slot f 'b))))
            ;; Loop over the first N elements and stash them in the result vector.
            (dotimes (i num)
              (setf (svref result i) (deref (deref a) i)))
            ;; Voila.
            result)))"
  (declare (type alien-value alien))
  (let ((type (alien-value-type alien)))
    (typecase type
      (alien-pointer-type
       (apply #'alien-funcall (deref alien) args))
      (alien-fun-type
       (unless (= (length (alien-fun-type-arg-types type))
                  (length args))
         (error "wrong number of arguments for ~S~%expected ~W, got ~W"
                type
                (length (alien-fun-type-arg-types type))
                (length args)))
       (let ((stub (alien-fun-type-stub type)))
         (unless stub
           (setf stub
                 (let ((fun (gensym "FUN"))
                       (parms (make-gensym-list (length args))))
                   (compile nil
                            `(lambda (,fun ,@parms)
                               (declare (optimize (sb-c:insert-step-conditions 0)))
                               (declare (type (alien ,type) ,fun))
                               (alien-funcall ,fun ,@parms)))))
           (setf (alien-fun-type-stub type) stub))
         (apply stub alien args)))
      (t
       (error "~S is not an alien function." alien)))))

#+(or x86-64 arm64)
(defun alien-funcall-into (alien result-buffer &rest args)
  "Call the foreign function ALIEN, writing the struct result to RESULT-BUFFER.
Returns no values.

RESULT-BUFFER should be a SYSTEM-AREA-POINTER to appropriately sized memory.
Only supported on x86-64 and ARM64.

Here is an example that calls a C function returning a struct, writing
the result to a stack-allocated buffer:

    (define-alien-type nil (struct point (x double) (y double)))

    (with-alien ((result (struct point)))
      (alien-funcall-into
       (extern-alien \"make_point\"
                     (function (struct point) double double))
       (alien-sap (addr result))
       1.0d0 2.0d0)
      (values (slot result 'x) (slot result 'y)))"
  (declare (type alien-value alien)
           (type system-area-pointer result-buffer))
  (let ((type (alien-value-type alien)))
    (unless (alien-fun-type-p type)
      (error "~S is not an alien function." alien))
    (unless (= (length (alien-fun-type-arg-types type))
               (length args))
      (error "wrong number of arguments for ~S~%expected ~W, got ~W"
             type
             (length (alien-fun-type-arg-types type))
             (length args)))
    (let ((stub (alien-fun-type-into-stub type)))
      (unless stub
        (setf stub
              (let ((fun (gensym "FUN"))
                    (buf (gensym "BUF"))
                    (parms (make-gensym-list (length args))))
                (compile nil
                         `(lambda (,fun ,buf ,@parms)
                            (declare (optimize (sb-c:insert-step-conditions 0)))
                            (declare (type (alien ,(unparse-alien-type type)) ,fun))
                            (declare (type system-area-pointer ,buf))
                            (alien-funcall-into ,fun ,buf ,@parms)))))
        (setf (alien-fun-type-into-stub type) stub))
      (apply stub alien result-buffer args))))

(defmacro define-alien-routine (name result-type
                                     &rest args
                                     &environment lexenv)
  "Define a foreign interface function for the routine with the specified NAME.
Also automatically DECLAIM the FTYPE of the defined function. The
semantics of the actual call are the same as for ALIEN-FUNCALL.

As is the case with DEFINE-ALIEN-VARIABLE, no UNDEFINED-ALIEN-ERROR
may be signaled at time of definition, but when the function is
called.

This macro is a convenience for automatically generating Lisp
interfaces to simple foreign functions. The primary feature is the
parameter style specification, which translates the C
pass-by-reference idiom into additional return values.

NAME may be either a string, a symbol, or a list of the
form `(<FOREIGN-NAME-STRING> <LISP-NAME-SYMBOL>)`.

RESULT-TYPE is the alien type for the function return value. VOID may be
used to specify a function with no result.

ARGS is a list of `(ARG-NAME ARG-TYPE &OPTIONAL STYLE)` elements.
`ARG-NAME` is a symbol that names the argument, primarily for
documentation. `ARG-TYPE` is the C type of the argument.

`STYLE` specifies the way that the argument is passed:

- :IN: An :IN argument is simply passed by value. The value to be
  passed is obtained from argument(s) to the interface function. No
  values are returned for :IN arguments. This is the default mode.

- :OUT: A pass-by-reference output value. The specified argument type
  must be a pointer to a fixed sized object. An object of the correct
  size is allocated on the stack, and its address is passed to the
  foreign function. When the function returns, the contents of this
  location are returned as one of the values of the Lisp function (and
  the location is automatically deallocated). :OUT and :IN-OUT cannot
  be used with pointers to arrays, records or functions.

- :COPY: This is similar to :IN, except that the argument values are
  stored on the stack, and a pointer to the object is passed instead
  of the value itself.

- :IN-OUT: This is a combination of :OUT and :COPY. A pointer to the
  argument is passed, with the object being initialized from the
  supplied argument and the return value being determined by accessing
  the object on return.

> _Note_: Any efficiency-critical foreign interface function should be
> inline expanded, which can be done by preceding the
> DEFINE-ALIEN-ROUTINE call with:
>
>     (declaim (inline lisp-name))
>
> In addition to avoiding the Lisp call overhead, this allows
> pointers, word-integers and floats to be passed using unboxed
> representations, avoiding consing.

Consider the C function `cfoo` with the following calling
convention:

    void
    cfoo (str, a, i)
        char *str;
        char *a; /* update */
        int *i; /* out */
    {
      /* body of cfoo(...) */
    }

This can be described by the following call to DEFINE-ALIEN-ROUTINE:

    (define-alien-routine \"cfoo\" void
      (str c-string)
      (a char :in-out)
      (i int :out))

The Lisp function `cfoo` will have two arguments (`str` and `a`) and
two return values (`a` and `i`)."
  (binding* (((lisp-name alien-name) (pick-lisp-and-alien-names name))
             ;; The local name is uninterned so that we don't preclude
             ;;   (defconstant kill 9)
             ;;   (define-alien-routine "kill" int (pid int) (sig int))
             ;; which, if we didn't hide the local name, would get:
             ;;  "Attempt to bind a constant variable with SYMBOL-MACROLET: KILL"
             (local-name (copy-symbol lisp-name)))
    (collect ((docs) (lisp-args) (lisp-arg-types)
              (lisp-result-types
               (cond ((eql result-type 'void)
                      ;; What values does a function return, if it
                      ;; returns no values? Exactly one - NIL. -- APD,
                      ;; 2003-03-02
                      (list 'null))
                     (t
                      ;; FIXME: Check for VALUES.
                      (list `(alien ,result-type)))))
              (arg-types) (alien-vars)
              (alien-args) (results))
      (dolist (arg args)
        (cond ((stringp arg)
               (docs arg))
              ((eq arg '&optional)
               (arg-types arg))
              (t
               (destructuring-bind (name type &optional (style :in)) arg
                 (unless (member style '(:in :copy :out :in-out))
                   (error "bogus argument style ~S in ~S" style arg))
                 (when (and (member style '(:out :in-out))
                            (typep (parse-alien-type type lexenv)
                                   'alien-pointer-type))
                   (error "can't use :OUT or :IN-OUT on pointer-like type:~%  ~S"
                          type))
                 (let (arg-type)
                   (cond ((eq style :in)
                          (setq arg-type type)
                          (alien-args name))
                         (t
                          (setq arg-type `(* ,type))
                          (if (eq style :out)
                              (alien-vars `(,name ,type))
                              (alien-vars `(,name ,type ,name)))
                          (alien-args `(addr ,name))))
                   (arg-types arg-type)
                   (unless (eq style :out)
                     (lisp-args name)
                     (lisp-arg-types t
                                     ;; FIXME: It should be something
                                     ;; like `(ALIEN ,ARG-TYPE), except
                                     ;; for we also accept SAPs where
                                     ;; pointers are required.
                                     )))
                 (when (or (eq style :out) (eq style :in-out))
                   (results name)
                   (lisp-result-types `(alien ,type)))))))
      `(progn
         ;; The theory behind this automatic DECLAIM is that (1) if
         ;; you're calling C, static typing is what you're doing
         ;; anyway, and (2) such a declamation can be (especially for
         ;; alien values) both messy to do by hand and very important
         ;; for performance of later code which uses the return value.
         (declaim (ftype (function ,(lisp-arg-types)
                                   ;; c-string also accepts aliens and
                                   ;; byte-arrays, but on output it
                                   ;; produces strings.
                                   (values ,@(substitute '(or simple-string null)
                                                         '(alien c-string)
                                                         (lisp-result-types)
                                                         :test #'equal) &optional))
                         ,lisp-name))
         (defun ,lisp-name ,(lisp-args)
           ,@(docs)
           (with-alien
            ((,local-name (function ,result-type ,@(arg-types))
                         :extern ,alien-name)
             ,@(alien-vars))
             ,@(if (eq 'void result-type)
                   `((alien-funcall ,local-name ,@(alien-args))
                     (values nil ,@(results)))
                   `((values (alien-funcall ,local-name ,@(alien-args))
                             ,@(results))))))))))

(defun alien-typep (object type)
  "Return T iff OBJECT is an alien of type TYPE."
  (let ((lisp-rep-type (compute-lisp-rep-type type)))
    (if lisp-rep-type
        (typep object lisp-rep-type)
        (and (alien-value-p object)
             (alien-subtype-p (alien-value-type object) type)))))

(defun alien-value-typep (object type)
  (when (alien-value-p object)
    (alien-subtype-p (alien-value-type object) type)))

(defun alien-void-type-p (type)
  (and (alien-values-type-p type) (not (alien-values-type-values type))))

;;; Assert that two important types aren't messed up
(eval-when (:compile-toplevel)
  (flet ((check-size (tag)
           (let ((alien-type (parse-alien-type `(struct ,tag) nil)))
             (unless (= (alien-type-bits alien-type)
                        (* (symbol-value (package-symbolicate "SB-UNIX" "SIZEOF-" tag))
                           sb-vm:n-byte-bits))
               (error "(STRUCT ~S) has unexpected size" tag)))))
    (check-size 'sb-unix::timespec)
    (check-size 'sb-unix::timeval)))

;;; The overhead of Lisp may make the distinction between memmove() and memcpy()
;;; irrelevant, but we may as well promise that the ranges don't overlap when one
;;; of them is a freshly consed string, for example.
(declaim (inline sb-impl::memcpy))
(define-alien-routine ("memcpy" sb-impl::memcpy) system-area-pointer
  (dest system-area-pointer)
  (src system-area-pointer)
  (n sb-unix::size-t))
