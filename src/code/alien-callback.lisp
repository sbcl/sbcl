;;;; This file contains parts of the ALIEN implementation that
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

;;; These are supposed to be external in SB-ALIEN, but the export gets
;;; lost (as this is now a warm-loaded file).
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export (intern "DEFINE-ALIEN-CALLABLE" "SB-ALIEN")
          "SB-ALIEN")
  (export (intern "ALIEN-CALLABLE-FUNCTION" "SB-ALIEN")
          "SB-ALIEN")
  (export (intern "ALIEN-CALLABLE" "SB-ALIEN")
          "SB-ALIEN")
  (export (intern "WITH-ALIEN-CALLABLE" "SB-ALIEN")
          "SB-ALIEN"))

;;;; ALIEN CALLBACKS
;;;;
;;;; See "Foreign Linkage / Callbacks" in the SBCL Internals manual.

(declaim (type simple-vector *alien-callbacks* *alien-callback-functions*))

(define-load-time-global *alien-callbacks* (make-array 32 :initial-element nil)
  "The callback aliens, or NIL for an entry that was never used.")

(defun alien-callback-index (alien)
  (and alien (position alien *alien-callbacks* :test #'eq)))

(eval-when (:compile-toplevel :load-toplevel :execute)
(defun parse-alien-fun-type (result-type typed-lambda-list env)
  (parse-alien-type
   `(function ,result-type ,@(mapcar #'second typed-lambda-list))
   env)))

(defmacro alien-lambda2 (result-type typed-lambda-list &body body
                                                       &environment env)
  ;; LET keeps EVAL from calling the function below.
  `(let ()
     (sb-c::alien-callback ',(parse-alien-fun-type result-type typed-lambda-list env)
                           (lambda ,(mapcar #'first typed-lambda-list) ,@body))))

;;; Only interpreted code calls this, the compiler transforms it.
(defun sb-c::alien-callback (type function)
  (let ((args (make-gensym-list (length (alien-fun-type-arg-types type))))
        (doc (documentation function 'function)))
    (funcall (compile nil `(lambda (function)
                             (sb-c::%alien-callback
                              ,type (lambda ,args
                                      ,@(and doc (list doc))
                                      (funcall (the function function) ,@args)))))
             function)))

(defglobal *invalid-alien-callback*
    (alien-lambda2 void () (error "Invalid alien callback called.")))

(define-load-time-global *alien-callback-functions*
    (make-array 32 :initial-element *invalid-alien-callback*)
  "The Lisp functions of the aliens with the same index. The entries with
*INVALID-ALIEN-CALLBACK* are free.")

;;; Protects changes to both vectors.
(define-load-time-global *alien-callback-lock*
    (sb-thread:make-mutex :name "alien callbacks"))

(defun alien-callback-function (alien)
  (let ((index (alien-callback-index alien)))
    (and index (aref *alien-callback-functions* index))))

(defun (setf alien-callback-function) (function alien)
  (with-system-mutex (*alien-callback-lock*)
    (let ((index (alien-callback-index alien)))
      (aver index)
      (setf (aref *alien-callback-functions* index) function))))

(defun adjustable-sap (sap)
  #+x86-64
  (with-pinned-objects (sap)
    (setf (sap-ref-32 (int-sap (sb-kernel:get-lisp-obj-address sap))
                      (- 4 sb-vm:other-pointer-lowtag))
          (truly-the (unsigned-byte 32)
                     (sap- sap (int-sap sb-vm:static-space-start)))))
  sap)

(defun make-callback-stub (index)
  (let ((segment (sb-assem:make-segment)))
    ;; The runtime wants the offset of the function in the vector.
    (sb-vm::assemble-callback-stub
     segment (- (ash (+ index sb-vm:vector-data-offset) sb-vm:word-shift)
                sb-vm:other-pointer-lowtag))
    (sb-assem:finalize-segment segment)
    (let* ((buffer (sb-assem:segment-buffer segment))
           (vector #-darwin-jit
                   (make-static-vector (length buffer)
                                       :element-type '(unsigned-byte 8)
                                       :initial-contents buffer)
                   #+darwin-jit
                   (sb-vm::make-static-code-vector (length buffer) buffer)))
      #+(or x86-64 ppc64-elfv1) (sb-vm::fixup-callback-stub vector)
      #-(or x86 x86-64)
      (alien-funcall (extern-alien "os_flush_icache"
                                   (function void system-area-pointer unsigned-long))
                     (vector-sap vector) (length buffer))
      ;; The vector is static, so sap-taking is safe.
      ;; Skip 8 bytes for KCFI type ID on 2 supported architectures.
      (adjustable-sap (sap+ (vector-sap vector) (or #+(or arm64 x86-64) 8 0))))))

(defun grow-alien-callbacks ()
  (let ((size (length *alien-callbacks*)))
    (flet ((grow (vector initial-element)
             (adjust-array vector (* size 2) :initial-element initial-element)))
      (setf *alien-callbacks* (grow *alien-callbacks* nil)
            *alien-callback-functions* (grow *alien-callback-functions*
                                             *invalid-alien-callback*)))
    size))

(defun %alien-callback-alien (type function)
  (with-system-mutex (*alien-callback-lock*)
    (let* ((index (or (position *invalid-alien-callback* *alien-callback-functions*
                                :test #'eq)
                      (grow-alien-callbacks)))
           (old (aref *alien-callbacks* index))
           (sap (if old (alien-sap old) (make-callback-stub index))))
      (setf (aref *alien-callback-functions* index) function
            (aref *alien-callbacks* index) (%sap-alien sap type)))))

(defun alien-callback-p (alien)
  "Return true if the alien is associated with a Lisp-side callback."
  (alien-callback-index alien))

;;; Invalidate the alien function ALIEN allocated by Lisp and allow
;;; its entry point to be reused.
(defun free-alien-callable (alien)
  (let ((function (with-system-mutex (*alien-callback-lock*)
                    (let ((index (alien-callback-index alien)))
                      (and index
                           (shiftf (aref *alien-callback-functions* index)
                                   *invalid-alien-callback*))))))
    (cond ((not function)
           (error "Trying to free a callable alien ~A not allocated by Lisp." alien))
          ((eq function *invalid-alien-callback*)
           (error "Double free of callable alien ~A." alien)))))

;;; Needed for old versions of CFFI.
(defmacro alien-lambda (result-type typed-lambda-list &body body
                                                      &environment env)
  `(%alien-callback-alien ',(parse-alien-fun-type result-type typed-lambda-list env)
                          (alien-lambda2 ,result-type ,typed-lambda-list ,@body)))

;;;; Alien callables

(define-load-time-global *alien-callables* (make-hash-table :test #'eq)
    "Map from Lisp symbols to the alien callable functions they name.")

(defmethod documentation ((object alien-value) (doc-type (eql 'alien-callable)))
  (let ((function (alien-callback-function object)))
    (when function
      (documentation function 'function))))

(defmethod (setf documentation) (new-value (object alien-value)
                                 (doc-type (eql 'alien-callable)))
  (let ((function (alien-callback-function object)))
    (when function
      (setf (documentation function 'function) new-value))))

(defmethod documentation ((name symbol) (doc-type (eql 'alien-callable)))
  (documentation (alien-callable-function name) doc-type))

(defmethod (setf documentation) (new-value (name symbol)
                                 (doc-type (eql 'alien-callable)))
  (setf (documentation (alien-callable-function name) doc-type)
        new-value))

(defun %define-alien-callable (name function alien-fun-type)
  (declare (type symbol name)
           (type function function))
  (flet ((register-new-callable ()
           (setf (gethash name *alien-callables*)
                 (%alien-callback-alien alien-fun-type function))))
    (let ((existing (alien-callable-function name)))
      (if existing
          (let ((old-type (alien-value-type existing)))
            ;; TODO: Use a weaker predicate like the CMUCL
            ;; COMPATIBLE-FUNCTION-TYPES-P.
            (cond ((alien-type-= old-type alien-fun-type)
                   (setf (alien-callback-function existing) function))
                  (t
                   (let ((e (format nil "~
Attempt to redefine alien callable with incompatible return type.
   Old type was: ~A
    New type is: ~A" old-type alien-fun-type))
                         (c (format nil "~
Create new alien callable (old alien callable gets freed).")))
                     (cerror c e)
                     ;; In this order, or the new one would reuse the entry
                     ;; point of the old one.
                     (prog1 (register-new-callable)
                       (free-alien-callable existing))))))
          (register-new-callable)))))

(defmacro define-alien-callable (name result-type typed-lambda-list
                                 &body body
                                 &environment env)
  "Define an alien function which can be called by alien code. The alien
function returned by (ALIEN-CALLABLE-FUNCTION NAME) expects alien
arguments of the specified `ARG-TYPE`s and returns an alien of type
RESULT-TYPE.

TYPED-LAMBDA-LIST is a list of `(ARG-NAME ARG-TYPE)` elements, and
BODY is `{DOC-STRING} {DECL}* {FORM}*`.

If (ALIEN-CALLABLE-FUNCTION NAME) already exists, its value is not
changed (though it is arranged that an updated version of the Lisp
callable function will be called, provided that the new type and the
existing type are compatible). This feature allows for incremental
redefinition of callable functions."
  (multiple-value-bind (lisp-name alien-name)
      (pick-lisp-and-alien-names name)
    (declare (ignore alien-name))
    (let ((fun-type (parse-alien-fun-type result-type typed-lambda-list env)))
      `(%define-alien-callable
        ',lisp-name
        (alien-lambda2 ,result-type ,typed-lambda-list
          ,@body)
        ',fun-type))))

(defmacro with-alien-callable (definitions
                               &body body
                               &environment env)
  "Establish some local alien functions.
  Each element of DEFINITIONS is of the form:

      NAME RESULT-TYPE {(ARG-NAME ARG-TYPE)}* {DOC-STRING} {DECL}* {FORM}*

  The resulting alien callable value has dynamic extent."
  (collect ((bindings)
            (declarations)
            (cleanup))
    (dolist (definition definitions)
      (destructuring-bind (name result-type typed-lambda-list &body body)
          definition
        (let ((fun-type (parse-alien-fun-type result-type
                                              typed-lambda-list
                                              env)))
          (bindings `(,name (%alien-callback-alien
                             ',fun-type
                             (alien-lambda2 ,result-type ,typed-lambda-list
                               ,@body))))
          (declarations `(declare ((alien ,fun-type) ,name)))
          (cleanup `(free-alien-callable ,name)))))
    `(let ,(bindings)
       ,@(declarations)
       (unwind-protect (progn ,@body)
         ,@(cleanup)))))

(defun alien-callable-function (name)
  "Return the alien callable function associated with NAME."
  (gethash name *alien-callables*))

(defun make-alien-callable-function-unbound (name)
  "Make NAME in the alien callable namespace unbound and frees the
callable designated by the alien."
  (multiple-value-bind (lisp-name alien-name)
      (pick-lisp-and-alien-names name)
    (declare (ignore alien-name))
    (let ((alien (alien-callable-function lisp-name)))
      (when alien
        (free-alien-callable alien)))
    (remhash lisp-name *alien-callables*)))

(defun initialize-alien-callable-symbol (name)
  "Initialize the alien symbol named by NAME with its alien callable
function value."
  (multiple-value-bind (lisp-name alien-name)
      (pick-lisp-and-alien-names name)
    (setf (%alien-value (foreign-symbol-sap alien-name t)
                        0
                        (make-alien-pointer-type))
          (cast (alien-callable-function lisp-name) (* t)))))

#+(and linux (or arm64 x86-64))
(progn
;;; Support for a cutting-edge design for lisp callbacks that can be invoked from
;;; KCFI-hardened (kernel control-flow-integrity) foreign code. Since calculation of
;;; a type ID is known only to the C compiler, the best we can do is to copy
;;; the ID of a compatible C function. (An ID is a 32-bit int produced by taking the
;;; lower half of xxHash64 from a C++ mangled typename.)

;;; This variable holds an alist of (CALLABLE-NAME . ALIEN-INDEX) where the car is the symbol
;;; naming the alien-callable object to modify, and the cdr is the alien linkage index
;;; of the alien function whose ID to take.
(defglobal *kcfi-type-ids-to-copy* nil)

;;; Return the actual address of alien function at INDEX, unless it is UNDEFINED-ALIEN-TRAMP
;;; in which case return NIL.
(defun alien-function-definedp (index)
  ;; Passing T for DATAP - despite being a function, not data - gets the address of the
  ;; word holding the jump target. Passing NIL would get the address that Lisp should jump
  ;; to into the table itself, which we don't want.
  (let* ((linkage-addr (sb-vm::alien-linkage-index-to-addr index t))
         (jump-target (sap-ref-word (int-sap linkage-addr) 0)))
    (unless (= (sb-fasl:get-asm-routine 'sb-vm::undefined-alien-tramp) jump-target)
      jump-target)))

;;; Copy a KCFI type ID from a compatible C function into an alien-callable. In foreign code
;;; compiled with -fsanitize=kcfi it is otherwise illegal to call through a function pointer
;;; into Lisp. Mismatch of the type ID raises SIGILL.
(defun copy-kcfi-type-id (callable-name alien-index)
  (binding* ((my-sap (alien-sap (alien-callable-function callable-name)))
             (definedp (alien-function-definedp alien-index) :exit-if-null))
    ;; both #+arm64 and #+x86-64 place the ID at -4 from the entry address
    (setf (sap-ref-32 my-sap -4) (sap-ref-32 (int-sap definedp) -4))))

(fmakunbound 'reinstall-kcfi-type-ids)
(defun reinstall-kcfi-type-ids ()
  (dolist (pair *kcfi-type-ids-to-copy*)
    (copy-kcfi-type-id (car pair) (cdr pair)))))

;;; The way you use this is:
;;;   (ENSURE-KCFI-CALLABLE 'my-alien-callable "my_c_dummy")
;;; and in C++:
;;;   extern "C" { return_type my_c_dummy(arg_type) {return something;} }
(eval-when (:compile-toplevel :load-toplevel :execute)
  (export 'sb-alien-internals::ensure-kcfi-callable 'sb-alien-internals))
(defun ensure-kcfi-callable (callable-name copy-id-from)
  (declare (ignorable callable-name copy-id-from))
  ;; On arm64 mac this would fail because it tries to write into static code space.
  #+(and linux (or arm64 x86-64))
  (let ((alien-index (sb-impl::ensure-alien-linkage-index copy-id-from nil)))
    (copy-kcfi-type-id callable-name alien-index)
    ;; if the CALLABLE-NAME was valid, then preserve the association
    (with-system-mutex ((hash-table-lock (car sb-sys:*linkage-info*)))
      (acond ((assoc callable-name *kcfi-type-ids-to-copy*)
              (rplacd it alien-index))
             (t
              (push (cons callable-name alien-index) *kcfi-type-ids-to-copy*))))))

;;; Changing the entry point of an alien linkage table entry allows testing without
;;; the foreign library, or mocking of foreign routines. This is more powerful than
;;; encapsulatig a function defined via DEFINE-ALIEN-ROUTINE because it catches uses
;;; from bare (ALIEN-FUNCALL (EXTERN-ALIEN "f" ...)) and WITH-ALIEN.
;;; Note also that a nonexistent foreign function can be "overridden".
#+(or arm64 x86-64)
(progn
;; Not officially part of SB-ALIEN: interface, but need to protect from tree-shaker.
(export 'sb-alien-internals::override-alien-linkage-entrypoint 'sb-alien-internals)
(defun sb-alien-internals::override-alien-linkage-entrypoint (c-name new-value)
  (let* ((linkage-index (sb-impl::ensure-alien-linkage-index c-name nil))
         (new-jump-address
          (etypecase new-value
            (string (int-sap (find-foreign-symbol-address new-value)))
            (symbol (alien-sap (gethash new-value sb-alien::*alien-callables*)))
            (integer (int-sap new-value))))
         (address-of-jump-address
          ;; Access the linkage index as if data, even though it's a function- this computes
          ;; the address of the word in the linkage space which needs to get overwritten.
          ;; Computing as a function would get the immutable address within the space.
          (int-sap (sb-vm::alien-linkage-index-to-addr linkage-index t))) ; datap = T
         (original-jump-address (sap-ref-word address-of-jump-address 0)))
    (setf (sap-ref-sap address-of-jump-address 0) new-jump-address)
    (cons address-of-jump-address original-jump-address))))

(in-package "SB-THREAD")
;;; Call the callback again in a thread that is now known to Lisp.
#+sb-thread
(defun call-alien-callback (frame)
  (alien-funcall (extern-alien "callback_in_foreign_thread"
                               (function void system-area-pointer))
                 (sb-vm::descriptor-sap frame)))

#+sb-thread
(defun enter-foreign-callback (frame)
  (declare (inline !make-foreign-thread make-mutex))
  (dx-let ((startup-info (vector nil ; trampoline is not applicable
                                 nil ; cell in *STARTING-THREADS* is not applicable
                                 nil ; *SESSION* is not applicable
                                 #'call-alien-callback
                                 (list frame)
                                 nil nil))) ; sigmask + fpu state bits
    ;; Must not try to update consing histogram since *CURRENT-THREAD* is unbound
    (declare (optimize (sb-c::instrument-consing 0)))
    (let ((thread
           (init-thread-local-storage
            (!make-foreign-thread
             (current-thread-sap-int)
             #+unix (sap-int (sb-vm::current-thread-offset-sap sb-vm::thread-os-thread-slot))
             (alien-funcall (extern-alien "sb_get_os_thread_id" (function unsigned-int)))
             startup-info))))
      (update-all-threads (thread-primitive-thread thread) thread)
      (run))))
