;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(defpackage :sb-introspect-test
  (:import-from #:test-util #:with-test)
  (:use "SB-INTROSPECT" "CL"))

(in-package :sb-introspect-test)

;; When running the tests which query for a function type, sb-interpreter
;; can return an answer if there were type declarations for the arguments,
;; except that return type is always unknown. The compiler returns a
;; definitive answer, and sb-eval always answers with just FUNCTION.
(defun expect-wild-return-type-p (f)
  (declare (ignorable f))
  (or #+sb-fasteval (typep f 'sb-kernel:interpreted-function)))

(with-test (:name :function-lambda-list.1)
  (assert (equal (multiple-value-list (function-lambda-list 'cl-user::one))
                 '((cl-user::a cl-user::b cl-user::c) nil))))

(with-test (:name :function-lambda-list.1a)
  (assert (equal (multiple-value-list (function-lambda-list 'cl-user::0-debug))
                 '(() t))))

(with-test (:name :function-lambda-list.2)
  (assert (equal (multiple-value-list (function-lambda-list 'the))
                 '((sb-c::value-type sb-c::form) nil))))

(with-test (:name :function-lambda-list.3)
  (assert (equal (multiple-value-list
                  (function-lambda-list #'(sb-pcl::slow-method cl-user::j (t))))
                 '((sb-pcl::method-args sb-pcl::next-methods) nil))))

(with-test (:name :macro-lambda-list.1)
  (assert (equal (function-lambda-list (defmacro macro-lambda-list.1-m (x b)
                                         `(,x ,b)))
                 '(x b))))

(with-test (:name :deftype-lambda-list.1)
  (assert (equal (multiple-value-list (deftype-lambda-list 'cl-user::0-debug-type))
                 '(nil nil))))

(defmacro interpret (form)
  `(let ((sb-ext:*evaluator-mode* :interpret))
     (eval ',form)))

#+sb-eval
(with-test (:name :macro-lambda-list.2)
  (assert (equal (function-lambda-list (interpret (defmacro macro-lambda-list.2-m (x)
                                                    x)))
                 '(x))))

(with-test (:name :macro-lambda-list.3)
  (assert (equal (function-lambda-list (defmacro macro-lambda-list.1-m (x &optional (b "abc"))
                                         `(,x ,b)))
                 '(x &optional (b "abc")))))

(with-test (:name :macro-lambda-list.4)
  (assert (equal (function-lambda-list (defmacro macro-lambda-list.1-m (x &key (b "abc"))
                                         `(,x ,b)))
                 '(x &key (b "abc")))))

(with-test (:name definition-source.1 :skipped-on :no-source-locs)
  #+sb-devel
  (assert (consp (find-definition-sources-by-name 'vectorp :vop)))
  (assert (consp (find-definition-sources-by-name 'check-type :macro))))

(with-test (:name :definition-source-plist.1)
  (let* ((source (find-definition-source #'cl-user::one))
         (plist (definition-source-plist source))
         (pathname (definition-source-pathname source)))
    ;; the full pathname isn't important
    (assert (equalp (pathname-name pathname) "TEST"))
    (assert (or (= (definition-source-file-write-date source)
                   (file-write-date pathname))
                ;; this env var can cause the preceding = comparison to fail.
                (not (null (sb-ext:posix-getenv "SOURCE_DATE_EPOCH")))))
    (assert (equal (getf plist :test-outer) "OUT"))))

;;; The behavior of :SOURCE-PLIST on nested WITH-COMPILATION-UNIT
;;; is to append. This is documented in source/compiler/main
(with-test (:name :definition-source-plist.2)
    (let ((plist (definition-source-plist
                     (find-definition-source #'cl-user::four))))
      (assert (equal (getf plist :test-outer) "OUT"))
      (assert (equal (getf plist :test-inner) "IN"))))

(defun matchp (object form-number)
  (let ((ds (sb-introspect:find-definition-source object)))
    (and (pathnamep (sb-introspect:definition-source-pathname ds))
         (= form-number
            (first (sb-introspect:definition-source-form-path ds))))))

(defun matchp-name (type object form-number)
  (let ((ds (car (sb-introspect:find-definition-sources-by-name object type))))
    (and (pathnamep (sb-introspect:definition-source-pathname ds))
         (= form-number
            (first (sb-introspect:definition-source-form-path ds))))))

(defun matchp-length (type object form-numbers)
  (let ((ds (sb-introspect:find-definition-sources-by-name object type)))
    (= (length ds) form-numbers)))

(with-test (:name :find-source-stuff.1)
  (assert (matchp-name :function 'cl-user::one 2)))

(with-test (:name :find-source-stuff.2)
  (assert (matchp #'cl-user::one 2)))

(with-test (:name find-source-stuff.3 :skipped-on :no-source-locs)
  (assert (matchp-name :generic-function 'cl-user::two 3)))

(with-test (:name find-source-stuff.4 :skipped-on :no-source-locs)
  (assert (matchp (car (sb-mop:generic-function-methods #'cl-user::two)) 4)))

(with-test (:name find-source-stuff.5 :skipped-on :no-source-locs)
  (assert (matchp-name :variable 'cl-user::*a* 8)))

(with-test (:name find-source-stuff.6 :skipped-on :no-source-locs)
  (assert (matchp-name :variable 'cl-user::*b* 9)))

(with-test (:name find-source-stuff.7 :skipped-on :no-source-locs)
  (assert (matchp-name :class 'cl-user::a 10)))

(with-test (:name find-source-stuff.8 :skipped-on :no-source-locs)
  (assert (matchp-name :condition 'cl-user::b 11)))

(with-test (:name find-source-stuff.9 :skipped-on :no-source-locs)
  (assert (matchp-name :structure 'cl-user::c 12)))

(with-test (:name :find-source-stuff.10)
  (assert (matchp-name :function 'cl-user::make-c 12)))

(with-test (:name :find-source-stuff.11)
  (assert (matchp-name :function 'cl-user::c-e 12)))

(with-test (:name find-source-stuff.12 :skipped-on :no-source-locs)
  (assert (matchp-name :structure 'cl-user::d 13)))

(with-test (:name :find-source-stuff.13)
  (assert (matchp-name :function 'cl-user::make-d 13)))

(with-test (:name :find-source-stuff.14)
  (assert (matchp-name :function 'cl-user::d-e 13)))

(with-test (:name find-source-stuff.15 :skipped-on :no-source-locs)
  (assert (matchp-name :package 'cl-user::e 14)))

(with-test (:name find-source-stuff.16 :skipped-on :no-source-locs)
  (assert (matchp-name :symbol-macro 'cl-user::f 15)))

(with-test (:name find-source-stuff.17 :skipped-on :no-source-locs)
  (assert (matchp-name :type 'cl-user::g 16)))

(with-test (:name find-source-stuff.18 :skipped-on :no-source-locs)
  (assert (matchp-name :constant 'cl-user::+h+ 17)))

(with-test (:name :find-source-stuff.19)
  (assert (matchp-length :method 'cl-user::j 2)))

(with-test (:name :find-source-stuff.20)
  (assert (matchp-name :macro 'cl-user::l 20)))

(with-test (:name :find-source-stuff.21)
  (assert (matchp-name :compiler-macro 'cl-user::m 21)))

(with-test (:name :find-source-stuff.22)
  (assert (matchp-name :setf-expander 'cl-user::n 22)))

(with-test (:name :find-source-stuff.23)
  (assert (matchp-name :function '(setf cl-user::o) 23)))

(with-test (:name find-source-stuff.24 :skipped-on :no-source-locs)
  (assert (matchp-name :method '(setf cl-user::p) 24)))

(with-test (:name :find-source-stuff.25)
  (assert (matchp-name :macro 'cl-user::q 25)))


(with-test (:name find-source-stuff.26 :skipped-on :no-source-locs)
  (assert (matchp-name :method-combination 'cl-user::r 26)))


(with-test (:name :find-source-stuff.27)
  (assert (matchp-name :setf-expander 'cl-user::s 27)))

(with-test (:name :find-source-stuff.28)
  (let ((fin (make-instance 'sb-mop:funcallable-standard-object)))
    (sb-mop:set-funcallable-instance-function fin #'cl-user::one)
    (assert (matchp fin 2))))

(with-test (:name :find-source-stuff.29)
  (unwind-protect
       (progn
         (sb-profile:profile cl-user::one)
         (assert (matchp-name :function 'cl-user::one 2)))
    (sb-profile:unprofile cl-user::one)))

(with-test (:name :find-source-stuff.30)
  ;; Test finding a type that isn't one
  (assert (not (find-definition-sources-by-name 'fboundp :type))))

(with-test (:name :find-source-stuff.31)
  (assert (matchp-name :function 'cl-user::compile-time-too-fun 28)))

(load "../contrib/sb-introspect/load-test.lisp")
(with-test (:name :find-source-stuff.32)
  (assert (matchp-name :function 'cl-user::loaded-as-source-fun 3)))

(with-test (:name find-source-stuff.33 :skipped-on :no-source-locs)
  (assert (matchp-name :variable 'cl-user::**global** 29)))

(defun definition-source-text (name type)
  (let* ((source (car (find-definition-sources-by-name name type)))
         (*features* (append *features* sb-impl:+internal-features+))
         (*read-suppress* t))
    (with-open-file (stream (translate-logical-pathname
                             (definition-source-pathname source)))
      (loop repeat (first (definition-source-form-path source))
            do (read stream))
      (with-output-to-string (text)
        (read (make-echo-stream stream text))))))

(with-test (:name :sbcl-source-form-path :skipped-on :no-source-locs)
  ;; This test has to be skipped if LPN translations don't exist.
  ;; They don't if you build on a host that purposely randomizes its namestrings.
  ;; Well, to be precise: they would exist, but if you want repeatable builds,
  ;; you have to _remove_ all translations, otherwise you might see:
  ;; (logical-pathname-translations "SYS") =>
  ;; (("SYS:SRC;**;*.*.*" #P"/build/work/{arbitrary-string}/{blahblah}/src/**/*.*")
  ;;  ...)
  ;; and not only is that string completely opaque and unhelpful, it is different for
  ;; each build machine and build step, and can not be accessed by developers.
  ;; It is better to have _no_ translations than incorrect translations.
  (when (logical-pathname-translations "SYS")
    ;; If the SB-C:JUMP-TABLE vop does not exist then CASE-BODY will never call
    ;; EXPAND-STRUCT-TYPECASE so tree-shaker drops %TYPECASE-INDEX
    ;; and OPTIMIZE-%TYPECASE-INDEX and BUILD-SEALED-STRUCT-TYPECASE-MAP.
    (dolist (name (remove nil `(,(find-symbol "BUILD-SEALED-STRUCT-TYPECASE-MAP" "SB-IMPL")
                                sb-thread:condition-wait)))
      (assert (search (format nil "(defun ~(~a~) " name)
                      (definition-source-text name :function))))))

;;; Check wrt. interplay of generic functions and their methods.

(defgeneric xuuq (gf.a gf.b          &rest gf.rest &key gf.k-X))
(defmethod  xuuq ((m1.a number) m1.b &rest m1.rest &key gf.k-X m1.k-Y m1.k-Z)
  (declare (ignore m1.a m1.b m1.rest gf.k-X m1.k-Y m1.k-Z))
  'm1)
(defmethod  xuuq ((m2.a string) m2.b &rest m2.rest &key gf.k-X m1.k-Y m2.k-Q)
  (declare (ignore m2.a m2.b m2.rest gf.k-X m1.k-Y m2.k-Q))
  'm2)

;; XUUQ's lambda list should look similiar to
;;
;;    (GF.A GF.B &REST GF.REST &KEY GF.K-X M1.K-Z M1.K-Y M2.K-Q)
;;
(with-test (:name :gf-interplay.1)
  (multiple-value-bind (llks required optional rest keys aux more)
      (sb-int:parse-lambda-list (function-lambda-list #'xuuq))
    (assert (equal required '(gf.a gf.b)))
    (assert (null optional))
    (assert (eq (car rest) 'gf.rest))
    (assert (sb-int:ll-kwds-keyp llks))
    (assert (member 'gf.k-X keys))
    (assert (member 'm1.k-Y keys))
    (assert (member 'm1.k-Z keys))
    (assert (member 'm2.k-Q keys))
    (assert (not (sb-int:ll-kwds-allowp llks)))
    (assert (null aux))
    (assert (null more))))

;;; Check what happens when there's no explicit DEFGENERIC.

(defmethod kroolz (r1 r2 &optional opt &aux aux)
  (declare (ignore r1 r2 opt aux))
  'kroolz)

(with-test (:name :gf-interplay.2)
  (assert (equal (function-lambda-list #'kroolz) '(r1 r2 &optional opt))))

;;;; Check correctness of DEFTYPE-LAMBDA-LIST.
(deftype foobar-type
    (&whole w &environment e r1 r2 &optional o &rest rest &key k1 k2 k3)
  (declare (ignore w e r1 r2 o rest k1 k2 k3)
           (sb-ext:muffle-conditions sb-kernel:&optional-and-&key-in-lambda-list))
  nil)

(with-test (:name :deftype-lambda-list.1)
  (assert (equal (multiple-value-list (deftype-lambda-list 'foobar-type))
                 '((r1 r2 &optional o &rest rest &key k1 k2 k3) t))))

(with-test (:name :deftype-lambda-list.2)
  (assert (equal (multiple-value-list (deftype-lambda-list (gensym)))
                 '(nil nil))))

;; ARRAY is a primitive type with associated translator function.
(with-test (:name :deftype-lambda-list.3)
  (assert (equal (multiple-value-list (deftype-lambda-list 'array))
                 '((&optional (sb-kernel::element-type '*) (sb-kernel::dimensions '*)) t))))

;; VECTOR is a primitive type that is defined by means of DEFTYPE.
(with-test (:name :deftype-lambda-list.4)
  (assert (equal (multiple-value-list (deftype-lambda-list 'vector))
                 '((&optional sb-kernel::element-type sb-kernel::size) t))))

;;; Check correctness of METHOD-COMBINATION-LAMBDA-LIST
(with-test (:name :method-combination-lambda-list.1)
  (assert (null (method-combination-lambda-list 'standard))))

(with-test (:name :method-combination-lambda-list.2)
  (assert (equal (method-combination-lambda-list
                  (sb-mop:find-method-combination #'documentation 'cl-user::r nil))
                 '(&optional (sb-pcl::order :most-specific-first)))))

(declaim (sb-ext:muffle-conditions style-warning))
(define-method-combination long-form-mc (foo &rest args &key bar) ())

(with-test (:name :method-combination-lambda-list.3)
  (assert (equal (method-combination-lambda-list 'long-form-mc)
                 '(foo &rest args &key bar))))


;;; Test allocation-information

(defun tai (x kind info &key ignore)
  (multiple-value-bind (kind2 info2) (sb-introspect:allocation-information x)
    (unless (eq kind kind2)
      (error "wanted ~S, got ~S" kind kind2))
    (when (not (null ignore))
      (setf info2 (copy-list info2))
      (dolist (key ignore)
        (remf info2 key))
      (setf info (copy-list info))
      (dolist (key ignore)
        (remf info key)))
    (equal info info2)))


(with-test (:name :allocation-information.1)
  (assert (tai nil :heap '(:space :static))))

(with-test (:name :allocation-information.2)
  (assert (tai t :heap '(:space :static))))

#+immobile-space
(with-test (:name :allocation-information.2b)
  (assert (tai '*print-base* :heap '(:space :immobile))))

(with-test (:name :allocation-information.3)
  (assert (tai 42 :immediate nil)))

#+x86-64
(with-test (:name :allocation-information.3b)
  (assert (tai 42s0 :immediate nil)))

(with-test (:name :allocation-information.4
            ;; Ignored as per the comment above, even though it seems
            ;; unlikely that this is the right condition.
            :fails-on (or :ppc64 (and :sparc :gencgc)))
  (assert (tai (make-list 1) :heap
               `(:space :dynamic :boxed t :large nil)
               :ignore (list :page :pinned :generation :write-protected))))

(setq sb-ext:*evaluator-mode* :compile)
(sb-ext:defglobal *large-obj* nil)

#+(and generational (or riscv x86 x86-64 ppc loongarch64) (not win32) (not ubsan))
(progn
  (setq *print-array* nil)
  (setq *large-obj* (make-array (* sb-vm:gencgc-page-bytes 4)
                                :element-type '(unsigned-byte 8)))
  (sb-ext:gc :gen 1) ; Array won't move to a large unboxed page until GC'd
  (with-test (:name allocation-information.5
              :skipped-on :mark-region-gc) ; doesn't move to an unboxed page
    (assert (tai *large-obj* :heap
                 `(:space :dynamic :generation 1 :boxed nil :pinned nil :large t)
                 :ignore (list :page :write-protected)))))

(defun page-and-gen (thing)
  (let ((props (nth-value 1 (allocation-information thing))))
    (values (getf props :page)
            (getf props :generation))))

(defun assert-large-page/gen/boxedp (thing-name page gen boxedp)
  (sb-ext:gc :gen gen)
  (let ((props (nth-value 1 (allocation-information (symbol-value thing-name)))))
    ;; Don't leave any pointers to THING from the stack.
    ;; Without it, the next test iteration (after next GC) will fail.
    (sb-sys:scrub-control-stack)
    ;; Check that uncopyableness isn't due to pin,
    ;; or else the test proves nothing.
    (and (eq (getf props :pinned :missing) nil)
         (eq (getf props :large) t)
         (= (getf props :page) page)
         (= (getf props :generation) gen)
         (eq (getf props :boxed :missing) boxedp))))

(defun alloc-large-code ()
  ;; large objets have to have to be at least 4 GC pages
  (let ((bytes (* 4 sb-vm:gencgc-page-bytes)))
    ;; For 32-bit in order to force allocation into a large-object page, the currently
    ;; open code region has to be closed. Otherwise the allocation might fit in the region.
    #-64-bit
    (sb-alien:alien-funcall
     (sb-alien:extern-alien "gc_close_region"
                            (function sb-alien:void sb-alien:unsigned sb-alien:unsigned))
     (+ (* 3 3 sb-vm:n-word-bytes) ; KLUDGE: a region is 3 words, and code_region
                                        ; is the third in the array of regions
        (sb-sys:find-dynamic-foreign-symbol-address "gc_alloc_region"))
     7) ; KLUDGE: PAGE_TYPE_CODE
    ;; A legal code object needs >= 4 boxed words. Let's use 8
    (let ((object (sb-c:allocate-code-object nil 8 (- bytes (* 8 sb-vm:n-word-bytes)))))
      (setq *large-obj* object)
      ;; assert that it's large, otherwise the entire test is bogus
      (let ((props (nth-value 1 (allocation-information object))))
        (assert (getf props :large)))
      object)))
(compile 'alloc-large-code)

#+(and generational (not gc-stress))
(with-test (:name :allocation-information.6)
  ;; Remember, all tests run after all toplevel forms have executed,
  ;; so if this were (DEFGLOBAL *LARGE-CODE* ... ) or something,
  ;; the garbage collection explicitly requested for ALLOCATION-INFORMATION.5
  ;; would have already happened, and thus affected this test as well.
  ;; So we need to make the objects within each test,
  ;; while avoiding use of lexical vars that would cause conservative pinning.
  (multiple-value-bind (page gen) (page-and-gen (alloc-large-code))
    (declare (ignorable gen))
    (declare (notinline format))
    (format (make-string-output-stream) "~%")
    (assert (loop for i from 1 to sb-vm:+highest-normal-generation+
                  always (assert-large-page/gen/boxedp '*large-obj* page i t)))))
(sb-ext:defglobal *b* nil)
(sb-ext:defglobal *negb* nil)
(sb-ext:defglobal *small-bignum* nil)
(defun get-small-bignum-allocation-information ()
  (setq *small-bignum* (+ (+ *b* (ash 1 100)) *negb*))
  (nth-value 1 (allocation-information *small-bignum*)))

#-(or mark-region-gc gc-stress)
(with-test (:name :allocation-information.7)
  (locally
    (declare (notinline format))
    ;; Create a bignum using 4 GC pages
    (setq *b* (ash 1 (* sb-vm:gencgc-page-bytes sb-vm:n-byte-bits 4)))
    (setq *negb* (- *b*))
    (let ((props (get-small-bignum-allocation-information)))
      ;; *SMALL-BIGNUM* was created as a large boxed object
      (assert (eq (getf props :large) t))
      (assert (eq (getf props :boxed) t)))
    (multiple-value-bind (page gen) (page-and-gen *b*)
      (declare (ignore gen))
      (format (make-string-output-stream) "~%")
      (loop for i from 1 to sb-vm:+highest-normal-generation+
            do (assert (assert-large-page/gen/boxedp '*b* page i nil))
               (let ((props (nth-value 1 (allocation-information *small-bignum*))))
                 ;; Scrub away the ref to *small-bignum* by making a random call
                 (format (make-broadcast-stream) "~S" props)
                 ;; Assert that *SMALL-BIGNUM* got moved to a small unboxed page
                 (assert (not (getf props :pinned :fail)))
                 (assert (not (getf props :large :fail)))
                 (assert (not (getf props :boxed :fail))))))))

#+sb-thread
(progn
  (with-test (:name :allocation-information.thread.1
              :skipped-on :interpreter)
    (let ((x (list 1 2 3)))
      (declare (dynamic-extent x))
      (assert (tai x :stack sb-thread:*current-thread*))))

  (defun thread-tai ()
    (let ((x (list 1 2 3)))
      (declare (dynamic-extent x))
      (let ((child (sb-thread:make-thread
                    (lambda ()
                      (sb-introspect:allocation-information x)))))
        (equal (list :stack sb-thread:*current-thread*)
               (multiple-value-list (sb-thread:join-thread child))))))

  (with-test (:name :allocation-information.thread.2)
    (assert (thread-tai)))

  (defun thread-tai2 ()
    (let* ((sem (sb-thread:make-semaphore))
           (obj nil)
           (child (sb-thread:make-thread
                   (lambda ()
                     (let ((x (list 1 2 3)))
                       (declare (dynamic-extent x))
                       (setf obj x)
                       (sb-thread:wait-on-semaphore sem)))
                   :name "child")))
      (loop until obj)
      (unwind-protect
           (equal (list :stack child)
                  (multiple-value-list
                   (sb-introspect:allocation-information obj)))
        (sb-thread:signal-semaphore sem)
        (sb-thread:join-thread child))))

  (with-test (:name :allocation-information.thread.3)
    (assert (thread-tai2))))

;;;; Test FUNCTION-TYPE

(defun type-equal (typespec1 typespec2)
  (or (equal typespec1 typespec2)   ; TYPE= punts on &keywords in FTYPEs.
      (sb-kernel:type= (sb-kernel:values-specifier-type typespec1)
                       (sb-kernel:values-specifier-type typespec2))))

;; Functions

(declaim (ftype (function (integer &optional string) string) moon))
(defun moon (int &optional suffix)
  (concatenate 'string (princ-to-string int) suffix))

(with-test (:name :function-type.1)
  (assert (type-equal (function-type 'moon) (function-type #'moon)))
  (assert (type-equal (function-type #'moon)
                      '(function (integer &optional string)
                        (values string &rest t)))))

(defun sun (x y &key k1)
  (declare (fixnum x y))
  (declare (boolean k1))
  (declare (ignore x y k1))
  t)

(with-test (:name :function-type.2)
  (assert (type-equal (function-type 'sun) (function-type #'sun)))
  (assert (type-equal (function-type #'sun)
                      '(function (fixnum fixnum &key (:k1 (member nil t)))
                        (values (member t) &optional)))))

;; Local functions

(with-test (:name :function-type.5)
  (flet ((f (s)
           (declare (symbol s))
           (values (symbol-name s))))
    (assert (type-equal (function-type #'f)
                        (if (expect-wild-return-type-p #'f)
                            '(function (symbol) *)
                            '(function (symbol) (values #+sb-unicode simple-string
                                                        #-sb-unicode simple-base-string
                                                        &optional)))))))

;; Closures

(with-test (:name :function-type.6)
  (let ((x 10))
    (declare (fixnum x))
    (flet ((closure (y)
             (declare (fixnum y))
             (setq x (+ x y))))
      (assert (type-equal (function-type #'closure)
                          (if (expect-wild-return-type-p #'closure)
                              '(function (fixnum) *)
                              '(function (fixnum) (values fixnum &optional))))))))

;; Anonymous functions

(with-test (:name :function-type.7)
  (let ((f #'(lambda (x) (declare (fixnum x)) x)))
    (assert (type-equal (function-type f)
                        (if (expect-wild-return-type-p f)
                            '(function (fixnum) *)
                            '(function (fixnum) (values fixnum &optional)))))))

;; Interpreted functions

#+sb-eval
(with-test (:name :function-type.8)
  (assert (type-equal (function-type (interpret (lambda (x) (declare (fixnum x)) x)))
                      '(function (&rest t) *))))

;; Generic functions

(defgeneric earth (x y))

(with-test (:name :function-type+gfs.1)
  (assert (type-equal (function-type 'earth) (function-type #'earth)))
  (assert (type-equal (function-type 'earth) '(function (t t) *))))

;; Implicitly created generic functions.

;; (FUNCTION-TYPE 'MARS) => FUNCTION at the moment. (1.0.31.26)

;; See LP #520695.

(defmethod mars (x y) (+ x y))

#+nil
(with-test (:name :function-type+gfs.2)
  (assert (type-equal (function-type 'mars) (function-type #'mars)))
  (assert (type-equal (function-type 'mars) '(function (t t) *))))

(progn

  (defstruct (struct (:predicate our-struct-p)
                     (:copier copy-our-struct))
    (a 42 :type fixnum))

  (with-test (:name :function-type+defstruct.1)
    (assert (type-equal (function-type 'struct-a)
                        (function-type #'struct-a)))
    (assert (type-equal (function-type 'struct-a)
                        '(function (struct) (values fixnum &optional)))))

  (with-test (:name :function-type+defstruct.2)
    (assert (type-equal (function-type 'our-struct-p)
                        (function-type #'our-struct-p)))
    (assert (type-equal (function-type 'our-struct-p)
                        '(function (t) (values (member t nil) &optional)))))

  (with-test (:name :function-type+defstruct.3)
    (assert (type-equal (function-type 'copy-our-struct)
                        (function-type #'copy-our-struct)))
    (assert (type-equal (function-type 'copy-our-struct)
                        '(function (struct) (values struct &optional)))))

  (defstruct (typed-struct :named (:type list)
                           (:predicate typed-struct-p))
    (a 42 :type fixnum))

  (with-test (:name :function-type+defstruct.4)
    (assert (type-equal (function-type 'typed-struct-a)
                        (function-type #'typed-struct-a)))
    (assert (type-equal (function-type 'typed-struct-a)
                        '(function (list) (values fixnum &optional)))))

  (with-test (:name :function-type+defstruct.5)
    (assert (type-equal (function-type 'typed-struct-p)
                        (function-type #'typed-struct-p)))
    (assert (type-equal (function-type 'typed-struct-p)
                        '(function (t) (values (member t nil) &optional)))))

  )

;; SETF functions

(defun (setf sun) (value x y &key k1)
  (declare (boolean value))
  (declare (fixnum x y))
  (declare (boolean k1))
  (declare (ignore x y k1))
  value)

(with-test (:name :function-type+setf.1)
  (assert (type-equal (function-type '(setf sun))
                      (function-type #'(setf sun))))
  (assert (type-equal (function-type '(setf sun))
                      '(function ((member nil t)
                                  fixnum fixnum
                                  &key (:k1 (member nil t)))
                        (values (member nil t) &optional)))))

;; Misc

(with-test (:name :function-type+misc.1)
  (flet ((nullary ()))
    (assert (type-equal (function-type #'nullary)
                        (if (expect-wild-return-type-p #'nullary)
                            '(function () *)
                            '(function () (values null &optional)))))))

;;; Defstruct accessor, copier, and predicate

(with-test (:name :defstruct-fun-sources)
  (let ((copier (find-definition-source #'cl-user::copy-three))
        (accessor (find-definition-source #'cl-user::three-four))
        (predicate (find-definition-source #'cl-user::three-p)))
    (assert (equalp copier accessor))
    (assert (equalp copier predicate))
    (assert (equal "test.lisp"
                   (file-namestring (definition-source-pathname copier))))
    (assert (equal '(5)
                   (definition-source-form-path copier)))))

(with-test (:name :defstruct-fun-sources-by-name)
  (let ((copier (car (find-definition-sources-by-name 'cl-user::copy-three :function)))
        (accessor (car (find-definition-sources-by-name 'cl-user::three-four :function)))
        (predicate (car (find-definition-sources-by-name 'cl-user::three-p :function))))
    (assert (equalp copier accessor))
    (assert (equalp copier predicate))
    (assert (equal "test.lisp"
                   (file-namestring (definition-source-pathname copier))))
    (assert (equal '(5)
                   (definition-source-form-path copier)))))

(with-test (:name alien-type.1 :skipped-on :no-source-locs)
  (assert (matchp-name :alien-type 'cl-user::test-alien-type 30)))

(with-test (:name alien-type.2 :skipped-on :no-source-locs)
  (assert (matchp-name :alien-type 'cl-user::test-alien-struct 31)))

(with-test (:name alien-variable :skipped-on :no-source-locs)
  (assert (matchp-name :variable 'cl-user::test-alien-var 32)))

(with-test (:name alien-callable :skipped-on (:or (not :alien-callbacks) :no-source-locs))
  (assert (matchp-name :alien-callback 'cl-user::alien-comparator 33)))

(with-test (:name condition-slot-reader :skipped-on :no-source-locs)
  (assert (matchp-name :method 'cl-user::condition-slot-reader 34)))

(with-test (:name condition-slot-writer :skipped-on :no-source-locs)
  (assert (matchp-name :method 'cl-user::condition-slot-writer 34)))

(with-test (:name :function-with-a-local-function)
  (assert (eql (sb-introspect:definition-source-form-number
                (car (sb-introspect:find-definition-sources-by-name
                      'cl-user::with-a-local-function :function)))
               0)))

(with-test (:name :object-size)
  (assert (plusp (sb-introspect::object-size #'print-object))))

;;; ASDF.  I can't even.
(compile 'sb-introspect:map-root)
(defun list-pointees (x simple)
  (sb-int:collect ((result))
    (sb-introspect:map-root (lambda (obj) (result obj))
                            x :simple simple)
    (result)))
(defun count-pointees (x simple)
  (length (list-pointees x simple)))

;;; A closure points to its underlying function, all closed-over values,
;;; and possibly the closure's name.
(with-test (:name :map-root-closure-unnamed)
  (assert (eql (count-pointees (funcall (compile nil `(lambda (x) (lambda () x))) t) nil)
               2)))
;;; (SYMBOL-FUNCTION 'IF) is a named closure over 1 value.
;;; The closed-over value is (:SPECIAL IF), and the name of the closure is
;;; identical, but it also has a docstring.
(with-test (:name :map-root-closure-named)
  (assert (eql (count-pointees (symbol-function 'if) nil) 3)))

;;; GFs point to their layout, implementation function, and slot vector.
;;; There's also a hash-code which is stored is one of two different ways.
;;; However, in either case we expect only 3 referenced objects,
;;; because due to a strange design choice in MAP-ROOT,
;;; it does not invoke the funarg on fixnums (or characters).
(with-test (:name :map-root-gf)
  (assert (eql (count-pointees #'make-load-form nil) 3)))

;;; Simple functions should point to their name, type, arglist, info,
;;; and unless SIMPLE is specified to MAP-ROOT, the containing code.
(with-test (:name :map-root-function-simple)
  (assert (eql (count-pointees #'car t) 4)))
(with-test (:name :map-root-function-unsimple)
  (assert (eql (count-pointees #'car nil) 5)))

(with-test (:name :largest-objects-smoketest)
  (assert (null (let ((*standard-output* (make-broadcast-stream)))
                  (sb-introspect::largest-objects)))))

(defun sets-equalp (a b) (and (subsetp a b) (subsetp b a)))
(with-test (:name :find-callees)
  (assert (sets-equalp (sb-introspect:find-function-callees #'sb-c::find-dominators)
                       (list #'sb-c::dfo-as-needed #'sb-c::lowest-common-dominator))))
(with-test (:name :find-callers)
  (let ((callers (sb-introspect:find-function-callers #'sb-c::dfo-as-needed)))
    (assert (>= (length callers) 5))
    (assert (member #'sb-c::find-dominators callers))))

(defparameter *definition-types*
  '(:class
    :compiler-macro
    :condition
    :constant
    :function
    :generic-function
    :macro
    :method
    :method-combination
    :package
    :setf-expander
    :structure
    :symbol-macro
    :type
    :alien-type
    :alien-callback
    :variable
    :declaration
    :optimizer
    :source-transform
    :transform
    :vop
    :ir1-convert))

(with-test (:name :find-definition-sources-by-name-error-handling)
  (dolist (definition-type *definition-types*)
    (assert (null (sb-introspect:find-definition-sources-by-name
                   7 definition-type)))
    (assert (null (sb-introspect:find-definition-sources-by-name
                   "xxx" definition-type)))
    (assert (null (sb-introspect:find-definition-sources-by-name
                   '(setf (setf xxx)) definition-type))))
  (assert (null (sb-introspect:find-definition-sources-by-name 'print :junk))))

(with-test (:name (:find-definition-sources-by-name :package))
  (assert (sb-introspect:find-definition-sources-by-name "CL" :package))
  (assert (sb-introspect:find-definition-sources-by-name :cl :package))
  (assert (null (sb-introspect:find-definition-sources-by-name #\a :package))))

(defun set-equal-p (set-1 set-2)
  (and (endp (set-difference set-1 set-2 :test 'equal))
       (endp (set-difference set-2 set-1 :test 'equal))))

(with-test (:name (:alien :source-location :namespaces))
  (let ((defsrcs (find-definition-sources-by-name 'cl-user::overloaded
                                                  :alien-type)))
    (assert (set-equal-p (mapcar #'definition-source-description defsrcs)
                         '(() (sb-alien:struct) (sb-alien:union)
                           (sb-alien:enum))))
    (assert (= 4 (length (remove-duplicates
                          (mapcar #'definition-source-form-path defsrcs)))))))

(with-test (:name (:method :description :unhinged))
  (let ((defsrc (sb-introspect:find-definition-source
                 (make-instance 'standard-method
                                :qualifiers '()
                                :lambda-list '(x)
                                :specializers (list (find-class 'integer))
                                :function (lambda (args next-methods)
                                            (declare (ignore next-methods))
                                            (1+ (first args)))))))
    (assert (equal (definition-source-description defsrc)
                   (list (find-class 'integer))))))
