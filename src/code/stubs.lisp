;;;; miscellaneous primitive stubs (ordinary FDEFINITIONs for full
;;;; call defined in terms of fundamental definitions of inline
;;;; expansions)

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-IMPL")

(defun (cas symbol-value) (old new symbol)
  (cas (symbol-value symbol) old new))
(defun (cas svref) (old new vector index)
  (cas (svref vector index) old new))
#+(or ppc64 x86-64)
(macrolet ((def (name)
             `(defun (cas ,name) (old new sap index)
                (funcall #'(cas ,name) old new sap index))))
  (def sb-sys:sap-ref-8)
  (def sb-sys:sap-ref-16)
  (def sb-sys:sap-ref-32)
  (def sb-sys:sap-ref-64)
  (def sb-sys:signed-sap-ref-64)
  (def sb-sys:sap-ref-sap)
  (def sb-sys:sap-ref-lispobj))

(macrolet ((def (name &rest args)
             `(defun ,name ,args
                (,name ,@args))))
  (def word-logical-not x)
  (def word-logical-and x y)
  (def word-logical-or x y)
  (def word-logical-xor x y)
  (def word-logical-nor x y)
  (def word-logical-eqv x y)
  (def word-logical-nand x y)
  (def word-logical-andc1 x y)
  (def word-logical-andc2 x y)
  (def word-logical-orc1 x y)
  (def word-logical-orc2 x y))

(macrolet ((def (name &optional (args '(x)) docstring)
             `(defun ,name ,args
                ,@(when docstring
                    `(,docstring))
                (,@(if (listp name) `(funcall #',name) `(,name)) ,@args)))
           (def* (&rest defs)
             `(progn ,@(mapcar (lambda (x) `(def ,@x)) defs))))
  ;; SAP arithmetic and accessors
  (def sap< (sap-1 sap-2))
  (def sap<= (sap-1 sap-2))
  (def sap= (sap-1 sap-2))
  (def sap>= (sap-1 sap-2))
  (def sap> (sap-1 sap-2))
  (def sap+ (sap offset)
    "Create a new SYSTEM-AREA-POINTER OFFSET bytes (a signed machine word)
     from SAP.")
  (def sap- (sap-1 sap-2)
    "Return the difference of SAP-1 and SAP-2 as a signed machine word.
    It holds that `(SAP- (SAP+ SAP OFFSET) SAP)` is `OFFSET`.")
  (def sap-int (sap)
    "Return the address corresponding to SAP. Note that this conses if the
    address does not fit into FIXNUM range.")
  (def int-sap (x)
    "Create a SYSTEM-AREA-POINTER for the virtual address X, an unsigned
    machine word integer.")
  (macrolet ((def-accessor (name &optional docstring)
               ;; the low-level %SET functions should not need stubs
               `(progn (def (setf ,name) (value sap offset))
                       (def ,name (sap offset)
                         ,docstring))))
    (def-accessor sap-ref-8
      "Access the (UNSIGNED-BYTE 8) value at the memory location OFFSET bytes
      from SAP. SETFable.")
    (def-accessor sap-ref-16
      "Access the (UNSIGNED-BYTE 16) value at the memory location OFFSET bytes
      from SAP. SETFable.")
    (def-accessor sap-ref-32
      "Access the (UNSIGNED-BYTE 32) value at the memory location OFFSET bytes
      from SAP. SETFable.")
    (def-accessor sap-ref-64
      "Access the (UNSIGNED-BYTE 64) value at the memory location OFFSET bytes
      from SAP. SETFable.")
    (def-accessor sap-ref-word
      "Access the (UNSIGNED-BYTE 64) or (UNSIGNED-BYTE 32) value on 64-bit
       and 32-bit platforms respectively at the memory location OFFSET
       bytes from SAP. SETFable.")
    (def-accessor signed-sap-ref-8)
    (def-accessor signed-sap-ref-16)
    (def-accessor signed-sap-ref-32)
    (def-accessor signed-sap-ref-64)
    (def-accessor signed-sap-ref-word)
    (def-accessor sap-ref-sap
      "Like SAP-REF-WORD, but convert the word to a SYSTEM-AREA-POINTER.")
    (def-accessor sap-ref-lispobj
      "Like SAP-REF-WORD, but interpret the word as a Lisp object descriptor.")
    (def-accessor sap-ref-single
      "Access the 32-bit value pointed at as a SINGLE-FLOAT.")
    (def-accessor sap-ref-double
      "Access the 64-bit value pointed at as a DOUBLE-FLOAT."))
  (def %byte-blt (src src-start dst dst-start count))
  (def get-header-data)
  (def set-header-data (x val))
  (def widetag-of)
  (def %other-pointer-widetag)
  (def vector-sap (vector)
    "Return a SYSTEM-AREA-POINTER pointing to the first element in VECTOR.
VECTOR must be specialized.")
  (def binding-stack-pointer-sap  ())
  #+cheneygc (def dynamic-space-free-pointer ())
  (def control-stack-pointer-sap ())
  (def sb-c:safe-fdefn-fun)
  (def %fun-pointer-widetag)
  (def %closure-fun)
  (def %closure-index-ref (closure index))
  (def make-fdefn)
  (def fdefn-name)
  (def fdefn-fun)
  #-linkage-space (def fdefn-makunbound)
  (def sb-c::vector-length)
  (def make-array-header (type rank))
  (def code-instructions)
  (def code-header-ref (code-obj index))
  (def %vector-raw-bits (object offset))
  (def %set-vector-raw-bits (object offset value))
  #-weak-vector-readbarrier (def weak-vector-len)
  (def single-float-bits)
  (def double-float-high-bits)
  #+64-bit
  (def double-float-bits)
  (def double-float-low-bits)
  (def value-cell-ref)
  (def %caller-frame ())
  (def %caller-pc ())
  (def %code-debug-info)
  (def sb-vm::%code-fixups)
  (def sb-bignum:%bignum-length)

  ;; instances
  (def %make-instance) ; Allocate a new instance with X data slots.
  (def %make-instance/mixed)
  (def %instance-length) ; Given an instance, return its length.
  (def %instance-layout)
  (def %set-instance-layout (instance new-value))
  ; (def %instance-ref (instance index)) ; defined in 'target-defstruct'
  (def %instance-set (instance index new-value))
  ;; funcallable instances
  ;(def %make-funcallable-instance)
  (def %fun-layout)
  (def %set-fun-layout (fin new-value))
  (def %funcallable-instance-fun)
  (def (setf %funcallable-instance-fun) (fin new-value))
  (def %funcallable-instance-info (fin i))
  #+compact-instance-header (progn (def layout-of)
                                   (def %instanceoid-layout))
  #+64-bit (def layout-depthoid)

  ;; lists
  (def %rplaca (x val))
  (def %rplacd (x val))

  #+compare-and-swap-vops
  (def* (%array-atomic-incf/word (array index diff))
        (%raw-instance-atomic-incf/word (instance index diff)))
  #+(or arm64 x86 x86-64)
  (def* (sb-vm::%vector-cas-pair (vector index old1 old2 new1 new2)))
  #+(or x86 x86-64)
  (def* (sb-vm::%cpu-identification (eax ecx))
        (sb-vm::%instance-cas-pair (instance index old1 old2 new1 new2))
        (sb-vm::%cons-cas-pair (cons old1 old2 new1 new2)))

  #+sb-simd-pack
  (def* (%make-simd-pack (tag low high))
        (%make-simd-pack-single (x y z w))
        (%make-simd-pack-double (low high))
        (%make-simd-pack-ub64 (low high))
        (%simd-pack-tag))
  #+sb-simd-pack-256
  (def* (%make-simd-pack-256 (tag p0 p1 p2 p3))
        (%make-simd-pack-256-single (a b c d e f g h))
        (%make-simd-pack-256-double (a b c d))
        (%make-simd-pack-256-ub64 (a b c d))
        (%simd-pack-256-tag))
  #+sb-simd-pack-512
  (def* (%make-simd-pack-512 (tag p0 p1 p2 p3 p4 p5 p6 p7))
        (%make-simd-pack-512-single (a b c d e f g h i j k l m n p q))
        (%make-simd-pack-512-double (a b c d e f g h))
        (%make-simd-pack-512-ub64 (a b c d e f g h))
        (%simd-pack-512-tag))
  #+(or sb-thread x86-64) (def sb-vm::current-thread-offset-sap)
  (def current-sp ())
  (def current-fp ())
  (def stack-ref (s n))
  (def fun-code-header)
  (def symbol-package-id)
  (def symbol-hash)
  (def symbol-%info) ; primitive reader always needs a stub
  (def %make-lisp-obj)
  #+x86-64
  (def single-float-copysign (float float2))
  #+x86-64
  (def single-float-sign)
  #+64-bit
  (def %make-double-float)
  (def %numerator)
  (def %denominator))

#+sb-simd-pack-512
(progn
  (defun %make-simd-pack-512-mask (mask)
    (declare (type (unsigned-byte 64) mask))
    (let ((obj
            (sb-c::%primitive
             sb-vm::fixed-alloc
             '%make-simd-pack-512-mask
             sb-vm:simd-pack-512-mask-size
             sb-vm:simd-pack-512-mask-widetag
             sb-vm:other-pointer-lowtag
             nil)))
      (with-pinned-objects (obj)
        (let ((sap (int-sap
                    (logandc2 (get-lisp-obj-address obj)
                              sb-vm:lowtag-mask))))
          (setf (sap-ref-word
                 sap
                 (* sb-vm::simd-pack-512-mask-value-slot
                    sb-vm:n-word-bytes))
                mask)))
      obj))

  (defun %simd-pack-512-mask-value (mask)
    (declare (type sb-ext:simd-pack-512-mask mask))
    (with-pinned-objects (mask)
      (sap-ref-word
       (int-sap
        (logandc2 (get-lisp-obj-address mask)
                  sb-vm:lowtag-mask))
       (* sb-vm::simd-pack-512-mask-value-slot
          sb-vm:n-word-bytes)))))

#+sb-simd-pack
(macrolet ((def (name)
             `(defun ,name (pack)
                (sb-vm::simd-pack-dispatch pack
                  (,name pack)))))
  (def %simd-pack-low)
  (def %simd-pack-high))

#+sb-simd-pack-256
(macrolet ((def (name)
             `(defun ,name (pack)
                (sb-vm::simd-pack-256-dispatch pack
                  (,name pack)))))
  (def %simd-pack-256-0)
  (def %simd-pack-256-1)
  (def %simd-pack-256-2)
  (def %simd-pack-256-3))

#+sb-simd-pack-512
(macrolet ((def (name)
             `(defun ,name (pack)
                (sb-vm::simd-pack-512-dispatch pack
                  (,name pack)))))
  (def %simd-pack-512-0)
  (def %simd-pack-512-1)
  (def %simd-pack-512-2)
  (def %simd-pack-512-3)
  (def %simd-pack-512-4)
  (def %simd-pack-512-5)
  (def %simd-pack-512-6)
  (def %simd-pack-512-7))

(defun spin-loop-hint ()
  "Hints the processor that the current thread is spin-looping."
  (spin-loop-hint))

(defun %other-pointer-subtype-p (x choices)
  (and (%other-pointer-p x)
       (member (%other-pointer-widetag x) choices)
       t))

;;; TYPECASE could expand to contain a call to this function.
;;; The interpreter can ignore it, it is just compiler magic.
(defun sb-c::%type-constraint (var type)
  (declare (ignore var type))
  nil)
(eval-when (:compile-toplevel)
  ;; Defining %TYPE-CONSTRAINT issues a full warning because TYPE's type
  ;; is (OR TYPE-SPECIFIER CTYPE), and TYPE-SPECIFIER is
  ;; (OR LIST SYMBOL CLASSOID CLASS), and CLASS isn't known, and you can't
  ;; define it because it's a standard symbol.
  (setq sb-c::*undefined-warnings* nil))

(setf (fdefinition 'unaligned-dx-cons) #'list)

(defun rotate-right-word (n count)
  (dpb
   n
   (byte count (- sb-vm:n-word-bits count))
   (ash n (- count))))

(dolist (f sb-c::allocator-functions)
  (let ((info (sb-int:info :function :info f)))
    (unless (or (and info
                     (or (sb-c::fun-info-ltn-annotate info)
                         (sb-c::fun-info-ir2-convert info)
                         (sb-c::fun-info-templates info)))
                (fboundp f)) ; some allocators are ordinary functions
      (error "bug in ir1util- ~S lacks IR magic and not FBOUNDP" f))))
