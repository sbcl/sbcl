;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-ALIEN")

;;;; C string support.

(defun load-alien-c-string-type (element-type external-format not-null)
  (make-alien-c-string-type
   :to (parse-alien-type 'char (sb-kernel:make-null-lexenv))
   :element-type element-type
   :external-format external-format
   :not-null not-null))

(define-alien-type-translator c-string
    (&key (external-format :default)
          (element-type 'character)
          (not-null nil))
  "Similar to `(* CHAR)` but is interpreted as a null-terminated
  string, and is automatically converted into a Lisp string when
  accessed; or if the pointer is C `\\\\NULL` or 0, then accessing it
  gives Lisp NIL unless NOT-NULL is true, in which case a TYPE-ERROR
  is signalled.

  External format (see SB-MANUAL:@EXTERNAL-FORMATS) conversion is
  automatically done when Lisp strings are passed to foreign code, or
  when foreign strings are passed to Lisp code. If the type specifier
  has an explicit EXTERNAL-FORMAT, that external format will be used.
  Otherwise SB-EXT:*DEFAULT-C-STRING-EXTERNAL-FORMAT* will be used.
  For example, when the following alien routine is called, the Lisp
  string given as argument is converted to an \\EBCDIC octet
  representation.

      (define-alien-routine test int (str (c-string :external-format :ebcdic-us)))

  Lisp strings of type BASE-STRING are stored with a trailing
  `\\\\NULL` termination, so no copying (either by the user or the
  implementation) is necessary when passing them to foreign code,
  assuming that the EXTERNAL-FORMAT and ELEMENT-TYPE of the C-STRING
  type are compatible with the internal representation of the string.
  For an SBCL built with Unicode support that means an EXTERNAL-FORMAT
  of :ASCII and an ELEMENT-TYPE of BASE-CHAR. Without Unicode support
  the EXTERNAL-FORMAT can also be :ISO-8859-1, and the ELEMENT-TYPE
  can also be CHARACTER. If EXTERNAL-FORMAT and ELEMENT-TYPE are not
  compatible, or the string is a `(SIMPLE-ARRAY CHARACTER (*))`, this
  data is copied by the implementation as required.

  Assigning a Lisp string to a C-STRING structure field or variable
  stores the contents of the string to the memory already pointed to
  by that variable. When a foreign object of type
  `(* CHAR)` is assigned to a C-STRING, then the C-STRING pointer
  is assigned to. This allows C-STRING pointers to be initialized.
  For example:

      (cl:in-package \"CL-USER\") ; which USEs package \"SB-ALIEN\"

      (define-alien-type nil (struct foo (str c-string)))

      (defun make-foo (str)
        (let ((my-foo (make-alien (struct foo))))
          (setf (slot my-foo 'str) (make-alien char (length str))
                (slot my-foo 'str) str)
          my-foo))

  Storing Lisp NIL in a C-STRING writes C `\\\\NULL` to the
  variable."
  (load-alien-c-string-type element-type external-format not-null))

(defun c-string-external-format (type)
  (let ((external-format (alien-c-string-type-external-format type)))
    (if (eq external-format :default)
        #+sb-xc-host (bug "No default c-string-external-format")
        #-sb-xc-host (default-c-string-external-format)
        external-format)))

(define-alien-type-method (c-string :unparse) (type state)
  (let* ((external-format (alien-c-string-type-external-format type))
         (element-type (alien-c-string-type-element-type type))
         (not-null (alien-c-string-type-not-null type))
         (tail
          (append (unless (eq :default external-format)
                    (list :external-format external-format))
                  (unless (eq 'character element-type)
                    (list :element-type element-type))
                  (when not-null
                    (list :not-null t)))))
    (if tail
        (cons 'c-string tail)
        'c-string)))

(define-alien-type-method (c-string :lisp-rep) (type)
  (let ((possibilities '(simple-string (alien (* char)) (simple-array (unsigned-byte 8)))))
    (if (alien-c-string-type-not-null type)
        `(or ,@possibilities)
        `(or null ,@possibilities))))

(define-alien-type-method (c-string :deport-pin-p) (type)
  (declare (ignore type))
  t)

(defun c-string-needs-conversion-p (type)
  #+sb-xc-host
  (declare (ignore type))
  #+sb-xc-host
  t
  #-sb-xc-host
  (let ((external-format (sb-impl::get-external-format
                          ;; Can't use C-STRING-EXTERNAL-FORMAT here,
                          ;; since the meaning of :DEFAULT can change
                          ;; when *DEFAULT-C-STRING-EXTERNAL-FORMAT*
                          ;; changes.
                          (alien-c-string-type-external-format type))))
    (not (and external-format
              (or (eq (first (sb-impl::ef-names external-format)) :ascii)
                  ;; On non-SB-UNICODE all latin-1 codepoints will fit
                  ;; into a base-char, on SB-UNICODE they won't.
                  #-sb-unicode
                  (eq (first (sb-impl::ef-names external-format)) :latin-1))))))

(declaim (ftype (sfunction (t) nil) null-error))
(sb-kernel:define-error-wrapper null-error (type)
  (aver (alien-c-string-type-not-null type))
  (error 'type-error
         :expected-type `(alien ,(unparse-alien-type type))
         :datum nil))

(define-alien-type-method (c-string :naturalize-gen) (type alien)
  ;; Potentially the SAFETY policy could influence whether to elide
  ;; the null check on strings whose alien type says non-nullable.
  `(if (zerop (sap-int ,alien))
       ,(if (alien-c-string-type-not-null type)
            `(null-error ',type)
            nil)
       ;; Check whether we need to do a full external-format
       ;; conversion, or whether we can just do a cheap byte-by-byte
       ;; copy of the c-string data.
       ;;
       ;; On SB-UNICODE the cheap copy is possible for external-format :ASCII
       ;; and copying to a base-string. Otherwise it isn't since
       ;; simple-base-strings may not contain ISO-8859-1 characters.
       ;; If we need to check for non-ascii data in the input, we
       ;; might as well go through the usual external-format machinery
       ;; instead of rewriting another version of it.
       ,(let ((conv `(,(if (sb-c::compiling-p)
                           'c-string-to-string
                           'c-string-to-string-boxed-sap)
                      ,alien
                      (c-string-external-format ,type)
                      ',(alien-c-string-type-element-type type))))
          #-sb-unicode
          (if (c-string-needs-conversion-p type) conv `(%naturalize-c-string ,alien))
          #+sb-unicode
          (if (or (neq (alien-c-string-type-external-format type) :ascii)
                  (neq (alien-c-string-type-element-type type) 'base-char)
                   ;; this test might be unnecessary but if you're asking for maximum
                   ;; safety then we should check for non-ASCII characters
                   (sb-c::policy sb-c::*policy* (= safety 3)))
              conv
              ;; else "cheap byte-by-byte copy"
              #-64-bit `(%naturalize-c-string ,alien)
              ;; even better: avoid SAP consing. The CPU and OS assure that us that
              ;; userspace can't have bit 63 on for two popular architectures.
              #+64-bit
              `(%naturalize-base-string/word #+(or arm64 x86-64) (the fixnum (sap-int ,alien))
                                             #-(or arm64 x86-64) (sap-int ,alien))))))

(define-alien-type-method (c-string :deport-gen) (type value)
  ;; This SAP taking is safe as DEPORT callers pin the VALUE when
  ;; necessary.
  `(etypecase ,value
     (null
      ,(if (alien-c-string-type-not-null type)
           `(null-error ',type)
           `(int-sap 0)))
     ((alien (* char)) (alien-sap ,value))
     (vector (vector-sap ,value))))

(define-alien-type-method (c-string :deport-alloc-gen) (type value)
  `(etypecase ,value
     (null
      ,(if (alien-c-string-type-not-null type)
           `(null-error ',type)
           nil))
     ((alien (* char)) ,value)
     ;; If the alien type is not ascii-compatible (+SB-UNICODE)
     ;; or latin-1-compatible (-SB-UNICODE), we need to do
     ;; external format conversion.
     ,@(if (c-string-needs-conversion-p type)
           `((t
              (string-to-c-string ,value
                                  (c-string-external-format ,type))))
           `((simple-base-string
              ,value)
             (simple-string
              (string-to-c-string ,value
                                  (c-string-external-format ,type)))))))

;;;; Struct Return-by-Value Support

;;; Classification categories for struct fields/eightbytes per ABI.
;;; These values have architecture-specific semantics:
;;;
;;; :integer - Pass/return in general-purpose registers (RAX/RDX on x86-64,
;;;            x0/x1 on ARM64). Used for integer, pointer, and mixed types.
;;;
;;; :single  - ARM64 HFA (Homogeneous Floating-point Aggregate) only.
;;;            Pass/return in single-precision FP registers (s0-s3).
;;;            x86-64 never uses this; single-floats become :double (SSE class).
;;;
;;; :double  - Pass/return in floating-point/SSE registers.
;;;            On x86-64: SSE class (XMM0/XMM1) for both single and double floats.
;;;            On ARM64: HFA double-precision (d0-d3).
;;;
;;; :memory  - Struct too large for registers; pass/return via hidden pointer.
;;;            x86-64: hidden pointer in RDI, returned in RAX.
;;;            ARM64: hidden pointer in x8.
(deftype struct-class () '(member :integer :single :double :memory))

(defstruct (struct-classification (:copier nil))
  ;; List of register slot classifications
  ;; Each element represents one register's worth of data
  (register-slots nil :type list)
  ;; Total size in bytes
  (size 0 :type (unsigned-byte 32))
  ;; Required alignment
  (alignment 1 :type (unsigned-byte 16))
  ;; Whether this struct must be returned via hidden pointer
  (memory-p nil :type boolean))

;;; Main entry point: classify a struct type for ABI compliance
;;; Returns: (values in-registers-p register-slots size)
;;;   in-registers-p - T if struct can be returned in registers
;;;   register-slots - list of slot classes for each register
;;;   size - total size in bytes (NIL if not a struct)
(defun struct-return-info (alien-type)
  "Classify how a struct should be returned according to platform ABI.
   Returns (values in-registers-p register-slots size) or (values nil nil nil) for non-structs."
  (declare (ignorable alien-type))
  #+(and (or arm64 x86-64) (not sb-xc-host))
  (let (classification)
    (if (and (alien-record-type-p alien-type)
             (setf classification (sb-vm::classify-struct alien-type)))
        (values (not (struct-classification-memory-p classification))
                (struct-classification-register-slots classification)
                (struct-classification-size classification))
        (values nil nil nil))))

;;; Methods for struct by value - platform-specific implementations in
;;; compiler/{arch}/c-call.lisp define record-arg-tn and record-result-tn.
#+(and (or x86-64 arm64) (not sb-xc-host))
(progn
  (declaim (ftype (function (t t) t) sb-vm::record-arg-tn sb-vm::record-result-tn))
  (define-alien-type-method (record :arg-tn) (type state)
    (sb-vm::record-arg-tn type state))
  (define-alien-type-method (record :result-tn) (type state)
    (sb-vm::record-result-tn type state)))

#-(and (or x86-64 arm64) (not sb-xc-host))
(progn
  (define-alien-type-method (record :arg-tn) (type state)
    (declare (ignore type state))
    (error "Passing structs by value is unsupported on this platform."))
  (define-alien-type-method (record :result-tn) (type state)
    (declare (ignore type state))
    (error "Returning structs by value is unsupported on this platform.")))

