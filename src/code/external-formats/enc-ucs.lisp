;;;; Universal Character Set (UCS) encodings
;;;;
;;;; In our interpretation, these are distinct from UTF encodings: the
;;;; UCS encodings are a direct encoding of the code point, in 16- and
;;;; 32-bit variants; by contrast, the UTF encodings handle Unicode
;;;; surrogate code points specially.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-IMPL")

;;; TODO Macro for generating different variants:
;;; :ucs-2le (little endian)    sap-ref-16le
;;; :ucs-2be (big endian)       sap-ref-16be
;;; :ucs-2   (native)           sap-ref-16

;;;  Utilities

(declaim
 (inline sap-ref-16le (setf sap-ref-16le) sap-ref-16be (setf sap-ref-16be)
         sap-ref-32le (setf sap-ref-32le) sap-ref-32be (setf sap-ref-32be)))

;;; Define feature LITTLE-ENDIAN-AND-MISALIGNED-READ?
(defun sap-ref-16le (sap offset)
  #+(or arm64 x86 x86-64)
  (sap-ref-16 sap offset)
  #-(or arm64 x86 x86-64)
  (dpb (sap-ref-8 sap (1+ offset)) (byte 8 8)
       (sap-ref-8 sap offset)))

(defun (setf sap-ref-16le) (value sap offset)
  #+(or arm64 x86 x86-64)
  (setf (sap-ref-16 sap offset) value)
  #-(or arm64 x86 x86-64)
  (setf (sap-ref-8 sap offset) (logand value #xff)
        (sap-ref-8 sap (1+ offset)) (ldb (byte 8 8) value)))

(defun sap-ref-16be (sap offset)
  (dpb (sap-ref-8 sap offset) (byte 8 8)
       (sap-ref-8 sap (1+ offset))))

(defun (setf sap-ref-16be) (value sap offset)
  (setf (sap-ref-8 sap (1+ offset)) (logand value #xff)
        (sap-ref-8 sap offset) (ldb (byte 8 8) value)))

(defun sap-ref-32le (sap offset)
  #+(or arm64 x86 x86-64)
  (sap-ref-32 sap offset)
  #-(or arm64 x86 x86-64)
  (dpb (sap-ref-8 sap (+ offset 3)) (byte 8 24)
       (dpb (sap-ref-8 sap (+ offset 2)) (byte 8 16)
            (sap-ref-16le sap offset))))

(defun (setf sap-ref-32le) (value sap offset)
  #+(or arm64 x86 x86-64)
  (setf (sap-ref-32 sap offset) value)
  #-(or arm64 x86 x86-64)
  (setf (sap-ref-8 sap offset) (logand value #xff)
        (sap-ref-8 sap (1+ offset)) (ldb (byte 8 8) value)
        (sap-ref-8 sap (+ offset 2)) (ldb (byte 8 16) value)
        (sap-ref-8 sap (+ offset 3)) (ldb (byte 8 24) value)))

(defun sap-ref-32be (sap offset)
  (dpb (sap-ref-8 sap offset) (byte 8 24)
       (dpb (sap-ref-8 sap (1+ offset)) (byte 8 16)
            (dpb (sap-ref-8 sap (+ offset 2)) (byte 8 8)
                 (sap-ref-8 sap (+ offset 3))))))

(defun (setf sap-ref-32be) (value sap offset)
  (setf (sap-ref-8 sap offset) (ldb (byte 8 24) value)
        (sap-ref-8 sap (1+ offset)) (ldb (byte 8 16) value)
        (sap-ref-8 sap (+ offset 2)) (ldb (byte 8 8) value)
        (sap-ref-8 sap (+ offset 3)) (logand value #xff)))

(macrolet ((def (names ref)
             `(define-external-format/variable-width ,names t
                (code-char #xfffd)
                2
                (if (< bits #x10000)
                    (setf (,ref sap tail) bits)
                    (external-format-encoding-error stream bits))
                2
                (code-char (,ref sap head))
                nil nil
                :char-encodable-p (< (char-code |ch|) #x10000))))
  (def (:ucs-2le :ucs2le #+win32 :ucs2 #+win32 :ucs-2) sap-ref-16le)
  (def (:ucs-2be :ucs2be) sap-ref-16be))

(macrolet ((def (names ref)
             `(define-external-format/variable-width ,names nil
                (code-char #xfffd)
                4
                (setf (,ref sap tail) bits)
                4
                (let ((code (,ref sap head)))
                  (if (< code char-code-limit)
                      (code-char code)
                      (return-from decode-break-reason 4))))))
  (def (:ucs-4le :ucs4le) sap-ref-32le)
  (def (:ucs-4be :ucs4be) sap-ref-32be))
