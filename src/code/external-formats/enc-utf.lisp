;;;; Unicode Transformation Format (UTF) encodings
;;;;
;;;; In our interpretation, these are distinct from UCS encodings: the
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


(declaim (inline utf-noncharacter-code-p))
(defun utf-noncharacter-code-p (code)
  (or (<= #xd800 code #xdfff)
      (<= #xfdd0 code #xfdef)
      (= (logand code #xfffe) #xfffe)))

(macrolet ((def (names ref)
             `(define-external-format/variable-width ,names t
                (code-char #xfffd)
                (let ((bits (char-code |ch|)))
                  (if (< bits #x10000) 2 4))
                (cond
                  ((< bits #x10000)
                   (if (utf-noncharacter-code-p bits)
                       (external-format-encoding-error stream bits)
                       (setf (,ref sap tail) bits)))
                  (t (if (= (logand bits #xfffe) #xfffe)
                         (external-format-encoding-error stream bits)
                         (let* ((new-bits (- bits #x10000))
                                (high (ldb (byte 10 10) new-bits))
                                (low (ldb (byte 10 0) new-bits)))
                           (setf (,ref sap tail) (dpb high (byte 10 0) #xd800))
                           (setf (,ref sap (+ tail 2)) (dpb low (byte 10 0) #xdc00))))))
                (2 (if (<= #xd800 (,ref sap head) #xdbff) 4 2))
                (let ((bits (,ref sap head)))
                  (cond
                    ((or (<= #xdc00 bits #xdfff)
                         (<= #xfdd0 bits #xfdef)
                         (= (logand bits #xfffe) #xfffe))
                     (return-from decode-break-reason 2))
                    ((<= #xd800 bits #xdbff)
                     (let ((next (,ref sap (+ head 2))))
                       (unless (<= #xdc00 next #xdfff)
                         (return-from decode-break-reason 2))
                       (let ((code (dpb (ldb (byte 10 0) bits) (byte 10 10) (ldb (byte 10 0) next))))
                         (if (= (logand code #xfffe) #xfffe)
                             (return-from decode-break-reason 4)
                             (code-char (+ #x10000 code))))))
                    (t (code-char bits))))
                nil nil
                :char-encodable-p (not (utf-noncharacter-code-p (char-code |ch|))))))
  (def (:utf-16le :utf16le) sap-ref-16le)
  (def (:utf-16be :utf16be) sap-ref-16be))

(macrolet ((def (names ref)
             `(define-external-format/variable-width ,names t
                (code-char #xfffd)
                4
                (if (utf-noncharacter-code-p bits)
                    (external-format-encoding-error stream bits)
                    (setf (,ref sap tail) bits))
                4
                (let ((code (,ref sap head)))
                  (if (and (< code char-code-limit)
                           (not (utf-noncharacter-code-p code)))
                      (code-char code)
                      (return-from decode-break-reason 4)))
                nil nil
                :char-encodable-p (not (utf-noncharacter-code-p (char-code |ch|))))))
  (def (:utf-32le :utf32le) sap-ref-32le)
  (def (:utf-32be :utf32be) sap-ref-32be))
