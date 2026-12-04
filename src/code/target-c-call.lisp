;;;; FIXME: This file and host-c-call.lisp are separate from the
;;;; rest of the alien source code for historical reasons: CMUCL
;;;; made a distinction between the stuff in the C-CALL package and
;;;; stuff in the ALIEN package. There's no obvious boundary
;;;; there, though, and SBCL doesn't try to make this distinction,
;;;; so it might make sense to just merge these files in with the
;;;; rest of the SB-ALIEN code.

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-ALIEN")

;;;; extra types

(define-alien-type char (integer 8)
  "A signed 8-bit integer.")
(define-alien-type short (integer 16)
  "A signed 16-bit integer.")
(define-alien-type int (integer 32)
  "A signed 32-bit integer.")
(define-alien-type long (integer #+win32 32
                                 #-win32 #.sb-vm:n-machine-word-bits)
  "A signed 32-bit integer on win32, the same as WORD elsewhere.")
(define-alien-type long-long (integer 64)
  "A signed 64-bit integer.")
(define-alien-type word (unsigned #.sb-vm:n-machine-word-bits)
  "Equivalent to `(UNSIGNED 64)` and `(UNSIGNED 32)` on 64-bit and
  32-bit CPUs, respectively.")

(define-alien-type unsigned-char (unsigned 8)
  "Like CHAR, but unsigned.")
(define-alien-type unsigned-short (unsigned 16)
  "Like SHORT, but unsigned.")
(define-alien-type unsigned-int (unsigned 32)
  "Like INT, but unsigned.")
(define-alien-type unsigned-long (unsigned #+win32 32
                                           #-win32 #.sb-vm:n-machine-word-bits)
  "Like LONG, but unsigned.")
(define-alien-type unsigned-long-long (unsigned 64)
  "Like LONG-LONG, but unsigned.")
(define-alien-type signed-word (signed #.sb-vm:n-machine-word-bits)
  "Equivalent to `(SIGNED 64)` and `(SIGNED 32)` on 64-bit and
  32-bit CPUs, respectively.")

(define-alien-type float single-float
  "Same as SINGLE-FLOAT.")
(define-alien-type double double-float
  "Same as DOUBLE-FLOAT.")

(define-alien-type utf8-string (c-string :external-format :utf8)
  "Same as `(C-STRING :EXTERNAL-FORMAT :UTF8)`.")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-alien-type-translator void ()
    "This is used in function types to declare that no useful value
    is returned. Using ALIEN-FUNCALL to call a VOID foreign function
    will return zero values."
    (parse-alien-type '(values) (sb-kernel:make-null-lexenv))))


(defun default-c-string-external-format ()
  (or *default-c-string-external-format*
      (setf *default-c-string-external-format*
            (sb-impl::default-external-format))))

(with-alien ((strlen (function size-t system-area-pointer) :extern))
(defun %naturalize-c-string (sap)
  (declare (type system-area-pointer sap))
  ;; It can be assumed that any modern implementation of strlen() reads 4, 8, 16,
  ;; or possibly even 32 bytes at a time when searching for the '\0' terminator.
  ;; As such, we expect it to be on average much faster than a loop over SAP-REF-8.
  ;; And much to my surprise, the foreign call overhead on x86-64 is so small that
  ;; there is not a minimum threshold length below which the foreign call costs too much.
  ;; With as few as 5 characters in the string, I saw 2x speedup.
  ;; Below that, it's about the same to do a foreign call versus staying in lisp.
  ;; The limiting case of a 0 length string would be faster without the foreign call,
  ;; but pre-checking would slow down every other case.
  (let ((length (alien-funcall strlen sap)))
    (if (= length 0)
        "" ; #\nul is not standard-char, but all cross-compiled strings are base-string
        (let ((result (make-string length :element-type 'base-char)))
          ;; COPY-UB8 pins the lisp string, no need to do it here
          (sb-kernel:copy-ub8-from-system-area sap 0 result 0 length)
          result))))

(defun %naturalize-base-string/word (word)
  (declare (type sb-vm:word word))
  (let ((length (alien-funcall strlen (int-sap word))))
    (if (= length 0)
        "" ; #\nul is not standard-char, but all cross-compiled strings are base-string
        (let ((result (make-string length :element-type 'base-char)))
          (with-pinned-objects (result)
            (sb-impl::memcpy (vector-sap result) (int-sap word) length))
          result)))))
