(in-package :sb-manual)

(defsection @sb-md5 (:title "sb-md5")
  "The `SB-MD5` module implements the [RFC1321 MD5 Message
  Digest Algorithm](https://www.rfc-editor.org/info/rfc1321/), based
  on version 2.0.4 of [Pierre Mai's MD5 library](https://github.com/pmai/md5)."
  "__High-level interface__"
  (sb-md5:md5sum-file function)
  (sb-md5:md5sum-sequence function)
  (sb-md5:md5sum-stream function)
  (sb-md5:md5sum-string function)
  "__Lower-level interface__"
  (sb-md5:make-md5-state function)
  (sb-md5:md5-state structure)
  (sb-md5:md5-state-p function)
  (sb-md5:update-md5-state function)
  (sb-md5:finalize-md5-state function)
  ;; We do not document the low-level interface due to the (SAFETY 0)
  ;; (DEBUG 0) function-level declarations in there, which -- apart
  ;; from the obvious safety issue -- discards the arglist, so their
  ;; documentation would be incomplete and confusing.
  "The original implementation for CMUCL was largely done by Pierre Mai,
  with help from members of the `cmucl-help` mailing list. Since CMUCL
  and SBCL are similar in many respects, it was not too difficult to
  extend the low-level implementation optimizations for CMUCL to SBCL.
  Following this, SBCL's compiler was extended to implement efficient
  compilation of modular arithmetic (@MODULAR-ARITHMETIC), which
  enabled the implementation to be expressed in portable arithmetical
  terms, apart from the use of @SB-ROTATE-BYTE for bitwise rotation.")
