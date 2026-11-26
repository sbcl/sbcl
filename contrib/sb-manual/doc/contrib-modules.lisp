(in-package :sb-manual)

(defsection @contributed-modules (:title "Contributed Modules")
  "SBCL comes with a number of modules that are not part of the core
  system. These are loaded via `(REQUIRE :<MODULENAME>)`
  (see @CUSTOMIZATION-HOOKS-FOR-USERS). This section contains
  documentation (or pointers to documentation) for some of the
  contributed modules."
  :splice (splice-contrib "SB-ACLREPL")
  :splice (splice-contrib "SB-CONCURRENCY")
  :splice (splice-contrib "SB-COVER")
  :splice (splice-contrib "SB-GROVEL")
  :splice (splice-contrib "SB-INTROSPECT")
  (@sb-manual section)
  :splice (splice-contrib "SB-MD5")
  :splice (splice-contrib "SB-POSIX")
  :splice (splice-contrib "SB-QUEUE")
  :splice (splice-contrib "SB-ROTATE-BYTE")
  :splice (splice-contrib "SB-SIMD"))
