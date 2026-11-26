(in-package :sb-manual)

(defsection @profiling (:title "Profiling"
                        :concepts ("profiling"))
  "SBCL includes both a deterministic profiler, that can collect
  statistics on individual functions, and a more \"modern\",
  statistical profiler.

  Inlined functions do not appear in the results reported by either."
  (@deterministic-profiler section)
  :splice (splice-contrib "SB-SPROF" "Statistical Profiler"
                          '@statistical-profiler))

(defsection @deterministic-profiler
    (:title "Deterministic Profiler"
     :concepts (("profiling," "deterministic")))
  "The package `SB-PROFILE` provides a classic, per-function-call
  profiler.

  > __Warning__: When profiling code executed by multiple threads in
  > parallel, the consing attributed to each function is inaccurate."
  (sb-profile:profile macro)
  (sb-profile:unprofile macro)
  (sb-profile:report function)
  (sb-profile:reset function))
