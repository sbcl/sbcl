;; If you change this, note that 'slam.lisp' has to be able to parse this form
(mapc (lambda (x) (load (sb-cold:stem-source-path x) :verbose nil :print nil))
      '(#+(or ppc ppc64) "src/assembly/{arch}/call-in"
        "src/assembly/{arch}/tramps"
        "src/assembly/call-in"
        "src/assembly/{arch}/assem-rtns"
        "src/assembly/{arch}/array"
        "src/assembly/{arch}/arith"
        "src/assembly/{arch}/alloc"))
