#!/bin/sh

# Run the tests that exercise the compiler backend the most, for CI
# under user mode emulation. The whole suite takes too long there, and
# tests depending on timing or guard pages fail.

exec ./run-tests.sh \
     compiler-2.pure.lisp \
     arith-2.pure.lisp \
     compiler.pure.lisp \
     dynamic-extent.pure.lisp \
     compiler-3.pure.lisp \
     constraint.pure.lisp \
     float.pure.lisp \
     debug.impure.lisp \
     alien.impure.lisp \
     hash.pure.lisp \
     aliencall.pure.lisp \
     reader.pure.lisp \
     compiler-ir.pure.lisp
