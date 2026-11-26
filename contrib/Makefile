vpath %.fasl ../obj/sbcl-home/contrib/

contribs = asdf sb-aclrepl sb-bsd-sockets sb-cltl2 sb-concurrency sb-cover \
     sb-capstone sb-executable sb-gmp sb-grovel sb-introspect sb-manual \
     sb-md5 sb-mpfr sb-posix sb-perf sb-queue sb-rotate-byte sb-rt sb-simd \
     sb-simple-streams sb-sprof

active_contribs = $(filter-out $(SBCL_CONTRIB_BLOCKLIST),$(contribs))

# Contribs that have a manual.lisp to be built into <contrib>-manual.fasl
documented_contribs = sb-aclrepl sb-bsd-sockets sb-concurrency \
    sb-cover sb-grovel sb-introspect sb-md5 sb-posix sb-queue \
    sb-rotate-byte sb-simd sb-simple-streams sb-sprof

active_documented_contribs = \
    $(if $(findstring sb-manual,$(active_contribs)), \
         $(filter $(active_contribs),$(documented_contribs)))

fasls = $(active_contribs:=.fasl) $(active_documented_contribs:=-manual.fasl)

all: $(fasls)

# Inter-module dependencies are declared here but not in the
# per-directory Makefile. This way we don't have to state them twice.
sb-md5.fasl: sb-rotate-byte.fasl
sb-cover.fasl: sb-md5.fasl
sb-perf.fasl: sb-posix.fasl
sb-mpfr.fasl: sb-gmp.fasl
sb-queue.fasl: sb-concurrency.fasl
sb-simple-streams.fasl: sb-posix.fasl sb-bsd-sockets.fasl
sb-grovel.fasl: asdf.fasl # for building the module, not for our build
sb-manual.fasl: sb-cltl2.fasl sb-introspect.fasl

# Notes:
#
# 1. Invoking $(MAKE) for nested make eliminates a warning about
#    jobserver mode.
#
# 2. This could be made to 'tee' into output/{something} as it used
#    to, but it would be more Lispy if not elegant to have
#    make-contrib.lisp bind *ERROR-OUTPUT* to a broadcast stream of
#    SYS:*STDERR* and a file stream.
#
# 3. This massively overapproximates the set of inputs needed to
#    compile any given contrib, which avoids using per-target lists of
#    files, or any power-user tricks such as .SECONDEXPANSION and
#    $(wildcard) in this makefile.
#
#    I tried all kinds of variations on "%/*.lisp" and nothing worked
#    easily. I suspect the right solution involves eliminating the
#    other level of Makefile.
#
#    Also: a motivated person might be able to figure out how to
#    express a dependence on src/runtime/sbcl or src/runtime/sbcl.exe
#    depending on the OS. I'm going to assume that the depending on
#    the core is enough.
#
# 4. Maybe we should get rid of this two-level makefile setup, declare
#    dependencies in the "ASDF" files, and implement file / system
#    dependency tracking in make-contrib.lisp.

# Build each <contrib>-manual.fasl inside its contrib directory once
# both <contrib>.fasl and sb-manual.fasl exist.
$(active_documented_contribs:=-manual.fasl): %-manual.fasl: \
		%.fasl sb-manual.fasl */*.lisp */*/*.lisp ../output/sbcl.core
	$(MAKE) SYSTEM="$*-manual" MODULE_REQUIRES="$(filter %.fasl, $^)" -C $*

%.fasl: */*.lisp */*/*.lisp ../output/sbcl.core
	$(MAKE) SYSTEM="$*" MODULE_REQUIRES="$(filter %.fasl, $^)" -C $*
