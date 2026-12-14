#!/bin/sh

# Unit tests for POSIX pathname & file system routines in
# src/runtime/runtime.c.

# Note: as of December 2026, none of the github CI workflows either
# build with --with-sb-devel, or install gdb (which this file uses as
# a sort of quick-and-dirty C interpreter). So this won't get run in
# CI, and unfortunately the test cases are prone to go stale. All the
# same, it seems worthwhile to have this here for people who hack on
# runtime.c in future.

. ./subr.sh

# This file is deliberately contingent on #+sb-devel. gdb doesn't work
# well on Darwin, and I couldn't figure out how to script lldb.
# (Nothing in here ought to be Darwin-specific, so if it passes on
# Linux or BSDs, it should pass on Darwin, too.) Almost nothing in
# this file makes sense to run on Windows.
skip_file_on '(:or (:not :sb-devel) (or :win32 :darwin))'

# Many tests in this script mess with $PATH, so we absolutize all
# commands we use.
GDB=$(command -v 'gdb')
test -z "$GDB" && skip_file 'no gdb'

ENV=$(command -v 'env')
SED=$(command -v 'sed')
CAT=$(command -v 'cat')
RM=$(command -v 'rm')
CHMOD=$(command -v 'chmod')
PRINTF=$(command -v 'printf')
# This will probably be a shell builtin rather than external.
TEST=$(command -v 'test')

use_test_subdirectory

# Each test runs in a subdir, to simplify cleanup
TEST_SUBDIR='test'
TEST_PREFIX="$TEST_DIRECTORY/$TEST_SUBDIR"
# We need this in tests where SBCL absolutizes the runtime pathname.
# (None of these tests currently make symlinks to directories, but
# /tmp is a symlink some places.)
REALDIR="$(pwd -P)/$TEST_SUBDIR"

GDBSCRIPT="$TEST_PREFIX/gdbscript"
rungdb() {
    "$CAT" > "$GDBSCRIPT" <<EOF
set print elements 0
set print repeats unlimited
set args ${2:-}
break main
commands 1
output $1
end
run
EOF
    "$GDB" --batch --command="$GDBSCRIPT" "$SBCL_RUNTIME" | \
        "$SED" -n '${s/^[^"]*"//; s/"[^"]*$//; p;}'
    "$RM" "$GDBSCRIPT"
}

# Each individual test runs in a subshell. The EXIT trap takes care of
# reporting success or failure.
setup(){
    set -e
    mkdir "$TEST_SUBDIR" && cd "$TEST_SUBDIR"
    trap finish EXIT
    # Open this once, so subsequent chmod can't mess things up.
    exec 9>.report
    printf 'test %s ' "$1"
}
orig_PATH="$PATH"
reportmark(){ echo '~~~'; }
finish() {
    X=$?
    set +e
    PATH="$orig_PATH"
    cd "$TEST_PREFIX"
    # chmod -R is free to frob the directory after its contents, which
    # makes it useless for this problem. 'find ... | xargs chmod ...'
    # won't work either, because find will encounter unsearchable
    # directories before xargs frobs them.
    find . -type d -exec chmod 755 {} \;
    if test $X = 0; then
        echo ok;
# Uncomment for verbosity when things succeed
#        sed -n '1,$H; ${x; s/^.*~~~//;s/\n/&  /g;s/^\n//;p;}' .report
    else
        echo fail;
        sed -n '1,$H; ${x; s/^.*~~~//;s/\n/&  /g;s/^\n//;p;}' .report
    fi
    rm -r "$TEST_PREFIX"
    exit $X
}
skip() { echo "skipping: $1"; exit 0; }
# This is a little excessive, but I wanted any failures when setting
# up the tests to show up more clearly than just the commands' stderr.
prereq(){
    { reportmark
      echo 'failed test prerequisite:'
      echo "$1"
      echo 'standard error:'; } >&9
    { eval "$1" || { echo "exit status: $?" >&2 && exit 1; }; } 2>&9
}
testit(){
    ( reportmark
      EXP="$1"
      WANT="$2"
      ARGS="${3:-}"
      GOT="$(rungdb "$EXP" "$ARGS")"
      "$PRINTF" 'wanted %s\ngot    %s\n' "$WANT" "$GOT"
      "$TEST" "$GOT" = "$WANT" ) >&9 2>&1
}

set -e

# Just a bunch of string munging. argv[0] is just an arbitrary thing
# that I found to be assignable.
( setup tidy_pathname
  testit 'argv[0] = "", tidy_pathname(argv[0]), argv[0]' ''
  testit 'argv[0] = "foo", tidy_pathname(argv[0]), argv[0]' 'foo'
  testit 'argv[0] = "foo/bar", tidy_pathname(argv[0]), argv[0]' 'foo/bar'
  testit 'argv[0] = "/foo/bar", tidy_pathname(argv[0]), argv[0]' '/foo/bar'
  testit 'argv[0] = "////foo/bar", tidy_pathname(argv[0]), argv[0]' '/foo/bar'
  testit 'argv[0] = "/foo////bar", tidy_pathname(argv[0]), argv[0]' '/foo/bar'
  testit 'argv[0] = "/foo/bar////", tidy_pathname(argv[0]), argv[0]' '/foo/bar'
  testit 'argv[0] = "/foo/././bar", tidy_pathname(argv[0]), argv[0]' '/foo/bar'
  testit 'argv[0] = "/foo/./../bar", tidy_pathname(argv[0]), argv[0]' '/foo/../bar'
  testit 'argv[0] = "foo./bar", tidy_pathname(argv[0]), argv[0]' 'foo./bar')

# Find an absolute pathname when PATH is empty.
( setup search_for_executable:absolute
  BIN=$(prereq 'command -v sh')
  PATH=""
  testit "(char*)search_for_executable(\"$BIN\", 0)" "$BIN" )

# Find a "bare" pathname when PATH contains the right directory.
( setup search_for_executable:bare
  BIN=$(prereq 'command -v sh')
  DIR=$(prereq "dirname '$BIN'")
  PATH="$DIR"
  testit '(char*)search_for_executable("sh", 0)' "$BIN" )

# A POSIX shell is required to treat a command with a slash as
# indicating a pathname, rather than looking it up in $PATH.
( setup search_for_executable:relative-posix
  BIN=$(prereq 'command -v sh')
  REL="${BIN#/}"
  prereq 'test "$REL" != "$BIN"'
  PATH="/"
  prereq 'cd /'
  testit "(char*)search_for_executable(\"$REL\", 0)" "$REL" )

# Some non-POSIX shells consult $PATH for commands containing slashes.
( setup search_for_executable:relative-nonposix
  BIN=$(prereq 'command -v sh')
  REL="${BIN#/}"
  prereq 'test "$REL" != "$BIN"'
  PATH="/"
  testit "(char*)search_for_executable(\"$REL\", 0)" "$BIN" )

# An empty component in path is supposed to indicate the current
# working directory.
( setup search_for_executable:implicit-cwd-first
  prereq '{ command -v SHOULD-NOT-EXIST && exit 1; } || :'
  prereq 'touch SHOULD-NOT-EXIST; chmod a+x SHOULD-NOT-EXIST'
  DIR=$(prereq "dirname $(command -v sh)")
  PATH=":$DIR"
  testit '(char*)search_for_executable("SHOULD-NOT-EXIST", 0)' \
         "SHOULD-NOT-EXIST" )

( setup search_for_executable:implicit-cwd-last
  prereq '{ command -v SHOULD-NOT-EXIST && exit 1; } || :'
  prereq 'touch SHOULD-NOT-EXIST; chmod a+x SHOULD-NOT-EXIST'
  DIR=$(prereq "dirname $(command -v sh)")
  PATH="$DIR:"; export PATH
  testit '(char*)search_for_executable("SHOULD-NOT-EXIST", 0)' \
         "SHOULD-NOT-EXIST" )

( setup search_for_executable:implicit-cwd-middle
  prereq '{ command -v SHOULD-NOT-EXIST && exit 1; } || :'
  prereq 'touch SHOULD-NOT-EXIST; chmod a+x SHOULD-NOT-EXIST'
  DIR=$(prereq "dirname $(command -v sh)")
  PATH="$DIR::$DIR"; export PATH
  testit '(char*)search_for_executable("SHOULD-NOT-EXIST", 0)' \
         "SHOULD-NOT-EXIST" )

# search_for_executable falls back to looking for argv[0] in the cwd
# when it does not contain a slash.
( setup search_for_executable:fallback-cwd
  prereq '{ command -v SHOULD-NOT-EXIST && exit 1; } || :'
  prereq 'touch SHOULD-NOT-EXIST; chmod a+x SHOULD-NOT-EXIST'
  testit '(char*)search_for_executable("SHOULD-NOT-EXIST", 0)' \
         "SHOULD-NOT-EXIST" )

# sb_destpath() performs a form of pathname resolution till the last
# component of a pathname is not a symlink.
( setup sb_destpath:relative-1
  prereq 'mkdir d1; touch d1/f1; ln -s d1/f1 s'
  testit '(char*)sb_destpath("s", 0)' 'd1/f1' )

( setup sb_destpath:relative-n
  N=10 # arbitrary
  S=d$N/s
  R=; for i in `seq 2 1 $N`; do R=../d$((i-1))/$R; done; R=d$N/${R}f1
  prereq 'for i in `seq 1 1 $N`; do mkdir d$i; done'
  prereq 'touch d1/f1'
  prereq 'for i in `seq 2 1 $((N-1))`; do ln -s ../d$((i-1))/f$((i-1)) d$i/f$i; done'
  prereq 'ln -s ../d$((N-1))/f$((N-1)) $S'
  testit "(char*)sb_destpath(\"$S\", 0)" "$R" )

( setup sb_destpath:absolute-1
  prereq 'mkdir d1; touch d1/f1; ln -s $TEST_PREFIX/d1/f1 s'
  testit '(char*)sb_destpath("s", 0)' "$TEST_PREFIX/d1/f1" )

( setup sb_destpath:absolute-last-of-n
  N=10 # arbitrary
  S=d$N/s
  prereq 'for i in `seq 1 1 $N`; do mkdir d$i; done'
  prereq 'touch d1/f1'
  prereq 'ln -s $TEST_PREFIX/d1/f1 d2/f2'
  prereq 'for i in `seq 3 1 $((N-1))`; do ln -s ../d$((i-1))/f$((i-1)) d$i/f$i; done'
  prereq 'ln -s ../d$((N-1))/f$((N-1)) $S'
  testit "(char*)sb_destpath(\"$S\", 0)" "$TEST_PREFIX/d1/f1" )

SYMLOOP_MAX=$(getconf SYMLOOP_MAX || echo -1)
if test $SYMLOOP_MAX = "-1" || test $SYMLOOP_MAX = "undefined"; then
    SYMLOOP_MAX=32 # this is hard-coded in runtime.c
fi

( setup sb_destpath:symloop-limit
  N=$((SYMLOOP_MAX))
  prereq "mkdir d00"
  prereq "touch d00/f00"
  R=f00
  for i in $(seq 1 1 $N); do
      prev=$(printf "%02d" $((i-1)))
      cur=$(printf "%02d" $i)
      prereq "mkdir d$cur"
      prereq "ln -s ../d$prev/f$prev d$cur/f$cur"
      R=../d$prev/$R
  done
  R=d$cur/$R
  # make sure the OS is willing to resolve $R
  prereq 'echo a > $R'
  S=d$cur/f$cur
  testit "(char*)sb_destpath(\"$S\", 0)" "$R"
  # One more
  T=$(printf 'd%02d/f%02d' $((i+1)) $((i+1)))
  mkdir ${T%%/*}
  ln -s "../$S" "$T"
  # we can't ensure sure the OS is unwilling to resolve $T:
  # there might not be any SYMLOOP_MAX
  testit "(char*)sb_destpath(\"$T\", 0)" "0x0" )



( setup sb_destpath:pathname-limit
  PATH_MAX=$(getconf PATH_MAX . || echo -1)
  NAME_MAX=$(getconf NAME_MAX . || echo -1)
  # No Unix we run on leaves PATH_MAX or NAME_MAX undefined, but I don't
  # know if every getconf(1) reports them.
  if test $PATH_MAX = "-1" || test "$PATH_MAX" = "undefined"; then
      echo 'skip: PATH_MAX'
      exit 0
  fi
  if test $NAME_MAX = "-1" || test "$NAME_MAX" = "undefined"; then
      echo 'skip: NAME_MAX'
      exit 0
  fi
  # consider this a TODO
  if test $(($PATH_MAX%$((NAME_MAX+1)))) != 0; then
      echo 'skip PATH_MAX not divisible by NAME_MAX+1'; exit 0;
  fi
  N=$((PATH_MAX/$((NAME_MAX+1))))
  # Another TODO
  if test $N -gt $SYMLOOP_MAX; then
      echo 'skip PATH_MAX/(NAME_MAX+1) > SYMLOOP_MAX'
      exit 0;
  fi
  D1=$(printf "%0${NAME_MAX}d" 1)
  # this one needs special cleanup, or else the 'find . -type d ...'
  # in the EXIT trap will come up with too long a pathname.
  ( trap "rm -r $D1" EXIT
    P=
    for i in $(seq 1 1 $N); do
        if test -n "$P"; then
            P=$P/$(printf "%0${NAME_MAX}d" $i)
        else
            P=$D1
        fi
    done
    prereq 'mkdir -p $P'
    prereq 'ln -s $P s'
    testit '(char*)sb_destpath("s", 0)' "$P"
    # One more. Note that 'ln ./s t' doesn't work, because sb_destpath
    # tidies each target it sees, so './s' becomes 's'.
    prereq 'mkdir x; ln -s ../s x/t'
    testit '(char*)sb_destpath("x/t", 0)' "0x0" ) )

( setup maybe_absolutize:normal
  prereq "mkdir -p foo/bar; cd foo/bar"
  testit '(char*)maybe_absolutize("baz", 0)' "$(pwd -P)/baz" )

( setup maybe_absolutize:absolute
  prereq "mkdir -p foo/bar; cd foo/bar"
  testit '(char*)maybe_absolutize("/baz", 0)' "0x0" )

# This is unlikely to work in a CI container, but this whole file
# doesn't currently run in CI. (It will exercise something for a human
# who runs this file using an ordinary user account.)
( setup maybe_absolutize:inaccessible
  prereq "mkdir -p foo/bar; cd foo/bar"
  prereq "chmod 0 .."
  testit '(char*)maybe_absolutize("baz", 0)' "0x0" )

## The remainder of this file tests what sbcl_runtime & core_string
## are after dynamic_init().

# Unfortunately, SBCL behaves a bit differently depending on the
# syntax that's found in argv[0]: the core string (& homedir) will be
# absolute in the $BARE case, but relative in the other cases,
# depending on how people use symlinks.
BARE=sbcl
DOTSLASH=./sbcl
BINSLASH=bin/sbcl

# There are exactly 3 ways that you can use symlinks with SBCL
#
# Let's say a "normal" installation consists of a set of regular files
# at <prefix>bin/sbcl, <prefix>lib/sbcl/sbcl.core,
# <prefix>lib/sbcl/contrib/asdf.fasl, etc.
#
# 1) a set of symlinks at <prefix2>bin/sbcl,
#   <prefix2>lib/sbcl/sbcl.core, etc. each of which resolves to the
#   pathname at the corresponding <prefix> in a normal installation
#   will work. If you execve(<prefix2>bin/sbcl,[sbcl,...],...), the
#   core string should default to <prefix2>lib/sbcl/sbcl.core.
#   Potential use: you keep multiple SBCL versions as normal
#   installations under /path/to/sbcl/<version>; the normal
#   installation's <prefix> might be /path/to/sbcl/2.6.11, and
#   <prefix2> might be /usr/local.
#
# 2) a symlink in an unrelated directory that ultimately resolves to
#    <prefix>bin/sbcl in a normal installation will work; the core
#    string will default to <prefix>lib/sbcl/sbcl.core.  Example: you
#    want a symlink ./sbcl -> /path/to/sbcl/2.6.9/bin/sbcl to have a
#    conveniently short name for that particular version, irrespective
#    of what /usr/local/bin/sbcl links to.
#
# 3) Alternatively, you can have a "weird" installation as set of
#    symlinks at <prefix>bin/sbcl, <prefix>lib/sbcl/sbcl.core,
#    <prefix>lib/sbcl/contrib/asdf.fasl, etc., that do /not/ resolve
#    to a normal installation. If you invoke
#    execve(<prefix>bin/sbcl,[sbcl,...],...), the core string will
#    default to <prefix>lib/sbcl/sbcl.core.
#
# What will not work a symlink in an unrelated directory to the
# <prefix>bin/sbcl in a weird installation. IOW, uses (2) and (3) are
# mutually exclusive.

# Note: although the test cases below only look run the core search,
# this sets up what homedir search looks for, too, in preparation for
# future refactorings.
dynamic_init_prereqs() {
    case "${1:-}" in
        # Symlink case 1. (Note: it does not matter whether the
        # symlink targets are absolute or relative: in case 1,
        # core search will find files under $TEST_PREFIX/bar.)
        -S)
            dynamic_init_prereqs
            prereq 'mkdir foo; mv bin lib foo; mkdir -p bar/bin bar/lib/sbcl/contrib'
            prereq 'ln -s ../../foo/bin/sbcl bar/bin/sbcl'
            prereq 'ln -s ../../../foo/lib/sbcl/sbcl.core bar/lib/sbcl/sbcl.core'
            ;;
        # Symlink case 2
        -s)
            dynamic_init_prereqs
            prereq "ln -s bin/sbcl \"$2\""
            ;;
        # Symlink case 3
        -w)
            prereq "mkdir -p bin lib/sbcl foo"
            prereq "touch foo/bar foo/baz"
            prereq "ln -s ../foo/bar bin/sbcl"
            prereq "ln -s ../../foo/baz lib/sbcl/sbcl.core"
            prereq "mkdir -p bin lib/sbcl/contrib"
            prereq "touch bin/sbcl lib/sbcl/sbcl.core"
            ;;
        # Set up a homedir
        -h|-H)
            prereq "mkdir -p sbcl-home/contrib; touch sbcl-home/sbcl.core"
            dynamic_init_prereqs
            case "$1" in
                -H)
                    SBCL_HOME="$TEST_PREFIX/sbcl-home"; export SBCL_HOME;;
                # For relative SBCL_HOME values
                -h)
                    SBCL_HOME="${2}sbcl-home"; export SBCL_HOME;;
            esac
            ;;
        # normal installation
        *)
            prereq "mkdir -p bin lib/sbcl/contrib"
            prereq "touch bin/sbcl lib/sbcl/sbcl.core"
            ;;
    esac

}

test_dynamic_init() {
    testit "argv[0] = \"$1\", dynamic_init(argc, argv, envp), sbcl_runtime" \
           "$2" "${4:-}"
    testit "argv[0] = \"$1\", dynamic_init(argc, argv, envp), core_string" \
           "$3" "${4:-}"
}

# Normal installation.
( setup dynamic_init:dotslash
  dynamic_init_prereqs
  cd bin; PATH=
  test_dynamic_init "$DOTSLASH" \
                    "$REALDIR/bin/sbcl" \
                    "./../lib/sbcl/sbcl.core" )

( setup dynamic_init:binslash
  dynamic_init_prereqs
  PATH=
  test_dynamic_init "$BINSLASH" \
                    "$REALDIR/bin/sbcl" \
                    "bin/../lib/sbcl/sbcl.core" )

# Movability has historically just used argv[0] verbatim, but some
# non-POSIX shells (e.g., 'zsh -Q', ports of Plan 9 rc) will lookup
# bin/sbcl relative to $PATH. This case would have failed prior to
# December 2026.
( setup dynamic_init:binslash-nonposix-shell
  dynamic_init_prereqs -w
  # search_for_executable() privileges the POSIX shell interpretation
  # of "bin/sbcl" when it finds that file to exist relative to cwd.
  prereq 'mkdir foo; cd foo'
  PATH=$TEST_PREFIX
  testit "argv[0] = \"$BINSLASH\", dynamic_init(argc, argv, envp), sbcl_runtime" \
         "$TEST_PREFIX/bin/sbcl"
  testit "argv[0] = \"$BINSLASH\", dynamic_init(argc, argv, envp), core_string" \
         "$TEST_PREFIX/bin/../lib/sbcl/sbcl.core" )

( setup dynamic_init:bare
  dynamic_init_prereqs
  PATH=bin
  test_dynamic_init "$BARE" \
                    "$REALDIR/bin/sbcl" \
                    "$REALDIR/bin/../lib/sbcl/sbcl.core" )

( setup dynamic_init:bare-implicit-cwd
  dynamic_init_prereqs
  cd bin
  PATH=:
  test_dynamic_init "$BARE" \
                    "$REALDIR/bin/sbcl" \
                    "$REALDIR/bin/../lib/sbcl/sbcl.core" )


( setup dynamic_init:dotslash-symlink1
  dynamic_init_prereqs -S
  cd bar/bin; PATH=
  test_dynamic_init "$DOTSLASH" \
                    "$REALDIR/bar/bin/sbcl" \
                    "./../lib/sbcl/sbcl.core" )

( setup dynamic_init:binslash-symlink1
  dynamic_init_prereqs -S
  cd bar; PATH=
  test_dynamic_init "$BINSLASH" \
                    "$REALDIR/bar/bin/sbcl" \
                    "bin/../lib/sbcl/sbcl.core" )

# When argv[0] is just 'sbcl', we look it up in the $PATH. Modulo file
# system permissions gives an absolute pathname, so the core pathname
# candidate we derive will be absolute.
( setup dynamic_init:bare-symlink1
  dynamic_init_prereqs -S
  cd bar; PATH=bin
  test_dynamic_init "$BARE" \
                    "$REALDIR/bar/bin/sbcl" \
                    "$REALDIR/bar/bin/../lib/sbcl/sbcl.core" )

# Note that this case differs from dotslash-symlink1: there is
# no ./../lib/sbcl/sbcl.core, so core search falls thru to
# dirname(sb_destpath(./sbcl)) + "/../lib/sbcl/sbcl.core"
( setup dynamic_init:dotslash-symlink2
  dynamic_init_prereqs -s "$DOTSLASH"
  PATH=
  test_dynamic_init "$DOTSLASH" \
                    "$REALDIR/sbcl" \
                    "$REALDIR/bin/../lib/sbcl/sbcl.core" )


# Note: there is no binslash-symlink2, because bin/sbcl
# is already a path to the runtime.

( setup dynamic_init:bare-symlink2
  dynamic_init_prereqs -s "$BARE"
  # Unlike the usual $BARE case, here we want to find 'sbcl' in the
  # cwd.
  PATH=
  test_dynamic_init "$BARE" \
                    "$REALDIR/sbcl" \
                    "$REALDIR/bin/../lib/sbcl/sbcl.core" )

( setup dynamic_init:dotslash-weird
  dynamic_init_prereqs -w
  cd bin; PATH=
  test_dynamic_init "$DOTSLASH" \
                    "$REALDIR/bin/sbcl" \
                    "./../lib/sbcl/sbcl.core" )

( setup dynamic_init:binslash-weird
  dynamic_init_prereqs -w
  PATH=
  test_dynamic_init "$BINSLASH" \
                    "$REALDIR/bin/sbcl" \
                    "bin/../lib/sbcl/sbcl.core" )

# This case would have failed prior to December 2026.
( setup dynamic_init:bare-weird
  dynamic_init_prereqs -w
  PATH=bin
  test_dynamic_init "$BARE" \
                    "$REALDIR/bin/sbcl" \
                    "$REALDIR/bin/../lib/sbcl/sbcl.core" )

( setup dynamic_init:bare-absolute-sbcl-home
  dynamic_init_prereqs -H
  PATH=bin
  test_dynamic_init "$BARE" \
                    "$REALDIR/bin/sbcl" \
                    "$SBCL_HOME/sbcl.core" )

( setup dynamic_init:bare-relative-sbcl-home
  dynamic_init_prereqs -h ''
  PATH=bin
  test_dynamic_init "$BARE" \
                    "$REALDIR/bin/sbcl" \
                    "$SBCL_HOME/sbcl.core" )

( setup dynamic_init:dotslash-absolute-sbcl-home
  dynamic_init_prereqs -H
  cd bin; PATH=
  test_dynamic_init "$DOTSLASH" \
                    "$REALDIR/bin/sbcl" \
                    "$SBCL_HOME/sbcl.core" )

( setup dynamic_init:dotslash-relative-sbcl-home
  dynamic_init_prereqs -h '../'
  cd bin; PATH=
  test_dynamic_init "$DOTSLASH" \
                    "$REALDIR/bin/sbcl" \
                    "$SBCL_HOME/sbcl.core" )

( setup dynamic_init:binslash-absolute-sbcl-home
  dynamic_init_prereqs -H
  PATH=bin
  test_dynamic_init "$BINSLASH" \
                    "$REALDIR/bin/sbcl" \
                    "$SBCL_HOME/sbcl.core" )

( setup dynamic_init:binslash-relative-sbcl-home
  dynamic_init_prereqs -h ''
  PATH=bin
  test_dynamic_init "$BINSLASH" \
                    "$REALDIR/bin/sbcl" \
                    "$SBCL_HOME/sbcl.core" )

# check that sbcl_runtime comes out with any crud removed from
# argv[0]. (This is mostly an aesthetic, not functional, concern.)
# See runtime.c about whether we want the defaulted core (& homedir)
# to come out tidied.
( setup dynamic_init:dotslash-crud
  dynamic_init_prereqs  # normal installation
  cd bin; PATH=
  CRUD=.///./
  test_dynamic_init ${CRUD}sbcl \
                    "$REALDIR/bin/sbcl" \
                    "${CRUD}../lib/sbcl/sbcl.core" )

( setup dynamic_init:binslash-crud
  dynamic_init_prereqs  # normal installation
  PATH=
  CRUD=.///./
  test_dynamic_init ${CRUD}bin/sbcl \
                    "$REALDIR/bin/sbcl" \
                    "${CRUD}bin/../lib/sbcl/sbcl.core" )

# Check sb_destpath()'s call of tidy_pathname() actually tidies
# things.
( setup dynamic_init:bare-destpath-crud
  dynamic_init_prereqs  # normal installation
  prereq 'mkdir -p foo/bar'
  # Target contains some crud that should get tidied
  prereq "ln -s ../..////bin/./sbcl foo/bar/sbcl"
  PATH=foo/bar
  test_dynamic_init "$BARE" \
                    "$REALDIR/foo/bar/sbcl" \
                    "$REALDIR/foo/bar/../../bin/../lib/sbcl/sbcl.core" )

exit $EXIT_TEST_WIN
