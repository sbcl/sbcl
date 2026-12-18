#!/bin/sh

. ./subr.sh

# Portions of this file are skipped on Windows:
#
# 1. the ones that rely on SBCL's ability to resolve a symlink.
# 2. Ones that set PATH. (For some reason these work for me (RMK) in a
#    local Win10 VM with msys2 & ucrt64, but not in GH CI. The error
#    is "search failed: 127", so I guess the issue must be the PATH
#    setting.)

# Set in subr.sh; we need it unset exercise core & homedir searches.
unset SBCL_HOME

# Some of the cleanups here start in a random cwd or with a random
# $PATH.
ORIG_PATH="$PATH"
pretrap(){
    PATH="$ORIG_PATH"
    cd "$TEST_DIRECTORY"
}

# Does this exercise anything that run-sbcl.sh (or, indeed, running
# the test suite itself) does not?
( cd ..
  SBCL_HOME=obj/sbcl-home/ ./src/runtime/sbcl --noinform --core output/sbcl.core --disable-debugger --eval '(print (require :asdf))' --disable-debugger --eval "(exit :code $EXIT_LISP_WIN)" > /dev/null )
check_status_maybe_lose 'SBCL runs in the source tree' $?

use_test_subdirectory

set -u
set -e

INST="$TEST_DIRECTORY/test-sbcl-install"
# For tests that trash the installation
ALTINST="$TEST_DIRECTORY/alternate-test-sbcl-install"

( unset SBCL_HOME; # subr.sh sets this
  cd "$SBCL_PWD/.." && ./install.sh --prefix="$INST" > /dev/null )
check_status_maybe_lose 'Installation' $? 0 ''

# There are many combinations to test, differing byhow we interpret
# the syntax in argv[0], whether our interpretation names a symlink or
# regular file, and whether --core is supplied.  We can derive
# descriptions of each case from argv[0] & the file system.
testit()(
    set +e
    case $PATH in
        .|bin)
            pathdesc="PATH=$PATH";;
        *)
            pathdesc="an absolute dir in PATH";;
    esac
    case "$1" in
        sbcl|sym-sbcl) testname="${TESTGROUP:-}$1 in $pathdesc,";;
        ./sbcl|./sym-sbcl|./bin/sbcl) testname="${TESTGROUP:-}$1,";;
        *) testname="${TESTGROUP:-}Absolute sbcl,";;
    esac
    if test -L $(command -v "$1"); then
        testname="$testname symlink,"
    else
        testname="$testname regular file,"
    fi
    if test $# -gt 1; then
        testname="$testname core search"
        else
        testname="$testname no core search"
    fi
    runtime="$1"; shift
    # Uncomment this to see what's going on when something's broken.
    #SHOW='(print (extern-alien "sbcl_runtime" c-string)) (print (extern-alien "sbcl_runtime_home" c-string))'
    "$runtime" --noinform "$@" --disable-debugger \
               --eval "(progn ${SHOW:-} (print (require :asdf)) (terpri))" \
               --eval "(exit :code $EXIT_LISP_WIN)" > /dev/null
    check_status_maybe_lose "$testname" $?
)

# Base cases
( TESTGROUP='(Basic) '
  testit "$INST/bin/sbcl"
  ( cd "$INST/bin" && testit  ./sbcl )
  if [ "$SBCL_SOFTWARE_TYPE" = "Win32" ]; then
      echo 'skipping test that sets PATH on Windows'
  else
      PATH="$INST/bin" testit sbcl
  fi
  # Ensure homedir search works when core search is not run.
  testit "$INST/bin/sbcl" --core "$INST/lib/sbcl/sbcl.core"
  if [ "$SBCL_SOFTWARE_TYPE" = "Win32" ]; then
      echo 'skipping test that sets PATH on Windows'
  else
      PATH="$INST/bin" testit sbcl --core "$INST/lib/sbcl/sbcl.core"
  fi
  (cd "$INST/bin" && testit ./sbcl --core "$INST/lib/sbcl/sbcl.core" ) )

# Symlink to bin/sbcl from a random directory.
if [ "$SBCL_SOFTWARE_TYPE" = "Win32" ]; then
    # This group can only be exercised if we learn how to resolve
    # Windows symlinks.
    echo 'skipping (Stray symlink) group on Windows'
else
    ( cd "$INST"
      ln -s bin/sbcl sym-sbcl
      trap 'pretrap; rm "$INST/sym-sbcl"' EXIT
      TESTGROUP='(Stray symlink) '
      testit ./sym-sbcl
      PATH=. testit sym-sbcl
      # This case was failing on MacOS from 2.6.8 to 2.6.11.
      testit ./sym-sbcl --core "$INST/lib/sbcl/sbcl.core"
      PATH=. testit sym-sbcl --core "$INST/lib/sbcl/sbcl.core" )
fi

# Make sure core & homedir search work when the whole installation tree
# are symlinks that bottom out in an installation tree of regular files.
( mkdir "$ALTINST"
  cd "$TEST_DIRECTORY"
  trap 'pretrap; rm -r "$ALTINST"' EXIT
  (cd "$INST" && find . -type d | while read d; do mkdir -p "$ALTINST/$d"; done)
  (cd "$INST" && find . -type f | while read f; do ln -s "$INST/$f" "$ALTINST/$f"; done)
  cd "$ALTINST"
  TESTGROUP='(Translated symlinks) '
  testit ./bin/sbcl
  if [ "$SBCL_SOFTWARE_TYPE" = "Win32" ]; then
      echo 'skipping test that sets PATH on Windows'
  else
      PATH=bin testit sbcl
      (cd bin && PATH=. testit sbcl)
  fi)

# Make sure the core & homedir searches work when the installation are
# symlinks that bottom out in a weird layout whose pathnames do not
# help as an input to finding a core. Note this test needs
# dirname(realpath(./bin/sbcl)) to *not* be a sibling of ./bin.  None
# of this was tested for prior to 2.6.12, and would not have worked
# reliably anyplace but MacOS.
( cp -R "$INST" "$ALTINST"
  trap 'pretrap; rm -r "$ALTINST"' EXIT
  cd "$ALTINST"
  mkdir -p foo/bar
  mv bin/sbcl foo/bar/decafbad
  ln -s ../foo/bar/decafbad bin/sbcl
  mv lib/sbcl/sbcl.core foo/bar/feedbeef
  ln -s ../../foo/bar/feedbeef lib/sbcl/sbcl.core
  TESTGROUP='(Weird symlinks) '
  # It's unnecessary to move & symlink asdf.fasl, since homedir search
  # merely looks for contrib/. If it does not find contrib/ relative to
  # the runtime pathname, it won't find it under foo.
  testit ./bin/sbcl
  if [ "$SBCL_SOFTWARE_TYPE" = "Win32" ]; then
      echo 'skipping test that sets PATH on Windows'
  else
      PATH=bin testit sbcl
  fi
  testit ./bin/sbcl --core lib/sbcl/sbcl.core
  if [ "$SBCL_SOFTWARE_TYPE" = "Win32" ]; then
      echo 'skipping test that sets PATH on Windows'
  else
      PATH=bin testit sbcl --core lib/sbcl/sbcl.core
  fi )

# Windows .msi layout.
( cd "$INST"
  mkdir win32
  trap 'pretrap; rm -r "$INST/win32"' exit
  cp -R bin/sbcl lib/sbcl/sbcl.core lib/sbcl/contrib win32
  cd win32
  TESTGROUP='(Win32 layout) '
  testit ./sbcl
  if [ "$SBCL_SOFTWARE_TYPE" = "Win32" ]; then
      echo 'skipping test that sets PATH on Windows'
  else
      PATH=. testit sbcl
  fi
  testit ./sbcl --core sbcl.core
  if [ "$SBCL_SOFTWARE_TYPE" = "Win32" ]; then
      echo 'skipping test that sets PATH on Windows'
  else
      PATH=. testit sbcl --core sbcl.core
  fi )

exit $EXIT_TEST_WIN
