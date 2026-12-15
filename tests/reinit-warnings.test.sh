#!/bin/sh

# tests related to warnings during reinitialization

# This software is part of the SBCL system. See the README file for
# more information.
#
# While most of SBCL is derived from the CMU CL system, the test
# files (like this one) were written from scratch after the fork
# from CMU CL.
#
# This software is in the public domain and is provided with
# absolutely no warranty. See the COPYING and CREDITS files for
# more information.

. ./subr.sh

# We'll only be exercising UTF-8 decoding problems that don't happen
# on #-sb-unicode, and I don't think we can create invalidly encoded
# filenames on MacOS or Windows.
skip_file_on '(:or (:not :sb-unicode) (:or :darwin :win32))'

# 'grep -q' will close its stdin, giving us an infinite pipe error on
# our stderr.
grep_quietly() { grep "$1" > /dev/null; }

run_sbcl_quietly() { run_sbcl $@ >/dev/null 2>&1; }

# Expect a decoding error
echo '' | run_sbcl `printf '\200'` 2>&1 | grep_quietly decoding.error
check_status_maybe_lose 'default toplevel reports bad argv' $? 0 ''

use_test_subdirectory

BADDIR=$(printf 'a/\200')
mkdir -p "$BADDIR"
cd "$BADDIR"
# We want a decoding message in the default toplevel.
echo '' | run_sbcl 2>&1 | grep_quietly decoding.error
check_status_maybe_lose 'default toplevel reports bad cwd' $? 0 ''
# We do not want a decoding error message from a script...
echo '(write-line "hello, world")' | run_sbcl --script 2>&1 | \
    grep_quietly decoding.error
check_status_maybe_lose 'script does not always report bad cwd' $? 1 ''
# ...unless the user asks for it
echo '(sb-sys:finish-initialization-warnings)' | \
    run_sbcl --script 2>&1 | \
    grep_quietly decoding.error
check_status_maybe_lose 'script can report bad cwd' $? 0 ''
# And the same for custom toplevels
echo '(save-lisp-and-die "hello.core"
          :toplevel (lambda () (write-line "hello, world")))' | \
              run_sbcl_quietly && run_sbcl_with_core hello.core 2>&1 | \
              grep_quietly decoding.error
check_status_maybe_lose 'custom toplevel does not always report bad cwd' $? 1 ''
echo '(save-lisp-and-die "warn.core"
          :toplevel (lambda () (sb-sys:finish-initialization-warnings)))' | \
              run_sbcl_quietly && run_sbcl_with_core warn.core 2>&1 | \
              grep_quietly decoding.error
check_status_maybe_lose 'custom toplevel can report bad cwd' $? 0 ''


exit $EXIT_TEST_WIN
