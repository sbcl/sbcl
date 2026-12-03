#!/bin/sh

# tests related to miscellaneous runtime option behavior.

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

# What's going on here:
# 1. the $SETSID will prevent LDB from running on the tty
# 2. the pipe is so that either Lisp or LDB gets an EOF,
# 3. the debugger hook exits with a distinguished value and without
#    printing a backtrace (so we can distinguish the runtime's
#    backtrace)
# So if this exits with status 1, it wasn't from Lisp,
SETSID=
tmpout=/dev/null
tmperr=/dev/null
testit() {
    echo '' | \
    $SETSID "$SBCL_RUNTIME" --core "$SBCL_CORE" \
            --noinform $@ \
            --eval '(setf *invoke-debugger-hook* (lambda (c h) c h (exit :code 17 :abort t)))' \
            --eval '(labels ((foo () (list (foo)))) (foo))' >$tmpout 2>$tmperr
}

# Test testit. Note that we'll check many things about what & where
# the runtime writes things, but our purpose in this file isn't to
# check where Lisp writes. This portion should work on Windows, too.
testit
check_status_maybe_lose "no runtime options: Lisp error upon corruption" $? 17 ''

# It appears the "corruption" scenarios we're testing for here behave
# differently enough on Windows that there's no point running this.
if [ "$SBCL_SOFTWARE_TYPE" = Win32 ]; then exit $EXIT_TEST_WIN; fi

use_test_subdirectory
tmpout=$TEST_FILESTEM.lisp-out
tmperr=$TEST_FILESTEM.lisp-err

# We want this to force LDB to use stdin/stderr.
SETSID=./setsid.exe
set -e
cat >setsid.c<<EOF
#include <unistd.h>
int main(int argc, char **argv){
    ++argv;
    if (setsid() == -1)
        return 1;
    execvp(argv[0], argv);
    return 1;
}
EOF
cc -o $SETSID setsid.c
set +e

testit --lose-on-corruption --disable-ldb
# default_lossage_handler() calls exit(1). (So does LDB, though.)
check_status_maybe_lose "--script: exit 1 upon corruption" $? 1 ''
# we should not see an "ldb>" prompt in $tmperr
grep -q 'ldb>' $tmperr
check_status_maybe_lose "--script: no ldb upon corruption" $? 1 ''
# $tmperr should be non-empty
[ -s $tmperr ]
check_status_maybe_lose "--script: corruption lossage on stderr" $? 0 ''
# $tmpout should be empty
[ -s $tmpout ]
check_status_maybe_lose "--script: corruption lossage not on stdout" $? 1 ''
# We ought to ensure that the "--disable-ldb" behavior actually
# happened (merely verifying that "ldb>" didn't appear allows for
# false positives). It's not very practical to grep for what
# print_lisp_backtrace() prints across targets, though.
[ $(cat $tmperr | wc -l) -gt 50 ]
check_status_maybe_lose "--script: corruption lossage probably contains a backtrace" $? 0 ''

rm -f $tmpout $tmperr

exit $EXIT_TEST_WIN
