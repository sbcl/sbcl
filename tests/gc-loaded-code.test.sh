#!/bin/sh

# Test that code loaded from a core keeps the objects stored in it alive.

# The runtime marks which pages of the loaded code are occupied only when the
# first GC needs it. If it failed to do that, the GC would not scan the code,
# and it would free an object which only the code refers to.

. ./subr.sh

run_sbcl <<EOF
  (exit :code (if (member :immobile-space sb-impl:+internal-features+) 0 2))
EOF
[ $? = 0 ] || skip_file "no immobile space"

use_test_subdirectory

tmpcore=$TEST_FILESTEM.core

run_sbcl <<EOF
  (setq sb-c::*compile-to-memory-space* :immobile)
  (defun holder () (load-time-value (list :old) t))
  (compile 'holder)
  ;; Replace the constant of HOLDER with a newly allocated object.
  (defun store-new-object ()
    (let* ((code (sb-kernel:fun-code-header #'holder))
           (index (loop for i from sb-vm:code-constants-offset
                        below (sb-kernel:code-header-words code)
                        when (eq (sb-kernel:code-header-ref code i) (holder))
                        return i)))
      (setf (sb-kernel:code-header-ref code index)
            (list :new (make-string 100 :initial-element #\x)))
      nil))
  (compile 'store-new-object)
  (save-lisp-and-die "$tmpcore")
EOF
run_sbcl_with_core "$tmpcore" --noinform --no-userinit --no-sysinit --noprint \
    --disable-debugger <<EOF
  ;; Store in another thread, so that this stack can not keep the object alive.
  #+sb-thread (sb-thread:join-thread
               (sb-thread:make-thread #'store-new-object))
  #-sb-thread (store-new-object)
  (defvar *junk*)
  ;; Collect, and reuse whatever memory was freed.
  (loop repeat 5
        do (gc :full t)
           (dotimes (i 20000)
             (setf *junk* (make-list 1000 :initial-element i))))
  (exit :code (if (equal (holder)
                         (list :new (make-string 100 :initial-element #\x)))
                  $EXIT_LISP_WIN
                  $EXIT_LOSE))
EOF
check_status_maybe_lose "object stored in loaded code survives GC" $?

exit $EXIT_TEST_WIN
