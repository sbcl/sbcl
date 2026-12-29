;;;; support for threads in the target machine

;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; This software is derived from the CMUCL system, which was
;;;; written at Carnegie Mellon University and released into the
;;;; public domain. The software is in the public domain and is
;;;; provided with absolutely no warranty. See the COPYING and CREDITS
;;;; files for more information.

(in-package "SB-THREAD")

#+(or linux win32 freebsd darwin openbsd)
(defmacro my-kernel-thread-id () `(thread-os-tid *current-thread*))

;;; CAS Lock
;;;
;;; Locks don't come any simpler -- or more lightweight than this. While
;;; this is probably a premature optimization for most users, we still
;;; need it internally for implementing condition variables outside Futex
;;; builds.

(defmacro with-cas-lock ((place) &body body)
  "Run BODY with interrupts disabled and *CURRENT-THREAD*
compare-and-swapped into PLACE instead of NIL. PLACE must be a place
acceptable to SB-EXT:COMPARE-AND-SWAP, and must initially hold NIL.

WITH-CAS-LOCK is suitable mostly when the critical section needing protection
is very small, and cost of allocating a separate lock object would be
prohibitive. While it is the most lightweight locking constructed offered by
SBCL, it is also the least scalable if the section is heavily contended or
long.

WITH-CAS-LOCK can be entered recursively."
  `(without-interrupts
     (%with-cas-lock (,place) ,@body)))

(defmacro %with-cas-lock ((place) &body body &environment env)
  (with-unique-names (owner self)
    (multiple-value-bind (vars vals old new cas-form read-form)
        (sb-ext:get-cas-expansion place env)
      `(let* (,@(mapcar #'list vars vals)
              (,owner (progn
                        (barrier (:read))
                        ,read-form))
              (,self *current-thread*)
              (,old nil)
              (,new ,self))
         (unwind-protect
              (progn
                (unless (eq ,owner ,self)
                  (loop until (loop repeat 100
                                    when (and (progn
                                                (barrier (:read))
                                                (not ,read-form))
                                              (not (setf ,owner ,cas-form)))
                                    return t
                                    else
                                    do (sb-ext:spin-loop-hint))
                        do (thread-yield)))
                ,@body)
           (unless (eq ,owner ,self)
             (let ((,old ,self)
                   (,new nil))
               (unless (eq ,old ,cas-form)
                 (bug "Failed to release CAS lock!")))))))))

(defmacro grab-cas-lock (place &environment env)
  (with-unique-names (owner self)
    (multiple-value-bind (vars vals old new cas-form read-form)
        (sb-ext:get-cas-expansion place env)
      `(let* (,@(mapcar #'list vars vals)
              (,owner (progn
                        (barrier (:read))
                        ,read-form))
              (,self *current-thread*)
              (,old nil)
              (,new ,self))
         (unless (eq ,owner ,self)
           (loop until (loop repeat 100
                             when (and (progn
                                         (barrier (:read))
                                         (not ,read-form))
                                       (not (setf ,owner ,cas-form)))
                             return t
                             else
                             do (sb-ext:spin-loop-hint))
                 do (thread-yield)))))))

(defmacro release-cas-lock (place &environment env)
  (with-unique-names (self)
    (multiple-value-bind (vars vals old new cas-form read-form)
        (sb-ext:get-cas-expansion place env)
      (declare (ignore read-form))
      `(let* (,@(mapcar #'list vars vals)
              (,self *current-thread*))
         (let ((,old ,self)
               (,new nil))
           (unless (eq ,old ,cas-form)
             (bug "Failed to release CAS lock!")))))))
;;; Conditions

(define-condition thread-error (error)
  ((thread :reader thread-error-thread :initarg :thread))
  (:documentation
   "Signalled when thread operations fail.
The offending thread is initialized by the :THREAD initialization argument and
read by the function THREAD-ERROR-THREAD."))

(define-condition simple-thread-error (thread-error simple-condition)
  ())

(define-condition thread-deadlock (thread-error)
  ((cycle :initarg :cycle :reader thread-deadlock-cycle))
  (:report
   (lambda (condition stream)
     (let* ((*print-circle* t)
            (cycle (thread-deadlock-cycle condition))
            (start (caar cycle)))
       (format stream "Deadlock cycle detected:~%")
       (loop for part = (pop cycle)
             while part
             do (format stream "    ~S~%  waited for:~%    ~S~%  owned by:~%"
                        (car part)
                        (cdr part)))
       (format stream "    ~S~%" start))))
  (:documentation "When GRAB-MUTEX finds that the mutex is owned by
another thread, it performs heuristic deadlock detection and may
signal this condition. The detection is conservative: the deadlocks it
detects are real deadlocks, but not all deadlocks are detected. In
particular, non-mutex sources of blocking are not considered."))

(setf (documentation 'thread-deadlock-cycle 'function)
      "Return the deadlocking cycle detected as a list of THREAD, MUTEX
conses.")

(setf (documentation 'thread-error-thread 'function)
      "Return the offending thread that the THREAD-ERROR pertains to.")

(define-condition symbol-value-in-thread-error (cell-error thread-error)
  ((info :reader symbol-value-in-thread-error-info :initarg :info))
  (:report
   (lambda (condition stream)
     (destructuring-bind (op problem)
         (symbol-value-in-thread-error-info condition)
       (format stream "Cannot ~(~A~) value of ~S in ~S: ~S"
               op
               (cell-error-name condition)
               (thread-error-thread condition)
               (ecase problem
                 (:unbound-in-thread "the symbol is unbound in thread.")
                 (:no-tls-value "the symbol has no thread-local value.")
                 (:thread-dead "the thread has exited.")
                 (:invalid-tls-value "the thread-local value is not valid."))))))
  (:documentation
   "Signalled when SYMBOL-VALUE-IN-THREAD or its SETF version fails due to e.g.
the symbol not having a thread-local value, or the target thread having
exited. The offending symbol can be accessed using CELL-ERROR-NAME, and the
offending thread using THREAD-ERROR-THREAD."))

(define-condition join-thread-error (thread-error)
  ((problem :initarg :problem :reader join-thread-problem))
  (:report (lambda (c s)
             (ecase (join-thread-problem c)
               (:abort
                (format s "Joining thread failed: thread ~A ~
                           did not return normally."
                        (thread-error-thread c)))
               (:timeout
                (format s "Joining thread timed out: thread ~A ~
                           did not exit in time."
                        (thread-error-thread c)))
               (:foreign
                (format s "Joining thread failed: thread ~A ~
                           is not a lisp thread."
                        (thread-error-thread c)))
               (:self-join
                (format s "In thread ~A, attempt to join the current ~
                           thread."
                        (thread-error-thread c))))))
  (:documentation
   "Signalled when joining a thread fails due to abnormal exit of the thread
to be joined. The offending thread can be accessed using
THREAD-ERROR-THREAD."))

(setf (documentation 'join-thread-problem 'function)
      "Return the reason that a JOIN-THREAD-ERROR was signaled.
Possible values are :TIMEOUT, :ABORT, :FOREIGN, and :SELF-JOIN.")

(define-deprecated-function :late "1.0.29.17" join-thread-error-thread thread-error-thread
    (condition)
  (thread-error-thread condition))

(define-condition interrupt-thread-error (thread-error) ()
  (:report (lambda (c s)
             (format s "Interrupt thread failed: thread ~A has exited."
                     (thread-error-thread c))))
  (:documentation
   "Signalled when interrupting a thread fails because the thread has already
exited. The offending thread can be accessed using THREAD-ERROR-THREAD."))

(define-deprecated-function :late "1.0.29.17" interrupt-thread-error-thread thread-error-thread
    (condition)
  (thread-error-thread condition))

(defmacro try-set-os-thread-name (str)
  #-sb-thread (declare (ignore str))
  ;; If NIL or non-base-string, just leave the OS thread name alone
  #+sb-thread
  `(with-alien ((sb-set-os-thread-name (function void system-area-pointer) :extern))
     (let ((str ,str))
       (when (simple-base-string-p str)
         (with-pinned-objects (str)
           (alien-funcall sb-set-os-thread-name (vector-sap str)))))))

(declaim (inline thread-name))
(defun thread-name (thread)
 "Name of the thread. Can be assigned to using SETF. A thread name must be
a simple-string (not necessarily unique) or NIL."
  (thread-%name thread))
(defun (setf thread-name) (name thread)
  (let ((name (possibly-base-stringize-to-heap name)))
    (setf (thread-%name thread) name) ; will fail if non-simple
    ;; Not all native thread APIs can set the name of a random thread, so only try to do it
    ;; if changing your own name.
    (when (eq thread *current-thread*) (try-set-os-thread-name name)))
  name)

(defmethod print-object ((thread thread) stream)
  (print-unreadable-object (thread stream :type t :identity t)
    (let* ((values (cond ((thread-alive-p thread) :running)
                         ;; don't call JOIN-THREAD, just read the result if ALIVE-P is NIL
                         ((listp (thread-result thread)) (thread-result thread))
                         (t :aborted)))
           (state (cond ((eq values :running)
                         (let* ((thing (progn
                                         (barrier (:read))
                                         (thread-waiting-for thread))))
                           (typecase thing
                             (null '(:running))
                             (cons
                              ;; It's a DX cons, can't look at it.
                              (list "waiting on a mutex with a timeout"))
                             (t
                              (list "waiting on:" thing)))))
                        ((eq values :aborted) '(:aborted))
                        (t :finished)))
           (*print-array* nil)
           ;; Don't want to see 10,000 strings or something
           (*print-length* 2)
           (*print-level* 4))
      (format stream
              ;; if not finished, show the STATE as a list.
              ;; if finished, show the VALUES.
              "~@[tid=~D ~]~@[~S ~]~:[~{~I~A~^~2I~_ ~}~_~;~A~:[ no values~; values: ~:*~{~S~^, ~}~]~]"
              (or #+(or linux win32 freebsd darwin openbsd)
                  (thread-os-tid thread))
              (thread-name thread)
              (eq :finished state)
              state
              values))))

(defmethod print-object ((mutex mutex) stream)
  (let ((name (mutex-name mutex)))
    (print-unreadable-object (mutex stream :type t :identity (not name))
      #+sb-futex
      (format stream "~@[~S ~]~[free~;taken~;contended~:;err~] owner=~X"
              name (mutex-state mutex) (vmthread-name (mutex-%owner mutex)))
      #-sb-futex
      (let ((owner (mutex-owner mutex))
            (*print-circle* t))
        (if owner
            (format stream "~@[~S ~]~2I~_owner: ~S" name owner)
            (format stream "~@[~S ~](free)" name))))))

(setf (documentation 'thread-ephemeral-p 'function)
      "Return T if THREAD is ephemeral, which indicates that this thread
is used by SBCL for internal purposes. Specifically, this means that
our runtime knows how to terminate this thread cleanly prior to core
file saving without signalling an error in that case.")

(setf (documentation 'thread-os-tid 'function)
      "Return the ID of the OS thread that THREAD maps or mapped onto.
For example, the OS thread ID is `gettid(2)` on Linux and
`GetCurrentThreadId` on Windows.

Note that this function is racy on two fronts: first, the return value
may be 0 if THREAD has not completed its initialization; second, the
OS thread with the returned ID may have already exited.")

;;; Ensure that THREAD is in *ALL-THREADS*.
(defmacro update-all-threads (key thread)
  `(let ((addr ,key))
     (barrier (:read))
     (let ((old *all-threads*))
       (loop
         ;; If ADDR exists, then we have a bug in the thread exit handler.
         ;; The workaround here would be to delete the old thread first,
         ;; but I'd rather find out about the bug than bury it.
         (aver (not (avl-find addr old)))
         (let ((new (avl-insert old addr ,thread)))
           (when (eq old (setq old (sb-ext:cas *all-threads* old new))) (return)))))))

(defun %thread-from-tid (os-tid)
  (declare (type (unsigned-byte 32) os-tid))
  (avltree-filter (lambda (node &aux (thread (avlnode-data node)))
                    (when (= (thread-os-tid thread) os-tid)
                      (return-from %thread-from-tid thread)))
                  *all-threads*))

#-bitpacked-mutex
(progn
(defun vmthread-name (vmthread)
  (binding* ((node (avl-find (vmthread-id->addr vmthread) *all-threads*) :exit-if-null)
             (thread (avlnode-data node) :exit-if-null)
             (name (thread-name thread) :exit-if-null))
    (return-from vmthread-name name))
  vmthread) ; lacking a string, the identifier constitutes its name

;;; Translate a 'struct thread*' to a SB-THREAD:THREAD.
;;; I'd like to do this simply by reading the 'lisp_thread' field,
;;; but that's dangerous.  Ultimately I think we will have to either store a
;;; refcount in the structure (freeing it only when its last referer is gone)
;;; or implement hazard pointers. Either one is going to be tricky because we can't
;;; store the refcount in the structure if it can go away while we're trying
;;; to increment the count. But having the ability to manipulate the structure
;;; of any thread from any thread would simplify other things in this file
;;; as well as making MUTEX-OWNER more efficient.
(defun mutex-owner-lookup (vmthread)
  ;; Convert the "fixnum-encoded" thread ID to a word.
  ;; It's possible that a race could cause find to fail. If the mutex
  ;; really has a dead thread as its owner, you've got bigger problems.
  ;; Moreover, because 'struct thread' can be recycled (very quickly)
  ;; it's possible for the following sequence to occur: thread T1 at address A1
  ;; grabs the mutex, then thread T2 reads MUTEX-%OWNER slot, then T1 exits
  ;; and T3 gets allocated at address A1, and grabs the mutex.
  ;; Thread T2 then performs AVL-FIND and concludes that T3 is the apparent owner.
  ;; Well, as the docstring at MUTEX-OWNER says, it is "racy by design".
  (acond ((avl-find (vmthread-id->addr vmthread) *all-threads*) (avlnode-data it))
         ((= vmthread 0) nil)
         ;; This is the same keyword that SYMBOL-VALUE-IN-THREAD can return on error.
         ;; If people don't like seeing it, we could return instead
         ;;   (LOAD-TIME-VALUE (%make-thread "dead-thread" nil nil))
         ;; indicating that you observed a value of %OWNER which no longer exists.
         (t :thread-dead))))

#+bitpacked-mutex
(progn
(defmacro pack-mutex-state (state owner) `(logior (ash ,owner 32) ,state))
(defun vmthread-name (os-tid)
  (or (awhen (%thread-from-tid os-tid) (thread-name it)) os-tid))
(defun mutex-owner-lookup (os-tid)
  (cond ((%thread-from-tid os-tid))
        ((= os-tid 0) nil)
        (t :thread-dead))))

(defun %list-all-threads ()
  ;; No lock needed, just an atomic read, since tree mutations can't happen.
  ;; Of course by the time we're done collecting nodes, the tree can have
  ;; been replaced by a different tree.
  (barrier (:read))
  (avltree-filter (lambda (node)
                    (let ((thread (avlnode-data node)))
                      (when (= (thread-%visible thread) 1)
                        thread)))
                  *all-threads*))

(defun list-all-threads ()
  "Return a list of the live threads. Note that the return value is
potentially stale even before the function returns, as new threads may be
created and old ones may exit at any time."
  (delete sb-impl::*finalizer-thread* (%list-all-threads)))

;;; used by debug-int.lisp to access interrupt contexts

(sb-ext:define-load-time-global *initial-thread* nil)

;;; Inheriting the active arena was probably a terrible idea.
;;; For backwards-compatibility this defaults to T,
;;; but for most purposes this is better off as NIL.
(sb-ext:define-load-time-global *arena-inheritance* t)

;;; *JOINABLE-THREADS* is a list of THREAD instances.
;;; I had attempted to construct the list using the thread's memory to create cons
;;; cells but that turned out to be flawed- the cells must be freshly heap-allocated,
;;; because ATOMIC-POP is vulnerable to the A/B/A problem if cells are reused.
;;; Example: initial state: *JOINABLE-THREADS* -> node1 -> node2 -> node3.
;;; After reading *JOINABLE-THREADS* we want to CAS it to node2.
;;; If, after reading the variable, all of node1, node2, and node3 are popped
;;; by another thread, and then node1 is reused, and made to point to node4,
;;; then the new state is: *JOINABLE-THREADS* -> node1 -> node4
;;; which looks like CAS(*joinable-threads*, node1, node2) should succeed,
;;; but it should not. The LL/SC model would detect that, but CAS can not.
;;;
;;; A thread is pushed into *JOINABLE-THREADS* while still using its lisp stack.
;;; This is fine, because the C code will perform a join, which will effectively
;;; wait until the lisp thread is off its stack. It won't have to wait long,
;;; because pushing into *JOINABLE-THREADS* is the last thing to happen in lisp.
;;; In theory we could support some mode of keeping the memory while joining
;;; the pthread, but we currently do not.
(sb-ext:define-load-time-global *joinable-threads* nil)
(declaim (list *joinable-threads*)) ; list of threads

(defvar *session*)

(defun init-main-thread ()
  (/show0 "Entering INIT-MAIN-THREAD")
  (let* ((name "main thread")
         (thread
          #-sb-thread (sap-ref-lispobj (current-thread-sap)
                                       (ash sb-vm::thread-lisp-thread-slot sb-vm:word-shift))
          #+sb-thread *current-thread*)) ; an ordinary read of the TLS
    ;; Run the macro-generated function which writes some values into the TLS,
    ;; most especially *CURRENT-THREAD*.
    (setf *initial-thread* thread)
    (init-thread-local-storage thread)
    (setf (%instance-layout thread) #.(find-layout 'thread)
          (thread-%name thread) name
          (%instance-ref thread (get-dsd-index thread semaphore)) (make-semaphore :name name)
          (%instance-ref thread (get-dsd-index thread storage-lock))
          (make-mutex :name "thread memory"))
    ;; Not uncoincidentally, the variables assigned here are also
    ;; listed in SB-KERNEL::+SAVE-LISP-CLOBBERED-GLOBALS+
    (setf sb-impl::*exit-lock* (make-mutex :name "Exit Lock")
          sb-vm::*allocator-mutex* (make-mutex :name "Allocator")
          *make-thread-lock* (make-mutex :name "Make-Thread Lock"))
    (setf *joinable-threads* nil)
    (setq *session* (new-session thread))
    (setq *all-threads*
          (avl-insert nil
                      (sb-thread::thread-primitive-thread sb-thread:*current-thread*)
                      thread))))

(defun main-thread ()
  "Return the main thread of the process."
  *initial-thread*)

(declaim (inline main-thread-p))
(defun main-thread-p (&optional (thread *current-thread*))
  "True if THREAD, defaulting to current thread, is the main thread of the process."
  ;; Though it would have made perfect sense to constrain THREAD to be a THREAD,
  ;; it's pretty much certain that users do this:
  ;;   (defparameter *maybe-thread* nil)
  ;; and then before making the thread:
  ;;   (MAIN-THREAD-P some-variable-bound-to-*maybe-thread*)
  ;; because I found at least one example of that pattern in a local test.
  ;; [If this predicate were meant to be total, then its arg ought to have been
  ;; named OBJECT, as is tradition]
  (declare (type (or thread null) thread))
  (eq thread *initial-thread*))

(locally (declare (sb-c::tlab :system)) (defun sys-tlab-list (&rest args) args))

(defmacro return-from-thread (values-form &key allow-exit)
  "Unwind from and terminate the current thread, with values from
VALUES-FORM as the results visible to JOIN-THREAD.

If current thread is the main thread of the process (see
MAIN-THREAD-P), signals an error unless ALLOW-EXIT is true, as
terminating the main thread would terminate the entire process. If
ALLOW-EXIT is true, returning from the main thread is equivalent to
calling SB-EXT:EXIT with :CODE 0 and :ABORT NIL."
  `(%return-from-thread (multiple-value-call #'sys-tlab-list ,values-form) ,allow-exit))

(defun %return-from-thread (values allow-exit)
  (let ((self *current-thread*))
    (cond ((main-thread-p self)
           (unless allow-exit
             (error 'simple-thread-error
                    :format-control "~@<Tried to return ~S as values from main thread, ~
                                     but exit was not allowed.~:@>"
                    :format-arguments (list values)
                    :thread self))
           (sb-ext:exit :code 0))
          (t
           (throw '%return-from-thread (values-list values))))))

(defun abort-thread (&key allow-exit)
  "Unwind from and terminate the current thread abnormally, causing
JOIN-THREAD on current thread to signal an error unless a
default-value is provided.

If current thread is the main thread of the process (see
MAIN-THREAD-P), signals an error unless ALLOW-EXIT is true, as
terminating the main thread would terminate the entire process. If
ALLOW-EXIT is true, aborting the main thread is equivalent to calling
SB-EXT:EXIT code 1 and :ABORT NIL.

Invoking the initial ABORT restart established by MAKE-THREAD is
equivalent to calling ABORT-THREAD in other than main threads.
However, whereas ABORT restart may be rebound, ABORT-THREAD always
unwinds the entire thread. (Behaviour of the initial ABORT restart for
main thread depends on the :TOPLEVEL argument to
SB-EXT:SAVE-LISP-AND-DIE.)"
  (let ((self *current-thread*))
    (cond ((main-thread-p self)
           (unless allow-exit
             (error 'simple-thread-error
                    :format-control "~@<Tried to abort initial thread, but ~
                                     exit was not allowed.~:@>"))
           (sb-ext:exit :code 1))
          (t
           ;; We /could/ use TOPLEVEL-CATCHER or %END-OF-THE-WORLD as well, but
           ;; this seems tidier. Those to are a bit too overloaded already.
           (throw '%abort-thread t)))))


;;;; Aliens, low level stuff

;;; *STARTING-THREADS* receives special treatment by the garbage collector.
;;; The contents of it are pinned (in that respect it is like *PINNED-OBJECTS*)
;;; but also the STARTUP-INFO of each thread is pinned.
(sb-ext:define-load-time-global *starting-threads* nil)
(declaim (list *starting-threads*)) ; list of threads

#+sb-thread
(progn
  #+sb-futex
  (progn
    (locally (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
      (define-structure-slot-addressor mutex-state-address
        ;; """ (Futexes are 32 bits in size on all platforms, including 64-bit systems.) """
        ;; which means 64-bit big-endian needs to add 4 bytes to get to the low half
        ;; of the slot, since we lack 32-bit raw slots.
        :structure mutex
        :slot %state
        :byte-offset (+ #+(and 64-bit big-endian) 4))
      (define-structure-slot-addressor waitqueue-token-address
        :structure waitqueue
        :slot token
        :byte-offset (+ #+(and 64-bit big-endian) 4)))

    (declaim (inline futex-wait futex-wake))

    (define-alien-routine "futex_wake" int (word-addr unsigned) (n unsigned-long))

    (defun futex-wait (word-addr oldval to-sec to-usec)
      (with-alien ((%wait (function int unsigned
                                    (unsigned 32)
                                    long unsigned-long)
                          :extern "futex_wait"))
        (with-interrupts
          (alien-funcall %wait word-addr oldval to-sec to-usec))))))

(defmacro with-deadlocks ((thread lock &optional (timeout nil timeoutp)) &body forms)
  (with-unique-names (n-thread n-lock new n-timeout)
    `(let* ((,n-thread ,thread)
            (,n-lock ,lock)
            (,n-timeout ,(when timeoutp
                           `(or ,timeout sb-impl::*deadline*)))
            (,new (if ,n-timeout
                      ;; Using CONS tells the rest of the system there's a
                      ;; timeout in place, so it isn't considered a deadlock.
                      (cons ,n-timeout ,n-lock)
                      ,n-lock)))
       (declare (dynamic-extent ,new))
       ;; No WITHOUT-INTERRUPTS, since WITH-DEADLOCKS is used
       ;; in places where interrupts should already be disabled.
       (unwind-protect
            (progn
              (setf (thread-waiting-for ,n-thread) ,new)
              (barrier (:memory))
              ,@forms)
         ;; Interrupt handlers and GC save and restore any
         ;; previous wait marks using WITHOUT-THREAD-WAITING-FOR
         (setf (thread-waiting-for ,n-thread) nil)
         (barrier (:memory))))))

;;;; Mutexes

(setf (documentation 'make-mutex 'function) "Create a MUTEX.")
(setf (documentation 'mutex-name 'function)
      "The name of the MUTEX. SETFable.")

(sb-ext:define-load-time-global **deadlock-lock** nil)

;;; Signals an error if owner of LOCK is waiting on a lock whose release
;;; depends on the current thread. Does not detect deadlocks from sempahores.
;;; Limited to 10 threads because it may not terminate if the threads
;;; keep locking different locks in the meantime.
#+sb-thread
(defun check-deadlock ()
  (let* ((self *current-thread*)
         (origin (thread-waiting-for self))
         unlock-deadlock-lock)
    (labels ((detect-deadlock (lock limit)
               (declare (fixnum limit))
               (barrier (:read))
               (let ((this-thread #+bitpacked-mutex (thread-os-tid *current-thread*)
                                  #-bitpacked-mutex (current-vmthread-id))
                     (other-vmthread-id (mutex-%owner lock)))
                 (cond ((= limit 0) nil)
                       ((= other-vmthread-id 0) nil)
                       ((= this-thread other-vmthread-id)
                        ;; We're now committed to signaling the
                        ;; error and breaking the deadlock, so
                        ;; mark us as no longer waiting on the
                        ;; lock. This ensures that a single
                        ;; deadlock is reported in only one
                        ;; thread, and that we don't look like
                        ;; we're waiting on the lock when print
                        ;; stuff -- because that may lead to
                        ;; further deadlock checking, in turn
                        ;; possibly leading to a bogus vicious
                        ;; metacycle on PRINT-OBJECT.
                        (grab-cas-lock **deadlock-lock**)
                        (setf unlock-deadlock-lock t)
                        (list (cons self origin)))
                       (t
                        (let* ((other-thread (mutex-owner-lookup other-vmthread-id))
                               (other-lock (when (thread-p other-thread)
                                             (barrier (:read))
                                             (thread-waiting-for other-thread))))
                          ;; If the thread is waiting with a timeout OTHER-LOCK
                          ;; is a cons, and we don't consider it a deadlock -- since
                          ;; it will time out on its own sooner or later.
                          (when (mutex-p other-lock)
                            (let ((chain (detect-deadlock other-lock (1- limit))))
                              (when (and (consp chain)
                                         ;; Recheck that the mutex is still owned by the same thread.
                                         (progn (barrier (:read))
                                                (let ((owner (mutex-%owner lock)))
                                                  (= owner other-vmthread-id)))
                                         ;; See if it hasn't been set to NIL above by another thread.
                                         (eq (progn (barrier (:read))
                                                    (thread-waiting-for other-thread))
                                             other-lock))
                                (cons (cons other-thread other-lock)
                                      chain))))))))))
      ;; Timeout means there is no deadlock
      (when (mutex-p origin)
        (let ((chain (detect-deadlock origin 10)))
          (when (consp chain)
            (setf (thread-waiting-for self) nil)
            (sb-thread:barrier (:memory))
            (release-cas-lock **deadlock-lock**)
            (with-interrupts
              (error 'thread-deadlock
                     :thread *current-thread*
                     :cycle (let ((last (last chain)))
                              (append last (butlast chain))))))
          (when unlock-deadlock-lock
            (release-cas-lock **deadlock-lock**)))
        t))))

;;;; WAIT-FOR -- waiting on arbitrary conditions

(defun %%wait-for (test stop-sec stop-usec)
  (declare (function test))
  (declare (dynamic-extent test))
  (labels ((try ()
             (declare (optimize (safety 0)))
             (awhen (funcall test)
               (return-from %%wait-for it)))
           (tick (sec usec)
             (declare (type fixnum sec usec))
             ;; TICK is microseconds
             (+ usec (* 1000000 sec)))
           (get-tick ()
             (multiple-value-call #'tick
               (decode-internal-time (get-internal-real-time)))))
    (let* ((timeout-tick (when stop-sec (tick stop-sec stop-usec)))
           (start (get-tick))
           ;; Rough estimate of how long a single attempt takes.
           (try-ticks (progn
                        (try) (try) (try)
                        (max 1 (truncate (- (get-tick) start) 3)))))
      ;; Scale sleeping between attempts:
      ;;
      ;; Start by sleeping for as many ticks as an average attempt
      ;; takes, then doubling for each attempt.
      ;;
      ;; Max out at 0.1 seconds, or the 2 x time of a single try,
      ;; whichever is longer -- with a hard cap of 10 seconds.
      ;;
      ;; FIXME: Maybe the API should have a :MAX-SLEEP argument?
      (loop with max-ticks = (max 100000 (min (* 2 try-ticks)
                                              (expt 10 7)))
            for scale of-type fixnum = 1
            then (let ((x (logand most-positive-fixnum (* 2 scale))))
                   (if (> scale x)
                       most-positive-fixnum
                       x))
            do (try)
               (let* ((now (get-tick))
                      (sleep-ticks (min (* try-ticks scale) max-ticks))
                      (sleep
                        (if timeout-tick
                            ;; If sleep would take us past the
                            ;; timeout, shorten it so it's just
                            ;; right.
                            (if (>= (+ now sleep-ticks) timeout-tick)
                                (- timeout-tick now)
                                sleep-ticks)
                            sleep-ticks)))
                 (declare (type fixnum sleep))
                 (cond ((plusp sleep)
                        ;; microseconds to seconds and nanoseconds
                        (multiple-value-bind (sec nsec)
                            (truncate (* 1000 sleep) (expt 10 9))
                          (with-interrupts
                            (sb-unix:nanosleep sec nsec))))
                       (t
                        (return-from %%wait-for nil))))))))

(defun %wait-for (test timeout)
  (declare (function test))
  (declare (dynamic-extent test))
  (tagbody
   :restart
     (multiple-value-bind (to-sec to-usec stop-sec stop-usec deadlinep)
         (decode-timeout timeout)
       (declare (ignore to-sec to-usec))
       (return-from %wait-for
         (or (%%wait-for test stop-sec stop-usec)
             (when deadlinep
               (signal-deadline)
               (go :restart)))))))

(defmacro sb-ext:wait-for (test-form &key timeout)
  "Wait until TEST-FORM evaluates to true, then return its primary value.
If TIMEOUT is provided, waits at most approximately TIMEOUT seconds before
returning NIL.

If WITH-DEADLINE has been used to provide a global deadline, signals a
DEADLINE-TIMEOUT if TEST-FORM doesn't evaluate to true before the
deadline.

Experimental: subject to change without prior notice."
  `(dx-flet ((wait-for-test () (progn ,test-form)))
     (%wait-for #'wait-for-test ,timeout)))

(defmacro with-progressive-timeout ((name &key seconds)
                                    &body body)
  "Bind NAME as a local function for BODY. Each time #'NAME is called, it
returns SECONDS minus the time that has elapsed since BODY was entered, or
zero if more time than SECONDS has elapsed. If SECONDS is NIL, #'NAME
returns NIL each time."
  (with-unique-names (deadline time-left sec)
    `(let* ((,sec ,seconds)
            (,deadline
              (when ,sec
                (+ (get-internal-real-time)
                   (round (* ,seconds internal-time-units-per-second))))))
       (flet ((,name ()
                (when ,deadline
                  (let ((,time-left (- ,deadline (get-internal-real-time))))
                    (if (plusp ,time-left)
                        (* (coerce ,time-left 'single-float)
                           (sb-xc:/ 1.0f0 internal-time-units-per-second))
                        0)))))
         ,@body))))

(declaim (inline %try-mutex))
(defun %try-mutex (mutex)
  (declare (type mutex mutex) (optimize (speed 3)))
  #+bitpacked-mutex
  (let* ((new (pack-mutex-state 1 (thread-os-tid *current-thread*)))
         (old (sb-ext:cas (mutex-%state mutex) 0 new)))
    (cond ((= old 0) t)
          ((= (owner-tid-from-word old) (owner-tid-from-word new))
           (error "Recursive lock attempt ~S." mutex))))

  #+(and sb-futex (not bitpacked-mutex))
  ;; From the Mutex 2 algorithm from "Futexes are Tricky" by Ulrich Drepper.
  (let ((id (current-vmthread-id)))
    (cond ((= (sb-ext:cas (mutex-state mutex) 0 1) 0)
           (setf (mutex-%owner mutex) id)
           t) ; GRAB-MUTEX wants %TRY-MUTEX to return boolean, not generalized boolean
          ((= (mutex-%owner mutex) id)
           (error "Recursive lock attempt ~S." mutex))))

  #-sb-futex
  (progn (barrier (:read))
         (let ((old (mutex-%owner mutex)))
           (when (= (current-vmthread-id) old)
             (error "Recursive lock attempt ~S." mutex))
           #-sb-thread
           (when (/= old 0)
             (error "Strange deadlock on ~S in an unithreaded build?" mutex))
           (and (zerop old)
                ;; Don't even bother to try to CAS if it looks bad.
                (zerop (sb-ext:compare-and-swap (mutex-%owner mutex) 0
                                                (current-vmthread-id)))))))

;;; memory aid: this is "pthread_mutex_timedlock" without the pthread
;;; and no messing about with *DEADLINE* or deadlocks. It's just locking.
#+sb-thread
(defun %mutex-timedlock (mutex to-sec to-usec stop-sec stop-usec
                               &aux (os-tid (thread-os-tid *current-thread*)))
  (declare (type mutex mutex) (optimize (speed 3)))
  (declare (sb-ext:muffle-conditions sb-ext:compiler-note))
  (declare (ignorable to-sec to-usec os-tid))
    ;; This is a fairly direct translation of the Mutex 2 algorithm from
    ;; "Futexes are Tricky" by Ulrich Drepper.
    ;;
    ;; void lock () {
    ;;   int c;
    ;;   if ((c = cmpxchg(val, 0, 1)) != 0)
    ;;     do {
    ;;       if (c == 2 || cmpxchg(val, 1, 2) != 0)
    ;;         futex_wait(&val, 2);
    ;;    } while ((c = cmpxchg(val, 0, 2)) != 0);
    ;; }
    ;;
  #+sb-futex
  (symbol-macrolet
      ((val (mutex-%state mutex))
       . #+bitpacked-mutex
         ((cas-1->2 (sb-ext:cas (sap-ref-32 (int-sap (mutex-state-address mutex)) 0) 1 2))
          (owned (pack-mutex-state 1 os-tid))
          (contended (pack-mutex-state 2 os-tid))
          (contended-p (eql (logand c 3) 2)))
         #-bitpacked-mutex
         ((cas-1->2 (sb-ext:cas (mutex-%state mutex) 1 2))
          (owned 1) (contended 2) (contended-p (eql c 2))))
    (let ((c (sb-ext:cas val 0 owned))) ; available -> taken
      (unless (= c 0) ; Got it right off the bat?
        (with-pinned-objects (mutex)
          (nlx-protect
           (if (not stop-sec)
               (loop                    ; untimed
                     ;; Mark it as contended, and sleep, unless it is now in state 0.
                     (when (or contended-p (/= 0 cas-1->2))
                       (futex-wait (mutex-state-address mutex) 2 -1 0))
                     ;; Try to get it, still marking it as contended.
                     (when (= 0 (setq c (sb-ext:cas val 0 contended))) (return))) ; win
               (loop             ; same as above but check for timeout
                     (when (or contended-p (/= 0 cas-1->2))
                       (if (eql 1 (futex-wait (mutex-state-address mutex) 2 to-sec to-usec))
                           ;; -1 = EWOULDBLOCK, possibly spurious wakeup
                           ;;  0 = normal wakeup
                           ;;  1 = ETIMEDOUT ***DONE***
                           ;;  2 = EINTR, a spurious wakeup
                           (return-from %mutex-timedlock nil)))
                     (when (= 0 (setq c (sb-ext:cas val 0 contended))) (return)) ; win
                     ;; Update timeout
                     (setf (values to-sec to-usec)
                           (sb-impl::relative-decoded-times stop-sec stop-usec))))
           ;; Unwinding because futex-wait allows interrupts, wake up another futex
           (futex-wake (mutex-state-address mutex) 1)))))
    #-bitpacked-mutex (setf (mutex-%owner mutex) (current-vmthread-id))
    t)

  #-sb-futex
  (flet ((cas ()
           (loop repeat 100
                 when (and (progn (barrier (:read))
                                  (zerop (mutex-%owner mutex)))
                           (zerop (sb-ext:compare-and-swap (mutex-%owner mutex) 0
                                                           (current-vmthread-id))))
                 do (return-from cas t)
                 else
                 do
                    (sb-ext:spin-loop-hint))
           ;; Check for pending interrupts.
           (with-interrupts nil)))
      (declare (dynamic-extent #'cas))
      (%%wait-for #'cas stop-sec stop-usec)))

#+ultrafutex
(progn
(declaim (inline fast-futex-wait))
(defun fast-futex-wait (word-addr oldval to-sec to-usec)
  (with-alien ((%wait (function int unsigned
                                #+freebsd unsigned #-freebsd (unsigned 32)
                                long unsigned-long)
                      :extern "futex_wait"))
    (alien-funcall %wait word-addr oldval to-sec to-usec)))
(declaim (sb-ext:maybe-inline %wait-for-mutex-algorithm-3))
(defun %wait-for-mutex-algorithm-3 (mutex)
  #+nil ; in case I want to count calls to this function
  (let ((sap (int-sap (thread-primitive-thread *current-thread*)))
        (disp (ash sb-vm::thread-slow-path-allocs-slot sb-vm:word-shift)))
    (incf (sap-ref-word sap disp)))
  ;; #+ultrafutex does not support deadlines for now. It might eventually,
  ;; but would have to fall back to the older code if there is a deadline.
  (aver (null sb-impl::*deadline*))
  (symbol-macrolet ((val (mutex-state mutex)))
    (let* ((mutex (sb-ext:truly-the mutex mutex))
           (c (sb-ext:cas val 0 1))) ; available -> taken
      (unless (= c 0) ; Got it right off the bat?
        (unless (= c 2)
          (setq c (%raw-instance-xchg/word mutex (get-dsd-index mutex state) 2)))
        (loop while (/= c 0)
              do (with-pinned-objects (mutex)
                   (fast-futex-wait (mutex-state-address mutex) 2 -1 0))
                 (setq c (%raw-instance-xchg/word mutex (get-dsd-index mutex state) 2))))))))

#+mutex-benchmarks
(symbol-macrolet ((val (mutex-state mutex)))
  (export '(wait-for-mutex-algorithm-2
            wait-for-mutex-algorithm-3
            wait-for-mutex-2-partial-inline
            wait-for-mutex-3-partial-inline))
  (declaim (sb-ext:maybe-inline %wait-for-mutex-algorithm-2
                                %wait-for-mutex-algorithm-3))
  (sb-ext:define-load-time-global *grab-mutex-calls-performed* 0)

  (defun %wait-for-mutex-algorithm-2 (mutex)
    (incf *grab-mutex-calls-performed*)
    (let* ((mutex (sb-ext:truly-the mutex mutex))
           (c (sb-ext:cas val 0 1))) ; available -> taken
      (unless (= c 0) ; Got it right off the bat?
        (loop
          ;; Mark it as contended, and sleep, unless it is now in state 0.
          (when (or (eql c 2) (/= 0 (sb-ext:cas val 1 2)))
            (with-pinned-objects (mutex)
              (fast-futex-wait (mutex-state-address mutex) 2 -1 0)))
          ;; Try to get it, still marking it as contended.
          (when (= 0 (setq c (sb-ext:cas val 0 2))) (return)))))) ; win

  (defun wait-for-mutex-algorithm-2 (mutex)
    (declare (inline %wait-for-mutex-algorithm-2))
    (let ((mutex (sb-ext:truly-the mutex mutex)))
      (%wait-for-mutex-algorithm-2 mutex)
      (setf (mutex-%owner mutex) (current-vmthread-id))))
  ;; The improvement with algorithm 3 is fairly negligible.
  ;; Code size is a little less. More improvement comes from doing the
  ;; partial-inline algorithms which perform one CAS without a function call.
  (defun wait-for-mutex-algorithm-3 (mutex)
    (declare (inline %wait-for-mutex-algorithm-3))
    (let ((mutex (sb-ext:truly-the mutex mutex)))
      (%wait-for-mutex-algorithm-3 mutex)
      (setf (mutex-%owner mutex) (current-vmthread-id))))
  (defmacro wait-for-mutex-2-partial-inline (mutex)
    `(let ((m ,mutex))
       (or (= (sb-ext:cas (mutex-state m) 0 1) 0) (%wait-for-mutex-algorithm-2 m))
       (setf (mutex-%owner m) (current-vmthread-id))))
  (defmacro wait-for-mutex-3-partial-inline (mutex)
    `(let ((m ,mutex))
       (or (= (sb-ext:cas (mutex-state m) 0 1) 0) (%wait-for-mutex-algorithm-3 m))
       (setf (mutex-%owner m) (current-vmthread-id))))
  ;; This is like RELEASE-MUTEX but without keyword arg parsing
  ;; and all the different error modes.
  (export 'fast-release-mutex)
  (defun fast-release-mutex (mutex)
    (let ((mutex (sb-ext:truly-the mutex mutex)))
      (setf (mutex-%owner mutex) 0)
      (unless (eql (sb-ext:atomic-decf (mutex-state mutex) 1) 1)
        (setf (mutex-state mutex) 0)
        (with-pinned-objects (mutex)
          (futex-wake (mutex-state-address mutex) 1))))))

#+sb-thread
(macrolet ((guts ()
   `(tagbody
     :again
       (return-from %wait-for-mutex
         (or (%mutex-timedlock mutex to-sec to-usec stop-sec stop-usec)
             (when deadlinep
               (signal-deadline)
               ;; FIXME: substract elapsed time from timeout...
               (setf (values to-sec to-usec stop-sec stop-usec deadlinep)
                     (decode-timeout timeout))
               (go :again)))))))
  (defun deadlock-aware-mutex-wait
      (mutex timeout to-sec to-usec stop-sec stop-usec deadlinep &aux (self *current-thread*))
    (block %wait-for-mutex
      (with-deadlocks (self mutex timeout)
        (with-interrupts (check-deadlock))
        (guts))))
  (defun mutex-wait (mutex timeout to-sec to-usec stop-sec stop-usec deadlinep)
    (block %wait-for-mutex (guts))))

(define-deprecated-function :early "1.0.37.33" get-mutex (grab-mutex)
    (mutex &optional new-owner (waitp t) (timeout nil))
  (declare (ignorable waitp timeout))
  (when (and new-owner (neq new-owner *current-thread*))
    (error "GET-MUTEX won't get a mutex on behalf of a different thread"))
  (or (%try-mutex mutex)
      #+sb-thread
      (when waitp
        (multiple-value-call #'deadlock-aware-mutex-wait mutex timeout (decode-timeout timeout)))))

(declaim (ftype (sfunction (mutex &key (:waitp t) (:timeout (or null (real 0)))) boolean) grab-mutex))
(defun grab-mutex (mutex &key (waitp t) (timeout nil))
  "Acquire MUTEX for the current thread. If WAITP is true (the default) and
the mutex is not immediately available, sleep until it is available.

If TIMEOUT is given, it specifies a relative timeout, in seconds, on how long
GRAB-MUTEX should try to acquire the lock in the contended case.

If GRAB-MUTEX returns T, the lock acquisition was successful. In case of WAITP
being NIL, or an expired TIMEOUT, GRAB-MUTEX may also return NIL which denotes
that GRAB-MUTEX did -not- acquire the lock.

Notes:

  - GRAB-MUTEX is not interrupt safe. The correct way to call it is:

          (without-interrupts
            ...
            (allow-with-interrupts (grab-mutex ...))
            ...)

    WITHOUT-INTERRUPTS is necessary to avoid an interrupt unwinding the call
    while the mutex is in an inconsistent state while ALLOW-WITH-INTERRUPTS
    allows the call to be interrupted from sleep.

  - `(GRAB-MUTEX <MUTEX> :TIMEOUT 0.0)` differs from
    `(GRAB-MUTEX <MUTEX> :WAITP NIL)` in that the former may signal a
    DEADLINE-TIMEOUT if the global deadline was due already on
    entering GRAB-MUTEX.

    The exact interplay of GRAB-MUTEX and deadlines are reserved to change in
    future versions.

  - It is recommended that you use WITH-MUTEX instead of calling GRAB-MUTEX
    directly."
  (declare (ignorable waitp timeout))
  (or (%try-mutex mutex)
      #+sb-thread
      (when waitp
        (multiple-value-call #'deadlock-aware-mutex-wait mutex timeout (decode-timeout timeout)))))

(declaim (ftype (sfunction (mutex) boolean) grab-mutex-no-check-deadlock))
#+sb-thread ; WITH-MUTEX will never expand to call this if #-sb-thread
(defun grab-mutex-no-check-deadlock (mutex)
  ;; Always wait with infinite timeout, never examine the waiting-for graph.
  ;; This _does_ support *DEADLINE* hence the DECODE-TIMEOUT call.
  (or (%try-mutex mutex)
      (multiple-value-call #'mutex-wait mutex nil (decode-timeout nil))))

(declaim (ftype (sfunction (mutex &key (:if-not-owner (member :punt :warn :error :force))) null)
                release-mutex))
(defun release-mutex (mutex &key (if-not-owner :punt)) ; TERRIBLE DEFAULT!!!
  "Release MUTEX and wake up any other thread waiting for it.

RELEASE-MUTEX is not interrupt safe: interrupts should be disabled
around calls to it.

The IF-NOT-OWNER keyword dictates behavior when the current thread does not own the
mutex. Do nothing and silently return if :PUNT, signal a WARNING or ERROR if :WARN
or :ERROR respectively, or release the mutex anyway if :FORCE."
  (declare (type mutex mutex))
  #+bitpacked-mutex
  (with-pinned-objects (mutex)
    ;; A read barrier is strictly needed only in an erroneous call to RELEASE. In the non-
    ;; bitpacked logic, CAS of "self" to 0 avoids the problem of thinking that this thread
    ;; is the owner when it isn't. Without the CAS, supposing I thought I was the owning
    ;; thread due to failing to observe a different thread's store- that would be horrible.
    (let ((owner (owner-tid-from-word (progn (barrier (:read)) (mutex-%state mutex)))))
      (when (= owner (thread-os-tid *current-thread*))
        (let* ((old (pack-mutex-state 1 owner))
               (actual (sb-ext:atomic-decf (mutex-%state mutex) old)))
          (unless (eql actual old)
            (setf (mutex-%state mutex) 0)
            ;; The compiler is not going to reorder the above store after the syscall,
            ;; so this barrier is just technical pedantry / documentation.
            (sb-thread:barrier (:write))
            (futex-wake (mutex-state-address mutex) 1)))
        (return-from release-mutex nil))
      ;; srsly? why would you not even want to know that your code is bad???
      (when (eq if-not-owner :punt) (return-from release-mutex nil))
      (ecase if-not-owner
        (:force)
        ((:warn :error)
         (funcall (if (eq if-not-owner :warn) 'warn 'error)
                  "Releasing ~S, owned by another thread: ~S" mutex (vmthread-name owner))))
      ;; Clear the whole control word and do a futex_wake. Don't bother trying to optimize
      ;; the uncontended case because your code is already wrong if you get here.
      (setf (mutex-%state mutex) 0) ; no guarantees about anything working now!!!
      (sb-thread:barrier (:write))
      (futex-wake (mutex-state-address mutex) 1)))

  #-bitpacked-mutex
  ;; Order matters: set owner to NIL before releasing state.
  (let* ((self (current-vmthread-id))
         (old-owner (sb-ext:compare-and-swap (mutex-%owner mutex) self 0)))
    (unless (= self old-owner)
      (ecase if-not-owner
        ((:punt) (return-from release-mutex nil))
        ((:warn)
         (warn "Releasing ~S, owned by another thread: ~S" mutex (vmthread-name old-owner)))
        ((:error)
         (error "Releasing ~S, owned by another thread: ~S" mutex (vmthread-name old-owner)))
        ((:force)))
      (setf (mutex-%owner mutex) 0)
      ;; FIXME: Is a :memory barrier too strong here?  Can we use a :write
      ;; barrier instead?
      (barrier (:memory)))
    #+sb-futex
    (when (/= old-owner 0)
      (unless (eql (sb-ext:atomic-decf (mutex-state mutex) 1) 1)
        (setf (mutex-state mutex) 0)
        (sb-thread:barrier (:write)) ; paranoid ?
        (with-pinned-objects (mutex)
          (futex-wake (mutex-state-address mutex) 1)))))

  nil)


;;;; Waitqueues/condition variables

#+(and sb-thread (not sb-futex))
(progn
  (defun %waitqueue-enqueue (thread queue)
    (setf (thread-waiting-for thread) queue)
    (let ((head (waitqueue-%head queue))
          (tail (waitqueue-%tail queue))
          (new (list thread)))
      (unless head
        (setf (waitqueue-%head queue) new))
      (when tail
        (setf (cdr tail) new))
      (setf (waitqueue-%tail queue) new)
      nil))
  (defun %waitqueue-drop (thread queue)
    (setf (thread-waiting-for thread) nil)
    (let ((head (waitqueue-%head queue)))
      (do ((list head (cdr list))
           (prev nil list))
          ((or (null list)
               (eq (car list) thread))
           (when list
             (let ((rest (cdr list)))
               (cond (prev
                      (setf (cdr prev) rest))
                     (t
                      (setf (waitqueue-%head queue) rest
                            prev rest)))
               (unless rest
                 (setf (waitqueue-%tail queue) prev)))))))
    nil)
  (defun %waitqueue-wakeup (queue n)
    (declare (fixnum n))
    (loop with next = nil
          while (plusp n)
          do (setq next (let ((head (waitqueue-%head queue))
                              (tail (waitqueue-%tail queue)))
                          (when head
                            (if (eq head tail)
                                (setf (waitqueue-%head queue) nil
                                      (waitqueue-%tail queue) nil)
                                (setf (waitqueue-%head queue) (cdr head)))
                            (car head))))
          while next
          do (when (eq queue (sb-ext:compare-and-swap
                              (thread-waiting-for next) queue nil))
               (decf n)))
    nil))

(defmethod print-object ((waitqueue waitqueue) stream)
  (print-unreadable-object (waitqueue stream :type t :identity t)
    (format stream "~:[-~;~:*~S~]" (waitqueue-name waitqueue))))

(setf (documentation 'waitqueue-name 'function) "The name of the waitqueue. SETFable."
      (documentation 'make-waitqueue 'function) "Create a WAITQUEUE.")

(defmacro nlx-protect-futex (protected &body cleanup)
  (declare (ignorable cleanup))
  #+sb-futex
  `(nlx-protect ,protected
                ,@cleanup)
  #-sb-futex
  protected)

(defun %condition-wait (queue mutex
                        check-deadlock
                        timeout to-sec to-usec stop-sec stop-usec deadlinep)
  #-sb-thread
  (declare (ignore queue mutex check-deadlock to-sec to-usec stop-sec stop-usec deadlinep))
  #-sb-thread
  (sb-ext:wait-for nil :timeout timeout) ; Yeah...
  #+sb-thread
  (let ((me *current-thread*))
    (declare (ignorable me)) ; not used if #+sb-futex
    (barrier (:read))
    (unless (holding-mutex-p mutex)
      (error "The current thread is not holding ~s." mutex))
    (let ((status :interrupted))
      ;; Need to disable interrupts so that we don't miss grabbing
      ;; the mutex on our way out.
      (without-interrupts
        (nlx-protect-futex
         (unwind-protect
                #+sb-futex
                (with-pinned-objects (queue)
                   (setf (waitqueue-token queue) (my-kernel-thread-id))
                   (release-mutex mutex)
                   ;; Now we go to sleep using futex-wait. If anyone else
                   ;; manages to grab MUTEX and call CONDITION-NOTIFY during
                   ;; this comment, it will change the token, and so futex-wait
                   ;; returns immediately instead of sleeping. Ergo, no lost
                   ;; wakeup. We may get spurious wakeups, but that's ok.
                   (setf status
                         (case (allow-with-interrupts
                                 (futex-wait (waitqueue-token-address queue)
                                             (my-kernel-thread-id)
                                             ;; our way of saying "no
                                             ;; timeout":
                                             (or to-sec -1)
                                             (or to-usec 0)))
                           ((1)
                            ;;  1 = ETIMEDOUT
                            :timeout)
                           (t
                            ;; -1 = EWOULDBLOCK, possibly spurious wakeup
                            ;;  0 = normal wakeup
                            ;;  2 = EINTR, a spurious wakeup
                            :ok))))
                #-sb-futex
                (progn
                 (%with-cas-lock ((waitqueue-%owner queue))
                   (%waitqueue-enqueue me queue))
                 (release-mutex mutex)
                 (setf status
                       (or (flet ((wakeup ()
                                    (barrier (:read))
                                    (unless (eq queue (thread-waiting-for me))
                                      :ok)))
                             (declare (dynamic-extent #'wakeup))
                             (allow-with-interrupts
                               (%%wait-for #'wakeup stop-sec stop-usec)))
                           :timeout)))
           #-sb-futex
           (%with-cas-lock ((waitqueue-%owner queue))
             (if (eq queue (thread-waiting-for me))
                 (%waitqueue-drop me queue)
                 (unless (eq :ok status)
                   ;; CONDITION-NOTIFY thinks we've been woken up, but really
                   ;; we're unwinding. Wake someone else up.
                   (%waitqueue-wakeup queue 1))))
           ;; Update timeout for mutex re-aquisition unless we are
           ;; already past the requested timeout.
           (when (and (eq :ok status) to-sec)
             (setf (values to-sec to-usec)
                   (sb-impl::relative-decoded-times stop-sec stop-usec))
             (when (and (zerop to-sec) (not (plusp to-usec)))
               (setf status :timeout)))
           ;; If we ran into deadline, try to get the mutex before
           ;; signaling. If we don't unwind it will look like a normal
           ;; return from user perspective.
           (when (and (eq :timeout status) deadlinep)
             (let ((got-it (%try-mutex mutex)))
               (allow-with-interrupts
                 (signal-deadline)
                 (cond (got-it
                        (return-from %condition-wait t))
                       (t
                        ;; The deadline may have changed.
                        (setf (values to-sec to-usec stop-sec stop-usec deadlinep)
                              (decode-timeout timeout))
                        (setf status :ok))))))
           ;; Re-acquire the mutex for normal return.
           (when (eq :ok status)
             (unless (or (%try-mutex mutex)
                         (allow-with-interrupts
                           (funcall (if check-deadlock #'deadlock-aware-mutex-wait #'mutex-wait)
                                            mutex timeout to-sec to-usec
                                            stop-sec stop-usec deadlinep)))
               (setf status :timeout))))
          ;; Unwinding because futex-wait and %wait-for-mutex above
          ;; allow interrupts, wake up another futex
          (with-pinned-objects (queue)
            (futex-wake (waitqueue-token-address queue) 1))))
      ;; Determine actual return value. :ok means (potentially
      ;; spurious) wakeup => T. :timeout => NIL.
      (case status
        (:ok
         (if timeout
             (multiple-value-bind (sec usec)
                 (sb-impl::relative-decoded-times stop-sec stop-usec)
               (values t sec usec))
             t))
        (:timeout
         nil)
        (t
         ;; The only case we return normally without re-acquiring
         ;; the mutex is when there is a :TIMEOUT that runs out.
         (bug "%CONDITION-WAIT: invalid status on normal return: ~S" status))))))

(sb-c::define-source-transform condition-wait (queue mutex &key timeout &environment env)
  ;; As with mutexes, a timeout may make deadlock detection irrelevant
  (if (or timeout (deadlock-detection-policy-p env))
      `(values (deadlock-aware-condvar-wait ,queue ,mutex ,timeout))
      `(values (condvar-wait ,queue ,mutex))))
(declaim (inline deadlock-aware-condvar-wait))
(defun deadlock-aware-condvar-wait (queue mutex timeout)
  (multiple-value-call #'%condition-wait queue mutex t timeout (decode-timeout timeout)))
(defun condvar-wait (queue mutex)
  (multiple-value-call #'%condition-wait queue mutex nil nil (decode-timeout nil)))

(declaim (ftype (sfunction (waitqueue mutex &key (:timeout (or null (real 0)))) boolean) condition-wait))
(defun condition-wait (queue mutex &key timeout)
  "Atomically release MUTEX and start waiting on QUEUE until another thread
wakes us up using either CONDITION-NOTIFY or CONDITION-BROADCAST on
QUEUE, at which point we re-acquire MUTEX and return T.

Spurious wakeups are possible.

If TIMEOUT is given, it is the maximum number of seconds to wait,
including both waiting for the wakeup and the time to re-acquire
MUTEX. When neither a wakeup nor a re-acquisition occurs within the
given time, returns NIL without re-acquiring MUTEX.

If CONDITION-WAIT unwinds, it may do so with or without MUTEX being
held.

Important: Since CONDITION-WAIT may return without CONDITION-NOTIFY or
CONDITION-BROADCAST having occurred, the correct way to write code
that uses CONDITION-WAIT is to loop around the call, checking the
associated data:

    (defvar *data* nil)
    (defvar *queue* (make-waitqueue))
    (defvar *lock* (make-mutex))

    ;; Consumer
    (defun pop-data (&optional timeout)
      (with-mutex (*lock*)
        (loop until *data*
              do (or (condition-wait *queue* *lock* :timeout timeout)
                     ;; Lock not held, must unwind without touching *data*.
                     (return-from pop-data nil)))
        (pop *data*)))

    ;; Producer
    (defun push-data (data)
      (with-mutex (*lock*)
        (push data *data*)
        (condition-notify *queue*)))"
  (declare (explicit-check timeout))
  ;; %CONDITION-WAIT can return 3 values. In most situations the values are never used,
  ;; but the semaphore implementation uses them.
  (values (deadlock-aware-condvar-wait queue mutex timeout)))

(declaim (ftype (sfunction (waitqueue &optional (and fixnum (integer 1))) null)
                condition-notify))
(defun condition-notify (queue &optional (n 1))
  "Notify N threads waiting on QUEUE.

IMPORTANT: The same mutex that is used in the corresponding CONDITION-WAIT
must be held by this thread during this call."
  (declare (ignorable queue n))
  #-sb-thread (error "Not supported in unithread builds.")
  #+sb-futex
  (progn
      ;; No problem if >1 thread notifies during the comment in condition-wait:
      ;; as long as the value in queue-data isn't the waiting thread's id, it
      ;; matters not what it is. We rely on kernel thread ID being nonzero.
      ;;
      ;; XXX we should do something to ensure that the result of this setf
      ;; is visible to all CPUs.
      ;;
      ;; ^-- surely futex_wake() involves a memory barrier?
      (setf (waitqueue-token queue) 0)
      (with-pinned-objects (queue)
        (futex-wake (waitqueue-token-address queue) n))
      nil)
  #+(and sb-thread (not sb-futex))
  (with-cas-lock ((waitqueue-%owner queue)) (%waitqueue-wakeup queue n)))

(declaim (ftype (sfunction (waitqueue) null) condition-broadcast))
(defun condition-broadcast (queue)
  "Notify all threads waiting on QUEUE.

IMPORTANT: The same mutex that is used in the corresponding CONDITION-WAIT
must be held by this thread during this call."
  (condition-notify queue
                    ;; On a 64-bit platform truncating M-P-F to an int
                    ;; results in -1, which wakes up only one thread.
                    (ldb (byte 29 0)
                         most-positive-fixnum)))


;;;; Semaphores

(defmethod print-object ((sem semaphore) stream)
  (print-unreadable-object (sem stream :type t :identity t)
    (format stream "~@[~S ~]Ct=~D"
            (waitqueue-name (semaphore-queue sem))
            (semaphore-%count sem))))

(defun make-semaphore (&key name (count 0))
  "Create a semaphore with the supplied COUNT and NAME."
  (declare (inline make-mutex make-waitqueue))
  (%make-semaphore count
                   (make-mutex :name name)
                   (make-waitqueue :name name)))

(defun semaphore-name (semaphore)
  "The name of the semaphore INSTANCE. SETFable."
  (waitqueue-name (semaphore-queue semaphore)))

(defun (setf semaphore-name) (newval semaphore)
  (setf (waitqueue-name (semaphore-queue semaphore)) newval))

(defstruct (semaphore-notification (:constructor make-semaphore-notification ())
                                   (:copier nil))
  "Semaphore notification object. Can be passed to WAIT-ON-SEMAPHORE and
TRY-SEMAPHORE as the :NOTIFICATION argument. Consequences are undefined if
multiple threads are using the same notification object in parallel."
  (%status nil :type boolean))
(declaim (sb-ext:freeze-type semaphore-notification))

(setf (documentation 'make-semaphore-notification 'function)
      "Constructor for SEMAPHORE-NOTIFICATION objects. SEMAPHORE-NOTIFICATION-STATUS
is initially NIL.")

(declaim (inline semaphore-notification-status))
(defun semaphore-notification-status (semaphore-notification)
  "Return T if a WAIT-ON-SEMAPHORE or TRY-SEMAPHORE using
SEMAPHORE-NOTIFICATION has succeeded since the notification object was created
or cleared."
  (barrier (:read))
  (semaphore-notification-%status semaphore-notification))

(declaim (inline clear-semaphore-notification))
(defun clear-semaphore-notification (semaphore-notification)
  "Reset the SEMAPHORE-NOTIFICATION object for use with another call to
WAIT-ON-SEMAPHORE or TRY-SEMAPHORE."
  (barrier (:write)
    (setf (semaphore-notification-%status semaphore-notification) nil)))

(declaim (inline semaphore-count))
(defun semaphore-count (semaphore)
  "Return the current count of SEMAPHORE."
  (barrier (:read))
  (semaphore-%count semaphore))

(declaim (ftype (sfunction (semaphore (integer 1) (or boolean real)
                            (or null semaphore-notification) symbol)
                           t)
                %decrement-semaphore))
(defun %decrement-semaphore (semaphore n wait notification context)
  (when (and notification (semaphore-notification-status notification))
    (with-simple-restart (continue "Clear notification status and continue.")
      (error "~@<Semaphore notification object status not cleared on ~
              entry to ~S on ~S.~:@>"
             context semaphore))
    (clear-semaphore-notification notification))

  ;; A more direct implementation based directly on futexes should be
  ;; possible.
  ;;
  ;; We need to disable interrupts so that we don't forget to
  ;; decrement the waitcount (which would happen if an asynch
  ;; interrupt should catch us on our way out from the loop.)
  ;;
  ;; FIXME: No timeout on initial mutex acquisition.
  (with-system-mutex ((semaphore-mutex semaphore) :allow-with-interrupts t)
    (flet ((success (new-count)
             (prog1
                 (setf (semaphore-%count semaphore) new-count)
               (when notification
                 (setf (semaphore-notification-%status notification) t)))))
      ;; Quick check: can we decrement right away? If not, return or
      ;; enter the wait loop.
      (cond
        ((let ((old-count (semaphore-%count semaphore)))
           (when (>= old-count n)
             (success (- old-count n)))))
        ((not wait)
         nil)
        (t
         (unwind-protect
              (binding* ((old-count nil)
                         (timeout (when (realp wait) wait))
                         ((to-sec to-usec stop-sec stop-usec deadlinep)
                          (when wait
                            (decode-timeout timeout))))
                ;; Need to use ATOMIC-INCF despite the lock, because
                ;; on our way out from here we might not be locked
                ;; anymore -- so another thread might be tweaking this
                ;; in parallel using ATOMIC-DECF. No danger over
                ;; overflow, since there it at most one increment per
                ;; thread waiting on the semaphore.
                (sb-ext:atomic-incf (semaphore-waitcount semaphore))
                (loop until (>= (setf old-count (semaphore-%count semaphore)) n)
                   do (multiple-value-bind (wakeup-p remaining-sec remaining-usec)
                          (%condition-wait
                           (semaphore-queue semaphore)
                           (semaphore-mutex semaphore)
                           ;; I would think deadlock detection can be skipped. The mutex
                           ;; is not visible to clients of the semaphore
                           t
                           timeout to-sec to-usec stop-sec stop-usec deadlinep)
                        (when (or (not wakeup-p)
                                  (and (eql remaining-sec 0)
                                       (eql remaining-usec 0)))
                          (return-from %decrement-semaphore nil)) ; timeout
                        (when remaining-sec
                          (setf to-sec remaining-sec
                                to-usec remaining-usec))))
                (success (- old-count n)))
           ;; Need to use ATOMIC-DECF as we may unwind without the
           ;; lock being held!
           (sb-ext:atomic-decf (semaphore-waitcount semaphore))))))))

(declaim (ftype (sfunction (semaphore &key
                                      (:n (integer 1))
                                      (:timeout (or null (real (0))))
                                      (:notification (or null semaphore-notification)))
                           (or null (integer 0)))
                wait-on-semaphore))
(defun wait-on-semaphore (semaphore &key (n 1) timeout notification)
  "Decrement the count of SEMAPHORE by N if the count would not be negative.

Else blocks until the semaphore can be decremented. Returns the new count of
SEMAPHORE on success.

If TIMEOUT is given, it is the maximum number of seconds to wait. If the count
cannot be decremented in that time, returns NIL without decrementing the
count.

If NOTIFICATION is given, it must be a SEMAPHORE-NOTIFICATION object whose
SEMAPHORE-NOTIFICATION-STATUS is NIL. If WAIT-ON-SEMAPHORE succeeds and
decrements the count, the status is set to T."
  (%decrement-semaphore
   semaphore n (or timeout t) notification 'wait-on-semaphore))

(declaim (ftype (sfunction (semaphore &optional
                                      (integer 1) semaphore-notification)
                           (or null (integer 0)))
                try-semaphore))
(defun try-semaphore (semaphore &optional (n 1) notification)
  "Try to decrement the count of SEMAPHORE by N. If the count were to
become negative, punt and return NIL, otherwise return the new count of
SEMAPHORE.

If NOTIFICATION is given it must be a semaphore notification object
with SEMAPHORE-NOTIFICATION-STATUS of NIL. If the count is decremented,
the status is set to T."
  (%decrement-semaphore semaphore n nil notification 'try-semaphore))

(declaim (ftype (sfunction (semaphore &optional (integer 1)) null) signal-semaphore))
(defun signal-semaphore (semaphore &optional (n 1))
  "Increment the count of SEMAPHORE by N. If there are threads waiting
on this semaphore, then wake up N of them."
  (declare (type (integer 1) n))
  ;; Need to disable interrupts so that we don't lose a wakeup after
  ;; we have incremented the count.
  (with-system-mutex ((semaphore-mutex semaphore) :allow-with-interrupts t)
    (let ((waitcount (semaphore-waitcount semaphore))
          (count (incf (semaphore-%count semaphore) n)))
      (when (plusp waitcount)
        (condition-notify (semaphore-queue semaphore) (min waitcount count))))))


;;;; Job control, independent listeners

(defstruct (session (:copier nil))
  ;; New threads are atomically pushed into NEW-ENROLLEES without acquiring the
  ;; session lock. Any operation on the session that transfers ownership of the
  ;; foreground must move the enrollees into THREADS while holding the lock.
  (new-enrollees)
  (lock (make-mutex :name "session lock") :read-only t :type mutex)
  ;; If we wanted to get fancy, these next 2 lists might become lockfree linked lists
  ;; so that it would be possible for threads to exit without acquiring the lock.
  ;; It might be tricky (i.e. too much trouble) to figure out how to reimplement
  ;; the various operations on a session though.
  (threads nil)
  (interactive-threads nil)
  (interactive-threads-queue (make-waitqueue :name "session")
                             :read-only t :type waitqueue))
(declaim (sb-ext:freeze-type session))

;;; The debugger itself tries to acquire the session lock, don't let
;;; funny situations (like getting a sigint while holding the session
;;; lock) occur. At the same time we need to allow interrupts while
;;; *waiting* for the session lock for things like GET-FOREGROUND to
;;; be interruptible.
;;;
;;; FIXME: It might be good to have a way to enforce lock ordering invariants
(defmacro with-session-lock ((session) &body body)
  `(with-system-mutex ((session-lock ,session) :allow-with-interrupts t)
     (%enroll-new-threads ,session)
     ,@body))

;;; Move new enrollees into SESSION-THREADS. The session lock must be held.
;;; The reason this can be lazy is that a thread is never an interactive thread
;;; just by joining a session, so it doesn't involve itself with the waitqueue;
;;; it can't cause a thread waiting on the condition to wake.
;;; i.e. even if a newly created thread were required to obtain the lock to insert
;;; itself into the session, it would not and could not have any effect on any other
;;; thread in the session.
(defun %enroll-new-threads (session)
  (declare (sb-c::tlab :system))
  (loop (let ((thread (sb-ext:atomic-pop (session-new-enrollees session))))
          (cond ((not thread) (return))
                ((thread-alive-p thread)
                 ;; Can it become dead immediately upon insertion into THREADS?
                 ;; No, because to become dead, it must acquire the session lock.
                 (push thread (session-threads session)))))))

(defun new-session (thread)
  (make-session :threads (list thread)
                :interactive-threads (list thread)))

(defun %delete-thread-from-session (thread &aux (session *session*))
  (with-session-lock (session)
    ;; One of two things about THREAD must be true, either:
    ;; - it was transferred from SESSION-NEW-ENROLLEES to SESSION-THREADS
    ;; - it was NOT yet transferred from SESSION-NEW-ENROLLEES.
    ;; There can't be an "in flight" state of having done the atomic-pop from
    ;; SESSION-NEW-ENROLLEES but not the push into THREADS, because anyone manipulating
    ;; the THREADS list must be holding the session lock.
    (let ((was-foreground (eq thread (foreground-thread session))))
      (setf (session-threads session) (delq1 thread (session-threads session))
            (session-interactive-threads session)
            (delq1 thread (session-interactive-threads session)))
      (when was-foreground
        (condition-notify (session-interactive-threads-queue session))))))

(defun call-with-new-session (fn)
  (%delete-thread-from-session *current-thread*)
  (let ((*session* (new-session *current-thread*)))
    (funcall fn)))

(defmacro with-new-session (args &body forms)
  (declare (ignore args))               ;for extensibility
  `(call-with-new-session (lambda () ,@forms)))

;;; WITH-TLS-LOCK ensures that the 'struct thread' and/or OS thread won't go away
;;; by synchronizing with HANDLE-THREAD-EXIT.
(defmacro with-tls-lock ((thread &optional c-thread) &body body)
  `(with-system-mutex ((thread-storage-lock ,thread))
     ,@(if c-thread
           `((let ((,c-thread (thread-primitive-thread ,thread))) ,@body))
           body)))

(sb-ext:define-load-time-global *sprof-data* nil)
(sb-ext:define-load-time-global *allocator-metrics* nil)

(defvar sb-ext:*invoke-debugger-hook* nil
  "This is either NIL or a designator for a function of two arguments,
   to be run when the debugger is about to be entered. The function is
   run with `*INVOKE-DEBUGGER-HOOK*` bound to NIL to minimize
   recursive errors, and receives as arguments the condition that
   triggered debugger entry and the previous value of
   `*INVOKE-DEBUGGER-HOOK*`.

   This mechanism is an SBCL extension similar to the standard *DEBUGGER-HOOK*.
   In contrast to *DEBUGGER-HOOK*, it is observed by INVOKE-DEBUGGER even when
   called by BREAK.")

(defun %exit-other-threads ()
  (with-deadline (:seconds nil :override t)
    ;; Grabbing this lock prevents new threads from
    ;; being spawned, and guarantees that *ALL-THREADS*
    ;; is up to date.
    (grab-mutex *make-thread-lock*)
    #+sb-thread (sb-impl::finalizer-thread-stop)
    (let ((timeout sb-ext:*exit-timeout*)
          (code *exit-in-progress*)
          (current *current-thread*)
          (joinees nil)
          (main nil))
      ;; Don't invoke the debugger on errors in cleanup forms in unwind-protect
      (setf sb-ext:*invoke-debugger-hook*
            (lambda (c h)
              (sb-debug::debugger-disabled-hook c h :quit nil)
              (abort-thread :allow-exit t)))
      (dolist (thread (list-all-threads))
        (cond ((eq thread current))
              ((main-thread-p thread)
               (setf main thread))
              (t
               (handler-case
                   (progn
                     (terminate-thread thread)
                     (push thread joinees))
                 (interrupt-thread-error ())))))
      (with-progressive-timeout (time-left :seconds timeout)
        (dolist (thread joinees)
          (join-thread thread :default t :timeout (time-left)))
        ;; Need to defer till others have joined, because when main
        ;; thread exits, we're gone. Can't use TERMINATE-THREAD -- would
        ;; get the exit code wrong.
        ;; This isn't a problem if *forcibly-terminate-threads-on-exit* is NIL -
        ;; the thread that calls EXIT provides the exit code. It's that simple.
        (when main
          (handler-case
              (interrupt-thread
               main
               (lambda ()
                 (setf *exit-in-progress* (list code))
                 (throw 'sb-impl::%end-of-the-world t)))
            (interrupt-thread-error ()))
          ;; Normally this never finishes, as once the main-thread unwinds we
          ;; exit with the right code, but if times out before that happens,
          ;; we will exit after returning -- or rathe racing the main thread
          ;; to calling OS-EXIT.
          (join-thread main :default t :timeout (time-left)))))))

;;; Pretty much don't use this.  It has the same problems as %EXIT-OTHER-THREADS.
(defun terminate-session ()
  "Kill all threads in session except for this one.  Does nothing if current
thread is not the foreground thread."
  ;; FIXME: threads created in other threads may escape termination
  (let* ((session *session*)
         (to-kill (with-session-lock (session)
                    (and (eq *current-thread* (foreground-thread session))
                         (session-threads session)))))
    ;; do the kill after dropping the mutex; unwind forms in dying
    ;; threads may want to do session things
    (dolist (thread to-kill)
      (unless (eq thread *current-thread*)
        ;; terminate the thread but don't be surprised if it has
        ;; exited in the meantime
        (handler-case (terminate-thread thread)
          (interrupt-thread-error ()))))))

;;; called from top of invoke-debugger
(defun debugger-wait-until-foreground-thread (stream)
  "Return T if thread had been running in background, NIL if it was
interactive."
  (declare (ignore stream))
  #-sb-thread nil
  #+sb-thread
  (prog1
      (with-session-lock (*session*)
        (let ((foreground (foreground-thread)))
          (unless (or (null foreground)
                      (eq foreground *current-thread*))
            (format *error-output* "~%The current thread is not at the foreground,~@
SB-THREAD:RELEASE-FOREGROUND has to be called in ~s~%for this thread to enter the debugger.~%"
                    foreground))
          (not (member *current-thread*
                       (session-interactive-threads *session*)))))
    (get-foreground)))

(defun get-foreground ()
  #-sb-thread t
  #+sb-thread
  (let ((session *session*)
        (was-foreground t))
    (loop
     (/show0 "Looping in GET-FOREGROUND")
     (with-session-lock (session)
       (symbol-macrolet
           ((interactive-threads (session-interactive-threads session)))
         (cond
           ((null interactive-threads)
            (setf was-foreground nil
                  interactive-threads (list *current-thread*)))
           ((not (eq (first interactive-threads) *current-thread*))
            (setf was-foreground nil)
            (unless (member *current-thread* interactive-threads)
              (setf interactive-threads
                    (append interactive-threads (list *current-thread*))))
            (condition-wait
             (session-interactive-threads-queue session)
             (session-lock session)))
           (t
            (unless was-foreground
              (format *query-io* "Resuming thread ~A~%" *current-thread*))
            (return-from get-foreground t))))))))

(defun release-foreground (&optional next)
  "Background this thread.  If NEXT is supplied, arrange for it to
have the foreground next."
  #-sb-thread (declare (ignore next))
  #-sb-thread nil
  #+sb-thread
  (let ((session *session*))
    (with-session-lock (session)
      (symbol-macrolet
          ((interactive-threads (session-interactive-threads session)))
        (setf interactive-threads
              (delete *current-thread* interactive-threads))
        (when (and next (thread-alive-p next))
          (setf interactive-threads
                (list* next (delete next interactive-threads))))
        (condition-notify (session-interactive-threads-queue session))))))

(defun interactive-threads (&optional (session *session*))
  "Return the interactive threads of SESSION defaulting to the current
session."
  (session-interactive-threads session))

(defun foreground-thread (&optional (session *session*))
  "Return the foreground thread of SESSION defaulting to the current
session."
  (first (interactive-threads session)))

#-win32
(defun make-listener-thread (tty-name)
  (aver (probe-file tty-name))
  (let* ((in (sb-unix:unix-open (namestring tty-name) sb-unix:o_rdwr #o666))
         (out (sb-unix:unix-dup in))
         (err (sb-unix:unix-dup in)))
    (labels ((thread-repl ()
               (sb-unix::unix-setsid)
               (let* ((sb-impl::*stdin*
                        (make-fd-stream in :input t :buffering :line
                                           :dual-channel-p t))
                      (sb-impl::*stdout*
                        (make-fd-stream out :output t :buffering :line
                                            :dual-channel-p t))
                      (sb-impl::*stderr*
                        (make-fd-stream err :output t :buffering :line
                                            :dual-channel-p t))
                      (sb-impl::*tty*
                        (make-fd-stream err :input t :output t
                                            :buffering :line
                                            :dual-channel-p t))
                      (sb-impl::*descriptor-handlers* nil))
                 (with-new-session ()
                   (unwind-protect
                        (sb-impl::toplevel-repl nil)
                     (flush-standard-output-streams))))))
      (make-thread #'thread-repl))))


(defmacro sb-kernel::try-acquire-gc-lock (&rest forms)
  #-sb-thread `(progn ,@forms t)
  #+sb-thread
  `(when (eql (alien-funcall (extern-alien "try_acquire_gc_lock" (function int))) 1)
     ,@forms
     (alien-funcall (extern-alien "release_gc_lock" (function void)))
     t))

;;;; The beef
#+sb-thread
(macrolet ((thread-ref (sap slot)
             `(sap-ref-sap ,sap (ash ,(package-symbolicate "SB-VM" "THREAD-" slot "-SLOT")
                                     sb-vm:word-shift)))
           (pthread-creation-wrapper (form)
             ;; No extra caution is needed if foreign calls can make progress.
             #+(or sb-safepoint nonstop-foreign-call) form
             ;; In glibc's NPTL implementation, pthread_create acquires a process-wide lock
             ;; in allocate_stack. Deferring SIG_STOP_FOR_GC across that call ensures that
             ;; Lisp threads won't stop while holding that lock, which would block non-Lisp
             ;; threads from doing any pthread_{create,_join}.
             #-(or sb-safepoint nonstop-foreign-call)
             `(progn
                #+(or x86 x86-64) (sb-vm:with-pseudo-atomic-foreign-calls ,form)
                #-(or x86 x86-64) (without-gcing ,form))))
;;; Return T if the thread was created.
;;;
;;; Publishing THREAD-OS-THREAD requires care because POSIX does not guarantee
;;; that pthread_create() stores into its output pthread_t parameter before the
;;; newly created thread begins running. On macOS arm64, a short-lived thread
;;; can run to completion, push itself onto *JOINABLE-THREADS*, and even be
;;; joined while the parent has not yet returned from pthread_create().
;;; Passing &instance->uw_os_thread directly to pthread_create() therefore races
;;; in two ways:
;;;  1. %PRIMITIVE-JOIN-1 can read THREAD-OS-THREAD while it is still 0, call
;;;     pthread_join(0, 0), and free or reuse the thread's stacks while the OS
;;;     thread is still exiting.
;;;  2. If the child is joined and %PRIMITIVE-JOIN-1 zeroes THREAD-OS-THREAD
;;;     before pthread_create()'s delayed store executes, that store restores a
;;;     dead pthread_t into the slot.
;;; To avoid both races, create_lisp_thread() writes into a stack-local
;;; pthread_t and returns it, and both parent (below) and child (in START-THREAD's
;;; trampoline, from the primitive thread's os_thread slot initialized by
;;; ASSOCIATE_OS_THREAD) publish THREAD-OS-THREAD under THREAD-STORAGE-LOCK.
;;; The parent skips the store if C-THREAD is already 0 (the child has exited),
;;; so a dead pthread_t is never written back after join.
(defun os-thread-create (thread thread-sap)
  (aver (memq thread *starting-threads*))
  #+(or arm mips)
  (bug "This and many other things will crash on MIPS/ARM either
  until they do linkage tables like everyone else, or until all those
  things can deal with either way of doing linkage.")
  (when *arena-inheritance*
    ;; New thread's arena starts out as this thread's arena.
    (setf (thread-ref thread-sap :arena) (thread-ref (current-thread-sap) :arena)))
  #+win32
  (/= 0 (alien-funcall (extern-alien "create_lisp_thread"
                                     (function unsigned system-area-pointer))
                       thread-sap))
  #-win32
  (let ((attr (foreign-symbol-sap "new_lisp_thread_attr" t)))
    (and (= 0 #+os-thread-stack
              (alien-funcall (extern-alien "pthread_attr_setstacksize"
                                           (function int system-area-pointer unsigned))
                             attr sb-unix::pthread-min-stack)
              #-os-thread-stack
              (with-alien ((setstack (function int system-area-pointer system-area-pointer
                                               unsigned) :extern "pthread_attr_setstack"))
                #+c-stack-is-control-stack
                (let* ((addr (thread-ref thread-sap :control-stack-start))
                       (size (sap- (thread-ref thread-sap :control-stack-end) addr)))
                  (alien-funcall setstack attr addr size))
                #-c-stack-is-control-stack
                (alien-funcall setstack attr
                               (thread-ref thread-sap :alien-stack-start)
                               (extern-alien "thread_alien_stack_size" unsigned-int))))
         ;; From "Workaround a problem ... on NetBSD" (git rev af8c4a2933)
         ;; If I had to guess, it wrongly assumed existence of memory outside of
         ;; the exactly provided stack bounds.
         #+netbsd
         (= 0 (with-alien ((setguard (function int system-area-pointer unsigned)
                                     :extern "pthread_attr_setguardsize"))
                (alien-funcall setguard attr 0)))
         (let ((tid (pthread-creation-wrapper
                     (alien-funcall
                      (extern-alien "create_lisp_thread"
                                    (function unsigned system-area-pointer))
                      thread-sap))))
           (when (/= tid 0)
             (with-tls-lock (thread c-thread)
               (when (/= c-thread 0)
                 (setf (thread-os-thread thread) tid)))
             t)))))

(defmacro free-thread-struct (memory)
  `(alien-funcall (extern-alien "free_thread_struct" (function void system-area-pointer))
                 ,memory))

;;; The "funny fixnum" address format would do no good - AVL-FIND and AVL-DELETE
;;; expect normal happy lisp integers, even if a bignum.
(defun delete-from-all-threads (addr)
  (declare (type sb-vm:word addr))
  (barrier (:read))
  (let ((old *all-threads*))
    (loop
      (aver (avl-find addr old))
      (let ((new (avl-delete addr old)))
        (when (eq old (setq old (sb-ext:cas *all-threads* old new)))
          (return))))))

;; Like pthread_create, glibc's pthread_join acquires the process-wide stack_cache_lock
;; (via __deallocate_stack), so we prefer not to stop for GC while inside pthread_join.
;; However, simply inhibiting GC around pthread_join is unsafe: an exiting thread pushes
;; itself onto *JOINABLE-THREADS* in Lisp before our unregister_thread() acquires
;; all_threads_lock. Suppose the current thread (call it "T_joiner") wants to join that
;; exiting thread ("T_exiting") because it was popped from the list. If T_joiner says:
;; I can't make progress until T_exiting exits, and meanwhile GC can't occur;
;; and T_exiting says: I can't make progress until acquiring all_threads_lock in
;; unregister_thread(), and a -third- thread (call it "T_gcing") has already begun the
;; stop-the-world protocol before T_exiting acquires all_threads_lock, then T_gcing
;; owns the all_threads_lock and _no_ thread can make progress because T_joiner
;; won't allow the GC cycle to run.
;; There is potential workaround involving pthread_tryjoin_np - if the pthread join
;; can't complete immediately, we don't touch *JOINABLE-THREADS* (either put T_exiting
;; back in the list, or otherwise enforce that at most one joiner attempts to join the
;; same T_exiting while it remains in the list). Dependency on a specific libpthread
;; from Lisp is really not great. Instead, by using TRY-ACQUIRE-GC-LOCK around the pop
;; of *JOINABLE-THREADS*, we prevent any thread from starting GC.
;;
(defun %primitive-join-1 ()
  ;; If either of these features is present, then native threads are not prevented
  ;; from making progress, so the big comment above does not pertain.
  #+(or sb-safepoint nonstop-foreign-call)
  (binding* ((thread (sb-ext:atomic-pop *joinable-threads*) :exit-if-null))
    #+win32
    (with-alien ((wait (function unsigned unsigned unsigned) :extern "WaitForSingleObject")
                 (close (function int unsigned) :extern "CloseHandle"))
      ;; #+win32 does not keep the thread handle ("os-thread") in the Lisp instance.
      ;; But HANDLE-THREAD-EXIT stashes the pointer to 'struct thread' in
      ;; the STARTUP-INFO slot (and sets THREAD-PRIMITIVE-THREAD to 0)
      (let* ((c-thread (descriptor-sap (thread-startup-info thread)))
             (os-thread (sap-int (thread-ref c-thread :os-thread))))
        (alien-funcall wait os-thread #xffffffff)
        (alien-funcall close os-thread)))
    #-win32
    (with-alien ((join (function int unsigned unsigned) :extern "pthread_join"))
      (aver (= 0 (alien-funcall join (thread-os-thread thread) 0))) ; no result pointer
      (setf (thread-os-thread thread) 0))
    thread)

  ;; Remove one thread from *JOINABLE-THREADS* and call the OS's thread join operation,
  ;; atomically with respect to GC - but even more atomically than usual: do not even
  ;; let GC think about trying to run; do not let it acquire all_threads_lock.
  ;; If we can't do that, then do nothing, even if *JOINABLE-THREADS* is non-NIL.
  ;; The next MAKE-THREAD should take care of it.
  #-(or sb-safepoint nonstop-foreign-call)
  (let (thread (err 0))
    (without-interrupts
     (sb-kernel::try-acquire-gc-lock
      (when (setq thread (sb-ext:atomic-pop *joinable-threads*))
        (with-alien ((join (function int unsigned unsigned) :extern "pthread_join"))
          (setq err (alien-funcall join (thread-os-thread thread) 0)) ; no result pointer
          (setf (thread-os-thread thread) 0)))))
    (aver (= err 0))
    thread))

;; We're going to join one finished thread if it exists, and potentially reuse its memory,
;; if that memory is the size we want right now. The way to know if it's the right size
;; is that control_stack_size + OS-allocated address = binding stack address stored
;; in the thread. Refer to alloc_thread_struct() for a helpful picture.
;;
;; The returned value depends on whether the caller wants to unconditionally dispose
;; a struct, or try to reuse memory of a joined thread.
;; * If DISPOSE is NIL, then the result is a SAP to memory that we can reuse
;;   for a thread struct, or NIL if we can't reuse memory.
;; * If DISPOSE is T, then the return value is T if we did join a thread,
;;   or NIL if we did not. The purpose of DISPOSE=T is to free as many underlying
;;   threads as possible. Caller will cease looping only when this returns NIL.
;;
(defun primitive-join (dispose)
  ;; It's safe to read from the other thread's memory, because the current thread
  ;; has ownership of that memory now. And we can't call this on a FOREIGN-THREAD.
  (binding* ((thread (%primitive-join-1) :exit-if-null)
             (c-thread (descriptor-sap (thread-startup-info thread))))
    (setf (thread-startup-info thread) 0)
    ;; Clean up *ALL-THREADS*
    (delete-from-all-threads (sap-int c-thread))
    (let ((os-address (thread-ref c-thread :os-address)))
      (cond ((or dispose (/= (sap- (thread-ref c-thread :binding-stack-start) os-address)
                             (extern-alien "thread_control_stack_size" unsigned-int)))
             (free-thread-struct c-thread)
             dispose)
            (t ; Return the originally mapped address
             os-address)))))

;;; Helper for SB-POSIX:FORK so that the child starts with no joinable threads.
;;; It might work to just set *JOINABLE-THREADS* to NIL in the child, but it's better to prune
;;; the *ALL-THREADS* tree as well. Must be called with the *MAKE-THREAD-LOCK* held
;;; or interrupts inhibited or both.
;;; We try to keep up to RETAIN blocks of memory for reuse by later calls to MAKE-THREAD.
;;; Note that the NTHCDR is a heuristic pre-test of whether to try joining a thread.
;;; Since *JOINABLE-THREADS* is only modified by ATOMIC-{PUSH,POP}, walking it without a
;;; lock is safe. At worst, two callers may pop more than :RETAIN specified to do.
(defun %dispose-thread-structs (&key (retain 0))
  (loop (cond ((not (nthcdr retain *joinable-threads*)) (return))
              ((not (primitive-join t)) (return)))))

;;; Allocate lisp thread memory, attempting first to join any exited
;;; threads, freeing their memory. Possibly reuse the memory from one of
;;; the exited threads,
;;; Why do it this way instead of having JOIN-THREAD just defer to pthread_join() ?
;;; Because the interface would be less lispy. e.g. what happens if you don't join
;;; a thread - do you leak the memory?; That's bad. GC doesn't clean up threads.
;;; It could if we used finalizers, but finalizers have an additional problem:
;;; if the user does call JOIN-THREAD then the finalizer should do nothing.
;;; But there's no "atomic pthread_join + cancel-finalization", short of blocking
;;; signals around the join perhaps.
;;; One more thing- it's illegal to pthread_join() a thread more than once,
;;; but we allow JOIN-THREAD more than once. I think that's a bug.
;;; Ours has the meaning of "get result if done, otherwise wait"
;;; which is not the same as deallocation of the thread's OS resources.
(defun allocate-thread-memory ()
  (let ((reuse (primitive-join nil)))
    ;; If there is more than 1 more joinable, join all but 1.
    ;; Two threads could both find > 1 thread to join, and both do
    ;; a join, leaving 0 to join. That's ok.
    (%dispose-thread-structs :retain 1)
    (with-alien ((size unsigned-int :extern "thread_control_stack_size")
                 (alloc (function system-area-pointer system-area-pointer unsigned-int)
                        :extern "alloc_thread_struct"))
      (let ((thread-sap (alien-funcall alloc (or reuse (int-sap 0)) size)))
        (unless (= (sap-int thread-sap) 0) thread-sap)))))

;;; Remove thread from its session, if it has one, and from *all-threads*.
;;; Also clobber the pointer to the primitive thread
;;; which makes THREAD-ALIVE-P return false hereafter.
;;; Note that in the case of a native (foreign) thread calling into Lisp,
;;; this isn't really "thread exit" - it's just the end of Lisp's execution.
(defmacro handle-thread-exit ()
  '(let* ((thread *current-thread*)
           ;; use the "funny fixnum" representation
           (c-thread (%make-lisp-obj (thread-primitive-thread thread)))
           (sem (thread-semaphore thread)))
      #+system-tlabs
      (when (%instancep (sb-vm:thread-current-arena)) (sb-vm::switch-to-arena 0))
      ;; This AVER failed when I messed up deletion from *STARTING-THREADS*.
      ;; That in turn caused a failure in GC because a fixnum is not a legal value
      ;; for the startup info when observed by GC.
      (aver (not (memq thread *starting-threads*)))
      ;; System threads exit peacefully when asked, and they don't bother anyone.
      ;; They must not participate in shutting other threads down.
      (when (and *exit-in-progress* (not (thread-ephemeral-p thread)))
        (%exit))
      ;; If collecting allocation histogram, transfer to the global list
      ;; for summarization including exited threads.
      (awhen (thread-alloc-histogram thread)
        (sb-ext:atomic-push (cons (thread-name thread) it) *allocator-metrics*))
      ;; Stash the primitive thread SAP for reuse, but clobber the PRIMITIVE-THREAD
      ;; slot which makes ALIVE-P return NIL.
      ;; A minor TODO: can this lock acquire/release be moved to where we actually
      ;; unmap the memory an do a pthread_join()? I would think so, because until then,
      ;; there is no real harm in reading the memory.  In this state the pthread library
      ;; will usually return ESRCH if you try to use the pthread id - it's a valid
      ;; pointer, but it knows that it has no underlying OS thread.
      (let ((sprof-data
             (with-tls-lock (thread)
               (when sem ; ordinary lisp thread, not FOREIGN-THREAD
                 (setf (thread-startup-info thread) c-thread))
               ;; Accept no further interruptions. Other threads can't add new ones to the queue
               ;; as doing so requires grabbing the per-thread mutex which we currently own.
               ;; Deferrable signals are masked at this point, but it is best to tidy up
               ;; any stray data such as captured closure values.
               (setf (thread-interruptions thread) nil
                     (thread-primitive-thread thread) 0)
               (setf *sprof-enable* 0)
               ;; Take ownership of sb-sprof profile, and nullify the data slot.
               ;; This doesn't need to synchronize with the signal handler, which is
               ;; effectively disabled now, but does synchronize via THREAD-STORAGE-LOCK
               ;; with any other thread trying to read this thread's data.
               (shiftf (sap-ref-word (descriptor-sap c-thread)
                                     (ash sb-vm:thread-sprof-data-slot sb-vm:word-shift))
                       0))))
        ;; Atomically transfer sprof results to the global pool.
        (when (/= sprof-data 0)
          (sb-ext:atomic-push (cons (int-sap sprof-data) thread) *sprof-data*)))
      ;; After making the thread dead, remove from session. If this were done first,
      ;; we'd just waste time moving the thread into SESSION-THREADS (if it wasn't there)
      ;; only to remove it right away.
      (when *session*
        (%delete-thread-from-session thread))
      (cond
        ;; If possible, logically remove from *ALL-THREADS* by flipping a bit.
        ;; Foreign threads remove themselves. They don't have an exit semaphore,
        ;; so that's how we know which is which.
        (sem
         ;; Tree pruning is the responsibility of thread creators, not dying threads.
         ;; Creators have to manipulate the tree anyway, and they need access to the old
         ;; structure to grab the memory.
         (let ((old (sb-ext:cas (thread-%visible thread) 1 -1)))
           ;; now (LIST-ALL-THREADS) won't see it
           (aver (eql old 1)))
         (sb-ext:atomic-push thread *joinable-threads*))
        (t ; otherwise, physically remove from *ALL-THREADS*
         ;; The memory allocation/deallocation is handled in C.
         ;; I would like to combine the recycle bin for foreign and lisp threads though.
         (delete-from-all-threads (get-lisp-obj-address c-thread))))
      (when sem
        (setf (thread-semaphore thread) nil) ; nobody needs to wait on it now
        ;;
        ;; We go out of our way to support something pthreads don't:
        ;;  "The results of multiple simultaneous calls to pthread_join()
        ;;   specifying the same target thread are undefined."
        ;;   - https://pubs.opengroup.org/onlinepubs/9699919799/functions/pthread_join.html
        ;; and for std::thread
        ;;   "No synchronization is performed on *this itself. Concurrently calling join()
        ;;    on the same thread object from multiple threads constitutes a data race
        ;;    that results in undefined behavior."
        ;;   - https://en.cppreference.com/w/cpp/thread/thread/join
        ;; That's because (among other reasons), pthread_join deallocates memory.
        ;; But in so far as our join does not equate to resource freeing, and our exit flag is
        ;; our own kind of semaphore, we simply signal it using an arbitrarily huge count.
        ;; See the comment in 'thread-structs.lisp' about why this isn't CONDITION-BROADCAST
        ;; on a condition var. (Good luck trying to make this many threads)
        (signal-semaphore sem 1000000))))

;; STARTUP-INFO = #(c-trampoline thread-cell *SESSION* function arglist sigmask fp-modes)
;; thread-cell is a cons in *STARTING-THREADS* which informs GC what to pin
(defmacro startup-info-thread-cell (th) `(svref (thread-startup-info ,th) 1))
(defmacro startup-info-session (th) `(svref (thread-startup-info ,th) 2))
(defmacro startup-info-function (th) `(svref (thread-startup-info ,th) 3))
(defmacro startup-info-arglist (th) `(svref (thread-startup-info ,th) 4))
(defmacro startup-info-sigmask (th) `(svref (thread-startup-info ,th) 5))
(defmacro startup-info-fp-modes (th) `(svref (thread-startup-info ,th) 6))

(defmacro call-thread-start-fn ()
  ;; Separated out just because RUN is getting obnoxiously big to view
  `(let ((f (startup-info-function *current-thread*))
         (args (startup-info-arglist *current-thread*)))
     ;; Clobbering STARTUP-INFO prevents garbage retention.
     (setf (thread-startup-info *current-thread*) 0)
     ;; NIL means no args, not 1 NIL arg
     (if (listp args) (apply f args) (funcall f args))))

(defun run (); All threads other than the initial thread start via this function.
  (setf (thread-control-stack-start *current-thread*) ; for SB-EXT:STACK-ALLOCATED-P
        (get-lisp-obj-address sb-vm:*control-stack-start*)
        (thread-control-stack-end *current-thread*)
        (get-lisp-obj-address sb-vm:*control-stack-end*))
  (flet ((unmask-signals ()
           (let ((mask (startup-info-sigmask *current-thread*)))
                  (if mask
                      ;; If the original mask (at thread creation time) was provided,
                      ;; then restore exactly that mask.
                      (with-pinned-objects (mask)
                        (sb-unix::pthread-sigmask sb-unix::SIG_SETMASK mask nil))
                      ;; Otherwise just do the usual thing
                      (sb-unix::pthread-sigmask sb-unix::SIG_UNBLOCK
                                                (foreign-symbol-sap "thread_start_sigset" t)
                                                nil)))))
    ;; notinline keeps array off the call stack by getting it out of the curent frame
    (declare (notinline unmask-signals))
    ;; Signals other than stop-for-GC  are masked. The WITH/WITHOUT noise is pure cargo-cultism.
    ;; When I tried removing them, some regression test failed. I have no idea why.
    ;; Honestly I don't think anybody knows, or certainly not anybody who cared enough to write
    ;; down something about how having these here addresses an edge case involving interrupts.
    (without-interrupts
     (with-local-interrupts
    ;; Using handling-end-of-the-world would be a bit tricky
    ;; due to other catches and interrupts, so we essentially
    ;; re-implement it here. Once and only once more.
       (catch 'sb-impl::toplevel-catcher
       (catch 'sb-impl::%end-of-the-world
       (catch '%abort-thread
          (restart-bind ((abort
                           (lambda ()
                             (throw '%abort-thread nil))
                           :report-function
                           (lambda (stream)
                             (format stream "~@<abort thread (~a)~@:>"
                                     *current-thread*))))
            (without-interrupts
              (unwind-protect
                   (with-local-interrupts
                     ;; New threads should start with SIGPROF blocked if profiling is enabled
                     ;; on just a subset of threads. Ideally we'd add to the blocked mask
                     ;; right now, but it suffices to just leave the enabling bit at its default
                     ;; of 0; at worst, one undesired signal would be received.
                     (when (eq *profiled-threads* :all)
                       (setf *sprof-enable* 1))
                     (unmask-signals)
                     (let ((list
                             (multiple-value-call #'sys-tlab-list
                                (unwind-protect
                                     (catch '%return-from-thread
                                       (sb-c::inspect-unwinding
                                        (call-thread-start-fn)
                                        #'sb-di::catch-runaway-unwind))
                                  (when (and *exit-in-progress*
                                             (not (thread-ephemeral-p *current-thread*)))
                                    (sb-impl::call-exit-hooks))))))
                       #+sb-safepoint (sb-kernel::gc-safepoint)
                       (setf (thread-result *current-thread*) list)))
                ;; we're going down, can't handle interrupts
                ;; sanely anymore. gc remains enabled.
                (with-alien ((%block (function int system-area-pointer)
                                     :extern "block_deferrable_signals"))
                  (alien-funcall %block (int-sap 0)))
                ;; we don't want to run interrupts in a dead
                ;; thread when we leave without-interrupts.
                ;; this potentially causes important
                ;; interupts to be lost: sigint comes to
                ;; mind. Losing SIGALRM would stop all timers.
                #+(and unix (not sb-safepoint))
                (when *interrupt-pending*
                  (alien-funcall (extern-alien "resend_deferred_sigalrm"
                                               (function void))))
                (setq *interrupt-pending* nil)
                #+sb-safepoint
                (setq *thruption-pending* nil)
                (handle-thread-exit))))))))))
  #+nonstop-foreign-call
  (setf *interrupts-enabled* nil
        ;; the thread allocation regions are closed upon exit, which
        ;; will transition to foreign code upon exit from here, can't
        ;; run GC at the same time.
        *gc-inhibit* t)
  ;; this returns to C, so return a single value
  0)
) ; end PROGN for #+sb-thread

(defun make-thread (function &key name arguments)
  "Create a new thread of NAME that runs FUNCTION with the argument
list designator provided (defaults to no argument). Thread exits when
the function returns. The return values of FUNCTION are kept around
and can be retrieved by JOIN-THREAD.

Invoking the initial ABORT restart established by MAKE-THREAD
terminates the thread."
  (declare (type sb-kernel:function-designator function))
  (declare (sb-c::tlab :system)
           (inline %make-thread %make-semaphore make-waitqueue make-mutex))
  #-sb-thread (declare (ignore function name arguments))
  #-sb-thread (error "Not supported in unithread builds.")
  #+sb-thread
  (binding* ((function (coerce function 'function))
             (nil
              (unless (or (atom arguments) (proper-list-p arguments))
                (error "~S received an improper list of arguments: ~S"
                       'make-thread arguments)))
             (name (when name (possibly-base-stringize-to-heap name)))
             (thread
              (%make-thread name nil
                            (%make-semaphore 0 (make-mutex :name name)
                                             (make-waitqueue :name name)))))
    (start-thread thread function arguments)))

;;; System-internal use only
#+sb-thread
(defun make-system-thread (name function arguments symbol)
  (let ((thread (%make-thread name t (make-semaphore :name name))))
    (when symbol
      (aver (not (symbol-value symbol)))
      (set symbol thread))
    (start-thread thread function arguments)))

#+sb-thread
(defun start-thread (thread function arguments)
  (declare (sb-c::tlab :system))
  (let* ((trampoline
          (lambda (arg)
            ;; If an error occurs prior to getting the thread into a consistent lisp state,
            ;; there's no chance of debugging anything anyway.
            (declare (optimize (safety 0)))
            ;; Purposely shadow THREAD so we don't accidentally close over it.
            (let ((thread
                   (%make-lisp-obj (logior (get-lisp-obj-address arg)
                                           sb-vm:instance-pointer-lowtag))))
              ;; Now that this thread is known to GC, THREAD is either implicitly
              ;; pinned (on conservative gc) or movable. It can hance be deleted from
              ;; *STARTING-THREADS* list which occurs lazily on the next MAKE-THREAD.
              ;; To avoid unnecessary GC work meanwhile, smash the cell in *STARTING-THREADS*
              ;; that points to THREAD. That cell is pointed to by the startup-info.
              (rplaca (startup-info-thread-cell thread) 0)
              (init-thread-local-storage thread) ; assign *CURRENT-THREAD*
              ;; Publish THREAD-OS-THREAD from the child as well; see OS-THREAD-CREATE.
              #-win32
              (with-tls-lock (thread)
                (setf (thread-os-thread thread)
                      (sap-int (sb-vm::current-thread-offset-sap
                                sb-vm::thread-os-thread-slot))))
              ;; Expose this thread in *ALL-THREADS*.
              ;; Why not set this before calling pthread_create() ? If it fails there should
              ;; be no transient effect on the list of all threads. But it's indeterminate
              ;; whether the creating or created thread will make progress first,
              ;; so they both do this assignment.
              (setf (thread-%visible thread) 1)
              ;; Foreign threads don't pass the saved FP modes, so the modes have to be
              ;; restored here and not in RUN.
              #+(or win32 darwin freebsd)
              (setf (sb-vm:floating-point-modes) (startup-info-fp-modes thread))
              (try-set-os-thread-name (thread-%name thread))
              ;; Join creator's session if there was one
              (let ((session (startup-info-session thread)))
                (when session
                  (sb-ext:atomic-push thread (session-new-enrollees session)))))
            (run)))
         (saved-sigmask (make-array (* sb-unix::sizeof-sigset_t sb-vm:n-byte-bits)
                                    :element-type 'bit :initial-element 0))
         (child-sigmask (make-array (* sb-unix::sizeof-sigset_t sb-vm:n-byte-bits)
                                    :element-type 'bit :initial-element 0))
         (created))
    (declare (dynamic-extent saved-sigmask child-sigmask))
    (with-pinned-objects (saved-sigmask child-sigmask) ; if not stack-allocated
      ;; Block deferrables to ensure that the new thread is unaffected by signals
      ;; before the various interrupt-related special vars are set up.
      ;; Preserve the current mask into SAVED-SIGMASK and CHILD-SIGMASK.
      (sb-unix::pthread-sigmask sb-unix::SIG_BLOCK
                                (foreign-symbol-sap "thread_start_sigset" t)
                                saved-sigmask)
      (replace child-sigmask saved-sigmask)
      ;; Ensure that timers and interrupt-thread are directed only to "user" threads.
      #+unix
      (when (thread-ephemeral-p thread)
        (with-alien ((sigaddset (function int system-area-pointer int) :extern "sigaddset"))
          ;; It is essentially impossible to call INTERRUPT-THREAD on the finalizer
          ;; thread, as it spends most of its time with interrupts disabled.
          ;; So it doesn't much matter if SIGURG is added to the signal mask here.
          ;; Unfortunately, this means that SB-INTROSPECT's MAP-ROOTS will hang
          ;; if you give it the finalizer thread.
          ;; The right answer may be that introspect needs to utilize some kind
          ;; of stop-the-thread API that it shares in common with stop-the-world.
          (alien-funcall sigaddset (vector-sap child-sigmask) sb-unix:sigalrm))))
    (binding* ((thread-sap (allocate-thread-memory) :EXIT-IF-NULL)
               ;; CELL becomes the first element in the list of *STARTING-THREADS*
               ;; It has to get allocated outside of the called thread.
               (cell (list thread))
               (startup-info
                (vector trampoline cell *session* function arguments
                        (if (position 1 child-sigmask) ; if there are any signals masked
                            (copy-seq child-sigmask) ; heap-allocate to pass to the new thread
                            nil) ; otherwise, don't pass the saved mask
                        ;; pass fp modes if neccessary, clearing the accrued exception bits
                        (+ #+(or win32 darwin freebsd)
                           (dpb 0 sb-vm:float-sticky-bits (sb-vm:floating-point-modes))))))
      (setf (thread-primitive-thread thread) (sap-int thread-sap)
            (thread-startup-info thread) startup-info)
      ;; Add new thread to *ALL-THREADS* now so that if the creator asserts
      ;; something about "all" threads, it can find the new thread.
      ;; But there is a slight ploy involved: the thread does not appear in
      ;; (LIST-ALL-THREADS) until a POSIX thread is successfully started.
      (setf (thread-%visible thread) 0)
      (update-all-threads (sap-int thread-sap) thread)
      ;; Absence of the startup semaphore notwithstanding, creation is synchronized
      ;; so that we can prevent new threads from starting, typically in SB-POSIX:FORK
      ;; or SAVE-LISP-AND-DIE.
      ;; The locks also guards access to *STARTING-THREADS* - a lockfree list wouldn't
      ;; improve concurrency, as long as creation is synchronized anyway.
      (dx-flet ((thunk ()
        ;; Consing THREAD into *STARTING-THREADS* pins it as well as some elements
        ;; of startup-info. Consequently those objects can be safely manipulated
        ;; from C before inserting the thread into 'all_threads'.
        ;; Assuming that new threads are scheduled by the OS as fast as we can create
        ;; them, there should usually be only one item to delete from *STARTING-THREADS*.
        (let ((old (delete 0 *starting-threads*)))
          (setf *starting-threads* (rplacd cell old))
          (barrier (:write))
          ;; Assign the thread's *CURRENT-THREAD*. This is GC-safe because
          ;; the thread instance is pinned via *STARTING-THREADS*.
          (setf (sap-ref-lispobj thread-sap (ash sb-vm::thread-lisp-thread-slot
                                                 sb-vm:word-shift))
                thread)
          (setq created (os-thread-create thread thread-sap))
          (cond (created
                 ;; Still holding the MAKE-THREAD-LOCK, expose the thread in *all-threads*.
                 ;; In this manner, anyone who acquires the MAKE-THREAD-LOCK can be sure that
                 ;; (list-all-threads) enumerates every running thread.
                 ;; On CPUs where CAS can spuriously fail, this probably needs to loop and retry.
                 ;; It's ok if the thread changed 0 -> {1 | -1}, then failure here is correct.
                 (sb-ext:cas (thread-%visible thread) 0 1))
                (t ; unlikely. Out of memory perhaps?
                 (setq *starting-threads* old))))))
        ;; System threads are created with the mutex already held
        (if (thread-ephemeral-p thread)
            (thunk)
            (sb-thread::call-with-system-mutex #'thunk *make-thread-lock*)))
      (unless created ; Remove side-effects of trying to create
        (delete-from-all-threads (sap-int thread-sap))
        (free-thread-struct thread-sap)))
    (with-pinned-objects (saved-sigmask)
      (sb-unix::pthread-sigmask sb-unix::SIG_SETMASK saved-sigmask nil))
    (if created thread (error "Could not create new OS thread."))))

(defun join-thread (thread &key (default nil defaultp) timeout)
  "Suspend current thread until THREAD exits. Return the result values
of the thread function.

If THREAD does not exit within TIMEOUT seconds and DEFAULT is
supplied, return two values: 1) DEFAULT 2) :TIMEOUT. If DEFAULT is not
supplied, signal a JOIN-THREAD-ERROR with JOIN-THREAD-PROBLEM equal
to :TIMEOUT.

If THREAD does not exit normally (i.e. aborted) and DEFAULT is
supplied, return two values: 1) DEFAULT 2) :ABORT. If DEFAULT is not
supplied, signal a JOIN-THREAD-ERROR with JOIN-THREAD-PROBLEM equal
to :ABORT.

If THREAD is the current thread, signal a JOIN-THREAD-ERROR with
JOIN-THREAD-PROBLEM equal to :SELF-JOIN.

Trying to join the main thread causes JOIN-THREAD to block until
TIMEOUT occurs or the process exits: when the main thread exits, the
entire process exits.

Users should not rely on the ability to join a chosen THREAD from more
than one other thread simultaneously. Future changes to JOIN-THREAD may
directly call the underlying thread library, and not all threading
implementations consider such usage to be well-defined.

> _Note_: Return convention in case of a timeout is experimental and
> subject to change."
  (when (eq thread *current-thread*)
    (error 'join-thread-error :thread thread :problem :self-join))

  ;; First, free up the pthread resources of any thread(s), not necessarily
  ;; one we're tryinng to join.
  #+sb-thread
  (when (cddr *joinable-threads*)      ; if strictly > 2 are joinable,
    (without-interrupts (%dispose-thread-structs :retain 2)))
  ;; No result semaphore indicates that there's nothing to wait for-
  ;; the thread is either a foreign-thread, or finished running.
  (let* ((semaphore (thread-semaphore thread))
         (problem
          (cond (semaphore
                 (if (wait-on-semaphore semaphore :timeout timeout) nil :timeout))
                ((typep thread 'foreign-thread) :foreign))))
    (unless problem
      (cond ((listp (thread-result thread))
             ;; Implementation note, were this to become a native pthread semaphore-
             ;; we would need a sem_post() here to support concurrent join of THREAD
             ;; from N>1 other threads, because the hypothetical sem_post() in HANDLE-THREAD-EXIT
             ;; will only bump the count up by 1, and so at most 1 waiter would execute.
             ;; [Alternatively - still hypothetically - HANDLE-THREAD-EXIT could sem_post()
             ;; as many times as there are currently running threads, which seems iffy]
             ;; And though it's potentially poor style to wait on a chosen thread from N>1 other
             ;; threads, it happens, and users might rely on it, though POSIX specifically
             ;; precludes that in the spec of pthread_join() which this isn't exactly.
             ;; Also for what it's worth, the win32 WaitOnSingleObject and GetExitCodeThread
             ;; APIs have no such prohibition as long as the object handle remains valid.
             (return-from join-thread (values-list (thread-result thread))))
            (t
             (setq problem :abort))))
    (if defaultp
        (values default problem)
        (error 'join-thread-error :thread thread :problem problem))))

(defun destroy-thread (thread)
  (terminate-thread thread))

(declaim (sb-ext:deprecated
          :late ("SBCL" "1.2.15")
          (function destroy-thread :replacement terminate-thread)))

(defvar *interrupt-handler* nil
  "A function which is called with the function argument to SB-THREAD:INTERRUPT-THREAD
when the interrupt is ready to run.
The default behavior is to use FUNCALL.")
(declaim (type (or sb-kernel:function-designator null) *interrupt-handler*)
         (sb-ext:always-bound *interrupt-handler*))

;;; Called from the signal handler.
#-(or sb-safepoint win32)
(defun run-interruption ()
  (let ((interruption (with-tls-lock (*current-thread*)
                        (pop (thread-interruptions *current-thread*)))))
    ;; If there is more to do, then resignal and let the normal
    ;; interrupt deferral mechanism take care of the rest. From the
    ;; OS's point of view the signal we are in the handler for is no
    ;; longer pending, so the signal will not be lost.
    (when (thread-interruptions *current-thread*)
      (sb-unix:raise sb-unix:sigurg))
    ;; FIXME: does this really respect the promised ordering of interruptions?
    ;; It looks backwards to raise first and run the popped function second.
    (when interruption
      (without-interrupts (allow-with-interrupts
                            (if *interrupt-handler*
                                (funcall *interrupt-handler* interruption)
                                (funcall interruption)))))))

#+sb-safepoint
(defun run-interruption (*current-internal-error-context*)
  (in-interruption () ;the non-thruption code does this in the signal handler
    (let ((interruption (with-tls-lock (*current-thread*)
                          (pop (thread-interruptions *current-thread*)))))
      (when interruption
        (without-interrupts (allow-with-interrupts (funcall interruption)))
        ;; I tried implementing this function as an explicit LOOP, because
        ;; if we are currently processing the thruption queue, why not do
        ;; all of them in one go instead of one-by-one?
        ;;
        ;; I still think LOOPing would be basically the right thing
        ;; here.  But suppose some interruption unblocked deferrables.
        ;; Will the next one be happy with that?  The answer is "no", at
        ;; least in the sense that there are tests which check that
        ;; deferrables are blocked at the beginning of a thruption, and
        ;; races that make those tests fail.  Whether the tests are
        ;; misguided or not, it seems easier/cleaner to loop implicitly
        ;; -- and it's also what AK had implemented in the first place.
        ;;
        ;; The implicit loop is achieved by returning to C, but having C
        ;; call back to us immediately.  The runtime will reset the sigmask
        ;; in the mean time.
        ;; -- DFL
        (setf *thruption-pending* t)))))

(defun interrupt-thread (thread function)
  "Interrupt THREAD and make it run FUNCTION.

The interrupt is asynchronous and can occur anywhere with the
exception of sections protected using SB-SYS:WITHOUT-INTERRUPTS.

When THREAD executes FUNCTION, it is FUNCALLed (subject to
*INTERRUPT-HANDLER*) with no arguments with interrupts disabled, under
SB-SYS:ALLOW-WITH-INTERRUPTS. Since functions such as GRAB-MUTEX may
try to enable interrupts internally, in most cases FUNCTION should
either enter SB-SYS:WITH-INTERRUPTS to allow nested interrupts, or
SB-SYS:WITHOUT-INTERRUPTS to prevent them completely.

When a thread receives multiple interrupts, they are executed in the order
they were sent -- first in, first out.

This means that a great degree of care is required to use INTERRUPT-THREAD
safely and sanely in a production environment. The general recommendation is
to limit uses of INTERRUPT-THREAD for interactive debugging, banning it
entirely from production environments -- it is simply exceedingly hard to use
correctly.

With those caveats in mind, what you need to know when using it:

* If calling FUNCTION causes a non-local transfer of control (i.e. an
  unwind), all normal cleanup forms will be executed.

    However, if the interrupt occurs during cleanup forms of an
    UNWIND-PROTECT, it is just as if that had happened due to a
    regular GO, THROW, or RETURN-FROM: the interrupted cleanup form
    and those following it in the same UNWIND-PROTECT do not get
    executed.

    SBCL tries to keep its own internals asynch-unwind-safe, but this
    is frankly an unreasonable expectation for third party libraries,
    especially given that asynch-unwind-safety does not compose: a
    function calling only asynch-unwind-safe function isn't
    automatically asynch-unwind-safe.

    This means that in order for an asynch unwind to be safe, the
    entire callstack at the point of interruption needs to be
    asynch-unwind-safe.

* In addition to asynch-unwind-safety you must consider the issue of
  reentrancy. INTERRUPT-THREAD can cause function that are never
  normally called recursively to be re-entered during their dynamic
  contour, which may cause them to misbehave. (Consider binding of
  special variables, values of global variables, etc.)

Taken together, these two restrict the \"safe\" things to do using
INTERRUPT-THREAD to a fairly minimal set. One useful one -- exclusively for
interactive development use is using it to force entry to debugger to inspect
the state of a thread:

    (interrupt-thread thread #'break)

Short version: be careful out there."
  (unless (%interrupt-thread thread function)
    (error 'interrupt-thread-error :thread thread)))

;;; POSIX says:
;;; "If an application attempts to use a thread ID whose lifetime has ended,
;;;  the behavior is undefined."
;;; so we use the TLS lock to keep the thread alive, unless it already isn't.
(defun %interrupt-thread (thread function &aux (tail (list function)))
  (with-tls-lock (thread c-thread)
    (when (/= c-thread 0)
      ;; Append to the end of the interruptions queue. It's
      ;; O(N), but it does not hurt to slow interruptors down a
      ;; bit when the queue gets long.
      (setf (thread-interruptions thread) (nconc (thread-interruptions thread) tail))
      ;; We use SIGURG because it satisfies a lot of requirements that
      ;; other people have thought about more than we have.
      ;; See https://golang.org/src/runtime/signal_unix.go where they describe
      ;; which signal works best for their sigPreempt.
      ;; It's basically the same use-case as here.
      #-sb-safepoint (sb-unix:pthread-kill (thread-os-thread thread) sb-unix:sigurg)
      #+sb-safepoint
      (with-alien ((wake (function void system-area-pointer) :extern "wake_thread"))
        (with-pinned-objects (thread)
          (alien-funcall wake (sap+ (int-sap (get-lisp-obj-address thread))
                                    (- sb-vm:instance-pointer-lowtag)))))
      t))) ; success indicator

(defun terminate-thread (thread)
  "Terminate the thread identified by THREAD, by interrupting it and
causing it to call SB-THREAD:ABORT-THREAD with :ALLOW-EXIT T.

The unwind caused by TERMINATE-THREAD is asynchronous, meaning that
e.g. thread executing

    (let (foo)
       (unwind-protect
           (progn
              (setf foo (get-foo))
              (work-on-foo foo))
         (when foo
           ;; An interrupt occurring inside the cleanup clause
           ;; will cause cleanups from the current UNWIND-PROTECT
           ;; to be dropped.
           (release-foo foo))))

might miss calling `RELEASE-FOO` despite GET-FOO having returned true
if the interrupt occurs inside the cleanup clause, e.g. during
execution of `RELEASE-FOO`.

Thus, in order to write an asynch unwind safe UNWIND-PROTECT you need
to use WITHOUT-INTERRUPTS:

    (let (foo)
      (sb-sys:without-interrupts
        (unwind-protect
            (progn
              (setf foo (sb-sys:allow-with-interrupts
                          (get-foo)))
              (sb-sys:with-local-interrupts
                (work-on-foo foo)))
         (when foo
           (release-foo foo)))))

Since most libraries using UNWIND-PROTECT do not do this, you should never
assume that unknown code can safely be terminated using TERMINATE-THREAD."
  (interrupt-thread thread (lambda () (abort-thread :allow-exit t))))

(define-alien-routine "thread_yield" int)

(setf (documentation 'thread-yield 'function)
      "Yield the processor to other threads.")

;;; internal use only.  If you think you need to use these, either you
;;; are an SBCL developer, are doing something that you should discuss
;;; with an SBCL developer first, or are doing something that you
;;; should probably discuss with a professional psychiatrist first
#+sb-thread
(progn
  (defun %symbol-value-in-thread (symbol thread &aux (tlsindex (symbol-tls-index symbol)))
    (with-tls-lock (thread c-thread)
      (if (/= c-thread 0)
          ;; Avoid loading not-really-an-object markers into a descriptor register.
          (macrolet ((read-using (reader) `(,reader (int-sap c-thread) tlsindex)))
            (let ((bits (read-using sap-ref-word)))
              (cond ((eql bits sb-vm:no-tls-value-marker) (values nil :no-tls-value))
                    ((eql (logand bits sb-vm:widetag-mask) sb-vm:unbound-marker-widetag)
                     (values nil :unbound-in-thread))
                    (t (values (read-using sap-ref-lispobj) :ok)))))
          (values nil :thread-dead))))

  (defun %set-symbol-value-in-thread (symbol thread value)
    (with-tls-lock (thread c-thread)
      (if (/= c-thread 0)
          (let ((offset (symbol-tls-index symbol)))
            (cond ((zerop offset)
                   (values nil :no-tls-value))
                  (t
                   (setf (sap-ref-lispobj (int-sap c-thread) offset) value)
                   #+tls-load-indirect
                   (when (>= offset (sb-kernel:symbol-tls-index '*package*))
                     (setf (sap-ref-sap (int-sap c-thread) (- offset sb-vm:n-word-bytes))
                           (sap+ (int-sap c-thread) (1- offset))))
                   (values value :ok))))
          (values nil :thread-dead))))

  ;; Get values from the TLS area of the current thread.
  ;; Disregard duplicates and immediate objects.
  (defun %thread-local-references ()
    ;; TLS-INDEX-START is a word number relative to thread base.
    ;; *FREE-TLS-INDEX* - which is only manipulated by machine code  - is an
    ;; offset from thread base to the next usable TLS cell as a byte offset
    ;; (raw value) manifesting in Lisp as a fixnum.
    ;; The sign bit of sb-vm::*free-tls-index* is a semaphore,
    ;; except on PPC where it isn't, but masking is fine in any case.
    (do ((index (- (ash (logand sb-vm::*free-tls-index* most-positive-fixnum)
                        sb-vm:n-fixnum-tag-bits)
                   sb-vm:n-word-bytes)
                (- index sb-vm:n-word-bytes))
         ;; (There's almost no reason this couldn't work on any thread.)
         (sap (current-thread-sap))
         (list))
        ((< index (ash sb-vm::primitive-thread-object-length sb-vm:word-shift))
         list)
      ;; NO-TLS-VALUE-MARKER may or may not satisfy IS-LISP-POINTER,
      ;; so be sure to exclude it in case it does.
      (when (and #+tls-load-indirect
                 (and (oddp (ash index (- sb-vm:word-shift)))
                      (>= index (symbol-tls-index '*package*)))
                 (/= (sap-ref-word sap index) sb-vm:no-tls-value-marker))
        (let ((obj (sap-ref-lispobj sap index)))
          (when (and obj ; don't bother returning NIL
                     (sb-vm:is-lisp-pointer (get-lisp-obj-address obj))
                     (not (memq obj list)))
            (push obj list)))))))

(defun symbol-value-in-thread (symbol thread &optional (errorp t))
  "Return the local value of SYMBOL in THREAD, and a secondary value of T
on success.

If the value cannot be retrieved (because the thread has exited or because it
has no local binding for NAME) and ERRORP is true signals an error of type
SYMBOL-VALUE-IN-THREAD-ERROR; if ERRORP is false returns a primary value of
NIL, and a secondary value of NIL.

Can also be used with SETF to change the thread-local value of SYMBOL.

SYMBOL-VALUE-IN-THREAD is primarily intended as a debugging tool, and not as a
mechanism for inter-thread communication."
  (declare (symbol symbol) (thread thread))
  #+sb-thread
  (multiple-value-bind (res status) (%symbol-value-in-thread symbol thread)
    (if (eq :ok status)
        (values res t)
        (if errorp
            (error 'symbol-value-in-thread-error
                   :name symbol
                   :thread thread
                   :info (list :read status))
            (values nil nil))))
  #-sb-thread
  (if (boundp symbol)
      (values (symbol-value symbol) t)
      (if errorp
          (error 'symbol-value-in-thread-error
                 :name symbol
                 :thread thread
                 :info (list :read :unbound-in-thread))
          (values nil nil))))

(defun (setf symbol-value-in-thread) (value symbol thread &optional (errorp t))
  (declare (symbol symbol) (thread thread))
  #+sb-thread
  (multiple-value-bind (res status) (%set-symbol-value-in-thread symbol thread value)
    (if (eq :ok status)
        (values res t)
        (if errorp
            (error 'symbol-value-in-thread-error
                   :name symbol
                   :thread thread
                   :info (list :write status))
            (values nil nil))))
  #-sb-thread
  (if (boundp symbol)
      (values (setf (symbol-value symbol) value) t)
      (if errorp
          (error 'symbol-value-in-thread-error
                 :name symbol
                 :thread thread
                 :info (list :write :unbound-in-thread))
          (values nil nil))))

;;;; Diagnostic tool

#+sb-devel
(defun dump-thread ()
  (let* ((primobj (sb-vm::primitive-object 'sb-vm::thread))
         (slots (sb-vm::primitive-object-slots primobj))
         (sap (current-thread-sap))
         (thread-obj-len (sb-vm::primitive-object-length primobj))
         (tls-end (sap+ sap (extern-alien "dynamic_values_bytes" (unsigned 32))))
         (names (make-array thread-obj-len :initial-element "")))
    (loop for slot across slots
          do
          (setf (aref names (sb-vm::slot-offset slot)) (sb-vm::slot-name slot)))
    (flet ((safely-read (sap offset &aux (bits (sap-ref-word sap offset)))
             (cond ((eql bits sb-vm:no-tls-value-marker) :no-tls-value)
                   ((eql (logand bits sb-vm:widetag-mask) sb-vm:unbound-marker-widetag) :unbound)
                   (t (sap-ref-lispobj sap offset))))
           (indirection-cell-p (tlsindex)
             (let ((word (sap-ref-word sap tlsindex)))
               (cond ((and (= (logand word sb-vm:lowtag-mask) sb-vm:list-pointer-lowtag)
                           (>= word (sap-int sap))
                           (< word (sap-int tls-end)))
                      :tls)
                     ((and (= (logand word sb-vm:lowtag-mask) sb-vm:other-pointer-lowtag)
                           (/= word sb-ext:most-positive-word))
                      :global))))
           (show (sym val)
             (let ((*print-right-margin* 128)
                   (*print-lines* 4))
               (format t " ~3d ~30a : ~s~%"
                       #+sb-thread (ash sym (- sb-vm:word-shift))
                       #-sb-thread 0
                       #+sb-thread (sb-vm:symbol-from-tls-index sym)
                       #-sb-thread sym
                       val))))
      (format t "~&TLS: (base=~x)~%" (sap-int sap))
      (loop for tlsindex from sb-vm:n-word-bytes below
            #+sb-thread (ash sb-vm::*free-tls-index* sb-vm:n-fixnum-tag-bits)
            #-sb-thread (ash thread-obj-len sb-vm:word-shift)
            by sb-vm:n-word-bytes
            do
           (let* ((n (ash tlsindex (- sb-vm:word-shift)))
                  (thread-slot-name
                   (if (< tlsindex (ash thread-obj-len sb-vm:word-shift))
                       (aref names n))))
             (acond ((and thread-slot-name (neq thread-slot-name 'sb-vm::lisp-thread))
                     (format t " ~3d ~30a : #x~x~%" n
                             thread-slot-name (sap-ref-word sap tlsindex)))
                    ((and (evenp (ash tlsindex (- sb-vm:word-shift)))
                          (>= (ash tlsindex (- sb-vm:word-shift)) 75) ; HACK HACK HACK
                          (indirection-cell-p tlsindex))
                     (format t " ~3d indirect -> ~S ~x~%" n it (sap-ref-word sap tlsindex)))
                    (t
                     (let ((val (safely-read sap tlsindex)))
                       (unless (eq val :no-tls-value)
                         (show tlsindex val)))))))
      (let ((from (descriptor-sap sb-vm:*binding-stack-start*))
            (to (binding-stack-pointer-sap)))
        (format t "~%Binding stack: (depth ~d)~%"
                (/ (sap- to from) (* sb-vm:binding-size sb-vm:n-word-bytes)))
        (loop
          (when (sap>= from to) (return))
          (let ((val (safely-read from 0))
                (sym #+sb-thread (sap-ref-word from sb-vm:n-word-bytes) ; a TLS index
                     #-sb-thread (sap-ref-lispobj from sb-vm:n-word-bytes)))
            (show sym val))
          (setq from (sap+ from (* sb-vm:binding-size sb-vm:n-word-bytes))))))))

(defun allocator-histogram (&optional (thread *current-thread*))
  (if (eq thread :all)
      (labels ((vector-sum (a b)
                 (let ((result (make-array (length a) :element-type 'fixnum)))
                   (dotimes (i (length result) result)
                     (setf (aref result i) (+ (aref a i) (aref b i))))))
               (sum (a b)
                 (list (vector-sum (first a) (first b)) ; bin counts
                       (vector-sum (second a) (second b)) ; nbytes in large bins
                       (+ (third a) (third b)) ; unboxed total
                       (+ (fourth a) (fourth b))))) ; boxed total
        ;; can get a NIL if a thread exited by the time we got to asking for its data
        (reduce #'sum (delete nil
                              (mapcar 'allocator-histogram (%list-all-threads)))))
      ;; Save a snapshot so that consing in SUBSEQ does not affect the output
      (let ((a (make-array alloc-histogram-words :element-type 'fixnum))
            (unboxed (thread-tot-bytes-alloc-unboxed thread))
            (boxed (thread-tot-bytes-alloc-boxed thread)))
        (declare (dynamic-extent a))
        (awhen (thread-alloc-histogram thread) (replace a it))
        (list (subseq a 0 (+ n-histogram-bins-small n-histogram-bins-large))
              (subseq a (+ n-histogram-bins-small n-histogram-bins-large))
              unboxed
              boxed))))

(defun reset-allocator-histogram (&optional (thread *current-thread*))
  (cond ((eq thread :all)
         (mapc #'reset-allocator-histogram (%list-all-threads)))
        (t
         (awhen (thread-alloc-histogram thread) (fill it 0))
         (setf (thread-tot-bytes-alloc-boxed thread) 0
               (thread-tot-bytes-alloc-unboxed thread) 0))))

(defun print-allocator-histogram (&optional (thread-or-values *current-thread*))
  (destructuring-bind (counts large-allocated tot-bytes-unboxed tot-bytes-boxed)
      (if (listp thread-or-values)
          thread-or-values ; histogram was already gathered, just print it
          (allocator-histogram thread-or-values))
    (let* ((tot-bins (length counts))
           (tot-objects (reduce #'+ counts))
           (bin-label (make-array tot-bins))
           (bin-nbytes (make-array tot-bins))
           (cumulative 0))
      (dotimes (i n-histogram-bins-small)
        (setf (aref bin-label i) (* (1+ i) sb-vm:cons-size sb-vm:n-word-bytes)
              (aref bin-nbytes i) (* (aref counts i) (aref bin-label i))))
      (dotimes (i n-histogram-bins-small)
        (let ((bin-index (+ n-histogram-bins-small i))
              (size-max (ash 1 (+ i first-large-histogram-bin-log2size)))
              (allocated (aref large-allocated i)))
          (setf (aref bin-label bin-index)
                (if (< size-max 1048576)
                    (format nil "< ~d" size-max)
                    (format nil "< 2^~d" (1- (integer-length size-max))))
                (aref bin-nbytes bin-index) allocated)))
      (format t "~& Bin      Size     Allocated     Count    Cum%~%")
      (dotimes (i tot-bins)
        (let ((count (aref counts i)))
          (incf cumulative count)
          (format t "~& ~2d ~10@a ~13d ~9d ~7,2,2f~%"
                  i
                  (aref bin-label i)
                  (aref bin-nbytes i)
                  count
                  (when (plusp tot-objects) (/ cumulative tot-objects)))))
      (let ((tot-bytes (+ tot-bytes-unboxed tot-bytes-boxed)))
        (format t "~& Tot ~23d ~9d~%" tot-bytes tot-objects)
        (when (plusp tot-bytes)
          (format t "; ~D unboxed + ~D boxed bytes (~,1,2F% + ~,1,2F%)~%"
                  tot-bytes-unboxed tot-bytes-boxed
                  (/ tot-bytes-unboxed tot-bytes)
                  (/ tot-bytes-boxed tot-bytes)))))))

(defun show-thread-tlabs (&optional (thread *current-thread*) (stream *standard-output*))
  (declare (type (or (eql :all) thread) thread))
  (when (eq thread :all)
    (return-from show-thread-tlabs
      (avltree-filter
       (lambda (node &aux (thread (avlnode-data node)))
         (write-string "Thr ")
         (sb-impl::%output-integer-in-base (thread-primitive-thread thread) 16 stream)
         (show-thread-tlabs thread stream)
         (awhen (thread-name thread) (write-string it))
         (terpri)
         nil)
       *all-threads*)))
  (flet ((show (label slot)
           (write-string label stream)
           (loop for i from slot repeat 3
                 do (let ((val (sap-int (sb-vm::current-thread-offset-sap i))))
                      (when (> i slot) (write-char #\space stream))
                      (sb-impl::%output-integer-in-base val 16 stream)))
           (write-char #\) stream)))
    (show " usr=(mix=(" sb-vm::thread-mixed-tlab-slot)
    (show " cons=(" sb-vm::thread-cons-tlab-slot)
    (show ") sys=((" sb-vm::thread-sys-mixed-tlab-slot)
    (show " (" sb-vm::thread-cons-tlab-slot)
    (write-string ") "))
  (values))

(!dont-shake '(get-spinlock
               release-spinlock
               spinlock
               make-spinlock
               with-spinlock
               with-recursive-spinlock
               spinlock-name)
             :semi-public)

(!dont-shake '(%thread-local-references
               with-tls-lock
               ;; For the stray contrib/sb-sprof/stack-profiler.lisp
               current-thread-sap)
             :contrib)

(!dont-shake '(avltree-list
               avl-find>=
               avl-find<=
               %thread-local-references
               %thread-from-tid
               with-session-lock
               allocator-histogram
               reset-allocator-histogram
               print-allocator-histogram
               futex-wake)
             :test)
