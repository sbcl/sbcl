
#+(or (not immobile-space) gc-stress) (invoke-restart 'run-tests::skip-file)

;;; If an instance was allocated but its layout not stored yet
;;; it could crash
(defun alloc-layoutless-instances ()
  (list (sb-vm::alloc-immobile-fixedobj
         6 (logior (ash 5 sb-vm:instance-length-shift) sb-vm:instance-widetag))))
(compile 'alloc-layoutless-instances)
;;; the first GC should WP some pages but might not crash
(dotimes (i 1000 (gc)) (alloc-layoutless-instances))
;;; the second one was more likely to crash
(dotimes (i 1000 (gc)) (alloc-layoutless-instances))

(defun compile-to-text-space ()
  (let ((sb-c::*compile-to-memory-space* :immobile))
    (compile nil `(lambda (x) (list x ,(random 100))))))

;;; ROOM walked the text space without the allocator's lock
(with-test (:name (room :compile-in-other-threads)
            :skipped-on (or (not :sb-thread) (not :immobile-code)))
  (let* ((stop nil)
         (threads (loop repeat 3
                        collect (sb-thread:make-thread
                                 (lambda () (loop until stop do (compile-to-text-space)))))))
    (unwind-protect
         (let ((*standard-output* (make-broadcast-stream)))
           (loop repeat 2000 do (room nil)))
      (setq stop t)
      (mapc #'sb-thread:join-thread threads))))

;;; The walk held the lock with GC enabled. This hung, because the other thread
;;; waits for the lock with GC inhibited.
(with-test (:name (sb-vm:map-allocated-objects :gc-while-other-thread-allocates-code)
            :skipped-on (or (not :sb-thread) (not :immobile-code)))
  (let* ((sem (sb-thread:make-semaphore))
         (thread (sb-thread:make-thread
                  (lambda ()
                    (sb-thread:wait-on-semaphore sem)
                    (compile-to-text-space))))
         (done nil))
    (sb-vm:map-allocated-objects
     (lambda (obj type size)
       (declare (ignore obj size))
       (when (and (not done) (= type sb-vm:code-header-widetag))
         (setq done t)
         (sb-thread:signal-semaphore sem)
         (sleep 0.2) ; let it reach the lock
         (gc)))
     :immobile)
    (assert (functionp (sb-thread:join-thread thread)))))

;;; This test creates a TRYTHIS instance on a page of layouts. It is no longer legal
;;; to set slots of instances of layout pages without going through the GC store barrier.
;;; Therefore define a setter that calls %LAYOUT-SLOT-SET.
;;; And honestly I don't know what this test is actually testing.
(defstruct trythis (%a nil :read-only t))
(defun trythis-a (instance) (trythis-%a instance))
(defun (setf trythis-a) (newval instance)
  (sb-kernel:%layout-slot-set (the trythis instance) 0 newval))

;;; Assign a bitmap that is not the special case for "all tagged"
;;; but does correctly indicate 1 tagged slot.
(let* ((l (sb-kernel:find-layout 'trythis))
       (slot (1- (sb-kernel:%instance-length l))))
  (assert (eql (sb-kernel:%raw-instance-ref/signed-word l slot)
               sb-kernel:+layout-all-tagged+))
  #+compact-instance-header (sb-kernel:%raw-instance-set/word l slot #b01)
  #-compact-instance-header (sb-kernel:%raw-instance-set/word l slot #b10))

(defun ll-alloc ()
  ;; This must be in its own function because the vop preserves no registers
  ;; when calling to C.
  (sb-vm::alloc-immobile-fixedobj 8 (logior (ash 7 sb-vm:instance-length-shift)
                                            sb-vm:instance-widetag)))
(compile 'll-alloc) ; low level allocator
(defun make ()
  (let ((inst (ll-alloc)))
    (setf (sb-kernel:%instance-layout (truly-the trythis inst))
          (sb-kernel:find-layout 'trythis))
    (setf (trythis-a inst) (copy-seq "Hello"))
    inst))

(setf (extern-alien "verify_gens" char) 0)
(compile 'make)
(defglobal things (loop repeat 5 collect (make)))
;;; promote THINGS to gen 1 so that we can make them
;;; point to something younger.
(gc :gen 1)
(assert (eql (sb-kernel:generation-of (car things)) 1))
(setf (trythis-a (car things)) "wat")

;;; This next GC doesn't incur a bug (though that's maybe surprising),
;;; but the final one would if this one leaves a page protection bit
;;; in a wrong state such that an old->young pointer is missed next time.
(gc :gen 2)
(print things)
(setf (trythis-a (car things)) "anewstring")
(gc)
