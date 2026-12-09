;;;; Tests for bulk list copying (COPY-LIST, LIST-COPY-SEQ, APPEND2,
;;;; APPEND-LISTS) across cons-TLAB boundaries.

#-(and sb-thread (or arm64 x86-64)) (invoke-restart 'run-tests::skip-file)

(defconstant +cons-bytes+ (* sb-vm:cons-size sb-vm:n-word-bytes))

(defun tlab-free (slot)
  (sb-sys:sap-int (sb-vm::current-thread-offset-sap slot)))

(defun tlab-remaining (slot)
  (- (sb-sys:sap-int (sb-vm::current-thread-offset-sap (1+ slot)))
     (sb-sys:sap-int (sb-vm::current-thread-offset-sap slot))))

(defun cons-address (cell)
  (- (sb-kernel:get-lisp-obj-address cell) sb-vm:list-pointer-lowtag))

(defun verify-fresh-copy (orig copy &optional (expected-tail nil tail-p))
  (loop with o = orig with c = copy
        do (when (atom o)
             (assert (eql c (if tail-p expected-tail o)))
             (return))
           (assert (and (consp c) (not (eq o c)) (eql (car o) (car c))))
           (setf o (cdr o) c (cdr c))))

(defun make-dotted-list (n tail)
  (let ((res tail))
    (dotimes (i n res) (push (- n i 1) res))))

(defun align-cons-tlab (rem-conses)
  (let ((slot sb-vm::thread-cons-tlab-slot)
        (rem-bytes (* rem-conses +cons-bytes+))
        (keep nil))
    (loop while (< (tlab-remaining slot) rem-bytes)
          do (loop while (> (tlab-remaining slot) 0) do (push 0 keep))
             (push 0 keep))
    (loop while (> (tlab-remaining slot) rem-bytes) do (push 0 keep))
    (assert (= (tlab-remaining slot) rem-bytes))
    keep))

(defun call-aligned (rem-conses fn arg1 &optional (arg2 nil arg2-p))
  ;; Compiled so :sb-fasteval doesn't cons between ALIGN-CONS-TLAB and FN.
  (let ((keep (align-cons-tlab rem-conses)))
    (values (if arg2-p (funcall fn arg1 arg2) (funcall fn arg1))
            keep)))

(mapc #'compile '(tlab-free tlab-remaining align-cons-tlab call-aligned))

(with-test (:name :copy-list-tlab-crossings)
  (let* ((input (loop for i below 20 collect i))
         (dotted (make-dotted-list 20 :dot))
         (multi (loop for i below (+ 10 (truncate sb-vm:gencgc-page-bytes +cons-bytes+) 10)
                      collect i))
         (tail1 (list 'a 'b))
         (tail2 (list 'x 'y))
         (fn-copy-list (compile nil '(lambda (x) (declare (notinline copy-list)) (copy-list x))))
         (fn-copy-seq  (compile nil '(lambda (x) (declare (notinline copy-seq)) (copy-seq x))))
         (fn-append2   (compile nil '(lambda (x y) (append x y)))))
    (dolist (rem '(0 1 10))
      (verify-fresh-copy input  (call-aligned rem fn-copy-list input))
      (verify-fresh-copy dotted (call-aligned rem fn-copy-list dotted))
      (verify-fresh-copy input  (call-aligned rem fn-copy-seq input))
      (verify-fresh-copy input  (call-aligned rem fn-append2 input tail1) tail1)
      (verify-fresh-copy input  (call-aligned rem fn-append2 input :tail) :tail)
      (verify-fresh-copy multi  (call-aligned rem fn-copy-list multi))
      (verify-fresh-copy multi  (call-aligned rem fn-copy-seq multi))
      (verify-fresh-copy multi  (call-aligned rem fn-append2 multi tail2) tail2)
      (assert-error (call-aligned rem fn-copy-seq dotted) type-error)
      (assert-error (call-aligned rem fn-append2 dotted tail1) type-error))))

(defun verify-append (copies final result)
  (let ((c result))
    (dolist (orig copies)
      (loop for o on orig
            do (assert (and (consp c) (not (eq o c)) (eql (car o) (car c))))
               (setf c (cdr c))))
    (assert (eql c final))))

(with-test (:name :append-lists-tlab-crossings)
  (let* ((a (loop for i below 20 collect i))
         (b (loop for i from 100 below 120 collect i))
         (dotted (make-dotted-list 20 :dot))
         (multi-len (+ 10 (truncate sb-vm:gencgc-page-bytes +cons-bytes+) 10))
         (multi1 (loop for i below multi-len collect i))
         (multi2 (loop for i below multi-len collect (- i)))
         (dotted-multi (make-dotted-list multi-len :dot))
         (tail1 (list 'a 'b))
         (tail2 (list 'x 'y))
         (fn-apply (compile nil '(lambda (xs) (apply #'append xs))))
         (xs-ab (list a nil b tail1))
         (xs-ab-atom (list a nil b :tail))
         (xs-nils (list nil nil nil tail1))
         (xs-multi (list multi1 nil multi2 tail2))
         (xs-dotted (list a dotted tail1))
         (xs-dotted-multi (list a dotted-multi tail1))
         (xs-bad-atom (list a 42 tail1)))
    (dolist (rem '(0 1 10))
      (verify-append (list a b) tail1 (call-aligned rem fn-apply xs-ab))
      (verify-append (list a b) :tail (call-aligned rem fn-apply xs-ab-atom))
      (verify-append nil tail1 (call-aligned rem fn-apply xs-nils))
      (verify-append (list multi1 multi2) tail2 (call-aligned rem fn-apply xs-multi))
      (assert-error (call-aligned rem fn-apply xs-dotted) type-error)
      (assert-error (call-aligned rem fn-apply xs-dotted-multi) type-error)
      (assert-error (call-aligned rem fn-apply xs-bad-atom) type-error))))

;;; Deterministically trigger gencgc.c's discontiguous cons-TLAB refill:
;;; plant a closed gen-0 cons page P (above user cons-tlab Q) with 1 cons free
;;; via sys-cons-tlab, fill Q completely, then COPY-LIST. FALLBACK closes Q
;;; (resetting alloc_start_pages[CONS] to Q), grabs the last cons of P, and
;;; immediately refills cons-tlab onto a discontiguous page R (> S > P).
#+(and gencgc system-tlabs)
(progn
  (defun fill-sys-leave-one-above (min-addr)
    (declare (sb-c::tlab :system))
    (let ((slot sb-vm::thread-sys-cons-tlab-slot)
          (keep (cons :start-p nil)))
      (loop while (<= (tlab-free slot) min-addr) do (push :adv keep))
      (loop while (> (tlab-remaining slot) +cons-bytes+) do (push :fill-p keep))
      (let ((free-p (tlab-free slot)))
        ;; 2-cons alloc closes P with 1 cons free and opens S > P.
        (push (list free-p keep) keep)
        (values free-p keep))))

  (defun copy-list-discontiguous (input)
    (declare (notinline copy-list))
    (let ((slot sb-vm::thread-cons-tlab-slot))
      (sb-ext:gc :full t)
      (let* ((keep (cons :start-q nil))
             (q0 (tlab-free slot)))
        (multiple-value-bind (free-p keep-p) (fill-sys-leave-one-above q0)
          (push keep-p keep)
          (loop while (> (tlab-remaining slot) 0) do (push :fill-q keep))
          (values (copy-list input) free-p keep)))))

  (mapc #'compile '(fill-sys-leave-one-above copy-list-discontiguous))

  (with-test (:name :copy-list-discontiguous-refill)
    (dolist (input (list (loop for i below 20 collect i)
                         (make-dotted-list 20 :end)))
      (multiple-value-bind (copied free-p keep) (copy-list-discontiguous input)
        (declare (ignore keep))
        (let ((a0 (cons-address copied))
              (a1 (cons-address (cdr copied)))
              (a2 (cons-address (cddr copied))))
          (assert (= a0 free-p))
          (assert (> (abs (- a1 a0)) sb-vm:gencgc-page-bytes))
          (assert (= (- a2 a1) +cons-bytes+))
          (verify-fresh-copy input copied))))))
