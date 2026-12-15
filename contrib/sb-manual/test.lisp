;;;; Test that everything is documented in public packages

;;; SB-MANUAL::%ARGLIST is not defined without sb-doc.
#-sb-doc
(sb-ext:exit :code 104)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (require 'sb-manual))

(in-package :sb-manual)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (load-all-contribs))

(defun sb-introspect-type-to-locative (type)
  (case type
    ((:macro) (dummy 'macro))
    ((:constant) (dummy 'constant))
    ((:symbol-macro) (dummy 'symbol-macro))
    (t
     (let ((sym (find-symbol (symbol-name type) :cl)))
       (assert sym () "Unexpected sb-introspect definition type ~S." type)
       sym))))

(defun sort-xrefs (xrefs)
  (flet ((xref< (xref-1 xref-2)
           (string< (format nil "~S ~S" (xref-name xref-1)
                            (xref-locative xref-1))
                    (format nil "~S ~S" (xref-name xref-2)
                            (xref-locative xref-2)))))
    (sort (copy-seq xrefs) #'xref<)))

(defun downcast (xref)
  (if (and (eq (xref-locative-type xref) 'variable)
           (lazy-doc-name-p (xref-name xref)))
      ;; KLUDGE: There are also CONCEPTs, but we ignore both when
      ;; checking for missing documentation.
      (xref (xref-name xref) 'section)
      xref))

(defun list-accessors (generic-function)
  (let ((arglist (%arglist (xref generic-function 'generic-function))))
    (when (and (= (length arglist) 1)
               (member (first arglist) '(condition sb-pcl::object)))
      (let ((defsrcs (sb-introspect:find-definition-sources-by-name
                      generic-function :method))
            (writer-name `(setf ,generic-function))
            (results ()))
        (dolist (defsrc defsrcs results)
          (let ((desc (sb-introspect::definition-source-description defsrc)))
            (when (and (= (length desc) 1)
                       (symbolp (first desc)))
              (let ((class-name (first desc)))
                (dolist (slot-def (sb-mop:class-direct-slots
                                   (find-class class-name)))
                  (let ((readerp (find generic-function
                                       (sb-mop:slot-definition-readers
                                        slot-def)))
                        (writerp (find writer-name
                                       (sb-mop:slot-definition-writers
                                        slot-def)
                                       :test #'equal)))
                    (cond ((and readerp writerp)
                           (push (xref generic-function
                                       `(accessor ,class-name))
                                 results))
                          (readerp
                           (push (xref generic-function
                                       `(reader ,class-name))
                                 results)))))))))))))

(defun alien-type-defsrc-to-xref (name defsrc)
  (let ((desc (sb-introspect:definition-source-description defsrc)))
    (cond ((equal desc '())
           (xref name (dummy 'foreign-type)))
          ((equal desc '(sb-alien:struct))
           (xref name `(,(dummy 'foreign-type) :struct)))
          ((equal desc '(sb-alien:union))
           (xref name `(,(dummy 'foreign-type) :union)))
          ((equal desc '(sb-alien:enum))
           (xref name `(,(dummy 'foreign-type) :enum)))
          (t
           (assert nil () "Unexpected alien type description ~S." desc)))))

(defun dref-apropos* (package)
  ;; This function reimplements
  #+nil
  (dref:dref-apropos nil :package package :external-only t
                     :dtype '(not (or method dref:unknown compiler-macro
                                   (and setf (not dref:structure-accessor)))))
  (let ((drefs ()))
    (do-external-symbols (sym package)
      ;; We don't document :COMPILER-MACRO, :METHOD, :PACKAGE,
      ;; :ALIEN-CALLBACK, :SETF-EXPANDER, (we usually say
      ;; "SETFable" elsewhere), and the internal definition types.
      (dolist (type '(:alien-type :class :condition :constant :function
                      :generic-function :macro :method-combination :structure
                      :symbol-macro :type :variable))
        (let ((defsrcs (sb-introspect:find-definition-sources-by-name
                        sym type)))
          (when (and defsrcs
                     ;; For primitive types, F-D-S-B-N breaks its
                     ;; contract and finds the :TYPE even if there is
                     ;; a :CLASS.
                     (or (not (eq type :type))
                         (null (sb-introspect:find-definition-sources-by-name
                                sym :class))))
            (let ((to-add
                    (if (eq type :alien-type)
                        (loop for defsrc in defsrcs
                              collect (alien-type-defsrc-to-xref sym defsrc))
                        (list (xref sym
                                    (sb-introspect-type-to-locative type))))))
              (when (and (eq type :generic-function)
                         (null (documentation sym 'function)))
                ;; KLUDGE: Currently, we don't have DEFMETHODs to
                ;; document, but there are lots of :READERs (e.g.
                ;; for conditions). If there are any readers, then
                ;; we assume that the generic function was created
                ;; implicitly and drop it in favor of them.
                (let ((accessor-drefs (list-accessors sym)))
                  (when accessor-drefs
                    (setq to-add accessor-drefs))))
              (dolist (dref to-add)
                (push dref drefs))))))
      ;; For SB-INTROSPECT:FIND-DEFINITION-SOURCES-BY-NAME,
      ;; :DECLARATION means a declaration instance (e.g. (DECLAIM
      ;; SPECIAL *X*)). We are only interested in declaration types
      ;; (e.g. (DECLAIM DECLARATION MY-DECL)).
      (when (sb-int:info :declaration :known sym)
        (push (xref sym 'declaration) drefs)))
    ;; Downcast VARIABLE -> SECTION
    (sort-xrefs (mapcar #'downcast drefs))))

(defun undocumentedp (dref)
  (let ((name (xref-name dref))
        (home-section (home-section dref)))
    (cond (home-section
           (values nil (format nil "in ~S" (section-name home-section))))
          ((case (xref-locative-type dref)
             ((function generic-function macro)
              (sb-int:info :function :deprecated name))
             ((constant variable)
              (sb-int:info :variable :deprecated name))
             ((type class structure)
              (sb-int:info :type :deprecated name)))
           (values nil "deprecated"))
          (t
           t))))

(defun list-undocumented-in-package (package)
  (loop for dref in (dref-apropos* package)
        when (undocumentedp dref)
          collect dref))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun when-package/reader (package-name)
    (if (find-package package-name)
        '(and)
        '(or))))

(defun sb-posix-constants ()
  (let ((*package* (find-package :sb-posix)))
    (with-open-file (s (merge-pathnames
                        "../sb-posix/constants.lisp"
                        (load-time-value (or *load-pathname*
                                             *compile-file-pathname*))))
      (read s)
      (read s))))

(defparameter *sb-posix-groveled-names*
  (mapcar #'second (sb-posix-constants)))

(defun sb-posix-groveled-xref-p (xref)
  (find (xref-name xref) *sb-posix-groveled-names*))

;;; Public packages and documentation statuses
;;;
;;; Format: (PACKAGE-NAME &KEY UNDOCUMENTED NOT-NEEDED MISSING)
;;;
;;; - :UNDOCUMENTED: boolean indicating that the whole package is
;;;   undocumented or a predicate function of a single reference argument.
;;;
;;; - :NOT-NEEDED: references to definitions that need not be
;;;   documented. For example, SB-ALIEN exports CL:*, but (* FUNCTION)
;;;   and (* VARIABLE) are not to be documented in the manual.
;;;
;;; - :MISSING: references to definitions that currently aren't but
;;;   should be in the user manual.
;;;
;;; - References are of the form (NAME LOCATIVE) (e.g. (PRINT
;;;   FUNCTION)).
;;;
;;;   In :NOT-NEEDED and :MISSING, if the NAME of a reference is a
;;;   string, the effective name will be READ from it. If READ fails,
;;;   then the references will be silently dropped from the list. You
;;;   may use this feature instead of a reader conditional, if the
;;;   package or the export may not exist on all SBCL configurations.
;;;
;;; If you're about to add to these lists, consider whether an
;;; undocumented new export in a public package is the way to go. It
;;; likely isn't.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *public-packages*
    '((sb-debug
       :missing
       ((sb-debug:*debug-condition* variable)
        (sb-debug:*debug-help-string* variable)
        (sb-debug:*debug-readtable* variable)
        (sb-debug:*flush-debug-errors* variable)
        (sb-debug:*in-the-debugger* variable)
        (sb-debug:*stack-top-hint* variable)
        (sb-debug:backtrace function)
        (sb-debug:backtrace-as-list function)
        (sb-debug:frame-has-debug-tag-p function)
        (sb-debug:internal-debug function)
        (sb-debug:unwind-to-frame-and-call function)))
      (sb-ext
       :missing
       (#+sb-simd-pack-256
        (sb-ext:%make-simd-pack-256-double function)
        #+sb-simd-pack-256
        (sb-ext:%make-simd-pack-256-single function)
        #+sb-simd-pack-256
        (sb-ext:%make-simd-pack-256-ub32 function)
        #+sb-simd-pack-256
        (sb-ext:%make-simd-pack-256-ub64 function)
        #+sb-simd-pack-512
        (sb-ext:%make-simd-pack-512-double function)
        #+sb-simd-pack-512
        (sb-ext:%make-simd-pack-512-mask function)
        #+sb-simd-pack-512
        (sb-ext:%make-simd-pack-512-single function)
        #+sb-simd-pack-512
        (sb-ext:%make-simd-pack-512-ub32 function)
        #+sb-simd-pack-512
        (sb-ext:%make-simd-pack-512-ub64 function)
        #+sb-simd-pack
        (sb-ext:%make-simd-pack-double function)
        #+sb-simd-pack
        (sb-ext:%make-simd-pack-single function)
        #+sb-simd-pack
        (sb-ext:%make-simd-pack-ub32 function)
        #+sb-simd-pack
        (sb-ext:%make-simd-pack-ub64 function)
        (sb-ext:*disassemble-annotate* variable)
        (sb-ext:*exit-timeout* variable)
        (sb-ext:*forcibly-terminate-threads-on-exit* variable)
        (sb-ext:*inspected* variable)
        (sb-ext:*print-circle-not-shared* variable)
        (sb-ext:*print-vector-length* variable)
        (sb-ext:*runtime-pathname* variable)
        (sb-ext:*stepper-hook* variable)
        (sb-ext:*suppress-print-errors* variable)
        (sb-ext:call-with-timing function)
        (sb-ext:decimal-with-grouped-digits-width function)
        (sb-ext:define-load-time-global macro)
        (sb-ext:defined-type-name-p function)
        (sb-ext:eval-tlf function)
        (sb-ext:fold-identical-code function)
        (sb-ext:heap-allocated-p function)
        (sb-ext:interactive-eval function)
        (sb-ext:most-positive-word constant)
        (sb-ext:primitive-object-size function)
        (sb-ext:print-symbol-with-prefix function)
        (sb-ext:print-unreadably function)
        (sb-ext:readtable-base-char-preference function)
        (sb-ext:set-macro-policy function)
        #+sb-simd-pack
        (sb-ext:simd-pack class)
        #+sb-simd-pack-256
        (sb-ext:simd-pack-256 class)
        #+sb-simd-pack-256
        (sb-ext:simd-pack-256-p function)
        #+sb-simd-pack-512
        (sb-ext:simd-pack-512 class)
        #+sb-simd-pack-512
        (sb-ext:simd-pack-512-mask class)
        #+sb-simd-pack-512
        (sb-ext:simd-pack-512-mask-p function)
        #+sb-simd-pack-512
        (sb-ext:simd-pack-512-p function)
        #+sb-simd-pack
        (sb-ext:simd-pack-p function)
        (sb-ext:signed-word type)
        (sb-ext:spin-loop-hint function)
        (sb-ext:stack-allocated-p function)
        (sb-ext:step-condition condition)
        (sb-ext:step-condition-args function)
        (sb-ext:step-condition-form function)
        (sb-ext:step-condition-result function)
        (sb-ext:step-continue function)
        (sb-ext:step-finished-condition condition)
        (sb-ext:step-form-condition condition)
        (sb-ext:step-into function)
        (sb-ext:step-next function)
        (sb-ext:step-values-condition condition)
        (sb-ext:symbol-global-value function)
        (sb-ext:typexpand function)
        (sb-ext:typexpand-1 function)
        (sb-ext:typexpand-all function)
        (sb-ext:utf8-decode-from-octets function)
        (sb-ext:utf8-decode-from-sap function)
        (sb-ext:valid-type-specifier-p function)
        (sb-ext:with-current-source-form macro)
        (sb-ext:word type)))
      (sb-alien
       :not-needed
       (;; These are symbols in the CL package that we use as e.g.
        ;; foreign type specifiers. Obviously, we don't want to
        ;; document their normal meaning.
        (* function)
        (* variable)
        (array class)
        (boolean type)
        (char function)
        (double-float class)
        (float class)
        (float function)
        (integer class)
        (long-float type)
        (single-float class)
        (union function)
        (values function)
        (function class)
        ;; Similar to above
        (sb-ext:word type)
        (sb-ext:signed-word type)
        ;; Exposed because of (SB-ALIEN:CAST MACRO). Should be
        ;; renamed.
        (sb-alien:cast structure)
        ;; Exposed because of SB-ALIEN:SLOT function). Should be
        ;; renamed.
        (sb-alien:slot class)
        ;; Exposed due to the foreign type specifier SB-ALIEN:STRUCT.
        ;; Should be renamed.
        (sb-alien:struct class)
        ;; FIXME: Shouldn't be exposed (see SB-ALIEN::*VALUES-TYPE-OKAY*).
        (values foreign-type)
        ;; Exposed via SB-ALIEN:ALIEN-TYPE
        (sb-alien-internals:alien-type structure))
       :missing
       ((sb-alien:ensure-kcfi-callable function)))
      (sb-sequence)
      (sb-profile)
      #+(and x86-64 sb-thread)
      (sb-aprof
       :missing
       ((sb-aprof:aprof-reset function)
        (sb-aprof:aprof-run function)
        (sb-aprof:aprof-show function)
        (sb-aprof:aprof-start function)
        (sb-aprof:aprof-stop function)
        (sb-aprof:patch-all-code function)))
      (sb-thread)
      (sb-unicode)
      (sb-gray)
      ;; Entirely undocumented. Maybe we need not document all definitions,
      ;; only the idiosyncrasies and departures from AMOP.
      (sb-mop
       :not-needed
       ((add-method generic-function)
        (allocate-instance generic-function)
        (built-in-class class)
        (class class)
        (class-name generic-function)
        (compute-applicable-methods generic-function)
        (ensure-generic-function function)
        (function class)
        (generic-function class)
        (make-instance generic-function)
        (method class)
        (method-combination class)
        (method-qualifiers generic-function)
        (remove-method generic-function)
        (standard-class class)
        (standard-generic-function class)
        (standard-method class)
        (standard-object class)
        (t class)
        (t constant))
       :missing
       ((sb-mop:accessor-method-slot-definition generic-function)
        (sb-mop:add-dependent generic-function)
        (sb-mop:add-direct-method generic-function)
        (sb-mop:add-direct-subclass generic-function)
        (sb-mop:class-default-initargs generic-function)
        (sb-mop:class-direct-default-initargs generic-function)
        (sb-mop:class-direct-slots generic-function)
        (sb-mop:class-direct-subclasses generic-function)
        (sb-mop:class-direct-superclasses generic-function)
        (sb-mop:class-finalized-p generic-function)
        (sb-mop:class-precedence-list generic-function)
        (sb-mop:class-prototype generic-function)
        (sb-mop:class-slots generic-function)
        (sb-mop:compute-applicable-methods-using-classes generic-function)
        (sb-mop:compute-class-precedence-list generic-function)
        (sb-mop:compute-default-initargs generic-function)
        (sb-mop:compute-discriminating-function generic-function)
        (sb-mop:compute-effective-method generic-function)
        (sb-mop:compute-effective-slot-definition generic-function)
        (sb-mop:compute-slots generic-function)
        (sb-mop:direct-slot-definition class)
        (sb-mop:direct-slot-definition-class generic-function)
        (sb-mop:effective-slot-definition class)
        (sb-mop:effective-slot-definition-class generic-function)
        (sb-mop:ensure-class function)
        (sb-mop:ensure-class-using-class generic-function)
        (sb-mop:ensure-generic-function-using-class generic-function)
        (sb-mop:eql-specializer class)
        (sb-mop:eql-specializer-object generic-function)
        (sb-mop:extract-lambda-list function)
        (sb-mop:extract-specializer-names function)
        (sb-mop:finalize-inheritance generic-function)
        (sb-mop:find-method-combination generic-function)
        (sb-mop:forward-referenced-class class)
        (sb-mop:funcallable-standard-class class)
        (sb-mop:funcallable-standard-instance-access function)
        (sb-mop:funcallable-standard-object class)
        (sb-mop:generic-function-argument-precedence-order generic-function)
        (sb-mop:generic-function-declarations generic-function)
        (sb-mop:generic-function-lambda-list generic-function)
        (sb-mop:generic-function-method-class generic-function)
        (sb-mop:generic-function-method-combination generic-function)
        (sb-mop:generic-function-methods generic-function)
        (sb-mop:generic-function-name generic-function)
        (sb-mop:intern-eql-specializer function)
        (sb-mop:make-method-lambda generic-function)
        (sb-mop:map-dependents generic-function)
        (sb-mop:metaobject class)
        (sb-mop:method-function generic-function)
        (sb-mop:method-generic-function generic-function)
        (sb-mop:method-lambda-list generic-function)
        (sb-mop:method-specializers generic-function)
        (sb-mop:reader-method-class generic-function)
        (sb-mop:remove-dependent generic-function)
        (sb-mop:remove-direct-method generic-function)
        (sb-mop:remove-direct-subclass generic-function)
        (sb-mop:set-funcallable-instance-function function)
        (sb-mop:slot-boundp-using-class generic-function)
        (sb-mop:slot-definition class)
        (sb-mop:slot-definition-allocation generic-function)
        (sb-mop:slot-definition-initargs generic-function)
        (sb-mop:slot-definition-initform generic-function)
        (sb-mop:slot-definition-initfunction generic-function)
        (sb-mop:slot-definition-location generic-function)
        (sb-mop:slot-definition-name generic-function)
        (sb-mop:slot-definition-readers generic-function)
        (sb-mop:slot-definition-type generic-function)
        (sb-mop:slot-definition-writers generic-function)
        (sb-mop:slot-makunbound-using-class generic-function)
        (sb-mop:slot-value-using-class generic-function)
        (sb-mop:specializer class)
        (sb-mop:specializer-direct-generic-functions generic-function)
        (sb-mop:specializer-direct-methods generic-function)
        (sb-mop:standard-accessor-method class)
        (sb-mop:standard-direct-slot-definition class)
        (sb-mop:standard-effective-slot-definition class)
        (sb-mop:standard-instance-access function)
        (sb-mop:standard-reader-method class)
        (sb-mop:standard-slot-definition class)
        (sb-mop:standard-writer-method class)
        (sb-mop:update-dependent generic-function)
        (sb-mop:validate-superclass generic-function)
        (sb-mop:writer-method-class generic-function)))
      ;; This is "semi-public" in exports.lisp. What's that?
      (sb-pcl
       :missing
       ((sb-pcl:+ctor-list-max-size+ constant)
        (sb-pcl:+ctor-table-max-size+ constant)
        (sb-pcl:+slot-unbound+ symbol-macro)
        (sb-pcl:class-not-found-error condition)
        (sb-pcl:compute-cache-index function)
        (sb-pcl:ensure-class-finalized function)
        (sb-pcl:make-method-lambda-using-specializers generic-function)
        (sb-pcl:make-method-specializers-form generic-function)
        (sb-pcl:make-specializer-form-using-class generic-function)
        (sb-pcl:no-primary-method generic-function)
        (sb-pcl:parse-specializer-using-class generic-function)
        (sb-pcl:specializer-name-syntax-error condition)
        (sb-pcl:specializer-name-syntax-error function)
        (sb-pcl:specializer-type-specifier generic-function)
        (sb-pcl:system-class class)
        (sb-pcl:unparse-specializer-using-class generic-function)))
      ;; This is currently too messy a mix of public and private to
      ;; comprehend.
      (sb-sys
       :not-needed
       (;; Dummy global definitions for local macros in
        ;; SB-SYS:WITH-INTERRUPTS
        (sb-sys:with-local-interrupts macro)
        (sb-sys:allow-with-interrupts macro)
        ;; We should deprecate this, but it's used internally.
        (sb-sys:without-gcing macro)
        ;; We should get rid of SERVE-EVENT.
        (sb-sys:*periodic-polling-function* variable)
        (sb-sys:*periodic-polling-period* variable)
        (sb-sys:add-fd-handler function)
        (sb-sys:invalidate-descriptor function)
        (sb-sys:remove-fd-handler function)
        (sb-sys:serve-all-events function)
        (sb-sys:serve-event function)
        (sb-sys:wait-until-fd-usable function)
        (sb-sys:with-fd-handler macro)
        (sb-sys:make-fd-stream function)
        (sb-sys:fd-stream structure)
        (sb-sys:fd-stream-fd function)
        (sb-sys:fd-stream-p function))
       :missing
       ((sb-sys:%standard-char-p function)
        (sb-sys:*allow-with-interrupts* variable)
        (sb-sys:*exit-error-handler* variable)
        (sb-sys:*exit-in-progress* variable)
        (sb-sys:*interrupt-pending* variable)
        (sb-sys:*interrupts-enabled* variable)
        (sb-sys:*linkage-info* variable)
        (sb-sys:*long-site-name* variable)
        (sb-sys:*machine-version* variable)
        (sb-sys:*runtime-dlhandle* variable)
        (sb-sys:*shared-objects* variable)
        (sb-sys:*short-site-name* variable)
        (sb-sys:*stderr* variable)
        (sb-sys:*stdin* variable)
        (sb-sys:*stdout* variable)
        #+sb-safepoint
        (sb-sys:*thruption-pending* variable)
        (sb-sys:*tty* variable)
        (sb-sys:allocate-system-memory function)
        (sb-sys:beep function)
        (sb-sys:breakpoint-error condition)
        (sb-sys:close-shared-objects function)
        (sb-sys:deallocate-system-memory function)
        (sb-sys:dlopen-or-lose function)
        (sb-sys:elapsed-cycles function)
        (sb-sys:exit-code type)
        (sb-sys:extern-alien-name function)
        (sb-sys:find-dynamic-foreign-symbol-address function)
        (sb-sys:find-foreign-symbol-address function)
        (sb-sys:foreign-symbol-address function)
        (sb-sys:foreign-symbol-sap function)
        #+(and win32 x86-64)
        (sb-sys:foreign-heap-corruption condition)
        (sb-sys:get-machine-version function)
        (sb-sys:get-system-info function)
        (sb-sys:in-interruption macro)
        (sb-sys:invoke-interruption function)
        (sb-sys:memmove function)
        (sb-sys:memory-fault-error condition)
        #-win32
        (sb-sys:memory-fault-error function)
        (sb-sys:os-cold-init-or-reinit function)
        (sb-sys:os-context-t foreign-type)
        (sb-sys:os-deinit function)
        (sb-sys:os-exit function)
        (sb-sys:read-cycle-counter function)
        (sb-sys:read-n-bytes function)
        #+win32
        (sb-sys:reinit-internal-real-time function)
        (sb-sys:reopen-shared-objects function)
        (sb-sys:sap-foreign-symbol function)
        (sb-sys:scrub-control-stack function)
        (sb-sys:system-condition condition)
        (sb-sys:system-condition-address function)
        (sb-sys:system-condition-context function)
        (sb-sys:system-internal-run-time function)
        (sb-sys:update-alien-linkage-table function)
        (sb-sys:with-code-pages-pinned macro)))
      ;; Contribs
      #+#.(sb-manual::when-package/reader "SB-ACLREPL")
      (sb-aclrepl)
      #+#.(sb-manual::when-package/reader "SB-BSD-SOCKETS")
      (sb-bsd-sockets
       :missing
       ((sb-bsd-sockets:address-family-not-supported condition)
        (sb-bsd-sockets:address-in-use-error condition)
        (sb-bsd-sockets:bad-file-descriptor-error condition)
        (sb-bsd-sockets:connection-refused-error condition)
        (sb-bsd-sockets:host-ent-address generic-function)
        (sb-bsd-sockets:host-ent-address-type (reader sb-bsd-sockets:host-ent))
        (sb-bsd-sockets:host-ent-addresses (reader sb-bsd-sockets:host-ent))
        (sb-bsd-sockets:host-ent-aliases (reader sb-bsd-sockets:host-ent))
        (sb-bsd-sockets:host-ent-name (reader sb-bsd-sockets:host-ent))
        (sb-bsd-sockets:host-not-found-error condition)
        (sb-bsd-sockets:interrupted-error condition)
        (sb-bsd-sockets:invalid-argument-error condition)
        (sb-bsd-sockets:name-service-error condition)
        (sb-bsd-sockets:name-service-error function)
        (sb-bsd-sockets:netdb-internal-error condition)
        (sb-bsd-sockets:netdb-success-error condition)
        (sb-bsd-sockets:network-unreachable-error condition)
        (sb-bsd-sockets:no-buffers-error condition)
        (sb-bsd-sockets:no-recovery-error condition)
        (sb-bsd-sockets:non-blocking-mode generic-function)
        (sb-bsd-sockets:not-connected-error condition)
        (sb-bsd-sockets:operation-in-progress condition)
        (sb-bsd-sockets:operation-not-permitted-error condition)
        (sb-bsd-sockets:operation-not-supported-error condition)
        (sb-bsd-sockets:operation-timeout-error condition)
        (sb-bsd-sockets:out-of-memory-error condition)
        (sb-bsd-sockets:protocol-not-supported-error condition)
        (sb-bsd-sockets:socket-accept generic-function)
        (sb-bsd-sockets:socket-bind generic-function)
        (sb-bsd-sockets:socket-close generic-function)
        (sb-bsd-sockets:socket-connect generic-function)
        (sb-bsd-sockets:socket-error condition)
        (sb-bsd-sockets:socket-family (reader sb-bsd-sockets:socket))
        (sb-bsd-sockets:socket-file-descriptor (reader sb-bsd-sockets:socket))
        (sb-bsd-sockets:socket-listen generic-function)
        (sb-bsd-sockets:socket-make-stream generic-function)
        (sb-bsd-sockets:socket-name generic-function)
        (sb-bsd-sockets:socket-open-p generic-function)
        (sb-bsd-sockets:socket-peername generic-function)
        (sb-bsd-sockets:socket-protocol (reader sb-bsd-sockets:socket))
        (sb-bsd-sockets:socket-receive generic-function)
        (sb-bsd-sockets:socket-send generic-function)
        (sb-bsd-sockets:socket-shutdown generic-function)
        (sb-bsd-sockets:socket-type (reader sb-bsd-sockets:socket))
        (sb-bsd-sockets:socket-type-not-supported-error condition)
        (sb-bsd-sockets:sockopt-bind-to-device function)
        (sb-bsd-sockets:sockopt-error function)
        (sb-bsd-sockets:sockopt-priority function)
        (sb-bsd-sockets:sockopt-receive-buffer function)
        (sb-bsd-sockets:sockopt-receive-low-water function)
        (sb-bsd-sockets:sockopt-send-buffer function)
        (sb-bsd-sockets:sockopt-send-low-water function)
        (sb-bsd-sockets:sockopt-tcp-keepcnt function)
        (sb-bsd-sockets:sockopt-tcp-keepidle function)
        (sb-bsd-sockets:sockopt-tcp-keepintvl function)
        (sb-bsd-sockets:sockopt-tcp-user-timeout function)
        (sb-bsd-sockets:sockopt-type function)
        (sb-bsd-sockets:try-again-error condition)
        (sb-bsd-sockets:unknown-protocol condition)))
      #+#.(sb-manual::when-package/reader "SB-CAPSTONE")
      (sb-capstone :undocumented t)
      #+#.(sb-manual::when-package/reader "SB-CLTL2")
      (sb-cltl2 :undocumented t)
      #+#.(sb-manual::when-package/reader "SB-CONCURRENCY")
      (sb-concurrency)
      #+#.(sb-manual::when-package/reader "SB-COVER")
      (sb-cover
       :not-needed
       (;; FIXME: "Not ready for general consumption" -> unexport?
        (sb-cover:enable-coverage-logging function)
        ;; Its comment wants to get rid of it.
        (sb-cover:get-coverage function)))
      #+#.(sb-manual::when-package/reader "SB-EXECUTABLE")
      (sb-executable :undocumented t)
      #+#.(sb-manual::when-package/reader "SB-GMP")
      (sb-gmp :undocumented t)
      #+#.(sb-manual::when-package/reader "SB-GROVEL")
      (sb-grovel)
      #+#.(sb-manual::when-package/reader "SB-INTROSPECT")
      (sb-introspect)
      (sb-manual)
      #+#.(sb-manual::when-package/reader "SB-MD5")
      (sb-md5
       :not-needed
       ;; Low-level interface with (SAFETY 0) (DEBUG 0), which makes
       ;; it unsafe and loses the arglists.
       ((sb-md5:fill-block function)
        (sb-md5:fill-block-char function)
        (sb-md5:fill-block-ub8 function)
        (sb-md5:initial-md5-regs function)
        (sb-md5:md5-regs type)
        (sb-md5:md5regs-digest function)
        (sb-md5:update-md5-block function)))
      #+#.(sb-manual::when-package/reader "SB-MPFR")
      (sb-mpfr :undocumented t)
      #+#.(sb-manual::when-package/reader "SB-PERF")
      (sb-perf :undocumented t)
      #+#.(sb-manual::when-package/reader "SB-POSIX")
      (sb-posix
       :undocumented sb-posix-groveled-xref-p
       ;; Definitions that directly mirror C definitions, but which
       ;; are not groveled.
       :not-needed
       (("sb-posix:abort" function)
        ("sb-posix:access" function)
        ("sb-posix:alarm" function)
        ("sb-posix:cfgetispeed" function)
        ("sb-posix:cfgetospeed" function)
        ("sb-posix:cfsetispeed" function)
        ("sb-posix:cfsetospeed" function)
        ("sb-posix:chdir" function)
        ("sb-posix:chmod" function)
        ("sb-posix:chown" function)
        ("sb-posix:chroot" function)
        ("sb-posix:close" function)
        ("sb-posix:closedir" function)
        ("sb-posix:closelog" function)
        ("sb-posix:creat" function)
        ("sb-posix:dirent-ino" function)
        ("sb-posix:dirent-name" function)
        ("sb-posix:dup" function)
        ("sb-posix:dup2" function)
        ("sb-posix:exit" function)
        ("sb-posix:fchdir" function)
        ("sb-posix:fchmod" function)
        ("sb-posix:fchown" function)
        ("sb-posix:fcntl" function)
        ("sb-posix:fdatasync" function)
        ("sb-posix:flock-len" "(accessor sb-posix:flock)")
        ("sb-posix:flock-pid" "(reader sb-posix:flock)")
        ("sb-posix:flock-start" "(accessor sb-posix:flock)")
        ("sb-posix:flock-type" "(accessor sb-posix:flock)")
        ("sb-posix:flock-whence" "(accessor sb-posix:flock)")
        ("sb-posix:fork" function)
        ("sb-posix:fstat" function)
        ("sb-posix:fsync" function)
        ("sb-posix:ftruncate" function)
        ("sb-posix:getegid" function)
        ("sb-posix:getenv" function)
        ("sb-posix:geteuid" function)
        ("sb-posix:getgid" function)
        ("sb-posix:getgrgid" function)
        ("sb-posix:getgrnam" function)
        ("sb-posix:getpagesize" function)
        ("sb-posix:getpgid" function)
        ("sb-posix:getpgrp" function)
        ("sb-posix:getpid" function)
        ("sb-posix:getppid" function)
        ("sb-posix:getpwnam" function)
        ("sb-posix:getpwuid" function)
        ("sb-posix:getresgid" function)
        ("sb-posix:getresuid" function)
        ("sb-posix:getsid" function)
        ("sb-posix:getuid" function)
        ("sb-posix:group-gid" "(accessor sb-posix:group)")
        ("sb-posix:group-mem" "(accessor sb-posix:group)")
        ("sb-posix:group-name" "(accessor sb-posix:group)")
        ("sb-posix:group-passwd" "(accessor sb-posix:group)")
        ("sb-posix:ioctl" function)
        ("sb-posix:kill" function)
        ("sb-posix:killpg" function)
        ("sb-posix:lchown" function)
        ("sb-posix:link" function)
        ("sb-posix:lockf" function)
        ("sb-posix:lseek" function)
        ("sb-posix:lstat" function)
        ("sb-posix:mkdir" function)
        ("sb-posix:mkdtemp" function)
        ("sb-posix:mkfifo" function)
        ("sb-posix:mkstemp" function)
        ("sb-posix:mktemp" function)
        ("sb-posix:mlockall" function)
        ("sb-posix:mmap" function)
        ("sb-posix:mprotect" function)
        ("sb-posix:msync" function)
        ("sb-posix:munlockall" function)
        ("sb-posix:munmap" function)
        ("sb-posix:open" function)
        ("sb-posix:opendir" function)
        ("sb-posix:openlog" function)
        ("sb-posix:passwd-dir" "(accessor sb-posix:passwd)")
        ("sb-posix:passwd-gecos" "(accessor sb-posix:passwd)")
        ("sb-posix:passwd-gid" "(accessor sb-posix:passwd)")
        ("sb-posix:passwd-name" "(accessor sb-posix:passwd)")
        ("sb-posix:passwd-passwd" "(accessor sb-posix:passwd)")
        ("sb-posix:passwd-shell" "(accessor sb-posix:passwd)")
        ("sb-posix:passwd-uid" "(accessor sb-posix:passwd)")
        ("sb-posix:pause" function)
        ("sb-posix:pipe" function)
        ("sb-posix:putenv" function)
        ("sb-posix:read" function)
        ("sb-posix:readdir" function)
        ("sb-posix:rename" function)
        ("sb-posix:rmdir" function)
        ("sb-posix:s-isblk" function)
        ("sb-posix:s-ischr" function)
        ("sb-posix:s-isdir" function)
        ("sb-posix:s-isfifo" function)
        ("sb-posix:s-islnk" function)
        ("sb-posix:s-isreg" function)
        ("sb-posix:s-issock" function)
        ("sb-posix:setegid" function)
        ("sb-posix:setenv" function)
        ("sb-posix:seteuid" function)
        ("sb-posix:setfsgid" function)
        ("sb-posix:setfsuid" function)
        ("sb-posix:setgid" function)
        ("sb-posix:setpgid" function)
        ("sb-posix:setpgrp" function)
        ("sb-posix:setregid" function)
        ("sb-posix:setresgid" function)
        ("sb-posix:setresuid" function)
        ("sb-posix:setreuid" function)
        ("sb-posix:setsid" function)
        ("sb-posix:setuid" function)
        ("sb-posix:stat" function)
        ("sb-posix:stat-atime" "(reader sb-posix:stat)")
        ("sb-posix:stat-ctime" "(reader sb-posix:stat)")
        ("sb-posix:stat-dev" "(reader sb-posix:stat)")
        ("sb-posix:stat-gid" "(reader sb-posix:stat)")
        ("sb-posix:stat-ino" "(reader sb-posix:stat)")
        ("sb-posix:stat-mode" "(reader sb-posix:stat)")
        ("sb-posix:stat-mtime" "(reader sb-posix:stat)")
        ("sb-posix:stat-nlink" "(reader sb-posix:stat)")
        ("sb-posix:stat-rdev" "(reader sb-posix:stat)")
        ("sb-posix:stat-size" "(reader sb-posix:stat)")
        ("sb-posix:stat-uid" "(reader sb-posix:stat)")
        ("sb-posix:strtod" function)
        ("sb-posix:symlink" function)
        ("sb-posix:sync" function)
        ("sb-posix:tcdrain" function)
        ("sb-posix:tcflow" function)
        ("sb-posix:tcflush" function)
        ("sb-posix:tcgetattr" function)
        ("sb-posix:tcgetsid" function)
        ("sb-posix:tcsendbreak" function)
        ("sb-posix:tcsetattr" function)
        ("sb-posix:termios-cc" "(accessor sb-posix:termios)")
        ("sb-posix:termios-cflag" "(accessor sb-posix:termios)")
        ("sb-posix:termios-iflag" "(accessor sb-posix:termios)")
        ("sb-posix:termios-lflag" "(accessor sb-posix:termios)")
        ("sb-posix:termios-oflag" "(accessor sb-posix:termios)")
        ("sb-posix:time" function)
        ("sb-posix:timeval-sec" "(accessor sb-posix:timeval)")
        ("sb-posix:timeval-usec" "(accessor sb-posix:timeval)")
        ("sb-posix:truncate" function)
        ("sb-posix:umask" function)
        ("sb-posix:unlink" function)
        ("sb-posix:unsetenv" function)
        ("sb-posix:utime" function)
        ("sb-posix:utimes" function)
        ("sb-posix:wait" function)
        ("sb-posix:waitpid" function)
        ("sb-posix:wexitstatus" function)
        ("sb-posix:wifcontinued" function)
        ("sb-posix:wifexited" function)
        ("sb-posix:wifsignaled" function)
        ("sb-posix:wifstopped" function)
        ("sb-posix:write" function)
        ("sb-posix:wstopsig" function)
        ("sb-posix:wtermsig" function)
        ("sb-posix:_exit" function)))
      #+#.(sb-manual::when-package/reader "SB-QUEUE")
      (sb-queue)
      #+#.(sb-manual::when-package/reader "SB-ROTATE-BYTE")
      (sb-rotate-byte)
      #+#.(sb-manual::when-package/reader "SB-RT")
      (sb-rt :undocumented t)
      #+#.(sb-manual::when-package/reader "SB-SIMD")
      ;; FIXME: Many are documented by describing the pattern, but
      ;; there may be true undocumented definitions, too. Also, there
      ;; are other SB-SIMD-* packages.
      (sb-simd :undocumented t)
      ;; @SB-SIMPLE-STREAMS points to Franz.com.
      #+#.(sb-manual::when-package/reader "SB-SIMPLE-STREAMS")
      (sb-simple-streams :undocumented t)
      #+#.(sb-manual::when-package/reader "SB-SPROF")
      (sb-sprof))))

(defun ->xrefs (refs)
  (let ((xrefs ()))
    (dolist (ref refs (nreverse xrefs))
      (destructuring-bind (name locative) ref
        (handler-case
            (progn
              (when (stringp name)
                (setq name (read-from-string name)))
              (when (stringp locative)
                (setq locative (read-from-string locative)))
              (push (xref name locative) xrefs))
          (sb-int:simple-reader-package-error ()))))))

(defun check-documented (package-name undocumented not-needed missing)
  (unless (eq undocumented t)
    (let* ((not-needed (->xrefs not-needed))
           (missing (->xrefs missing))
           (undocumented-xrefs
             (set-difference (list-undocumented-in-package package-name)
                             not-needed :test #'xref=))
           (undocumented-xrefs
             (remove-if (lambda (xref)
                          (or (member (xref-locative-type xref) '(section))
                              (and (not (member undocumented '(nil t)))
                                   (funcall undocumented xref))))
                        undocumented-xrefs))
           (not-missing
             (set-difference missing undocumented-xrefs :test #'xref=))
           (undeclared-missing
             (set-difference undocumented-xrefs missing :test #'xref=))
           (package (find-package package-name))
           (*package* (find-package :cl)))
      (dolist (dref (sort-xrefs not-missing))
        (format t "NOT MISSING: (~S ~S) is ~A.~%"
                (xref-name dref) (xref-locative dref)
                (or (nth-value 1 (undocumentedp dref))
                    "not defined")))
      (dolist (dref (sort-xrefs undeclared-missing))
        (let ((name (xref-name dref)))
          (format t "UNDECLARED MISSING: (~S ~S) is not in the manual.~%"
                  name (xref-locative dref))
          (unless (eq (symbol-package name) package)
            (format t "  (exported from ~S)~%"
                    (package-name package)))))
      (assert (zerop (length undeclared-missing)))
      (assert (zerop (length not-missing))))))

#-sbcl
#.(cons 'progn
        (loop
          for entry in *public-packages*
          collect (destructuring-bind (package-name &key undocumented not-needed
                                       missing)
                      entry
                    `(test-util:with-test (:name (:documented-public-package
                                                  ,package-name))
                       (check-documented ',package-name ',undocumented
                                         ',not-needed ',missing)))))
