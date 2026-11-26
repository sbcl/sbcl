(in-package :sb-manual)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun documentation-generation-date-string (&key long)
    (multiple-value-bind (second minute hour day month year)
        (decode-universal-time (get-universal-time))
      (if long
          (format nil "~D-~2,'0D-~2,'0D ~2,'0D:~2,'0D:~2,'0D"
                  year month day hour minute second)
          (format nil "~D-~2,'0D" year month)))))

(defsection @sbcl-manual (:title "SBCL Manual")
  ;; This docstring is not used in the Texinfo version (see
  ;; EMIT-TEXINFO-FOR-SECTION).
  #.(format nil "This is an unofficial rendering of the SBCL Manual
  using [MGL-PAX][pax::@pax-manual] with the same content as the
  official version at <https://www.sbcl.org/> but with heavy linking
  internally, to the HyperSpec, and to the source code on
  [GitHub](https://github.com/sbcl/sbcl).

  The output is for SBCL version `~A`, generated _~A_. See
  <https://fixnum.com> for this document in other formats.

  This manual is part of the SBCL software system. See the
  `\\\\README` file for more information. The manual is largely
  derived from the manual for the [CMUCL](https://cmucl.org/) system,
  which was produced at Carnegie Mellon University and later released
  into the public domain. The manual is in the public domain and is
  provided with absolutely no warranty. See the `\\\\COPYING` and
  `\\\\CREDITS` files for more information."
            (lisp-implementation-version)
            (documentation-generation-date-string :long t))
  (@introduction section)
  (@getting-started section)
  (@starting-and-stopping section)
  (@compiler section)
  (@debugging section)
  (@efficiency section)
  (@beyond-the-ansi-standard section)
  (@external-formats section)
  (@foreign-function-interface section)
  (@filenames section)
  (@streams section)
  (@package-locks section)
  (@threading section)
  (@timers section)
  :splice (splice-contrib "SB-BSD-SOCKETS" "Networking" '@networking)
  (@profiling section)
  (@contributed-modules section)
  (@deprecation section)
  (@further-resources section))

(defun splice-contrib (module-name &optional title section-name)
  (let ((title (or title (string-downcase module-name)))
        (section-name (or section-name (intern (format nil "@~A" module-name)
                                               "SB-MANUAL"))))
    (unless (find-package module-name)
      (eval
       `(,(dummy 'defsection)
         ,section-name (:title ,title)
         ,(if (contrib-available-p module-name)
              (format nil "Use `(REQUIRE '~A)` to load this contrib ~
                          and see its documentation." module-name)
              (format nil "This contrib has not been built. Most likely, ~
                          it is not supported on this platform.")))))
    `((,section-name ,(dummy 'section)))))
