(in-package :sb-manual)

(defun contrib-dir ()
  (merge-pathnames (make-pathname :directory '(:relative "contrib"))
                   (sb-int:sbcl-homedir-pathname)))

(defun load-all-contribs ()
  (dolist (fasl-file (directory (make-pathname :name :wild :type "fasl"
                                               :defaults (contrib-dir))))
    (require (string-upcase (pathname-name fasl-file)))))

(defun contrib-available-p (name)
  (probe-file (make-pathname :name (string-downcase name) :type "fasl"
                             :defaults (contrib-dir))))

(defun ends-with-string (string pattern)
  (let ((start (- (length string) (length pattern))))
    (and (<= 0 start)
         (string= string pattern :start1 start))))

(defun load-manuals-for-loaded-contribs ()
  (dolist (fasl-file (directory (make-pathname :name :wild :type "fasl"
                                               :defaults (contrib-dir))))
    (let ((module-name (string-upcase (pathname-name fasl-file)))
          (pattern "-MANUAL"))
      (when (and (ends-with-string module-name pattern)
                 (not (member module-name sb-impl::*requiring*
                              :test #'string=)))
        (let ((base-name (subseq module-name 0 (- (length module-name)
                                                  (length pattern)))))
          (when (member base-name *modules* :test #'string=)
            (ignore-errors (require module-name))))))))

(eval-when (:load-toplevel :execute)
  (when (find-package '#:mgl-pax)
    (use-pax))
  (provide "SB-MANUAL")
  (load-manuals-for-loaded-contribs))
