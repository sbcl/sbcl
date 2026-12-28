;;;; This software is part of the SBCL system. See the README file for
;;;; more information.

;;;; This software is derived from software originally released by Xerox
;;;; Corporation. Copyright and release statements follow. Later modifications
;;;; to the software are in the public domain and are provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for more
;;;; information.

;;;; copyright information from original PCL sources:
;;;;
;;;; Copyright (c) 1985, 1986, 1987, 1988, 1989, 1990 Xerox Corporation.
;;;; All rights reserved.
;;;;
;;;; Use and copying of this software and preparation of derivative works based
;;;; upon this software are permitted. Any distribution of this software or
;;;; derivative works must comply with all applicable United States export
;;;; control laws.
;;;;
;;;; This software is made available AS IS, and Xerox Corporation makes no
;;;; warranty about the software, its performance or its conformity to any
;;;; specification.

(in-package "SB-PCL")

;;; Constructors for common shapes. The others are compiled when a generic
;;; function first needs them.
(precompile-dfun-constructors
 #.(append
    (loop for shape in '((() nil)
                         ((t) nil)
                         ((t t) nil)
                         ((t t t) nil)
                         ((t t t t) nil)
                         ((t t t t t) nil)
                         ((t t t t t t) nil)
                         ((t) t)
                         ((t t) t)
                         ((t t t) t))
          collect `(emit-default-only ,@shape))
    ;; A generic function often goes from checking to caching.
    (loop for shape in '(((class) nil)
                         ((class t) nil)
                         ((t class) nil)
                         ((class t t) nil)
                         ((t class t) nil)
                         ((t t class) nil)
                         ((class t t t) nil)
                         ((t class t t) nil)
                         ((t t class t) nil)
                         ((t t t class) nil)
                         ((class t t t t) nil)
                         ((class class) nil)
                         ((class class t) nil)
                         ((class t class) nil)
                         ((t class class) nil)
                         ((class class t t) nil)
                         ((class class class) nil)
                         ((class) t)
                         ((class t) t)
                         ((t class) t)
                         ((class t t) t)
                         ((t class t) t)
                         ((t t class) t)
                         ((class t t t) t)
                         ((class class) t))
          collect `(emit-checking ,@shape)
          collect `(emit-caching ,@shape))
    ;; These are for PCL's own generic functions.
    (loop for shape in '((class t t t t t)
                         (class t t t t t t)
                         (class class t t t)
                         (class class t t t t)
                         (class class class t)
                         (t class class class))
          collect `(emit-caching ,shape nil))
    '((emit-checking (t class class class) nil))
    (loop for shape in '((class)
                         (class t)
                         (t class)
                         (class class)
                         (class class class))
          collect `(emit-constant-value ,shape))))
