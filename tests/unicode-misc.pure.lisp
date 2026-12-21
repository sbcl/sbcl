;;;; This software is part of the SBCL system. See the README file for
;;;; more information.
;;;;
;;;; While most of SBCL is derived from the CMU CL system, the test
;;;; files (like this one) were written from scratch after the fork
;;;; from CMU CL.
;;;;
;;;; This software is in the public domain and is provided with
;;;; absolutely no warranty. See the COPYING and CREDITS files for
;;;; more information.

#+sb-unicode
(with-test (:name (:unicode-casing)
                  :skipped-on (not :sb-unicode))
  (labels ((str (&rest chars)
             (coerce chars 'string))
           (test-fn (fn locale pairs)
             (loop for (a . b) in pairs do
                  (assert (string= (funcall fn (apply #'str a) :locale locale)
                                   (funcall fn (apply #'str b) :locale locale))))))
    (test-fn
     #'sb-unicode:uppercase nil
     '(((#\i) . (#\I)) ((#\a) . (#\a)) ((#\U+DF) . (#\s #\s))
       ((#\GREEK_SMALL_LETTER_SIGMA) . (#\GREEK_SMALL_LETTER_FINAL_SIGMA))))
    (test-fn
     #'sb-unicode:lowercase nil
     '(((#\I) . (#\i)) ((#\U+03A3) . (#\U+03C3)) ((#\a #\U+03A3) . (#\a #\U+03C2))
       ((#\a #\U+03A3 #\U+0308) . (#\a #\U+03C2 #\U+0308))
       ((#\Space #\U+03A3 #\Space) . (#\Space #\U+03C3 #\Space))
       ((#\U+03A3 #\U+03A3) . (#\U+03C3 #\U+03C2))))
    (test-fn
     #'sb-unicode:uppercase :tr
     '(((#\U+0131) . (#\I))
       ((#\i) . (#\U+0130))))
    (test-fn
     #'sb-unicode:lowercase :tr
     '(((#\I) . (#\U+0131))
       ((#\U+130) . (#\i))
       ((#\I #\COMBINING_DOT_ABOVE) . (#\i))))
    (test-fn
     #'sb-unicode:uppercase :lt
     '(((#\i #\U+0307) . (#\I))))
    (test-fn
     #'sb-unicode:lowercase :lt
     '(((#\I #\U+0301) . (#\i #\U+0307 #\U+0301))))))

(with-test (:name (:cl-case-invertibility))
  (loop for i from 0 below char-code-limit
     for char = (code-char i)
     do
       (when (upper-case-p char)
         (assert (char= char (char-upcase (char-downcase char)))))
       (when (lower-case-p char)
         (assert (char= char (char-downcase (char-upcase char)))))))

(with-test (:name (:basic-confusable-detection))
  (assert (sb-unicode:confusable-p "l0" "1O"))
  (assert (sb-unicode:confusable-p "\"" "''"))
  (assert (not (sb-unicode:confusable-p "a" "A")))
  (assert (not (sb-unicode:confusable-p "" "<")))
  #+sb-unicode
  (assert (sb-unicode:confusable-p
           (coerce '(#\a #\COMBINING_RING_ABOVE) 'string)
           (string #\LATIN_SMALL_LETTER_A_WITH_RING_ABOVE))))

(with-test (:name :normalize-dispalced)
  (assert (equal (sb-unicode:normalize-string
                  (make-array 3 :element-type 'character
                                :displaced-to "abcd"
                                :displaced-index-offset 1
                                :fill-pointer 2) :nfc)
                 "bc")))

#+sb-unicode
(with-test (:name (:unicode-casing :titlecase-lt-soft-dotted)
            :skipped-on (not :sb-unicode))
  ;; nothing of combining class 0 or 230 after the soft-dotted letter
  (flet ((test (in out)
           (assert (string= (sb-unicode:titlecase (coerce in 'string)
                                                  :locale :lt)
                            (coerce out 'string)))))
    (test '(#\i) '(#\I))
    (test '(#\j) '(#\J))
    (test '(#\U+012F) '(#\U+012E))
    (test '(#\U+0456) '(#\U+0406))
    (test '(#\i #\Space #\j) '(#\I #\Space #\J))
    (test '(#\i #\U+0323) '(#\I #\U+0323))))

#+sb-unicode
(with-test (:name (:unicode-casing :titlecase-context)
            :skipped-on (not :sb-unicode))
  ;; The rest of each word is lowercased with the whole string as
  ;; context for SpecialCasing.txt conditions.
  (flet ((test (locale in out)
           (assert (string= (sb-unicode:titlecase (coerce in 'string)
                                                  :locale locale)
                            (coerce out 'string)))))
    ;; Final_Sigma
    (test nil '(#\U+0391 #\U+03A3) '(#\U+0391 #\U+03C2))
    (test nil '(#\U+039F #\U+0394 #\U+039F #\U+03A3 #\Space #\U+0391 #\U+03A3)
          '(#\U+039F #\U+03B4 #\U+03BF #\U+03C2 #\Space #\U+0391 #\U+03C2))
    (test nil '(#\U+0391 #\' #\U+03A3) '(#\U+0391 #\' #\U+03C2))
    (test nil '(#\U+0391 #\U+03A3 #\U+0391) '(#\U+0391 #\U+03C3 #\U+03B1))
    ;; Final_Sigma looks ahead past the end of the word: ^ and : are
    ;; case-ignorable and words of their own.
    (test nil '(#\U+0391 #\U+03A3 #\^ #\U+0392) '(#\U+0391 #\U+03C3 #\^ #\U+0392))
    (test nil '(#\U+0391 #\U+03A3 #\: #\: #\U+0392)
          '(#\U+0391 #\U+03C3 #\: #\: #\U+0392))
    (test nil '(#\U+0391 #\U+03A3 #\^ #\Space #\U+0392)
          '(#\U+0391 #\U+03C2 #\^ #\Space #\U+0392))
    ;; After_I, and Turkish dotless i
    (test :tr '(#\I #\U+0307 #\a) '(#\I #\a))
    (test :tr '(#\I #\I) '(#\I #\U+0131))
    ;; More_Above
    (test :lt '(#\A #\I #\U+0301) '(#\A #\i #\U+0307 #\U+0301))))

(with-test (:name (:unicode-casing :titlecase-dutch-ij)
            :fails-on (not :sb-unicode))
  (flet ((test (locale in out)
           (assert (string= (sb-unicode:titlecase in :locale locale) out))))
    (test :nl "ijsland ijmuiden" "IJsland IJmuiden")
    (test :nl "IJSLAND" "IJsland")
    (test :nl "iJsland" "IJsland")
    (test :nl "ij" "IJ")
    (test :nl "ijs-ijzer" "IJs-IJzer")
    (test :nl "fiji" "Fiji")
    (test nil "ijsland" "Ijsland")))
