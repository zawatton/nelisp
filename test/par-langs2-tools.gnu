== checkdoc
elisp.el 4 You should convert this comment to documentation
elisp.el 39 You should convert this comment to documentation
bad 5 5 First sentence should end with punctuation
bad 5 5 First line should be capitalized
bad 8 8 First sentence should end with punctuation
bad 8 8 First line should be capitalized
bad 8 8 Argument ‘unused’ should appear (as UNUSED) in the doc string
bad 15 15 All interactive functions should have documentation
bad 22 22 Documentation strings should not start or end with whitespace
bad 22 22 First sentence should end with punctuation
== byte-compile

In pl2bad-one:
pl2bad.el:7:24: Warning: Unused lexical argument ‘unused’
pl2bad.el:9:10: Warning: Unused lexical variable ‘y’
pl2bad.el:10:11: Warning: assignment to free variable ‘free-thing’
pl2bad.el:12:4: Warning: ‘car’ called with 2 arguments, but accepts only 1
pl2bad.el:17:11: Warning: Malformed function ‘(f nil 1)’

In pl2bad-two:
pl2bad.el:16:4: Warning: ‘next-line’ is for interactive use only; use ‘forward-line’ instead.
pl2bad.el:19:9: Warning: Unused lexical variable ‘x’

In pl2bad-three:
pl2bad.el:23:4: Warning: value from call to ‘mapcar’ is unused; use `mapc' or `dolist' instead

In end of data:
pl2bad.el:17:21: Warning: the function ‘f’ is not known to be defined.
pl2bad.el:17:4: Warning: the function ‘flet’ is not known to be defined.
pl2bad.el:11:4: Warning: the function ‘pl2bad-missing’ is not known to be defined.

== edebug
instrumented t t
call (1 6 "A" sym)
== testcover
call (2 "B")
pl2e-fact points [edebug-ok-coverage edebug-ok-coverage edebug-ok-coverage edebug-ok-coverage edebug-ok-coverage 2 edebug-ok-coverage edebug-ok-coverage 2 1 1 2 edebug-ok-coverage]
pl2e-fact offsets [23 27 31 34 47 51 52 63 68 69 70 71 72]
pl2e-walk points [edebug-ok-coverage edebug-ok-coverage (2 "b") edebug-ok-coverage ("B" 2) (2 "B") edebug-ok-coverage edebug-ok-coverage edebug-ok-coverage edebug-ok-coverage edebug-ok-coverage edebug-ok-coverage 2 2 edebug-ok-coverage "b" t edebug-ok-coverage "b" "B" edebug-unknown edebug-ok-coverage edebug-ok-coverage edebug-ok-coverage (2 "B") (2 "B")]
pl2e-walk offsets [26 41 56 57 70 71 79 85 92 102 103 104 116 117 138 148 149 150 159 160 184 186 202 203 204 205]
== ert
pl2t-error ert-test-failed (wrong-type-argument listp 3)
infos nil
pl2t-expected-fail ert-test-failed (ert-test-failed ((should nil) :form nil :value nil))
infos nil
pl2t-fail ert-test-failed (ert-test-failed ((should (equal x (+ 2 2))) :form (equal 3 4) :value nil :explanation (different-atoms (3 "#x3" "?") (4 "#x4" "?"))))
infos nil
pl2t-info ert-test-failed (ert-test-failed ((should (string= "a" "b")) :form (string= "a" "b") :value nil :explanation (array-elt 0 (different-atoms (97 "#x61" "?a") (98 "#x62" "?b")))))
infos (("Info: " . "context"))
pl2t-pass ert-test-passed nil
pl2t-should-error ert-test-passed nil
pl2t-skip ert-test-skipped (ert-test-skipped ((skip-unless (featurep 'pl2-no-such)) :form (featurep pl2-no-such) :value nil))
infos nil
total 7 expected 3 unexpected 3 skipped 1
(list-elt 2 (cdr (different-atoms (4 "#x4" "?") (5 "#x5" "?"))))
(array-elt 2 (different-atoms (99 "#x63" "?c") (100 "#x64" "?d")))
(should (equal (list 1 2 3) '(1 2 4)))


