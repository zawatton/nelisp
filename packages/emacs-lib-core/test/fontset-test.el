;;; fontset-test.el --- tests for lightweight fontset facade  -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(load "fontset" nil t)
(require 'emacs-cc-fontset-1)

(ert-deftest fontset-test/feature-and-data-load ()
  (should (featurep 'fontset))
  (should (assoc "jisx0208" font-encoding-alist))
  (should (assq 'latin script-representative-chars))
  (should (assq 'han script-representative-chars)))

(ert-deftest fontset-test/xlfd-roundtrip ()
  (let* ((name "-misc-fixed-medium-r-normal--13-120-75-75-c-70-fontset-standard")
         (fields (x-decompose-font-name name)))
    (should (vectorp fields))
    (should (= (length fields) 12))
    (should (equal (aref fields xlfd-regexp-family-subnum) "misc-fixed"))
    (should (equal (aref fields xlfd-regexp-registry-subnum)
                   "fontset-standard"))
    (should (equal (x-compose-font-name fields) name))))

(ert-deftest fontset-test/fontset-name-and-menu ()
  (let ((fontset-alias-alist nil))
    (setup-default-fontset)
    (should (fontset-name-p standard-fontset-spec))
    (should (equal (fontset-plain-name standard-fontset-spec)
                   "fontset-standard"))
    (should (equal (car (generate-fontset-menu)) "Fontset"))))

(ert-deftest fontset-test/set-font-encoding-upserts ()
  (let ((font-encoding-alist (copy-tree font-encoding-alist)))
    (set-font-encoding "test-encoding" 'test-charset)
    (should (eq (cdr (assoc "test-encoding" font-encoding-alist))
                'test-charset))
    (set-font-encoding "test-encoding" 'other-charset)
    (should (eq (cdr (assoc "test-encoding" font-encoding-alist))
                'other-charset))))

(ert-deftest fontset-test/frame-font-family-selects-japanese-charset-only ()
  (let* ((frame (selected-frame))
         (parameter emacs-cc-fontset-1--frame-parameter)
         (old (frame-parameter frame parameter)))
    (unwind-protect
        (progn
          (set-frame-parameter frame parameter
                               '((japanese-jisx0208 . "IPAMincho")))
          (should (equal (emacs-cc-fontset-1-family-for-char ?日 frame)
                         "IPAMincho"))
          (should-not (emacs-cc-fontset-1-family-for-char ?A frame)))
      (set-frame-parameter frame parameter old))))

(ert-deftest fontset-test/named-fontset-retains-upstream-rule-order ()
  (let ((emacs-cc-fontset-1--named-fontsets nil)
        (script-representative-chars '((hebrew #x05d0))))
    (emacs-cc-fontset-1--put-fontset "fontset-default" nil)
    (emacs-cc-fontset-1--store-named-rule
     "fontset-default" 'hebrew '("First" . "iso10646-1") 'append)
    (emacs-cc-fontset-1--store-named-rule
     "fontset-default" 'hebrew '("Second" . "iso10646-1") 'append)
    (emacs-cc-fontset-1--store-named-rule
     "fontset-default" nil '("Fallback" . "iso10646-1") 'prepend)
    (should (equal (emacs-cc-fontset-1--rule-candidates
                    (cdr (emacs-cc-fontset-1--fontset-entry t)) #x05d0)
                   '(("Fallback" . "iso10646-1")
                     ("First" . "iso10646-1")
                     ("Second" . "iso10646-1"))))))

(ert-deftest fontset-test/new-fontset-name-matches-xlfd-contract ()
  (let ((fontset-alias-alist nil))
    (should
     (equal
      (emacs-cc-fontset-1--validate-new-fontset-name
       "-misc-fixed-medium-r-normal--13-120-75-75-c-70-fontset-test")
      "-misc-fixed-medium-r-normal--13-120-75-75-c-70-fontset-test"))
    (should-error
     (emacs-cc-fontset-1--validate-new-fontset-name "fontset-test")
     :type 'error)
    (should-error
     (emacs-cc-fontset-1--validate-new-fontset-name nil)
     :type 'wrong-type-argument)))

(ert-deftest fontset-test/font-result-normalizes-family-and-registry ()
  (should (equal (emacs-cc-fontset-1--font-result
                  '("mutt-clearlyu" . "GB18030"))
                 '("clearlyu" . "gb18030*-*")))
  (should (equal (emacs-cc-fontset-1--font-result
                  '("Example Family" . "ISO8859-8"))
                 '("Example Family" . "iso8859-8")))
  (should (emacs-cc-fontset-1--font-repertory-matches-p
           '(nil . "ISO8859-8") #x05d0))
  (should-not (emacs-cc-fontset-1--font-repertory-matches-p
               '(nil . "GB2312.1980-0") ?A)))

(provide 'fontset-test)

;;; fontset-test.el ends here
