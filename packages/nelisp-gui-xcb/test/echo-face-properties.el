;;; echo-face-properties.el --- Echo-area face property regressions -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nelisp-gui-pango)

(ert-deftest nelisp-gui-pango/echo-line-paints-face-and-font-lock-runs ()
  (let ((text (copy-sequence "plain key")) calls)
    (add-text-properties 6 9 '(face help-key-binding) text)
    (cl-letf (((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest args) (push args calls)))
              ((symbol-function 'emacs-redisplay-realize-face)
               (lambda (face) (list (cons :test face))))
              ((symbol-function 'string-width)
               (lambda (string) (length string))))
      (nelisp-gui-pango--paint-echo-line 'renderer text 9))
    (should
     (equal (nreverse calls)
            '((renderer "plain " nil 0 0 6)
              (renderer "key" ((:test . help-key-binding)) 6 0 3))))
    (setq calls nil)
    (cl-letf (((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest args) (push args calls)))
              ((symbol-function 'emacs-redisplay-realize-face)
               (lambda (_face) (ert-fail "Unpropertized echo line resolved a face"))))
      (nelisp-gui-pango--paint-echo-line 'renderer "plain" 5))
    (should (equal (nreverse calls) '((renderer "plain" nil 0 0 5))))
    (setq calls nil)
    (let ((text (copy-sequence "lock")))
      (add-text-properties 0 4 '(font-lock-face help-key-binding) text)
      (cl-letf (((symbol-function 'nelisp-gui-pango-run)
                 (lambda (&rest args) (push args calls)))
                ((symbol-function 'emacs-redisplay-realize-face)
                 (lambda (face) (list (cons :test face))))
                ((symbol-function 'string-width)
                 (lambda (string) (length string))))
        (nelisp-gui-pango--paint-echo-line 'renderer text 4))
      (should
       (equal (nreverse calls)
              '((renderer "lock" ((:test . help-key-binding)) 0 0 4)))))))

(ert-deftest nelisp-gui-pango/echo-wrapping-retains-text-properties ()
  (let ((text (copy-sequence "abcd")))
    (add-text-properties 2 4 '(face help-key-binding) text)
    (let ((rows (nelisp-gui-pango--echo-rows text 2)))
      (should (= 2 (length rows)))
      (should (equal "cd" (cadr rows)))
      (should (eq 'help-key-binding (get-text-property 0 'face (cadr rows)))))))

(ert-deftest nelisp-gui-pango/echo-wrapping-plain-text-remains-unstyled ()
  (should (equal '("ab" "cd" "e")
                 (nelisp-gui-pango--echo-rows "abcde" 2))))

(ert-deftest nelisp-gui-pango/echo-unrelated-properties-use-plain-painter ()
  (let ((text (propertize "plain" 'help-echo "hint")) calls)
    (cl-letf (((symbol-function 'nelisp-gui-pango-run)
               (lambda (&rest args) (push args calls)))
              ((symbol-function 'emacs-redisplay-realize-face)
               (lambda (_face) (ert-fail "Unrelated property resolved a face"))))
      (nelisp-gui-pango--paint-echo-line 'renderer text 5))
    (should (equal (nreverse calls) '((renderer "plain" nil 0 0 5)))))
  (should-not (nelisp-gui-pango--echo-face-properties-p
               (propertize "plain" 'help-echo "hint"))))

(provide 'echo-face-properties)

;;; echo-face-properties.el ends here
