;;; emacs-resize-mini-window-test.el --- mini-window resize tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'emacs-window)
(require 'emacs-minibuffer)
(require 'emacs-redisplay)

(defmacro emacs-resize-mini-window-test--with-frame (&rest body)
  (declare (indent 0) (debug (body)))
  `(let ((emacs-window--root nil)
         (emacs-window--selected nil)
         (emacs-window--id-counter 0)
         (emacs-minibuffer--window nil)
         (resize-mini-windows 'grow-only))
     (setq emacs-minibuffer--window (emacs-window-create-minibuffer-window))
     (emacs-window-layout-frame 20 20 0 1)
     ,@body))

(ert-deftest emacs-resize-mini-window-required-lines-wraps-wide-characters ()
  (let ((max-mini-window-height 10))
    (should (= 1 (emacs-redisplay-mini-required-lines "hello" 5 20)))
    (should (= 2 (emacs-redisplay-mini-required-lines "hello!" 5 20)))
    (should (= 2 (emacs-redisplay-mini-required-lines "日a" 2 20)))
    (should (= 2 (emacs-redisplay-mini-required-lines "áb" 1 20)))
    (should (= 3 (emacs-redisplay-mini-required-lines "abcdef\ncd" 4 20)))))

(ert-deftest emacs-resize-mini-window-required-lines-honors-height-limits ()
  (let ((max-mini-window-height 3))
    (should (= 3 (emacs-redisplay-mini-required-lines "abcdefghijk" 2 20))))
  (let ((max-mini-window-height 0.25))
    (should (= 5 (emacs-redisplay-mini-required-lines "abcdefghijk" 2 20)))))

(ert-deftest emacs-resize-mini-window-required-lines-honors-pixel-capacity ()
  (let ((max-mini-window-height 10)
        (emacs-redisplay--pixel-cell-width nil))
    (should (= 1 (emacs-redisplay-mini-required-lines "abcdef" 6 20)))
    (let ((emacs-redisplay--pixel-cell-width 8))
      (should (= 2 (emacs-redisplay-mini-required-lines
                    (make-string 80 ?a) 80 20 624))))))

(ert-deftest emacs-resize-mini-window-grow-only-restores-and-shrinks-tree ()
  (emacs-resize-mini-window-test--with-frame
    (let ((root emacs-window--root)
          (mini emacs-minibuffer--window))
      (should (emacs-window-resize-mini-window 4))
      (should (= 4 (emacs-window-total-lines mini)))
      (should (= 16 (emacs-window-total-lines root)))
      (should-not (emacs-window-resize-mini-window 2))
      (should (= 4 (emacs-window-total-lines mini)))
      ;; A message is fitted exactly, also when it is shorter.
      (should (emacs-window-resize-mini-window 2 t))
      (should (= 2 (emacs-window-total-lines mini)))
      (emacs-window-resize-mini-window 1 t)
      (should (= 1 (emacs-window-total-lines mini)))
      (should (= 19 (emacs-window-total-lines root))))))

(ert-deftest emacs-resize-mini-window-read-exit-restores-one-row ()
  (emacs-resize-mini-window-test--with-frame
    (let ((emacs-minibuffer--read-fn
           (lambda (&rest _args)
             (emacs-window-resize-mini-window 4)
             (should (= 4 (emacs-window-total-lines
                           emacs-minibuffer--window)))
             "done")))
      (should (equal "done" (emacs-minibuffer-read-string "Prompt: ")))
      (should (= 1 (emacs-window-total-lines emacs-minibuffer--window))))))

(ert-deftest emacs-resize-mini-window-nil-keeps-single-line-height ()
  (emacs-resize-mini-window-test--with-frame
    (let ((resize-mini-windows nil))
      (should-not (emacs-window-resize-mini-window 4))
      (should (= 1 (emacs-window-total-lines emacs-minibuffer--window))))))

(provide 'emacs-resize-mini-window-test)
;;; emacs-resize-mini-window-test.el ends here
