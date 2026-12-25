;;; nemacs-gnu-startup-test.el --- NeLisp GNU startup tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'nemacs-gnu-startup)

(ert-deftest nemacs-gnu-startup/xcb-fringes-default-to-renderer-widths ()
  (let* ((frame (selected-frame))
         (old-left (frame-parameter frame 'left-fringe))
         (old-right (frame-parameter frame 'right-fringe))
         (default-frame-alist nil)
         (initial-frame-alist nil))
    (unwind-protect
        (progn
          (modify-frame-parameters frame '((left-fringe . nil)
                                           (right-fringe . nil)))
          (nemacs-gnu-startup--set-xcb-fringe-defaults frame)
          (should (equal (frame-parameter frame 'left-fringe) 0))
          (should (equal (frame-parameter frame 'right-fringe) 0)))
      (modify-frame-parameters frame
                               (list (cons 'left-fringe old-left)
                                     (cons 'right-fringe old-right))))))

(ert-deftest nemacs-gnu-startup/xcb-fringe-defaults-resolve-explicit-alists ()
  (let* ((frame (selected-frame))
         (old-left (frame-parameter frame 'left-fringe))
         (old-right (frame-parameter frame 'right-fringe))
         (default-frame-alist '((left-fringe . 12)))
         (initial-frame-alist '((right-fringe . 4))))
    (unwind-protect
        (progn
          (modify-frame-parameters frame '((left-fringe . nil)
                                           (right-fringe . nil)))
          (nemacs-gnu-startup--set-xcb-fringe-defaults frame)
          (should (equal (frame-parameter frame 'left-fringe) 12))
          (should (equal (frame-parameter frame 'right-fringe) 4)))
      (modify-frame-parameters frame
                               (list (cons 'left-fringe old-left)
                                     (cons 'right-fringe old-right))))))

(ert-deftest nemacs-gnu-startup/xcb-fringe-defaults-ignore-nonnumeric-alists ()
  (let* ((frame (selected-frame))
         (old-left (frame-parameter frame 'left-fringe))
         (old-right (frame-parameter frame 'right-fringe))
         (default-frame-alist '((left-fringe . nil) (right-fringe . 8)))
         (initial-frame-alist '((left-fringe . "wide") (right-fringe . nil))))
    (unwind-protect
        (progn
          (modify-frame-parameters frame '((left-fringe . nil)
                                           (right-fringe . nil)))
          (nemacs-gnu-startup--set-xcb-fringe-defaults frame)
          (should (equal (frame-parameter frame 'left-fringe) 0))
          (should (equal (frame-parameter frame 'right-fringe) 8)))
      (modify-frame-parameters frame
                               (list (cons 'left-fringe old-left)
                                     (cons 'right-fringe old-right))))))

(ert-deftest nemacs-gnu-startup/headless-preparation-does-not-set-fringes ()
  (let* ((frame (selected-frame))
         (old-left (frame-parameter frame 'left-fringe))
         (old-right (frame-parameter frame 'right-fringe))
         (frame-initial-frame nil)
         (initial-window-system nil)
         (nemacs-gnu-startup--frontend 'xcb))
    (unwind-protect
        (progn
          (modify-frame-parameters frame '((left-fringe . nil)
                                           (right-fringe . nil)))
          (nemacs-gnu-startup--prepare-frame)
          (should-not (frame-parameter frame 'left-fringe))
          (should-not (frame-parameter frame 'right-fringe)))
      (modify-frame-parameters frame
                               (list (cons 'left-fringe old-left)
                                     (cons 'right-fringe old-right))))))

(provide 'nemacs-gnu-startup-test)
;;; nemacs-gnu-startup-test.el ends here
