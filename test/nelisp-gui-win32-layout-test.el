;;; nelisp-gui-win32-layout-test.el --- Win32 layout unit tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'emacs-frame)
(defvar nelisp-gui-win32--scrollbar-width nil)
(defvar scroll-bar-mode nil)
(defvar initial-frame-alist nil)
(defvar default-frame-alist nil)
(defvar default-frame-scroll-bars nil)
(defvar emacs-minibuffer--window nil)
(defvar emacs-minibuffer--depth 0)
(defvar emacs-window--root nil)
(defvar emacs-special-buffers-echo-message nil)
(defvar resize-mini-windows t)
(defvar max-mini-window-height nil)

(defconst nelisp-gui-win32-layout-test--source
  (expand-file-name "../packages/nelisp-gui-win32/src/nelisp-gui-win32.el"
                    (file-name-directory load-file-name)))

(with-temp-buffer
  (insert-file-contents nelisp-gui-win32-layout-test--source)
  (goto-char (point-min))
  (let ((forms '(nelisp-gui-win32--signed-i32
                 nelisp-gui-win32--face-foreground-rgb
                 nelisp-gui-win32--face-background-rgb
                 nelisp-gui-win32--glyph-row-pixel-y
                 nelisp-gui-win32--native-detached-row-y
                 nelisp-gui-win32--frame-bottom-row
                 nelisp-gui-win32--ordinary-bottom-row
                 nelisp-gui-win32--mode-line-pixel-y
                 nelisp-gui-win32--glyph-column-pixel-x
                 nelisp-gui-win32--echo-segment
                 nelisp-gui-win32--resize-minibuffer
                 nelisp-gui-win32--sync-minibuffer-window-layout
                 nelisp-gui-win32--scrollbars-enabled-p
                 nelisp-gui-win32--restore-scroll-bar-parameter
                 nelisp-gui-win32--initial-scroll-bars
                 nelisp-gui-win32--scrollbar-records))
        form)
    (condition-case nil
        (while t
          (setq form (read (current-buffer)))
          (when (or (and (eq (car-safe form) 'defun)
                         (memq (cadr form) forms))
                    (and (eq (car-safe form) 'defconst)
                         (memq (cadr form)
                               '(nelisp-gui-win32--glyph-body-origin-x
                                 nelisp-gui-win32--glyph-preserved-origin-x
                                 ))))
            (eval form t)))
      (end-of-file nil))))

(defconst nelisp-gui-win32-layout-test--redisplay-source
  (expand-file-name "../packages/emacs-lib-core/src/emacs-redisplay.el"
                    (file-name-directory load-file-name)))

(with-temp-buffer
  (insert-file-contents nelisp-gui-win32-layout-test--redisplay-source)
  (goto-char (point-min))
  (let ((forms '(emacs-redisplay--window-xcb-p
                 emacs-redisplay--mini-window-layout-supported-p
                 emacs-redisplay-mini-required-lines
                 emacs-redisplay--resize-mini-window-before-display))
        form)
    (condition-case nil
        (while t
          (setq form (read (current-buffer)))
          (when (and (eq (car-safe form) 'defun)
                     (memq (cadr form) forms))
            (eval form t)))
      (end-of-file nil))))

(ert-deftest nelisp-gui-win32-mode-line-background-is-resolved-rgb ()
  (should (= (nelisp-gui-win32--face-foreground-rgb 'vertical-border)
             #x181818))
  (should (= (nelisp-gui-win32--face-background-rgb
              '((:background . (rgb 12 34 56))))
             #x0c2238))
  (should (= (nelisp-gui-win32--face-background-rgb nil) #xffffff))
  (should (= (nelisp-gui-win32--face-background-rgb 'mode-line) #xffffff)))

(ert-deftest nelisp-gui-win32-echo-uses-detached-minibuffer-row ()
  (should (equal (nelisp-gui-win32--echo-segment "ready" '(0 7 80 8) nil 25)
                 (list 7 0 "ready" #x181818 #xffffff 0)))
  (should (= (car (nelisp-gui-win32--echo-segment
                   "ready" '(0 7 80 8) nil 25 10)) 11))
  (should-not (nelisp-gui-win32--echo-segment "prompt" '(0 7 80 8) t 25))
  (should (= (car (nelisp-gui-win32--echo-segment "fallback" nil nil 25)) 24)))

(ert-deftest nelisp-gui-win32-row-pixels-separate-body-and-footer-origins ()
  (cl-letf (((symbol-function 'emacs-frame-frame-char-height)
             (lambda (_frame) 16))
            ((symbol-function 'emacs-frame-height)
             (lambda (_frame) 23))
            ((symbol-function 'emacs-frame-pixel-height)
             (lambda (_frame) 436))
            ((symbol-function 'emacs-frame-pixels-top-chrome-lines)
             (lambda (_frame) 3))
            ((symbol-function 'emacs-frame-menu-bar-lines)
             (lambda (_frame) 0))
            ((symbol-function 'emacs-frame-pixels-body-y)
             (lambda (row _frame) (- (* row 16) 12))))
    ;; A body row after the 36px toolbar maps from logical row 3 to pixel 36.
    (should (= (nelisp-gui-win32--glyph-row-pixel-y 3 'frame nil) 36))
    ;; The legacy helper remains available to non-role-aware callers.
    (should (= (nelisp-gui-win32--glyph-row-pixel-y 24 'frame t) 396))
    (should (= (nelisp-gui-win32--glyph-row-pixel-y 25 'frame t) 412))
    ;; The detached echo carries its explicit preserved pixel coordinate.
    (should (equal (nelisp-gui-win32--echo-segment
                    "ready" '(0 25 80 26) nil 23 24 16 'frame)
                   (list 25 0 "ready" #x181818 #xffffff 0 418)))))

(ert-deftest nelisp-gui-win32-footer-y-follows-shared-rows-and-leaf-bottom ()
  (let ((edges '(0 3 80 26)) (frame-height 23) (pixel-height 436)
        (line-height 16) (mini 'mini) (mini-lines 1)
        (emacs-minibuffer--window 'mini))
    (cl-letf (((symbol-function 'emacs-frame-frame-char-height)
               (lambda (_frame) line-height))
              ((symbol-function 'emacs-frame-height)
               (lambda (_frame) frame-height))
              ((symbol-function 'emacs-frame-pixel-height)
               (lambda (_frame) pixel-height))
              ((symbol-function 'emacs-frame-pixels-top-chrome-lines)
               (lambda (_frame) 3))
              ((symbol-function 'emacs-frame-menu-bar-lines)
               (lambda (_frame) 0))
              ((symbol-function 'emacs-window-p)
               (lambda (window) (eq window mini)))
              ((symbol-function 'emacs-window-window-live-p)
               (lambda (_window) t))
              ((symbol-function 'emacs-window-total-lines)
               (lambda (_window) mini-lines))
              ((symbol-function 'emacs-window-p)
               (lambda (window) (eq window mini)))
              ((symbol-function 'emacs-window-window-live-p)
               (lambda (_window) t))
              ((symbol-function 'emacs-window-total-lines)
               (lambda (_window) mini-lines))
              ((symbol-function 'emacs-window-window-edges)
               (lambda (_window) edges))
              ((symbol-function 'emacs-frame-pixels-body-y)
               (lambda (row _frame) (- (* row 16) 12))))
      ;; Footer rows anchor to the actual client bottom and stay adjacent.
      (should (= (nelisp-gui-win32--mode-line-pixel-y 24 'window 'frame)
                 402))
      (should (= (nelisp-gui-win32--native-detached-row-y 25 25 'frame)
                 418))
      ;; The idle mini row ends two pixels above the native client bottom.
      (should (<= (+ (nelisp-gui-win32--native-detached-row-y
                      25 25 'frame) 16)
                  436))
      ;; An active two-line mini grows upward while its last row stays
      ;; anchored; its preceding mode line follows the same row spacing.
      (setq mini-lines 2 edges '(0 3 80 24))
      (should (= (nelisp-gui-win32--ordinary-bottom-row 'frame) 24))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 23 'window 'frame)
                 386))
      (should (= (nelisp-gui-win32--native-detached-row-y 24 24 'frame)
                 402))
      (should (= (nelisp-gui-win32--native-detached-row-y 25 24 'frame)
                 418))
      (setq mini-lines 1 edges '(0 3 80 26))
      ;; C-x 3 side-by-side leaves share the same lower mode-line Y.
      (setq edges '(0 3 40 26))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 24 'left 'frame)
                 402))
      (setq edges '(40 3 80 26))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 24 'right 'frame)
                 402))
      (setq frame-height 33 pixel-height 596)
      (setq edges '(0 3 80 36))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 34 'window 'frame)
                 562))
      (should (= (nelisp-gui-win32--native-detached-row-y 35 35 'frame)
                 578))
      ;; C-x 2 preserves the upper leaf's prior mode-line origin while its
      ;; bottom leaf and detached echo keep the corrected footer positions.
      (setq frame-height 23 pixel-height 436)
      (setq edges '(0 3 40 14))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 13 'window 'frame)
                 196))
      (setq edges '(0 14 40 26))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 24 'window 'frame)
                 402))
      (setq frame-height 33 pixel-height 596)
      (setq edges '(0 3 40 19))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 18 'window 'frame)
                 276))
      (setq edges '(0 19 40 36))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 34 'window 'frame)
                 562))
      ;; At 144 DPI the footer still anchors to the actual client bottom,
      ;; using the measured fractional-cell remainder for its inset.
      (setq frame-height 24 pixel-height 654 line-height 24
            edges '(0 3 80 26))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 25 'window 'frame)
                 603))
      (should (= (nelisp-gui-win32--native-detached-row-y 26 26 'frame)
                 627)))))

(ert-deftest nelisp-gui-win32-nlg5-preserves-footer-and-minibuffer-x ()
  (cl-letf (((symbol-function 'emacs-frame-frame-char-width)
             (lambda (_frame) 8)))
    (should (= (nelisp-gui-win32--glyph-column-pixel-x 0 'frame nil) 7))
    (should (= (nelisp-gui-win32--glyph-column-pixel-x 3 'frame nil) 31))
    (should (= (nelisp-gui-win32--glyph-column-pixel-x 0 'frame t) 12))
    (should (= (nelisp-gui-win32--glyph-column-pixel-x 3 'frame t) 36))))

(ert-deftest nelisp-gui-win32-scrollbar-snapshot-matches-native-geometry ()
  (let ((window 'body) (mini 'mini) (edges '(0 3 80 26))
        (id 123) (frame-params nil))
    (let ((nelisp-gui-win32--scrollbar-width 'width-export))
    (cl-letf (((symbol-function 'emacs-window-p)
               (lambda (w) (memq w (list window mini))))
              ((symbol-function 'emacs-window-leaf-p) (lambda (_w) t))
              ((symbol-function 'emacs-window-window-live-p)
               (lambda (_w) t))
              ((symbol-function 'emacs-window-total-lines)
               (lambda (w) (if (eq w mini) 1 20)))
              ((symbol-function 'emacs-window-window-parameter)
               (lambda (w parameter) (and (eq w mini) (eq parameter 'minibuffer))))
              ((symbol-function 'emacs-window-window-edges) (lambda (_w) edges))
              ((symbol-function 'emacs-window-id)
               (lambda (w) (if (eq w mini) 456 id)))
              ((symbol-function 'emacs-window-window-buffer) (lambda (_w) 'buffer))
              ((symbol-function 'emacs-window-window-start) (lambda (_w) 1))
              ((symbol-function 'emacs-window-window-end) (lambda (_w) 6))
              ((symbol-function 'window-body-height) (lambda (_w) 23))
              ((symbol-function 'emacs-frame-width) (lambda (_f) 80))
              ((symbol-function 'emacs-frame-height) (lambda (_f) 23))
              ((symbol-function 'emacs-frame-frame-char-height)
               (lambda (_f) 16))
              ((symbol-function 'emacs-frame-pixel-height)
               (lambda (_f) 436))
              ((symbol-function 'emacs-frame-pixels-top-chrome-lines)
               (lambda (_f) 3))
              ((symbol-function 'emacs-frame-menu-bar-lines)
               (lambda (_f) 0))
              ((symbol-function 'emacs-frame-frame-parameter)
               (lambda (_f _parameter) 'right))
              ((symbol-function 'emacs-frame-frame-parameters)
               (lambda (_f) frame-params))
              ((symbol-function 'emacs-frame-pixels-body-y)
               (lambda (row _f) (- (* row 16) 12)))
              ((symbol-function 'nelisp-gui-win32--pure-buffer-p) (lambda (_) t))
              ((symbol-function 'nelisp-ec-buffer-size) (lambda (_) 1000))
              ((symbol-function 'ptr-call) (lambda (&rest _) 17)))
      (should (equal (nelisp-gui-win32--scrollbar-records
                      'frame (list window mini) '(673 436 8 16 36) 24)
                     '((123 656 36 673 402 0 1000 5 0 3))))
      (setq edges '(0 3 40 26) id 124)
      (should (equal (car (nelisp-gui-win32--scrollbar-records
                           'frame (list window mini) '(673 436 8 16 36) 24))
                     '(124 320 36 337 402 0 1000 5 0 3)))
      (setq edges '(0 3 40 14))
      (should (equal (car (nelisp-gui-win32--scrollbar-records
                           'frame (list window mini) '(673 436 8 16 36) 24))
                     '(124 320 36 337 196 0 1000 5 0 3)))
      (cl-letf (((symbol-function 'emacs-frame-frame-parameter)
                 (lambda (_f _parameter) nil)))
        (let ((scroll-bar-mode nil))
          (should-not (nelisp-gui-win32--scrollbars-enabled-p 'frame))
          (should-not (nelisp-gui-win32--scrollbar-records
                       'frame (list window mini) '(673 436 8 16 36) 24))))
      (let ((initial-frame-alist nil) (default-frame-alist nil)
            (scroll-bar-mode nil) (default-frame-scroll-bars nil))
        (should (eq (nelisp-gui-win32--initial-scroll-bars 'frame) 'right)))
      (let ((saved-frame-params frame-params)
            (initial-frame-alist nil) (default-frame-alist nil)
            (scroll-bar-mode 'right))
        (setq frame-params '((vertical-scroll-bars)))
        (cl-letf (((symbol-function 'emacs-frame-frame-parameter)
                   (lambda (_f _parameter) nil)))
          (should-not (nelisp-gui-win32--initial-scroll-bars 'frame)))
        (setq frame-params saved-frame-params))
      (let ((initial-frame-alist '((vertical-scroll-bars)))
            (default-frame-alist nil) (scroll-bar-mode 'right))
        (cl-letf (((symbol-function 'emacs-frame-frame-parameter)
                   (lambda (_f _parameter) nil)))
          (should-not (nelisp-gui-win32--initial-scroll-bars 'frame))))))))

(ert-deftest nelisp-gui-win32-mini-layout-grows-and-resets-using-shared-policy ()
  (let ((mini 'mini) (frame 'frame) requested force-one)
    (let ((emacs-minibuffer--window mini)
          (emacs-minibuffer--depth 1)
          (emacs-window--root 'root)
          (resize-mini-windows t)
          (emacs-special-buffers-echo-message nil)
          (max-mini-window-height nil))
      (cl-letf (((symbol-function 'emacs-window-window-parameter)
                 (lambda (_window parameter) (eq parameter 'minibuffer)))
                ((symbol-function 'emacs-redisplay--window-xcb-p)
                 (lambda (_window) nil))
                ((symbol-function 'emacs-window-window-frame)
                 (lambda (_window) 'emacs-window--default-frame))
                ((symbol-function 'emacs-frame-selected-frame)
                 (lambda () frame))
                ((symbol-function 'emacs-frame-p)
                 (lambda (candidate) (eq candidate frame)))
                ((symbol-function 'emacs-frame-backend)
                 (lambda (_frame) 'win32))
                ((symbol-function 'emacs-window-p)
                 (lambda (window) (eq window mini)))
                ((symbol-function 'emacs-window-total-lines)
                 (lambda (window) (if (eq window mini) 1 26)))
                ((symbol-function 'emacs-window-window-buffer)
                 (lambda (_window) 'buffer))
                ((symbol-function 'emacs-redisplay--buffer-string)
                 (lambda (_buffer) (make-string 180 ?a)))
                ((symbol-function 'emacs-window-window-width)
                 (lambda (_window) 108))
                ((symbol-function 'emacs-window-resize-mini-window)
                 (lambda (lines &optional one)
                   (setq requested lines force-one one))))
        (nelisp-gui-win32--resize-minibuffer)
        (should (= requested 2))
        (should-not force-one)
        (setq requested nil force-one nil)
        (let ((emacs-minibuffer--depth 0))
          (nelisp-gui-win32--resize-minibuffer))
        (should (= requested 1))
        (should force-one)))))

(ert-deftest nelisp-gui-win32-late-mini-window-matches-realized-root-layout ()
  (let ((mini 'mini) (root 'root) call
        (emacs-window--root 'root)
        (emacs-minibuffer--window 'mini))
    (cl-letf (((symbol-function 'emacs-window-p)
               (lambda (window) (memq window (list root mini))))
              ((symbol-function 'emacs-window-window-live-p)
               (lambda (_window) t))
              ((symbol-function 'emacs-window-total-cols)
               (lambda (window) (if (eq window root) 110 80)))
              ((symbol-function 'emacs-window-total-lines)
               (lambda (window) (if (eq window root) 20 1)))
              ((symbol-function 'emacs-window-top-line)
               (lambda (window) (if (eq window root) 3 7)))
              ((symbol-function 'emacs-window-window-parameter)
               (lambda (_window _parameter) '(880 8)))
              ((symbol-function 'emacs-window-layout-frame)
               (lambda (&rest args) (setq call args))))
      (nelisp-gui-win32--sync-minibuffer-window-layout)
      (should (equal call '(110 21 3 1 880 8)))
      ;; An absent mini is left absent during idle rendering.
      (setq call nil emacs-minibuffer--window nil)
      (nelisp-gui-win32--sync-minibuffer-window-layout)
      (should-not call))))

(ert-deftest nelisp-gui-win32-restores-the-scroll-bar-parameter ()
  "Leaving the frontend restores the frame's own parameter, or removes it."
  (let* ((emacs-frame--registry (copy-sequence emacs-frame--registry))
         (frame (emacs-frame-make-frame '((width . 80) (height . 24)))))
    (emacs-frame-set-frame-parameter frame 'vertical-scroll-bars 'right)
    (nelisp-gui-win32--restore-scroll-bar-parameter
     frame '(vertical-scroll-bars . left))
    (should (eq 'left (emacs-frame-frame-parameter
                       frame 'vertical-scroll-bars)))
    (nelisp-gui-win32--restore-scroll-bar-parameter frame nil)
    (should-not (assq 'vertical-scroll-bars
                      (emacs-frame-frame-parameters frame)))))

(provide 'nelisp-gui-win32-layout-test)
;;; nelisp-gui-win32-layout-test.el ends here
