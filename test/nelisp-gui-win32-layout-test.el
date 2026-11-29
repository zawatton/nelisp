;;; nelisp-gui-win32-layout-test.el --- Win32 layout unit tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(defvar nelisp-gui-win32--scrollbar-width nil)
(defvar scroll-bar-mode nil)
(defvar initial-frame-alist nil)
(defvar default-frame-alist nil)
(defvar default-frame-scroll-bars nil)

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
                 nelisp-gui-win32--mode-line-pixel-y
                 nelisp-gui-win32--glyph-column-pixel-x
                 nelisp-gui-win32--echo-segment
                 nelisp-gui-win32--scrollbars-enabled-p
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
                                 nelisp-gui-win32--footer-logical-row-offset
                                 nelisp-gui-win32--footer-native-row-adjustment))))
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
  (let ((edges '(0 3 80 26)) (frame-height 23))
    (cl-letf (((symbol-function 'emacs-frame-frame-char-height)
               (lambda (_frame) 16))
              ((symbol-function 'emacs-frame-height)
               (lambda (_frame) frame-height))
              ((symbol-function 'emacs-window-window-edges)
               (lambda (_window) edges))
              ((symbol-function 'emacs-frame-pixels-body-y)
               (lambda (row _frame) (- (* row 16) 12))))
      ;; The main mode row and detached echo row map to the physical slots
      ;; after the two shared footer rows at both tested frame heights.
      (should (= (nelisp-gui-win32--mode-line-pixel-y 24 'window 'frame)
                 402))
      (should (= (nelisp-gui-win32--native-detached-row-y 25 25 'frame)
                 418))
      ;; C-x 3 side-by-side leaves share the same lower mode-line Y.
      (setq edges '(0 3 40 26))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 24 'left 'frame)
                 402))
      (setq edges '(40 3 80 26))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 24 'right 'frame)
                 402))
      (setq frame-height 35)
      (setq edges '(0 3 80 36))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 34 'window 'frame)
                 562))
      (should (= (nelisp-gui-win32--native-detached-row-y 35 35 'frame)
                 578))
      ;; C-x 2 preserves the upper leaf's prior mode-line origin while its
      ;; bottom leaf and detached echo keep the corrected footer positions.
      (setq frame-height 23)
      (setq edges '(0 3 40 14))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 13 'window 'frame)
                 220))
      (setq edges '(0 14 40 26))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 24 'window 'frame)
                 402))
      (setq frame-height 35)
      (setq edges '(0 3 40 19))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 18 'window 'frame)
                 300))
      (setq edges '(0 19 40 36))
      (should (= (nelisp-gui-win32--mode-line-pixel-y 34 'window 'frame)
                 562)))))

(ert-deftest nelisp-gui-win32-nlg5-preserves-footer-and-minibuffer-x ()
  (cl-letf (((symbol-function 'emacs-frame-frame-char-width)
             (lambda (_frame) 8)))
    (should (= (nelisp-gui-win32--glyph-column-pixel-x 0 'frame nil) 7))
    (should (= (nelisp-gui-win32--glyph-column-pixel-x 3 'frame nil) 31))
    (should (= (nelisp-gui-win32--glyph-column-pixel-x 0 'frame t) 12))
    (should (= (nelisp-gui-win32--glyph-column-pixel-x 3 'frame t) 36))))

(ert-deftest nelisp-gui-win32-scrollbar-snapshot-matches-native-geometry ()
  (let ((window 'body) (edges '(0 3 80 26)) (id 123) (frame-params nil))
    (let ((nelisp-gui-win32--scrollbar-width 'width-export))
    (cl-letf (((symbol-function 'emacs-window-p) (lambda (w) (eq w window)))
              ((symbol-function 'emacs-window-leaf-p) (lambda (_w) t))
              ((symbol-function 'emacs-window-window-parameter) (lambda (&rest _) nil))
              ((symbol-function 'emacs-window-window-edges) (lambda (_w) edges))
              ((symbol-function 'emacs-window-id) (lambda (_w) id))
              ((symbol-function 'emacs-window-window-buffer) (lambda (_w) 'buffer))
              ((symbol-function 'emacs-window-window-start) (lambda (_w) 1))
              ((symbol-function 'emacs-window-window-end) (lambda (_w) 6))
              ((symbol-function 'window-body-height) (lambda (_w) 23))
              ((symbol-function 'emacs-frame-width) (lambda (_f) 80))
              ((symbol-function 'emacs-frame-height) (lambda (_f) 27))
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
                      'frame (list window) '(673 436 8 16 36))
                     '((123 656 36 673 404 0 1000 5 0 3)
                       (-2147483648 656 420 673 436 0 0 1 0 1))))
      (setq edges '(0 3 40 26) id 124)
      (should (equal (car (nelisp-gui-win32--scrollbar-records
                           'frame (list window) '(673 436 8 16 36)))
                     '(124 320 36 337 404 0 1000 5 0 3)))
      (setq edges '(0 3 40 14))
      (should (equal (car (nelisp-gui-win32--scrollbar-records
                           'frame (list window) '(673 436 8 16 36)))
                     '(124 320 36 337 196 0 1000 5 0 3)))
      (cl-letf (((symbol-function 'emacs-frame-frame-parameter)
                 (lambda (_f _parameter) nil)))
        (let ((scroll-bar-mode nil))
          (should-not (nelisp-gui-win32--scrollbars-enabled-p 'frame))
          (should-not (nelisp-gui-win32--scrollbar-records
                       'frame (list window) '(673 436 8 16 36)))))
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

(provide 'nelisp-gui-win32-layout-test)
;;; nelisp-gui-win32-layout-test.el ends here
