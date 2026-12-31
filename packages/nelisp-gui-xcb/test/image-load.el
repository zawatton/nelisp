;;; image-load.el --- Unit checks of file and :data images -*- lexical-binding: t; -*-

;; Run from the tree root over a standalone runtime, without a display:
;;   $NELISP_BIN -L packages/emacs-lib-core/src -L packages/nl-ffi/src \
;;     -L packages/nl-libffi/src -l packages/nelisp-gui-xcb/test/image-load.el
;; With IMAGE_LOAD_NEGATIVE set, one expectation is wrong on purpose and the
;; run must fail.

(require 'nl-ffi-memory)
(require 'emacs-cc-image-1)
(unless (boundp 'mode-line-format) (defvar mode-line-format nil))
(unless (boundp 'header-line-format) (defvar header-line-format nil))
(require 'emacs-redisplay)
(load (expand-file-name "packages/nelisp-gui-xcb/src/nelisp-gui-pango.el") nil t)

(defvar image-load-failures 0)
(defvar image-load-count 0)
(defvar image-load-messages nil)

(defun image-load-test (name expected actual)
  (setq image-load-count (1+ image-load-count))
  (unless (equal expected actual)
    (setq image-load-failures (1+ image-load-failures))
    (princ (format "FAIL %s: expected %S, got %S\n" name expected actual))))

(setq emacs-cc-image-1-background-function (lambda () '(255 255 255)))
(defalias 'message
  (lambda (format &rest arguments)
    (push (apply #'format format arguments) image-load-messages)
    nil))

(let* ((file (make-temp-file "image-load" nil ".svg"
                             "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"40\" height=\"30\"/>"))
       (spec (list 'image :type 'svg :file file))
       (missing (list 'image :type 'png :file "/nonexistent/missing.png"))
       (bad (list 'image :type 'png :data "not a PNG"))
       (metrics (lambda (s) (emacs-cc-image-1-image-metrics s 13 3 8))))
  (image-load-test "size" (if (getenv "IMAGE_LOAD_NEGATIVE") '(41 30) '(40 30))
                   (butlast (funcall metrics spec) 5))
  (image-load-test "scale" '(80 60)
                   (butlast (funcall metrics (append spec '(:scale 2))) 5))
  (image-load-test "max width" '(20 15)
                   (butlast (funcall metrics (append spec '(:max-width 20))) 5))
  (image-load-test "margin" '(46 40)
                   (butlast (funcall metrics (append spec '(:margin (3 . 5)))) 5))
  (image-load-test "missing box" '(30 30) (butlast (funcall metrics missing) 5))
  (funcall metrics missing)
  (image-load-test "missing reported once" 1 (length image-load-messages))
  (setq image-load-messages nil)
  (funcall metrics bad)
  (image-load-test "not a PNG" t
                   (and (string-match-p "Not a PNG image"
                                        (car image-load-messages))
                        t))
  (let ((max-image-size 8))
    (setq image-load-messages nil)
    (funcall metrics (append spec '(:ascent 100)))
    (image-load-test "too large" t
                     (and (string-match-p "Invalid image size"
                                          (car image-load-messages))
                          t)))
  (let ((before (hash-table-count emacs-cc-image-1--images)))
    (emacs-cc-image-1--evict (+ (float-time) 1000))
    (image-load-test "eviction" '(t 0)
                     (list (> before 0)
                           (hash-table-count emacs-cc-image-1--images))))
  (delete-file file))

(princ (format "%s image-load: %d checks, %d failures\n"
               (if (zerop image-load-failures) "PASS" "FAIL")
               image-load-count image-load-failures))
(kill-emacs (if (zerop image-load-failures) 0 1))
;;; image-load.el ends here
