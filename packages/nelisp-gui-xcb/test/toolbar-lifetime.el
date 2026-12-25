;;; toolbar-lifetime.el --- GTK toolbar widget lifetime regression -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(defvar nelisp-gui-toolbar--state nil)

(defconst toolbar-lifetime-test--source
  (expand-file-name "../src/nelisp-gui-toolbar.el"
                    (file-name-directory load-file-name)))

(with-temp-buffer
  (insert-file-contents toolbar-lifetime-test--source)
  (goto-char (point-min))
  (let (form)
    (condition-case nil
        (while t
          (setq form (read (current-buffer)))
          (when (and (eq (car-safe form) 'defun)
                     (eq (cadr form) 'nelisp-gui-toolbar-paint))
            (eval form t)))
      (end-of-file nil))))

(ert-deftest toolbar-paint-uses-widget-after-layout-refresh ()
  (let* ((state-a (vector 'root-a 'toolbar-a nil 32 1 'signature-a))
         (state-b (vector 'root-b 'toolbar-b nil 36 1 'signature-b))
         (signature-changed nil)
         (drawn-widget nil)
         (ensure-count 0)
         (nelisp-gui-toolbar--state nil))
    (cl-letf (((symbol-function 'emacs-frame-selected-frame)
               (lambda () 'frame))
              ((symbol-function 'emacs-frame-frame-pixel-width)
               (lambda (_frame) 640))
              ((symbol-function 'emacs-frame-tool-bar-lines)
               (lambda (_frame) 1))
              ((symbol-function 'nelisp-gui-toolbar--ensure)
               (lambda ()
                 (setq ensure-count (1+ ensure-count)
                       nelisp-gui-toolbar--state
                       (if signature-changed state-b state-a))))
              ((symbol-function 'nelisp-gui-toolbar-layout)
               (lambda (_width _top)
                 ;; Model an effective-map change between paint's ensure and
                 ;; layout's ensure, which destroys A and installs B.
                 (setq signature-changed t)
                 (funcall (symbol-function 'nelisp-gui-toolbar--ensure))
                 36))
              ((symbol-function 'nelisp-gui-xcb-call)
               (lambda (name _signature &rest arguments)
                 (when (equal name "gtk_widget_draw")
                   (setq drawn-widget (car arguments)))
                 0)))
      (nelisp-gui-toolbar-paint [nil cairo-context] 0)
      (should (= ensure-count 1))
      (should (eq drawn-widget 'toolbar-b)))))

(provide 'toolbar-lifetime)
;;; toolbar-lifetime.el ends here
