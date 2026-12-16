;;; ir-gelc-row.el --- Cold GUI sidecar load fixture -*- lexical-binding: t; -*-

(defun selfgate-gelc (n)
  "Load the GUI Pango sidecar without opening a display, N times."
  (let* ((root (or (getenv "NELISP_HOME") default-directory))
         (load-prefer-newer t))
    ;; Pinned binaries live outside their source checkout.
    (nemacs-main--relocate-load-path root)
    (let ((load-path
           (cons (expand-file-name "packages/nelisp-gui-xcb/src" root) load-path)))
      (dotimes (_ n)
        (load "nelisp-gui-pango" nil t)
        (unless (fboundp 'nelisp-gui-pango-row)
          (error "GUI Pango definitions missing"))
        (setq selfgate-sink t))))
  (princ "IR-ROW-COMPLETE\n"))
