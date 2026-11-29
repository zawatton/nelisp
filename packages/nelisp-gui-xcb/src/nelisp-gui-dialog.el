;;; nelisp-gui-dialog.el --- GTK file dialog for the XCB frontend -*- lexical-binding: t; -*-

;; GNU's GTK build answers `x-file-dialog' with a GtkFileChooserDialog
;; (gtkutil.c xg_get_file_with_chooser), which `read-file-name' uses when a
;; command was invoked from a menu or tool bar with the mouse and
;; `use-dialog-box' is non-nil.  This builds the same dialog through GTK
;; widgets that need no variadic calls: a GtkDialog holding a
;; GtkFileChooserWidget with Cancel/OK buttons, run modally.

(require 'nelisp-gui-xcb)

(defconst nelisp-gui-dialog--response-ok -5)
(defconst nelisp-gui-dialog--response-cancel -6)
(defconst nelisp-gui-dialog--response-delete -4)

(defun nelisp-gui-dialog--cstring-call (name signature first string &rest rest)
  "Call GTK NAME with FIRST, STRING as a temporary UTF-8 C string, and REST."
  (let ((owner (nl-ffi-memory-cstring (encode-coding-string string 'utf-8 t))))
    (unwind-protect
        (apply #'nelisp-gui-xcb-call name signature first
               (nl-ffi-memory-address owner) rest)
      (nl-ffi-memory-release owner))))

(defun nelisp-gui-dialog--gtk-ready-p ()
  "Initialize GTK through the menu bar's initializer; non-nil when usable."
  (and (fboundp 'nelisp-gui-menu-bar--gtk-init)
       (nelisp-gui-menu-bar--gtk-init)))

(defun nelisp-gui-dialog--pump ()
  "Let GTK process pending events, e.g. to unmap a destroyed dialog."
  (let ((n 0))
    (while (and (< n 200)
                (= 1 (nelisp-gui-xcb-call "gtk_events_pending" [:sint32])))
      (nelisp-gui-xcb-call "gtk_main_iteration_do" [:sint32 :sint32] 0)
      (setq n (1+ n)))))

(defun nelisp-gui-dialog-file (prompt dir &optional default-filename mustmatch only-dir-p)
  "GNU `x-file-dialog' through a GTK file chooser.
Return the chosen file name; signal `quit' when the dialog is cancelled,
as xfns.c Fx_file_dialog does."
  (unless (nelisp-gui-dialog--gtk-ready-p)
    (error "GTK file dialog is not available"))
  (let* ((action (cond (only-dir-p 2) (mustmatch 0) (t 1)))
         (dialog (nelisp-gui-xcb-call "gtk_dialog_new" [:pointer]))
         (chooser (nelisp-gui-xcb-call "gtk_file_chooser_widget_new" [:pointer :sint32] action))
         (content (nelisp-gui-xcb-call "gtk_dialog_get_content_area" [:pointer :pointer] dialog))
         (dir (and dir (expand-file-name dir)))
         (result nil))
    (unwind-protect
        (progn
          (nelisp-gui-dialog--cstring-call "gtk_window_set_title" [:void :pointer :pointer]
                                           dialog (or prompt ""))
          (nelisp-gui-xcb-call "gtk_window_set_modal" [:void :pointer :sint32] dialog 1)
          (nelisp-gui-xcb-call "gtk_window_set_position" [:void :pointer :sint32] dialog 1)
          (nelisp-gui-xcb-call "gtk_window_set_default_size" [:void :pointer :sint32 :sint32]
                               dialog 800 600)
          (nelisp-gui-xcb-call "gtk_box_pack_start"
                               [:void :pointer :pointer :sint32 :sint32 :uint32]
                               content chooser 1 1 0)
          (nelisp-gui-dialog--cstring-call "gtk_dialog_add_button" [:pointer :pointer :pointer :sint32]
                                           dialog "_Cancel" nelisp-gui-dialog--response-cancel)
          (nelisp-gui-dialog--cstring-call "gtk_dialog_add_button" [:pointer :pointer :pointer :sint32]
                                           dialog (if (= action 1) "_Save" "_OK")
                                           nelisp-gui-dialog--response-ok)
          (nelisp-gui-xcb-call "gtk_dialog_set_default_response" [:void :pointer :sint32]
                               dialog nelisp-gui-dialog--response-ok)
          (when (= action 1)
            (nelisp-gui-xcb-call "gtk_file_chooser_set_do_overwrite_confirmation"
                                 [:void :pointer :sint32] chooser 1))
          (when (and dir (file-directory-p dir))
            (nelisp-gui-dialog--cstring-call "gtk_file_chooser_set_current_folder"
                                             [:sint32 :pointer :pointer] chooser dir))
          (when (and default-filename (not only-dir-p))
            (let ((full (expand-file-name default-filename dir)))
              (cond
               ((file-exists-p full)
                (nelisp-gui-dialog--cstring-call "gtk_file_chooser_set_filename"
                                                 [:sint32 :pointer :pointer] chooser full))
               ((= action 1)
                (nelisp-gui-dialog--cstring-call "gtk_file_chooser_set_current_name"
                                                 [:void :pointer :pointer] chooser
                                                 (file-name-nondirectory default-filename))))))
          (nelisp-gui-xcb-call "gtk_widget_show_all" [:void :pointer] dialog)
          (let ((response (nelisp-gui-xcb-call "gtk_dialog_run" [:sint32 :pointer] dialog)))
            (when (= response nelisp-gui-dialog--response-ok)
              (let ((name (nelisp-gui-xcb-call "gtk_file_chooser_get_filename"
                                               [:pointer :pointer] chooser)))
                (when (> name 0)
                  (setq result (decode-coding-string (nl-ffi-get-string name) 'utf-8))
                  (nelisp-gui-xcb-call "g_free" [:void :pointer] name))))))
      (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer] dialog)
      (nelisp-gui-dialog--pump))
    (when (boundp 'nelisp-gui-frontend--paint-needed)
      (setq nelisp-gui-frontend--paint-needed t))
    (if result
        (if (and only-dir-p (not (string-suffix-p "/" result)))
            (file-name-as-directory result)
          result)
      (signal 'quit nil))))

(defun nelisp-gui-dialog-install ()
  "Make `x-file-dialog' use the GTK file chooser in this XCB session."
  (defalias 'x-file-dialog #'nelisp-gui-dialog-file))

(provide 'nelisp-gui-dialog)
;;; nelisp-gui-dialog.el ends here
