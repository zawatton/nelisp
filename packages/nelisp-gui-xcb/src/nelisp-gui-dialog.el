;;; nelisp-gui-dialog.el --- GTK file dialog for the XCB frontend -*- lexical-binding: t; -*-

;; GNU's GTK build answers `x-file-dialog' with a GtkFileChooserDialog
;; (gtkutil.c xg_get_file_with_chooser), which `read-file-name' uses when a
;; command was invoked from a menu or tool bar with the mouse and
;; `use-dialog-box' is non-nil.  This builds the same dialog through GTK
;; widgets that need no variadic calls: a GtkDialog holding a
;; GtkFileChooserWidget with Cancel/OK buttons, run modally.

(require 'nelisp-gui-xcb)
(require 'nelisp-gui-menu)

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
          ;; xfns.c Fx_file_dialog passes a string DEFAULT-FILENAME in place
          ;; of DIR; gtkutil.c expands a relative one against
          ;; `default-directory' and selects it, or opens its directory,
          ;; also for a directory-only chooser.
          (let ((default (and (stringp default-filename)
                              (expand-file-name default-filename))))
            (cond
             ((and default (file-directory-p default))
              (nelisp-gui-dialog--cstring-call "gtk_file_chooser_set_current_folder"
                                               [:sint32 :pointer :pointer] chooser default))
             ((and default (file-exists-p default))
              (nelisp-gui-dialog--cstring-call "gtk_file_chooser_set_filename"
                                               [:sint32 :pointer :pointer] chooser default))
             (default
              (let ((parent (file-name-directory default)))
                (when (and parent (file-directory-p parent))
                  (nelisp-gui-dialog--cstring-call "gtk_file_chooser_set_current_folder"
                                                   [:sint32 :pointer :pointer] chooser parent)))
              (when (= action 1)
                (nelisp-gui-dialog--cstring-call "gtk_file_chooser_set_current_name"
                                                 [:void :pointer :pointer] chooser
                                                 (file-name-nondirectory default))))
             ((and dir (file-directory-p dir))
              (nelisp-gui-dialog--cstring-call "gtk_file_chooser_set_current_folder"
                                               [:sint32 :pointer :pointer] chooser dir))))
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

(defun nelisp-gui-dialog-popup (position contents &optional header)
  "GNU `x-popup-dialog' through a GTK dialog (gtkutil.c create_dialog).
CONTENTS is (TITLE ITEM...); an ITEM is (STRING . VALUE) for a button,
a bare STRING for an inactive button, or nil (ignored here).  Return the
VALUE of the chosen button; closing the dialog signals `quit', as
xmenu.c does.  POSITION only selects the frame, which has one window here."
  ;; menu.c: POSITION t means the mouse frame; otherwise a window, a frame
  ;; or a mouse event naming one.  This frontend has one frame.
  (unless (or (eq position t) (windowp position) (framep position)
              (and (consp position) (consp (cdr-safe position))))
    (signal 'wrong-type-argument (list 'windowp position)))
  (unless (and (consp contents) (stringp (car contents)))
    (signal 'wrong-type-argument (list 'stringp (car-safe contents))))
  (unless (nelisp-gui-dialog--gtk-ready-p)
    (error "GTK dialog is not available"))
  (let* ((dialog (nelisp-gui-xcb-call "gtk_dialog_new" [:pointer]))
         (content (nelisp-gui-xcb-call "gtk_dialog_get_content_area"
                                       [:pointer :pointer] dialog))
         (label (nelisp-gui-menu-bar--gtk-string "gtk_label_new" (car contents)))
         (values nil) (index 0) (chosen nil) (answered nil))
    (unwind-protect
        (progn
          (nelisp-gui-dialog--cstring-call "gtk_window_set_title" [:void :pointer :pointer]
                                           dialog (if header "Information" "Question"))
          (nelisp-gui-xcb-call "gtk_window_set_modal" [:void :pointer :sint32] dialog 1)
          (nelisp-gui-xcb-call "gtk_window_set_position" [:void :pointer :sint32] dialog 1)
          (dolist (edge '("start" "end" "top" "bottom"))
            (nelisp-gui-xcb-call (concat "gtk_widget_set_margin_" edge)
                                 [:void :pointer :sint32] label 12))
          (nelisp-gui-xcb-call "gtk_box_pack_start"
                               [:void :pointer :pointer :sint32 :sint32 :uint32]
                               content label 1 1 0)
          (dolist (item (cdr contents))
            (cond
             ((and (consp item) (stringp (car item)))
              (nelisp-gui-dialog--cstring-call "gtk_dialog_add_button"
                                               [:pointer :pointer :pointer :sint32]
                                               dialog (car item) index)
              (push (cons index (cdr item)) values)
              (setq index (1+ index)))
             ((stringp item)
              (let ((button (nelisp-gui-dialog--cstring-call
                             "gtk_dialog_add_button" [:pointer :pointer :pointer :sint32]
                             dialog item index)))
                (nelisp-gui-xcb-call "gtk_widget_set_sensitive" [:void :pointer :sint32]
                                     button 0))
              (setq index (1+ index)))))
          (nelisp-gui-xcb-call "gtk_widget_show_all" [:void :pointer] dialog)
          (let ((response (nelisp-gui-xcb-call "gtk_dialog_run" [:sint32 :pointer] dialog)))
            (when (assq response values)
              (setq chosen (cdr (assq response values)) answered t))))
      (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer] dialog)
      (nelisp-gui-dialog--pump))
    (when (boundp 'nelisp-gui-frontend--paint-needed)
      (setq nelisp-gui-frontend--paint-needed t))
    (if answered chosen (signal 'quit nil))))

(defun nelisp-gui-dialog-install ()
  "Make `x-file-dialog' and `x-popup-dialog' use GTK in this XCB session."
  (defalias 'x-file-dialog #'nelisp-gui-dialog-file)
  (defalias 'x-popup-dialog #'nelisp-gui-dialog-popup))

(provide 'nelisp-gui-dialog)
;;; nelisp-gui-dialog.el ends here
