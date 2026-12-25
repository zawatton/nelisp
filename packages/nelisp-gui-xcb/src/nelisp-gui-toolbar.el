;;; nelisp-gui-toolbar.el --- Native GTK toolbar for the XCB frontend -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-gui-xcb)
(require 'emacs-frame)
(require 'emacs-keymap)
(require 'emacs-command-loop)
(require 'cl-lib)
(require 'emacs-cc-xsettings-1)

(declare-function ptr-read-u32 "ext:nelisp" (address &optional offset))

(defvar nelisp-gui-toolbar--gtk-initialized nil)
(defvar nelisp-gui-toolbar--state nil
  "Process-local GTK3 offscreen toolbar and its current shared item model.")
;; Unknown to an Emacs built without a window system.
(defvar tool-bar-map)
(defvar nelisp-gui-frontend--paint-needed)
(defvar nelisp-gui-pango-force-paint)
(defvar nelisp-gui-toolbar--boxes nil
  "Pixel hit rectangles for the last rendered native GTK toolbar.")
(defvar nelisp-gui-toolbar--suppress-release nil)
(defvar nelisp-gui-toolbar--items-cache-context nil)
(defvar nelisp-gui-toolbar--items-cache nil)

(defun nelisp-gui-toolbar--gtk-init ()
  "Initialize GTK3 in this process, after XCB has an active display."
  (unless nelisp-gui-toolbar--gtk-initialized
    (dolist (lib '("libgtk-3.so.0" "libgobject-2.0.so.0")) (ffi:library lib))
    (unless (= 1 (nelisp-gui-xcb-call "gtk_init_check" [:sint32 :pointer :pointer] 0 0))
      (error "GTK3 could not initialize a display for the XCB toolbar"))
    (setq nelisp-gui-toolbar--gtk-initialized t)
    (nelisp-gui-toolbar--install-gtk-stock-map)
    (nelisp-gui-toolbar--read-system-style)))

(defconst nelisp-gui-toolbar--x-win-symbols
  '(x-gtk-stock-map icon-map-list x-gtk-stock-cache x-gtk-map-stock)
  "GNU term/x-win.el definitions a GTK build has when its tool bar is made.")

(defun nelisp-gui-toolbar--install-gtk-stock-map ()
  "Evaluate GNU's x-win.el stock icon map forms, as a GTK GNU Emacs has them.
The definitions are kept only when every form evaluates; a partial load is
undone so a later call can retry."
  (unless (fboundp 'x-gtk-map-stock)
    (let ((file (locate-file "term/x-win.el" load-path)))
      (when file
        (condition-case err
            (let ((forms nil))
              (with-temp-buffer
                (insert-file-contents file)
                (goto-char (point-min))
                (let ((wanted (copy-sequence nelisp-gui-toolbar--x-win-symbols))
                      form)
                  (while (and wanted
                              (setq form (condition-case nil
                                             (read (current-buffer))
                                           (end-of-file nil))))
                    (when (and (consp form)
                               (memq (car form) '(defcustom defconst defun))
                               (memq (cadr form) wanted))
                      (setq wanted (delq (cadr form) wanted))
                      (push form forms)))
                  (when wanted
                    (error "x-win.el lacks %S" wanted))))
              (condition-case err2
                  (dolist (form (nreverse forms)) (eval form t))
                (error
                 (dolist (symbol nelisp-gui-toolbar--x-win-symbols)
                   (fmakunbound symbol)
                   (makunbound symbol))
                 (signal (car err2) (cdr err2)))))
          (error (message "nelisp-gui-toolbar: x-win stock map: %s"
                          (error-message-string err))))))))

(defun nelisp-gui-toolbar--read-system-style ()
  "Read GSettings toolbar-style as GNU's xsettings.c does at startup.
The key is read only when the schema exists and has it, as GLib aborts
the process on a missing key."
  (condition-case nil
      (progn
        (ffi:library "libgio-2.0.so.0")
        (let (schema-owner key-owner)
          (unwind-protect
              (progn
                (setq schema-owner (nl-ffi-memory-cstring "org.gnome.desktop.interface")
                      key-owner (nl-ffi-memory-cstring "toolbar-style"))
                (let* ((schema-name (nl-ffi-memory-address schema-owner))
                       (key (nl-ffi-memory-address key-owner))
                       (source (nelisp-gui-xcb-call
                                "g_settings_schema_source_get_default" [:pointer]))
                       (schema (and (> source 0)
                                    (nelisp-gui-xcb-call
                                     "g_settings_schema_source_lookup"
                                     [:pointer :pointer :pointer :sint32]
                                     source schema-name 1)))
                       (has-key nil))
                  (when (and schema (> schema 0))
                    (setq has-key (/= 0 (nelisp-gui-xcb-call
                                         "g_settings_schema_has_key"
                                         [:sint32 :pointer :pointer] schema key)))
                    (nelisp-gui-xcb-call "g_settings_schema_unref" [:void :pointer] schema))
                  (when has-key
                    (let ((settings (nelisp-gui-xcb-call
                                     "g_settings_new" [:pointer :pointer] schema-name)))
                      (when (> settings 0)
                        (unwind-protect
                            (let ((value (nelisp-gui-xcb-call
                                          "g_settings_get_string"
                                          [:pointer :pointer :pointer] settings key)))
                              (when (> value 0)
                                (unwind-protect
                                    (setq emacs-cc-xsettings-1-system-tool-bar-style
                                          (cdr (assoc (nl-ffi-get-string value)
                                                      '(("both" . both)
                                                        ("both-horiz" . both-horiz)
                                                        ("icons" . image)
                                                        ("text" . text)))))
                                  (nelisp-gui-xcb-call "g_free" [:void :pointer] value))))
                          (nelisp-gui-xcb-call "g_object_unref" [:void :pointer]
                                               settings)))))))
            (when schema-owner (nl-ffi-memory-release schema-owner))
            (when key-owner (nl-ffi-memory-release key-owner)))))
    (error nil)))

(defun nelisp-gui-toolbar--image-specs (form)
  "Read literal image specs nested within GNU IMAGE expression FORM."
  (cond
   ((and (consp form) (eq (car form) 'quote)
         (listp (cadr form)) (plist-get (cadr form) :type))
    (list (cadr form)))
   ((and (consp form) (eq (car form) 'quote) (listp (cadr form)))
    (cadr form))
   ((consp form)
    (apply #'append (mapcar #'nelisp-gui-toolbar--image-specs form)))
   (t nil)))

(defvar nelisp-gui-toolbar--active-home (getenv "NELISP_HOME")
  "The process NELISP_HOME captured before GUI redisplay begins.")
(defvar nelisp-gui-toolbar--trace-enabled (getenv "NELISP_GUI_TOOLBAR_TRACE")
  "Whether toolbar tracing was enabled when the GUI package loaded.")

(defun nelisp-gui-toolbar--image-file (image)
  "Resolve a real GNU image asset without invoking native image APIs."
  (let* ((specs (nelisp-gui-toolbar--image-specs image))
         (spec (or (cl-find-if (lambda (entry)
                                 (and (eq (plist-get entry :type) 'xpm)
                                      (not (string-prefix-p "low-color/"
                                                            (or (plist-get entry :file) "")))))
                               specs)
                   (cl-find-if (lambda (entry) (eq (plist-get entry :type) 'xpm)) specs)
                   (cl-find-if (lambda (entry) (memq (plist-get entry :type) '(png pbm xbm))) specs)))
         (name (and spec (plist-get spec :file)))
         (data-images (and (boundp 'data-directory)
                           (expand-file-name "images/" data-directory)))
         (active-images (and nelisp-gui-toolbar--active-home
                             (expand-file-name "vendor/emacs-etc/images/"
                                               nelisp-gui-toolbar--active-home)))
         (directories
          (append
           ;; Preserve user image-load-path entries while ignoring its stale
           ;; serialized copy of `data-directory'; the active lane supplies
           ;; its matching GNU vendor assets below.
           (and (boundp 'image-load-path)
                (cl-remove-if (lambda (directory)
                                (or (eq directory 'data-directory)
                                    (and data-images (stringp directory)
                                         (equal (expand-file-name directory)
                                                data-images))))
                              image-load-path))
           (and active-images (list active-images))
           (and data-images (list data-images))
           '("vendor/emacs-etc/images/"))))
    (when (stringp name)
      (or (and (fboundp 'locate-file) (locate-file name directories))
          (let (found)
            (dolist (directory directories)
              (let ((path (expand-file-name name directory)))
                (when (and (null found) (file-exists-p path)) (setq found path))))
            found)))))

(defun nelisp-gui-toolbar--icon-map-stock (file)
  "Map image FILE through GNU's `icon-map-list' rules."
  (when (stringp file)
    (if (fboundp 'x-gtk-map-stock)
        (x-gtk-map-stock file)
      (let* ((file-sans (file-name-sans-extension file))
             (key (and (string-match "/\\([^/]+/[^/]+/[^/]+\\)$" file-sans)
                       (match-string 1 file-sans)))
             (maps (and (boundp 'icon-map-list) icon-map-list))
             value)
        (while (and (null value) maps)
          (let* ((entry (pop maps))
                 (map (if (symbolp entry)
                          (and (boundp entry) (symbol-value entry))
                        entry)))
            (when (listp map)
              (setq value (assoc-string (or key file-sans) map)))))
        (cdr value)))))

(defun nelisp-gui-toolbar--icon-names (file)
  "Return mapped GTK icon names for image FILE, in GNU's preference order.
GNU's map keys are the last three path components, such as
\"etc/images/new\"; NeLisp's data directory is named emacs-etc, so its
image paths are mapped as the GNU installation would spell them."
  (let ((mapping (nelisp-gui-toolbar--icon-map-stock
                  (and (stringp file)
                       (replace-regexp-in-string
                        "/emacs-etc/images/" "/etc/images/" file t t)))))
    (cond ((stringp mapping) (list mapping))
          ((consp mapping) (cl-remove-if-not #'stringp mapping)))))

(defun nelisp-gui-toolbar--style ()
  "Return the effective GTK tool-bar style using GNU's system default."
  (let ((style (if (fboundp 'tool-bar-get-system-style)
                   (tool-bar-get-system-style)
                 (and (boundp 'tool-bar-style) tool-bar-style))))
    (if (memq style '(image text both both-horiz text-image-horiz))
        style
      'image)))

(defun nelisp-gui-toolbar--label (event caption props style)
  "Return the GTK label for EVENT and CAPTION under STYLE and PROPS."
  (let* ((explicit (plist-member props :label))
         (label (if explicit
                    (let ((value (plist-get props :label)))
                      (if (stringp value) value "!!?GARBLED ITEM?!!"))
                  (let* ((raw (if (stringp caption)
                                  caption
                                (if (symbolp event) (symbol-name event) "")))
                         (size (if (and (boundp 'tool-bar-max-label-size)
                                        (integerp tool-bar-max-label-size))
                                   tool-bar-max-label-size 14)))
                    (setq raw (replace-regexp-in-string "\\.+\\'" "" raw)
                          raw (upcase-initials
                               (replace-regexp-in-string "-" " " raw)))
                    (if (<= (length raw) (max 0 size)) raw "")))))
    (unless (or (eq style 'image)
                (and (plist-get props :vert-only)
                     (memq style '(both-horiz text-image-horiz))))
      label)))

(defun nelisp-gui-toolbar--separator-p (binding)
  "Return non-nil if BINDING is any GNU tool-bar separator form."
  (or (eq binding 'separator)
      (eq binding 'menu-bar-separator)
      (and (stringp binding) (string-prefix-p "--" binding))
      (and (consp binding) (stringp (car binding))
           (string-prefix-p "--" (car binding)))
      (and (consp binding) (eq (car binding) 'menu-item)
           (stringp (nth 1 binding))
           (string-prefix-p "--" (nth 1 binding)))))

(defun nelisp-gui-toolbar--source-image (event binding)
  "Return EVENT's genuine GNU image file, preferring its active map entry."
  (let* ((props (nthcdr 3 binding))
         (image (plist-get props :image))
         (source-map (and (boundp 'tool-bar-map)
                          (if (and (boundp 'tool-bar-always-show-default)
                                   tool-bar-always-show-default)
                              (default-value 'tool-bar-map)
                            tool-bar-map)))
         (source (and (listp source-map) (assq event source-map)))
         (source-image (and (consp source) (eq (cadr source) 'menu-item)
                            (plist-get (nthcdr 4 source) :image))))
    (or (nelisp-gui-toolbar--image-file image)
        (nelisp-gui-toolbar--image-file source-image))))

(defun nelisp-gui-toolbar--image-free-map (map)
  "Copy GNU toolbar MAP while leaving image evaluation to the native provider."
  (mapcar
   (lambda (binding)
     (if (and (consp binding) (eq (cadr binding) 'menu-item))
         (let* ((copy (copy-sequence binding))
                (props (nthcdr (if (consp (nth 4 copy)) 5 4) copy)))
           (when (plist-member props :image) (plist-put props :image nil))
           copy)
       binding))
   map))

(defun nelisp-gui-toolbar--source-map ()
  "Return the source tool-bar map selected for the current buffer."
  (if (and (boundp 'tool-bar-always-show-default)
           tool-bar-always-show-default)
      (default-value 'tool-bar-map)
    tool-bar-map))

(defun nelisp-gui-toolbar-keymap ()
  "Return GNU's active toolbar keymap with native image evaluation skipped."
  (when (and (boundp 'tool-bar-mode) tool-bar-mode
             (fboundp 'tool-bar-make-keymap-1))
    (tool-bar-make-keymap-1
     (nelisp-gui-toolbar--image-free-map
      (nelisp-gui-toolbar--source-map)))))

(defun nelisp-gui-toolbar--items-context ()
  "Return cheap state that determines the effective tool-bar items."
  (let* ((window (and (fboundp 'emacs-window-selected-window)
                      (emacs-window-selected-window)))
         (buffer (or (and window (emacs-window-window-buffer window))
                     (current-buffer)))
         (context
          (with-current-buffer buffer
            (vector window buffer
                    (and (fboundp 'current-active-maps)
                         (current-active-maps))
                    (nelisp-gui-toolbar--source-map)
                    (and (boundp 'tool-bar-always-show-default)
                         tool-bar-always-show-default)
                    (and (boundp 'tool-bar-mode) tool-bar-mode)
                    (nelisp-gui-toolbar--style)
                    (and (boundp 'tool-bar-max-label-size)
                         tool-bar-max-label-size)
                    (and (boundp 'emacs-keymap-mutation-epoch)
                         emacs-keymap-mutation-epoch)
                    (buffer-modified-p)
                    ;; Code that pushes onto the map with a raw `setcdr'
                    ;; bypasses the epoch; it still replaces this cell.
                    (cdr-safe (nelisp-gui-toolbar--source-map))))))
    context))

(defun nelisp-gui-toolbar--active-maps-eq-p (left right)
  "Return non-nil when LEFT and RIGHT contain identical map objects."
  (while (and left right (eq (car left) (car right)))
    (setq left (cdr left) right (cdr right)))
  (and (null left) (null right)))

(defun nelisp-gui-toolbar--items-context-equal-p (left right)
  "Compare toolbar contexts without traversing keymap contents."
  (and left right
       (eq (aref left 0) (aref right 0))
       (eq (aref left 1) (aref right 1))
       (nelisp-gui-toolbar--active-maps-eq-p
        (aref left 2) (aref right 2))
       (eq (aref left 3) (aref right 3))
       (eq (aref left 4) (aref right 4))
       (eq (aref left 5) (aref right 5))
       (eq (aref left 6) (aref right 6))
       (equal (aref left 7) (aref right 7))
       (equal (aref left 8) (aref right 8))
       (eq (aref left 9) (aref right 9))
       (eq (aref left 10) (aref right 10))))

(defun nelisp-gui-toolbar--items-uncached ()
  "Build the current effective GNU tool-bar map, including separators."
  (when (and (boundp 'tool-bar-mode) tool-bar-mode
             (fboundp 'tool-bar-make-keymap))
    (let* (;; GNU's builder decides item structure and event bindings.  Its
           ;; image expressions are evaluated through native image APIs that
           ;; are not available in this XCB process; a private copy leaves
           ;; those specs intact in the source map for GTK resolution below.
           (map (nelisp-gui-toolbar-keymap))
           (style (nelisp-gui-toolbar--style))
           items)
      (when (emacs-keymap-keymapp map)
        (emacs-keymap-map-keymap
         (lambda (event binding)
           (cond
            ((nelisp-gui-toolbar--separator-p binding)
             (push (list :event event :separator t) items))
            ((and (consp binding) (eq (car binding) 'menu-item))
             (let* ((caption (nth 1 binding)) (definition (nth 2 binding))
                    (props (nthcdr 3 binding))
                    (label (nelisp-gui-toolbar--label event caption props style))
                    (image (nelisp-gui-toolbar--source-image event binding)))
               ;; Keep :enable and :visible as forms: they are evaluated
               ;; on every redisplay by `nelisp-gui-toolbar--refresh-items',
               ;; like GNU's parse_tool_bar_item, so a cached structure
               ;; never shows stale Cut/Copy/Undo/Save states.
               (push (list :event event :sequence (vector 'tool-bar event)
                           :label label :style style :definition definition
                           :image image
                           :icon-names (nelisp-gui-toolbar--icon-names image)
                           :enable-p (plist-member props :enable)
                           :enable-form (plist-get props :enable)
                           :visible-p (plist-member props :visible)
                           :visible-form (plist-get props :visible)
                           :tooltip (or (plist-get props :label) caption)
                           :help (plist-get props :help))
                     items)))))
         map))
      (nreverse items))))

(defun nelisp-gui-toolbar--refresh-items (raw)
  "Return visible items of RAW with :enabled evaluated in the current state."
  (let (items)
    (dolist (item raw)
      (cond
       ((plist-get item :separator) (push item items))
       ((or (not (plist-get item :visible-p))
            (eval (plist-get item :visible-form)))
        (let* ((form (plist-get item :enable-form))
               (enabled
                (or (not (plist-get item :enable-p))
                    (let ((value (eval form)))
                      (when (and nelisp-gui-toolbar--trace-enabled
                                 (equal (plist-get item :label) "Save"))
                        (let ((window (emacs-window-selected-window)))
                          (princ
                           (format "GUI-TOOLBAR-ENABLE|buffer=%S|file=%S|modified=%S|selected=%S|form=%S|value=%S|\n"
                                   (buffer-name) buffer-file-name (buffer-modified-p)
                                   (and window (emacs-window-window-buffer window))
                                   form value))))
                      value))))
          (push (append (list :enabled enabled) item) items)))))
    (nreverse items)))

(defun nelisp-gui-toolbar--items ()
  "Return effective toolbar items, reusing the keymap walk while GNU update
inputs hold.  :enable and :visible are re-evaluated on every call."
  (let ((context (nelisp-gui-toolbar--items-context)))
    (unless (nelisp-gui-toolbar--items-context-equal-p
             context nelisp-gui-toolbar--items-cache-context)
      (setq nelisp-gui-toolbar--items-cache-context context
            nelisp-gui-toolbar--items-cache
            (nelisp-gui-toolbar--items-uncached)))
    (nelisp-gui-toolbar--refresh-items nelisp-gui-toolbar--items-cache)))

(defun nelisp-gui-toolbar--signature (items)
  "Return stable visible attributes that determine native widget structure."
  (mapcar (lambda (item)
            (list (plist-get item :event) (plist-get item :label)
                  (plist-get item :style) (plist-get item :definition)
                  (plist-get item :image) (plist-get item :icon-names)
                  (plist-get item :separator) (plist-get item :enabled)))
          items))

(defun nelisp-gui-toolbar--gtk-string (name text)
  "Call GTK NAME with TEXT as a temporary UTF-8 C string."
  (let ((owner (nl-ffi-memory-cstring (encode-coding-string text 'utf-8 t))))
    (unwind-protect
        (nelisp-gui-xcb-call name [:pointer :pointer] (nl-ffi-memory-address owner))
      (nl-ffi-memory-release owner))))

(defun nelisp-gui-toolbar--gtk-image-from-icon-name (name size)
  "Create a GTK image for theme icon NAME at GTK toolbar icon SIZE."
  (let ((owner (nl-ffi-memory-cstring (encode-coding-string name 'utf-8 t))))
    (unwind-protect
        (nelisp-gui-xcb-call "gtk_image_new_from_icon_name"
                             [:pointer :pointer :sint32]
                             (nl-ffi-memory-address owner) size)
      (nl-ffi-memory-release owner))))

(defun nelisp-gui-toolbar--gtk-theme-icon-name (toolbar item)
  "Return the first mapped icon name available in TOOLBAR's GTK theme."
  (let* ((screen (nelisp-gui-xcb-call "gtk_widget_get_screen" [:pointer :pointer]
                                      toolbar))
         (theme (and (> screen 0)
                     (nelisp-gui-xcb-call "gtk_icon_theme_get_for_screen"
                                          [:pointer :pointer] screen)))
         (names (plist-get item :icon-names))
         found)
    (when (and (> theme 0) names)
      (catch 'icon-found
        (dolist (candidate names)
          (let* ((name (if (string-prefix-p "n:" candidate)
                           (substring candidate 2)
                         candidate))
                 (owner (nl-ffi-memory-cstring (encode-coding-string name 'utf-8 t))))
            (unwind-protect
                (when (= 1 (nelisp-gui-xcb-call
                            "gtk_icon_theme_has_icon" [:sint32 :pointer :pointer]
                            theme (nl-ffi-memory-address owner)))
                  (setq found name)
                  (throw 'icon-found found))
              (nl-ffi-memory-release owner))))))
    found))

(defun nelisp-gui-toolbar--native-size (widget)
  "Return GTK widget's physical preferred height and scale factor."
  (let ((minimum (nl-ffi-memory-allocate 8)) (natural (nl-ffi-memory-allocate 8)))
    (unwind-protect
        (let* ((minp (nl-ffi-memory-address minimum))
               (natp (nl-ffi-memory-address natural)))
          (nelisp-gui-xcb-call "gtk_widget_get_preferred_size" [:void :pointer :pointer :pointer]
                               widget minp natp)
          (let* ((scale (max 1 (nelisp-gui-xcb-call "gtk_widget_get_scale_factor"
                                                     [:sint32 :pointer] widget)))
                 (height (* (ptr-read-u32 natp 4) scale)))
            (cons height scale)))
      (nl-ffi-memory-release minimum)
      (nl-ffi-memory-release natural))))

(defun nelisp-gui-toolbar--destroy ()
  "Destroy the current offscreen GTK hierarchy and clear its hit map."
  (when nelisp-gui-toolbar--state
    (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer]
                         (aref nelisp-gui-toolbar--state 0)))
  (setq nelisp-gui-toolbar--state nil nelisp-gui-toolbar--boxes nil))

(defun nelisp-gui-toolbar--item-widget (item toolbar)
  "Build GNU's GTK button/eventbox structure for one toolbar ITEM."
  (if (plist-get item :separator)
      (nelisp-gui-xcb-call "gtk_separator_tool_item_new" [:pointer])
    (let* ((style (plist-get item :style))
           (path (and (not (eq style 'text)) (plist-get item :image)))
           (icon-name (and path
                           (nelisp-gui-toolbar--gtk-theme-icon-name toolbar item)))
           (icon-size (and icon-name
                           (nelisp-gui-xcb-call "gtk_toolbar_get_icon_size"
                                                [:sint32 :pointer] toolbar)))
           (image (or (and icon-name
                           (let ((native
                                  (nelisp-gui-toolbar--gtk-image-from-icon-name
                                   icon-name icon-size)))
                             (and (> native 0) native)))
                      (and path (nelisp-gui-toolbar--gtk-string
                                 "gtk_image_new_from_file" path))))
           (label (plist-get item :label))
           (label-widget (and (stringp label)
                              (nelisp-gui-toolbar--gtk-string "gtk_label_new" label)))
           (orientation (if (memq style '(both-horiz text-image-horiz)) 0 1))
           (text-image (eq style 'text-image-horiz))
           (tool-item (nelisp-gui-xcb-call "gtk_tool_item_new" [:pointer]))
           (box (nelisp-gui-xcb-call "gtk_box_new" [:pointer :sint32 :sint32]
                                     orientation 0))
           (button (nelisp-gui-xcb-call "gtk_button_new" [:pointer]))
           (event-box (nelisp-gui-xcb-call "gtk_event_box_new" [:pointer]))
           (complete nil))
      (unless (and (> tool-item 0) (> box 0) (> button 0) (> event-box 0))
        (error "GTK3 failed to create toolbar button structure"))
      (unwind-protect
          (progn
            (nelisp-gui-xcb-call "gtk_box_set_homogeneous" [:void :pointer :sint32] box 0)
            (when (and label-widget text-image)
              (nelisp-gui-xcb-call "gtk_box_pack_start"
                                   [:void :pointer :pointer :sint32 :sint32 :uint32]
                                   box label-widget 1 1 0))
            (when (and image (> image 0))
              (dolist (edge '("start" "end" "top" "bottom"))
                (nelisp-gui-xcb-call (concat "gtk_widget_set_margin_" edge)
                                     [:void :pointer :sint32] image 0))
              (nelisp-gui-xcb-call "gtk_box_pack_start" [:void :pointer :pointer :sint32 :sint32 :uint32]
                                   box image 1 1 0))
            (when (and label-widget (not text-image))
              (nelisp-gui-xcb-call "gtk_box_pack_start"
                                   [:void :pointer :pointer :sint32 :sint32 :uint32]
                                   box label-widget 1 1 0))
            (nelisp-gui-xcb-call "gtk_widget_set_focus_on_click" [:void :pointer :sint32] button 0)
            (nelisp-gui-xcb-call "gtk_button_set_relief" [:void :pointer :sint32] button 2)
            (nelisp-gui-xcb-call "gtk_container_add" [:void :pointer :pointer] button box)
            (nelisp-gui-xcb-call "gtk_container_add" [:void :pointer :pointer] event-box button)
            (nelisp-gui-xcb-call "gtk_container_add" [:void :pointer :pointer] tool-item event-box)
            (nelisp-gui-xcb-call "gtk_widget_set_sensitive" [:void :pointer :sint32] button
                                 (if (plist-get item :enabled) 1 0))
            (setq complete t)
            tool-item)
        (unless complete
          (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer] tool-item))))))

(defun nelisp-gui-toolbar--build (items)
  "Build a real GTK3 toolbar for effective GNU ITEMS."
  (when (fboundp 'nemacs-main--startup-trace)
    (nemacs-main--startup-trace 'TB))
  (nelisp-gui-toolbar--gtk-init)
  (let* ((root (nelisp-gui-xcb-call "gtk_offscreen_window_new" [:pointer]))
         (toolbar (nelisp-gui-xcb-call "gtk_toolbar_new" [:pointer]))
         (complete nil))
    (unless (and (> root 0) (> toolbar 0)) (error "GTK3 could not create toolbar widgets"))
    (unwind-protect
        (progn
          (let ((name (nl-ffi-memory-cstring "emacs-toolbar")))
            (unwind-protect
                (nelisp-gui-xcb-call "gtk_widget_set_name" [:void :pointer :pointer]
                                     toolbar (nl-ffi-memory-address name))
              (nl-ffi-memory-release name)))
          (nelisp-gui-xcb-call "gtk_toolbar_set_style" [:void :pointer :sint32] toolbar 0)
          (nelisp-gui-xcb-call "gtk_orientable_set_orientation" [:void :pointer :sint32] toolbar 0)
          (let* ((context (nelisp-gui-xcb-call "gtk_widget_get_style_context"
                                               [:pointer :pointer] toolbar))
                 (class (nl-ffi-memory-cstring "primary-toolbar")))
            (unwind-protect
                (nelisp-gui-xcb-call "gtk_style_context_add_class" [:void :pointer :pointer]
                                     context (nl-ffi-memory-address class))
              (nl-ffi-memory-release class)))
          (nelisp-gui-xcb-call "gtk_container_add" [:void :pointer :pointer] root toolbar)
          (dolist (item items)
            (let ((native (nelisp-gui-toolbar--item-widget item toolbar)))
              (unless (> native 0) (error "GTK3 failed to create a toolbar item %S" item))
              (nelisp-gui-xcb-call "gtk_toolbar_insert" [:void :pointer :pointer :sint32]
                                   toolbar native -1)))
          (nelisp-gui-xcb-call "gtk_widget_show_all" [:void :pointer] root)
          (nelisp-gui-xcb-call "gtk_widget_show_now" [:void :pointer] root)
          (let* ((size (nelisp-gui-toolbar--native-size toolbar))
                 (state (vector root toolbar items (car size) (cdr size)
                                (nelisp-gui-toolbar--signature items))))
            (setq complete t)
            (when (fboundp 'nemacs-main--startup-trace)
              (nemacs-main--startup-trace 'TE))
            state))
      (unless complete (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer] root)))))

(defun nelisp-gui-toolbar--ensure ()
  "Refresh the process-local native toolbar when GNU's effective map changes."
  (let* ((items (nelisp-gui-toolbar--items))
         (signature (nelisp-gui-toolbar--signature items)))
    (unless (and nelisp-gui-toolbar--state
                 (equal signature (aref nelisp-gui-toolbar--state 5)))
      (nelisp-gui-toolbar--destroy)
      (when items (setq nelisp-gui-toolbar--state (nelisp-gui-toolbar--build items))))
    nelisp-gui-toolbar--state))

(defun nelisp-gui-toolbar-pixel-height ()
  "Return the actual GTK preferred toolbar height in physical pixels."
  (let ((state (nelisp-gui-toolbar--ensure))) (if state (aref state 3) 0)))

(defun nelisp-gui-toolbar-layout (width top)
  "Allocate the current GTK toolbar to physical WIDTH at pixel TOP.
Refresh its process-local hit rectangles and return the native pixel height."
  (setq nelisp-gui-toolbar--boxes nil)
  (let ((state (nelisp-gui-toolbar--ensure)))
    (when (and state (> (emacs-frame-tool-bar-lines (emacs-frame-selected-frame)) 0))
      (let* ((toolbar (aref state 1)) (scale (aref state 4))
             (allocation (nl-ffi-memory-allocate 16))
             (p (nl-ffi-memory-address allocation))
             (count (nelisp-gui-xcb-call "gtk_toolbar_get_n_items" [:sint32 :pointer] toolbar)))
        (when nelisp-gui-toolbar--trace-enabled
          (nelisp-gui-xcb-call "gtk_widget_get_allocation" [:void :pointer :pointer] toolbar p)
          (princ (format "GUI-TOOLBAR-NATIVE|count=%d|scale=%d|visible=%d|mapped=%d|rect=%S\n"
                         count scale
                         (nelisp-gui-xcb-call "gtk_widget_get_visible" [:sint32 :pointer] toolbar)
                         (nelisp-gui-xcb-call "gtk_widget_get_mapped" [:sint32 :pointer] toolbar)
                         (list (ptr-read-u32 p 0) (ptr-read-u32 p 4)
                               (ptr-read-u32 p 8) (ptr-read-u32 p 12)))))
        (unwind-protect
            (progn
              (nelisp-gui-xcb-call "gtk_widget_set_size_request"
                                   [:void :pointer :sint32 :sint32] (aref state 0)
                                   (max 1 (/ width scale))
                                   (max 1 (/ (aref state 3) scale)))
              (nelisp-gui-xcb-call "gtk_widget_set_size_request"
                                   [:void :pointer :sint32 :sint32] toolbar
                                   (max 1 (/ width scale))
                                   (max 1 (/ (aref state 3) scale)))
              (nelisp-gui-xcb-call "gtk_window_resize" [:void :pointer :sint32 :sint32]
                                   (aref state 0) (max 1 (/ width scale))
                                   (max 1 (/ (aref state 3) scale)))
              (nelisp-gui-xcb-call "gtk_container_check_resize" [:void :pointer] (aref state 0))
              (nelisp-gui-xcb-call "gtk_container_check_resize" [:void :pointer] toolbar)
              (dotimes (_ 8)
                (when (= 1 (nelisp-gui-xcb-call "gtk_events_pending" [:sint32]))
                  (nelisp-gui-xcb-call "gtk_main_iteration_do" [:sint32 :sint32] 0)))
              (dotimes (index (min count (length (aref state 2))))
                (let* ((native (nelisp-gui-xcb-call "gtk_toolbar_get_nth_item"
                                                     [:pointer :pointer :sint32] toolbar index))
                       (item (nth index (aref state 2))))
                  (when nelisp-gui-toolbar--trace-enabled
                    (princ (format "GUI-TOOLBAR-ALLOC|index=%d|item=%S|native=%S|visible=%S|shown=%S|mapped=%S\n"
                                   index (plist-get item :label) native
                                   (and (> native 0)
                                        (nelisp-gui-xcb-call "gtk_widget_get_child_visible"
                                                             [:sint32 :pointer] native))
                                   (and (> native 0)
                                        (nelisp-gui-xcb-call "gtk_widget_get_visible"
                                                             [:sint32 :pointer] native))
                                   (and (> native 0)
                                        (nelisp-gui-xcb-call "gtk_widget_get_mapped"
                                                             [:sint32 :pointer] native)))))
                  (when (and (> native 0)
                             (= 1 (nelisp-gui-xcb-call "gtk_widget_get_child_visible"
                                                       [:sint32 :pointer] native)))
                    (nelisp-gui-xcb-call "gtk_widget_get_allocation" [:void :pointer :pointer] native p)
                    (let ((x (* scale (ptr-read-u32 p 0)))
                          (y (+ top (* scale (ptr-read-u32 p 4))))
                          (w (* scale (ptr-read-u32 p 8)))
                          (h (* scale (ptr-read-u32 p 12))))
                      (when (and (> w 0) (> h 0) (plist-get item :sequence))
                        (push (list x y w h (plist-get item :sequence)
                                    (plist-get item :label) (plist-get item :enabled)
                                    native)
                              nelisp-gui-toolbar--boxes)))))))
          (nl-ffi-memory-release allocation)))
    (when nelisp-gui-toolbar--trace-enabled
      (princ (format "GUI-TOOLBAR-BOXES|height=%d|items=%S|boxes=%S|\n"
                     (if state (aref state 3) 0)
                     (mapcar (lambda (item) (list (plist-get item :label)
                                                  (plist-get item :image)
                                                  (plist-get item :enabled)))
                             (and state (aref state 2)))
                     (mapcar (lambda (box) (list (nth 5 box) (nth 0 box) (nth 1 box)
                                                 (nth 2 box) (nth 3 box)))
                             (nreverse (copy-sequence nelisp-gui-toolbar--boxes))))))
    (if state (aref state 3) 0))))

(defun nelisp-gui-toolbar-paint (renderer top)
  "Draw the current real GTK toolbar into RENDERER at physical TOP."
  (let ((frame (emacs-frame-selected-frame)))
    (when (fboundp 'nemacs-main--startup-trace)
      (nemacs-main--startup-trace 'T0))
    (nelisp-gui-toolbar-layout (emacs-frame-frame-pixel-width frame) top)
    (when (fboundp 'nemacs-main--startup-trace)
      (nemacs-main--startup-trace 'T1))
    ;; Layout refreshes the effective item signature and may destroy the
    ;; previously active GTK hierarchy.  Read the state only after that work.
    (let ((state nelisp-gui-toolbar--state))
      (when (and state (> (emacs-frame-tool-bar-lines frame) 0))
        (when (fboundp 'nemacs-main--startup-trace)
          (nemacs-main--startup-trace 'T))
        (let ((cr (aref renderer 1)) (scale (aref state 4)))
          (nelisp-gui-xcb-call "cairo_save" [:void :pointer] cr)
          (nelisp-gui-xcb-call "cairo_translate" [:void :pointer :double :double]
                               cr 0.0 (float top))
          (nelisp-gui-xcb-call "cairo_scale" [:void :pointer :double :double]
                               cr (float scale) (float scale))
          (nelisp-gui-xcb-widget-draw (aref state 1) cr)
          (nelisp-gui-xcb-call "cairo_restore" [:void :pointer] cr))))))

(defvar nelisp-gui-toolbar--hover nil
  "Label of the tool bar button under the pointer, for GTK's hover look.")
(defvar nelisp-gui-toolbar--pressed nil
  "Hit box of the tool bar button pressed with mouse-1, until release.")

(defun nelisp-gui-toolbar--button (box)
  "Return the GtkButton inside tool bar hit BOX's tool item, or nil."
  (let* ((item (nth 7 box))
         (event-box (and item (> item 0)
                         (nelisp-gui-xcb-call "gtk_bin_get_child" [:pointer :pointer] item)))
         (button (and event-box (> event-box 0)
                      (nelisp-gui-xcb-call "gtk_bin_get_child" [:pointer :pointer] event-box))))
    (and button (> button 0) button)))

(defun nelisp-gui-toolbar--find-box (label)
  "Return the current hit box whose label is LABEL."
  (let (found)
    (dolist (box nelisp-gui-toolbar--boxes)
      (when (equal (nth 5 box) label) (setq found box)))
    found))

(defun nelisp-gui-toolbar--show-state (box flag on)
  "Set or clear GTK state FLAG on BOX's button and request a repaint."
  (let ((button (and box (nelisp-gui-toolbar--button box))))
    (when button
      (if on
          (nelisp-gui-xcb-call "gtk_widget_set_state_flags"
                               [:void :pointer :sint32 :sint32] button flag 0)
        (nelisp-gui-xcb-call "gtk_widget_unset_state_flags"
                             [:void :pointer :sint32] button flag))
      (setq nelisp-gui-frontend--paint-needed t)
      (when (boundp 'nelisp-gui-pango-force-paint)
        (setq nelisp-gui-pango-force-paint t)))))

(defun nelisp-gui-toolbar-pointer (raw)
  "Dispatch native toolbar button clicks as ordinary `[tool-bar ...]' events.
As a GTK button in GNU's tool bar: the pointer shows a hover look, a press
shows the pressed look, and the command runs on release over the button."
  (let ((type (nth 0 raw)) (button (nth 1 raw)) (x (nth 2 raw)) (y (nth 3 raw))
        hit consumed)
    (dolist (box nelisp-gui-toolbar--boxes)
      (when (and (>= x (nth 0 box)) (< x (+ (nth 0 box) (nth 2 box)))
                 (>= y (nth 1 box)) (< y (+ (nth 1 box) (nth 3 box))))
        (setq hit box)))
    ;; Hover: GTK's prelight on enabled buttons; never consumes motion.
    (let ((label (and hit (nth 6 hit) (nth 5 hit))))
      (unless (equal label nelisp-gui-toolbar--hover)
        (nelisp-gui-toolbar--show-state
         (nelisp-gui-toolbar--find-box nelisp-gui-toolbar--hover) 2 nil)
        (setq nelisp-gui-toolbar--hover label)
        (when label (nelisp-gui-toolbar--show-state hit 2 t))))
    (cond
     ((and (= type 4) (= button 1) hit)
      (if (nth 6 hit)
          (progn
            (setq nelisp-gui-toolbar--pressed hit)
            (nelisp-gui-toolbar--show-state hit 1 t))
        (princ (format "GUI-TOOLBAR-DISABLED|label=%S|\n" (nth 5 hit))))
      (setq nelisp-gui-toolbar--suppress-release t consumed t))
     ((and (= type 5) nelisp-gui-toolbar--suppress-release)
      (let ((pressed nelisp-gui-toolbar--pressed))
        (setq nelisp-gui-toolbar--suppress-release nil nelisp-gui-toolbar--pressed nil
              consumed t)
        (when pressed
          (nelisp-gui-toolbar--show-state
           (or (nelisp-gui-toolbar--find-box (nth 5 pressed)) pressed) 1 nil)
          (when (and hit (equal (nth 5 hit) (nth 5 pressed)))
            (let ((sequence (nth 4 hit)))
              (princ (format "GUI-TOOLBAR|label=%S|sequence=%S|command=%S|\n"
                             (nth 5 hit) sequence (emacs-keymap-key-binding sequence)))
              ;; Polling runs inside the native transport callback.  Enqueue
              ;; the genuine key sequence so interactive commands can read
              ;; input after this callback returns, through the dispatcher.
              (when (fboundp 'nelisp-gui-menu--note-mouse-invocation)
                (nelisp-gui-menu--note-mouse-invocation))
              (apply #'emacs-command-loop-feed-events (append sequence nil)))))))
     ((and (= type 6) nelisp-gui-toolbar--pressed)
      ;; GTK shows the pressed look only while the pointer stays on it.
      (nelisp-gui-toolbar--show-state
       (nelisp-gui-toolbar--find-box (nth 5 nelisp-gui-toolbar--pressed)) 1
       (and hit (equal (nth 5 hit) (nth 5 nelisp-gui-toolbar--pressed))))
      (setq consumed t)))
    consumed))

(defun nelisp-gui-toolbar-close ()
  "Release the process-local GTK toolbar widget tree."
  (nelisp-gui-toolbar--destroy)
  (setq nelisp-gui-toolbar--gtk-initialized nil nelisp-gui-toolbar--boxes nil))

(provide 'nelisp-gui-toolbar)
;;; nelisp-gui-toolbar.el ends here
