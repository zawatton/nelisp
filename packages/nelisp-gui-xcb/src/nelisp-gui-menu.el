;;; nelisp-gui-menu.el --- In-window rendering of shared menu keymaps -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later
(require 'nelisp-gui-pango)
(require 'emacs-keymap)
(declare-function ptr-read-u32 "ext:nelisp-runtime" (ptr offset))
(defvar nelisp-gui-frontend--paint-needed)
(defvar nelisp-gui-pango--body-y-offset 0)
(defvar nelisp-gui-pango-force-paint)
(defvar nelisp-gui-menu--boxes nil)
(defvar nelisp-gui-menu--popup nil)
(defvar nelisp-gui-menu--suppress-release nil)
(defvar nelisp-gui-menu-bar--gtk-initialized nil)
(defvar nelisp-gui-menu-bar--gtk-unavailable nil)
(defvar nelisp-gui-menu-bar--state nil
  "Process-local GTK3 offscreen menu bar and its current item model.")

(defun nelisp-gui-menu--top-level-items ()
  "Merge visible entries from active keymaps in GNU menu-bar order.
Global entries establish order; higher-priority local entries replace an
existing event in place or append mode-only menus before final items."
  (let (entries items)
    (dolist (keymap (reverse (emacs-keymap-chain-at)))
      (let ((bar (emacs-keymap-lookup-key keymap [menu-bar])))
        (when (emacs-keymap-keymapp bar)
          (dolist (item (emacs-keymap-menu-items bar [menu-bar]))
            (let* ((event (aref (nth 1 item) 1))
                   (entry (assq event entries)))
              (if entry (setcdr entry item)
                (setq entries (append entries (list (cons event item))))))))))
    (setq items (mapcar #'cdr entries))
    (when (boundp 'menu-bar-final-items)
      (let (final normal)
        (dolist (event menu-bar-final-items)
          (let ((item (assq event (mapcar (lambda (item)
                                           (cons (aref (nth 1 item) 1) item)) items))))
            (when item (push (cdr item) final))))
        (dolist (item items)
          (unless (memq (aref (nth 1 item) 1) menu-bar-final-items)
            (push item normal)))
        (setq items (append (nreverse normal) (nreverse final)))))
    items))

;;;; Dropdown entries (GNU menu.c parse_menu_item semantics)

(defun nelisp-gui-menu--safe-eval (form)
  "Evaluate menu property FORM like GNU menu code: errors count as nil."
  (condition-case nil (eval form t) (error nil)))

;; keyboard.c separator_names
(defconst nelisp-gui-menu--separator-names
  '("space" "no-line" "single-line" "double-line" "single-dashed-line"
    "double-dashed-line" "shadow-etched-in" "shadow-etched-out"
    "shadow-etched-in-dash" "shadow-etched-out-dash"
    "shadow-double-etched-in" "shadow-double-etched-out"
    "shadow-double-etched-in-dash" "shadow-double-etched-out-dash"))

(defun nelisp-gui-menu--separator-name-p (label)
  "GNU keyboard.c menu_separator_name_p: only dashes (including \"\"), or
\"--\" followed by a known separator style."
  (and (stringp label)
       (if (and (>= (length label) 4) (string-prefix-p "--" label)
                (/= (aref label 2) ?-))
           (and (member (substring label 2) nelisp-gui-menu--separator-names) t)
         (not (string-match-p "[^-]" label)))))

(defun nelisp-gui-menu--key-hint (definition props)
  "Return the key description GNU shows beside a menu item, or nil.
keyboard.c parse_menu_item: a string :keys is used unless a :key-sequence
hint exists; otherwise the hint sequence (when still bound to the command)
or `where-is-internal' gives the keys, framed by a (COMMAND PREFIX . SUFFIX)
:keys value.  A function :keys is called with no arguments."
  (let* ((keyeq (let ((k (plist-get props :keys)))
                  (cond ((functionp k)
                         (condition-case nil (funcall k) (error nil)))
                        ((or (consp k) (stringp k)) k))))
         ;; A present :key-sequence (nil included) suppresses a string :keys.
         (hint-present (and (plist-member props :key-sequence)
                            (let ((h (plist-get props :key-sequence)))
                              (or (symbolp h) (stringp h) (vectorp h)))))
         (hint (and hint-present (plist-get props :key-sequence)))
         (def definition) (prefix keyeq) keys)
    (if (and (stringp keyeq) (not hint-present))
        (condition-case nil (substitute-command-keys keyeq) (error keyeq))
      (when (consp prefix)
        (setq def (car prefix) prefix (cdr prefix)))
      (when hint
        (let ((bound (condition-case nil (key-binding hint) (error nil))))
          (when (and bound (or (eq bound def)
                               (and (symbolp def) (eq bound (symbol-function def)))))
            (setq keys hint))))
      ;; Only a looked-up sequence skips menu events; an explicit
      ;; :key-sequence that is bound to the command is shown as given.
      (unless keys
        (setq keys (condition-case nil (where-is-internal def nil t) (error nil)))
        (when (and (vectorp keys) (> (length keys) 0)
                   (memq (aref keys 0) '(menu-bar tool-bar context-menu)))
          (setq keys nil)))
      (when keys
        (let ((text (condition-case nil (key-description keys) (error nil))))
          (when text
            (when (consp prefix)
              (when (stringp (car prefix)) (setq text (concat (car prefix) text)))
              (when (stringp (cdr prefix)) (setq text (concat text (cdr prefix)))))
            text))))))

(defun nelisp-gui-menu--entries (keymap prefix)
  "Return KEYMAP's dropdown entries for menu PREFIX, in display order.
Each entry is a plist with :label :sequence :definition :enabled :keys
:button (TYPE . SELECTED) :submenu, or (:separator t).  Unlike
`emacs-keymap-menu-items', disabled items are kept (GNU shows them
insensitive) and only :visible nil hides an item."
  (let (entries)
    (let ((visit
           (lambda (event binding)
       (let (label definition props)
         (cond ((and (consp binding) (eq (car binding) 'menu-item))
                (setq label (nth 1 binding) definition (nth 2 binding)
                      props (nthcdr 3 binding))
                (unless (stringp label)
                  (setq label (nelisp-gui-menu--safe-eval label))))
               ((and (consp binding) (stringp (car binding)))
                (setq label (car binding) definition (cdr binding))
                ;; (STRING HELP-STRING . DEFINITION)
                (when (and (consp definition) (stringp (car definition)))
                  (setq definition (cdr definition)))))
         (when (and (stringp label)
                    (or (not (plist-member props :visible))
                        (nelisp-gui-menu--safe-eval (plist-get props :visible))))
           (if (nelisp-gui-menu--separator-name-p label)
               (unless (or (null entries) (plist-get (car entries) :separator))
                 (push (list :separator t) entries))
             (when (plist-member props :filter)
               ;; menu_item_eval_property: an error gives nil.
               (setq definition
                     (condition-case nil
                         (funcall (plist-get props :filter) definition)
                       (error nil))))
             (let* ((button (plist-get props :button))
                    (button (and (consp button) (memq (car button) '(:toggle :radio))
                                 (cons (car button)
                                       (and (nelisp-gui-menu--safe-eval (cdr button))
                                            t)))))
               (push (list :label label
                           :sequence (vconcat prefix (vector event))
                           :definition definition
                           ;; No definition: unselectable text, as in GNU.
                           :enabled (and definition
                                         (or (not (plist-member props :enable))
                                             (and (nelisp-gui-menu--safe-eval
                                                   (plist-get props :enable))
                                                  t)))
                           :keys (and definition (not (nelisp-gui-menu--submenu-keymap definition))
                                      (nelisp-gui-menu--key-hint definition props))
                           :button button
                           :help (let ((h (plist-get props :help))) (and (stringp h) h))
                           :submenu (nelisp-gui-menu--nonempty-submenu-p definition))
                     entries))))))))
      ;; GNU `map-keymap' also visits vector elements of KEYMAP (the
      ;; Buffers menu stores its buffer list as one), event = index.
      (dolist (element (and (consp keymap) (cdr keymap)))
        (when (vectorp element)
          (dotimes (index (length element))
            (when (aref element index)
              (funcall visit index (aref element index))))))
      (emacs-keymap-map-keymap visit keymap))
    ;; GNU drops a trailing separator.
    (when (and entries (plist-get (car entries) :separator))
      (setq entries (cdr entries)))
    (nreverse entries)))

(defun nelisp-gui-menu--bar-height ()
  "Return the selected frame's menu bar height in pixels."
  (emacs-frame-pixels-menu-bar-height (emacs-frame-selected-frame)))

(defun nelisp-gui-menu-bar--gtk-init ()
  "Initialize GTK3 in this process, after XCB has an active display.
Return nil when GTK cannot be initialized so the menu can use its fallback."
  (unless (or nelisp-gui-menu-bar--gtk-initialized
              nelisp-gui-menu-bar--gtk-unavailable)
    (condition-case nil
        (progn
          (dolist (lib '("libgtk-3.so.0" "libgobject-2.0.so.0"))
            (ffi:library lib))
          (if (= 1 (nelisp-gui-xcb-call "gtk_init_check" [:sint32 :pointer :pointer] 0 0))
              (setq nelisp-gui-menu-bar--gtk-initialized t)
            (setq nelisp-gui-menu-bar--gtk-unavailable t)))
      (error (setq nelisp-gui-menu-bar--gtk-unavailable t))))
  nelisp-gui-menu-bar--gtk-initialized)

(defun nelisp-gui-menu-bar--signature (items)
  "Return the labels that determine native menu bar widget structure."
  (mapcar #'car items))

(defun nelisp-gui-menu-bar--native-size (widget)
  "Return GTK WIDGET's physical preferred height and scale factor."
  (let ((minimum (nl-ffi-memory-allocate 8))
        (natural (nl-ffi-memory-allocate 8)))
    (unwind-protect
        (let* ((minp (nl-ffi-memory-address minimum))
               (natp (nl-ffi-memory-address natural)))
          (nelisp-gui-xcb-call "gtk_widget_get_preferred_size"
                               [:void :pointer :pointer :pointer]
                               widget minp natp)
          (let* ((scale (max 1 (nelisp-gui-xcb-call "gtk_widget_get_scale_factor"
                                                     [:sint32 :pointer] widget)))
                 (height (* (ptr-read-u32 natp 4) scale)))
            (cons height scale)))
      (nl-ffi-memory-release minimum)
      (nl-ffi-memory-release natural))))

(defun nelisp-gui-menu-bar--destroy ()
  "Destroy the current offscreen GTK menu bar and clear its hit map."
  ;; Open dropdowns must not touch the destroyed bar items afterwards.
  (dolist (dropdown (and (boundp 'nelisp-gui-menu--dropdowns)
                         nelisp-gui-menu--dropdowns))
    (aset dropdown 10 nil))
  (when nelisp-gui-menu-bar--state
    (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer]
                         (aref nelisp-gui-menu-bar--state 0)))
  (setq nelisp-gui-menu-bar--state nil nelisp-gui-menu--boxes nil))

(defun nelisp-gui-menu-bar--gtk-string (name text)
  "Call GTK NAME with TEXT as a temporary UTF-8 C string."
  (let ((owner (nl-ffi-memory-cstring (encode-coding-string text 'utf-8 t))))
    (unwind-protect
        (nelisp-gui-xcb-call name [:pointer :pointer]
                             (nl-ffi-memory-address owner))
      (nl-ffi-memory-release owner))))

(defun nelisp-gui-menu-bar--build (items)
  "Build a real GTK3 menu bar for top-level ITEMS."
  (when (fboundp 'nemacs-main--startup-trace)
    (nemacs-main--startup-trace 'MB0))
  (prog1
      (let* ((root (nelisp-gui-xcb-call "gtk_offscreen_window_new" [:pointer]))
             (bar nil) (widgets nil) (complete nil))
        (unless (> root 0) (error "GTK3 could not create menu bar window"))
        (unwind-protect
            (progn
              (setq bar (nelisp-gui-xcb-call "gtk_menu_bar_new" [:pointer]))
              (unless (> bar 0) (error "GTK3 could not create menu bar widget"))
              (nelisp-gui-xcb-call "gtk_container_add" [:void :pointer :pointer] root bar)
              (dolist (item items)
                (let ((widget (nelisp-gui-menu-bar--gtk-string
                               "gtk_menu_item_new_with_label" (car item))))
                  (unless (> widget 0)
                    (error "GTK3 could not create menu item %S" (car item)))
                  (nelisp-gui-xcb-call "gtk_menu_shell_append"
                                       [:void :pointer :pointer] bar widget)
                  (push widget widgets)))
              (nelisp-gui-xcb-call "gtk_widget_show_all" [:void :pointer] root)
              (nelisp-gui-xcb-call "gtk_widget_show_now" [:void :pointer] root)
              (let* ((size (nelisp-gui-menu-bar--native-size bar))
                     (state (vector root bar items (nreverse widgets)
                                    (car size) (cdr size)
                                    (nelisp-gui-menu-bar--signature items))))
                (setq complete t)
                state))
          (unless complete
            (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer] root))))
    (when (fboundp 'nemacs-main--startup-trace)
      (nemacs-main--startup-trace 'MB1))))

(defun nelisp-gui-menu-bar--ensure ()
  "Refresh the native menu bar when its visible label list changes."
  (let* ((items (nelisp-gui-menu--top-level-items))
         (signature (nelisp-gui-menu-bar--signature items)))
    (cond
     ((not (nelisp-gui-menu-bar--gtk-init))
      (nelisp-gui-menu-bar--destroy))
     ((and nelisp-gui-menu-bar--state
           (equal signature (aref nelisp-gui-menu-bar--state 6)))
      ;; Bindings can change without changing the native widget labels.
      (aset nelisp-gui-menu-bar--state 2 items))
     (t
      (nelisp-gui-menu-bar--destroy)
      (setq nelisp-gui-menu-bar--state
            (nelisp-gui-menu-bar--build items))))
    nelisp-gui-menu-bar--state))

(defun nelisp-gui-menu-bar-pixel-height ()
  "Return GTK's preferred menu bar height in physical pixels, or nil."
  (let ((state (nelisp-gui-menu-bar--ensure)))
    (and state (aref state 4))))

(defun nelisp-gui-menu-bar-layout (width)
  "Allocate the GTK menu bar to physical WIDTH and refresh its hit boxes."
  (setq nelisp-gui-menu--boxes nil)
  (let* ((state (nelisp-gui-menu-bar--ensure))
         (frame (emacs-frame-selected-frame)))
    (when (and state (> (emacs-frame-menu-bar-lines frame) 0))
      (let* ((root (aref state 0)) (bar (aref state 1))
             (items (aref state 2)) (widgets (aref state 3))
             (height (aref state 4)) (scale (aref state 5))
             (allocation (nl-ffi-memory-allocate 16))
             (p (nl-ffi-memory-address allocation)))
        (unwind-protect
            (progn
              (nelisp-gui-xcb-call "gtk_widget_set_size_request"
                                   [:void :pointer :sint32 :sint32] root
                                   (max 1 (/ width scale))
                                   (max 1 (/ height scale)))
              (nelisp-gui-xcb-call "gtk_widget_set_size_request"
                                   [:void :pointer :sint32 :sint32] bar
                                   (max 1 (/ width scale))
                                   (max 1 (/ height scale)))
              (nelisp-gui-xcb-call "gtk_window_resize"
                                   [:void :pointer :sint32 :sint32] root
                                   (max 1 (/ width scale))
                                   (max 1 (/ height scale)))
              (nelisp-gui-xcb-call "gtk_container_check_resize" [:void :pointer] root)
              (nelisp-gui-xcb-call "gtk_container_check_resize" [:void :pointer] bar)
              (dotimes (_ 8)
                (when (= 1 (nelisp-gui-xcb-call "gtk_events_pending" [:sint32]))
                  (nelisp-gui-xcb-call "gtk_main_iteration_do" [:sint32 :sint32] 0)))
              (dolist (item items)
                (let ((widget (pop widgets)))
                  (when (and widget (> widget 0))
                    (nelisp-gui-xcb-call "gtk_widget_get_allocation"
                                         [:void :pointer :pointer] widget p)
                    (let ((x (* scale (ptr-read-u32 p 0)))
                          (y (* scale (ptr-read-u32 p 4)))
                          (w (* scale (ptr-read-u32 p 8)))
                          (h (* scale (ptr-read-u32 p 12))))
                      (push (list x y w h (nth 1 item) (nth 2 item) (car item)
                                  widget)
                            nelisp-gui-menu--boxes))))))
          (nl-ffi-memory-release allocation))))
    (and state (aref state 4))))

(defun nelisp-gui-menu-bar--paint (renderer)
  "Draw the current GTK menu bar into RENDERER at physical origin."
  (let ((state nelisp-gui-menu-bar--state))
    (when state
      (let ((cr (aref renderer 1)) (scale (aref state 5)))
        (nelisp-gui-xcb-call "cairo_save" [:void :pointer] cr)
        (nelisp-gui-xcb-call "cairo_scale" [:void :pointer :double :double]
                             cr (float scale) (float scale))
        ;; Draw the toplevel, not the bare GtkMenuBar: like GNU's menu bar
        ;; inside its GtkWindow, the window's theme background shows
        ;; through the bar (Adwaita #f6f5f4, not the frame's white).
        (nelisp-gui-xcb-widget-draw (aref state 0) cr)
        (nelisp-gui-xcb-call "cairo_restore" [:void :pointer] cr)))))

(defun nelisp-gui-menu-bar-close ()
  "Release the process-local GTK menu bar widget tree."
  (when nelisp-gui-menu--dropdowns (nelisp-gui-menu--close-dropdowns))
  (nelisp-gui-menu-bar--destroy)
  (setq nelisp-gui-menu-bar--gtk-initialized nil
        nelisp-gui-menu-bar--gtk-unavailable nil
        nelisp-gui-menu--boxes nil))

;;;; GTK dropdowns (GNU gtkutil.c menus: GtkMenu items, accelerator labels,
;;;; separators, insensitive items, check/radio buttons, submenu arrows)

(defvar nelisp-gui-menu--dropdowns nil
  "Open GTK dropdowns, outermost first.
Each is a vector [ROOT MENU ENTRIES ITEMS X Y W H SCALE SELECTED BAR-WIDGET]
where ITEMS holds (WIDGET X Y W H) per entry in physical pixels relative
to the dropdown and SELECTED is the highlighted entry index or nil.")

(defconst nelisp-gui-menu--state-active 1)
(defconst nelisp-gui-menu--state-prelight 2)

(defun nelisp-gui-menu--set-state (widget flag on)
  "Set or clear GTK state FLAG on WIDGET."
  (when (and widget (> widget 0))
    (if on
        (nelisp-gui-xcb-call "gtk_widget_set_state_flags"
                             [:void :pointer :sint32 :sint32] widget flag 0)
      (nelisp-gui-xcb-call "gtk_widget_unset_state_flags"
                           [:void :pointer :sint32] widget flag))))

(defun nelisp-gui-menu--entry-widget (entry)
  "Create the GTK menu item widget for dropdown ENTRY."
  (if (plist-get entry :separator)
      (nelisp-gui-xcb-call "gtk_separator_menu_item_new" [:pointer])
    (let* ((button (plist-get entry :button))
           (item (if button
                     (nelisp-gui-xcb-call "gtk_check_menu_item_new" [:pointer])
                   (nelisp-gui-xcb-call "gtk_menu_item_new" [:pointer])))
           (box (nelisp-gui-xcb-call "gtk_box_new" [:pointer :sint32 :sint32] 0 0))
           (label (nelisp-gui-menu-bar--gtk-string "gtk_label_new"
                                                   (plist-get entry :label)))
           (keys (plist-get entry :keys)))
      ;; GTK_ALIGN_START; the FFI passes no float arguments (gtk_label_set_xalign).
      (nelisp-gui-xcb-call "gtk_widget_set_halign" [:void :pointer :sint32] label 1)
      (nelisp-gui-xcb-call "gtk_box_pack_start"
                           [:void :pointer :pointer :sint32 :sint32 :uint32]
                           box label 1 1 0)
      (when keys
        ;; gtkutil.c make_widget_for_menu_item: the key text is a second
        ;; label with the theme's "accelerator" style, packed at the end.
        (let ((key (nelisp-gui-menu-bar--gtk-string "gtk_label_new" keys))
              (class (nl-ffi-memory-cstring "accelerator")))
          (unwind-protect
              (nelisp-gui-xcb-call "gtk_style_context_add_class"
                                   [:void :pointer :pointer]
                                   (nelisp-gui-xcb-call "gtk_widget_get_style_context"
                                                        [:pointer :pointer] key)
                                   (nl-ffi-memory-address class))
            (nl-ffi-memory-release class))
          (nelisp-gui-xcb-call "gtk_widget_set_margin_start" [:void :pointer :sint32] key 16)
          (nelisp-gui-xcb-call "gtk_box_pack_end"
                               [:void :pointer :pointer :sint32 :sint32 :uint32]
                               box key 0 0 0)))
      (nelisp-gui-xcb-call "gtk_container_add" [:void :pointer :pointer] item box)
      (when button
        (when (eq (car button) :radio)
          (nelisp-gui-xcb-call "gtk_check_menu_item_set_draw_as_radio"
                               [:void :pointer :sint32] item 1))
        (nelisp-gui-xcb-call "gtk_check_menu_item_set_active"
                             [:void :pointer :sint32] item (if (cdr button) 1 0)))
      (when (plist-get entry :submenu)
        ;; An attached (never shown) submenu makes GTK draw the arrow.
        (nelisp-gui-xcb-call "gtk_menu_item_set_submenu" [:void :pointer :pointer]
                             item (nelisp-gui-xcb-call "gtk_menu_new" [:pointer])))
      (unless (plist-get entry :enabled)
        (nelisp-gui-xcb-call "gtk_widget_set_sensitive" [:void :pointer :sint32] item 0))
      item)))

(defun nelisp-gui-menu--dropdown-build (entries x y bar-widget)
  "Build a GTK dropdown for ENTRIES at physical X, Y; return its vector."
  (let* ((root (nelisp-gui-xcb-call "gtk_offscreen_window_new" [:pointer]))
         (menu (nelisp-gui-xcb-call "gtk_menu_new" [:pointer]))
         (popup-window (nelisp-gui-xcb-call "gtk_widget_get_parent" [:pointer :pointer] menu))
         (widgets nil) (complete nil))
    (unless (and (> root 0) (> menu 0)) (error "GTK3 could not create a menu"))
    (unwind-protect
        (progn
          ;; Render the GtkMenu inside an offscreen window, as the menu bar
          ;; and tool bar are, instead of its own popup window.
          (nelisp-gui-xcb-call "g_object_ref" [:pointer :pointer] menu)
          (when (> popup-window 0)
            (nelisp-gui-xcb-call "gtk_container_remove" [:void :pointer :pointer]
                                 popup-window menu))
          ;; Keep our reference until `nelisp-gui-menu--dropdown-destroy'.
          (nelisp-gui-xcb-call "gtk_container_add" [:void :pointer :pointer] root menu)
          (dolist (entry entries)
            (let ((widget (nelisp-gui-menu--entry-widget entry)))
              (nelisp-gui-xcb-call "gtk_menu_shell_append" [:void :pointer :pointer]
                                   menu widget)
              (push widget widgets)))
          (setq widgets (nreverse widgets))
          (nelisp-gui-xcb-call "gtk_widget_show_all" [:void :pointer] root)
          ;; GtkMenu's show_all shows only its children (a popup call
          ;; normally shows the menu); show it for offscreen use.
          (nelisp-gui-xcb-call "gtk_widget_show" [:void :pointer] menu)
          (nelisp-gui-xcb-call "gtk_widget_show_now" [:void :pointer] root)
          (let* ((size (nelisp-gui-menu-bar--native-size menu))
                 (scale (cdr size))
                 (allocation (nl-ffi-memory-allocate 16))
                 (p (nl-ffi-memory-address allocation))
                 width height items)
            (unwind-protect
                (progn
                  ;; Allocate the offscreen menu at its natural size, as the
                  ;; menu bar layout does for its toplevel.
                  (let ((natural (nl-ffi-memory-allocate 8)))
                    (unwind-protect
                        (let ((np (nl-ffi-memory-address natural)))
                          (nelisp-gui-xcb-call "gtk_widget_get_preferred_size"
                                               [:void :pointer :pointer :pointer] menu 0 np)
                          (let ((w (max 1 (ptr-read-u32 np 0))) (h (max 1 (ptr-read-u32 np 4))))
                            (dolist (widget (list root menu))
                              (nelisp-gui-xcb-call "gtk_widget_set_size_request"
                                                   [:void :pointer :sint32 :sint32] widget w h))
                            (nelisp-gui-xcb-call "gtk_window_resize"
                                                 [:void :pointer :sint32 :sint32] root w h)))
                      (nl-ffi-memory-release natural)))
                  (nelisp-gui-xcb-call "gtk_container_check_resize" [:void :pointer] root)
                  (nelisp-gui-xcb-call "gtk_container_check_resize" [:void :pointer] menu)
                  (dotimes (_ 8)
                    (when (= 1 (nelisp-gui-xcb-call "gtk_events_pending" [:sint32]))
                      (nelisp-gui-xcb-call "gtk_main_iteration_do" [:sint32 :sint32] 0)))
                  (nelisp-gui-xcb-call "gtk_widget_get_allocation"
                                       [:void :pointer :pointer] menu p)
                  (setq width (* scale (ptr-read-u32 p 8))
                        height (* scale (ptr-read-u32 p 12)))
                  (dolist (widget widgets)
                    (nelisp-gui-xcb-call "gtk_widget_get_allocation"
                                         [:void :pointer :pointer] widget p)
                    (push (list widget (* scale (ptr-read-u32 p 0)) (* scale (ptr-read-u32 p 4))
                                (* scale (ptr-read-u32 p 8)) (* scale (ptr-read-u32 p 12)))
                          items)))
              (nl-ffi-memory-release allocation))
            (let* ((frame (emacs-frame-selected-frame))
                   (frame-width (emacs-frame-frame-pixel-width frame))
                   (x (max 0 (min x (- frame-width width)))))
              (setq complete t)
              (vector root menu entries (nreverse items) x y width height scale
                      nil bar-widget))))
      (unless complete
        (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer] root)
        (nelisp-gui-xcb-call "g_object_unref" [:void :pointer] menu)))))

(defun nelisp-gui-menu--dropdown-destroy (dropdown)
  "Destroy DROPDOWN's widgets and clear its menu bar highlight."
  (nelisp-gui-menu--set-state (aref dropdown 10) nelisp-gui-menu--state-prelight nil)
  (nelisp-gui-xcb-call "gtk_widget_destroy" [:void :pointer] (aref dropdown 0))
  (nelisp-gui-xcb-call "g_object_unref" [:void :pointer] (aref dropdown 1)))

(defun nelisp-gui-menu--close-dropdowns (&optional keep)
  "Close open dropdowns, keeping the outermost KEEP of them."
  (when (fboundp 'nelisp-gui-tooltip-hide) (nelisp-gui-tooltip-hide))
  (let ((keep (or keep 0)) (kept nil) (n 0))
    (dolist (dropdown nelisp-gui-menu--dropdowns)
      (if (< n keep) (push dropdown kept)
        (nelisp-gui-menu--dropdown-destroy dropdown))
      (setq n (1+ n)))
    (setq nelisp-gui-menu--dropdowns (nreverse kept))
    (nelisp-gui-menu--touch)))

(defun nelisp-gui-menu--touch ()
  "Publish a new popup state so the frame repaints."
  (setq nelisp-gui-menu--popup
        (and nelisp-gui-menu--dropdowns
             (list 'gtk (mapcar (lambda (d) (aref d 9)) nelisp-gui-menu--dropdowns)
                   (length nelisp-gui-menu--dropdowns)))
        nelisp-gui-frontend--paint-needed t)
  (when (boundp 'nelisp-gui-pango-force-paint)
    (setq nelisp-gui-pango-force-paint t)))

(defun nelisp-gui-menu--gtk-available-p ()
  "Non-nil when dropdowns can be rendered by GTK."
  (and (fboundp 'nelisp-gui-menu-bar--gtk-init) (nelisp-gui-menu-bar--gtk-init)))

(defun nelisp-gui-menu--open-dropdown (keymap sequence x y &optional bar-widget)
  "Open a GTK dropdown for KEYMAP's items under menu SEQUENCE at X, Y."
  (let ((entries (nelisp-gui-menu--entries keymap sequence)))
    (when entries
      (nelisp-gui-menu--set-state bar-widget nelisp-gui-menu--state-prelight t)
      (setq nelisp-gui-menu--dropdowns
            (append nelisp-gui-menu--dropdowns
                    (list (nelisp-gui-menu--dropdown-build entries x y bar-widget))))
      (nelisp-gui-menu--touch)
      t)))

(defun nelisp-gui-menu--dropdown-hit (x y)
  "Return (LEVEL INDEX) of the dropdown item under X, Y, (LEVEL nil) for
a point inside a dropdown but on no item, or nil outside all dropdowns."
  (let ((level (1- (length nelisp-gui-menu--dropdowns))) found)
    (dolist (dropdown (reverse nelisp-gui-menu--dropdowns))
      (unless found
        (let ((dx (- x (aref dropdown 4))) (dy (- y (aref dropdown 5))))
          (when (and (>= dx 0) (< dx (aref dropdown 6)) (>= dy 0) (< dy (aref dropdown 7)))
            (let ((index 0) item-index)
              (dolist (item (aref dropdown 3))
                (when (and (>= dy (nth 2 item)) (< dy (+ (nth 2 item) (nth 4 item))))
                  (setq item-index index))
                (setq index (1+ index)))
              (setq found (list level item-index))))))
      (setq level (1- level)))
    found))

(defun nelisp-gui-menu--select (level index)
  "Highlight item INDEX of dropdown LEVEL, opening its submenu if any."
  (let* ((dropdown (nth level nelisp-gui-menu--dropdowns))
         (old (aref dropdown 9)))
    (unless (eql old index)
      (when old
        (nelisp-gui-menu--set-state (car (nth old (aref dropdown 3)))
                                    nelisp-gui-menu--state-prelight nil))
      (nelisp-gui-menu--close-dropdowns (1+ level))
      (aset dropdown 9 nil)
      (let ((entry (and index (nth index (aref dropdown 2)))))
        (when (and entry (plist-get entry :enabled) (not (plist-get entry :separator)))
          (aset dropdown 9 index)
          (let ((item (nth index (aref dropdown 3))))
            (nelisp-gui-menu--set-state (car item) nelisp-gui-menu--state-prelight t)
            ;; tooltip-mode: the item's :help after the tooltip delay.
            (when (fboundp 'nelisp-gui-tooltip-request)
              (nelisp-gui-tooltip-request
               (list level index (plist-get entry :label)) (plist-get entry :help)
               (+ (aref dropdown 4) (nth 1 item) (/ (nth 3 item) 2))
               (+ (aref dropdown 5) (nth 2 item))))
            (when (plist-get entry :submenu)
              (let* ((right (+ (aref dropdown 4) (aref dropdown 6)))
                     (frame-width (emacs-frame-frame-pixel-width
                                   (emacs-frame-selected-frame))))
                (nelisp-gui-menu--open-dropdown
                 (nelisp-gui-menu--submenu-keymap (plist-get entry :definition))
                 (plist-get entry :sequence)
                 (if (< (+ right 120) frame-width) right
                   (max 0 (- (aref dropdown 4) 200)))
                 (+ (aref dropdown 5) (nth 2 item))))))))
      (nelisp-gui-menu--touch))))

(defun nelisp-gui-menu--note-mouse-invocation ()
  "Record a mouse event as `last-nonmenu-event' for a menu/tool-bar click.
GNU's menu and tool-bar selections are mouse invocations, so commands they
run prompt with dialogs (`next-read-file-uses-dialog-p', `use-dialog-box-p')."
  (setq nelisp-gui-menu--menu-invocation t)
  (let ((event (list 'mouse-1 (list (selected-window) 'menu-bar '(0 . 0) 0))))
    ;; The command loop republishes its own copy when it reads the menu
    ;; item's symbols; keep both in step.
    (when (boundp 'emacs-command-loop--last-nonmenu-event)
      (set 'emacs-command-loop--last-nonmenu-event event))
    (set 'last-nonmenu-event event)))

(defvar nelisp-gui-menu--menu-invocation nil
  "Non-nil from a mouse menu/tool-bar selection until its command starts.")

(defun nelisp-gui-menu--activate (level index)
  "Run item INDEX of dropdown LEVEL like GNU: close menus, feed its events."
  (let ((entry (nth index (aref (nth level nelisp-gui-menu--dropdowns) 2))))
    (when (and entry (plist-get entry :enabled) (not (plist-get entry :separator))
               (not (plist-get entry :submenu)))
      (nelisp-gui-menu--close-dropdowns)
      (nelisp-gui-menu--note-mouse-invocation)
      (apply #'emacs-command-loop-feed-events (append (plist-get entry :sequence) nil))
      (princ (format "GUI-MENU|label=%S|sequence=%S|\n"
                     (plist-get entry :label) (plist-get entry :sequence)))
      t)))

(defun nelisp-gui-menu--dropdowns-paint (renderer)
  "Draw the open GTK dropdowns into RENDERER."
  (let ((cr (aref renderer 1)))
    (dolist (dropdown nelisp-gui-menu--dropdowns)
      (let ((scale (aref dropdown 8)))
        (nelisp-gui-xcb-call "cairo_save" [:void :pointer] cr)
        (nelisp-gui-xcb-call "cairo_translate" [:void :pointer :double :double]
                             cr (float (aref dropdown 4)) (float (aref dropdown 5)))
        (nelisp-gui-xcb-call "cairo_scale" [:void :pointer :double :double]
                             cr (float scale) (float scale))
        (nelisp-gui-xcb-widget-draw (aref dropdown 0) cr)
        (nelisp-gui-xcb-call "cairo_restore" [:void :pointer] cr)))))

;;;; Keyboard navigation of open dropdowns (GTK menus grab the keyboard)

(defun nelisp-gui-menu--selectable-p (entry)
  (and entry (plist-get entry :enabled) (not (plist-get entry :separator))))

(defun nelisp-gui-menu--step (level delta)
  "Move dropdown LEVEL's selection by DELTA over selectable entries."
  (let* ((dropdown (nth level nelisp-gui-menu--dropdowns))
         (entries (aref dropdown 2)) (n (length entries))
         (index (or (aref dropdown 9) (if (> delta 0) -1 n)))
         (tries 0) found)
    (while (and (not found) (< tries n))
      (setq index (mod (+ index delta) n) tries (1+ tries))
      (when (nelisp-gui-menu--selectable-p (nth index entries))
        (setq found index)))
    (when found (nelisp-gui-menu--select level found))))

(defun nelisp-gui-menu--bar-boxes-ordered ()
  (sort (copy-sequence nelisp-gui-menu--boxes)
        (lambda (a b) (< (nth 0 a) (nth 0 b)))))

(defun nelisp-gui-menu--switch-bar (delta)
  "Open the menu bar item DELTA places from the open one."
  (let* ((boxes (nelisp-gui-menu--bar-boxes-ordered))
         (current (aref (car nelisp-gui-menu--dropdowns) 10))
         (index 0) position)
    (dolist (box boxes)
      (when (eq (nth 7 box) current) (setq position index))
      (setq index (1+ index)))
    (when (and position boxes)
      (nelisp-gui-menu--open-bar-item
       (nth (mod (+ position delta) (length boxes)) boxes))
      (when nelisp-gui-menu--dropdowns
        (nelisp-gui-menu--step 0 1)))))

(defun nelisp-gui-menu-key (event)
  "Handle key EVENT while a dropdown is open; return non-nil if consumed."
  (when nelisp-gui-menu--dropdowns
    (let* ((level (1- (length nelisp-gui-menu--dropdowns)))
           (dropdown (nth level nelisp-gui-menu--dropdowns))
           (selected (aref dropdown 9))
           (entry (and selected (nth selected (aref dropdown 2))))
           (from-bar (aref (car nelisp-gui-menu--dropdowns) 10)))
      (cond
       ((memq event '(27 7))
        (if (> level 0)
            (progn (nelisp-gui-menu--close-dropdowns level)
                   (nelisp-gui-menu--touch))
          (nelisp-gui-menu--close-dropdowns)))
       ((eq event 'down) (nelisp-gui-menu--step level 1))
       ((eq event 'up) (nelisp-gui-menu--step level -1))
       ((memq event '(13 kp-enter))
        (cond ((and entry (plist-get entry :submenu))
               (when (> (length nelisp-gui-menu--dropdowns) (1+ level))
                 (nelisp-gui-menu--step (1+ level) 1)))
              (entry (nelisp-gui-menu--activate level selected))))
       ((eq event 'right)
        (if (and entry (plist-get entry :submenu)
                 (> (length nelisp-gui-menu--dropdowns) (1+ level)))
            (nelisp-gui-menu--step (1+ level) 1)
          (when from-bar (nelisp-gui-menu--switch-bar 1))))
       ((eq event 'left)
        (if (> level 0)
            (progn (nelisp-gui-menu--close-dropdowns level)
                   (nelisp-gui-menu--touch))
          (when from-bar (nelisp-gui-menu--switch-bar -1)))))
      t)))

(defun nelisp-gui-menu--draw (renderer label x y width sequence definition
                                       &optional height)
  "Paint a menu item at pixel Y and record its transport hit box.
HEIGHT is the item's pixel height; the label is centred in it."
  (let* ((height (or height nelisp-gui-pango-line-height))
         (nelisp-gui-pango--row-inset x)
         (nelisp-gui-pango--body-y-offset
          (+ y (/ (- height nelisp-gui-pango-line-height) 2)))
         (face '((:foreground rgb 232 232 232) (:background rgb 52 68 84))))
    (when (> height nelisp-gui-pango-line-height)
      (nelisp-gui-pango--source renderer '(52 68 84))
      (nelisp-gui-pango--rect renderer x y (* width nelisp-gui-pango-cell-width) height)
      (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] (aref renderer 1)))
    (nelisp-gui-pango-run renderer (concat " " label) face 0 0 width)
    (push (list x y (* width nelisp-gui-pango-cell-width) height
                sequence definition label) nelisp-gui-menu--boxes)))

(defun nelisp-gui-menu-paint (renderer)
  "Render the active shared menu-bar map and the open shared popup."
  (setq nelisp-gui-menu--boxes nil)
  (let ((frame (if (fboundp 'nelisp-gui-pango--current-frame)
                   (nelisp-gui-pango--current-frame)
                 (emacs-frame-selected-frame)))
        (menu-bar-start (and nelisp-gui-pango--trace-fields (float-time))))
    (when (> (emacs-frame-menu-bar-lines frame) 0)
      (when (fboundp 'nemacs-main--startup-trace)
        (nemacs-main--startup-trace 'M)
        (nemacs-main--startup-trace 'M0))
      (if (numberp (nelisp-gui-menu-bar-layout
                    (emacs-frame-frame-pixel-width frame)))
          (nelisp-gui-menu-bar--paint renderer)
        (let ((col 0))
          (dolist (item (nelisp-gui-menu--top-level-items))
            (let ((width (+ 2 (length (car item)))))
              (nelisp-gui-menu--draw renderer (car item) (* col nelisp-gui-pango-cell-width) 0
                                     width (nth 1 item) (nth 2 item)
                                     (nelisp-gui-menu--bar-height))
              (setq col (+ col width)))))))
      (when (fboundp 'nemacs-main--startup-trace)
        (nemacs-main--startup-trace 'M1))
    (nelisp-gui-pango--trace-add-ms 4 menu-bar-start))
  (when nelisp-gui-menu--dropdowns
    (nelisp-gui-menu--dropdowns-paint renderer))
  (when (and nelisp-gui-menu--popup (not (eq (car nelisp-gui-menu--popup) 'gtk)))
    (let ((items (nth 0 nelisp-gui-menu--popup)) (x (nth 1 nelisp-gui-menu--popup))
          (row (nth 2 nelisp-gui-menu--popup)) (width 20))
      ;; The native toolbar is painted underneath.  Give popup rows an
      ;; opaque menu surface so GTK icons cannot show through its hit region.
      (nelisp-gui-pango--source renderer '(52 68 84))
      (let ((y (nelisp-gui-menu--popup-y row)))
        (nelisp-gui-pango--rect renderer x y
                                (* width nelisp-gui-pango-cell-width)
                                (* (length items) nelisp-gui-pango-line-height))
        (nelisp-gui-xcb-call "cairo_fill" [:void :pointer] (aref renderer 1))
        (dolist (item items)
          (nelisp-gui-menu--draw renderer (car item) x y width (nth 1 item) (nth 2 item))
          (setq y (+ y nelisp-gui-pango-line-height)))))))

(defun nelisp-gui-menu--popup-y (row)
  "Return the pixel top of popup ROW; `bar' opens just below the menu bar."
  (if (eq row 'bar)
      (max (nelisp-gui-menu--bar-height) nelisp-gui-pango-line-height)
    (* row nelisp-gui-pango-line-height)))

(defun nelisp-gui-menu-pointer (raw)
  "Consume menu UI pointer input; enqueue selected ordinary key sequences."
  (if (nelisp-gui-menu--gtk-available-p)
      (nelisp-gui-menu--gtk-pointer raw)
    (nelisp-gui-menu--fallback-pointer raw)))

(defun nelisp-gui-menu--bar-hit (x y)
  "Return the menu bar hit box under X, Y, or nil."
  (let (hit)
    (dolist (box nelisp-gui-menu--boxes)
      (when (and (>= x (nth 0 box)) (< x (+ (nth 0 box) (nth 2 box)))
                 (>= y (nth 1 box)) (< y (+ (nth 1 box) (nth 3 box))))
        (setq hit box)))
    hit))

(defun nelisp-gui-menu--submenu-keymap (definition)
  "Return the keymap DEFINITION denotes, following a symbol's function cell
\(GNU `keymapp' accepts a symbol whose function is a keymap), or nil."
  (cond ((emacs-keymap-keymapp definition) definition)
        ((and (symbolp definition) definition (fboundp definition))
         (let ((fn (condition-case nil (indirect-function definition) (error nil))))
           (and (emacs-keymap-keymapp fn) fn)))))

(defun nelisp-gui-menu--nonempty-submenu-p (definition)
  "Non-nil when DEFINITION is a keymap with at least one binding.
gtkutil.c shows an empty submenu (e.g. an unused Paste from Kill Menu) as
a plain item without an arrow."
  (let ((map (nelisp-gui-menu--submenu-keymap definition)) (found nil))
    (when map
      (dolist (element (cdr map))
        (when (or (consp element) (and (vectorp element) (> (length element) 0)))
          (setq found t)))
      found)))

(defun nelisp-gui-menu--open-bar-item (box)
  "Open the dropdown of menu bar hit BOX, closing any other menu."
  (nelisp-gui-menu--close-dropdowns)
  ;; GNU runs `menu-bar-update-hook' when the menu bar is activated; it
  ;; rebuilds dynamic menus such as the Buffers list.  Look the item up again
  ;; afterwards, since the hook may have replaced its keymap.
  (condition-case nil (run-hooks 'menu-bar-update-hook) (error nil))
  (let* ((sequence (nth 4 box))
         (fresh (condition-case nil
                    (or (emacs-keymap-menu-binding sequence) (key-binding sequence))
                  (error nil)))
         (definition (or (nelisp-gui-menu--submenu-keymap fresh) (nth 5 box))))
    (if (emacs-keymap-keymapp definition)
        (nelisp-gui-menu--open-dropdown definition sequence (nth 0 box)
                                        (+ (nth 1 box) (nth 3 box)) (nth 7 box))
      (apply #'emacs-command-loop-feed-events (append sequence nil))
      (princ (format "GUI-MENU|label=%S|sequence=%S|\n" (nth 6 box) sequence)))))

(defun nelisp-gui-menu--gtk-pointer (raw)
  "GNU GTK menu behavior: press opens, hover follows, release activates."
  (let* ((type (nth 0 raw)) (button (nth 1 raw)) (x (nth 2 raw)) (y (nth 3 raw))
         (open nelisp-gui-menu--dropdowns)
         (drop (and open (nelisp-gui-menu--dropdown-hit x y)))
         (bar (nelisp-gui-menu--bar-hit x y))
         (consumed nil))
    (cond
     ;; Context menu (mouse-3) at the pointer.
     ((and (= type 4) (= button 3) (not drop))
      (let ((map (emacs-keymap-menu-binding [context-menu])))
        (when (emacs-keymap-keymapp map)
          (nelisp-gui-menu--close-dropdowns)
          (nelisp-gui-menu--open-dropdown map [context-menu] x y)
          (setq nelisp-gui-menu--suppress-release t consumed t))))
     ((= type 4)
      (cond
       (drop (setq consumed t))
       ((and bar (= button 1))
        (if (and open (eq (aref (car open) 10) (nth 7 bar)))
            (nelisp-gui-menu--close-dropdowns)
          (nelisp-gui-menu--open-bar-item bar))
        (setq nelisp-gui-menu--suppress-release t consumed t))
       (open
        ;; GNU: a click outside an open menu only closes it.
        (nelisp-gui-menu--close-dropdowns)
        (setq nelisp-gui-menu--suppress-release t consumed t))))
     ((= type 6)
      (cond
       ((and drop (nth 1 drop))
        (nelisp-gui-menu--select (nth 0 drop) (nth 1 drop)) (setq consumed t))
       (drop (setq consumed t))
       ((and open bar (not (eq (aref (car open) 10) (nth 7 bar))))
        ;; Moving along the bar switches menus while one is open.
        (nelisp-gui-menu--open-bar-item bar) (setq consumed t))
       (open (setq consumed t))))
     ((= type 5)
      (cond
       ((and drop (nth 1 drop))
        (nelisp-gui-menu--activate (nth 0 drop) (nth 1 drop))
        (setq nelisp-gui-menu--suppress-release nil consumed t))
       ((or drop nelisp-gui-menu--suppress-release open)
        (setq nelisp-gui-menu--suppress-release nil consumed t)))))
    consumed))

(defun nelisp-gui-menu--fallback-pointer (raw)
  "Menu pointer handling when GTK is unavailable (cell-drawn popups)."
  (let ((type (nth 0 raw)) (button (nth 1 raw)) (x (nth 2 raw)) (y (nth 3 raw)) hit consumed)
    (dolist (box nelisp-gui-menu--boxes)
      (when (and (>= x (nth 0 box)) (< x (+ (nth 0 box) (nth 2 box)))
                 (>= y (nth 1 box)) (< y (+ (nth 1 box) (nth 3 box)))) (setq hit box)))
    (cond
     ((and (= type 5) nelisp-gui-menu--suppress-release)
      (setq nelisp-gui-menu--suppress-release nil consumed t))
     ((and (= type 4) (= button 1) hit)
      (let ((sequence (nth 4 hit)) (definition (nth 5 hit)))
        (if (emacs-keymap-keymapp definition)
            (setq nelisp-gui-menu--popup
                  (list (emacs-keymap-menu-items definition sequence) (nth 0 hit) 'bar))
          (setq nelisp-gui-menu--popup nil)
          (apply #'emacs-command-loop-feed-events (append sequence nil))
          (princ (format "GUI-MENU|label=%S|sequence=%S|\n" (nth 6 hit) sequence))))
      (setq nelisp-gui-menu--suppress-release t consumed t))
     ((and (= type 4) (= button 3))
      (let ((map (emacs-keymap-menu-binding [context-menu])))
        (when (emacs-keymap-keymapp map)
          (setq nelisp-gui-menu--popup
                (list (emacs-keymap-menu-items map [context-menu]) x (/ y nelisp-gui-pango-line-height))
                nelisp-gui-menu--suppress-release t consumed t))))
     ((and nelisp-gui-menu--popup (= type 4)) (setq nelisp-gui-menu--popup nil)))
    (when consumed (setq nelisp-gui-frontend--paint-needed t))
    consumed))
(provide 'nelisp-gui-menu)
