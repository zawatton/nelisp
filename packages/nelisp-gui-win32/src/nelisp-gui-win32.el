;;; nelisp-gui-win32.el --- Native Win32 frontend -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; The Win32 DLL owns the window, keyboard transport, and GDI glyph painting.
;; Shared Lisp redisplay owns glyph layout and realized foregrounds; buffer
;; contents, point, key lookup, command execution, minibuffer reads, timers,
;; and processes remain owned by the shared editor libraries.

;;; Code:
(require 'cl-lib)
(require 'emacs-command-loop)
(require 'emacs-keymap)
(require 'emacs-window)
(require 'emacs-frame)
(require 'emacs-frame-pixels)
(require 'emacs-toolbar)
(require 'emacs-redisplay)
(require 'emacs-minibuffer)
(require 'emacs-edit-builtins)
(require 'emacs-select)
(require 'emacs-mouse)
(require 'nl-ffi-memory)
(require 'nelisp-native-windows)

(declare-function ptr-call "ext:nelisp-runtime")
(declare-function ptr-write-bytes "ext:nelisp-runtime")
(declare-function ptr-write-u8 "ext:nelisp-runtime")
(declare-function ptr-read-u8 "ext:nelisp-runtime")
(declare-function ptr-read-u32 "ext:nelisp-runtime")
(declare-function nelisp-ec-buffer-p "emacs-edit-builtins")
(declare-function nelisp-ec-current-buffer "emacs-edit-builtins")
(declare-function nelisp-ec-set-buffer "emacs-edit-builtins")
(declare-function nelisp-ec-buffer-string "emacs-edit-builtins")
(declare-function nelisp-ec-point "emacs-edit-builtins")
(declare-function nelisp-ec-point-min "emacs-edit-builtins")
(declare-function nelisp-ec-forward-char "emacs-edit-builtins")
(declare-function nelisp-ec-backward-char "emacs-edit-builtins")
(declare-function emacs-command-loop-command-execute "emacs-command-loop")
(declare-function emacs-command-loop-key-dispatch-plan "emacs-command-loop")
(declare-function emacs-command-loop-key-dispatch-run-plan "emacs-command-loop")
(declare-function emacs-command-loop-key-dispatch-direct-funcall "emacs-command-loop")
(declare-function emacs-command-loop-feed-events "emacs-command-loop")
(declare-function emacs-command-loop-read-event "emacs-command-loop")
(declare-function emacs-command-loop-pending-p "emacs-command-loop")
(declare-function emacs-command-loop-wait "emacs-command-loop")
(declare-function event-convert-list "emacs-subr-extras")
(declare-function emacs-keymap-menu-binding "emacs-keymap")
(declare-function emacs-keymap-menu-items "emacs-keymap")
(declare-function emacs-keymap-map-keymap "emacs-keymap")
(declare-function emacs-keymap-chain-at "emacs-keymap")
(declare-function emacs-keymap-lookup-key "emacs-keymap")
(declare-function emacs-keymap-keymapp "emacs-keymap")
(declare-function emacs-keymap-keymap-parent "emacs-keymap")
(declare-function emacs-keymap-current-global-map "emacs-keymap")
(declare-function emacs-keymap-define-key "emacs-keymap")
(declare-function tool-bar-make-keymap-1 "tool-bar")
(declare-function emacs-toolbar-icon-file "emacs-toolbar")
(declare-function emacs-keymap-set-keymap-parent "emacs-keymap")
(declare-function emacs-keymap-use-global-map "emacs-keymap")
(declare-function emacs-edit-self-insert-direct "emacs-edit-builtins")
(declare-function char-valid-p "ext:nelisp" (character))
(declare-function emacs-fileio-run-save-buffer-command
                  "emacs-fileio-builtins" (&rest plist))
;; FIXME: `emacs-frame-frame-parameters' has no setf expander, so the teardown
;; `setf' below signals inside `ignore-errors' and does nothing.
(declare-function \(setf\ emacs-frame-frame-parameters\) "emacs-frame"
                  (value &optional frame))
;; Unknown to an Emacs built without a window system.
(defvar scroll-bar-mode)
(defvar previous-scroll-bar-mode)
(defvar nemacs-main--repaint-hint)
(defvar nemacs-main--single-key-cache)
(defvar nemacs-main--single-key-cache-map)
(defvar nemacs-main--global-keymap)
(defvar nemacs-main--quit-flag)
(defvar last-input-event)
(defvar last-command-event)
(defvar emacs-command-loop-input-poll-function)
(defvar emacs-command-loop-input-pending-function)
(defvar emacs-command-loop-input-file-descriptor)
(defvar emacs-minibuffer-redisplay-function)
(defvar emacs-minibuffer--key-fn)
(defvar emacs-minibuffer--window)
(defvar emacs-window--root)
(defvar menu-bar-mode)
(defvar menu-bar-final-items)
(defvar tool-bar-mode)
(defvar tool-bar-map)
(defvar tool-bar-always-show-default)

(defconst nelisp-gui-win32--glyph-body-origin-x 7
  "Measured Win32 body TextOut origin for the matched Courier New cell grid.")
(defconst nelisp-gui-win32--glyph-preserved-origin-x 12
  "Legacy glyph origin retained for mode-line, minibuffer and echo rows.")

(defvar nelisp-gui-win32-dll-environment-variable "NELISP_WIN32_GUI_DLL"
  "Environment variable naming the absolute Win32 GUI bridge DLL path.")
(defvar nelisp-gui-win32--dll nil)
(defvar nelisp-gui-win32--dll-free nil)
(defvar nelisp-gui-win32--handle nil)
(defvar nelisp-gui-win32--open nil)
(defvar nelisp-gui-win32--poll nil)
(defvar nelisp-gui-win32--mouse-next nil)
(defvar nelisp-gui-win32--render nil)
(defvar nelisp-gui-win32--render-glyphs nil)
(defvar nelisp-gui-win32--geometry nil)
(defvar nelisp-gui-win32--scrollbars-update nil)
(defvar nelisp-gui-win32--scrollbar-next nil)
(defvar nelisp-gui-win32--scrollbar-width nil)
(defvar nelisp-gui-win32--get-last-error nil)
(defvar nelisp-gui-win32--close nil)
(defvar nelisp-gui-win32--clipboard-set nil)
(defvar nelisp-gui-win32--clipboard-get nil)
(defvar nelisp-gui-win32--clipboard-owner nil)
(defvar nelisp-gui-win32--clipboard-exists nil)
(defvar nelisp-gui-win32--menu-begin nil)
(defvar nelisp-gui-win32--menu-popup nil)
(defvar nelisp-gui-win32--menu-item nil)
(defvar nelisp-gui-win32--menu-install nil)
(defvar nelisp-gui-win32--menu-abort nil)
(defvar nelisp-gui-win32--menu-busy nil)
(defvar nelisp-gui-win32--menu-ack nil)
(defvar nelisp-gui-win32--menu-sequences (make-hash-table :test #'eql))
(defvar nelisp-gui-win32--menu-signature :uninitialized)
(defvar nelisp-gui-win32--toolbar-update nil)
(defvar nelisp-gui-win32--toolbar-rect nil)
(defvar nelisp-gui-win32--toolbar-layout nil)
(defvar nelisp-gui-win32--toolbar-sequences (make-hash-table :test #'eql))
(defvar nelisp-gui-win32--toolbar-rects (make-hash-table :test #'eql))
(defvar nelisp-gui-win32--toolbar-ids (make-hash-table :test #'equal))
(defvar nelisp-gui-win32--toolbar-next-id 0)
(defvar nelisp-gui-win32--toolbar-signature :uninitialized)
(defvar nelisp-gui-win32--toolbar-icons (make-hash-table :test #'equal))
(defvar nelisp-gui-win32--close-requested nil)
(defvar nelisp-gui-win32--old-find-file-binding nil)
(defvar nelisp-gui-win32--old-save-buffer-binding nil)
(defvar nelisp-gui-win32--old-visit-function nil)
(defvar nelisp-gui-win32--old-save-function nil)
(defvar nelisp-gui-win32--force-render t)
(defvar nelisp-gui-win32--last-text nil)
(defvar nelisp-gui-win32--last-point nil)
(defvar nelisp-gui-win32--last-glyph-payload nil)
(defvar nelisp-gui-win32--redisplay nil)
(defvar nelisp-gui-win32--last-geometry nil)
(defvar nelisp-gui-win32--published-pixel-cells nil)
(defvar nelisp-gui-win32--published-hit-rows nil)
(defvar nelisp-gui-win32--pending-hit-rows nil)
(defvar nelisp-gui-win32--hit-row-cache (make-hash-table :test #'eq))
(defvar nelisp-gui-win32--prefix [])
(defvar nelisp-gui-win32--motion-adapters
  '((forward-char . nelisp-ec-forward-char)
    (backward-char . nelisp-ec-backward-char)))

(defun nelisp-gui-win32--signed-i32 (value)
  "Interpret VALUE's low 32 bits as a signed C int."
  (let ((low (logand value #xffffffff)))
    (if (>= low #x80000000) (- low #x100000000) low)))

(defun nelisp-gui-win32--kernel-export (module name)
  "Resolve ASCII NAME from MODULE, returning its address or signaling."
  (let* ((bytes (encode-coding-string name 'us-ascii))
         (scratch (nelisp-native-windows-buffer (1+ (length bytes))))
         (index 0))
    (unwind-protect
        (progn
          (while (< index (length bytes))
            (ptr-write-u8 scratch index (aref bytes index))
            (setq index (1+ index)))
          (ptr-write-u8 scratch index 0)
          (let ((address (nelisp-native-windows-call "GetProcAddress" module scratch)))
            (unless (> address 0)
              (error "Win32 GUI: missing kernel32 export %s" name))
            address))
      (nelisp-native-windows-free scratch))))

(defun nelisp-gui-win32--load-bridge ()
  "Load the bridge DLL and cache its ABI entry points."
  (let* ((kernel-name (nelisp-native-windows-wide "kernel32.dll"))
         (kernel nil)
         (module-buffer nil)
         (load-address nil)
         (path (getenv nelisp-gui-win32-dll-environment-variable))
         (exe (nelisp-native-windows-module-path))
         (dll-path nil))
    (unwind-protect
        (progn
          (setq kernel (nelisp-native-windows-call "GetModuleHandleW" kernel-name))
          (unless (> kernel 0) (error "Win32 GUI: kernel32 handle unavailable"))
          (setq load-address (nelisp-gui-win32--kernel-export kernel "LoadLibraryW")
                nelisp-gui-win32--get-last-error
                (nelisp-gui-win32--kernel-export kernel "GetLastError")
                nelisp-gui-win32--dll-free
                (nelisp-gui-win32--kernel-export kernel "FreeLibrary"))
          (when (and path (not (equal path ""))
                     (not (file-name-absolute-p path)))
            (error "%s must name an absolute DLL path"
                   nelisp-gui-win32-dll-environment-variable))
          (setq dll-path
                (if (and path (not (equal path ""))) path
                  (expand-file-name "nelisp-win32-gui.dll"
                                    (file-name-directory
                                     (subst-char-in-string ?\\ ?/ exe))))
                module-buffer (nelisp-native-windows-wide dll-path)
                nelisp-gui-win32--dll
                (ptr-call load-address module-buffer
                          0 0 0 0 0))
          (unless (> nelisp-gui-win32--dll 0)
            (error "Win32 GUI: could not load %s" dll-path))
          (let ((scratch (nelisp-native-windows-buffer 64)))
            (unwind-protect
                (progn
                  (setq nelisp-gui-win32--open
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_open")
                        nelisp-gui-win32--poll
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_poll")
                        nelisp-gui-win32--mouse-next
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_mouse_next")
                        nelisp-gui-win32--render
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_render")
                        nelisp-gui-win32--render-glyphs
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_render_glyphs")
                        nelisp-gui-win32--geometry
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_geometry")
                        nelisp-gui-win32--scrollbars-update
                        (nelisp-gui-win32--resolve-export-optional scratch "nelisp_win32_scrollbars_update")
                        nelisp-gui-win32--scrollbar-next
                        (nelisp-gui-win32--resolve-export-optional scratch "nelisp_win32_scrollbar_next")
                        nelisp-gui-win32--scrollbar-width
                        (nelisp-gui-win32--resolve-export-optional scratch "nelisp_win32_scrollbar_width")
                        nelisp-gui-win32--menu-begin
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_menu_begin")
                        nelisp-gui-win32--menu-popup
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_menu_popup")
                        nelisp-gui-win32--menu-item
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_menu_item")
                        nelisp-gui-win32--menu-install
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_menu_install")
                        nelisp-gui-win32--menu-abort
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_menu_abort")
                        nelisp-gui-win32--menu-busy
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_menu_busy")
                        nelisp-gui-win32--menu-ack
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_menu_ack")
                        nelisp-gui-win32--toolbar-update
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_toolbar_update")
                        nelisp-gui-win32--toolbar-rect
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_toolbar_rect")
                        nelisp-gui-win32--toolbar-layout
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_toolbar_layout")
                        nelisp-gui-win32--close
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_close")
                        nelisp-gui-win32--clipboard-set
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_clipboard_set")
                        nelisp-gui-win32--clipboard-get
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_clipboard_get")
                        nelisp-gui-win32--clipboard-owner
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_clipboard_owner")
                        nelisp-gui-win32--clipboard-exists
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_clipboard_exists")))
              (nelisp-native-windows-free scratch))))
      (nelisp-native-windows-free kernel-name)
      (when module-buffer (nelisp-native-windows-free module-buffer)))))

(defun nelisp-gui-win32--clipboard-set (type text)
  "Set Win32 CF_UNICODETEXT for shared selection TYPE to TEXT."
  (when (and (eq type 'CLIPBOARD) (stringp text)
             (<= (length text) 2097152))
    (let ((units nil) (count 0) (buffer nil) (ok nil))
      (mapc (lambda (char)
              (cond
               ((or (= char 0) (< char 0) (> char #x10ffff)
                    (<= #xd800 char #xdfff))
                (error "Win32 clipboard: invalid Unicode text"))
               ((< char #x10000)
                (push char units) (setq count (1+ count)))
               (t
                (let ((word (- char #x10000)))
                  (push (+ #xd800 (ash word -10)) units)
                  (push (+ #xdc00 (logand word #x3ff)) units)
                  (setq count (+ count 2)))))) text)
      (when (> count 2097152) (error "Win32 clipboard: text is too large"))
      (setq buffer (nelisp-native-windows-buffer (* 2 (1+ count))))
      (unwind-protect
          (let ((index 0))
            (dolist (unit (nreverse units))
              (ptr-write-u8 buffer (* 2 index) (logand unit 255))
              (ptr-write-u8 buffer (1+ (* 2 index)) (ash unit -8))
              (setq index (1+ index)))
            (setq ok (= 1 (ptr-call nelisp-gui-win32--clipboard-set
                                    nelisp-gui-win32--handle buffer count 0 0 0))))
        (nelisp-native-windows-free buffer))
      (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
        (princ (format "WIN32-GUI-CLIPBOARD-SET|units=%d|ok=%S|\n" count ok)))
      (unless ok (error "Win32 clipboard: could not publish CF_UNICODETEXT")))))

(defun nelisp-gui-win32--clipboard-get (type target)
  "Read Win32 CF_UNICODETEXT for shared selection TARGET."
  (when (and (eq type 'CLIPBOARD)
             (memq target '(TARGETS UTF8_STRING TEXT STRING)))
    (let ((count (nelisp-gui-win32--signed-i32
                  (ptr-call nelisp-gui-win32--clipboard-get
                            nelisp-gui-win32--handle 0 0 0 0 0))))
      (cond
       ((< count 0) nil)
       ((> count 2097152) (error "Win32 clipboard: text is too large"))
       (t
        (let ((buffer (nelisp-native-windows-buffer (* 2 (1+ count))))
              text copied)
          (unwind-protect
              (progn
                (setq copied (nelisp-gui-win32--signed-i32
                               (ptr-call nelisp-gui-win32--clipboard-get
                                         nelisp-gui-win32--handle buffer (1+ count) 0 0 0)))
                (unless (= copied count)
                  (error "Win32 clipboard: clipboard changed while reading"))
                (setq text (nelisp-native-windows-decode-wide buffer count)))
            (nelisp-native-windows-free buffer))
          (if (eq target 'TARGETS)
              [TARGETS UTF8_STRING TEXT STRING]
            (replace-regexp-in-string "\r\n" "\n" text t t))))))))

(defun nelisp-gui-win32--clipboard-owner-p (type)
  "Whether this Win32 frame owns CF_UNICODETEXT."
  (and (eq type 'CLIPBOARD)
       (= 1 (nelisp-gui-win32--signed-i32
             (ptr-call nelisp-gui-win32--clipboard-owner
                       nelisp-gui-win32--handle 0 0 0 0 0)))))

(defun nelisp-gui-win32--clipboard-exists-p (type)
  "Whether Win32 currently exposes CF_UNICODETEXT."
  (and (eq type 'CLIPBOARD)
       (= 1 (nelisp-gui-win32--signed-i32
             (ptr-call nelisp-gui-win32--clipboard-exists
                       nelisp-gui-win32--handle 0 0 0 0 0)))))

(defun nelisp-gui-win32--install-clipboard ()
  "Install the shared select.el callbacks for the Win32 clipboard."
  (emacs-select-install
   (list :set #'nelisp-gui-win32--clipboard-set
         :get #'nelisp-gui-win32--clipboard-get
         :owner #'nelisp-gui-win32--clipboard-owner-p
         :exists #'nelisp-gui-win32--clipboard-exists-p))
  (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
    (princ (format "WIN32-GUI-CLIPBOARD-READY|cut=%S|paste=%S|backend=%S|\n"
                   (functionp interprogram-cut-function)
                   (functionp interprogram-paste-function)
                   (emacs-select-display-selections-p)))))
(defun nelisp-gui-win32--resolve-export (scratch name)
  "Resolve NAME from the currently loaded bridge using SCRATCH storage."
  (let ((bytes (encode-coding-string name 'us-ascii)) (index 0))
    (while (< index (length bytes))
      (ptr-write-u8 scratch index (aref bytes index))
      (setq index (1+ index)))
    (ptr-write-u8 scratch index 0)
    (let ((address
           (nelisp-native-windows-call "GetProcAddress"
                                       nelisp-gui-win32--dll scratch)))
      (unless (> address 0)
        (error "Win32 GUI: missing bridge export %s" name))
      address)))

(defun nelisp-gui-win32--resolve-export-optional (scratch name)
  "Resolve bridge NAME, returning nil when an older DLL lacks the export."
  (condition-case nil
      (nelisp-gui-win32--resolve-export scratch name)
    (error nil)))

(defun nelisp-gui-win32--event (code)
  "Convert one Win32 bridge CODE to a canonical Emacs event."
  (let* ((base (logand code #x3fffff))
         (special (cdr (assq base
                             '((2097153 . left) (2097154 . right)
                               (2097155 . up) (2097156 . down)
                               (2097157 . home) (2097158 . end)
                               (2097159 . delete) (2097160 . prior)
                               (2097161 . next)))))
         (modifiers
          (delq nil
                (list (and (/= 0 (logand code #x02000000)) 'shift)
                      (and (/= 0 (logand code #x04000000)) 'control)
                      (and (/= 0 (logand code #x08000000)) 'meta)))))
    (cond
     (special (if modifiers
                  (event-convert-list (append modifiers (list special)))
                special))
     ((= code 8) 127)
     ((and (>= code 1) (<= code #x10ffff)
           (or (not (fboundp 'char-valid-p)) (char-valid-p code)))
      code)
     (t (error "Win32 GUI: unsupported key code %d" code)))))

(defun nelisp-gui-win32--scrollbar-records (frame windows geometry
                                                 &optional mode-line-row)
  "Return native scrollbar records for FRAME, WINDOWS and measured GEOMETRY."
  (let* ((line (nth 3 geometry))
         (client-width (nth 0 geometry)) (client-height (nth 1 geometry))
         (width (max 1 (nelisp-gui-win32--signed-i32
                        (ptr-call nelisp-gui-win32--scrollbar-width 0 0 0 0 0 0))))
         (frame-cols (emacs-frame-width frame)) (records nil))
    (when (nelisp-gui-win32--scrollbars-enabled-p frame)
     (dolist (window windows)
      (when (and (emacs-window-p window) (emacs-window-leaf-p window)
                 (not (emacs-window-window-parameter window 'minibuffer)))
        (let* ((edges (emacs-window-window-edges window))
               (top (nth 1 edges))
               (bottom-row (nth 3 edges))
               ;; Window edges are (left top right bottom), with right
               ;; already absolute in the shared frame grid.
               (right-col (nth 2 edges))
               (x-right (if (>= right-col frame-cols)
                            client-width
                          (/ (+ (* client-width right-col)
                                (/ frame-cols 2))
                             frame-cols)))
               (x-left (- x-right width))
               (y-top (emacs-frame-pixels-body-y top frame))
               ;; A lower leaf ends above the native mode/minibuffer rows;
               ;; upper leaves end at their own shared mode-line row.
               (y-bottom (if (>= bottom-row
                                (1- (nelisp-gui-win32--ordinary-bottom-row frame)))
                             (nelisp-gui-win32--native-detached-row-y
                              (or mode-line-row (1- bottom-row))
                              (or mode-line-row (1- bottom-row)) frame line)
                           (emacs-frame-pixels-body-y
                            (max (1+ top) (1- bottom-row)) frame)))
               (buffer (emacs-window-window-buffer window))
               (minimum (if (nelisp-gui-win32--pure-buffer-p buffer)
                            1 (with-current-buffer buffer (point-min))))
               (maximum (if (nelisp-gui-win32--pure-buffer-p buffer)
                            (1+ (nelisp-ec-buffer-size buffer))
                          (with-current-buffer buffer (point-max))))
               (start (max minimum (min maximum (emacs-window-window-start window))))
               (end (max start (min maximum (emacs-window-window-end window))))
               (range (max 1 (- maximum minimum)))
               (page (max 1 (min range (- end start))))
               (pos (max 0 (min (- range page) (- start minimum)))))
          (when (and (> x-left -1) (< y-top y-bottom)
                     (<= x-right client-width) (<= y-bottom client-height))
            (push (list (emacs-window-id window) x-left y-top x-right y-bottom
                        0 range page pos 3) records))))))
    (nreverse records)))

(defun nelisp-gui-win32--scrollbars-enabled-p (frame)
  "Return non-nil when FRAME or the global mode requests scrollbars."
  (let* ((entry (assq 'vertical-scroll-bars
                      (emacs-frame-frame-parameters frame)))
         (side (emacs-frame-frame-parameter frame 'vertical-scroll-bars)))
    (cond ((memq side '(left right)) t)
          (entry nil)
          ((and (boundp 'scroll-bar-mode) scroll-bar-mode) t)
          (t nil))))

(defun nelisp-gui-win32--initial-scroll-bars (frame)
  "Choose FRAME's scrollbar side while preserving explicit nil defaults."
  (let* ((side (emacs-frame-frame-parameter frame 'vertical-scroll-bars))
         (frame-entry (assq 'vertical-scroll-bars
                            (emacs-frame-frame-parameters frame)))
         (initial (and (boundp 'initial-frame-alist)
                       (assq 'vertical-scroll-bars initial-frame-alist)))
         (default (and (boundp 'default-frame-alist)
                       (assq 'vertical-scroll-bars default-frame-alist))))
    (cond ((memq side '(left right)) side)
          (frame-entry (cdr frame-entry))
          (initial (cdr initial))
          (default (cdr default))
          ((and (boundp 'scroll-bar-mode)
                (memq scroll-bar-mode '(left right))) scroll-bar-mode)
          ((and (boundp 'default-frame-scroll-bars)
                (memq default-frame-scroll-bars '(left right)))
           default-frame-scroll-bars)
          (t 'right))))

(defun nelisp-gui-win32--scroll-bar-mode-changed (&rest _)
  "Mirror GNU's global scrollbar mode into the shared Win32 frame."
  (let* ((frame (emacs-frame-selected-frame))
         (value (and (boundp 'scroll-bar-mode) scroll-bar-mode))
         (side (if value
                   (if (memq value '(left right)) value 'right)
                 nil)))
    (emacs-frame-set-frame-parameter frame 'vertical-scroll-bars side)
    (setq nelisp-gui-win32--force-render t)))

(defun nelisp-gui-win32--toggle-scroll-bar-changed (&rest _)
  "Refresh Win32 scrollbar geometry after a frame-local toggle."
  (setq nelisp-gui-win32--force-render t))

(defun nelisp-gui-win32--reserve-scrollbar-columns (windows geometry)
  "Set shared body capacity for every live Win32 text leaf."
  (let* ((cell (max 1 (nth 2 geometry)))
         (width (and nelisp-gui-win32--scrollbar-width
                     (max 1 (nelisp-gui-win32--signed-i32
                             (ptr-call nelisp-gui-win32--scrollbar-width
                                       0 0 0 0 0 0)))))
         (columns (and width (nelisp-gui-win32--scrollbars-enabled-p
                              (emacs-frame-selected-frame))
                       (/ (+ width cell -1) cell))))
    (dolist (window windows)
      (when (and (emacs-window-p window) (emacs-window-leaf-p window))
        (emacs-window-set-window-parameter
         window 'emacs-redisplay-native-body-columns-reserved
         columns)))))

(defun nelisp-gui-win32--clear-scrollbar-reservations ()
  "Clear frontend-owned body capacity on shutdown."
  (dolist (window (emacs-window-window-list nil t))
    (when (and (emacs-window-p window) (emacs-window-leaf-p window))
      (emacs-window-set-window-parameter
       window 'emacs-redisplay-native-body-columns-reserved nil))))

(defun nelisp-gui-win32--sync-scrollbars (frame windows geometry
                                               &optional mode-line-row)
  "Publish bounded NBS1 scrollbar geometry and ranges to the bridge."
  (when (and nelisp-gui-win32--scrollbars-update
             nelisp-gui-win32--scrollbar-width)
   (let* ((records (nelisp-gui-win32--scrollbar-records
                    frame windows geometry mode-line-row))
         (count (length records)) (size (+ 16 (* count 40)))
         (owner (nl-ffi-memory-allocate size))
         (address (nl-ffi-memory-address owner)))
    (unwind-protect
        (progn
          (nelisp-gui-win32--write-u32le address 0 #x3153424e)
          (nelisp-gui-win32--write-u32le address 4 count)
          (nelisp-gui-win32--write-u32le address 8 size)
          (nelisp-gui-win32--write-u32le address 12 0)
          (let ((offset 16))
            (dolist (record records)
              (dolist (value record)
                (nelisp-gui-win32--write-u32le address offset value)
                (setq offset (+ offset 4)))))
          (unless (= 1 (nelisp-gui-win32--signed-i32
                        (ptr-call nelisp-gui-win32--scrollbars-update
                                  nelisp-gui-win32--handle address size 0 0 0)))
            (error "Win32 GUI: native scrollbar snapshot failed")))
      (nl-ffi-memory-release owner)))))

(defun nelisp-gui-win32--scrollbar-event ()
  "Consume one native scroll action and apply it to its target window."
  (let* ((owner (nl-ffi-memory-allocate 28))
         (address (nl-ffi-memory-address owner)))
    (unwind-protect
        (when (= 1 (nelisp-gui-win32--signed-i32
                    (ptr-call nelisp-gui-win32--scrollbar-next
                              nelisp-gui-win32--handle address 28 0 0 0)))
          (let* ((id (nelisp-gui-win32--signed-i32 (ptr-read-u32 address 0)))
                 (action (ptr-read-u32 address 4))
                 (track (ptr-read-u32 address 8))
                 (window (cl-find-if
                          (lambda (candidate)
                            (and (emacs-window-p candidate)
                                 (= id (emacs-window-id candidate))))
                          (emacs-window-window-list nil t))))
            (when (and window (emacs-window-leaf-p window)
                       (not (emacs-window-window-parameter window 'minibuffer)))
              (let* ((buffer (emacs-window-window-buffer window))
                     (minimum (if (nelisp-gui-win32--pure-buffer-p buffer) 1
                                (with-current-buffer buffer (point-min))))
                     (maximum (if (nelisp-gui-win32--pure-buffer-p buffer)
                                  (1+ (nelisp-ec-buffer-size buffer))
                                (with-current-buffer buffer (point-max))))
                     (page (max 1 (- (window-body-height window) 2)))
                     (old-start (emacs-window-window-start window))
                     (amount (pcase action
                               (0 -1) (1 1) (2 (- page)) (3 page)
                               (_ 0)))
                     (target
                      (cond ((memq action '(6)) minimum)
                            ((= action 7) (max minimum (- maximum page)))
                            ((memq action '(4 5))
                             (max minimum (min maximum (+ minimum track))))
                            ((/= amount 0)
                             (if (nelisp-gui-win32--pure-buffer-p buffer)
                                 (emacs-window--line-offset buffer old-start amount)
                               (with-current-buffer buffer
                                 (save-excursion
                                   (goto-char old-start)
                                   (forward-line amount)
                                   (point)))))))
                     (new-start
                      (if (and (memq action '(4 5))
                               (nelisp-gui-win32--pure-buffer-p buffer))
                          (emacs-window--bol buffer target)
                        (if (and (memq action '(4 5))
                                 (not (nelisp-gui-win32--pure-buffer-p buffer)))
                            (with-current-buffer buffer
                              (save-excursion (goto-char target)
                                              (line-beginning-position)))
                          target))))
                (when (and new-start (/= new-start old-start))
                  (emacs-window-set-window-start window new-start)
                  (let* ((point (emacs-window-window-point window))
                         (visible-end
                          (if (nelisp-gui-win32--pure-buffer-p buffer)
                              (emacs-window--line-offset buffer new-start page)
                            (with-current-buffer buffer
                              (save-excursion
                                (goto-char new-start)
                                (forward-line page)
                                (point)))))
                         (last-visible (min maximum (max new-start visible-end))))
                    (unless (and (>= point new-start)
                                 (<= point last-visible))
                      (emacs-window-set-window-point window new-start)))
                  (setq nelisp-gui-win32--force-render t))))))
      (nl-ffi-memory-release owner))))

(defun nelisp-gui-win32--poll (&optional _timeout-ms)
  "Poll the DLL without blocking; return one event or nil."
  (when nelisp-gui-win32--handle
    (let ((code (nelisp-gui-win32--signed-i32
                 (ptr-call nelisp-gui-win32--poll
                           nelisp-gui-win32--handle 0 0 0 0 0))))
      (cond
       ((= code 0) nil)
       ((= code -1)
        (setq nelisp-gui-win32--close-requested t
              nemacs-main--quit-flag t)
        ;; Unblock an interactive minibuffer read already inside a command.
        7)
       ((= code -2) (setq nelisp-gui-win32--force-render t) nil)
       ((= code -3) (when nelisp-gui-win32--scrollbar-next
                      (nelisp-gui-win32--scrollbar-event)) nil)
       ((= code -4) (nelisp-gui-win32--mouse-event))
       ((nelisp-gui-win32--menu-event-p code)
        ;; Normalize a native command ID into ordinary menu-bar key events at
        ;; the poll boundary; command execution remains in the shared loop.
        (nelisp-gui-win32--menu-command-event code)
        nil)
       ((nelisp-gui-win32--toolbar-event-p code)
        (nelisp-gui-win32--toolbar-command-event code)
        nil)
       (t
        (let ((event (nelisp-gui-win32--event code)))
          (when (and (> code 0)
                     (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1"))
            (princ (format "WIN32-GUI-POLL|code=%d|event=%S|\n" code event)))
          event))))))

(defun nelisp-gui-win32--mouse-event ()
  "Pop one ordered native mouse record and build its shared position event."
  (when nelisp-gui-win32--mouse-next
    (let* ((owner (nl-ffi-memory-allocate 20))
           (address (nl-ffi-memory-address owner))
           (result nil))
      (unwind-protect
          (when (= 1 (nelisp-gui-win32--signed-i32
                      (ptr-call nelisp-gui-win32--mouse-next
                                nelisp-gui-win32--handle address 20 0 0 0)))
            (let* ((type (nelisp-gui-win32--signed-i32 (ptr-read-u32 address 0)))
                   (button (nelisp-gui-win32--signed-i32 (ptr-read-u32 address 4)))
                   (x (nelisp-gui-win32--signed-i32 (ptr-read-u32 address 8)))
                   (y (nelisp-gui-win32--signed-i32 (ptr-read-u32 address 12)))
                   (timestamp (nelisp-gui-win32--signed-i32
                               (ptr-read-u32 address 16)))
                   (kind (pcase type (1 'press) (2 'release) (3 'cancel))))
              (when kind
                (setq result
                      (if (and (eq kind 'release) (= button 1)
                               (not (emacs-frame-pixels-hit x y timestamp)))
                          (emacs-mouse-transport-event
                           'cancel button x y timestamp)
                        (emacs-mouse-transport-event
                         kind button x y timestamp))))))
        (nl-ffi-memory-release owner))
      result)))

(defun nelisp-gui-win32--pure-buffer-p (buffer)
  (and buffer (fboundp 'nelisp-ec-buffer-p)
       (nelisp-ec-buffer-p buffer)))

(defun nelisp-gui-win32--snapshot ()
  "Return selected buffer's text and point relative to its accessible start."
  (let* ((window (emacs-window-selected-window))
         (buffer (and window (emacs-window-window-buffer window)))
         (pure (nelisp-gui-win32--pure-buffer-p buffer)))
    (unless buffer (error "Win32 GUI: selected window has no buffer"))
    (if pure
        (progn
          (when (and (fboundp 'nelisp-ec-set-buffer)
                     (not (eq (nelisp-ec-current-buffer) buffer)))
            (nelisp-ec-set-buffer buffer))
          (emacs-window-set-window-point window (nelisp-ec-point))
          (list (nelisp-ec-buffer-string)
                (max 0 (- (nelisp-ec-point) (nelisp-ec-point-min)))))
      (with-current-buffer buffer
        (let ((minimum (point-min)))
          (emacs-window-set-window-point window (point))
          (list (buffer-substring-no-properties minimum (point-max))
                (max 0 (- (point) minimum))))))))

(defun nelisp-gui-win32--write-u32le (address offset value)
  "Write VALUE's low 32 bits little-endian to native ADDRESS at OFFSET."
  (let ((n (logand value #xffffffff)))
    (dotimes (index 4)
      (ptr-write-u8 address (+ offset index)
                    (logand (ash n (* -8 index)) 255)))))

(defun nelisp-gui-win32--read-u32le (address offset)
  "Read one little-endian unsigned word from native ADDRESS at OFFSET."
  (logior (ptr-read-u8 address offset)
          (ash (ptr-read-u8 address (+ offset 1)) 8)
          (ash (ptr-read-u8 address (+ offset 2)) 16)
          (ash (ptr-read-u8 address (+ offset 3)) 24)))

(defun nelisp-gui-win32--wire-self-test ()
  "Check native byte writes on the current runtime."
  (let ((owner (nl-ffi-memory-allocate 8))
        (expected '(0 127 128 129 200 255))
        (word #xffc88100)
        (actual nil))
    (unwind-protect
        (let ((address (nl-ffi-memory-address owner)))
          (dolist (byte expected)
            (ptr-write-u8 address (length actual) byte)
            (push (ptr-read-u8 address (length actual)) actual))
          (setq actual (nreverse actual))
          (nelisp-gui-win32--write-u32le address 0 word)
          (unless (and (equal actual expected)
                       (equal (mapcar (lambda (index)
                                        (ptr-read-u8 address index))
                                      '(0 1 2 3))
                              '(0 129 200 255))
                       (= (nelisp-gui-win32--read-u32le address 0) word))
            (error "Win32 GUI: native byte-write preflight failed (%S, %X)"
                   actual (nelisp-gui-win32--read-u32le address 0)))
          (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
            (princ (format "WIN32-GUI-WIRE-SELFTEST|bytes=%S|length=6|string-bytes=6|word=%X|word-bytes=4|\n"
                           expected word)))
          t)
      (nl-ffi-memory-release owner))))

(defun nelisp-gui-win32--face-foreground-rgb (face)
  "Return the RGB value in realized FACE, with the GUI default as fallback."
  (let* ((foreground (and (listp face) (cdr (assq :foreground face))))
         (values (and (or (symbolp foreground) (stringp foreground))
                      (fboundp 'color-values)
                      (condition-case nil
                          (color-values foreground (emacs-frame-selected-frame))
                        (error nil)))))
    (cond
     ((and (consp foreground) (eq (car foreground) 'rgb)
           (= (length foreground) 4))
      (logior (ash (max 0 (min 255 (nth 1 foreground))) 16)
              (ash (max 0 (min 255 (nth 2 foreground))) 8)
              (max 0 (min 255 (nth 3 foreground)))))
     ((and (consp foreground) (eq (car foreground) 'palette)
           (integerp (cadr foreground))
           (<= 0 (cadr foreground)) (<= (cadr foreground) 255))
      (let* ((index (cadr foreground))
             (cube '(0 95 135 175 215 255))
             (red (cond ((< index 16) (nth index '(0 128 0 128 0 128 0 192
                                                       128 255 0 255 0 255 0 255)))
                        ((< index 232) (nth (/ (- index 16) 36) cube))
                        (t (+ 8 (* 10 (- index 232))))))
             (green (cond ((< index 16) (nth index '(0 0 128 128 0 0 128 192
                                                         128 0 255 255 0 0 255 255)))
                          ((< index 232) (nth (% (/ (- index 16) 6) 6) cube))
                          (t red)))
             (blue (cond ((< index 16) (nth index '(0 0 0 0 128 128 128 192
                                                        128 0 0 0 255 255 255 255)))
                         ((< index 232) (nth (% index 6) cube))
                         (t red))))
        (logior (ash red 16) (ash green 8) blue)))
     ((or (symbolp foreground) (stringp foreground))
      (if (and (consp values) (= (length values) 3))
          (logior (ash (ash (nth 0 values) -8) 16)
                  (ash (ash (nth 1 values) -8) 8)
                  (ash (nth 2 values) -8))
        (or (cdr (assq foreground
                     '((black . #x000000) (red . #x800000)
                       (green . #x008000) (yellow . #x808000)
                       (blue . #x000080) (magenta . #x800080)
                       (cyan . #x008080) (white . #xc0c0c0)
                       (bright-black . #x808080) (bright-red . #xff0000)
                       (bright-green . #x00ff00) (bright-yellow . #xffff00)
                       (bright-blue . #x0000ff) (bright-magenta . #xff00ff)
                       (bright-cyan . #x00ffff) (bright-white . #xffffff))))
            #x181818)))
     (t #x181818))))

(defun nelisp-gui-win32--face-background-rgb (face)
  "Return the RGB value in realized FACE, using white for an unset background."
  (let ((background (and (listp face) (cdr (assq :background face)))))
    (if background
        (nelisp-gui-win32--face-foreground-rgb
         (cons (cons :foreground background)
               (assq-delete-all :foreground (copy-tree face))))
      #xffffff)))

(defun nelisp-gui-win32--glyph-row-pixel-y (row frame preserve)
  "Map shared ROW to native pixels for FRAME.
PRESERVE keeps the established footer/minibuffer origin; body rows use the
shared exact top-chrome transform."
  (if preserve
      (+ 12 (* row (emacs-frame-frame-char-height frame)))
    (emacs-frame-pixels-body-y row frame)))

(defun nelisp-gui-win32--native-detached-row-y (row _base-row frame &optional fallback-line-height)
  "Map detached ROW upward from FRAME's native client bottom.
BASE-ROW is accepted for compatibility.  The residual pixels after the
logical frame rows are split evenly across the two native edges."
  (let ((line-height (or (and frame
                              (emacs-frame-frame-char-height frame))
                         fallback-line-height))
        (frame-bottom (and frame
                           (nelisp-gui-win32--frame-bottom-row frame)))
        (pixel-height (and frame (emacs-frame-pixel-height frame))))
    (if (and (numberp pixel-height) (> pixel-height 0)
             (numberp frame-bottom) (> frame-bottom 0)
             (numberp line-height) (> line-height 0))
        (- pixel-height
           (max 1 (/ line-height 8))
           (* (- frame-bottom row) line-height))
      (+ 12 (* row line-height)))))

(defun nelisp-gui-win32--frame-bottom-row (frame)
  "Return the logical row after FRAME's body, including top chrome rows."
  (+ (emacs-frame-height frame)
     (if (fboundp 'emacs-frame-pixels-top-chrome-lines)
         (emacs-frame-pixels-top-chrome-lines frame)
       0)
     (- (if (fboundp 'emacs-frame-menu-bar-lines)
            (emacs-frame-menu-bar-lines frame)
          0))))

(defun nelisp-gui-win32--ordinary-bottom-row (frame)
  "Return the exclusive logical bottom of FRAME's ordinary window tree."
  (- (nelisp-gui-win32--frame-bottom-row frame)
     (let ((mini (and (boundp 'emacs-minibuffer--window)
                      emacs-minibuffer--window)))
       (if (and mini (emacs-window-p mini)
                (emacs-window-window-live-p mini))
           (max 1 (emacs-window-total-lines mini))
         1))))

(defun nelisp-gui-win32--mode-line-pixel-y (row window frame)
  "Map a mode-line ROW to its leaf body boundary in native pixels."
  (let ((edges (emacs-window-window-edges window)))
    (if (>= (nth 3 edges) (1- (nelisp-gui-win32--ordinary-bottom-row frame)))
        (nelisp-gui-win32--native-detached-row-y row row frame)
      (nelisp-gui-win32--glyph-row-pixel-y row frame nil))))

(defun nelisp-gui-win32--glyph-column-pixel-x (column frame preserve)
  "Map shared cell COLUMN to Win32 pixels for FRAME.
PRESERVE retains the legacy mode-line, minibuffer, and echo origin."
  (+ (* column (emacs-frame-frame-char-width frame))
     (if preserve nelisp-gui-win32--glyph-preserved-origin-x
       nelisp-gui-win32--glyph-body-origin-x)))

(defun nelisp-gui-win32--echo-segment
    (echo minibuffer-edges active frame-height &optional mode-line-row line-height frame)
  "Return an echo segment below MODE-LINE-ROW, unless ACTIVE.
Use the detached minibuffer's top edge as the lower bound."
  (when (and (not active) (stringp echo) (> (length echo) 0))
    (let ((row (max (if minibuffer-edges (nth 1 minibuffer-edges) 0)
                    (if (integerp mode-line-row) (1+ mode-line-row)
                      (if minibuffer-edges (nth 1 minibuffer-edges)
                        (max 0 (1- frame-height)))))))
      (when (<= 0 row 4096)
        (let ((segment (list row 0 (encode-coding-string echo 'utf-8 t)
                             #x181818 #xffffff 0)))
          (when (integerp line-height)
            (setq segment
                  (append segment
                          (list
                           (nelisp-gui-win32--native-detached-row-y
                            row (if (integerp mode-line-row)
                                    (1+ mode-line-row)
                                  row)
                            frame line-height)))))
          segment)))))

(defun nelisp-gui-win32--redisplay-owner-p ()
  "Return non-nil when the full glyph-matrix redisplay implementation is active."
  (let ((owner (symbol-file 'emacs-redisplay-init 'defun)))
    (unless (and (stringp owner)
                 (equal (file-name-sans-extension
                         (file-name-nondirectory owner))
                        "emacs-redisplay"))
      (load "emacs-redisplay" nil t)
      (setq owner (symbol-file 'emacs-redisplay-init 'defun)))
    (and (stringp owner)
         (equal (file-name-sans-extension (file-name-nondirectory owner))
                "emacs-redisplay"))))

(defun nelisp-gui-win32--menu-top-level-items ()
  "Merge active GNU menu-bar entries, retaining local replacements in place."
  (let* ((selected (emacs-window-selected-window))
         ;; Native menus stay available while a minibuffer read is active.
         ;; Resolve their local keymaps against the window that opened the
         ;; minibuffer, rather than the minibuffer's temporary local map.
         (saved (and (boundp 'emacs-minibuffer--saved-window)
                     emacs-minibuffer--saved-window))
         (window (if (and (boundp 'emacs-minibuffer--window)
                          (eq selected emacs-minibuffer--window)
                          saved
                          (emacs-window-window-live-p saved))
                     saved selected))
         (buffer (and window (emacs-window-window-buffer window))))
    (unless buffer (error "Win32 GUI: selected window has no menu buffer"))
    (with-current-buffer buffer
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
              (let ((item (assq event
                                (mapcar (lambda (item)
                                          (cons (aref (nth 1 item) 1) item))
                                        items))))
                (when item (push (cdr item) final))))
            (dolist (item items)
              (unless (memq (aref (nth 1 item) 1) menu-bar-final-items)
                (push item normal)))
            (setq items (append (nreverse normal) (nreverse final)))))
        (nelisp-gui-win32--menu-specs items)))))

(defun nelisp-gui-win32--menu-specs (items &optional depth)
  "Return bounded native menu nodes for visible shared keymap ITEMS."
  (setq depth (or depth 0))
  (when (> depth 16)
    (error "Win32 GUI: GNU menu nesting exceeds 16 levels"))
  (mapcar
   (lambda (item)
     (let* ((label (car item))
            (sequence (nth 1 item))
            (definition (nth 2 item))
            (children (and (emacs-keymap-keymapp definition)
                           (cons 'submenu
                                 (nelisp-gui-win32--menu-specs
                                  (emacs-keymap-menu-items definition sequence)
                                  (1+ depth))))))
       (unless (and (stringp label) (< 0 (length label) 257)
                    (vectorp sequence) (<= (length sequence) 32))
         (error "Win32 GUI: invalid GNU menu item %S" item))
       (list label sequence children)))
   items))

(defun nelisp-gui-win32--menu-entry-count (nodes)
  "Count NODES and descendants, refusing native menu trees above 4096."
  (let ((count 0))
    (dolist (node nodes)
      (setq count (1+ count))
      (when (nth 2 node)
        (setq count (+ count
                       (nelisp-gui-win32--menu-entry-count
                        (cdr (nth 2 node))))))
      (when (> count 4096)
        (error "Win32 GUI: GNU menu exceeds 4096 entries")))
    count))

(defun nelisp-gui-win32--menu-append-level (parent nodes sequences next-id)
  "Append NODES beneath native PARENT; record command sequences and return ID."
  (dolist (node nodes next-id)
    (let ((label (nth 0 node))
          (sequence (nth 1 node))
          (children (nth 2 node)))
      (if children
          (let* ((wide (nelisp-native-windows-wide label))
                 (submenu
                  (unwind-protect
                      (ptr-call nelisp-gui-win32--menu-popup
                                nelisp-gui-win32--handle parent wide 0 0 0)
                    (nelisp-native-windows-free wide))))
            (unless (> submenu 0)
              (error "Win32 GUI: native submenu creation failed"))
            (setq next-id
                  (nelisp-gui-win32--menu-append-level
                   submenu (cdr children) sequences next-id)))
        (setq next-id (1+ next-id))
        (when (> next-id #xffff)
          (error "Win32 GUI: native menu exceeds 65535 command items"))
        (let ((wide (nelisp-native-windows-wide label)))
          (unwind-protect
              (unless (= 1 (nelisp-gui-win32--signed-i32
                            (ptr-call nelisp-gui-win32--menu-item
                                      nelisp-gui-win32--handle parent next-id
                                      wide 0 0)))
                (error "Win32 GUI: native menu item creation failed"))
            (nelisp-native-windows-free wide))
          (puthash next-id sequence sequences))))))

(defun nelisp-gui-win32--sync-menu ()
  "Defer HMENU replacement during native tracking and command delivery."
  (let ((busy (nelisp-gui-win32--signed-i32
               (ptr-call nelisp-gui-win32--menu-busy
                         nelisp-gui-win32--handle 0 0 0 0 0))))
    (cond ((< busy 0) (error "Win32 GUI: native menu state query failed"))
          ((= busy 1)
           (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
             (princ "WIN32-GUI-MENU-SYNC-DEFERRED|tracking=t|\n")))
          (t (nelisp-gui-win32--sync-menu-idle)))))

(defun nelisp-gui-win32--sync-menu-idle ()
  "Install active GNU menu-bar keymaps as a native HMENU when they change."
  (let* ((enabled (and (boundp 'menu-bar-mode) menu-bar-mode))
         (specs (and enabled (nelisp-gui-win32--menu-top-level-items)))
         (signature (if enabled specs :disabled)))
    (when enabled (nelisp-gui-win32--menu-entry-count specs))
    (unless (equal signature nelisp-gui-win32--menu-signature)
      (if (not enabled)
          (progn
            (unless (= 1 (nelisp-gui-win32--signed-i32
                          (ptr-call nelisp-gui-win32--menu-install
                                    nelisp-gui-win32--handle 0 0 0 0 0)))
              (error "Win32 GUI: native menu removal failed"))
            (clrhash nelisp-gui-win32--menu-sequences))
        (let ((menu (ptr-call nelisp-gui-win32--menu-begin
                              nelisp-gui-win32--handle 0 0 0 0 0))
              (sequences (make-hash-table :test #'eql))
              (installed nil))
          (unless (> menu 0) (error "Win32 GUI: native menu creation failed"))
          (unwind-protect
              (progn
                (nelisp-gui-win32--menu-append-level menu specs sequences 0)
                (unless (= 1 (nelisp-gui-win32--signed-i32
                              (ptr-call nelisp-gui-win32--menu-install
                                        nelisp-gui-win32--handle menu 0 0 0 0)))
                  (error "Win32 GUI: native menu installation failed"))
                (setq installed t)
                (setq nelisp-gui-win32--menu-sequences sequences))
            (unless installed
              (ptr-call nelisp-gui-win32--menu-abort
                        nelisp-gui-win32--handle menu 0 0 0 0))))
        (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
          (princ (format "WIN32-GUI-MENU-SYNC|enabled=%S|top-level=%d|commands=%d|labels=%S|\n"
                         enabled (length specs)
                         (hash-table-count nelisp-gui-win32--menu-sequences)
                         (mapcar #'car specs)))))
      (setq nelisp-gui-win32--menu-signature signature))))

(defun nelisp-gui-win32--menu-event-p (event)
  (and (integerp event) (/= 0 (logand event #x40000000))))

(defun nelisp-gui-win32--menu-command-event (event)
  "Feed native HMENU selection EVENT back as its original GNU key sequence."
  (let ((sequence (gethash (logand event #xffff)
                           nelisp-gui-win32--menu-sequences)))
    (when sequence
      (apply #'emacs-command-loop-feed-events (append sequence nil)))
    (unless (= 1 (nelisp-gui-win32--signed-i32
                  (ptr-call nelisp-gui-win32--menu-ack
                            nelisp-gui-win32--handle 0 0 0 0 0)))
      (error "Win32 GUI: native menu acknowledgement failed"))
    (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
      (princ (format "WIN32-GUI-MENU-SELECT|id=%d|sequence=%S|\n"
                     (logand event #xffff) sequence)))
    sequence))

(defun nelisp-gui-win32--toolbar-image-free-map (map)
  "Copy GNU toolbar MAP without evaluating image expressions natively."
  (mapcar
   (lambda (binding)
     (if (and (consp binding) (eq (cadr binding) 'menu-item))
         (let* ((copy (copy-sequence binding))
                (props (nthcdr (if (consp (nth 4 copy)) 5 4) copy)))
           (when (plist-member props :image) (plist-put props :image nil))
           copy)
       binding))
   map))

(defun nelisp-gui-win32--toolbar-keymap (&optional source)
  "Return GNU's active tool-bar keymap without evaluating native images."
  (when (and (boundp 'tool-bar-mode) tool-bar-mode
             (boundp 'tool-bar-map)
             (fboundp 'tool-bar-make-keymap-1))
    (let ((source (or source
                      (if (and (boundp 'tool-bar-always-show-default)
                               tool-bar-always-show-default)
                          (default-value 'tool-bar-map) tool-bar-map))))
      (tool-bar-make-keymap-1 (nelisp-gui-win32--toolbar-image-free-map source)))))

(defun nelisp-gui-win32--pbm-token (bytes index)
  "Return the next ASCII token and its ending byte index in PBM BYTES."
  (let ((length (length bytes)) start)
    (while (and (< index length)
                (let ((character (aref bytes index)))
                  (or (memq character '(9 10 13 32))
                      (eq character ?#))))
      (if (eq (aref bytes index) ?#)
          (while (and (< index length) (not (eq (aref bytes index) ?\n)))
            (setq index (1+ index)))
        (setq index (1+ index))))
    (setq start index)
    (while (and (< index length)
                (not (memq (aref bytes index) '(9 10 13 32 ?#))))
      (setq index (1+ index)))
    (when (= start index) (error "Win32 toolbar: invalid PBM header"))
    (cons (substring bytes start index) index)))

(defun nelisp-gui-win32--read-toolbar-pbm (path)
  "Return (WIDTH HEIGHT BITS) from a bundled binary P4 PBM at PATH."
  (let ((raw (with-temp-buffer
               (set-buffer-multibyte nil)
               (insert-file-contents-literally path)
               (buffer-string))))
    (when (> (length raw) 4096) (error "Win32 toolbar: PBM asset is too large"))
    (let* ((magic (nelisp-gui-win32--pbm-token raw 0))
           (width-token (nelisp-gui-win32--pbm-token raw (cdr magic)))
           (height-token (nelisp-gui-win32--pbm-token raw (cdr width-token)))
           (width (string-to-number (car width-token)))
           (height (string-to-number (car height-token)))
           (offset (cdr height-token)))
      (unless (equal (car magic) "P4")
        (error "Win32 toolbar: only bundled raw PBM icons are supported"))
      (unless (and (> width 0) (<= width 64) (> height 0) (<= height 64)
                   (string-match-p "\\`[0-9]+\\'" (car width-token))
                   (string-match-p "\\`[0-9]+\\'" (car height-token))
                   (< offset (length raw))
                   (memq (aref raw offset) '(9 10 13 32)))
        (error "Win32 toolbar: invalid PBM dimensions"))
      (let* ((separator (aref raw offset))
             (data-offset (if (and (eq separator ?\r)
                                   (< (1+ offset) (length raw))
                                   (eq (aref raw (1+ offset)) ?\n))
                              (+ offset 2) (1+ offset)))
             (data-bytes (* (/ (+ width 7) 8) height)))
        (unless (= (- (length raw) data-offset) data-bytes)
          (error "Win32 toolbar: PBM raster size mismatch"))
        (list width height (substring raw data-offset))))))

(defun nelisp-gui-win32--toolbar-icon (event)
  "Resolve EVENT's bundled GNU PBM asset through the shared icon policy."
  (let* ((name (cdr (assq event
                          '((new-file . "new") (open-file . "open")
                            (open-directory . "diropen") (kill-buffer . "close")
                            (save-buffer . "save") (undo . "undo")
                            (cut . "cut") (copy . "copy")
                            (paste . "paste") (isearch-forward . "search")))))
         (cached (gethash event nelisp-gui-win32--toolbar-icons :missing)))
    (cond
     ((not name) nil)
     ((not (eq cached :missing)) cached)
     (t
      (let* ((images (or (and (boundp 'data-directory)
                              (stringp data-directory)
                              (expand-file-name "images/" data-directory))
                         (and (getenv "NELISP_HOME")
                              (expand-file-name "vendor/emacs-etc/images/"
                                                (getenv "NELISP_HOME")))))
             (source (and (fboundp 'emacs-toolbar-icon-file)
                          (emacs-toolbar-icon-file name images)))
             (pbm (and source
                       (concat (file-name-sans-extension source) ".pbm")))
             (icon (and pbm (file-exists-p pbm)
                        (nelisp-gui-win32--read-toolbar-pbm pbm))))
        (puthash event icon nelisp-gui-win32--toolbar-icons)
        icon)))))

(defun nelisp-gui-win32--toolbar-items (&optional source)
  "Return GNU tool-bar entries, retaining visible disabled items."
  (let* ((map (nelisp-gui-win32--toolbar-keymap source)) items
         (style (if (fboundp 'tool-bar-get-system-style)
                    (tool-bar-get-system-style) 'image)))
    (unless (memq style '(image text both)) (setq style 'image))
    (when (emacs-keymap-keymapp map)
      (emacs-keymap-map-keymap
       (lambda (event binding)
         (let* ((menu-item (and (consp binding) (eq (car binding) 'menu-item)))
                (label (cond (menu-item (nth 1 binding))
                             ((and (consp binding) (stringp (car binding)))
                              (car binding))))
                (props (and menu-item (nthcdr 3 binding)))
                (visible (and label
                              (not (string-prefix-p "--" label))
                              (or (not (plist-member props :visible))
                                  (eval (plist-get props :visible))))))
           (when (and visible (< (length items) 16))
             (let* ((sequence (vector 'tool-bar event))
                    (enabled (or (not (plist-member props :enable))
                                 (eval (plist-get props :enable))))
                    (id (or (gethash sequence nelisp-gui-win32--toolbar-ids)
                            (let ((new (setq nelisp-gui-win32--toolbar-next-id
                                             (1+ nelisp-gui-win32--toolbar-next-id))))
                              (when (> new #xffff)
                                (error "Win32 GUI: toolbar event ID limit exceeded"))
                              (puthash sequence new nelisp-gui-win32--toolbar-ids)
                              new)))
                    (icon (and (memq style '(image both))
                               (symbolp event)
                               (nelisp-gui-win32--toolbar-icon event))))
               (push (list label sequence event icon (if enabled t nil) id) items)))))
       map))
    (list map (nreverse items) style)))

(defun nelisp-gui-win32--sync-toolbar ()
  "Install GNU toolbar items and their standard bundled PBM icons in GDI."
  (let* ((toolbar (nelisp-gui-win32--toolbar-items))
         (map (car toolbar))
         (items (cadr toolbar))
         (style (nth 2 toolbar))
         (signature (cons style
                          (mapcar (lambda (item)
                                    (list (nth 0 item) (nth 1 item) (nth 2 item)
                                          (nth 3 item) (nth 4 item))) items))))
    (when (emacs-keymap-keymapp nemacs-main--global-keymap)
      (emacs-keymap-define-key nemacs-main--global-keymap [tool-bar] map))
    (unless (equal signature nelisp-gui-win32--toolbar-signature)
      (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
        (princ (format "WIN32-GUI-TOOLBAR-STYLE|style=%S|items=%d|\n"
                       style (length items))))
      (let* ((count (length items))
             (header-bytes 20)
             (record-bytes (* count 32))
             (label-bytes (mapcar (lambda (item)
                                    (encode-coding-string (car item) 'utf-8 t)) items))
             (icon-bytes (mapcar (lambda (item)
                                   (and (nth 3 item) (nth 2 (nth 3 item)))) items))
             (labels-end (+ header-bytes record-bytes
                            (apply #'+ (mapcar #'length label-bytes))))
             (total-bytes (+ labels-end
                             (apply #'+ (mapcar (lambda (bytes) (if bytes (length bytes) 0))
                                                icon-bytes))))
             (owner (nl-ffi-memory-allocate total-bytes))
             (address (nl-ffi-memory-address owner))
             (label-offset (+ header-bytes record-bytes))
             (icon-offset labels-end)
             (sequences (make-hash-table :test #'eql))
             (rects (make-hash-table :test #'eql))
             (index 0)
             (success nil))
        (unwind-protect
            (progn
              (ptr-write-u32 address 0 #x3142544e)
              (ptr-write-u32 address 4 count)
              (ptr-write-u32 address 8 (if (> count 0) 36 0))
              (ptr-write-u32 address 12 total-bytes)
              (ptr-write-u32 address 16 (pcase style ('image 0) ('text 1) (_ 2)))
              (while (< index count)
                (let* ((item (nth index items))
                       (label (nth index label-bytes))
                       (icon (nth index icon-bytes))
                       (spec (nth 3 item))
                       (record (+ header-bytes (* index 32))))
                  (ptr-write-u32 address record (nth 5 item))
                  (ptr-write-u32 address (+ record 4) (if (nth 4 item) 1 0))
                  (ptr-write-u32 address (+ record 8) label-offset)
                  (ptr-write-u32 address (+ record 12) (length label))
                  (ptr-write-u32 address (+ record 16) (if spec (nth 0 spec) 0))
                  (ptr-write-u32 address (+ record 20) (if spec (nth 1 spec) 0))
                  (ptr-write-u32 address (+ record 24) (if icon icon-offset 0))
                  (ptr-write-u32 address (+ record 28) (if icon (length icon) 0))
                  (ptr-write-bytes (+ address label-offset) label)
                  (setq label-offset (+ label-offset (length label)))
                  (when icon
                    (ptr-write-bytes (+ address icon-offset) icon)
                    (setq icon-offset (+ icon-offset (length icon))))
                  (puthash (nth 5 item) (nth 1 item) sequences)
                  (puthash (nth 5 item) index rects)
                  (setq index (1+ index))))
              (unless (= 1 (nelisp-gui-win32--signed-i32
                            (ptr-call nelisp-gui-win32--toolbar-update
                                      nelisp-gui-win32--handle address total-bytes
                                      0 0 0)))
                (error "Win32 GUI: native toolbar update failed"))
              (setq success t
                    nelisp-gui-win32--toolbar-sequences sequences
                    nelisp-gui-win32--toolbar-rects rects
                    nelisp-gui-win32--toolbar-signature signature))
          (nl-ffi-memory-release owner))
        (unless success
          (setq nelisp-gui-win32--toolbar-signature :uninitialized))
        (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
          (princ (format "WIN32-GUI-TOOLBAR-SYNC|height=%d|items=%S|\n"
                         (if (> count 0) 36 0)
                         (mapcar (lambda (item)
                             (list (car item) (nth 2 item) (nth 4 item)
                                         (and (nth 3 item)
                                              (list (nth 0 (nth 3 item))
                                                    (nth 1 (nth 3 item)))))) items)))
          (princ (format "WIN32-GUI-TOOLBAR-LAYOUT|rects=%S|\n"
                         (let ((index 0) rects)
                           (while (< index count)
                             (push (nelisp-gui-win32--toolbar-native-rect index)
                                   rects)
                             (setq index (1+ index)))
                           (nreverse rects)))
          (let ((index 0))
            (dolist (item items)
              (princ (format "WIN32-GUI-TOOLBAR-ITEM|id=%d|label=%S|event=%S|enabled=%S|icon=%S|rect=%S|layout=%S|\n"
                             (nth 5 item) (car item) (nth 2 item)
                             (nth 4 item)
                             (and (nth 3 item)
                                  (list (nth 0 (nth 3 item))
                                        (nth 1 (nth 3 item))))
                             (nelisp-gui-win32--toolbar-native-rect index)
                             (nelisp-gui-win32--toolbar-native-layout index)))
              (setq index (1+ index))))))))))

(defun nelisp-gui-win32--toolbar-event-p (event)
  (and (integerp event) (/= 0 (logand event #x20000000))))

(defun nelisp-gui-win32--toolbar-native-rect (index)
  "Return the native client rectangle for toolbar item INDEX."
  (let ((owner (nl-ffi-memory-allocate 16))
        (address nil))
    (unwind-protect
        (progn
          (setq address (nl-ffi-memory-address owner))
          (unless (= 1 (nelisp-gui-win32--signed-i32
                        (ptr-call nelisp-gui-win32--toolbar-rect
                                  nelisp-gui-win32--handle index address 0 0 0)))
            (error "Win32 GUI: native toolbar rectangle query failed"))
          (list (ptr-read-u32 address 0) (ptr-read-u32 address 4)
                (ptr-read-u32 address 8) (ptr-read-u32 address 12)))
      (nl-ffi-memory-release owner))))

(defun nelisp-gui-win32--toolbar-native-layout (index)
  "Return native button, icon, and label positions for toolbar item INDEX."
  (let ((owner (nl-ffi-memory-allocate 32))
        (address nil))
    (unwind-protect
        (progn
          (setq address (nl-ffi-memory-address owner))
          (unless (= 1 (nelisp-gui-win32--signed-i32
                        (ptr-call nelisp-gui-win32--toolbar-layout
                                  nelisp-gui-win32--handle index address 0 0 0)))
            (error "Win32 GUI: native toolbar layout query failed"))
          (let ((offset 0) layout)
            (while (< offset 32)
              (push (nelisp-gui-win32--signed-i32 (ptr-read-u32 address offset))
                    layout)
              (setq offset (+ offset 4)))
            (nreverse layout)))
      (nl-ffi-memory-release owner))))

(defun nelisp-gui-win32--toolbar-command-event (event)
  "Feed a native GDI toolbar hit as its original GNU tool-bar sequence."
  (let* ((id (logand event #xffff))
         (sequence (gethash id nelisp-gui-win32--toolbar-sequences))
         (index (gethash id nelisp-gui-win32--toolbar-rects))
         (rect (and index (nelisp-gui-win32--toolbar-native-rect index))))
    (when sequence
      (apply #'emacs-command-loop-feed-events (append sequence nil)))
    (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
      (princ (format "WIN32-GUI-TOOLBAR-SELECT|id=%d|sequence=%S|rect=%S|\n"
                     id sequence rect)))
    sequence))

(defun nelisp-gui-win32--pixel-provider (operation &rest _args)
  "Lazily realize hit cells from the last published NLG5 body rows."
  (when (eq operation :cells)
    (or nelisp-gui-win32--published-pixel-cells
        (setq nelisp-gui-win32--published-pixel-cells
              (nelisp-gui-win32--materialize-hit-cells
               nelisp-gui-win32--published-hit-rows)))))

(defun nelisp-gui-win32--hit-row-key (window row row-index left top frame)
  "Return the visual, source-position and geometry key for body ROW."
  (let* ((glyphs (emacs-redisplay-glyph-row-glyphs row))
         (used (emacs-redisplay-glyph-row-used row))
         (index 0)
         (position-hash 1))
    (while (< index used)
      (let* ((glyph (aref glyphs index))
             (position (and glyph
                            (emacs-redisplay--effective-buf-pos row glyph))))
        (setq position-hash
              (logand #xffffffff
                      (+ (* position-hash 31) (or position 0)))))
      (setq index (1+ index)))
    (list window row-index left top
          (emacs-frame-frame-char-width frame)
          (emacs-frame-frame-char-height frame)
          (emacs-redisplay-glyph-row-hash row)
          (emacs-redisplay-glyph-row-pos-delta row)
          (emacs-redisplay-glyph-row-start-pos row)
          (emacs-redisplay-glyph-row-end-pos row)
          (emacs-redisplay-glyph-row-direction row)
          position-hash
          (emacs-frame-pixels-body-y (+ top row-index) frame))))

(defun nelisp-gui-win32--hit-row-descriptor
    (window row row-index left top frame)
  "Return a cached immutable descriptor for one published body ROW."
  (let* ((key (nelisp-gui-win32--hit-row-key
               window row row-index left top frame))
         (entry (gethash row nelisp-gui-win32--hit-row-cache)))
    (if (and entry (equal key (aref entry 0)))
        (aref entry 1)
      (when (> (hash-table-count nelisp-gui-win32--hit-row-cache) 4096)
        (clrhash nelisp-gui-win32--hit-row-cache))
      (let ((descriptor (vector window row row-index left top frame key)))
        (puthash row (vector key descriptor) nelisp-gui-win32--hit-row-cache)
        descriptor))))

(defun nelisp-gui-win32--same-hit-rows-p (left right)
  "Return non-nil when LEFT and RIGHT retain identical row descriptors."
  (let ((same (= (length left) (length right))))
    (while (and same left right)
      (unless (eq (car left) (car right)) (setq same nil))
      (setq left (cdr left) right (cdr right)))
    same))

(defun nelisp-gui-win32--publish-hit-rows (rows)
  "Publish ROWS after native paint, preserving cells for unchanged rows."
  (unless (nelisp-gui-win32--same-hit-rows-p
           rows nelisp-gui-win32--published-hit-rows)
    (setq nelisp-gui-win32--published-hit-rows rows
          nelisp-gui-win32--published-pixel-cells nil)))

(defun nelisp-gui-win32--row-pixel-cells (descriptor)
  "Realize pixels for one published body-row DESCRIPTOR."
  (let* ((window (aref descriptor 0))
         (row (aref descriptor 1))
         (row-index (aref descriptor 2))
         (left (aref descriptor 3))
         (top (aref descriptor 4))
         (frame (aref descriptor 5))
         (glyphs (emacs-redisplay-glyph-row-glyphs row))
         (used (emacs-redisplay-glyph-row-used row))
         (cell-width (max 1 (emacs-frame-frame-char-width frame)))
         (cell-height (emacs-frame-frame-char-height frame))
         (index 0) cells)
    (while (< index used)
      (let* ((glyph (aref glyphs index))
             (advance (if glyph
                          (max 1 (emacs-redisplay-glyph-width glyph)) 1))
             (position (and glyph
                            (emacs-redisplay--effective-buf-pos row glyph))))
        (when (integerp position)
          (push (list window position
                      (nelisp-gui-win32--glyph-column-pixel-x
                       (+ left index) frame nil)
                      (nelisp-gui-win32--glyph-row-pixel-y
                       (+ top row-index) frame nil)
                      (* advance cell-width) cell-height index row-index
                      (emacs-redisplay--glyph-output-string glyph)
                      (- position (or (emacs-redisplay-glyph-row-start-pos row)
                                      position)))
                cells))
        (setq index (+ index advance))))
    cells))

(defun nelisp-gui-win32--materialize-hit-cells (rows)
  "Build shared pixel cells for the lazily queried published body ROWS."
  (let (cells)
    (dolist (descriptor rows)
      (setq cells
            (nconc cells
                   (nreverse (nelisp-gui-win32--row-pixel-cells descriptor)))))
    cells))

(defun nelisp-gui-win32--sync-geometry ()
  "Update shared frame and windows from the measured Win32 client area."
  (let* ((owner (nl-ffi-memory-allocate 20))
         (address (nl-ffi-memory-address owner))
         (geometry nil))
    (unwind-protect
        (progn
          (unless (= 1 (nelisp-gui-win32--signed-i32
                        (ptr-call nelisp-gui-win32--geometry
                                  nelisp-gui-win32--handle address 0 0 0 0)))
            (error "Win32 GUI: native frame geometry query failed"))
          (setq geometry (list (ptr-read-u32 address 0)
                               (ptr-read-u32 address 4)
                               (ptr-read-u32 address 8)
                               (ptr-read-u32 address 12)
                               (ptr-read-u32 address 16))))
      (nl-ffi-memory-release owner))
    (unless (equal geometry nelisp-gui-win32--last-geometry)
      (let* ((frame (emacs-frame-selected-frame))
             (pixel-width (nth 0 geometry))
             (pixel-height (nth 1 geometry))
             (cell-width (nth 2 geometry))
             (line-height (nth 3 geometry))
             (toolbar-height (nth 4 geometry)))
        (unless (and (> pixel-width 0) (> pixel-height 0)
                     (> cell-width 0) (> line-height 0)
                     (<= pixel-width 32768) (<= pixel-height 32768))
          (error "Win32 GUI: invalid measured frame geometry %S" geometry))
        (setf (emacs-frame-backend frame) 'win32)
        (emacs-frame-set-frame-parameter frame 'char-width cell-width)
        (emacs-frame-set-frame-parameter frame 'char-height line-height)
        (emacs-frame-set-frame-parameter frame 'display-type 'color)
        (emacs-frame-set-frame-parameter frame 'display-depth 24)
        (emacs-frame-set-frame-parameter frame 'display-color-cells #x1000000)
        (emacs-frame-set-frame-parameter frame 'background-mode 'light)
        (setf (emacs-frame-tool-bar-lines frame) (if (> toolbar-height 0) 1 0)
              (emacs-frame-tool-bar-pixel-height frame) toolbar-height)
        (emacs-frame-pixels-install frame cell-width line-height
                                    #'nelisp-gui-win32--pixel-provider)
        ;; The legacy GDI path retains its 12px inset. NLG5 body rows carry
        ;; explicit pixel X origins; shared layout still receives
        ;; only the drawable width while public dimensions stay client-wide.
        (emacs-frame-pixels-resize frame (max 1 (- pixel-width 24))
                                   (max 1 (- pixel-height 24)))
        (setf (emacs-frame-pixel-width frame) pixel-width
              (emacs-frame-pixel-height frame) pixel-height)
        (setq nelisp-gui-win32--last-geometry geometry
              nelisp-gui-win32--force-render t)))
    (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
      (princ (format "WIN32-GUI-GEOMETRY|native=%S|frame=%dx%d|\n"
                     geometry
                     (emacs-frame-width (emacs-frame-selected-frame))
                     (emacs-frame-height (emacs-frame-selected-frame)))))
  nelisp-gui-win32--last-geometry))

(defun nelisp-gui-win32--sync-minibuffer-window-layout ()
  "Repair a lazily created Win32 mini window to match the realized frame."
  (let ((root (and (boundp 'emacs-window--root) emacs-window--root))
        (mini (and (boundp 'emacs-minibuffer--window)
                   emacs-minibuffer--window)))
    (when (and root mini (emacs-window-p root) (emacs-window-p mini)
               (emacs-window-window-live-p root)
               (emacs-window-window-live-p mini))
      (let* ((cols (emacs-window-total-cols root))
             (root-lines (emacs-window-total-lines root))
             (mini-lines (max 1 (emacs-window-total-lines mini)))
             (top (emacs-window-top-line root))
             (layout (emacs-window-window-parameter
                      root 'emacs-window--realized-layout))
             (expected-mini-top (+ top root-lines)))
        (when (or (/= (emacs-window-total-cols mini) cols)
                  (/= (emacs-window-top-line mini) expected-mini-top))
          (emacs-window-layout-frame
           cols (+ root-lines mini-lines) top mini-lines
           (car-safe layout) (nth 1 layout)))))))

(defun nelisp-gui-win32--resize-minibuffer ()
  "Use shared wrapped-height policy for this GUI's minibuffer window."
  (when (fboundp 'emacs-redisplay--resize-mini-window-before-display)
    (emacs-redisplay--resize-mini-window-before-display)))

(defun nelisp-gui-win32--glyph-payload ()
  "Build a wire payload from shared redisplay matrices for every leaf window."
  (unless (and nelisp-gui-win32--redisplay
               (fboundp 'emacs-redisplay-redisplay-window))
    (error "Win32 GUI: shared redisplay was not initialized at startup"))
  (setq nelisp-gui-win32--pending-hit-rows nil)
  (nelisp-gui-win32--sync-menu)
  (nelisp-gui-win32--sync-toolbar)
  (nelisp-gui-win32--sync-geometry)
  (let* ((window (emacs-window-selected-window))
         (buffer (and window (emacs-window-window-buffer window))))
    (unless (and window buffer)
      (error "Win32 GUI: selected window has no buffer"))
    (if (nelisp-gui-win32--pure-buffer-p buffer)
        (progn
          (when (and (fboundp 'nelisp-ec-set-buffer)
                     (not (eq (nelisp-ec-current-buffer) buffer)))
            (nelisp-ec-set-buffer buffer))
          (emacs-window-set-window-point window (nelisp-ec-point)))
      (with-current-buffer buffer
        (emacs-window-set-window-point window (point))))
    (let* ((frame (emacs-frame-selected-frame))
           (_frame-colors
            (progn
              (setf (emacs-frame-backend frame) 'win32)
              (emacs-frame-set-frame-parameter frame 'display-type 'color)
              (emacs-frame-set-frame-parameter frame 'display-depth 24)
              (emacs-frame-set-frame-parameter frame 'display-color-cells #x1000000)
              (emacs-frame-set-frame-parameter frame 'background-mode 'light)))
           (_mini-sync (nelisp-gui-win32--sync-minibuffer-window-layout))
           (_mini-layout (nelisp-gui-win32--resize-minibuffer))
           (emacs-redisplay--face-frame frame)
           (windows (emacs-window-window-list nil t))
           (frame-height (emacs-frame-height frame))
           (cursor-row -1)
           (cursor-column -1)
           (cursor-pixel-y -1)
           (cursor-pixel-x -1)
           (segments nil)
           (colors nil)
           (face-samples nil)
           (mode-line-row nil)
           (run-count 0)
           (colored-count 0)
           (bytes 0)
           (hit-rows nil))
      (nelisp-gui-win32--reserve-scrollbar-columns
       windows nelisp-gui-win32--last-geometry)
      ;; The matrices own wrapping, scrolling, font-lock and leaf geometry.
      ;; Serialize every visible leaf so selecting the detached minibuffer
      ;; cannot erase the main buffer when the native surface is cleared.
      (dolist (leaf windows)
        (when (and (emacs-window-p leaf) (emacs-window-leaf-p leaf))
          (let* ((leaf-buffer (emacs-window-window-buffer leaf))
                 (edges (emacs-window-window-edges leaf))
                 (left (nth 0 edges)) (top (nth 1 edges))
                 (matrix (emacs-redisplay-redisplay-window
                          nelisp-gui-win32--redisplay leaf))
                 (height (emacs-redisplay-glyph-matrix-height matrix))
                 (width (emacs-redisplay-glyph-matrix-width matrix))
                 (mode-line-p
                  (and (not (emacs-window-window-parameter leaf 'minibuffer))
                       (boundp 'emacs-redisplay-paint-mode-line-p)
                       emacs-redisplay-paint-mode-line-p
                       (> height 1)
                       (emacs-redisplay--mode-line-format leaf-buffer)))
                 (minibuffer-p
                  (emacs-window-window-parameter leaf 'minibuffer))
                 (cursor (and (eq leaf window)
                              (emacs-redisplay-glyph-matrix-cursor matrix))))
            (when mode-line-p
              (let ((candidate (+ top height -1)))
                (when (<= 0 candidate 4096)
                  (setq mode-line-row (max (or mode-line-row -1) candidate)))))
            (when cursor
              (let ((row (+ top (car cursor)))
                    (column (+ left (cdr cursor))))
                ;; Shared redisplay can report an offscreen cursor while the
                ;; viewport is being rebuilt.  The wire cursor is optional;
                ;; never send a mixed negative coordinate pair to Win32.
                (when (and (>= row 0) (>= column 0)
                           (<= row 4096) (<= column 4096))
                  (let ((pixel-y
                         (if minibuffer-p
                             (nelisp-gui-win32--native-detached-row-y
                              row (1+ (or mode-line-row (1- row))) frame)
                           (nelisp-gui-win32--glyph-row-pixel-y
                            row frame nil)))
                        (pixel-x
                         (nelisp-gui-win32--glyph-column-pixel-x
                          column frame minibuffer-p)))
                    (when (and (<= 0 pixel-y 32768)
                               (<= 0 pixel-x 32768))
                      (setq cursor-row row cursor-column column
                            cursor-pixel-y pixel-y
                            cursor-pixel-x pixel-x))))))
            (dotimes (row-index height)
              (let* ((row (emacs-redisplay-glyph-row matrix row-index))
                     (row-segments
                      (emacs-redisplay--row-text-segments row width))
                     (preserve
                      (or minibuffer-p
                          (and mode-line-p (= row-index (1- height))))))
                (unless preserve
                  (push (nelisp-gui-win32--hit-row-descriptor
                         leaf row row-index left top frame)
                        hit-rows))
                (dolist (segment row-segments)
                  (let* ((text (nth 1 segment))
                         (encoded (encode-coding-string text 'utf-8 t))
                         (face (nth 2 segment))
                         (rgb (nelisp-gui-win32--face-foreground-rgb
                               face)))
                    (let* ((background
                           (nelisp-gui-win32--face-background-rgb face))
                          (background-width
                           (if (and mode-line-p (= row-index (1- height))
                                    (= (nth 0 segment) 0))
                               (if (= (+ left width) (emacs-frame-width frame))
                                   -1 width)
                             0))
                          (pixel-y
                           (cond
                            (minibuffer-p
                             (nelisp-gui-win32--native-detached-row-y
                              (+ top row-index)
                              (1+ (or mode-line-row
                                      (1- (+ top row-index))))
                              frame))
                            ((and mode-line-p (= row-index (1- height)))
                             (nelisp-gui-win32--mode-line-pixel-y
                              (+ top row-index) leaf frame))
                            (t
                             (nelisp-gui-win32--glyph-row-pixel-y
                              (+ top row-index) frame nil))))
                          (column (+ left (nth 0 segment)))
                          (pixel-x
                           (nelisp-gui-win32--glyph-column-pixel-x
                            column frame preserve)))
                      (push (list (+ top row-index) column encoded rgb
                                  background background-width pixel-y pixel-x)
                            segments))
                    (when (< (length face-samples) 8)
                      (cl-pushnew face face-samples :test #'equal))
                    (setq run-count (1+ run-count)
                          bytes (+ bytes (string-bytes encoded)))
                    (cl-pushnew (format "%06X" rgb) colors :test #'equal)
                    (unless (= rgb #x181818)
                      (setq colored-count (1+ colored-count))))))))))
      ;; The detached minibuffer is the authoritative echo-area row.  An
      ;; active minibuffer owns that row for its prompt and input.
      (let* ((echo (and (boundp 'emacs-special-buffers-echo-message)
                        emacs-special-buffers-echo-message))
             (minibuffer (and (fboundp 'minibuffer-window)
                              (minibuffer-window frame)))
             (active-minibuffer (and (fboundp 'active-minibuffer-window)
                                     (active-minibuffer-window)))
             (edges (and minibuffer
                         (emacs-window-window-live-p minibuffer)
                         (emacs-window-window-edges minibuffer)))
             (echo-segment (nelisp-gui-win32--echo-segment
                            echo edges active-minibuffer frame-height
                            mode-line-row
                            (emacs-frame-frame-char-height frame)
                            frame)))
        (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
          (princ (format "WIN32-GUI-ECHO-ROW|frame=%d|edges=%S|mode-line-row=%S|active=%S|row=%S|\n"
                         frame-height edges mode-line-row
                         (and active-minibuffer t)
                         (and echo-segment (car echo-segment)))))
        (when echo-segment
            (push (append echo-segment
                          (list (nelisp-gui-win32--glyph-column-pixel-x
                                 (nth 1 echo-segment) frame t)))
                  segments)
            (setq run-count (1+ run-count)
                  bytes (+ bytes (string-bytes (nth 2 echo-segment))))))
      (setq segments (nreverse segments))
      (setq nelisp-gui-win32--pending-hit-rows (nreverse hit-rows))
      (nelisp-gui-win32--sync-scrollbars frame windows
                                          nelisp-gui-win32--last-geometry
                                          mode-line-row)
      (when (or (> run-count 32768) (> bytes (* 4 1024 1024)))
        (error "Win32 GUI: shared glyph payload exceeds native limits"))
      (let ((payload (list run-count cursor-row cursor-column cursor-pixel-y
                           cursor-pixel-x segments bytes)))
        (when (and (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
                   (not (equal payload nelisp-gui-win32--last-glyph-payload)))
          (princ (format "WIN32-GUI-WIRE-PARTS|payload=list/runs=%d/text-bytes=%d/segments=%d|\n"
                         run-count bytes (length segments)))
          (let ((tail (with-current-buffer buffer
                        (save-excursion
                          (goto-char (point-max))
                          (buffer-substring-no-properties
                           (line-beginning-position) (point-max))))))
            (princ (format "WIN32-GUI-EDIT-STATE|buffer=%S|size=%d|point=%d|tail=%S|\n"
                           (buffer-name buffer)
                           (with-current-buffer buffer (buffer-size))
                           (with-current-buffer buffer (point)) tail)))
          (princ (format "WIN32-GUI-FACE-DETAIL|faces=%S|\n"
                         (nreverse face-samples)))
          (princ (format "WIN32-GUI-GLYPH-PAINT|runs=%d|colored=%d|colors=%S|font-lock=%S|mode=%S|buffer=%S|window=%dx%d|\n"
                         run-count colored-count (nreverse colors)
                         (and (boundp 'font-lock-mode)
                              (buffer-local-value 'font-lock-mode buffer))
                         (buffer-local-value 'major-mode buffer)
                         (buffer-name buffer)
                         (emacs-frame-width frame) frame-height)))
        payload))))

(defun nelisp-gui-win32--render (&optional force)
  "Render shared positioned glyph rows when the payload changed."
  (let ((payload (nelisp-gui-win32--glyph-payload)))
    (when (or force nelisp-gui-win32--force-render
              (not (equal payload nelisp-gui-win32--last-glyph-payload)))
        (let* ((run-count (nth 0 payload))
             (cursor-row (nth 1 payload))
             (cursor-column (nth 2 payload))
             (cursor-pixel-y (nth 3 payload))
             (cursor-pixel-x (nth 4 payload))
             (segments (nth 5 payload))
             (text-bytes (nth 6 payload))
             (records-bytes (* 36 run-count))
             (size (+ 28 records-bytes text-bytes))
             (owner (nl-ffi-memory-allocate (max 1 size)))
             (address (nl-ffi-memory-address owner)))
        (unwind-protect
            (progn
              (unless (and (<= 0 run-count 32768)
                           (<= 0 text-bytes (* 4 1024 1024))
                           (= run-count (length segments))
                           (<= -1 cursor-pixel-y 32768)
                           (<= -1 cursor-pixel-x 32768)
                           (<= size (+ 28 (* 36 32768) (* 4 1024 1024))))
                (error "Win32 GUI: invalid shared glyph payload bounds"))
              (nelisp-gui-win32--write-u32le address 0 #x35474c4e)
              (nelisp-gui-win32--write-u32le address 4 run-count)
              (nelisp-gui-win32--write-u32le address 8 cursor-row)
              (nelisp-gui-win32--write-u32le address 12 cursor-column)
              (nelisp-gui-win32--write-u32le address 16 text-bytes)
              (nelisp-gui-win32--write-u32le address 20 cursor-pixel-y)
              (nelisp-gui-win32--write-u32le address 24 cursor-pixel-x)
              (let ((record-offset 28)
                    (text-offset 0))
                (dolist (segment segments)
                  (let* ((row (nth 0 segment))
                         (column (nth 1 segment))
                         (text (nth 2 segment))
                         (rgb (nth 3 segment))
                         (background (nth 4 segment))
                         (background-width (nth 5 segment))
                         (pixel-y (nth 6 segment))
                         (pixel-x (nth 7 segment))
                         (length (string-bytes text)))
                    (unless (and (stringp text) (<= 0 row 4096)
                                 (<= 0 column 4096) (<= 0 rgb #xffffff)
                                 (integerp background) (<= 0 background #xffffff)
                                 (integerp background-width)
                                 (or (= background-width -1)
                                     (<= 0 background-width 4096))
                                 (integerp pixel-y) (<= 0 pixel-y 32768)
                                 (integerp pixel-x) (<= 0 pixel-x 32768)
                                 (<= 0 text-offset (+ text-offset length))
                                 (<= (+ text-offset length) text-bytes))
                      (error "Win32 GUI: invalid glyph run"))
                    (nelisp-gui-win32--write-u32le address record-offset text-offset)
                    (nelisp-gui-win32--write-u32le address (+ record-offset 4) length)
                    (nelisp-gui-win32--write-u32le address (+ record-offset 8) row)
                    (nelisp-gui-win32--write-u32le address (+ record-offset 12) column)
                    (nelisp-gui-win32--write-u32le address (+ record-offset 16) rgb)
                    (nelisp-gui-win32--write-u32le address (+ record-offset 20)
                                                   background)
                    (nelisp-gui-win32--write-u32le address (+ record-offset 24)
                                                   background-width)
                    (nelisp-gui-win32--write-u32le address (+ record-offset 28)
                                                   pixel-y)
                    (nelisp-gui-win32--write-u32le address (+ record-offset 32)
                                                   pixel-x)
                    ;; ptr-write-bytes copies the UTF-8 internal bytes directly;
                    ;; no binary Lisp string or unibyte conversion is involved.
                    (when (> length 0)
                      (ptr-write-bytes (+ address 28 records-bytes text-offset) text))
                    (setq record-offset (+ record-offset 36)
                          text-offset (+ text-offset length))))
                (unless (= text-offset text-bytes)
                  (error "Win32 GUI: glyph text byte count changed during serialization")))
              (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
              (princ (format "WIN32-GUI-WIRE|payload=list|header=28|runs=%d|records=%d|text=%d|size=%d|cursor=(%d,%d,%d,%d)|\n"
                               run-count records-bytes text-bytes size
                               cursor-row cursor-column cursor-pixel-y
                               cursor-pixel-x)))
              (let ((result
                     (nelisp-gui-win32--signed-i32
                      (ptr-call nelisp-gui-win32--render-glyphs
                                nelisp-gui-win32--handle address size 0 0 0))))
                (unless (= result 1)
                  (error "Win32 GUI: native glyph render failed (error %d)"
                         (nelisp-gui-win32--signed-i32
                          (ptr-call nelisp-gui-win32--get-last-error
                                    0 0 0 0 0 0 0))))))
          (nl-ffi-memory-release owner)))
      (setq nelisp-gui-win32--last-glyph-payload payload
            nelisp-gui-win32--force-render nil))
    (nelisp-gui-win32--publish-hit-rows
     nelisp-gui-win32--pending-hit-rows)))

(defun nelisp-gui-win32--set-prefix (prefix)
  (setq nelisp-gui-win32--prefix prefix))

(defun nelisp-gui-win32--request-quit ()
  "Request frontend shutdown through its normal cleanup path."
  (interactive)
  (setq nemacs-main--quit-flag t))

(defun nelisp-gui-win32--find-file-command ()
  "Visit a file through GNU file/mode selection and synchronize the window."
  (interactive)
  (if (and nelisp-gui-win32--old-visit-function
           (nelisp-gui-win32--pure-buffer-p
            (emacs-window-window-buffer (emacs-window-selected-window))))
      (funcall nelisp-gui-win32--old-visit-function)
    (let ((filename (car (find-file-read-args "Find file: " nil))))
      (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
        (princ (format "WIN32-GUI-FIND-FILE|path=%S|default-directory=%S|\n"
                       filename default-directory)))
      (when filename
        (find-file filename)
        (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
          (princ (format "WIN32-GUI-FIND-FILE-RESULT|file=%S|buffer=%S|size=%d|mode=%S|contents=%S|\n"
                         buffer-file-name (buffer-name) (buffer-size) major-mode
                         (buffer-substring-no-properties (point-min) (point-max)))))
        (when (fboundp 'nemacs-main--sync-selected-window-buffer)
          (nemacs-main--sync-selected-window-buffer (current-buffer)))
        (setq nemacs-main--repaint-hint nil)))))

(defun nelisp-gui-win32--save-buffer-command ()
  "Save a GNU buffer natively, retaining the legacy EC path for pure buffers."
  (interactive)
  (if (and nelisp-gui-win32--old-save-function
           (nelisp-gui-win32--pure-buffer-p
            (emacs-window-window-buffer (emacs-window-selected-window))))
      (funcall nelisp-gui-win32--old-save-function)
    (let ((buffer (current-buffer)))
      (emacs-fileio-run-save-buffer-command
       :current-buffer (lambda () buffer)
       ;; The direct writer knows only UTF-8 and LF line ends.  GNU's
       ;; `save-buffer' keeps the coding system of the file.
       :direct-save-p (lambda () (not (fboundp 'basic-save-buffer)))
       :message-function #'message)
      (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
        (princ (format "WIN32-GUI-SAVE|file=%S|buffer=%S|size=%d|modified=%S|\n"
                       (buffer-local-value 'buffer-file-name buffer)
                       (buffer-name buffer) (with-current-buffer buffer
                                              (buffer-size))
                       (with-current-buffer buffer (buffer-modified-p))))))))

(defun nelisp-gui-win32--install-file-commands ()
  "Route Win32 file commands through GNU visiting for ordinary buffers."
  (setq nelisp-gui-win32--old-find-file-binding
        (emacs-keymap-lookup-with-parent nemacs-main--global-keymap [24 6])
        nelisp-gui-win32--old-save-buffer-binding
        (emacs-keymap-lookup-with-parent nemacs-main--global-keymap [24 19])
        nelisp-gui-win32--old-visit-function
        (and (fboundp 'nemacs-main-find-file-interactive)
             (symbol-function 'nemacs-main-find-file-interactive))
        nelisp-gui-win32--old-save-function
        (and (fboundp 'nemacs-main-save-buffer-interactive)
             (symbol-function 'nemacs-main-save-buffer-interactive)))
  (emacs-keymap-define-key nemacs-main--global-keymap [24 6]
                           'nelisp-gui-win32--find-file-command)
  (emacs-keymap-define-key nemacs-main--global-keymap [24 19]
                           'nelisp-gui-win32--save-buffer-command)
  (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
    (princ (format "WIN32-GUI-FILE-KEYS|find=%S|save=%S|\n"
                   (lookup-key nemacs-main--global-keymap [24 6])
                   (lookup-key nemacs-main--global-keymap [24 19])))))

(defun nelisp-gui-win32--install-global-keymap ()
  "Activate the owned editor map, inheriting the current GNU global map."
  (when (and (emacs-keymap-keymapp nemacs-main--global-keymap)
             (emacs-keymap-keymapp (emacs-keymap-current-global-map))
             (not (eq nemacs-main--global-keymap
                      (emacs-keymap-current-global-map))))
    (emacs-keymap-set-keymap-parent
     nemacs-main--global-keymap (emacs-keymap-current-global-map)))
  (setq nemacs-main--single-key-cache nil
        nemacs-main--single-key-cache-map nil)
  ;; Keep quit inside this frontend's unwind-protect so its native window and
  ;; DLL are closed before the editor exits.
  (when (emacs-keymap-keymapp nemacs-main--global-keymap)
    ;; Direct TUI command symbols keep their key bindings; replace their
    ;; handlers with GNU file/mode operations for ordinary GUI buffers.
    (nelisp-gui-win32--install-file-commands)
    (emacs-keymap-define-key nemacs-main--global-keymap [24 3]
                             #'nelisp-gui-win32--request-quit)
    (emacs-keymap-define-key nemacs-main--global-keymap [3 17]
                             #'nelisp-gui-win32--request-quit)
    (emacs-keymap-use-global-map nemacs-main--global-keymap)))

(defun nelisp-gui-win32--set-last-event (event)
  (setq last-command-event event
        last-input-event event))

(defun nelisp-gui-win32--self-insert (event _plan)
  (emacs-command-loop-key-dispatch-run-self-insert
   event (lambda () (emacs-edit-self-insert-direct event)) #'ignore))

(defun nelisp-gui-win32--direct-command-p (command)
  (and (nelisp-gui-win32--pure-buffer-p
        (emacs-window-window-buffer (emacs-window-selected-window)))
       (assq command nelisp-gui-win32--motion-adapters)))

(defun nelisp-gui-win32--run-direct-command (command _plan)
  (emacs-command-loop-key-dispatch-direct-funcall
   (cdr (assq command nelisp-gui-win32--motion-adapters))))

(defun nelisp-gui-win32--command-error (command condition)
  (princ (format "WIN32-GUI-COMMAND-ERROR|command=%S|error=%S\n"
                 command condition)))

(defconst nelisp-gui-win32--dispatch-adapters
  '(:set-prefix nelisp-gui-win32--set-prefix
    :set-last-command-event nelisp-gui-win32--set-last-event
    :run-self-insert nelisp-gui-win32--self-insert
    :direct-command-p nelisp-gui-win32--direct-command-p
    :run-direct-command nelisp-gui-win32--run-direct-command
    :command-execute emacs-command-loop-command-execute
    :on-error nelisp-gui-win32--command-error))

(defun nelisp-gui-win32--dispatch-one ()
  "Dispatch one event through the shared command loop."
  (if (nelisp-gui-win32--pure-buffer-p
       (emacs-window-window-buffer (emacs-window-selected-window)))
      (let ((event (emacs-command-loop-read-event)))
        (if (nelisp-gui-win32--menu-event-p event)
            (nelisp-gui-win32--menu-command-event event)
          (let* ((_publish (setq last-command-event event))
                 (plan (emacs-command-loop-key-dispatch-plan
                        :events (vector event) :prefix nelisp-gui-win32--prefix
                        :lookup-sequence #'emacs-keymap-menu-binding))
                 (result
                  (apply #'emacs-command-loop-key-dispatch-run-plan
                         plan :source-event event
                         nelisp-gui-win32--dispatch-adapters)))
            (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
              (princ (format "WIN32-GUI-DISPATCH|event=%S|status=%S|command=%S|prefix=%S|\n"
                             event (plist-get result :status)
                             (plist-get result :command)
                             nelisp-gui-win32--prefix)))
            (unless (memq (plist-get result :status)
                          '(prefix self-insert command quit error direct-error))
              (error "Win32 GUI: shared dispatch failed: %S" result)))))
    ;; The shared command-loop step owns the read so native menu sequences and
    ;; ordinary keystrokes retain their original FIFO order.
    (let ((result (emacs-command-loop-step)))
      (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
        (princ (format "WIN32-GUI-DISPATCH-STEP|prefix=%S|last-command=%S|buffer=%S|file=%S|size=%d|mode=%S|\n"
                       nelisp-gui-win32--prefix last-command
                       (buffer-name (current-buffer)) buffer-file-name
                       (buffer-size) major-mode)))
      result)))

(defun nelisp-gui-win32--close-bridge ()
  "Close the native window and unload the bridge DLL."
  (let (failure)
    (when (and (integerp nelisp-gui-win32--handle)
               (> nelisp-gui-win32--handle 0))
      (condition-case err
          (ptr-call nelisp-gui-win32--close nelisp-gui-win32--handle 0 0 0 0 0)
        (error (setq failure err)))
      (setq nelisp-gui-win32--handle nil))
    (when (and (integerp nelisp-gui-win32--dll)
               (> nelisp-gui-win32--dll 0))
      (condition-case err
          (unless (= 1 (nelisp-gui-win32--signed-i32
                        (ptr-call nelisp-gui-win32--dll-free
                                  nelisp-gui-win32--dll 0 0 0 0 0)))
            (error "Win32 GUI: FreeLibrary failed"))
        (error (unless failure (setq failure err))))
      (setq nelisp-gui-win32--dll nil))
    (setq nelisp-gui-win32--dll-free nil
          nelisp-gui-win32--open nil
          nelisp-gui-win32--poll nil
          nelisp-gui-win32--render nil
          nelisp-gui-win32--render-glyphs nil
          nelisp-gui-win32--geometry nil
          nelisp-gui-win32--scrollbars-update nil
          nelisp-gui-win32--scrollbar-next nil
          nelisp-gui-win32--scrollbar-width nil
          nelisp-gui-win32--menu-begin nil
          nelisp-gui-win32--menu-popup nil
          nelisp-gui-win32--menu-item nil
          nelisp-gui-win32--menu-install nil
          nelisp-gui-win32--menu-abort nil
          nelisp-gui-win32--menu-busy nil
          nelisp-gui-win32--menu-ack nil
          nelisp-gui-win32--toolbar-update nil
          nelisp-gui-win32--toolbar-rect nil
          nelisp-gui-win32--toolbar-layout nil
          nelisp-gui-win32--close nil)
    (when failure (signal (car failure) (cdr failure)))))

;;;###autoload
(defun nelisp-gui-win32-run ()
  "Run the native Win32 frontend around the shared Lisp command loop."
  (let ((old-global-map (emacs-keymap-current-global-map))
        (old-menu-bar-mode (and (boundp 'menu-bar-mode) menu-bar-mode))
        (old-tool-bar-mode (and (boundp 'tool-bar-mode) tool-bar-mode))
        (old-toolbar-binding
         (and (emacs-keymap-keymapp nemacs-main--global-keymap)
              (lookup-key nemacs-main--global-keymap [tool-bar])))
        (old-mouse-bindings
         (and (emacs-keymap-keymapp nemacs-main--global-keymap)
              (mapcar (lambda (key)
                        (cons key (lookup-key nemacs-main--global-keymap key)))
                      '([down-mouse-1] [mouse-1] [drag-mouse-1]
                        [mouse-movement] [wheel-up] [wheel-down]))))
        (old-frame (and (fboundp 'emacs-frame-selected-frame)
                        (emacs-frame-selected-frame)))
        (old-scrollbar-entry
         (and (fboundp 'emacs-frame-frame-parameters)
              (fboundp 'emacs-frame-selected-frame)
              (copy-tree
               (assq 'vertical-scroll-bars
                     (emacs-frame-frame-parameters
                      (emacs-frame-selected-frame))))))
        (old-scroll-bar-mode (and (boundp 'scroll-bar-mode) scroll-bar-mode))
        (old-default-frame-scroll-bars
         (and (boundp 'default-frame-scroll-bars) default-frame-scroll-bars))
        (old-previous-scroll-bar-mode
         (and (boundp 'previous-scroll-bar-mode) previous-scroll-bar-mode))
        (old-frame-toolbar-lines nil)
        (old-frame-toolbar-height nil)
        (old-main-parent
         (and (emacs-keymap-keymapp nemacs-main--global-keymap)
              (emacs-keymap-keymap-parent nemacs-main--global-keymap)))
        (old-single-key-cache nemacs-main--single-key-cache)
        (old-single-key-cache-map nemacs-main--single-key-cache-map)
        (old-quit-binding
         (and (emacs-keymap-keymapp nemacs-main--global-keymap)
              (lookup-key nemacs-main--global-keymap [24 3])))
        (old-short-quit-binding
         (and (emacs-keymap-keymapp nemacs-main--global-keymap)
              (lookup-key nemacs-main--global-keymap [3 17])))
        (old-poll emacs-command-loop-input-poll-function)
        (old-pending emacs-command-loop-input-pending-function)
        (old-fd emacs-command-loop-input-file-descriptor)
        (old-mini-paint emacs-minibuffer-redisplay-function)
        (old-mini-key emacs-minibuffer--key-fn)
        (old-redisplay-handle
         (and (fboundp 'emacs-redisplay-current-handle)
              (emacs-redisplay-current-handle)))
        (old-select-backend emacs-select-backend)
        (old-cut-function interprogram-cut-function)
        (old-paste-function interprogram-paste-function)
        (failure nil))
    (unwind-protect
        (condition-case err
            (progn
              (nelisp-gui-win32--load-bridge)
              (nelisp-gui-win32--redisplay-owner-p)
              (require 'menu-bar)
              (require 'tool-bar)
              (require 'scroll-bar)
              ;; GNU's GUI initialization runs this after the menu keymaps
              ;; are ready; it populates the standard Open/Save icon entries.
              (when (fboundp 'tool-bar-setup) (tool-bar-setup))
              (setq old-frame-toolbar-lines
                    (and old-frame (emacs-frame-tool-bar-lines old-frame))
                    old-frame-toolbar-height
                    (and old-frame (emacs-frame-tool-bar-pixel-height old-frame)))
              (when old-frame
                (let* ((side (nelisp-gui-win32--initial-scroll-bars old-frame))
                       (toggle-side
                        (or (and (memq previous-scroll-bar-mode '(left right))
                                 previous-scroll-bar-mode)
                            (and (memq default-frame-scroll-bars '(left right))
                                 default-frame-scroll-bars)
                            side 'right)))
                  ;; GNU's toggle command uses these donor values to choose
                  ;; its next side when the global mode is currently nil.
                  (setq scroll-bar-mode side
                        previous-scroll-bar-mode toggle-side
                        default-frame-scroll-bars toggle-side)
                  (emacs-frame-set-frame-parameter
                   old-frame 'vertical-scroll-bars side)))
              (when (fboundp 'scroll-bar-mode)
                (advice-add 'scroll-bar-mode :after
                            #'nelisp-gui-win32--scroll-bar-mode-changed))
              (when (fboundp 'toggle-scroll-bar)
                (advice-add 'toggle-scroll-bar :after
                            #'nelisp-gui-win32--toggle-scroll-bar-changed))
              ;; Desktop Emacs enables this by default. Native HMENU owns the
              ;; pixels, while the shared frame keeps menu-bar-lines at zero.
              (setq menu-bar-mode t)
              ;; The GDI frontend supplies the native controls while the
              ;; shared map remains GNU's active tool-bar-map.
              (setq tool-bar-mode t
                    nelisp-gui-win32--toolbar-signature :uninitialized
                    nelisp-gui-win32--toolbar-icons (make-hash-table :test #'equal))
              (when (equal (getenv "NELISP_WIN32_GLYPH_LOG") "1")
                (nelisp-gui-win32--wire-self-test))
              ;; Match GNU GUI startup: enable font-lock before the first
              ;; shared matrix is painted.  This is frontend-local because
              ;; the command-line file has already been visited by this point.
              (require 'font-lock)
              (when (fboundp 'global-font-lock-mode)
                (global-font-lock-mode 1))
              (setq nelisp-gui-win32--handle
                    (ptr-call nelisp-gui-win32--open 0 0 0 0 0 0))
              (unless (> nelisp-gui-win32--handle 0)
                (setq nelisp-gui-win32--handle nil)
                (error "Win32 GUI: native window creation failed"))
              (nelisp-gui-win32--install-clipboard)
              ;; GNU startup may have restored native public frame-query
              ;; functions. Reinstall the shared frame owner before publishing
              ;; Win32 display properties consumed by face-spec selection.
              (when (fboundp 'emacs-frame-builtins-install-public-frame-queries)
                (emacs-frame-builtins-install-public-frame-queries))
              (setq emacs-command-loop-input-poll-function
                    #'nelisp-gui-win32--poll
                    emacs-command-loop-input-pending-function nil
                    emacs-command-loop-input-file-descriptor nil
                    emacs-minibuffer-redisplay-function
                    #'nelisp-gui-win32--render
                    emacs-minibuffer--key-fn
                    (lambda (prompt)
                      (nelisp-gui-win32--render)
                      (emacs-command-loop-read-event prompt t))
                    nemacs-main--quit-flag nil
                    nelisp-gui-win32--close-requested nil
                    nelisp-gui-win32--prefix []
                    nelisp-gui-win32--last-text nil
                    nelisp-gui-win32--last-point nil
                    nelisp-gui-win32--last-glyph-payload nil
                    nelisp-gui-win32--published-pixel-cells nil
                    nelisp-gui-win32--published-hit-rows nil
                    nelisp-gui-win32--pending-hit-rows nil
                    nelisp-gui-win32--hit-row-cache (make-hash-table :test #'eq)
                    nelisp-gui-win32--last-geometry nil
                    nelisp-gui-win32--menu-signature :uninitialized
                    nelisp-gui-win32--redisplay (emacs-redisplay-init)
                    nelisp-gui-win32--force-render t)
              (when (fboundp 'emacs-redisplay-set-current-handle)
                (emacs-redisplay-set-current-handle
                 nelisp-gui-win32--redisplay))
              (nelisp-gui-win32--install-global-keymap)
              (emacs-mouse-install-bindings nemacs-main--global-keymap)
              (nelisp-gui-win32--render t)
              (princ "WIN32-GUI-READY|backend=win32|shared-loop=t\n")
              (while (not (or nemacs-main--quit-flag
                              nelisp-gui-win32--close-requested))
                ;; The shared deadline wait polls this frontend without
                ;; blocking and services process filters, timers, and idle work.
                (emacs-command-loop-wait 0.025 'peek)
                (while (and (emacs-command-loop-pending-p)
                            (not nemacs-main--quit-flag)
                            (not nelisp-gui-win32--close-requested))
                  (nelisp-gui-win32--dispatch-one)
                  (setq nelisp-gui-win32--force-render t))
                ;; This also refreshes prompts produced by commands that are
                ;; currently reading the minibuffer through the shared loop.
                (nelisp-gui-win32--render))
              'ok)
          (error
           (setq failure err)
           (princ (format "WIN32-GUI-ERROR|%S\n" err))))
      (ignore-errors (nelisp-gui-win32--clear-scrollbar-reservations))
      (when (fboundp 'scroll-bar-mode)
        (advice-remove 'scroll-bar-mode
                       #'nelisp-gui-win32--scroll-bar-mode-changed))
      (when (fboundp 'toggle-scroll-bar)
        (advice-remove 'toggle-scroll-bar
                       #'nelisp-gui-win32--toggle-scroll-bar-changed))
      (setq scroll-bar-mode old-scroll-bar-mode
            default-frame-scroll-bars old-default-frame-scroll-bars
            previous-scroll-bar-mode old-previous-scroll-bar-mode)
      (when old-frame
        (if old-scrollbar-entry
            (ignore-errors
              (emacs-frame-set-frame-parameter
               old-frame 'vertical-scroll-bars (cdr old-scrollbar-entry)))
          (ignore-errors
            (setf (emacs-frame-frame-parameters old-frame)
                  (assq-delete-all 'vertical-scroll-bars
                                   (emacs-frame-frame-parameters old-frame))))))
      (setq nelisp-gui-win32--old-find-file-binding nil
            nelisp-gui-win32--old-save-buffer-binding nil
            emacs-command-loop-input-poll-function old-poll
            emacs-command-loop-input-pending-function old-pending
            emacs-command-loop-input-file-descriptor old-fd
            emacs-minibuffer-redisplay-function old-mini-paint
            emacs-minibuffer--key-fn old-mini-key)
      (when (and (emacs-keymap-keymapp nemacs-main--global-keymap)
                 (not (eq old-global-map nemacs-main--global-keymap)))
        (emacs-keymap-set-keymap-parent nemacs-main--global-keymap
                                        old-main-parent)
        (emacs-keymap-define-key nemacs-main--global-keymap [24 3]
                                 old-quit-binding)
        (emacs-keymap-define-key nemacs-main--global-keymap [3 17]
                                 old-short-quit-binding)
        (emacs-keymap-define-key nemacs-main--global-keymap [24 6]
                                 nelisp-gui-win32--old-find-file-binding)
        (emacs-keymap-define-key nemacs-main--global-keymap [24 19]
                                 nelisp-gui-win32--old-save-buffer-binding)
        (emacs-keymap-define-key nemacs-main--global-keymap [tool-bar]
                                 old-toolbar-binding)
        (dolist (binding old-mouse-bindings)
          (emacs-keymap-define-key nemacs-main--global-keymap
                                  (car binding) (cdr binding))))
      (setq nelisp-gui-win32--old-find-file-binding nil
            nelisp-gui-win32--old-save-buffer-binding nil
            nelisp-gui-win32--old-visit-function nil
            nelisp-gui-win32--old-save-function nil)
      (setq emacs-select-backend old-select-backend
            interprogram-cut-function old-cut-function
            interprogram-paste-function old-paste-function)
      (setq menu-bar-mode old-menu-bar-mode)
      (setq tool-bar-mode old-tool-bar-mode)
      (when old-frame
        (setf (emacs-frame-tool-bar-lines old-frame) old-frame-toolbar-lines
              (emacs-frame-tool-bar-pixel-height old-frame)
              old-frame-toolbar-height))
      (emacs-keymap-use-global-map old-global-map)
      (setq nemacs-main--single-key-cache old-single-key-cache
            nemacs-main--single-key-cache-map old-single-key-cache-map)
      (condition-case cleanup-error
          (nelisp-gui-win32--close-bridge)
        (error
         (unless failure (setq failure cleanup-error))
         (princ (format "WIN32-GUI-CLEANUP-ERROR|%S\n" cleanup-error)))))
      (when nelisp-gui-win32--redisplay
        (condition-case cleanup-error
            (emacs-redisplay-shutdown nelisp-gui-win32--redisplay)
          (error (unless failure (setq failure cleanup-error))))
        (setq nelisp-gui-win32--redisplay nil))
      (when (fboundp 'emacs-redisplay-set-current-handle)
        (emacs-redisplay-set-current-handle old-redisplay-handle))
    (princ (format "WIN32-GUI-CLOSED|error=%S\n" failure))
    (when failure (kill-emacs 1))
    'ok))

(provide 'nelisp-gui-win32)
;;; nelisp-gui-win32.el ends here
