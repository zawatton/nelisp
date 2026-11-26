;;; nelisp-gui-win32.el --- Native Win32 frontend -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; The Win32 DLL owns the window, keyboard transport, and text painting.
;; Buffer contents, point, key lookup, command execution, minibuffer reads,
;; timers, and processes remain owned by the shared Lisp command loop.

;;; Code:
(require 'cl-lib)
(require 'emacs-command-loop)
(require 'emacs-keymap)
(require 'emacs-window)
(require 'emacs-minibuffer)
(require 'emacs-edit-builtins)
(require 'nl-ffi-memory)
(require 'nelisp-native-windows)

(declare-function ptr-call "ext:nelisp-runtime")
(declare-function ptr-write-bytes "ext:nelisp-runtime")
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
(declare-function emacs-keymap-keymapp "emacs-keymap")
(declare-function emacs-keymap-keymap-parent "emacs-keymap")
(declare-function emacs-keymap-current-global-map "emacs-keymap")
(declare-function emacs-keymap-define-key "emacs-keymap")
(declare-function emacs-keymap-set-keymap-parent "emacs-keymap")
(declare-function emacs-keymap-use-global-map "emacs-keymap")
(declare-function emacs-edit-self-insert-direct "emacs-edit-builtins")
(defvar nemacs-main--global-keymap)
(defvar nemacs-main--quit-flag)
(defvar last-input-event)
(defvar last-command-event)
(defvar emacs-command-loop-input-poll-function)
(defvar emacs-command-loop-input-pending-function)
(defvar emacs-command-loop-input-file-descriptor)
(defvar emacs-minibuffer-redisplay-function)
(defvar emacs-minibuffer--key-fn)

(defvar nelisp-gui-win32-dll-environment-variable "NELISP_WIN32_GUI_DLL"
  "Environment variable naming the absolute Win32 GUI bridge DLL path.")
(defvar nelisp-gui-win32--dll nil)
(defvar nelisp-gui-win32--dll-free nil)
(defvar nelisp-gui-win32--handle nil)
(defvar nelisp-gui-win32--open nil)
(defvar nelisp-gui-win32--poll nil)
(defvar nelisp-gui-win32--render nil)
(defvar nelisp-gui-win32--close nil)
(defvar nelisp-gui-win32--close-requested nil)
(defvar nelisp-gui-win32--force-render t)
(defvar nelisp-gui-win32--last-text nil)
(defvar nelisp-gui-win32--last-point nil)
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
  (let* ((bytes (string-as-unibyte name))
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
  "Load the bridge DLL and cache its four ABI entry points."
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
                        nelisp-gui-win32--render
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_render")
                        nelisp-gui-win32--close
                        (nelisp-gui-win32--resolve-export scratch "nelisp_win32_close")))
              (nelisp-native-windows-free scratch))))
      (nelisp-native-windows-free kernel-name)
      (when module-buffer (nelisp-native-windows-free module-buffer)))))

(defun nelisp-gui-win32--resolve-export (scratch name)
  "Resolve NAME from the currently loaded bridge using SCRATCH storage."
  (let ((bytes (string-as-unibyte name)) (index 0))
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
       (t (nelisp-gui-win32--event code))))))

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

(defun nelisp-gui-win32--render (&optional force)
  "Send selected buffer text, echo text, and point when changed."
  (let* ((snapshot (nelisp-gui-win32--snapshot))
         (buffer-text (car snapshot))
         (point-index (min (length buffer-text) (cadr snapshot)))
         (echo (and (boundp 'emacs-special-buffers-echo-message)
                    emacs-special-buffers-echo-message))
         ;; The bridge has one text surface. Keep the buffer as the editable
         ;; model and append the shared echo-area contents only in the paint
         ;; payload; point-index therefore remains relative to buffer-text.
         (text (if (and (stringp echo) (> (length echo) 0))
                   (concat buffer-text
                           (unless (and (> (length buffer-text) 0)
                                        (eq (aref buffer-text
                                                  (1- (length buffer-text))) ?\n))
                             "\n")
                           echo)
                 buffer-text)))
    (when (or force nelisp-gui-win32--force-render
              (not (equal text nelisp-gui-win32--last-text))
              (not (equal point-index nelisp-gui-win32--last-point)))
      (let* ((bytes (encode-coding-string text 'utf-8 t))
             (size (length bytes)))
        (when (> size #x7fffffff)
          (error "Win32 GUI: buffer exceeds native render limit"))
        (let* ((owner (nl-ffi-memory-allocate (max 1 size)))
               (address (nl-ffi-memory-address owner)))
          (unwind-protect
              (progn
                (when (> size 0) (ptr-write-bytes address bytes))
                (unless (= 1 (nelisp-gui-win32--signed-i32
                              (ptr-call nelisp-gui-win32--render
                                        nelisp-gui-win32--handle address size
                                        point-index 0 0)))
                  (error "Win32 GUI: native text render failed")))
            (nl-ffi-memory-release owner))))
      (setq nelisp-gui-win32--last-text text
            nelisp-gui-win32--last-point point-index
            nelisp-gui-win32--force-render nil))))

(defun nelisp-gui-win32--set-prefix (prefix)
  (setq nelisp-gui-win32--prefix prefix))

(defun nelisp-gui-win32--request-quit ()
  "Request frontend shutdown through its normal cleanup path."
  (interactive)
  (setq nemacs-main--quit-flag t))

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
      (let* ((event (emacs-command-loop-read-event))
             (_publish (setq last-command-event event))
             (plan (emacs-command-loop-key-dispatch-plan
                    :events (vector event) :prefix nelisp-gui-win32--prefix
                    :lookup-sequence #'emacs-keymap-menu-binding))
             (result
              (apply #'emacs-command-loop-key-dispatch-run-plan
                     plan :source-event event
                     nelisp-gui-win32--dispatch-adapters)))
        (unless (memq (plist-get result :status)
                      '(prefix self-insert command quit error direct-error))
          (error "Win32 GUI: shared dispatch failed: %S" result)))
    (emacs-command-loop-step)))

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
          nelisp-gui-win32--close nil)
    (when failure (signal (car failure) (cdr failure)))))

;;;###autoload
(defun nelisp-gui-win32-run ()
  "Run the native Win32 frontend around the shared Lisp command loop."
  (let ((old-global-map (emacs-keymap-current-global-map))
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
        (failure nil))
    (unwind-protect
        (condition-case err
            (progn
              (nelisp-gui-win32--load-bridge)
              (setq nelisp-gui-win32--handle
                    (ptr-call nelisp-gui-win32--open 0 0 0 0 0 0))
              (unless (> nelisp-gui-win32--handle 0)
                (setq nelisp-gui-win32--handle nil)
                (error "Win32 GUI: native window creation failed"))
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
                    nelisp-gui-win32--force-render t)
              (nelisp-gui-win32--install-global-keymap)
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
      (setq emacs-command-loop-input-poll-function old-poll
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
                                 old-short-quit-binding))
      (emacs-keymap-use-global-map old-global-map)
      (setq nemacs-main--single-key-cache old-single-key-cache
            nemacs-main--single-key-cache-map old-single-key-cache-map)
      (condition-case cleanup-error
          (nelisp-gui-win32--close-bridge)
        (error
         (unless failure (setq failure cleanup-error))
         (princ (format "WIN32-GUI-CLEANUP-ERROR|%S\n" cleanup-error)))))
    (princ (format "WIN32-GUI-CLOSED|error=%S\n" failure))
    (when failure (kill-emacs 1))
    'ok))

(provide 'nelisp-gui-win32)
;;; nelisp-gui-win32.el ends here
