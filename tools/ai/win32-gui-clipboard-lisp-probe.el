;;; win32-gui-clipboard-lisp-probe.el --- Focused Win32 clipboard callback checks -*- lexical-binding: t; -*-

(require 'cl-lib)
(dolist (feature '(emacs-command-loop emacs-keymap emacs-window emacs-frame
                   emacs-frame-pixels emacs-toolbar emacs-redisplay
                   emacs-minibuffer emacs-edit-builtins emacs-select
                   nl-ffi-memory nelisp-native-windows))
  (provide feature))
(load-file "packages/nelisp-gui-win32/src/nelisp-gui-win32.el")

(defvar clipboard-probe-count 0)
(defvar clipboard-probe-copied 0)
(defvar clipboard-probe-calls 0)
(defvar clipboard-probe-written nil)
(defvar clipboard-probe-buffer nil)

(defun ptr-call (export &rest _args)
  (setq clipboard-probe-calls (1+ clipboard-probe-calls))
  (cond
   ((eq export 'get-export)
    (if (vectorp (nth 1 _args))
        clipboard-probe-copied
      clipboard-probe-count))
   ((eq export 'set-export) 1)
   ((eq export 'poll-export) (pop clipboard-probe-poll-queue))
   ((eq export 'menu-ack-export) 1)
   ((memq export '(owner-export exists-export)) 1)
   (t (error "Unexpected probe export: %S" export))))
(defun nelisp-native-windows-buffer (bytes)
  (setq clipboard-probe-buffer (make-vector bytes 0)))
(defun nelisp-native-windows-free (_buffer) nil)
(defun ptr-write-u8 (buffer offset value)
  (aset buffer offset value)
  (push (cons offset value) clipboard-probe-written))
(defun nelisp-native-windows-decode-wide (_buffer _units) "a\r\nb")
(defun clipboard-probe-check (name value)
  (unless value (error "Clipboard probe failed: %s" name))
  (princ (format "CLIPBOARD_LISP_%s_PASS\n" name)))

(setq nelisp-gui-win32--handle 'handle
      nelisp-gui-win32--clipboard-get 'get-export
      nelisp-gui-win32--clipboard-set 'set-export
      nelisp-gui-win32--clipboard-owner 'owner-export
      nelisp-gui-win32--clipboard-exists 'exists-export)

;; Native missing-format and OpenClipboard-locked results are signed -1.
(setq clipboard-probe-count #xffffffff clipboard-probe-calls 0)
(clipboard-probe-check "MISSING_READ_NIL"
                       (null (nelisp-gui-win32--clipboard-get 'CLIPBOARD 'STRING)))
(setq clipboard-probe-count #xffffffff)
(clipboard-probe-check "LOCKED_READ_NIL"
                       (null (nelisp-gui-win32--clipboard-get 'CLIPBOARD 'STRING)))

(setq clipboard-probe-calls 0)
(clipboard-probe-check "UNSUPPORTED_SELECTIONS"
                       (and (null (nelisp-gui-win32--clipboard-get 'PRIMARY 'STRING))
                            (null (nelisp-gui-win32--clipboard-get 'SECONDARY 'STRING))
                            (null (nelisp-gui-win32--clipboard-owner-p 'PRIMARY))
                            (null (nelisp-gui-win32--clipboard-owner-p 'SECONDARY))
                            (null (nelisp-gui-win32--clipboard-exists-p 'PRIMARY))
                            (null (nelisp-gui-win32--clipboard-exists-p 'SECONDARY))
                            (= clipboard-probe-calls 0)))

(setq clipboard-probe-count 2 clipboard-probe-copied 2)
(clipboard-probe-check "NORMAL_GET"
                       (equal (nelisp-gui-win32--clipboard-get 'CLIPBOARD 'STRING)
                              "a\nb"))
(setq clipboard-probe-copied #xfffffffe)
(clipboard-probe-check "CHANGED_READ_ERROR"
                       (condition-case nil
                           (progn (nelisp-gui-win32--clipboard-get 'CLIPBOARD 'STRING) nil)
                         (error t)))
(clipboard-probe-check "NORMAL_SET"
                       (progn (nelisp-gui-win32--clipboard-set 'CLIPBOARD "a🙂")
                              (= (length clipboard-probe-written) 6)))
(clipboard-probe-check "OWNER_EXISTS"
                       (and (nelisp-gui-win32--clipboard-owner-p 'CLIPBOARD)
                            (nelisp-gui-win32--clipboard-exists-p 'CLIPBOARD)))

(defvar clipboard-probe-poll-queue nil)
(defvar clipboard-probe-event-decodes 0)
(defvar clipboard-probe-fed-events nil)
(defun emacs-command-loop-feed-events (&rest events)
  (setq clipboard-probe-fed-events events))
(defun clipboard-probe--event-advice (original code)
  (setq clipboard-probe-event-decodes (1+ clipboard-probe-event-decodes))
  (funcall original code))
(defun clipboard-probe-capture (thunk)
  (with-temp-buffer
    (let ((standard-output (current-buffer)))
      (funcall thunk))
    (buffer-string)))
(advice-add 'nelisp-gui-win32--event :around #'clipboard-probe--event-advice)
(unwind-protect
    (let ((old-log (getenv "NELISP_WIN32_GLYPH_LOG"))
          (nelisp-gui-win32--handle 'handle)
          (nelisp-gui-win32--poll 'poll-export)
          (nelisp-gui-win32--menu-ack 'menu-ack-export)
          (nelisp-gui-win32--menu-sequences (make-hash-table :test #'eql))
          (nelisp-gui-win32--toolbar-sequences (make-hash-table :test #'eql))
          (nelisp-gui-win32--toolbar-rects (make-hash-table :test #'eql)))
      (unwind-protect
          (progn
            (setenv "NELISP_WIN32_GLYPH_LOG" "1")
            (setq clipboard-probe-event-decodes 0
                  clipboard-probe-poll-queue '(120))
            (let ((trace (clipboard-probe-capture
                          (lambda ()
                            (clipboard-probe-check
                             "POLL_KEY_EVENT"
                             (= (nelisp-gui-win32--poll) 120))))))
              (clipboard-probe-check
               "POLL_KEY_TRACE"
               (string-match-p "WIN32-GUI-POLL|code=120|event=120|" trace)))
            (puthash 2 '(menu-command) nelisp-gui-win32--menu-sequences)
            (setq clipboard-probe-poll-queue '(#x40000002))
            (let ((trace (clipboard-probe-capture
                          (lambda ()
                            (clipboard-probe-check
                             "POLL_MENU_HANDLED"
                             (null (nelisp-gui-win32--poll)))))))
              (clipboard-probe-check
               "POLL_MENU_TRACE"
               (string-match-p "WIN32-GUI-MENU-SELECT|id=2|sequence=" trace)))
            (puthash 2 '(toolbar-command) nelisp-gui-win32--toolbar-sequences)
            (setq clipboard-probe-poll-queue '(#x20000002))
            (let ((trace (clipboard-probe-capture
                          (lambda ()
                            (clipboard-probe-check
                             "POLL_TOOLBAR_HANDLED"
                             (null (nelisp-gui-win32--poll)))))))
              (clipboard-probe-check
               "POLL_TOOLBAR_TRACE"
               (string-match-p "WIN32-GUI-TOOLBAR-SELECT|id=2|sequence=" trace)))
            (clipboard-probe-check "POLL_DECODES_KEY_ONLY"
                                   (= clipboard-probe-event-decodes 1)))
        (setenv "NELISP_WIN32_GLYPH_LOG" old-log)))
  (advice-remove 'nelisp-gui-win32--event #'clipboard-probe--event-advice))
