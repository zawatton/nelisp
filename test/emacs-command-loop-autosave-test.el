;;; emacs-command-loop-autosave-test.el --- auto-save from the command loop -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'emacs-command-loop)

(defvar emacs-cc-fileio-1--last-auto-save 0)
(defvar auto-save-interval)
(defvar auto-save-timeout)
(defvar auto-save-no-message)
(defvar auto-save-list-file-name)
(defvar num-nonmacro-input-events)

(defmacro emacs-command-loop-autosave-test--with (bindings input &rest body)
  "Run BODY as a live session under BINDINGS, counting auto-saves in `saves'.
INPUT is what the idle wait reports as pending."
  (declare (indent 2))
  `(let ((saves 0) (waited nil)
         (noninteractive nil)
         (emacs-command-loop-input-poll-function #'ignore)
         (emacs-command-loop--unread-events nil)
         (unread-command-events nil)
         (auto-save-no-message nil)
         (auto-save-list-file-name "unused")
         ,@bindings)
     (cl-letf (((symbol-function 'do-auto-save) (lambda (&rest _) (setq saves (1+ saves))))
               ((symbol-function 'emacs-command-loop-wait)
                (lambda (seconds &rest _) (setq waited seconds) (cons ,input nil))))
       ,@body)))

(ert-deftest emacs-command-loop-autosave-after-interval ()
  (emacs-command-loop-autosave-test--with
      ((auto-save-interval 30) (auto-save-timeout nil)
       (num-nonmacro-input-events 31) (emacs-cc-fileio-1--last-auto-save 0))
      t
    (emacs-command-loop--maybe-auto-save)
    (should (= saves 1))
    (setq num-nonmacro-input-events 30 saves 0)
    (emacs-command-loop--maybe-auto-save)
    (should (= saves 0))))

(ert-deftest emacs-command-loop-autosave-interval-is-at-least-twenty ()
  (emacs-command-loop-autosave-test--with
      ((auto-save-interval 1) (auto-save-timeout nil)
       (num-nonmacro-input-events 20) (emacs-cc-fileio-1--last-auto-save 0))
      t
    (emacs-command-loop--maybe-auto-save)
    (should (= saves 0))))

(ert-deftest emacs-command-loop-autosave-after-idle-timeout ()
  (emacs-command-loop-autosave-test--with
      ((auto-save-interval 0) (auto-save-timeout 30)
       (num-nonmacro-input-events 1) (emacs-cc-fileio-1--last-auto-save 0))
      nil
    (with-temp-buffer (emacs-command-loop--maybe-auto-save))
    (should (= waited 30))
    (should (= saves 1))))

(ert-deftest emacs-command-loop-autosave-not-when-input-arrives ()
  (emacs-command-loop-autosave-test--with
      ((auto-save-interval 0) (auto-save-timeout 30)
       (num-nonmacro-input-events 1) (emacs-cc-fileio-1--last-auto-save 0))
      t
    (emacs-command-loop--maybe-auto-save)
    (should (= saves 0))))

(ert-deftest emacs-command-loop-autosave-delay-grows-with-size ()
  (should (= (emacs-command-loop--auto-save-delay 0 30) 30))
  (should (> (emacs-command-loop--auto-save-delay 500000 30) 60)))

(provide 'emacs-command-loop-autosave-test)
