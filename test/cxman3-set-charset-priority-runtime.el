(defun set-charset-priority (&rest charsets)
  "Assign higher priority to the charsets given as arguments.
usage: (set-charset-priority &rest charsets)"
  (unless charsets
    (signal 'wrong-number-of-arguments (list 'set-charset-priority 0)))
  (let* ((requested charsets)
         (key (list requested emacs-cc-charset--ordered
                    emacs-cc-charset--priority-charset-count))
         (saved (cdr (assoc key emacs-cc-charset--priority-cache))))
    (if saved
        (setq emacs-cc-charset--ordered (aref saved 0)
              emacs-cc-charset--non-preferred-head (aref saved 1)
              emacs-cc-charset--iso-2022-list (aref saved 2)
              emacs-cc-charset--mule-list (aref saved 3)
              emacs-cc-charset--id-unibyte (aref saved 4)
              emacs-cc-charset--priority-charset-count emacs-cc-charset--used
              emacs-cc-charset--tick (1+ emacs-cc-charset--tick))
      (emacs-cc-charset--set-priority requested)
      (setcar key (copy-sequence requested))
      (push (cons key (vector emacs-cc-charset--ordered
                             emacs-cc-charset--non-preferred-head
                             emacs-cc-charset--iso-2022-list
                             emacs-cc-charset--mule-list
                             emacs-cc-charset--id-unibyte))
            emacs-cc-charset--priority-cache)
      (let ((last (nthcdr 3 emacs-cc-charset--priority-cache)))
        (when last (setcdr last nil))))
    nil))
