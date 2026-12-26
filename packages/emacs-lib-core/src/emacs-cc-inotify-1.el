;;; emacs-cc-inotify-1.el --- inotify compatibility -*- lexical-binding: t; -*-

(defvar emacs-cc-inotify-1--next-descriptor 1)
(defvar emacs-cc-inotify-1--watches (make-hash-table :test 'equal))

(defun emacs-cc-inotify-1--fail (message detail &optional subject)
  (signal 'file-notify-error (delq nil (list message detail subject))))

(defun emacs-cc-inotify-1--aspects (aspect)
  (let ((allowed '(access attrib close-write close-nowrite create delete delete-self
                   modify move-self moved-from moved-to open all-events move close
                   dont-follow onlydir ignored unmount))
        (items (if (listp aspect) aspect (list aspect))))
    (dolist (item items)
      (unless (or (eq item t) (memq item allowed))
        (emacs-cc-inotify-1--fail "Unknown aspect" "Invalid argument" item)))
    items))

(defun emacs-cc-inotify-1--snapshot (directory)
  (when (file-directory-p directory)
    (let (snapshot)
      (dolist (name (directory-files directory nil directory-files-no-dot-files-regexp))
        (let ((attributes (file-attributes (expand-file-name name directory))))
          (when attributes
            (push (cons name (list (nth 5 attributes)
                                   (nth 7 attributes)
                                   (nth 8 attributes)))
                  snapshot))))
      (nreverse snapshot))))

(defun emacs-cc-inotify-1--poll ()
  "Poll compatibility watches and invoke their inotify callbacks."
  (maphash
   (lambda (descriptor watch)
     (let* ((directory (nth 0 watch))
            (aspects (nth 1 watch))
            (callback (nth 2 watch))
            (previous (nth 3 watch))
            (current (emacs-cc-inotify-1--snapshot directory)))
       (when (and current callback)
         (dolist (entry current)
           (let* ((name (car entry))
                  (before (assoc name previous))
                  (after (cdr entry)))
             (cond
              ((null before)
               (when (memq 'create aspects)
                 (funcall callback (list descriptor '(create) name)))
               (when (memq 'modify aspects)
                 (funcall callback (list descriptor '(modify) name))))
              ((not (equal (cdr before) after))
               (when (and (memq 'modify aspects)
                          (or (not (equal (car (cdr before)) (car after)))
                              (not (equal (cadr (cdr before)) (cadr after)))))
                 (funcall callback (list descriptor '(modify) name)))
               (when (and (memq 'attrib aspects)
                          (not (equal (car (last (cdr before)))
                                      (car (last after)))))
                 (funcall callback (list descriptor '(attrib) name))))))
         (dolist (entry previous)
           (unless (assoc (car entry) current)
             (when (memq 'delete aspects)
               (funcall callback (list descriptor '(delete) (car entry))))))
         (setcar (nthcdr 3 watch) current)))))
   emacs-cc-inotify-1--watches))
(unless (fboundp 'inotify-add-watch)
  (defun inotify-add-watch (filename aspect callback)
    "Add a watch for FILE-NAME to inotify."
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    (let ((aspects (emacs-cc-inotify-1--aspects aspect)))
      (unless (file-exists-p filename)
        (emacs-cc-inotify-1--fail "Could not add watch for file" "No such file or directory" filename))
      (when (and (memq 'onlydir aspects) (not (file-directory-p filename)))
        (emacs-cc-inotify-1--fail "Could not add watch for file" "Not a directory" filename))
      (let* ((descriptor (cons emacs-cc-inotify-1--next-descriptor 0))
             (snapshot (emacs-cc-inotify-1--snapshot filename)))
        (setq emacs-cc-inotify-1--next-descriptor (1+ emacs-cc-inotify-1--next-descriptor))
        (puthash descriptor (list filename aspects callback snapshot) emacs-cc-inotify-1--watches)
        descriptor))))

(unless (fboundp 'inotify-rm-watch)
  (defun inotify-rm-watch (watch-descriptor)
    "Remove an existing WATCH-DESCRIPTOR."
    (if (gethash watch-descriptor emacs-cc-inotify-1--watches)
        (progn (remhash watch-descriptor emacs-cc-inotify-1--watches) t)
      (emacs-cc-inotify-1--fail "Invalid descriptor " "Invalid argument"))))

(unless (fboundp 'inotify-valid-p)
  (defun inotify-valid-p (watch-descriptor)
    "Check a watch specified by its WATCH-DESCRIPTOR."
    (and (gethash watch-descriptor emacs-cc-inotify-1--watches) t)))

(provide 'emacs-cc-inotify-1)

;; Make the inotify API visible to `filenotify.el` backend selection.
(provide 'inotify)

;; Refresh `filenotify` after this compatibility backend loads late.
(when (and (boundp 'file-notify--library)
           (null file-notify--library)
           (fboundp 'inotify-add-watch))
  (setq file-notify--library 'inotify))
