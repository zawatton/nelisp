;;; par-type1-newline.el --- Direct and interactive newline -*- lexical-binding: t; -*-

(defun par-type1-newline-case (name text position thunk)
  (with-temp-buffer
    (buffer-enable-undo)
    (insert text)
    (goto-char position)
    (setq buffer-undo-list nil)
    (let ((result (condition-case err
                      (funcall thunk)
                    (error (car err)))))
      (prin1 (list name result (buffer-substring-no-properties (point-min) (point-max))
                   (point) (get-text-property position 'hard)
                   (get-text-property position 'face)
                   (car-safe buffer-undo-list)))
      (terpri))))

(par-type1-newline-case 'end "abc" 4 (lambda () (newline 1)))
(par-type1-newline-case 'middle "abc" 2 (lambda () (newline 1)))
(par-type1-newline-case 'repeat "" 1 (lambda () (newline 2)))
(par-type1-newline-case 'hard "" 1 (lambda () (let ((use-hard-newlines t)) (newline 1))))
(par-type1-newline-case 'margin "  " 3 (lambda () (let ((left-margin 2)) (newline 1))))
(par-type1-newline-case 'margin-property "ab" 3
                        (lambda () (put-text-property 1 3 'left-margin 2) (newline 1)))
(par-type1-newline-case 'sticky "abc" 4
                        (lambda () (put-text-property 1 4 'face 'bold) (newline 1)))
(par-type1-newline-case 'read-only "" 1 (lambda () (let ((buffer-read-only t)) (newline 1))))
(par-type1-newline-case 'narrowed "abc" 3
                        (lambda () (narrow-to-region 2 3) (newline 1)))
(par-type1-newline-case
 'direct-user-post-hook "abc" 4
 (lambda ()
   (let ((post-self-insert-hook (list (lambda () (insert "user")))))
     (newline 1))))
(par-type1-newline-case
 'interactive-user-post-hook "abc" 4
 (lambda ()
   (let ((post-self-insert-hook (list (lambda () (insert "user")))))
     (newline 1 t))))
(with-temp-buffer
  (string-match "\\(a\\)b" "ab")
  (newline 1)
  (prin1 (list 'match-data (match-data t)))
  (terpri))
(par-type1-newline-case
 'rebound-margin "" 1
 (lambda ()
   (let ((original (symbol-function 'move-to-left-margin)))
     (unwind-protect
         (progn
           (fset 'move-to-left-margin (lambda (&rest _) (insert "margin")))
           (newline 1))
       (fset 'move-to-left-margin original)))))
(par-type1-newline-case
 'following-margin "ab" 2
 (lambda () (put-text-property 2 3 'left-margin 3) (newline 1)))
(par-type1-newline-case
 'rebound-looking-at "" 1
 (lambda ()
   (let ((saved (symbol-function 'looking-at)) (calls 0))
     (unwind-protect
         (progn
           (fset 'looking-at (lambda (regexp &optional inhibit)
                               (setq calls (1+ calls))
                               (funcall saved regexp inhibit)))
           (newline 1)
           calls)
       (fset 'looking-at saved)))))
(par-type1-newline-case
 'rebound-current-margin "" 1
 (lambda ()
   (let ((saved (symbol-function 'current-left-margin)))
     (unwind-protect
         (progn
           (fset 'current-left-margin (lambda () 2))
           (newline 1))
       (fset 'current-left-margin saved)))))
(par-type1-newline-case
 'after-hook-final-column "" 1
 (lambda ()
   (let ((after-change-functions
          (list (lambda (_beg end _old)
                  (goto-char end)
                  (insert "q")))))
     (newline 1))))
(par-type1-newline-case
 'rebound-margin-property-provider "abc" 4
 (lambda ()
   (let ((saved (symbol-function 'get-text-property)) (calls 0))
     (unwind-protect
         (progn
           (fset 'get-text-property
                 (lambda (position property &optional object)
                   (if (eq property 'left-margin)
                       (progn (setq calls (1+ calls)) 2)
                     (funcall saved position property object))))
           (newline 1)
           calls)
       (fset 'get-text-property saved)))))

(prin1
 (list 'indent-load-bookkeeping
       (not (null (seq-some (lambda (entry)
                              (and (stringp (car entry))
                                   (string-match-p "indent" (car entry))))
                            after-load-alist)))
       (not (null (member "emacs-edit--capture-newline-margin-functions"
                          (mapcar #'symbol-name
                                  (seq-filter #'symbolp after-load-functions)))))))
(terpri)
