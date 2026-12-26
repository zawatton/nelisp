;;; par-cxkeys1-menu-prompt.el --- Easy-menu prompt shape -*- lexical-binding: t; -*-

(require 'easymenu)
(when (and (boundp 'easy-menu-converted-items-table)
           (hash-table-p easy-menu-converted-items-table))
  (clrhash easy-menu-converted-items-table))
(let ((menu (easy-menu-create-menu "Sample" (list ["Go" ignore :help "Help text"] "---" "---" ["Toggle" ignore :style toggle :selected t :help "Toggle help"])))
      (entries nil))
  (map-keymap (lambda (event binding)
                (push (cons (if (let ((label (cond ((stringp binding) binding)
                                                   ((and (consp binding) (stringp (car binding)))
                                                    (car binding)))))
                            (and label (string-match-p "^-+$" label)))
                                "<menu-separator>"
                              (if (symbolp event) (symbol-name event)
                                (prin1-to-string event)))
                            (prin1-to-string binding))
                      entries))
              menu)
  (princ (format "prompt=%S entries=%S\\n"
                 (keymap-prompt menu)
                 (sort entries (lambda (a b) (string< (car a) (car b)))))))
