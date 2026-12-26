;;; par-cxpkg2-minibuffer-history.el --- active history value -*- lexical-binding: t; -*-
(let ((file-name-history '("x" "y" "z")))
  (prin1
   (catch 'par-cxpkg2-done
     (minibuffer-with-setup-hook
         (lambda ()
           (throw 'par-cxpkg2-done
                  (list minibuffer-history-variable
                        (minibuffer-history-value))))
       (let ((executing-kbd-macro t))
         (completing-read "Prompt: " #'completion-file-name-table
                          nil nil nil 'file-name-history)))))
  (terpri))
