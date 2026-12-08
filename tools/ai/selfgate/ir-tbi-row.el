;;; -*- lexical-binding: t; -*-

(defun selfgate-tbi (n)
  "Copy the public File menu's find-file item into a toolbar map."
  (require 'tool-bar)
  (let ((pm-tb (make-sparse-keymap))
        (step (byte-compile
               (lambda (map)
                 (tool-bar-local-item-from-menu 'find-file "new" map global-map)))))
    (unless (byte-code-function-p step)
      (error "Expected bytecode toolbar benchmark step"))
    (funcall step pm-tb)
    (dotimes (_ n) (funcall step pm-tb))
    (let ((item (assq 'new-file (cdr pm-tb))))
      (unless (and (eq (nth 1 item) 'menu-item)
                   (eq (nth 3 item) 'find-file)
                   (plist-get (nthcdr 4 item) :image))
        (error "Missing find-file toolbar item: %S" item)))))
