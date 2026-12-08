;;; par-easymenu-create.el --- GNU menu construction parity -*- lexical-binding: t; -*-

(require 'easymenu)

(prin1 (list :constructor-bytecode
             (byte-code-function-p (symbol-function 'easy-menu-create-menu))))
(terpri)

(let ((spec '(["P Run" ignore :active par-enabled :help "Run it"]
              ["P Hide" ignore :visible nil]
              ("P Tools" :visible par-show :enable par-enabled :help "Tools"
               ["P Edit" ignore :enable nil])
              ["P Run" keyboard-quit :visible par-show])))
  (prin1 (list :structure (easy-menu-create-menu "Parity" spec)))
  (terpri))

(let* ((items '(["P Raw" ignore t]))
       (input nil)
       (menu (easy-menu-create-menu
              "Filtered"
              (append (list :filter (lambda (raw)
                                      (setq input raw)
                                      '(["P Added" ignore t]))
                            :visible 'par-show :active nil :help "Filtered help")
                      items)))
       (props (get menu 'menu-prop))
       (raw (symbol-function menu))
       (result (funcall (plist-get props :filter) raw)))
  (prin1 (list :filter (eq raw items) (eq raw input) result
               (plist-get props :visible) (plist-get props :enable)
               (plist-get props :help)))
  (terpri))

(prin1 (list :invisible (easy-menu-create-menu "Invisible"
                                               '(:visible nil ["P Gone" ignore t]))))
(terpri)

(let* ((spec '(["P Same" ignore t]
               ("P Nested" ["P Child" ignore t])
               ["P Same" keyboard-quit :help "Duplicate label"]))
       (first (easy-menu-create-menu "Cache" spec))
       (second (easy-menu-create-menu "Cache" (copy-tree spec t))))
  (prin1 (list :cache (byte-code-function-p (symbol-function 'easy-menu-convert-item))
               (eq first second)
               (eq (nth 2 first) (nth 2 second))
               (eq (nth 3 first) (nth 3 second))
               (equal (nth 4 first) (nth 4 second))
               (car (nth 4 first))))
  (terpri))
