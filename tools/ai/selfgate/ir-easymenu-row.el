;;; ir-easymenu-row.el --- Easy Menu construction workload -*- lexical-binding: t; -*-

(defun selfgate-emc (n)
  "Build a five-item menu with a submenu from a fixed specification."
  (require 'easymenu)
  (let* ((step (byte-compile
                '(lambda ()
                   (easy-menu-create-menu
                    "PM" '(["A" ignore t] ["B" ignore t] ["C" ignore t]
                           ("Sub" ["D" ignore t] ["E" ignore t]))))))
         (menu (funcall step)))
    (unless (equal menu '(keymap "PM"
                         (A menu-item "A" ignore)
                         (B menu-item "B" ignore)
                         (C menu-item "C" ignore)
                         (Sub menu-item "Sub" (keymap "Sub"
                                              (D menu-item "D" ignore)
                                              (E menu-item "E" ignore)))))
      (error "Unexpected easy-menu keymap"))
    (dotimes (_ n)
      (setq selfgate-sink (funcall step)))))
