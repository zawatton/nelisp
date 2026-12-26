;;; -*- lexical-binding: t; -*-
(prin1 (list (length (charset-priority-list))
             (car (charset-priority-list))
             (car (last (charset-priority-list)))
             (charset-priority-list t)))
(terpri)
