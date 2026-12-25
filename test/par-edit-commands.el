;;; par-edit-commands.el --- Typing commands and bracket classes -*- lexical-binding: t; -*-

(defun pec-out (&rest x) (let ((print-escape-newlines t) (print-escape-control-characters t)) (prin1 x)) (terpri))
(defun pec-text () (subst-char-in-string ?\n ?| (buffer-substring-no-properties (point-min) (point-max))))

;; regex-emacs.c re_wctype_parse: "[:" without a later ":]" is a plain `['.
(dolist (re '("[[:?]" "[a[:?;]" "[[:alpha]" "[[:foo:]]" "[[:alpha:]x]"
              "[ \t\n[:?;{=*/%&|,<>!@+-]" "[[:]" "[[:a]"))
  (pec-out 'regexp re (condition-case e (list (string-match re "?") (string-match re "[")
                                              (string-match re ":") (string-match re "a"))
                        (error e))))

;; RET indents through `electric-indent-mode' (post-self-insert-hook).
(dolist (mode '(emacs-lisp-mode c-mode))
  (with-temp-buffer
    (funcall mode)
    (insert (if (eq mode 'c-mode) "int main() {" "(defun f ()"))
    (let ((last-command-event ?\r)) (call-interactively #'newline))
    (insert "x")
    (pec-out 'electric mode (pec-text))))

;; Auto Fill runs from self-insert for a space and for a newline.
(with-temp-buffer
  (auto-fill-mode 1)
  (setq fill-column 8)
  (insert "alpha beta gamma")
  (newline)
  (pec-out 'auto-fill-newline (pec-text)))
(with-temp-buffer
  (auto-fill-mode 1)
  (setq fill-column 8)
  (insert "alpha beta")
  (let ((last-command-event ?\s)) (self-insert-command 1))
  (pec-out 'auto-fill-space (pec-text)))

;; insert-and-inherit and indentation inherit sticky properties.
(with-temp-buffer
  (insert "abcdef")
  (put-text-property 2 5 'tag 'yes)
  (goto-char 3)
  (insert-and-inherit "XY")
  (pec-out 'inherit (get-text-property 3 'tag) (text-properties-at 4)
           (next-single-property-change 2 'tag nil (point-max))))
(with-temp-buffer
  (emacs-lisp-mode)
  (insert (propertize "(progn" 'tagx 'yes))
  (let ((last-command-event ?\r)) (call-interactively #'newline))
  (pec-out 'indent-inherit (pec-text) (get-text-property (1- (point)) 'tagx)))

;; transpose-regions moves markers with their text unless LEAVE-MARKERS.
(dolist (leave '(nil t))
  (with-temp-buffer
    (insert "ab CD efGHI jk")
    (goto-char 2)
    (let ((ms (mapcar #'copy-marker '(2 5 9 14))))
      (transpose-regions 1 3 7 12 leave)
      (pec-out 'transpose leave (pec-text) (point) (mapcar #'marker-position ms)))))
