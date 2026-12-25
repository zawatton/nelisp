;;; par-syntax-backward-comment.el --- Backward comment scan parity -*- lexical-binding: t; -*-

(defun ppss1-comment-result (position count &optional lookup)
  (let ((parse-sexp-lookup-properties lookup))
    (goto-char position)
    (list (forward-comment count) (point))))

(defun ppss1-comment-case (name input entries positions)
  (with-temp-buffer
    (set-syntax-table (copy-syntax-table))
    (dolist (item entries)
      (modify-syntax-entry (car item) (cdr item)))
    (insert input)
    (prin1 (cons name (mapcar (lambda (pos)
                              (ppss1-comment-result pos -1))
                            positions)))
    (terpri)))

(ppss1-comment-case 'line-comments "x #one #two\n\n #three\n  y"
                   '((?# . "<") (?\n . ">")) '(12 13 14 21 23 24))
(ppss1-comment-case 'quoted-delimiters "x \\#quoted\n #real\n x\\ "
                   '((?# . "<") (?\n . ">") (?\\ . "\\")) '(12 18 21))
(ppss1-comment-case 'quote-ambiguity "x \"#in string\" #real \"\n "
                   '((?# . "<") (?\n . ">") (?\" . "\"")) '(14 22 23))
(ppss1-comment-case 'nested-comment "x {a {b} c}  y"
                   '((?{ . "< n") (?} . "> n")) '(9 12 14 15))
(ppss1-comment-case 'paired-styles "x /*a /*b*/ c*/ /+d+/  y"
                   '((?/ . ". 14cn") (?* . ". 23") (?+ . ". 23b"))
                   '(13 16 22 24))
(ppss1-comment-case 'fence "x ~a \\~ b~  y"
                   '((?~ . "!") (?\\ . "\\")) '(11 13 14))
(ppss1-comment-case 'character-quote "x ^#quoted\n #real\n "
                   '((?# . "<") (?\n . ">") (?^ . "/")) '(12 18 19))
(with-temp-buffer
  (insert "X comment Y")
  (put-text-property 1 2 'syntax-table (string-to-syntax "<"))
  (put-text-property 11 12 'syntax-table (string-to-syntax ">"))
  (prin1 (list 'syntax-properties
               (ppss1-comment-result (point-max) -1)
               (ppss1-comment-result (point-max) -1 t)
               (ppss1-comment-result (point-min) 1 t)))
  (terpri))

(with-temp-buffer
  (let ((parse-sexp-lookup-properties t))
    (insert "Outside.  X first Y  X second Y  next")
    (put-text-property 11 12 'syntax-table (string-to-syntax "<"))
    (put-text-property 19 20 'syntax-table (string-to-syntax ">"))
    (put-text-property 22 23 'syntax-table (string-to-syntax "<"))
    (put-text-property 31 32 'syntax-table (string-to-syntax ">"))
    (narrow-to-region 11 34)
    (prin1 (list 'successive-comments
                 (ppss1-comment-result 34 -2 t)
                 (progn
                   (remove-text-properties 11 12 '(syntax-table nil))
                   (ppss1-comment-result 34 -2 t))))
    (terpri)))

(defun ppss1-edit-states ()
  (mapcar (lambda (pos)
            (let ((state (syntax-ppss pos)))
              (list (nth 0 state) (nth 3 state) (nth 4 state) (nth 8 state))))
          '(5 9 13 16)))

(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(a x y z) ;note\n")
  (let ((before (ppss1-edit-states)))
    (goto-char 4)
    (delete-char 1)
    (insert "\"")
    (let ((opened (ppss1-edit-states)))
      (goto-char 8)
      (delete-char 1)
      (insert "\"")
      (prin1 (list 'edited-parser-state before opened (ppss1-edit-states)))
      (terpri))))

(with-temp-buffer
  (emacs-lisp-mode)
  (let ((parse-sexp-ignore-comments t))
    (insert "(alpha) ;unfinished")
    (prin1 (list 'unterminated-backward
                 (scan-sexps (point-max) -1)
                 (scan-lists (point-max) -1 0)))
    (terpri)))
