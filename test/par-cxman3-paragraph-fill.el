;;; -*- lexical-binding: t; -*-
(let ((as-paragraph (with-temp-buffer
                       (setq-local fill-column 8)
                       (insert "alpha beta gamma")
                       (fill-region-as-paragraph (point-min) (point-max))
                       (buffer-string)))
      (individual (with-temp-buffer
                    (setq-local fill-column 8)
                    (insert "alpha beta\n\ngamma delta")
                    (fill-individual-paragraphs (point-min) (point-max))
                    (buffer-string)))
      (unfilled (with-temp-buffer
                  (insert "alpha\nbeta")
                  (goto-char (point-min))
                  (unfill-paragraph 1)
                  (buffer-string)))
      (empty-fill (with-temp-buffer (fill-region-as-paragraph 1 1)))
      (empty-individual (with-temp-buffer (fill-individual-paragraphs 1 1)))
      (empty-unfill (with-temp-buffer (unfill-paragraph nil))))
  (prin1 (list as-paragraph individual unfilled empty-fill empty-individual empty-unfill
               (condition-case e (fill-region-as-paragraph nil 2) (error (cons 'error e)))
               (condition-case e (fill-individual-paragraphs nil 2) (error (cons 'error e)))
               (condition-case e (unfill-paragraph "bad") (error (cons 'error e)))))
  (terpri))
