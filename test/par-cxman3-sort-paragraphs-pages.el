;;; -*- lexical-binding: t; -*-
(let ((paragraphs (with-temp-buffer
                    (insert "zebra\n\nalpha\n")
                    (sort-paragraphs nil (point-min) (point-max))
                    (buffer-string)))
      (pages (with-temp-buffer
               (insert "zebra\falpha")
               (sort-pages nil (point-min) (point-max))
               (buffer-string)))
      (empty-paragraphs (with-temp-buffer (sort-paragraphs nil 1 1)))
      (empty-pages (with-temp-buffer (sort-pages nil 1 1))))
  (prin1 (list paragraphs pages empty-paragraphs empty-pages
               (condition-case e (sort-paragraphs nil nil 2) (error (cons 'error e)))
               (condition-case e (sort-pages nil nil 2) (error (cons 'error e))))
  (terpri)))
