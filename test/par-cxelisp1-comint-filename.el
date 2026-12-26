;;; -*- lexical-binding: t; -*-
(require 'comint)

(defconst par-cxelisp1-comint-filenames
  '("plain-name" "" "with space" "single'quote" "double\"quote"
    "$PARCXVALUE" "${PARCXVALUE}" "missing-$PARCXMISSING"
    "λ file" (unibyte-string ?u ?$ ?P ?A ?R ?C ?X ?V ?A ?L ?U ?E)))

(let ((process-environment (cons "PARCXVALUE=value" process-environment))
      (comint-file-name-quote-list '(32 39 34 92)))
  (dolist (input par-cxelisp1-comint-filenames)
    (condition-case error-data
        (prin1 (list 'comint-filename input
                     (condition-case inner-error
                         (comint--unquote-argument input)
                       (error (list 'error inner-error)))
                     (condition-case inner-error
                         (comint-quote-filename input)
                       (error (list 'error inner-error)))))
      (error (prin1 (list 'comint-filename input 'error error-data))))
    (terpri)))
