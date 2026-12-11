;;; ir-acp-row.el --- Command completion with a composed predicate -*- lexical-binding: t; -*-

(defvar selfgate-sink)

(defun selfgate-acp (iterations)
  (let ((completion-ignore-case nil)
        (completion-regexp-list nil)
        (step (byte-compile
               (lambda ()
                 (all-completions
                  "" obarray
                  (lambda (symbol)
                    (and (commandp symbol)
                         (command-completion-default-include-p
                          symbol (current-buffer)))))))))
    (unless (byte-code-function-p step)
      (error "Expected a byte-compiled completion step"))
    (dotimes (_ iterations)
      (setq selfgate-sink (funcall step)))
    (when (and (> iterations 0) (not (member "forward-word" selfgate-sink)))
      (error "Missing public command from completion results"))
    (princ "IR-ROW-COMPLETE\n")))
