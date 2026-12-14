;;; par-font-lock-text-scan.el --- Syntax fontification of plain text -*- lexical-binding: t; -*-

(require 'text-mode)
(require 'font-lock)

(defun par-font-lock-text-scan--faces ()
  (let ((pos (point-min))
        runs)
    (while (< pos (point-max))
      (let ((end (next-single-property-change pos 'face nil (point-max))))
        (push (list pos end (get-text-property pos 'face)) runs)
        (setq pos end)))
    (nreverse runs)))

(with-temp-buffer
  (insert "日本語「文字列」\n次の行\n")
  (text-mode)
  (set-syntax-table (copy-syntax-table (syntax-table)))
  (setq-local font-lock-defaults '(nil))
  (font-lock-set-defaults)
  (jit-lock-register #'font-lock-fontify-region)
  (jit-lock-fontify-now (point-min) 8)
  (jit-lock-fontify-now 8 (point-max))
  (prin1 (list 'plain (par-font-lock-text-scan--faces)))
  (terpri)
  (modify-syntax-entry ?「 "|")
  (modify-syntax-entry ?」 "|")
  (syntax-ppss-flush-cache (point-min))
  (jit-lock-refontify)
  (jit-lock-fontify-now (point-min) (point-max))
  (prin1 (list 'table-edit (par-font-lock-text-scan--faces)))
  (terpri))

(with-temp-buffer
  (insert "plain\n%引用%\nplain\n")
  (text-mode)
  (setq-local font-lock-defaults '(nil))
  (setq-local parse-sexp-lookup-properties t)
  (put-text-property 7 8 'syntax-table (string-to-syntax "\""))
  (put-text-property 10 11 'syntax-table (string-to-syntax "\""))
  (font-lock-ensure)
  (prin1 (list 'syntax-property (par-font-lock-text-scan--faces)))
  (terpri))

(with-temp-buffer
  (insert "plain\n")
  (text-mode)
  (let ((custom (lambda (start end &optional _loudly)
                  (put-text-property start end 'face 'bold))))
    (let ((font-lock-fontify-syntactically-function custom))
      (font-lock-fontify-syntactically-region 1 3))
    (unwind-protect
        (progn
          (advice-add 'font-lock-default-fontify-syntactically :override custom)
          (font-lock-fontify-syntactically-region 3 5))
      (advice-remove 'font-lock-default-fontify-syntactically custom))
    (let ((default (default-value 'font-lock-fontify-syntactically-function)))
      (unwind-protect
          (progn
            (set-default 'font-lock-fontify-syntactically-function custom)
            (font-lock-fontify-syntactically-region 5 6))
        (set-default 'font-lock-fontify-syntactically-function default))))
  (prin1 (list 'custom-fontifier (par-font-lock-text-scan--faces)))
  (terpri))
