;;; ir-ssx-row.el --- scan-sexps over JavaScript with syntax properties -*- lexical-binding: t; -*-

(require 'js)

(defvar selfgate-sink)

(defconst selfgate-ssx-text
  (concat
   "// helper\nfunction f(a, b) {\n  var s = \"name of the workspace (e.g. myFolder [SSH] or (Workspace))\";\n"
   "  /* block (comment) */\n  if (a.test(/ab(c|d)+\\/e/) && b) { return g(s, [1, 2, {k: (3)}]); }\n"
   "  return `tpl ${a} (x)` + h(a, 'q(', \"r)\");\n}\n"
   "var o = {p: [1, (2), 3], q: function (x) { return (x + 1) * (x - 1); }};\n"
   "call(one, two(three(four)), \"five (\", /six)/);\n"))

(defun selfgate-ssx (iterations)
  "Measure ITERATIONS rounds of `scan-sexps' from every open bracket."
  (with-temp-buffer
    (insert selfgate-ssx-text)
    (delay-mode-hooks (js-mode))
    (syntax-propertize (point-max))
    (let ((starts nil) (sum 0))
      (goto-char (point-min))
      (while (re-search-forward "[([{]" nil t)
        (when (memq (char-syntax (char-before)) '(?\())
          (push (1- (point)) starts)))
      (dotimes (_ iterations)
        (dolist (p starts)
          (setq selfgate-sink (condition-case nil (scan-sexps p 1) (error nil)))))
      (dolist (p starts)
        (setq sum (+ sum (or (condition-case nil (scan-sexps p 1) (error nil)) 0))))
      (unless (> sum 0) (error "scan-sexps found nothing"))
      (princ "IR-ROW-COMPLETE\n"))))
