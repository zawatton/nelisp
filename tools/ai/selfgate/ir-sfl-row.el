;;; ir-sfl-row.el --- Font-lock a small shell script with here-documents and quoting -*- lexical-binding: t; -*-

(require 'sh-script)

(defvar selfgate-sink)

(defconst selfgate-sfl-text
  (concat
   "#!/bin/bash\n# build helper\nset -eu\n\nNAME=${1:-demo}\nCOUNT=$((2 + 3))\nLIST=(a b \"c d\")\n\n"
   "usage() {\n  echo \"usage: $0 [name]\" >&2\n  exit 1\n}\n\n"
   "for f in \"${LIST[@]}\"; do\n  if [ -n \"$f\" ] && [[ $f != x* ]]; then\n    echo \"item: $f\" | sed 's/i/I/g'\n  fi\ndone\n\n"
   "cat <<EOF\nName: $NAME\nCount: $COUNT `date +%Y`\nEOF\n\n"
   "cat <<'RAW'\nno $expansion here 'quotes'\nRAW\n\n"
   "case \"$NAME\" in\n  demo|test) echo \"$(basename \"$PWD\")\" ;;\n  *) usage ;;\nesac\n\n"
   "while read -r line; do\n  printf '%s\\n' \"$line\"\ndone < <(ls -1)\n"
   "[ -d \"$HOME\" ] && cd \"$HOME\" || exit 2\n"))

(defun selfgate-sfl (iterations)
  "Measure ITERATIONS font-lock passes over a synthetic shell buffer."
  (with-temp-buffer
    (insert selfgate-sfl-text)
    (delay-mode-hooks (sh-mode))
    (font-lock-mode 1)
    (dotimes (_ iterations)
      (font-lock-flush)
      (font-lock-ensure)
      (setq selfgate-sink (get-text-property (point-min) 'face)))
    (when (> iterations 0)
      (goto-char (point-min))
      (search-forward "usage()")
      (unless (get-text-property (match-beginning 0) 'face)
        (error "Shell function name was not fontified")))
    (princ "IR-ROW-COMPLETE\n")))
