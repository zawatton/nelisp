;;; ir-cfl-row.el --- Font-lock a small C buffer with preprocessor lines -*- lexical-binding: t; -*-

(require 'cc-mode)

(defvar selfgate-sink)

(defconst selfgate-cfl-text
  (concat
   "#include <stdio.h>\n#include \"local.h\"\n\n"
   "#define LIMIT 100\n#define SQUARE(x) ((x) * (x))\n"
   "#define LONG_MACRO(a, b) \\\n  do { \\\n    a += b; \\\n  } while (0)\n\n"
   "#if defined(FAST) && !defined(SLOW)\n#  define MODE 1\n#elif LIMIT > 10\n#  define MODE 2\n"
   "#else\n#  error \"no mode\"\n#endif\n\n#ifndef EXTRA\n#warning extra off\n#endif\n\n"
   "static int total;\n\n"
   "int add(int a, int b)\n{\n  /* sum */\n  return a + b; // done\n}\n\n"
   "int main(int argc, char **argv)\n{\n  int i;\n  for (i = 0; i < LIMIT; i++) {\n"
   "    total += SQUARE(i);\n    if (total > 1000) break;\n  }\n"
   "#ifdef FAST\n  total += MODE;\n#endif\n  printf(\"%d\\n\", total);\n  return 0;\n}\n"))

(defun selfgate-cfl (iterations)
  "Measure ITERATIONS font-lock passes over a synthetic C buffer."
  (with-temp-buffer
    (insert selfgate-cfl-text)
    (delay-mode-hooks (c-mode))
    (font-lock-mode 1)
    (dotimes (_ iterations)
      (font-lock-flush)
      (font-lock-ensure)
      (setq selfgate-sink (get-text-property (point-min) 'face)))
    (when (> iterations 0)
      (goto-char (point-min))
      (search-forward "#define")
      (unless (get-text-property (match-beginning 0) 'face)
        (error "Preprocessor line was not fontified")))
    (princ "IR-ROW-COMPLETE\n")))
