;;; -*- lexical-binding: t; -*-\n
(load-file (expand-file-name "../tools/ai/command-sweep.el"
                             (file-name-directory load-file-name)))
(cxcmd2-run "benchmark")
