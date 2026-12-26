(visit ("a" "a" "a" "$R/a" fundamental-mode nil nil "one
" nil t))
(same-buffer t)
(get-file (t t))
(lockfile (t "$R/.#a" "USER@HOST.PID" (".#a" "a")))
(saved (nil nil nil))
(files (("a" . "one
two
")))
(files2 (("a" . "one
two
three
")))
(no-change-save (("a" . "one
two
three
")))
((versions never) ("a" "b"))
((versions t) ("a" "b"))
((versions nil) ("a" "b"))
(backup-dir (file-missing "Opening directory" "No such file or directory" "$R/bk"))
(backup-names (wrong-type-argument stringp ("$R/b~")))
(numbered "b.~1~")
(no-backup ("d"))
(mode-kept (416 nil))
(noexist ("" nil "new"))
(noexist-file t)
(nodir ("x" "x"))
(dir-visit (dired-mode dired-mode))
(uniquify ("f<D>" "f<sub>"))
(readonly (t "r"))
(readonly-cmd t)
(literally (fundamental-mode nil))
(alternate "b")
(write-file ("wf" "wf" nil))
(set-visited ("sv" t "sv"))
(revert ("r1" nil 1))
(modtime (t nil t))
(autosave-basic ("#a#" t t))
(autosave-after-save nil)
(autosave-config (t 30 300 nil))
(locks (t "USER@HOST.PID" nil))
(lock-buffer (nil))
(lock-nil nil)
(save-some (nil t))
(kill-unmodified t)
(hooks (before wcf after))
(find-hook (ffh nff ffh))
(require-final "x
")
