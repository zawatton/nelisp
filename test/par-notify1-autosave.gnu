defaults: (t 300 30 nil 5 nil t nil)
batch-default: (nil nil)
fresh: (nil nil nil "#a#" 3)
edit: (t nil)
do-auto-save: (nil ("hook 1" "Auto-saving...done") "v1
two
" autosaved t autosaved 7 420)
again: (nil ("hook 2"))
edit-after: (t t)
no-message: (nil ("hook 3") "v1
two
three
" autosaved)
with-old-message: (("hook 4" "Auto-saving...done") nil)
save: (nil nil nil)
set-auto-saved: (autosaved t nil)
restore-t: autosaved
restore-nil: (nil nil)
restore-autosaved: (autosaved autosaved t)
set-nil: (nil nil)
set-t: (t nil)
current-only: ("#b#")
all: ("#b#" "#c#")
list-file: ("a" "#a#" "b" "#b#" "c" "#c#")
shrunk: (nil ("hook 8") -1 nil)
shrunk-again: (nil ("hook 9") -1)
erase: (0 "e")
indirect: (nil t)
non-file: (t autosaved)
visited-mode: (t t)
visited-save: (t "v1
two
three
4
")
visited-off: (nil nil)
recover-session-none: (ERR error ("You set ‘auto-save-list-file-prefix’ to disable making session files"))
recover-file-ready: ("r1
unsaved
" "r1
")
recover-session: (dired-mode ".saves-*" t)
recover-session-finish: ("r1
unsaved
" autosaved)
