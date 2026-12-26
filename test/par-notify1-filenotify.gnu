library: (inotify file-notify-handle-event)
watch-file: (((changed "ROOT/w") (attribute-changed "ROOT/w") (deleted "ROOT/w") (stopped "ROOT/w")) nil)
watch-dir: (((created "x") (changed "x") (renamed "x" "y") (deleted "y") (stopped "dir")) nil)
watch-missing: (ERR file-notify-error ("Directory does not exist" "ROOT/no"))
auto-revert-mode: (t t)
auto-revert: (t "v2
" (t nil t))
auto-revert-modified: "v2
mine
"
auto-revert-off: (nil nil)
tail-mode: (t t)
tail: (t "one
two
" (nil t))
global-mode: t
global: (t "g2
")
global-new-buffer: (t "h2
")
global-off: nil
dired-mode: (t t)
dired-add: (t t)
dired-delete: (t nil)
