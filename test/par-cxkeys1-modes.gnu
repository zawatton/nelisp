require emacs-lisp-mode error=(file-missing "Cannot open load file" "No such file or directory" "emacs-lisp-mode")
require json-mode error=(file-missing "Cannot open load file" "No such file or directory" "json-mode")
mode fundamental-mode major=fundamental-mode hook-ran=nil locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode text-mode major=text-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=text-mode-abbrev-table font-lock=nil
  local-map-count=2
  indent="alpha(beta, gamma)
delta
"
mode prog-mode major=prog-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=prog-mode-abbrev-table font-lock=nil
  local-map-count=1
  indent="alpha(beta, gamma)
delta
"
mode emacs-lisp-mode major=emacs-lisp-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . ";") (comment-end . "") (comment-use-syntax . t) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 62)) abbrev=emacs-lisp-mode-abbrev-table font-lock=((lisp-el-font-lock-keywords lisp-el-font-lock-keywords-1 lisp-el-font-lock-keywords-2 elisp-semantic-font-lock-keywords) nil nil nil nil (font-lock-mark-block-function . mark-defun) (font-lock-extra-managed-props mouse-face cursor-sensor-functions help-echo) (font-lock-syntactic-face-function . lisp-font-lock-syntactic-face-function))
  local-map-count=6
  indent="alpha(beta, gamma)
delta
"
mode lisp-interaction-mode major=lisp-interaction-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . ";") (comment-end . "") (comment-use-syntax . t) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 62)) abbrev=emacs-lisp-mode-abbrev-table font-lock=((lisp-el-font-lock-keywords lisp-el-font-lock-keywords-1 lisp-el-font-lock-keywords-2 elisp-semantic-font-lock-keywords) nil nil nil nil (font-lock-mark-block-function . mark-defun) (font-lock-extra-managed-props mouse-face cursor-sensor-functions help-echo) (font-lock-syntactic-face-function . lisp-font-lock-syntactic-face-function))
  local-map-count=7
  indent="alpha(beta, gamma)
delta
"
mode c-mode major=c-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "/* ") (comment-end . " */") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=c-mode-abbrev-table font-lock=((c-font-lock-keywords c-font-lock-keywords-1 c-font-lock-keywords-2 c-font-lock-keywords-3) nil nil ((95 . "w") (36 . "w")) c-beginning-of-syntax (font-lock-mark-block-function . c-mark-function))
  local-map-count=18
  indent="alpha(beta, gamma)
  delta
"
mode python-mode major=python-mode hook-ran=t locals=((indent-tabs-mode) (tab-width . 8) (fill-column . 70) (comment-start . "# ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=python-mode-abbrev-table font-lock=((python-font-lock-keywords-level-1 python-font-lock-keywords-level-1 python-font-lock-keywords-level-2 python-font-lock-keywords-maximum-decoration) nil nil nil nil (font-lock-syntactic-face-function . python-font-lock-syntactic-face-function))
  local-map-count=7
  indent="alpha(beta, gamma)
delta
"
mode org-mode major=org-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "# ") (comment-end . "") (comment-use-syntax) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=org-mode-abbrev-table font-lock=(org-font-lock-keywords t nil nil backward-paragraph)
  local-map-count=43
  indent="alpha(beta, gamma)
delta
"
mode calc-mode major=calc-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  local-map-count=51
  indent="alpha(beta, gamma)
delta
"
mode change-log-mode major=change-log-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 74) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=change-log-mode-abbrev-table font-lock=(change-log-font-lock-keywords t nil nil backward-paragraph)
  local-map-count=4
  indent="	alpha(beta, gamma)
	delta
"
mode compilation-mode major=compilation-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=(compilation-mode-font-lock-keywords t)
  local-map-count=33
  indent="alpha(beta, gamma)
delta
"
mode diff-mode major=diff-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=diff-mode-abbrev-table font-lock=(diff-font-lock-keywords t nil nil nil (font-lock-multiline))
  local-map-count=4
  indent="alpha(beta, gamma)
delta
"
mode dired-mode major=dired-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=(dired-font-lock-keywords t nil nil beginning-of-line)
  local-map-count=92
  indent="alpha(beta, gamma)
delta
"
mode help-mode major=help-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 62)) abbrev=help-mode-abbrev-table font-lock=nil
  local-map-count=36
  indent="alpha(beta, gamma)
delta
"
mode ielm major=inferior-emacs-lisp-mode hook-ran=nil locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . ";") (comment-end . "") (comment-use-syntax . t) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 62)) abbrev=inferior-emacs-lisp-mode-abbrev-table font-lock=(ielm-font-lock-keywords nil nil ((58 . "w") (45 . "w") (42 . "w")))
  local-map-count=18
  indent="alpha(beta, gamma)
delta
"
mode emacs-lisp-compilation-mode major=emacs-lisp-compilation-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=emacs-lisp-compilation-mode-abbrev-table font-lock=(compilation-mode-font-lock-keywords t)
  local-map-count=34
  indent="alpha(beta, gamma)
delta
"
mode eshell-mode major=eshell-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 62)) abbrev=eshell-mode-abbrev-table font-lock=nil
  local-map-count=3
  indent="alpha(beta, gamma)
delta
"
mode shell-mode major=shell-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=shell-mode-abbrev-table font-lock=(shell-font-lock-keywords t)
  local-map-count=16
  indent="alpha(beta, gamma)
delta
"
mode term-mode major=term-mode hook-ran=t locals=((indent-tabs-mode) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=term-mode-abbrev-table font-lock=(nil t)
  local-map-count=5
  indent="alpha(beta, gamma)
delta
"
mode so-long-mode major=so-long-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=so-long-mode-abbrev-table font-lock=nil
  local-map-count=2
  indent="alpha(beta, gamma)
delta
"
mode json-mode unavailable
mode tab-line-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode compilation-minor-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode diff-minor-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode rectangle-mark-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode log-edit-mode major=log-edit-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=log-edit-mode-abbrev-table font-lock=(log-edit-font-lock-keywords t)
  local-map-count=5
  indent="alpha(beta, gamma)
delta
"
mode log-view-mode major=log-view-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=log-view-mode-abbrev-table font-lock=(log-view-font-lock-keywords t nil nil nil)
  local-map-count=42
  indent="alpha(beta, gamma)
delta
"
mode vc-dir-mode error=(void-variable use-vc-backend)
mode vc-git-log-view-mode major=vc-git-log-view-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-git-log-view-mode-abbrev-table font-lock=(log-view-font-lock-keywords t nil nil nil)
  local-map-count=42
  indent="alpha(beta, gamma)
delta
"
mode vc-hg-log-view-mode major=vc-hg-log-view-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 2) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-hg-log-view-mode-abbrev-table font-lock=(log-view-font-lock-keywords t nil nil nil)
  local-map-count=42
  indent="alpha(beta, gamma)
delta
"
derived abbrev=par-cxkeys1-derived-mode-abbrev-table
