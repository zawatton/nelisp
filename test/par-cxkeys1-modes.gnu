require emacs-lisp-mode error=file-missing
require json-mode error=file-missing
require buff-menu error=error
require mail-mode error=file-missing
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
mode calendar-mode major=calendar-mode hook-ran=t locals=((indent-tabs-mode) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=calendar-mode-abbrev-table font-lock=nil
  local-map-count=62
  indent="alpha(beta, gamma)
delta
"
mode occur-mode major=occur-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=occur-mode-abbrev-table font-lock=nil
  local-map-count=34
  indent="alpha(beta, gamma)
delta
"
mode occur-edit-mode major=occur-edit-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=occur-edit-mode-abbrev-table font-lock=nil
  local-map-count=6
mode occur-edit-mode error=(wrong-type-argument markerp nil)
mode outline-mode major=outline-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=outline-mode-abbrev-table font-lock=(outline-font-lock-keywords t nil nil backward-paragraph)
  local-map-count=6
  indent="alpha(beta, gamma)
delta
"
mode comint-mode major=comint-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=comint-mode-abbrev-table font-lock=(nil t)
  local-map-count=11
  indent="alpha(beta, gamma)
delta
"
mode messages-buffer-mode major=messages-buffer-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=messages-buffer-mode-abbrev-table font-lock=nil
  local-map-count=22
  indent="alpha(beta, gamma)
delta
"
mode process-menu-mode major=process-menu-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=process-menu-mode-abbrev-table font-lock=nil
  local-map-count=34
  indent="alpha(beta, gamma)
delta
"
mode shell-command-mode major=shell-command-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=shell-command-mode-abbrev-table font-lock=(shell-font-lock-keywords t)
  local-map-count=11
  indent="alpha(beta, gamma)
delta
"
mode tabulated-list-mode major=tabulated-list-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=tabulated-list-mode-abbrev-table font-lock=nil
  local-map-count=33
  indent="alpha(beta, gamma)
delta
"
mode xref--xref-buffer-mode major=xref--xref-buffer-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=xref--xref-buffer-mode-abbrev-table font-lock=nil
  local-map-count=33
  indent="alpha(beta, gamma)
delta
"
mode vc-log-mode unavailable
mode Buffer-menu-mode major=Buffer-menu-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=Buffer-menu-mode-abbrev-table font-lock=nil
  local-map-count=64
  indent="alpha(beta, gamma)
delta
"
mode awk-mode major=awk-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "# ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=awk-mode-abbrev-table font-lock=(awk-font-lock-keywords nil nil ((95 . "w")) c-beginning-of-syntax (font-lock-mark-block-function . c-mark-function))
  local-map-count=22
  indent=#("alpha(beta, gamma)
delta
" 18 19 (c-awk-NL-prop 36))
mode java-mode major=java-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "// ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=java-mode-abbrev-table font-lock=((java-font-lock-keywords java-font-lock-keywords-1 java-font-lock-keywords-2 java-font-lock-keywords-3) nil nil ((64 . "w") (95 . "w") (36 . "w")) c-beginning-of-syntax (font-lock-mark-block-function . c-mark-function))
  local-map-count=17
  indent="alpha(beta, gamma)
    delta
"
mode sh-mode major=sh-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "# ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=sh-mode-abbrev-table font-lock=((sh-font-lock-keywords sh-font-lock-keywords-1 sh-font-lock-keywords-2) nil nil ((47 . "w") (126 . "w") (46 . "w") (45 . "w") (95 . "w")) nil (font-lock-syntactic-face-function . sh-font-lock-syntactic-face-function))
  local-map-count=5
  indent="alpha(beta, gamma)
delta
"
mode pike-mode major=pike-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "// ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=pike-mode-abbrev-table font-lock=((pike-font-lock-keywords pike-font-lock-keywords-1 pike-font-lock-keywords-2 pike-font-lock-keywords-3) nil nil ((95 . "w") (36 . "w")) c-beginning-of-syntax (font-lock-mark-block-function . c-mark-function))
  local-map-count=18
  indent="alpha(beta, gamma)
delta
"
mode c++-mode major=c++-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "// ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=c++-mode-abbrev-table font-lock=((c++-font-lock-keywords c++-font-lock-keywords-1 c++-font-lock-keywords-2 c++-font-lock-keywords-3) nil nil ((95 . "w") (36 . "w")) c-beginning-of-syntax (font-lock-mark-block-function . c-mark-function))
  local-map-count=20
  indent="alpha(beta, gamma)
delta
"
mode objc-mode major=objc-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "// ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=objc-mode-abbrev-table font-lock=((objc-font-lock-keywords objc-font-lock-keywords-1 objc-font-lock-keywords-2 objc-font-lock-keywords-3) nil nil ((64 . "w") (95 . "w") (36 . "w")) c-beginning-of-syntax (font-lock-mark-block-function . c-mark-function))
  local-map-count=18
  indent="alpha(beta, gamma)
delta
"
mode idl-mode major=idl-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "// ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=idl-mode-abbrev-table font-lock=((idl-font-lock-keywords idl-font-lock-keywords-1 idl-font-lock-keywords-2 idl-font-lock-keywords-3) nil nil ((95 . "w") (36 . "w")) c-beginning-of-syntax (font-lock-mark-block-function . c-mark-function))
  local-map-count=17
  indent="alpha(beta, gamma)
delta
"
mode visual-line-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode buffer-menu-mode unavailable
mode bash-ts-mode major=bash-ts-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "# ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=bash-ts-mode-abbrev-table font-lock=nil
  local-map-count=1
  indent="alpha(beta, gamma)
delta
"
mode calc-trail-mode major=calc-trail-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=calc-trail-mode-abbrev-table font-lock=nil
  local-map-count=51
  indent="alpha(beta, gamma)
delta
"
mode clean-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode completion-list-mode major=completion-list-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=completion-list-mode-abbrev-table font-lock=nil
  local-map-count=39
  indent="alpha(beta, gamma)
delta
"
mode context-menu-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode edit-abbrevs-mode major=edit-abbrevs-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=edit-abbrevs-mode-abbrev-table font-lock=(edit-abbrevs-mode-font-lock-keywords nil nil ((95 . "w")))
  local-map-count=2
  indent="alpha(beta, gamma)
delta
"
mode elisp-byte-code-mode major=elisp-byte-code-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . ";") (comment-end . "") (comment-use-syntax . t) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 62)) abbrev=elisp-byte-code-mode-abbrev-table font-lock=((lisp-el-font-lock-keywords lisp-el-font-lock-keywords-1 lisp-el-font-lock-keywords-2 elisp-semantic-font-lock-keywords) nil nil nil nil (font-lock-mark-block-function . mark-defun) (font-lock-extra-managed-props mouse-face cursor-sensor-functions help-echo) (font-lock-syntactic-face-function . lisp-font-lock-syntactic-face-function))
  local-map-count=6
  indent="alpha(beta, gamma)
delta
"
mode eshell-arg-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode eshell-command-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode eshell-proc-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode find-function-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode inferior-emacs-lisp-mode major=inferior-emacs-lisp-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . ";") (comment-end . "") (comment-use-syntax . t) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 62)) abbrev=inferior-emacs-lisp-mode-abbrev-table font-lock=(ielm-font-lock-keywords nil nil ((58 . "w") (45 . "w") (42 . "w")))
  local-map-count=18
  indent="alpha(beta, gamma)
delta
"
mode inferior-python-mode error=(void-variable python-shell--interpreter)
mode lisp-data-mode major=lisp-data-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . ";") (comment-end . "") (comment-use-syntax . t) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 62)) abbrev=lisp-data-mode-abbrev-table font-lock=((lisp-cl-font-lock-keywords lisp-cl-font-lock-keywords-1 lisp-cl-font-lock-keywords-2) nil t nil nil (font-lock-mark-block-function . mark-defun) (font-lock-extra-managed-props mouse-face cursor-sensor-functions help-echo) (font-lock-syntactic-face-function . lisp-font-lock-syntactic-face-function))
  local-map-count=1
  indent="alpha(beta, gamma)
delta
"
mode minibuffer-mode major=minibuffer-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=minibuffer-mode-abbrev-table font-lock=nil
  local-map-count=14
  indent="alpha(beta, gamma)
delta
"
mode mouse-shift-adjust-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode org-cdlatex-mode error=(user-error "‘nil’ failed to load required package \"Auctex\"")
mode org-src-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode orgtbl-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode outline-minor-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode paragraph-indent-text-mode major=paragraph-indent-text-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=text-mode-abbrev-table font-lock=nil
  local-map-count=2
  indent="alpha(beta, gamma)
delta
"
mode python-base-mode major=python-base-mode hook-ran=t locals=((indent-tabs-mode) (tab-width . 8) (fill-column . 70) (comment-start . "# ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=python-base-mode-abbrev-table font-lock=nil
  local-map-count=7
  indent="alpha(beta, gamma)
delta
"
mode read-extended-command-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode sh-base-mode major=sh-base-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "# ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=sh-mode-abbrev-table font-lock=nil
  local-map-count=1
  indent="alpha(beta, gamma)
delta
"
mode tab-bar-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode tab-switcher-mode major=tab-switcher-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=tab-switcher-mode-abbrev-table font-lock=nil
  local-map-count=18
  indent="alpha(beta, gamma)
delta
"
mode treesit-explore-mode unavailable
mode vc-git-log-edit-mode major=vc-git-log-edit-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-git-log-edit-mode-abbrev-table font-lock=(log-edit-font-lock-keywords t)
  local-map-count=6
  indent="alpha(beta, gamma)
delta
"
mode vc-git-region-history-mode major=vc-git-region-history-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-git-region-history-mode-abbrev-table font-lock=(vc-git-region-history-font-lock-keywords t nil nil nil)
  local-map-count=46
  indent="alpha(beta, gamma)
delta
"
mode vc-hg-log-edit-mode major=vc-hg-log-edit-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-hg-log-edit-mode-abbrev-table font-lock=(log-edit-font-lock-keywords t)
  local-map-count=6
  indent="alpha(beta, gamma)
delta
"
mode xref-edit-mode error=(error "This mode can be enabled only by ‘xref-change-to-xref-edit-mode’")
mode xref-mouse-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode compilation-shell-minor-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode completion-in-region-mode error=(cl-assertion-failed completion-in-region-mode-predicate)
mode isearch-mode error=(wrong-number-of-arguments (1 . 5) 0)
mode lisp-mode major=lisp-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . ";") (comment-end . "") (comment-use-syntax . t) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 62)) abbrev=lisp-mode-abbrev-table font-lock=((lisp-cl-font-lock-keywords lisp-cl-font-lock-keywords-1 lisp-cl-font-lock-keywords-2) nil t nil nil (font-lock-mark-block-function . mark-defun) (font-lock-extra-managed-props mouse-face cursor-sensor-functions help-echo) (font-lock-syntactic-face-function . lisp-font-lock-syntactic-face-function))
  local-map-count=6
  indent="alpha(beta, gamma)
delta
"
mode minibuffer-inactive-mode major=minibuffer-inactive-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=minibuffer-inactive-mode-abbrev-table font-lock=nil
  local-map-count=10
  indent="alpha(beta, gamma)
delta
"
mode mode-line-column-line-number-mode unavailable
mode python-ts-mode major=python-ts-mode hook-ran=t locals=((indent-tabs-mode) (tab-width . 8) (fill-column . 70) (comment-start . "# ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 46) (10 . 62)) abbrev=python-ts-mode-abbrev-table font-lock=nil
  local-map-count=7
  indent="alpha(beta, gamma)
delta
"
mode tab-bar-history-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode treesit--explorer-tree-mode major=treesit--explorer-tree-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=treesit--explorer-tree-mode-abbrev-table font-lock=nil
  local-map-count=27
  indent="alpha(beta, gamma)
delta
"
mode vc-bzr-log-view-mode major=vc-bzr-log-view-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-bzr-log-view-mode-abbrev-table font-lock=(log-view-font-lock-keywords t nil nil nil)
  local-map-count=42
  indent="alpha(beta, gamma)
delta
"
mode vc-cvs-log-view-mode major=vc-cvs-log-view-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-cvs-log-view-mode-abbrev-table font-lock=(log-view-font-lock-keywords t nil nil nil)
  local-map-count=45
  indent="alpha(beta, gamma)
delta
"
mode vc-dir-git-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode vc-hg-region-history-mode major=vc-hg-region-history-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 2) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-hg-region-history-mode-abbrev-table font-lock=(vc-hg-region-history-font-lock-keywords t nil nil nil)
  local-map-count=46
  indent="alpha(beta, gamma)
delta
"
mode vc-rcs-log-view-mode major=vc-rcs-log-view-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-rcs-log-view-mode-abbrev-table font-lock=(log-view-font-lock-keywords t nil nil nil)
  local-map-count=45
  indent="alpha(beta, gamma)
delta
"
mode vc-sccs-log-view-mode major=vc-sccs-log-view-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-sccs-log-view-mode-abbrev-table font-lock=(log-view-font-lock-keywords t nil nil nil)
  local-map-count=45
  indent="alpha(beta, gamma)
delta
"
mode vc-svn-log-view-mode major=vc-svn-log-view-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=vc-svn-log-view-mode-abbrev-table font-lock=(log-view-font-lock-keywords t nil nil nil)
  local-map-count=42
  indent="alpha(beta, gamma)
delta
"
mode xref--transient-buffer-mode major=xref--transient-buffer-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=xref--transient-buffer-mode-abbrev-table font-lock=nil
  local-map-count=34
  indent="alpha(beta, gamma)
delta
"
mode authinfo-mode major=authinfo-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "#") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=authinfo-mode-abbrev-table font-lock=nil
  local-map-count=0
  indent="alpha(beta, gamma)
delta
"
mode bibtex-mode major=bibtex-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "@Comment") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 62)) abbrev=bibtex-mode-abbrev-table font-lock=(bibtex-font-lock-keywords nil t ((36 . ".") (34 . ".")) nil (font-lock-extra-managed-props category) (font-lock-mark-block-function lambda nil (set-mark (bibtex-end-of-entry)) (bibtex-beginning-of-entry)))
  local-map-count=6
  indent="                  alpha(beta, gamma)
                     delta
"
mode dig-mode major=dig-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=dig-mode-abbrev-table font-lock=(dig-font-lock-keywords t)
  local-map-count=23
  indent="alpha(beta, gamma)
delta
"
mode doc-view--text-view-mode major=doc-view--text-view-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=doc-view--text-view-mode-abbrev-table font-lock=nil
  local-map-count=2
  indent="alpha(beta, gamma)
delta
"
mode doc-view-minor-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode doc-view-mode major=fundamental-mode hook-ran=nil locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode doc-view-presentation-mode error=(wrong-type-argument listp t)
mode epa-info-mode major=epa-info-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=epa-info-mode-abbrev-table font-lock=nil
  local-map-count=21
  indent="alpha(beta, gamma)
delta
"
mode epa-key-list-mode major=epa-key-list-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=epa-key-list-mode-abbrev-table font-lock=nil
  local-map-count=41
  indent="alpha(beta, gamma)
delta
"
mode epa-key-mode major=epa-key-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=epa-key-mode-abbrev-table font-lock=nil
  local-map-count=22
  indent="alpha(beta, gamma)
delta
"
mode eshell-cmpl-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode eshell-hist-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode eshell-pred-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode eshell-prompt-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode eshell-var-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode eww-bookmark-mode major=eww-bookmark-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=eww-bookmark-mode-abbrev-table font-lock=nil
  local-map-count=25
  indent="alpha(beta, gamma)
delta
"
mode eww-buffers-mode major=eww-buffers-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=eww-buffers-mode-abbrev-table font-lock=nil
  local-map-count=26
  indent="alpha(beta, gamma)
delta
"
mode eww-history-mode major=eww-history-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=eww-history-mode-abbrev-table font-lock=nil
  local-map-count=25
  indent="alpha(beta, gamma)
delta
"
mode eww-mode major=eww-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=eww-mode-abbrev-table font-lock=nil
  local-map-count=52
  indent="alpha(beta, gamma)
delta
"
mode grep-edit-mode error=(error "This mode can be enabled only by ‘grep-change-to-grep-edit-mode’")
mode grep-mode major=grep-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=grep-mode-abbrev-table font-lock=(compilation-mode-font-lock-keywords t)
  local-map-count=43
  indent="alpha(beta, gamma)
delta
"
mode image-minor-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode image-mode error=(error "Display does not support images")
mode mail-mode major=mail-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start . "> ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=text-mode-abbrev-table font-lock=(mail-font-lock-keywords t t)
  local-map-count=6
  indent="alpha(beta, gamma)
delta
"
mode message-mode major=message-mode hook-ran=t locals=((indent-tabs-mode) (tab-width . 8) (fill-column . 72) (comment-start . "> ") (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=message-mode-abbrev-table font-lock=(message-font-lock-keywords t)
  local-map-count=8
  indent="alpha(beta, gamma)
delta
"
mode mml-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
mode smime-mode major=smime-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=smime-mode-abbrev-table font-lock=nil
  local-map-count=14
  indent="alpha(beta, gamma)
delta
"
mode url-cookie-mode major=url-cookie-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines . t) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=url-cookie-mode-abbrev-table font-lock=nil
  local-map-count=24
  indent="alpha(beta, gamma)
delta
"
mode vtable-header-mode major=fundamental-mode hook-ran=t locals=((indent-tabs-mode . t) (tab-width . 8) (fill-column . 70) (comment-start) (comment-end . "") (comment-use-syntax . undecided) (truncate-lines) (sentence-end-double-space . t))
  syntax=((97 . 119) (48 . 119) (95 . 95) (40 . 40) (41 . 41) (47 . 95) (10 . 32)) abbrev=fundamental-mode-abbrev-table font-lock=nil
  indent="alpha(beta, gamma)
delta
"
derived abbrev=par-cxkeys1-derived-mode-abbrev-table
