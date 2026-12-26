(:command "add-file-local-variable" :text "gamma  30
alpha  10
beta   2

;; Local Variables:
;; node: \"needle\"
;; End:
" :point 69 :mark 30 :kill nil :messages (#("For this change to take effect use M-x normal-mode" 35 50 (face help-key-binding font-lock-face help-key-binding))) :match-data (0 0) :mode fundamental-mode :mode-vars (t 8 70 t nil) :error nil)
(:command "add-file-local-variable-prop-line" :text ";;; -*- node: \"needle\"; -*-
gamma  30
alpha  10
beta   2
" :point 25 :mark 58 :kill nil :messages (#("For this change to take effect use M-x normal-mode" 35 50 (face help-key-binding font-lock-face help-key-binding))) :match-data (0 0) :mode fundamental-mode :mode-vars (t 8 70 t nil) :error nil)
(:command "allout-outlinify-sticky" :text "gamma  30
alpha  10
beta   2
.. Dummy outline topic header -- see ‘allout-mode’ docstring: C-h m
.. Local emacs vars.
. , Local variables:
. , allout-layout: (-1 : 0)
. , End:

" :point 1 :mark 30 :kill nil :messages nil :match-data (0 0) :mode fundamental-mode :mode-vars (t 8 70 t nil) :error nil)
