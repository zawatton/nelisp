#!/bin/bash
export LC_ALL=C.UTF-8 TZ=UTC HOME=/tmp/w/home
exec timeout 60 emacs --batch -Q --eval "(progn (load \"$1\" nil t t t) (terpri) (kill-emacs 0))" </dev/null
