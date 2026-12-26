export LANG=C.UTF-8 LC_ALL=C.UTF-8 TZ=UTC EMACS=emacs; ulimit -v 8388608
f=$(realpath $1); cd /tmp; emacs --batch -Q --eval "(progn (load \"$f\" nil t t t) (terpri) (kill-emacs 0))"
