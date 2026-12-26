export LANG=C.UTF-8 LC_ALL=C.UTF-8 TZ=UTC EMACS=emacs; ulimit -v 8388608; R=/home/user/nelisp
f=$(realpath $1); shift; L=; for x in "$@"; do L="$L (load \"$(realpath $x)\" nil t t)"; done
export NELISP_HOME=$R NELISP_GNU_LISP=$R/vendor/emacs-lisp; cd /tmp
${BIN:-$R/target/nelisp} --cold-load-from ${DUMP:-$R/build/nemacs-runtime.dump} --eval "(progn (nemacs-runtime-dump-reinit) $L (load \"$f\" nil t t t) (terpri) (kill-emacs 0))"
