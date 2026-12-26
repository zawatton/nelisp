cd /home/user/nelisp; export LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs; ulimit -v 8388608
s=$(date +%s)
make -f mk/emacs-lib.mk bake-runtime-dump NELISP_ROOT=$PWD NELISP_BIN=$PWD/target/nelisp-dynamic NEMACS_RUNTIME_DUMP=build/net3.dump > /tmp/bake.log 2>&1
echo "BAKE rc=$? $(( $(date +%s)-s ))s" >> /tmp/bake.log
