#!/bin/bash
# w.sh ARGS...: run the Windows runtime under wine
cd /home/user/nelisp
exec env -i NELISP_ROOT=. HOME=/root PATH=/usr/bin:/bin WINEDEBUG=-all WINEPREFIX=/tmp/wp timeout ${T:-50} /usr/lib/wine/wine64 target/nelisp-win.exe "$@"
