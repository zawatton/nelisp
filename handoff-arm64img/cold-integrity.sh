#!/bin/bash
# one.sh ARCH CASE
arch=$1; c=$2; d=/tmp/ci/$arch-$c; rm -rf $d; mkdir $d; cd $d
if [ $arch = arm ]; then S=/root/bt/arm/target/nelisp-aarch64; O=/root/bt/x86/target/nelisp; run="qemu-aarch64-static"; else S=/root/bt/x86/target/nelisp; O=/root/bt/arm/target/nelisp-aarch64; run=; fi
ln $S n 2>/dev/null || cp $S n; cp $S.cold n.cold
n=$(stat -c %s n.cold)
case $c in
 plain);; reloc) export NELISP_COLD_FORCE_RELOCATE=1;;
 trunc) truncate -s $((n/2)) n.cold;; trunc1) truncate -s $((n-1)) n.cold;; empty) : > n.cold;;
 magic) printf 'X' | dd of=n.cold bs=1 seek=0 conv=notrunc 2>/dev/null;;
 digest) python3 - <<P
b=bytearray(open('n.cold','rb').read())
import re
# flip each byte of the 256-byte header after the magic
b[40]^=255
open('n.cold','wb').write(b)
P
;;
 foreign) cp $O.cold n.cold;;
 unreadable) rm n.cold; mkdir n.cold;;
 grown) echo x >> n.cold;;
esac
s=$(date +%s.%N)
out=$(NELISP_COLD_DEBUG=1 timeout 280 $run ./n --eval "(princ (list (+ 40 2) (nth 2 '(1 2 3)) (upcase \"ä\")))" 2>&1 | tail -c 200); r=$?
printf '%-5s %-10s %6.1fs %s\n' $arch $c $(echo "$(date +%s.%N)-$s"|bc) "$out"
rm -rf $d
