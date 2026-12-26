#!/bin/bash
# codex-start.sh: first command of a Codex cloud task (in the clone).  Installs below /tmp/nelisp-cloud: GNU Emacs 31.1 on
# PATH, anvil's tools, a prebuilt runtime of the base, GNU's sources.  Afterwards every shell runs: . /tmp/nelisp-cloud/env
set -uo pipefail; W=/tmp/nelisp-cloud; R=https://github.com/zawatton/nelisp/releases/download/cloud-pack-r187; mkdir -p $W/bin $W/dl
get(){ [ -s $W/dl/$1 ] || curl -fsSL --retry 3 $R/$1 -o $W/dl/$1; echo "$2  $W/dl/$1" | sha256sum -c --quiet || { rm -f $W/dl/$1; echo "codex-start: bad download $1"; exit 1; }; }
e=${CODEX_EMACS:-$(command -v emacs-31.1 || find / -xdev -type f -name 'emacs-31.1' -perm -u+x -not -path '/proc/*' 2>/dev/null | head -1)}
[ -n "$e" ] || e=$(find / -xdev -type f -name emacs -path '*31.1*' -perm -u+x 2>/dev/null | head -1)
[ -n "$e" ] || { echo "codex-start: no GNU Emacs 31.1"; exit 1; }
ln -sf "$e" $W/bin/emacs; ln -sf "$e" $W/bin/emacs-31.1
get anvil-76a2ecb86.tar.zst bf04a6b94a2a97c98ad4064a0fc65be7490bc2645ae83d6bf500ebbea6f921da; get nelisp-cloud-45036ea80.tar.zst 6f44fbf7861bbed667c88cf18ae3f2cb16e729632874f7fa18ec6a2683acdea3
tar --zstd -xf $W/dl/anvil-76a2ecb86.tar.zst -C $W || exit 1; get valgrind-3.24.tar.zst 81ee6dccbab782bdf711b8616836ec37659931be0e2426e8a0060c830ee4fd28; tar --zstd -xf $W/dl/valgrind-3.24.tar.zst -C $W && ln -sf $W/valgrind/valgrind $W/valgrind/callgrind_annotate $W/bin/
mkdir -p $W/pack; tar --zstd -xf $W/dl/nelisp-cloud-45036ea80.tar.zst -C $W/pack || exit 1
for t in call batch-stdio gates rowdiff golden affected snapshot-run repin ert-compare log hang; do ln -sf $W/anvil.el/bin/anvil-$t $W/bin/; done; for t in job src; do ln -sf $W/pack/anvil/bin/anvil-$t $W/bin/anvil-$t; done
sed "s|^P=/opt/nelisp-cloud|P=$W/pack|; s|P=/opt/nelisp-cloud;|P=$W/pack;|" $W/pack/anvil/bin/cloud-start.sh > $W/bin/cloud-start; chmod +x $W/bin/cloud-start
# A read-only home directory breaks Emacs; git keeps its own settings.
h=; [ -w "$HOME" ] || { mkdir -p $W/home; h="export GIT_CONFIG_GLOBAL=$HOME/.gitconfig HOME=$W/home"; }
printf 'export PATH=%s/bin:$PATH LANG=C.UTF-8 LC_ALL=C.UTF-8 EMACS=emacs GNU_SRC=%s/emacs-src\nulimit -v 8388608\n' "$W" "$W" > $W/env; echo "$h" >> $W/env; . $W/env
b=$(cat $W/pack/COMMIT); git cat-file -e $b^{commit} 2>/dev/null || git fetch -q origin lane/speed-base-r187 2>/dev/null
[ "$(git rev-parse --is-shallow-repository)" = false ] || timeout 200 git fetch -q --unshallow origin 2>/dev/null
[ -d $W/emacs-src/src ] || timeout 280 git clone -q --depth 1 --branch emacs-31.1 https://github.com/emacs-mirror/emacs $W/emacs-src 2>$W/dl/src.log || echo "codex-start: no GNU sources ($(tail -1 $W/dl/src.log | cut -c1-120))"
emacs -Q --batch --eval '(princ (format "GNU Emacs %s\n" emacs-version))'; echo "anvil tools: $(anvil-call --list | wc -l)"; ls -d $W/emacs-src/{src,lisp,test,doc/lispref} 2>/dev/null | tr '\n' ' '; echo; cloud-start
valgrind --version; echo "Every new shell: . /tmp/nelisp-cloud/env"
