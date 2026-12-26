#!/bin/bash
# sync.sh TREE : copy the main tree's changed tracked files over TREE
cd /home/user/nelisp; for f in $(git diff --name-only 10b2849d; git ls-files -o --exclude-standard); do [ -f $f ] && cp $f /root/bt/$1/$f; done
