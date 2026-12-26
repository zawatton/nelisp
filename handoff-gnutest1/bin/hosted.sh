#!/bin/bash
# hosted.sh NAME: compare the Lisp matcher hosted on GNU with GNU
cd /home/user/nelisp
sed 's/(string-match r s) (match-data)/(nlre-string-match r s) (nlre-match-data)/' test/par-$1.el > /tmp/w/hx.el
emacs --batch -Q -L lisp -l lisp/nelisp-stdlib-regexp.el -l /tmp/w/hx.el >/tmp/w/h1 2>&1; emacs --batch -Q -l test/par-$1.el >/tmp/w/h2; diff /tmp/w/h2 /tmp/w/h1 | cut -c1-200 | head -30 ; wc -l < /tmp/w/h2
