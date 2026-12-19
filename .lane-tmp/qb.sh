#!/bin/bash
# quick build: reader binary only, no copy onto target/nelisp. usage: qb.sh TAG [env assignments...]
cd "${LANE:?}" || exit 1
export HOME=$LANE/.lane-tmp/home TMPDIR=$LANE/.lane-tmp/tmp
ulimit -v 8388608
tag=$1; shift
time env "$@" taskset -c ${CPUS:?} timeout 5400 make standalone-reader-dynamic NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1 </dev/null > $LANE/.lane-tmp/logs/qb-$tag.log 2>&1 || { echo BUILD-FAIL; tail -5 $LANE/.lane-tmp/logs/qb-$tag.log; exit 1; }
mkdir -p $LANE/.lane-tmp/bin; for f in target/nelisp-dynamic*; do cp $f $LANE/.lane-tmp/bin/$tag-${f#target/nelisp-dynamic}; done
ls -la $LANE/.lane-tmp/bin
