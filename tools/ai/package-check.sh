#!/usr/bin/env bash
# Fetch and compare a pinned completion/IDE package census without adding its
# source to this repository.  Each compile and test file gets its own timeout.
set -uo pipefail
ROOT=$(cd "$(dirname "$0")/../.." && pwd)
cd "$ROOT"
if [[ -f "$HOME/.nelisp-cloud/env" ]]; then . "$HOME/.nelisp-cloud/env"; fi
GNU=${EMACS:-emacs}
RUNTIME=${NELISP_BIN:-$ROOT/target/nelisp}
DUMP=${NELISP_DUMP:-$ROOT/build/nemacs-runtime.dump}
LIMIT=${PACKAGE_CHECK_TIMEOUT:-60}
WORK=${PACKAGE_CHECK_WORK:-${TMPDIR:-/tmp}/nelisp-cxpkg2}
mkdir -p "$WORK/src" "$WORK/log"
rm -f "$WORK/gnu-test-status.tsv" "$WORK/runtime-test-status.tsv"

declare -A DIRS
PACKAGES=()
while IFS=$'\t' read -r package repo tag commit entry feature; do
  [[ -z "${package:-}" || "$package" == \#* ]] && continue
  if [[ -n "${PACKAGE_CHECK_PACKAGES:-}" && ",${PACKAGE_CHECK_PACKAGES}," != *",${package},"* ]]; then
    continue
  fi
  dir="$WORK/src/$package"
  if [[ ! -d "$dir/.git" ]]; then
    git clone -q --depth 1 --branch "$tag" "https://github.com/$repo.git" "$dir" >"$WORK/log/$package-fetch.log" 2>&1 || {
      printf '%s fetch=FAIL\n' "$package"; continue;
    }
  fi
  actual=$(git -C "$dir" rev-parse HEAD)
  if [[ "$actual" != "$commit" ]]; then
    printf '%s pin=FAIL expected=%s got=%s\n' "$package" "$commit" "$actual"; continue
  fi
  DIRS[$package]=$dir
  PACKAGES+=("$package")
done < tools/ai/package-check.tsv

load_args=()
for package in "${PACKAGES[@]}"; do
  dir=${DIRS[$package]}
  entry=$(awk -F '\t' -v p="$package" '$1==p{print $5;exit}' tools/ai/package-check.tsv)
  load_args+=( -L "$dir" )
  entry_dir=$(dirname "$entry")
  [[ "$entry_dir" == . ]] || load_args+=( -L "$dir/$entry_dir" )
done
while IFS=$'\t' read -r dependency repo tag commit; do
  [[ -z "${dependency:-}" || "$dependency" == \#* ]] && continue
  dir="$WORK/src/.dependency-$dependency"
  if [[ ! -d "$dir/.git" ]]; then
    git clone -q --depth 1 --branch "$tag" "https://github.com/$repo.git" "$dir" >"$WORK/log/$dependency-fetch.log" 2>&1 || {
      printf '%s dependency-fetch=FAIL\n' "$dependency"; continue;
    }
  fi
  actual=$(git -C "$dir" rev-parse HEAD)
  if [[ "$actual" != "$commit" ]]; then
    printf '%s dependency-pin=FAIL expected=%s got=%s\n' "$dependency" "$commit" "$actual"; continue
  fi
  load_args+=( -L "$dir" )
  [[ -d "$dir/lisp" ]] && load_args+=( -L "$dir/lisp" )
done < tools/ai/package-check-deps.tsv
if [[ -n "${PACKAGE_CHECK_EXTRA_LOAD_PATHS:-}" ]]; then
  IFS=: read -r -a extra_paths <<<"$PACKAGE_CHECK_EXTRA_LOAD_PATHS"
  for dir in "${extra_paths[@]}"; do [[ -d "$dir" ]] && load_args+=( -L "$dir" ); done
fi
runtime_setup=()
if [[ -n "${PACKAGE_CHECK_RUNTIME_LOAD_SOURCES:-}" ]]; then
  IFS=: read -r -a runtime_sources <<<"$PACKAGE_CHECK_RUNTIME_LOAD_SOURCES"
  for file in "${runtime_sources[@]}"; do
    [[ -f "$file" ]] && runtime_setup+=( --eval "(load \"$file\" nil t)" )
  done
fi
for package in "${PACKAGES[@]}"; do
  dir=${DIRS[$package]:-}
  [[ -n "$dir" ]] || continue
  if [[ -n "${PACKAGE_CHECK_PACKAGES:-}" && ",${PACKAGE_CHECK_PACKAGES}," != *",${package},"* ]]; then
    continue
  fi
  entry=$(awk -F '\t' -v p="$package" '$1==p{print $5;exit}' tools/ai/package-check.tsv)
  feature=$(awk -F '\t' -v p="$package" '$1==p{print $6;exit}' tools/ai/package-check.tsv)
  source="$dir/$entry"
  [[ -f "$source" ]] || { printf '%s source=MISS\n' "$package"; continue; }

  if [[ "${PACKAGE_CHECK_TESTS_ONLY:-0}" != 1 ]]; then
  gcompile=0; rcompile=0; compile_files=0
  while IFS= read -r compile_file; do
    [[ -n "$compile_file" ]] || continue
    compile_files=$((compile_files+1))
    suffix=${compile_file#"$dir"/}; suffix=${suffix//\//_}
    timeout "$LIMIT" "$GNU" -Q --batch "${load_args[@]}" \
      --eval "(byte-compile-file \"$compile_file\")" >"$WORK/log/$package-$suffix-gnu-compile.log" 2>&1
    [[ $? -eq 0 ]] || gcompile=$((gcompile+1))
    rm -f "${compile_file%.el}.elc"
    timeout "$LIMIT" "$RUNTIME" -Q --batch "${load_args[@]}" \
      --eval "(progn (require 'bytecomp) (byte-compile-file \"$compile_file\"))" >"$WORK/log/$package-$suffix-runtime-compile.log" 2>&1
    [[ $? -eq 0 ]] || rcompile=$((rcompile+1))
    rm -f "${compile_file%.el}.elc"
  done < <(find "$dir" -type f -name '*.el' \
    ! -path '*/test/*' ! -path '*/tests/*' ! -path '*/doc/*' | sort)
  start=$(date +%s%N)
  timeout "$LIMIT" "$GNU" -Q --batch "${load_args[@]}" \
    --eval "(progn (require '$feature) (princ \"LOAD_OK\"))" >"$WORK/log/$package-gnu-load.log" 2>&1
  gload=$?
  gtime=$((($(date +%s%N)-start)/1000000))
  start=$(date +%s%N)
  timeout "$LIMIT" "$RUNTIME" -Q --batch "${load_args[@]}" \
    --eval "(progn (require '$feature) (princ \"LOAD_OK\"))" >"$WORK/log/$package-runtime-load.log" 2>&1
  rload=$?
  rtime=$((($(date +%s%N)-start)/1000000))
  printf '%s compile-files=%s gnu-fail=%s runtime-fail=%s load=%s/%s load-ms=%s/%s\n' \
    "$package" "$compile_files" "$gcompile" "$rcompile" "$gload" "$rload" "$gtime" "$rtime"
  fi

  # Test files are each isolated; runtime is run only for a GNU pass.
  while IFS= read -r testfile; do
    [[ -n "$testfile" ]] || continue
    testname=${testfile#"$dir"/}
    testname=${testname//\//_}
    helper="$(find "$dir/test" "$dir/tests" "$dir/t" -type f -name '*helper*.el' \
      ! -path '*/resources/*' 2>/dev/null | sort | head -1)"
    test_init="$(find "$dir/test" "$dir/tests" "$dir/t" -type f -name "${package}-init.el" \
      ! -path '*/resources/*' 2>/dev/null | sort | head -1)"
    initform=""
    [[ -n "$test_init" ]] && initform="(load \"$test_init\" nil t)"
    test_load_args=("${load_args[@]}")
    [[ -d "$dir/test" ]] && test_load_args+=( -L "$dir/test" )
    [[ -d "$dir/test/specs" ]] && test_load_args+=( -L "$dir/test/specs" )
    [[ -d "$dir/tests" ]] && test_load_args+=( -L "$dir/tests" )
    [[ -d "$dir/t" ]] && test_load_args+=( -L "$dir/t" )
    testform="(progn $initform ${helper:+(load \"$helper\" nil t)} (load \"$testfile\" nil t) (if (featurep 'buttercup) (buttercup-run) (ert-run-tests-batch-and-exit t)))"
    timeout "$LIMIT" "$GNU" -Q --batch "${test_load_args[@]}" \
      --eval "$testform" >"$WORK/log/$package-$testname-gnu-test.log" 2>&1
    gtest=$?
    printf '%s\t%s\t%s\n' "$package" "$testname" "$gtest" >>"$WORK/gnu-test-status.tsv"
    selector=$(python3 - "$WORK/log/$package-$testname-gnu-test.log" <<'PYSEL'
import re,sys
s=open(sys.argv[1],errors='replace').read()
names=list(dict.fromkeys(re.findall(r'^\s*passed\s+\d+/\d+\s+([^\s()]+)',s,re.M)))
print('(member '+' '.join(names)+')' if names else '')
PYSEL
)
    if [[ -n "$selector" || $gtest -eq 0 ]]; then
      if [[ -n "$selector" ]]; then
        runtestform="(progn $initform ${helper:+(load \"$helper\" nil t)} (load \"$testfile\" nil t) (ert-run-tests-batch-and-exit '$selector))"
      else
        runtestform="$testform"
      fi
      timeout "$LIMIT" "$RUNTIME" -Q --batch "${test_load_args[@]}" "${runtime_setup[@]}" \
        --eval "$runtestform" >"$WORK/log/$package-$testname-runtime-test.log" 2>&1
      rtest=$?
      printf '%s\t%s\t%s\n' "$package" "$testname" "$rtest" >>"$WORK/runtime-test-status.tsv"
    fi
  done < <(find "$dir" -type f -name '*.el' \
    ! -path '*/doc/*' ! -path '*/resources/*' ! -name '*helper*.el' ! -name '*-init.el' \
    \( -path '*/test/*' -o -path '*/tests/*' -o -path '*/t/*' \
       -o -name 'test-*.el' -o -name '*-test.el' -o -name '*-tests.el' \) | sort -u)
done

python3 - "$WORK" <<'PY'
import pathlib, re, sys
root=pathlib.Path(sys.argv[1])
def status(path):
    out={}
    if path.exists():
        for line in path.read_text().splitlines():
            p,n,s=line.split('\t'); out[(p,n)]=int(s)
    return out
g=status(root/'gnu-test-status.tsv'); r=status(root/'runtime-test-status.tsv')
for p in sorted({k[0] for k in g}):
    # Count individual successful ERT cases; Buttercup emits a final summary.
    gn=rn=eligible_files=0
    for _,name in [k for k in g if k[0]==p]:
        text=(root/'log'/f'{p}-{name}-gnu-test.log').read_text(errors='replace')
        passed=re.findall(r'^\s*passed\s+\d+/\d+\s+[^\s()]+',text,re.M)
        if passed:
            gn+=len(passed); eligible_files+=1
        m=re.findall(r'Ran (\d+) tests?, (\d+) results as expected, (\d+) unexpected',text)
        if not passed and g[(p,name)]==0 and m:
            gn+=int(m[-1][0]); eligible_files+=1
        elif not passed and g[(p,name)]==0:
            m=re.findall(r'Ran (\d+) specs?, (\d+) failed',text)
            if m: gn+=int(m[-1][0])-int(m[-1][1]); eligible_files+=1
        if (p,name) in r:
            text=(root/'log'/f'{p}-{name}-runtime-test.log').read_text(errors='replace')
            m=re.findall(r'Ran (\d+) tests?, (\d+) results as expected, (\d+) unexpected',text)
            passed=re.findall(r'^\s*passed\s+\d+/\d+\s+[^\s()]+',text,re.M)
            if passed: rn+=len(passed)
            elif m: rn+=int(m[-1][1])
            else:
                m=re.findall(r'Ran (\d+) specs?, (\d+) failed',text)
                if m: rn+=int(m[-1][0])-int(m[-1][1])
    print(f'{p} GNU-test-passing={gn} runtime-passing={rn} files-with-GNU-passes={eligible_files}')
PY
