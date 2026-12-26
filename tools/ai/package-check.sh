#!/usr/bin/env bash
# Fetch pinned upstream releases and compare package load, byte compilation,
# and upstream test files under GNU Emacs and nelisp.
set -euo pipefail

ROOT=$(git rev-parse --show-toplevel)
WORK=${PKG_CHECK_WORK:-${TMPDIR:-/tmp}/nelisp-cxpkg1}
RUNTIME=${NELISP_RUNTIME:-$ROOT/target/nelisp}
RUNTIME_CORE="$ROOT/packages/emacs-lib-core/src/emacs-hash.el"
RUNTIME_ALIAS="$ROOT/packages/emacs-lib-core/src/emacs-loop-compat.el"
RUNTIME_REGEX="$ROOT/lisp/nelisp-stdlib-regexp.el"
RUNTIME_HELP="$ROOT/packages/emacs-lib-core/src/emacs-help.el"
RUNTIME_TEXTMODES="$ROOT/packages/emacs-lib-core/src/emacs-textmodes-stub.el"
RUNTIME_METADATA="$ROOT/lisp/nelisp-stdlib-compat-metadata.el"
runtime_setup=()
if [[ ${PKG_CHECK_RUNTIME_CORE:-1} != 0 ]]; then runtime_setup=(--eval "(setq emacs-version \"31.1\" emacs-major-version 31 emacs-minor-version 1 data-directory \"$GNU_SRC/etc\" lisp-directory (file-name-as-directory (file-name-directory (locate-file \"subr\" load-path (get-load-suffixes)))) temporary-file-directory (file-name-as-directory temporary-file-directory) exec-path (split-string (getenv \"PATH\") path-separator t))" -l "$RUNTIME_METADATA" -l "$RUNTIME_CORE" -l "$RUNTIME_ALIAS" -l "$RUNTIME_REGEX" -l "$RUNTIME_HELP" -l "$RUNTIME_TEXTMODES" -l "$ROOT/packages/emacs-lib-core/src/emacs-vars.el" -l "$ROOT/packages/emacs-lib-core/src/emacs-stub.el" -l "$ROOT/packages/emacs-lib-core/src/emacs-cc-xfaces-1.el" -l "$ROOT/packages/emacs-lib-core/src/emacs-cc-editfns-2.el" -l "$ROOT/packages/emacs-lib-core/src/emacs-mode.el" -l "$ROOT/packages/emacs-lib-core/src/emacs-special-buffers.el" -l "$ROOT/packages/emacs-lib-core/src/emacs-minibuffer.el" -l "$ROOT/packages/emacs-lib-core/src/emacs-minibuffer-builtins.el" -l "$ROOT/tools/ai/package-runtime-setup.el" --eval "(when (and (fboundp 'identity) (not (subrp (symbol-function 'identity))) (fboundp 'nelisp--mark-lisp-primitives)) (fset 'identity (eval '(lambda (object) object) t)) (nelisp--mark-lisp-primitives))"); fi
TIME_LIMIT=${PKG_CHECK_TIMEOUT:-120}
mkdir -p "$WORK/src" "$WORK/logs" "$WORK/wrappers"

packages=(
  "dash|https://github.com/magnars/dash.el|2.9.0|31f321a9dcfe3a2ad0436a3d636331c942ff7acc|dash.el"
  "s|https://github.com/magnars/s.el|1.9.0|4524a7f26fd5317639fe0230091b7827870f2052|s.el"
  "f|https://github.com/rejeep/f.el|v0.9.0|2171bf44b087a22e2ba165a86d60faff336fefd1|f.el"
  "compat|https://github.com/emacs-compat/compat|31.1.0.0|90880f81419577e1d3f68424d2a3adf31e6d663e|compat.el"
  "transient|https://github.com/magit/transient|v0.9.4|aa32e0d66cc389befed7a8e8df9439d92a729daa|lisp/transient.el"
  "magit|https://github.com/magit/magit|v4.7.2|602760478f6d4a67e7064f5bcd2e294aa3f38f8e|lisp/magit.el"
  "evil|https://github.com/emacs-evil/evil|1.2.9|73d782a49805f8a26721f39b1526cd62f367b2e9|evil.el"
  "yasnippet|https://github.com/joaotavora/yasnippet|0.14.0|3bf9a3b1af37174a004798b7195826af0123fa6a|yasnippet.el"
  "markdown-mode|https://github.com/jrblevin/markdown-mode|v2.8|f5d520b3ee7722dd2231ab586ba51d8eb166e49b|markdown-mode.el"
  "projectile|https://github.com/bbatsov/projectile|v3.5.0|e9d39804f7ec142c103e8a7a48e146c8f08a091c|projectile.el"
)
if (($#)); then
  selected=()
  for package in "${packages[@]}"; do
    [[ "${package%%|*}" == "$1" ]] && selected+=("$package")
  done
  ((${#selected[@]})) || { echo "unknown package: $1" >&2; exit 2; }
  packages=("${selected[@]}")
fi

dependencies=(
  "with-editor|https://github.com/magit/with-editor|v3.7.0|160c8cfe18caf162b766ce178259dc99609a567c"
  "cond-let|https://github.com/tarsius/cond-let|v1.1.5|09292a77001434f59ab55c775dec2b98cb18d028"
  "llama|https://github.com/tarsius/llama|v1.0.6|6850d0c91b629da14fdff2300c222289d1a0029a"
  "el-mock|https://github.com/rejeep/el-mock.el|v1.25.1|3069931de75bb6704ecf565af5390009dc4dae00"
  "undo-tree|https://github.com/emacsorphanage/undo-tree|release/0.8.1|594ed6a788c8a51ee97da071aac22ea0c12b43d4"
  "queue|https://github.com/emacs-packages/queue.el|refs/heads/main|cbeb1b8573023a7768d8038c2d046d35210e0d81"
  "buttercup|https://github.com/jorgenschaefer/emacs-buttercup|v1.9|18a887957b0e22d3cc8873796bd27f06b2493a03"
)

fetch_package() {
  local name=$1 url=$2 tag=$3 commit=$4 dir="$WORK/src/$1"
  if [[ ! -d "$dir/.git" ]]; then
    git init -q "$dir"
    git -C "$dir" remote add origin "$url"
  fi
  if [[ "$tag" == refs/heads/* ]]; then
    git -C "$dir" fetch -q --depth=1 origin "$tag:$tag"
    resolved=$(git -C "$dir" rev-parse "$tag^{commit}")
  else
    git -C "$dir" fetch -q --depth=1 origin "refs/tags/$tag:refs/tags/$tag"
    resolved=$(git -C "$dir" rev-parse "$tag^{commit}")
  fi
  [[ "$resolved" == "$commit" ]] || {
    echo "ERROR $name tag $tag does not resolve to pinned $commit" >&2; return 1;
  }
  git -C "$dir" checkout -q --detach "$commit"
}

extract_test_names() {
  local mode=$1 log=$2
  python3 - "$mode" "$log" <<'PY'
import re, sys
mode, path = sys.argv[1:]
ansi = re.compile(r"\x1b\[[0-9;]*m")
for line in open(path, errors="replace"):
    line = ansi.sub("", line).strip()
    ert = re.match(r"^(passed|FAILED)\s+\d+/\d+\s+(\S+)\s+\(", line)
    if ert and ((mode == "passed") == (ert.group(1) == "passed")):
        print("ERT:" + ert.group(2))
        continue
    buttercup = re.match(r"^(.*?)\s+(PASSED|FAILED)$", line)
    if buttercup and ((mode == "passed") == (buttercup.group(2) == "PASSED")):
        print("BC:" + buttercup.group(1).strip())
PY
}

declare -a records load_paths
for spec in "${packages[@]}"; do
  IFS='|' read -r name url tag commit main <<< "$spec"
  fetch_package "$name" "$url" "$tag" "$commit"
  records+=("$name $tag $commit")
  load_paths+=("$WORK/src/$name" "$WORK/src/$name/lisp" "$WORK/src/$name/test" "$WORK/src/$name/tests")
done
for spec in "${dependencies[@]}"; do
  IFS='|' read -r name url tag commit <<< "$spec"
  fetch_package "$name" "$url" "$tag" "$commit"
done

path_args=()
for path in "${load_paths[@]}"; do [[ ! -d "$path" ]] || path_args+=("-L" "$path"); done
[[ ! -d "$GNU_SRC/lisp/net" ]] || path_args+=("-L" "$GNU_SRC/lisp/net")
for name in with-editor cond-let llama el-mock undo-tree queue buttercup; do
  for path in "$WORK/src/$name" "$WORK/src/$name/lisp"; do [[ ! -d "$path" ]] || path_args+=("-L" "$path"); done
done
run_packages=("${packages[@]}")
if [[ -n ${PKG_CHECK_ONLY:-} ]]; then
  run_packages=()
  for spec in "${packages[@]}"; do
    IFS='|' read -r name _ <<< "$spec"
    [[ "$name" != "$PKG_CHECK_ONLY" ]] || run_packages+=("$spec")
  done
fi

# Magit's ERT suite creates nested repositories relative to its working directory.
magit_sandbox="$WORK/sandbox-magit"
mkdir -p "$magit_sandbox"
if [[ ! -d "$magit_sandbox/.git" ]]; then
  git -C "$magit_sandbox" init -q
  git -C "$magit_sandbox" config user.name 'Package Test'
  git -C "$magit_sandbox" config user.email package-test@example.invalid
  printf 'sandbox\n' >"$magit_sandbox/README"
  git -C "$magit_sandbox" add README
  git -C "$magit_sandbox" commit -qm 'Initialize package test sandbox'
fi

echo 'PACKAGE TAG COMMIT LOAD-GNU LOAD-RUNTIME COMPILE-GNU/FILES COMPILE-RUNTIME/FILES TEST-GNU-FILES TEST-BOTH-FILES TIME-GNU-MS TIME-RUNTIME-MS'
for spec in "${run_packages[@]}"; do
  IFS='|' read -r name url tag commit main <<< "$spec"
  dir="$WORK/src/$name"
  package_runtime_setup=("${runtime_setup[@]}")
  if [[ "$name" == s && ${PKG_CHECK_SEARCH_BRIDGE:-0} != 0 ]]; then
    package_runtime_setup+=( -l "$ROOT/packages/emacs-lib-core/src/nelisp-emacs-compat.el"
                             -l "$ROOT/packages/nelisp-regex/src/nelisp-regex.el"
                             --eval "(put 'string-match 'emacs-stub-bulk t)"
                             -l "$ROOT/packages/emacs-lib-core/src/emacs-search-builtins.el" )
  fi
  if [[ "$name" == evil ]]; then
    package_runtime_setup+=( -l "$ROOT/packages/emacs-lib-core/src/emacs-cc-macros-1.el" )
    if [[ ${PKG_CHECK_WORD_BOUNDARY:-0} != 0 ]]; then
      package_runtime_setup+=( -l "$ROOT/test/par-cxpkg1-word-category-boundary.el" )
    fi
  fi
  package_test_setup=("${package_runtime_setup[@]}")
  if [[ "$name" == compat && ${PKG_CHECK_REMOTE_ACCESS:-0} != 0 ]]; then
    package_test_setup+=( -l "$ROOT/test/par-cxpkg1-remote-executable-find.el" )
  fi
  gload=FAIL; rload=FAIL; gtime=NA; rtime=NA
  started=$(date +%s%N)
  if timeout --kill-after=5s "$TIME_LIMIT" emacs -Q --batch "${path_args[@]}" -l "$dir/$main" >"$WORK/logs/$name.load.gnu" 2>&1; then
    gload=PASS; gtime=$(( ($(date +%s%N) - started) / 1000000 ))
  fi
  started=$(date +%s%N)
  if timeout --kill-after=5s "$TIME_LIMIT" "$RUNTIME" -Q --batch "${path_args[@]}" "${package_runtime_setup[@]}" -l "$dir/$main" >"$WORK/logs/$name.load.runtime" 2>&1; then
    rload=PASS; rtime=$(( ($(date +%s%N) - started) / 1000000 ))
  fi
  files=(); while IFS= read -r file; do files+=("$file"); done < <(find "$dir" -type f -name '*.el' ! -path '*/dev/*' ! -path '*/doc/*' | sort)
  printf '(progn\n' >"$WORK/wrappers/$name.compile.el"
  for file in "${files[@]}"; do
    printf '(condition-case nil (if (byte-compile-file "%s") (princ "COMPILE-PASS\\n") (princ "COMPILE-FAIL\\n")) (error (princ "COMPILE-FAIL\\n")))\n' "$file" >>"$WORK/wrappers/$name.compile.el"
  done
  printf ')\n' >>"$WORK/wrappers/$name.compile.el"
  if timeout --kill-after=5s "$TIME_LIMIT" emacs -Q --batch "${path_args[@]}" -l "$WORK/wrappers/$name.compile.el" >"$WORK/logs/$name.compile.gnu" 2>&1; then cg=$(grep -c '^COMPILE-PASS$' "$WORK/logs/$name.compile.gnu" || true); else cg=0; fi
  find "$dir" -type f -name '*.elc' -delete
  if timeout --kill-after=5s "$TIME_LIMIT" "$RUNTIME" -Q --batch "${path_args[@]}" "${package_runtime_setup[@]}" -l "$WORK/wrappers/$name.compile.el" >"$WORK/logs/$name.compile.runtime" 2>&1; then cr=$(grep -c '^COMPILE-PASS$' "$WORK/logs/$name.compile.runtime" || true); else cr=0; fi
  find "$dir" -type f -name '*.elc' -delete
  tg=0; tb=0
  failed_tests=()
  mapfile -t test_files < <(find "$dir" -type f \( -name '*-test.el' -o -name '*-tests.el' -o -name 'test-*.el' \) ! -path '*/dev/examples-to-tests.el' ! -name 'test-helper.el' ! -name '*-test-helpers.el' | sort)
  if [[ "$name" == dash || "$name" == s ]]; then test_files=("$dir/dev/examples.el"); fi
  for file in "${test_files[@]}"; do
    key=$(printf '%s' "${file#"$dir"/}" | tr '/.' '__')
    wrapper="$WORK/wrappers/$name.$key.el"
    if [[ "$name" == dash || "$name" == s ]]; then
      cat >"$wrapper" <<EOF
(load "$dir/$main" nil t)
$(if [[ "$name" == dash ]]; then printf '(load "%s/dash-functional.el" nil t)\n' "$dir"; else printf '(provide '\''assoc)\n'; fi)
(load "$dir/dev/examples-to-tests.el" nil t)
(load "$dir/dev/examples.el" nil nil)
(ert-run-tests-batch-and-exit (or (getenv "PKG_CHECK_TEST") t))
EOF
    else
      cat >"$wrapper" <<EOF
(let ((test-file "$file"))
  (load "$dir/$main" nil t)
  (when (equal "$name" "f") (load "$dir/test/test-helper.el" nil t))
  (when (equal "$name" "projectile") (load "$dir/test/projectile-test-helpers.el" nil t))
  (load test-file nil nil)
  (cond ((and (featurep 'buttercup) (fboundp 'buttercup-run)) (buttercup-run))
        ((featurep 'ert) (ert-run-tests-batch-and-exit (or (getenv "PKG_CHECK_TEST") t)))
        (t (error "No ERT or Buttercup tests registered in %s" test-file))))
EOF
    fi
    if [[ "$name" == magit ]]; then
      (cd "$magit_sandbox" && timeout --kill-after=5s "$TIME_LIMIT" emacs -Q --batch "${path_args[@]}" -l "$wrapper") >"$WORK/logs/$name.test.gnu.$key" 2>&1 || true
      (cd "$magit_sandbox" && timeout --kill-after=5s "$TIME_LIMIT" "$RUNTIME" -Q --batch "${path_args[@]}" "${package_runtime_setup[@]}" -l "$wrapper") >"$WORK/logs/$name.test.runtime.$key" 2>&1 || true
    else
      timeout --kill-after=5s "$TIME_LIMIT" emacs -Q --batch "${path_args[@]}" -l "$wrapper" >"$WORK/logs/$name.test.gnu.$key" 2>&1 || true
      timeout --kill-after=5s "$TIME_LIMIT" "$RUNTIME" -Q --batch "${path_args[@]}" "${package_test_setup[@]}" -l "$wrapper" >"$WORK/logs/$name.test.runtime.$key" 2>&1 || true
    fi
    mapfile -t gpassed < <(extract_test_names passed "$WORK/logs/$name.test.gnu.$key")
    mapfile -t rpassed < <(extract_test_names passed "$WORK/logs/$name.test.runtime.$key")
    mapfile -t gfailed < <(extract_test_names failed "$WORK/logs/$name.test.gnu.$key")
    tg=$((tg + ${#gpassed[@]}))
    for test_name in "${gpassed[@]}"; do
      for runtime_name in "${rpassed[@]}"; do
        if [[ "$runtime_name" == "$test_name" ]]; then ((tb+=1)); break; fi
      done
    done
    if ((${#gfailed[@]})); then failed_tests+=("${gfailed[@]}");
    elif ((${#gpassed[@]} == 0)); then failed_tests+=("${file#"$dir"/}"); fi
  done
  echo "$name $tag $commit $gload $rload $cg/${#files[@]} $cr/${#files[@]} $tg $tb ${gtime} ${rtime}"
  if ((${#failed_tests[@]})); then printf 'GNU-TEST-FAIL %s (%s): %s\n' "$name" "${#failed_tests[@]}" "${failed_tests[*]:0:6}"; fi
done
