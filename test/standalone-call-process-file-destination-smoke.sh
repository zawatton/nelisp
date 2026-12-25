#!/usr/bin/env bash
set -euo pipefail

repo_root=$(cd "$(dirname "$0")/.." && pwd)
binary=${NELISP_BINARY:-"$repo_root/target/nelisp"}
emacs=${EMACS:-emacs}
tmp_dir=$(mktemp -d "${TMPDIR:-/tmp}/nelisp-call-process-file.XXXXXX")
trap 'rm -rf "$tmp_dir"' EXIT
mkdir -p "$tmp_dir/home" "$tmp_dir/tmp" "$tmp_dir/gnu-home" "$tmp_dir/gnu-cwd"

if [[ ! -x "$binary" ]]; then
  echo "call-process-file: missing executable: $binary" >&2
  exit 2
fi
if [[ "$($emacs --batch -Q --eval '(princ emacs-version)')" != 31.1 ]]; then
  echo "call-process-file: requires GNU Emacs 31.1" >&2
  exit 2
fi

direct_file="$tmp_dir/direct.bin"
split_stdout="$tmp_dir/split.stdout"
split_stderr="$tmp_dir/split.stderr"
printf stale > "$direct_file"
printf stale > "$split_stdout"
printf stale > "$split_stderr"
cat > "$tmp_dir/fallback.el" <<'ELISP'
(fmakunbound 'call-process)
(load (concat (getenv "NELISP_REPO_ROOT") "/scripts/nelisp-stdlib-prelude.el") nil t)
(unless (fboundp 'call-process)
  (error "call-process fallback was not installed"))
(let ((default-directory (getenv "CALL_PROCESS_CWD")))
  (let* ((direct-status
          (call-process "sh" nil (list :file (getenv "CALL_PROCESS_DIRECT_FILE")) nil
                        "-c" "printf '\\377\\000\\r\\n'; printf E >&2; exit 7"))
         (split-status
          (call-process "sh" nil
                        (list (list :file (getenv "CALL_PROCESS_SPLIT_OUT"))
                              (getenv "CALL_PROCESS_SPLIT_ERR"))
                        nil "-c" "printf OUT; printf ERR >&2; exit 9"))
         (buffer-status
          (call-process "sh" nil "proc44-ordinary-buffer" nil
                        "-c" "printf ordinary; printf err >&2"))
         (buffer-output
          (with-current-buffer "proc44-ordinary-buffer" (buffer-string)))
         (nested-stderr-rejected
          (condition-case nil
              (progn
                (call-process "sh" nil
                              (list (list :file (getenv "CALL_PROCESS_REJECT_OUT"))
                                    (list :file (getenv "CALL_PROCESS_REJECT_ERR")))
                              nil "-c" "printf should-not-run")
                nil)
            (error t)))
         (home-file-status
          (call-process "sh" nil (list :file "~/named-out") nil
                        "-c" "printf home; printf err >&2; exit 4"))
         (split-home-file-status
          (call-process "sh" nil
                        (list (list :file "~/split-out") "named-err") nil
                        "-c" "printf OUT; printf ERR >&2; exit 9")))
    (list direct-status split-status buffer-status buffer-output
          nested-stderr-rejected home-file-status split-home-file-status)))
ELISP

fallback_result=$(HOME="$tmp_dir/home" TMPDIR="$tmp_dir" \
  NELISP_REPO_ROOT="$repo_root" \
  CALL_PROCESS_CWD="$tmp_dir/" \
  CALL_PROCESS_DIRECT_FILE="$direct_file" \
  CALL_PROCESS_SPLIT_OUT="$split_stdout" \
  CALL_PROCESS_SPLIT_ERR="$split_stderr" \
  CALL_PROCESS_REJECT_OUT="$tmp_dir/reject.stdout" \
  CALL_PROCESS_REJECT_ERR="$tmp_dir/reject.stderr" \
  timeout 90 "$binary" --load "$tmp_dir/fallback.el" \
  </dev/null 2>"$tmp_dir/fallback.stderr")
[[ "$fallback_result" == '(7 9 0 "ordinaryerr" t 4 9)' ]] || {
  printf 'call-process-file: fallback result mismatch: %s\n' "$fallback_result" >&2
  cat "$tmp_dir/fallback.stderr" >&2
  exit 1
}
[[ ! -s "$tmp_dir/fallback.stderr" ]] || {
  echo "call-process-file: fallback wrote unexpected stderr" >&2
  cat "$tmp_dir/fallback.stderr" >&2
  exit 1
}
[[ "$(od -An -tx1 -v "$direct_file" | tr -d ' \n')" == ff000d0a45 ]] || {
  echo "call-process-file: (:file FILE) did not truncate/write merged raw bytes" >&2
  od -An -tx1 -v "$direct_file" >&2
  exit 1
}
[[ "$(cat "$split_stdout")" == OUT && "$(cat "$split_stderr")" == ERR ]] || {
  echo "call-process-file: split (:file FILE) stdout/stderr routing failed" >&2
  exit 1
}
[[ "$(cat "$tmp_dir/home/named-out")" == homeerr && \
   "$(cat "$tmp_dir/home/split-out")" == OUT && \
   "$(cat "$tmp_dir/named-err")" == ERR && \
   ! -e "$tmp_dir/named-out" && ! -e "$tmp_dir/home/named-err" ]] || {
  echo "call-process-file: fallback did not expand file/stdout paths with GNU HOME/cwd rules" >&2
  exit 1
}
[[ ! -e "$tmp_dir/reject.stdout" && ! -e "$tmp_dir/reject.stderr" ]] || {
  echo "call-process-file: rejected nested stderr file destination had side effects" >&2
  exit 1
}

gnu_direct="$tmp_dir/gnu.direct.bin"
gnu_split_stdout="$tmp_dir/gnu.split.stdout"
gnu_split_stderr="$tmp_dir/gnu.split.stderr"
printf stale > "$gnu_direct"
printf stale > "$gnu_split_stdout"
printf stale > "$gnu_split_stderr"
cat > "$tmp_dir/gnu-probe.el" <<'ELISP'
;;; -*- lexical-binding: t; -*-
(let ((default-directory (getenv "CALL_PROCESS_CWD")))
  (let* ((direct-status
        (call-process "sh" nil (list :file (getenv "CALL_PROCESS_DIRECT_FILE")) nil
                      "-c" "printf '\\377\\000\\r\\n'; printf E >&2; exit 7"))
       (split-status
        (call-process "sh" nil
                      (list (list :file (getenv "CALL_PROCESS_SPLIT_OUT"))
                            (getenv "CALL_PROCESS_SPLIT_ERR"))
                      nil "-c" "printf OUT; printf ERR >&2; exit 9"))
       (buffer-status
        (call-process "sh" nil "proc44-gnu-ordinary-buffer" nil
                      "-c" "printf ordinary; printf err >&2"))
       (buffer-output
        (with-current-buffer "proc44-gnu-ordinary-buffer" (buffer-string)))
       (nested-stderr-rejected
        (condition-case nil
            (progn
              (call-process "sh" nil
                            (list t (list :file (getenv "CALL_PROCESS_REJECT_ERR")))
                            nil "-c" "printf should-not-run")
              nil)
          (wrong-type-argument t)))
       (home-file-status
        (call-process "sh" nil (list :file "~/named-out") nil
                      "-c" "printf home; printf err >&2; exit 4"))
       (split-home-file-status
        (call-process "sh" nil
                      (list (list :file "~/split-out") "named-err") nil
                      "-c" "printf OUT; printf ERR >&2; exit 9")))
    (princ (format "%S" (list direct-status split-status buffer-status
                               buffer-output nested-stderr-rejected
                               home-file-status split-home-file-status)))))
ELISP
gnu_result=$(HOME="$tmp_dir/gnu-home" TMPDIR="$tmp_dir" \
  CALL_PROCESS_CWD="$tmp_dir/gnu-cwd/" \
  CALL_PROCESS_DIRECT_FILE="$gnu_direct" \
  CALL_PROCESS_SPLIT_OUT="$gnu_split_stdout" \
  CALL_PROCESS_SPLIT_ERR="$gnu_split_stderr" \
  CALL_PROCESS_REJECT_ERR="$tmp_dir/gnu.reject.stderr" \
  timeout 60 "$emacs" --batch -Q -l "$tmp_dir/gnu-probe.el" \
  </dev/null 2>"$tmp_dir/gnu-probe.stderr")
[[ "$gnu_result" == '(7 9 0 "ordinaryerr" t 4 9)' ]] || {
  printf 'call-process-file: GNU 31.1 oracle result mismatch: %s\n' "$gnu_result" >&2
  cat "$tmp_dir/gnu-probe.stderr" >&2
  exit 1
}
[[ "$(od -An -tx1 -v "$gnu_direct" | tr -d ' \n')" == ff000d0a45 ]] || {
  echo "call-process-file: GNU (:file FILE) raw merge semantics changed" >&2
  exit 1
}
[[ "$(cat "$gnu_split_stdout")" == OUT && "$(cat "$gnu_split_stderr")" == ERR ]] || {
  echo "call-process-file: GNU split (:file FILE) stdout/stderr semantics changed" >&2
  exit 1
}
[[ "$(cat "$tmp_dir/gnu-home/named-out")" == homeerr && \
   "$(cat "$tmp_dir/gnu-home/split-out")" == OUT && \
   "$(cat "$tmp_dir/gnu-cwd/named-err")" == ERR && \
   ! -e "$tmp_dir/gnu-cwd/named-out" && ! -e "$tmp_dir/gnu-home/named-err" ]] || {
  echo "call-process-file: GNU file destination path oracle mismatch" >&2
  exit 1
}
[[ ! -e "$tmp_dir/gnu.reject.stderr" && ! -s "$tmp_dir/gnu-probe.stderr" ]] || {
  echo "call-process-file: GNU nested stderr grammar unexpectedly accepted" >&2
  cat "$tmp_dir/gnu-probe.stderr" >&2
  exit 1
}

source="$tmp_dir/fixture.el"
artifact="$tmp_dir/fixture.elc"
cat > "$source" <<'ELISP'
(defun proc44-call-process-file-fixture () 'proc44-call-process-file-loaded)
(provide 'proc44-call-process-file-fixture)
ELISP

HOME="$tmp_dir/home" TMPDIR="$tmp_dir" timeout 180 \
  "$binary" compile-elisp-artifact --kind elc --input "$source" --output "$artifact" \
  </dev/null >"$tmp_dir/compile.stdout" 2>"$tmp_dir/compile.stderr"
[[ -s "$artifact" && -s "$artifact.manifest.el" ]] || {
  echo "call-process-file: artifact CLI omitted the ELC or manifest" >&2
  cat "$tmp_dir/compile.stdout" "$tmp_dir/compile.stderr" >&2
  exit 1
}
[[ ! -s "$tmp_dir/compile.stderr" ]] || {
  echo "call-process-file: artifact CLI wrote unexpected stderr" >&2
  cat "$tmp_dir/compile.stderr" >&2
  exit 1
}

loaded=$(HOME="$tmp_dir/home" TMPDIR="$tmp_dir" timeout 30 \
  "$emacs" --batch -Q -l "$artifact" \
  --eval '(princ (proc44-call-process-file-fixture))' \
  </dev/null 2>"$tmp_dir/gnu.stderr")
[[ "$loaded" == proc44-call-process-file-loaded && ! -s "$tmp_dir/gnu.stderr" ]] || {
  printf 'call-process-file: GNU Emacs did not load and call the generated ELC (got %s)\n' "$loaded" >&2
  cat "$tmp_dir/gnu.stderr" >&2
  exit 1
}

echo "call-process-file: PASS (fallback matches GNU raw/merge/split/buffer semantics; CLI ELC+manifest; GNU Emacs 31.1 load/call)"
