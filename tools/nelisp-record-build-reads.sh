#!/bin/sh
# usage: nelisp-record-build-reads.sh DIR LOG EMACS
# Write DIR/emacs-recording, an Emacs wrapper that appends every file a
# `--batch -Q' run reads to LOG, and print the wrapper's path.
set -eu
dir=$1 log=$2 emacs=$3
mkdir -p "$dir"
cat > "$dir/record-reads.el" <<'RECORD_READS'
;;; record-reads.el -*- lexical-binding: t -*-
(let ((log (getenv "NELISP_TARBALL_READ_LOG")))
  (when log
    (defvar nelisp-tarball--hashing nil)
    ;; This one reads every vendored source only to hash it, to decide whether
    ;; a bake can be skipped.  Those reads need no file in the bundle.
    (advice-add 'nelisp-standalone-cachekey-bake-input-digest :around
                (lambda (fn &rest args)
                  (let ((nelisp-tarball--hashing t)) (apply fn args))))
    (let ((record (lambda (file)
                    (when (and (stringp file) (not nelisp-tarball--hashing))
                      (write-region (concat (expand-file-name file) "\n") nil log t 'silent)))))
      (dolist (fn '(insert-file-contents insert-file-contents-literally))
        (advice-add fn :before (lambda (file &rest _) (funcall record file))))
      (advice-add 'load :before
                  (lambda (file &rest _)
                    (when (stringp file)
                      (funcall record (locate-file file load-path (get-load-suffixes)))))))))
RECORD_READS
: > "$log"
cat > "$dir/emacs-recording" <<EMACS_RECORDING
#!/bin/sh
if [ "\$1" = --batch ] && [ "\$2" = -Q ]; then
  shift 2
  NELISP_TARBALL_READ_LOG="$log" exec "$emacs" --batch -Q -l "$dir/record-reads.el" "\$@"
fi
exec "$emacs" "\$@"
EMACS_RECORDING
chmod +x "$dir/emacs-recording"
echo "$dir/emacs-recording"
