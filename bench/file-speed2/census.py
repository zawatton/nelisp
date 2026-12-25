#!/usr/bin/env python3
"""Run the Step 1 census with generated fixtures. Requires GNU Emacs 31.1 and strace."""
import argparse
import collections
import csv
import json
import os
from pathlib import Path
import re
import statistics
import subprocess
import tempfile

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("gnu", type=Path)
parser.add_argument("nelisp", type=Path)
parser.add_argument("output", type=Path)
parser.add_argument("--dump", type=Path, help="r58 nemacs-runtime.dump from make bake-runtime-dump")
parser.add_argument("--runtime", choices=("GNU", "NeLisp"), action="append")
parser.add_argument("--tier", choices=("tree", "bytecode"), action="append")
parser.add_argument("--row", help="only run operations matching this regular expression")
args = parser.parse_args()
args.output.mkdir(parents=True, exist_ok=True)
gnu, nelisp = args.gnu.resolve(), args.nelisp.resolve()
quote = lambda value: json.dumps(str(value), ensure_ascii=False)

with tempfile.TemporaryDirectory(prefix="fs2-") as temp:
    root = Path(temp)
    cases = []
    env = dict(os.environ, HOME=temp, XDG_CONFIG_HOME=temp, XDG_CACHE_HOME=temp,
               XDG_DATA_HOME=temp, GIT_CONFIG_NOSYSTEM="1", LC_ALL="C.UTF-8")
    env.pop("EMACSLOADPATH", None)
    def path(name):
        return quote(root / name)

    def case(name, op, count=300, before="nil", after="nil"):
        cases.append((name, op, count, before, after))

    (root / "café.el").write_text(";; fixture\n", encoding="utf-8")
    (root / "plain.el").write_text(";; fixture\n", encoding="utf-8")
    (root / "link.el").symlink_to("café.el")
    deep = Path("deep", *[f"d{i}" for i in range(10)])
    (root / deep).mkdir(parents=True)
    (root / deep / "link.el").symlink_to(Path(*([".."] * 11), "café.el"))
    (root / "old").touch()
    os.utime(root / "old", (1, 1))
    (root / "unreadable").touch(mode=0)
    (root / "d300").mkdir()
    (root / "d10000").mkdir()
    (root / "tree").mkdir()
    (root / "tree2000").mkdir()
    for i in range(100):
        (root / "tree" / str(i)).mkdir()
        if i < 20:
            (root / "tree2000" / str(i)).mkdir()
    for i in range(10000):
        name = f"f{i:05d}." + ("txt" if i % 2 else "dat")
        (root / "d10000" / name).touch()
        (root / "tree" / str(i // 100) / name).touch()
        if i < 2000:
            (root / "tree2000" / str(i // 100) / name).touch()
        if i < 300:
            (root / "d300" / name).touch()
    (root / "visit").mkdir()
    (root / "visit" / "sample.txt").write_text("a café\n" * 1000, encoding="utf-8")
    subprocess.run(["git", "init", "-q", str(root / "visit")], env=env, check=True)
    subprocess.run(["git", "-C", str(root / "visit"), "add", "sample.txt"], env=env, check=True)
    (root / "tree" / ".marker").touch()
    (root / "feature-fixture.el").write_text(";;; -*- lexical-binding: t; -*-\n(provide 'feature-fixture)\n")
    gnu_base = [str(gnu), "-Q", "--batch"]
    subprocess.run(gnu_base + ["-f", "batch-byte-compile", str(root / "feature-fixture.el")],
                   cwd=root, env=env, check=True)
    f = path("café.el")
    missing = path("missing")
    case("expand-ascii-relative", f'(expand-file-name "plain.el" {path("")})')
    case("expand-ascii-absolute", f'(expand-file-name {path("plain.el")})')
    case("expand-relative-simple", f'(expand-file-name "café.el" {path("")})')
    case("expand-relative", f'(expand-file-name "./sub/../café.el" {path("")})')
    case("expand-tilde", '(expand-file-name "~/café.el")')
    case("expand-tilde-parent", '(expand-file-name "~/..")')
    case("file-name-concat", f'(file-name-concat {path("tree/0")} "f00000.dat")')
    case("filename-regexp", '(string-match "[.][td][xa][tt]$" "f00000.dat")')
    case("expand-absolute", f"(expand-file-name {f})")
    case("truename-regular", f"(file-truename {f})")
    case("truename-symlink", f'(file-truename {path("link.el")})')
    case("truename-deep-symlink", f'(file-truename {path(deep / "link.el")})')
    case("abbreviate", f"(abbreviate-file-name {f})")
    for suffix in ("directory", "nondirectory", "extension"):
        case("name-" + suffix, f"(file-name-{suffix} {f})")
    for op in ("exists", "readable", "directory", "attributes", "modes"):
        function = "file-" + op + ("-p" if op in ("exists", "readable", "directory") else "")
        case(op + "-hit", f"({function} {path('d300') if op == 'directory' else f})")
        case(op + "-miss", f"({function} {missing})")
    case("readable-mode-000", f'(file-readable-p {path("unreadable")})')
    case("newer-than", f'(file-newer-than-file-p {f} {path("old")})')
    case("newer-than-missing", f"(file-newer-than-file-p {f} {missing})")
    for full in (False, True):
        for match in (False, True):
            for nosort in (False, True):
                opts = ["t" if full else "nil", '"[.]txt$"' if match else "nil",
                        "t" if nosort else "nil"]
                label = f"dir300-f{int(full)}-m{int(match)}-n{int(nosort)}"
                case(label, f'(directory-files {path("d300")} {" ".join(opts)})', 30)
    case("completion300", f'(file-name-all-completions "" {path("d300")})', 30)
    case("dir10000", f'(directory-files {path("d10000")})', 5)
    case("recursive2000", f'(directory-files-recursively {path("tree2000")} "[.][td][xa][tt]$")', 5)
    case("recursive10000", f'(directory-files-recursively {path("tree")} "[.][td][xa][tt]$")', 3)
    out = path("out")
    for size, count in ((10240, 20), (1048576, 5), (10485760, 3)):
        name = f"io-{size}"
        chunk = "café\n".encode()
        repeats, remainder = divmod(size, len(chunk))
        (root / name).write_bytes(chunk * repeats + b"x" * remainder)
        for mode, coding in (("raw", "no-conversion"), ("decoded", "utf-8-unix")):
            setup = f"(census-buffer {'nil' if mode == 'raw' else 't'})"
            case(f"read-{mode}-{size}",
                 f"(let ((coding-system-for-read '{coding}))"
                 f" (insert-file-contents {path(name)}))",
                 count, setup, "(kill-buffer census-buffer)")
            prep = (f"(progn {setup} (let ((coding-system-for-read '{coding}))"
                    f" (insert-file-contents {path(name)})))")
            case(f"write-{mode}-{size}",
                 f"(let ((coding-system-for-write '{coding}))"
                 f" (write-region (point-min) (point-max) {out} nil 'silent))",
                 count, prep, "(kill-buffer census-buffer)")
    for mode, coding, multibyte in (("raw", "no-conversion", "nil"),
                                        ("decoded", "utf-8-unix", "t")):
        op = (f"(let ((coding-system-for-read '{coding}))"
              f" (insert-file-contents {path('io-10240')}))")
        case("read-" + mode + "-10240-with-buffer",
             f"(unwind-protect (progn (census-buffer {multibyte}) {op})"
             " (kill-buffer census-buffer))", 20)
    case("read-decoded-dos-10240",
         f"(let ((coding-system-for-read 'utf-8-dos)) (insert-file-contents {path('io-10240')}))",
         20, "(census-buffer t)", "(kill-buffer census-buffer)")
    raw_multibyte = (f"(let ((coding-system-for-read 'no-conversion))"
                     f" (insert-file-contents {path('io-1048576')}))")
    case("read-raw-multibyte-1048576", raw_multibyte,
         5, "(census-buffer t)", "(kill-buffer census-buffer)")
    case("read-raw-multibyte-profile", raw_multibyte, 5,
         "(progn (census-buffer t) (census-install-read-profile))",
         "(progn (census-uninstall-profile) (kill-buffer census-buffer))")
    for mode, coding, multibyte in (("raw", "no-conversion", "nil"),
                                        ("decoded", "utf-8-unix", "t")):
        src = path("io-10240")
        prep = (f"(progn (census-buffer {multibyte})"
                f" (let ((coding-system-for-read '{coding})) (insert-file-contents {src}))"
                " (setq census-payload (buffer-string)) (kill-buffer census-buffer))")
        op = (f"(unwind-protect (progn (census-buffer {multibyte}) (insert census-payload)"
              f" (let ((coding-system-for-write '{coding}))"
              f" (write-region (point-min) (point-max) {out} nil 'silent)))"
              " (kill-buffer census-buffer))")
        case("write-" + mode + "-10240-with-buffer", op, 20, prep)
    case("with-temp-buffer", "(with-temp-buffer nil)")
    case("buffer-lifecycle", "(unwind-protect (census-buffer t) (kill-buffer census-buffer))")
    visit = path("visit/sample.txt")
    case("find-file", f"(find-file-noselect {visit})", 15, "nil",
         "(when (bufferp census-result) (kill-buffer census-result))")
    case("find-file-profile", f"(find-file-noselect {visit})", 15,
         "(census-install-profile)",
         "(progn (census-uninstall-profile) (when (bufferp census-result) (kill-buffer census-result)))")
    case("find-file-no-vc", f"(let ((vc-handled-backends nil)) (find-file-noselect {visit}))",
         15, "nil", "(when (bufferp census-result) (kill-buffer census-result))")
    case("find-file-no-vc-profile",
         f"(let ((vc-handled-backends nil)) (find-file-noselect {visit}))",
         15, "(census-install-profile)",
         "(progn (census-uninstall-profile) (when (bufferp census-result) (kill-buffer census-result)))")
    case("copy", f"(copy-file {f} {out} t)", 30)
    case("rename", f"(rename-file {out} {path('renamed')} t)", 30,
         f"(copy-file {f} {out} t)")
    case("delete", f"(delete-file {out})", 30, f"(copy-file {f} {out} t)")
    case("mkdir", f"(make-directory {path('newdir')})", 30, "nil",
         f"(delete-directory {path('newdir')})")
    case("temp-name", f'(make-temp-name {path("tmp-")})')
    case("temp-file-plus-delete", f'(delete-file (make-temp-file {path("tmp-")}))', 30)
    case("temp-file", f'(make-temp-file {path("tmp-")})', 30, "nil",
         "(when (stringp census-result) (delete-file census-result))")
    case("locate-dominating", f'(locate-dominating-file {path("tree/0/")} ".marker")')
    case("locate-library", '(locate-library "feature-fixture")')
    case("require-new", "(require 'feature-fixture)", 50, "nil",
         "(setq features (delq 'feature-fixture features))")
    case("load-resolved-elc", f'(load {path("feature-fixture.elc")} nil t t)', 50)
    case("handler-match", """(let ((file-name-handler-alist census-handlers))
          (find-file-name-handler "/census:host:/f" 'file-exists-p))""")
    case("handler-local-miss", f"(find-file-name-handler {f} 'file-exists-p)")
    for name, op in (("expand", f'(expand-file-name {path("plain.el")})'),
                     ("exists-miss", f"(file-exists-p {missing})"),
                     ("attributes", f"(file-attributes {f})"),
                     ("dir300", f'(directory-files {path("d300")})'),
                     ("dir300-nosort", f'(directory-files {path("d300")} nil nil t)'),
                     ("handler-miss", f"(find-file-name-handler {f} 'file-exists-p)")):
        case("startup-handlers-" + name, f"(let ((file-name-handler-alist census-startup-handlers)) {op})",
             30 if name.startswith("dir300") else 300)
    case("timer-floor", "nil")

    if args.row:
        cases = [row for row in cases if re.search(args.row, row[0])]
        if not cases:
            parser.error("--row matched no operations")
    definitions = []
    for index, (name, op, count, before, after) in enumerate(cases):
        definitions.append(f"""(defun census-call-{index} () {op})
(defun census-run-{index} ()
  (census-run {quote(name)} {count} 'census-call-{index}
              (lambda () {before}) (lambda () {after})))""")
    ops = root / "ops.el"
    ops.write_text(""";;; -*- lexical-binding: t; -*-
(defvar census-result)
(defvar census-buffer)
(defvar census-handlers)
(defvar census-startup-handlers)
(defvar census-payload)
(defvar vc-handled-backends)
(declare-function census-install-read-profile "driver" ())
(declare-function census-run "driver" (name count op before after))
(declare-function census-buffer "driver" (multibyte))
(declare-function census-install-profile "driver" ())
(declare-function census-uninstall-profile "driver" ())
""" + "\n".join(definitions) + "\n")
    subprocess.run(gnu_base + ["-f", "batch-byte-compile", str(ops)],
                   env=env, cwd=root, check=True)
    driver = root / "driver.el"
    driver.write_text(r''';;; -*- lexical-binding: nil; -*-
(defvar census-result nil)
(defvar census-payload nil)
(defvar census-buffer nil)
(defvar census-phase nil)
(defvar census-originals nil)
(defvar census-in-phase nil)
(defvar census-trace nil)
(defvar census-case nil)
(defvar census-clock-scale 1e6)
(defalias 'census-now
  (if (fboundp 'nelisp--monotonic-ns)
      (progn (setq census-clock-scale 0.001) 'nelisp--monotonic-ns)
    'float-time))
(setq default-directory "__ROOT__/" temporary-file-directory "__ROOT__/")
(setq load-path (cons default-directory load-path))
(defvar census-handlers
  (list '("^/census:" . census-fake-handler)))
(setq enable-local-variables nil enable-local-eval nil
      create-lockfiles nil auto-save-default nil make-backup-files nil)
(when (fboundp 'require)
  (require 'vc nil t)
  (require 'vc-git nil t))
(defvar census-startup-handlers file-name-handler-alist)
(setq file-name-handler-alist nil)
(defun census-buffer (multibyte)
  (setq census-buffer (generate-new-buffer " *census*"))
  (set-buffer census-buffer)
  (buffer-disable-undo)
  (set-buffer-multibyte multibyte))
(defun census-marker (type label)
  (file-exists-p (concat "__ROOT__/__CENSUS_" type "_" label "__")))
(defun census-phase-call (label original args)
  (if (memq label census-in-phase)
      (apply original args)
    (let ((census-in-phase (cons label census-in-phase))
          (key (concat census-case "/" (symbol-name label))))
      (when census-trace (census-marker "begin" key))
      (let* ((start (unless census-trace (census-now)))
             (result (apply original args))
             (us (if census-trace 0.0 (* census-clock-scale (- (census-now) start)))))
        (when census-trace (census-marker "end" key))
        (push (cons label us) census-phase)
        result))))
(defun census-wrap (symbol label)
  (when (fboundp symbol)
    (let ((original (symbol-function symbol)))
      (push (cons symbol original) census-originals)
      (fset symbol (list 'lambda '(&rest args)
                         (list 'census-phase-call (list 'quote label)
                               (list 'quote original) 'args))))))
(defun census-install-profile ()
  (census-wrap 'run-hooks 'hooks)
  (census-wrap 'generate-new-buffer 'buffer-creation)
  (census-wrap 'set-auto-mode 'mode)
  (census-wrap 'insert-file-contents 'read-and-coding)
  (census-wrap 'set-auto-coding 'coding-selection)
  (census-wrap 'find-auto-coding 'coding-selection)
  (census-wrap 'after-insert-file-set-coding 'coding-metadata)
  (census-wrap 'decode-coding-string 'decode-lisp)
  (census-wrap 'files--decode-file-bytes 'decode-lisp)
  (census-wrap 'vc-backend 'vc)
  (census-wrap 'vc-refresh-state 'vc)
  (census-wrap 'vc-find-file-hook 'vc))
(defun census-install-read-profile ()
  (census-wrap 'files--read-file-text 'file-to-string)
  (census-wrap 'insert 'buffer-insertion))
(defun census-uninstall-profile ()
  (dolist (entry census-originals) (fset (car entry) (cdr entry)))
  (setq census-originals nil))
(defun census-run (name count op before after)
  (let ((census-case name)
        (i 0)
        (sum 0.0)
        (count (if census-trace 2 count))
        (census-phase nil)
        (failed nil))
    (condition-case err
        (progn
          (unless census-trace
            (dotimes (_ (if (>= count 15) 8 1))
              (funcall before)
              (setq census-result (funcall op))
              (funcall after))
            (setq census-phase nil)
            (garbage-collect))
          (while (< i count)
            (funcall before)
            (when census-trace (census-marker "begin" name))
            (if census-trace
                (setq census-result (funcall op))
              (let ((start (census-now)))
                (setq census-result (funcall op))
                (setq sum (+ sum (- (census-now) start)))))
            (when census-trace (census-marker "end" name))
            (funcall after)
            (setq i (1+ i))))
      (error (setq failed err) (census-uninstall-profile)))
    (if failed
        (princ (format "ERR\t%s\t%S\n" name failed))
      (princ (format "ROW\t%s\t%d\t%.3f\t%s\n" name count
                     (/ (* sum census-clock-scale) count)
                     (cond ((and (string-prefix-p "read-" name) (consp census-result))
                            (format "chars:%s" (cadr census-result)))
                           ((and (string-prefix-p "truename-" name) (stringp census-result))
                            (file-name-nondirectory census-result))
                           ((consp census-result) (format "list:%s" (length census-result)))
                           ((stringp census-result) "string")
                           ((bufferp census-result) "buffer")
                           (t (format "%S" census-result)))))
      (let ((totals nil))
        (setq census-phase
              (mapcar (lambda (entry)
                        (cons (intern (concat name "/" (symbol-name (car entry))))
                              (cdr entry)))
                      census-phase))
        (dolist (entry census-phase)
          (let ((current (assq (car entry) totals)))
            (if current (setcdr current (+ (cdr current) (cdr entry)))
              (push (cons (car entry) (cdr entry)) totals))))
        (dolist (entry totals)
          (princ (format "PHASE\t%s\t%d\t%.3f\t-\n" (car entry) count
                         (/ (cdr entry) count))))))))
'''.replace("__ROOT__", temp))
    subprocess.run(gnu_base + ["-f", "batch-byte-compile", str(driver)],
                   env=env, cwd=root, check=True)
    driver = driver.with_suffix(".elc")
    marker = re.compile(r"__CENSUS_(begin|end)_(.*?)__")
    syscall = re.compile(r"^(?:\d+ +)?([a-z_][a-z_0-9]*)\(")

    def trace_counts(file):
        active = {}
        observations = collections.defaultdict(list)
        last_marker = None
        with file.open(errors="replace") as stream:
            for line in stream:
                call = syscall.match(line)
                if not call:
                    continue
                token = marker.search(line)
                if token:
                    current = token.groups()
                    if current == last_marker:
                        continue
                    last_marker = current
                    edge, label = current
                    if edge == "begin":
                        active[label] = collections.Counter()
                    elif label in active:
                        observations[label].append(active.pop(label))
                    continue
                last_marker = None
                for stats in active.values():
                    stats[call[1]] += 1
                    if call[1] in ("execve", "execveat"):
                        program = re.search(r'"([^"]+)"', line)
                        if program:
                            stats["exec:" + Path(program[1]).name] += 1
        return observations

    with (args.output / "census.tsv").open("w") as data, (args.output / "syscalls.tsv").open("w") as sysdata:
        rows = csv.writer(data, delimiter="\t", lineterminator="\n")
        sysrows = csv.writer(sysdata, delimiter="\t", lineterminator="\n")
        rows.writerow(("runtime", "caller", "row", "kind", "iterations", "median_us",
                       "min_us", "max_us", "result", "syscalls_per_op"))
        sysrows.writerow(("runtime", "caller", "row", "syscall", "mean_count", "samples"))
        for runtime in args.runtime or ("GNU", "NeLisp"):
            for tier in args.tier or ("tree", "bytecode"):
                print(runtime, tier, flush=True)
                samples = collections.defaultdict(list)
                errors = {}
                tracefile = root / "trace"
                runtime_env = dict(env)
                if runtime == "NeLisp":
                    runtime_env["NELISP_HOME"] = str(nelisp.parent.parent)
                    runtime_env.pop("NELISP_FX_DISABLE", None)
                for run in range(4):
                    trace = run == 3
                    opsfile = ops if tier == "tree" else ops.with_suffix(".elc")
                    using_dump = runtime == "NeLisp" and args.dump
                    reinit = "(nemacs-runtime-dump-reinit)" if using_dump else ""
                    pin_tree = ""
                    if runtime == "NeLisp" and tier == "tree":
                        pin_tree = f"""(let ((i 0))
                          (while (< i {len(cases)})
                            (let* ((name (intern (concat "census-call-" (number-to-string i))))
                                   (fn (nelisp--closure-cons (symbol-function name)))
                                   (body (nthcdr 3 fn)))
                              (unless (eq (car fn) 'closure) (error "Expected source closure"))
                              (remhash body nelisp--fx-pending)
                              (puthash body 'none nelisp--fx-table))
                            (setq i (1+ i))))"""
                    invocation = f'''(progn {reinit} (load {quote(driver)} nil t t)
                      (load {quote(opsfile)} nil t t)
                      {pin_tree}
                      (setq census-trace {"t" if trace else "nil"})
                      (unless (eq (byte-code-function-p (symbol-function 'census-call-0))
                                  {"t" if tier == "bytecode" else "nil"})
                        (error "Unexpected caller tier"))
                      (let ((i 0)) (while (< i {len(cases)})
                        (funcall (intern (concat "census-run-" (number-to-string i))))
                        (setq i (1+ i)))))'''
                    command = gnu_base.copy() if runtime == "GNU" else [str(nelisp)]
                    if using_dump:
                        command += ["--cold-load-from", str(args.dump.resolve())]
                    command += ["--eval", invocation]
                    if trace:
                        command = ["strace", "-f", "-C", "-s", "256", "-o", str(tracefile)] + command
                    logfile = args.output / f"{runtime}-{tier}-{run}.log"
                    with logfile.open("w") as log:
                        result = subprocess.run(command, cwd=root, env=runtime_env,
                                                stdout=log, stderr=subprocess.STDOUT, timeout=900)
                    if result.returncode:
                        raise RuntimeError(f"{command[0]} exited {result.returncode}. See {logfile}")
                    if trace:
                        continue
                    for line in logfile.read_text(errors="replace").splitlines():
                        if line.startswith(("ROW\t", "PHASE\t")):
                            kind, name, count, us, answer = line.split("\t", 4)
                            samples[kind, name].append((count, float(us), answer))
                        if line.startswith("ERR\t"):
                            _, name, error = line.split("\t", 2)
                            errors[name] = error.replace(temp, "<fixture>")
                traces = trace_counts(tracefile)
                for (kind, name), values in samples.items():
                    count, _, answer = values[0]
                    times = [value[1] for value in values]
                    observed = traces.get(name, [])
                    totals = sum(observed, collections.Counter())
                    n = len(traces.get(name.split("/", 1)[0], []))
                    syscall_total = sum(total for call, total in totals.items()
                                        if not call.startswith("exec:"))
                    rows.writerow((runtime, tier, name, kind, count, statistics.median(times),
                                   min(times), max(times), answer,
                                   syscall_total / n if observed and n else "NA"))
                    if n:
                        for call, total in sorted(totals.items()):
                            sysrows.writerow((runtime, tier, name, call, total / n, n))
                for name, error in errors.items():
                    rows.writerow((runtime, tier, name, "ERR", "", "", "", "", error, "NA"))
