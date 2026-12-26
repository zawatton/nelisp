# Tools that show what the native code does

Three commands in `tools/ai/`.  All run from the repository root against the
built runtime (`target/nelisp-dynamic`, else `target/nelisp`) and its dump
(`build/nemacs-runtime.dump`).  Each has `--help`.

## native-profile.py: instructions per operation, by function name

    python3 tools/ai/native-profile.py '(string-pad "a" 5)' [-n 1000] [--setup FORM]

The form runs N times in a byte-compiled loop (optimizer off, so constant
forms are not folded away) under `valgrind --tool=callgrind`, or `perf` when
valgrind is missing.  A second run with an empty loop is subtracted.

| kind     | what the address is                                                  |
|----------|----------------------------------------------------------------------|
| fxir     | a baked Lisp function (`nc_ID`, `nc_d_ID`), shown with its Lisp name |
| builtin  | a builtin's arm (`nl_apply_builtin_leaf_K_w`) or a `bf_*` function   |
| bytecode | the byte-code engines (`wf_bytecode_*`, `wf_vmproto_*`)              |
| unit     | any other native Lisp unit of the image, with its source file        |
| other    | runtime-generated code, shared libraries                             |

Callgrind itself names none of the runtime's addresses; the names come from
the binary's symbol table, the image's `nelisp-nc--table` and the sources, so
the binary does not change.  Functions the runtime generates while it runs have
no symbol and are summed as "runtime-generated code".

Two runs differ by a few thousand instructions, so raise `-n` for cheap forms.
Counts are local evidence only; the owner's machine decides about speed.  The
`perf` path samples (`instructions:u`) and has never been run or tested: `perf`
was not installed where the tool was written.

Test: `python3 test/native-profile-test.py`.

## image-owner.el: which definition of a function lives in the image

    emacs --batch -Q -l tools/ai/image-owner.el NAME

For NAME and each wrapper below it (alias, advice, a private original such as
`PACKAGE--native-NAME`) it prints:

- how the image runs it: builtin, native unit (FXIR row or leaf template),
  byte code, word VM byte code, or interpreted source;
- the source file of the version in the image, and the evidence: an equal
  body, the image's load history, or an equal first docstring line.  Two marks
  mean the evidence cannot separate the two definitions.  "unknown" often
  means that the dump is older than the sources;
- every definition of the name under `lisp/`, `packages/`, `scripts/` and
  `vendor/`, with the conditions that guard it;
- the native row, and whether the image runs it.

Definitions that a generator builds with backquote are not found, and the
conditions are read from the source, not evaluated.

Test: `ert` on `test/image-owner-test.el`.

## build-and-check.py: build, bake, run rows, list only new failures

    python3 tools/ai/build-and-check.py --save-base      # keep the current runtime as the base
    python3 tools/ai/build-and-check.py --row par-NAME   # named rows (repeatable)
    python3 tools/ai/build-and-check.py                  # all rows, one shard per CPU

Stages: build (`make standalone-reader-dynamic`, forced unless `--no-force`),
bake (`bake-runtime-dump`), rows, base.  The first failing stage ends the run
with its last 20 log lines.  `--no-build` and `--no-bake` skip a stage.

The base is a second binary with its dump, taken from `build/base/` or from
`--base-binary` and `--base-dump`.  Only the rows that fail on the new dump are
run on the base.  A new failure passes there and still fails when run again
alone; a row that passes alone is reported as load flakiness.  Without a base
every failure is listed.  Logs and evidence are in `build/build-and-check/`.

Exit code: 0 no new failure, 1 new failures, 2 a stage failed or wrong use.

Test: `python3 test/build-and-check-test.py`.
