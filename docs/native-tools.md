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
`perf` path samples (`instructions:u`) and was only tested against a stand-in.

Test: `python3 test/native-profile-test.py`.
