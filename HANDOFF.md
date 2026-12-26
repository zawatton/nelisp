# Handoff: cloud/native1 (recorded differences that need native work)

Base: lane/cloud-base-r188b, with lane/cloud-base-r188c merged (2bbb12e7). One WIP commit on top holds everything.

## Done and verified
Binary built from this tree plus an image baked from it; the last edit (control-character search in
files-standalone-buffer.el) came after that bake and was checked by loading the source.
- Port of coding.c: packages/emacs-lib-core/src/emacs-cc-coding-5.el (converters, regions), -6.el (detectors);
  -4.el dispatches; emacs-coding-systems.el and the old heuristics in -1/-2/-3 are gone.
- Reading and writing files (files-standalone-buffer.el): detection, cookies, BOMs, fileio.c
  `choose_write_coding_system` through the real `select-safe-coding-system`.
- Startup coding defaults for a UTF-8 locale: scripts/nemacs-runtime-dump-reinit.el.
- Native (scripts/nelisp-standalone-build.el, `bf_string_own_word`): string-to-multibyte and its kin answered a
  temporary view for an unchanged string, so byte-compiled code lost text properties put on it.
- Rows equal to GNU: par-coding-cjk 663, -utf-16 234, -region 1906, -detect 2937, -encodable 144, -charset 563,
  par-codecs-eol 853, par-file-coding-detect 1117, par-file-coding-write 724, par-file-eol 478, par-subprocess 117.
- PASS: unsafe-inventory, ns-inventory, ns-gate, native-inventory, reader-surface-audit, emacs-compat (the last
  three ran before the final edits). Baselines raised with reasons in the files.
- known-defects.md: the three coding entries and insert-file-contents-cut-character removed; what is left of them is
  the new entry coding-conversion-leftovers.

## Half done
- Processes: test/par-process-coding.el/.gnu are written, 142 of 296 rows differed when last counted; no fix yet.
  Causes: `nelisp-process-read-output` without RAW drops bytes; chunks are decoded one by one with no carry-over;
  call-process and make-process ignore process-coding-system-alist and default-process-coding-system; the used coding
  is not stored back in the process (process.c read_process_output_set_last_coding_system).
  Files: emacs-process.el (native-drain-output, native-drain-stderr, standalone-run, standalone-call-process,
  call-process-region, make-process, process-send-string), emacs-process-coding.el.
  Design: read raw; keep a per-process state [undecoded tail, ISO-2022 state]; let the decoders return the tail when
  `emacs-cc-coding-5--more` is non-nil (today only the ISO encoder uses it, to leave out the last reset).
- Not started; probes and findings: autosave-modified-flag, delete-char with kill, case-conversion bounds (o1.el),
  let-bound debugger and debug-on-next-call (o2.el), keyboard macros (o3.el), nesting limit in native walks
  (o4.el, never run), call-process-directory-program.

## Open failures
- packages/emacs-lib-core/test/files-coding-test.el inside the runtime: 2 of 7 fail (host Emacs: 5 pass, 2 skipped).
  `detection` expects iso-2022-jp and gets iso-2022-7bit: it stubs `files--japanese-p`, but the priorities come from
  the language environment. `unknown-bytes-are-kept` saves raw bytes with a coding system that lacks them, which now
  asks for a coding system, as GNU does. Both look like old expectations; the tests are not adapted.
- Fail on a clean checkout of the base with the same binary too: par-regexp-category-program,
  -class-word-entry, -set-classes, -unicode-vm, par-regexpopt-native-providers, par-alloc-io-load,
  par-r99-file-errno, par-r96-dired-timestamps. par-selfinsert(-hooks) also fail on the prebuilt pair.
- Not updated: docs/emacs-compat-table.txt (`make emacs-compat-table`), tools/ai/selfgate/tier-baseline.tsv or
  tier-allow.txt for the deleted functions. `emacs-cc-coding-3--eol-decode` has no caller left.
- Not run: lisp-byte-compile, preflight.sh, tier-check, ERT other than files-coding-test.el.

## Exact next step
Adapt the two ERT tests, regenerate the compat table, bake and run the rows, then do the process item above.

## Commands that worked (scripts in handoff-native1/, written for /tmp/w: `mkdir -p /tmp/w; cp handoff-native1/* /tmp/w`)
- Build, about 5 to 18 min: `make standalone-reader-dynamic NELISP_BUILD_EMACS=emacs NELISP_STANDALONE_FORCE_REBUILD=1`
- Bake, about 3 min: `/tmp/w/bake.sh` (BIN=binary); image in /tmp/w/build.
- `/tmp/w/rows.sh ROW...` runs rows, `rd.sh ROW [N]` shows the differences, `gen.sh ROW` writes the .gnu from GNU.
- `. /tmp/w/ls.sh` makes rows.sh load the edited sources over the image, so no bake is needed.
- `gnu.sh FILE` and `rn.sh FILE [ABSOLUTE-SOURCE...]` run one file in GNU and in the new image.

## Traps
- Editing any source during a bake fails it ("bake inputs changed during replay") and the old image stays in place.
  Look for BAKE-FAILED and the date of the dump.
- The first bake in a fresh checkout fails the same way, because it writes .elc files; run it again.
- Old and new binaries and images do not mix. Loaded source can pass where baked byte code fails.
- GNU itself crashes on encode-sjis-char of a character it cannot encode.
- Files saved as iso-2022-jp without a final newline end without the reset sequence: that is GNU's behaviour.
- Regexps over large unibyte text are slow (10 to 20 ms for 780 KB); `string-search` takes 0.09 ms.
