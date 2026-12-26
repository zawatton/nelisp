# cxcmd1 handoff

## Counts

- Bounded text batch: 41 compared, 41 equal
- One-prompt commands need stdin lines for GNU native readers; the sweep answer wrappers now print the same prompt for runtime Lisp readers. `conf-space-keywords`, `define-global-abbrev`, and `define-mode-abbrev` match with prepared prompt answers. Prompt placeholders such as `%s` now receive earlier interactive arguments.
- Filtered census: 2,395 compared, 1,753 equal, 642 left; 61 additional match-data differences (including 20 file and buffer commands) cleared by preserving interactive-argument evaluation; one harness fixture difference cleared; tabulated-list column commands and two package-command differences also cleared, and 43 commands skipped for process, network, file, window-system, or unavailable optional-build requirements.
- Left = 518 output differences plus 124 process failures
- Fixed commands: 211 (33 command fixes from earlier items; 35 comparisons resolved by preserving match data through `require`; 62 resolved by preserving match data during autoload file loading; `display-time-mode` now succeeds with GNU's dynamic time variables; `package-initialize` preserves match data around activation; `cycle-spacing` preserves match data)
- GNU command universe discovered: 3,121
- Safety-skipped commands: 726, listed by name and reason in tools/ai/command-sweep-skipped.tsv
- Remaining first differing line per command: tools/ai/command-sweep-differences.tsv
- Process failures and GNU/runtime exit codes: tools/ai/command-sweep-process-failures.tsv


## Confirmed fixes and rows

- Interactive argument parsing preserves match data: par-cxcmd1-interactive-match-data (2 rows)
- Indirect clones retain the source buffer mark: par-cxcmd1-clone-indirect-mark (1 row).
- The harness records messages from `*Messages*` when a command bypasses Lisp `message`; this clears four macro-command differences.
- `copy-to-buffer` now gets a separate destination buffer in the fixture, so it can copy the chosen region without erasing its source.
- Contextual emacs-lisp-mode fixture gives GNU transpose-sexps behavior: par-cxcmd1-transpose-sexps-fixture (1 row).
- Word transposition preserves match data: par-cxcmd1-transpose-match-data (1 row)
- Interactive code G reads an optionally new file name (covers add-name-to-file and make-symbolic-link): par-cxcmd1-interactive-code-G (1 row)
- Interactive code z reads a coding-system name: par-cxcmd1-interactive-code-z (1 row); six of eight affected safe commands now match; encode/decode-coding-region point/mark regression row passes with the owner definition loaded from the prelude source.
- Invalid base64 region is rejected without mutation: par-cxcmd1-base64-invalid (1 row)
- Base64 encode/decode preserve GNU point and mark positions: par-cxcmd1-base64-region-point-mark (2 rows).
- Word search with a prepared answer: par-cxcmd1-word-search-answer (1 row)
- Conf Space keyword prompt with prepared answer: par-cxcmd1-conf-space-keywords-answer (1 row)
- Interactive prompt formatting with prior string arguments: par-cxcmd1-interactive-prompt-format (1 row)
- abort-recursive-edit outside a recursive edit signals GNU's user-error: par-cxcmd1-abort-recursive-edit (1 row)
- Typed face-name answer in the harness clears 13 invalid-answer false differences; two face commands still expose a match-data buffer difference.
- Deterministic user and mail variables clear the add-change-log-entry environment difference and keep host identity out of harness output. The harness also accepts per-command buffer text, point, and mark overrides.
- Interactive argument evaluation preserves match data: par-cxcmd1-interactive-eval-match-data (1 row); package command wrapper preserves match data: par-cxcmd1-package-autosuggest-match-data (1 row). `package-autosuggest` and `package-report-bug` now compare equal.
- `tabulated-list-narrow-current-column` and `tabulated-list-widen-current-column` preserve match data: `par-cxcmd1-tabulated-list-match-data` (1 row).
- `read-color` preserves match data across color completion: `par-cxcmd1-read-color-match-data` (1 row).
- `ffap-next` and `minibuffer-insert-file-name-at-point` preserve match data: `par-cxcmd1-file-command-match-data` (1 row).
- Four read-only timeclock status commands preserve match data: `par-cxcmd1-timeclock-match-data` (1 row).
- The sweep now creates a separate target buffer and prints GNU-style default buffer prompts for `read-buffer`; `prepend-to-buffer` matches with the prepared fixture: `par-cxcmd1-prepend-to-buffer-fixture` (1 row).
- `halfwidth-word` now converts its temporary marker bounds before `translate-region`: `par-cxcmd1-halfwidth-word-markers` (1 row).
- `key-translate-remove` initializes an empty per-keyboard translation char-table before listing mappings: `par-cxcmd1-key-translate-empty-table` (1 row).
- `fetch-bytecode` is GNU 31.1’s obsolete interactive alias to `ignore`: `par-cxcmd1-fetch-bytecode-alias` (1 row).

Each row passes when its changed Lisp definition is loaded over the prebuilt runtime. GNU .gnu files were generated with C.UTF-8 and UTC from /tmp.

## Sweep fixture follow-up

- `command-sweep--prepare-scratch` now matches GNU batch startup by switching the runtime's pre-created `*scratch*` buffer from `fundamental-mode` to `lisp-interaction-mode`. A parallel 15-command rerun found 14 exact matches; `merge-frames` is now in the window-system skip list because GNU errors on the sole batch frame while the runtime no-ops.
- `string-match-p` now wraps the runtime matcher in `save-match-data`; the direct predicate and `custom-load-symbol` regression row passes. Some mode commands still leak match data while autoloading implementation files. A trace found the final write during `autoload-do-load` of `jka-compr.el`, `cus-load.el`, and `cus-start.el`; inspect the native load queue before choosing a runtime owner fix.
- Apropos benchmark correction: with GNU `apropos.el` loaded and the sweep answer used, runtime finishes in about 14.6 seconds while GNU finishes in about 0.58 seconds. This is a performance difference, not a persistent hang at 20 seconds; the 2-second sweep limit still classifies it as a process failure.

## Twice-failed step

- apropos-command and apropos-function time out in the runtime at both 2 seconds and 15 seconds while GNU finishes. Minimal fixture: the sweep text buffer, prefix nil, pattern answer "a". The runtime emits no useful result for apropos-command; apropos-function prints missing-library notices for pcase/cl-macs before timing out. A 20-second attempt that added GNU lisp and emacs-lisp directories to runtime `load-path` and loaded GNU `apropos.el` printed the help header but still timed out.
- GNU source is lisp/apropos.el. Next inspect the runtime autoload/load path and missing bootstrap libraries, then measure `apropos-internal` over the runtime symbol table before choosing between adding the GNU libraries or implementing the runtime owner.

- `checkdoc-interactive` and `checkdoc-message-interactive` still differ after two focused reruns. Minimal fixture: default sweep text, text-mode, prefix nil. GNU leaves `alpha beta\ngamma delta\n`, point 1, mark 6, and text-mode; runtime leaves an empty buffer, no mark, and lisp-interaction-mode. Removing scratch preparation changes runtime to fundamental-mode but still leaves the buffer empty. Inspect why the runtime command acts on a different buffer before attempting a fix.
## Next step
- `isearch-edit-string` and related isearch commands are blocked by harness setup after two attempts: first `isearch-mode` in an unrelated temp buffer signaled `move-to-window-line called from unrelated buffer`; second setup in the selected buffer blocked waiting for input/EOF before the command. Minimal case is `isearch-exit` with default text-mode text and prefix nil. Next prepare a real selected window/buffer and a finite active search state, then rerun the individual command.
- `whitespace-toggle-options` currently differs at `TEXT`: GNU retains the default text while runtime reports an empty `*scratch*` in `lisp-interaction-mode`. Since source toggles `whitespace-mode` in the current buffer, first verify current-buffer restoration around runtime mode activation before changing whitespace code.

Current census: 2,395 compared, 1,753 equal, 642 left; 518 output differences plus 124 process failures; 726 skipped; 213 fixed commands. The interactive `R` region code now returns marker bounds and `unfill-paragraph` matches GNU. `sort-columns` remains in the census because its focused runner uses the older prebuilt process implementation. Next investigate the saved checkdoc/isearch cases and the command-loop match-data cluster. Apropos remains a timeout.