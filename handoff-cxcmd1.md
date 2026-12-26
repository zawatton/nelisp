# cxcmd1 handoff

## Counts

- Stable text batch: 41 compared, 41 equal
- Current runtime causes fixed in source: 4 commands (delete-char, delete-backward-char, transpose-words, base64-decode-region)
- Last filtered census: 2,478 commands after window exclusions, 1,370 equal, 1,108 left (986 output differences and 122 process failures)
- The 2,478-command counts are provisional: that sweep preceded the completion/read-key answer mapping added in a97e6da71. Rerun before using them as final.
- GNU command universe discovered: 3,121
- Safety-skipped commands: 643; full command names and reasons are in tools/ai/command-sweep-skipped.tsv

## Skips

- Window system: 326
- Network or remote service: 210
- Sound: 1
- File mutation or package installation: 60
- External process: 46

## Comparisons

- test/par-cxcmd1-interactive-match-data.el: 2 rows pass with the command-loop source loaded
- test/par-cxcmd1-transpose-match-data.el: 1 row passes with the transpose-subr-1 source loaded
- test/par-cxcmd1-base64-invalid.el: 1 row passes with the base64-decode-region source loaded
- The valid large census first-difference output is being regenerated after the harness answer fix; then persist the remaining command names and first differing lines as TSV.

## Commits

- cdfc42be8 Add command sweep enumeration harness
- 8281d2315 Preserve match data when parsing interactive specs
- 1077fec44 Preserve match data during word transposition
- 56c7b44cc Prepare bounded command sweep inputs
- a97e6da71 Answer command minibuffer prompts in sweep

## Next step

Commit the base64 invalid-input fix with its row. Rerun the 2,478 safe candidates using the committed harness, with xargs -P 4 and per-process time limits. Triage the largest remaining cause group, add comparison rows, fix owners, update counts, and push each item.
