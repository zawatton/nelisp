# cxcmd1 handoff

## Counts

- Behavioral commands compared in bounded text batches: 41
- Equal after current source overlays: 41
- Fixed: 2 (delete-char, delete-backward-char)
- Left in the first difference set: 1 (transpose-words, source fix and row now pass)
- GNU command universe discovered: 3,121
- Filtered census candidates: 2,482
- Skipped by safety filters: 639

The 2,482-command census was attempted twice with stale harness code after the patch helper switched/reset the worktree. Those outputs are invalid and are not included in the counts. A minimal symptom was runtime output lacking the VARS field while the current GNU harness printed it. Rerun the census only after all fixes and harness changes are committed.

## Skipped commands

Full name and reason list: tools/ai/command-sweep-skipped.tsv

- Window system: 322
- Network or remote service: 210
- Sound: 1
- File mutation or package installation: 60
- External process: 46

## Next step

Commit and push the command-loop match-data fix with par-cxcmd1-interactive-match-data. Then commit and push transpose-subr-1 with par-cxcmd1-transpose-match-data. Keep the 41-command verification record, then rerun the census from the committed branch with the corrected per-command harness.
