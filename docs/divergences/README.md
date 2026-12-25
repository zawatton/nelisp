# GNU divergence ledger

GNU Emacs 31.1 is the behavioural oracle for NeLisp and nemacs. Each
intentional Lisp-visible difference has one entry. The
[r107 census](../../bench/census/divergence-ledger1-census.md) records
the existing differences and the evidence behind their original classification.
[Known defects](known-defects.md) records the current GNU compatibility work.

## Entry format

Save each entry as `NNNN-short-slug.org`, with a unique four-digit ID and
a lowercase, hyphenated slug. Use these Org keywords before the first heading.

| Keyword | Value |
| --- | --- |
| `#+ID:` | The four digits from the filename. |
| `#+TITLE:` | A short description of the behaviour. |
| `#+STATUS:` | `intentional`, `temporary`, or `profile-specific`. |
| `#+SCOPE:` | `NeLisp` or `nemacs`, followed by one or more of `LP64 W32 MCU-16 MCU-32`. |
| `#+SYMBOLS:` | Space-separated names affected by the difference. |
| `#+DECIDED:` | Decision maker and ISO date, with a public citation when available. The initial census may use the exact value `pending owner confirmation` for entries awaiting an owner decision. |
| `#+TESTS:` | Space-separated `par:par-row-name` or `ert:test-name` references. |
| `#+REVISIT:` | Date or condition. Mandatory for `temporary` entries. |
| `#+NOT-IN-GNU:` | Optional repeatable keyword, one name and a reason per line. Use only for a listed symbol with neither a function nor a variable binding under GNU Emacs 31.1 `-Q`. |

Use these top-level headings, with content under each.

- `GNU behaviour` with a citation to the GNU Emacs 31.1 manual or source file and line.
- `NeLisp behaviour` describing the observed or planned behaviour in the declared scope.
- `Reason` giving the rationale for the decision.
- `User-visible impact` explaining the consequences for Lisp callers.
- `How to detect it from Lisp` with a probe, or an explanation when no probe exists.

## Test tolerances

Run `make divergence-ledger` with `EMACS` set to GNU Emacs 31.1.
The checker reads the org files, test declarations, tolerance sources and
`tools/divergence-tolerances.tsv`. Each line in that index is a
tab-separated source key, reference kind and reference. The checker prints
the source key when it finds an unrecorded tolerance.

Use `ledger` with the four-digit ID for a deliberate difference. Use
`known-defect` with a public issue URL or a tracked local issue heading
(`path.md#heading-slug`) for a gap to fix. The `environment` and
`control` reference kinds describe prerequisites and harness controls
where the test does not permit a different GNU answer. Keep these reasons
specific to the source key. Retire a reference when its tolerance goes
away.

Mark an explicit new exception in a test or parity corpus with a
`PARITY-TOLERANCE` comment and record its printed source key. The existing
lane self-gate independently checks changed GNU goldens against the oracle.
