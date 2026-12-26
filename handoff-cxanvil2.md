# cloud/cxanvil2 handoff

- Runtime comparison: 3 fixtures compared, 3 equal; 1 `func-arity` cause fixed. `par-cloud-defects1` is 62/62 equal (42 prior row differences).
- Cause: the `func-arity` compatibility fallback was skipped whenever a builtin binding existed, without checking GNU's nil error contract.
- Fix: the startup guard now keeps the fallback unless `(func-arity nil)` signals exactly `(void-function nil)`.
- Verification: rebuilt `target/nelisp-dynamic`, regenerated `build/nemacs-runtime.dump`, and ran `par-func-arity-nil`, `par-func-arity-autoload`, and `par-cloud-defects1`; all three match.
- Failed twice: loading the full prelude with `--load-source` aborts on `void-variable: (old)` in buffer directory inheritance. The full standalone build and regenerated image provided the verification path instead.
- Next: sweep four candidate `par-*` rows in parallel, group mismatches by cause, and fix the largest coherent group.
- Not yet checked: the remaining 1,532 comparison fixtures and the full required preflight gate set.
