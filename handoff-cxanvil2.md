# cloud/cxanvil2 handoff

- Runtime comparison: 757 existing fixtures swept: 729 equal, 25 mismatching, 3 timed out or errored. One syntax-property regexp cause is fixed; a new minimal fixture passes 1/1. `par-cloud-defects1` is 62/62 equal (42 prior row differences).
- Cause: the `func-arity` compatibility fallback was skipped whenever a builtin binding existed, without checking GNU's nil error contract.
- Fix: the startup guard now keeps the fallback unless `(func-arity nil)` signals exactly `(void-function nil)`.
- Verification: rebuilt `target/nelisp-dynamic`, regenerated `build/nemacs-runtime.dump`, and ran `par-func-arity-nil`, `par-func-arity-autoload`, and `par-cloud-defects1`; all three match.
- Failed twice: loading the full prelude with `--load-source` aborts on `void-variable: (old)` in buffer directory inheritance. The full standalone build and regenerated image provided the verification path instead.
- Cause: the native regexp leaf treated string subjects as buffer-independent with `parse-sexp-lookup-properties`; syntax-property word boundaries could return a false miss. It now declines syntax-sensitive matches with live syntax properties to NLRE’s Lisp matcher. The Lisp route uses `nlre-string-match` when available. GNU source was checked for word-boundary/property behavior.
- Next: diagnose the largest remaining regexp group (`par-regexp-unicode-vm`, 515 differences), then non-regexp discrepancies. Left: 25 mismatch rows plus 3 timed out/errored rows in the 757-row sweep; 1,532 fixtures and required preflight gates remain unchecked.
