"""Qualify shared fixed arities and car/cdr recovery without reader rebuilds."""
import os
import json
from pathlib import Path
import subprocess
import unittest

ROOT = Path(__file__).resolve().parents[1]

FIXED_VALUES = {
    'car': ("(car '(7 . 9))", '7'), 'cdr': ("(cdr '(7 . 9))", '9'),
    'atom': ('(atom 1)', 't'), 'consp': ("(consp '(1))", 't'),
    'listp': ('(listp nil)', 't'), 'null': ('(null nil)', 't'),
    'not': ('(not t)', 'nil'), 'stringp': ('(stringp "a")', 't'),
    'symbolp': ("(symbolp 'a)", 't'), 'integerp': ('(integerp 1)', 't'),
    'natnump': ('(natnump 0)', 't'),
    'numberp': ('(numberp 1)', 't'), 'floatp': ('(floatp 1.0)', 't'),
    'vectorp': ('(vectorp [1])', 't'), 'length': ('(length [1 2])', '2'),
    'bool-vector-p': ('(bool-vector-p (make-bool-vector 9 t))', 't'),
    'char-table-p': ("(char-table-p (make-char-table 'syntax-table))", 't'),
    'recordp': ("(recordp (record 'arity-record 7))", 't'),
    'nlistp': ('(nlistp 1)', 't'),
    'special-form-p': ("(special-form-p 'quote)", 't'),
    # libm functions: a static build signals `nelisp-unsupported-primitive'
    # (libm needs NELISP_READER_DYNAMIC); `libm_value' accepts that there.
    'sin': ('(sin 0.0)', '0.0'), 'cos': ('(cos 0.0)', '1.0'),
    'asin': ('(asin 0.0)', '0.0'), 'acos': ('(acos 1.0)', '0.0'),
    'tan': ('(tan 0.0)', '0.0'),
    'sqrt': ('(sqrt 4.0)', '2.0'), 'exp': ('(exp 0.0)', '1.0'),
    'fceiling': ('(fceiling 1.5)', '2.0'), 'ffloor': ('(ffloor 1.5)', '1.0'),
    'fround': ('(fround 2.5)', '2.0'), 'ftruncate': ('(ftruncate -1.5)', '-1.0'),
    'float': ('(float 3)', '3.0'), 'logb': ('(logb 8)', '3'),
    'bare-symbol': ("(bare-symbol 'arity-bare)", 'arity-bare'),
    'symbol-with-pos-p': ("(symbol-with-pos-p 'arity-bare)", 'nil'),
    'garbage-collect': ('(listp (garbage-collect))', 't'),
    'abs': ('(abs -3)', '3'),
    # Buffer primitives; each form makes its own buffer.  Values as GNU 31.1.
    'point':('(with-temp-buffer (insert "ab") (point))', '3'),
    'point-min': ('(with-temp-buffer (insert "abc") (narrow-to-region 2 3) (point-min))', '2'),
    'point-max': ('(with-temp-buffer (insert "abc") (narrow-to-region 2 3) (point-max))', '3'),
    'goto-char': ('(with-temp-buffer (insert "abc") (goto-char 2))', '2'),
    'bobp': ('(with-temp-buffer (insert "ab") (bobp))', 'nil'),
    'eobp': ('(with-temp-buffer (insert "ab") (eobp))', 't'),
    'bolp': ('(with-temp-buffer (insert "ab") (bolp))', 'nil'),
    'eolp': ('(with-temp-buffer (insert "ab") (eolp))', 't'),
    'preceding-char': ('(with-temp-buffer (insert "ab") (preceding-char))', '98'),
    'following-char': ('(with-temp-buffer (insert "ab") (goto-char 1) (following-char))', '97'),
    'delete-region': ('(with-temp-buffer (insert "abc") (delete-region 1 2) (buffer-string))', '"bc"'),
    'buffer-substring': ('(with-temp-buffer (insert "abc") (buffer-substring 2 4))', '"bc"'),
    'buffer-substring-no-properties':
        ('(with-temp-buffer (insert "abc") (buffer-substring-no-properties 1 3))', '"ab"'),
    'narrow-to-region': ('(with-temp-buffer (insert "abc") (narrow-to-region 2 3) (buffer-string))', '"b"'),
    'widen': ('(with-temp-buffer (insert "abc") (narrow-to-region 2 3) (widen) (buffer-string))', '"abc"'),
    'nelisp--equal-leaf': ('(nelisp--equal-leaf 1 1)', 't'),
    # Internal primitives without a GNU counterpart: present as subrs; their
    # arity is what `fixed_cases' checks.
    'nelisp--clear-string-bytes': ("(subrp (symbol-function 'nelisp--clear-string-bytes))", 't'),
    'nelisp--string-mark-intervals': ("(subrp (symbol-function 'nelisp--string-mark-intervals))", 't'),
    'nelisp--pow': ("(subrp (symbol-function 'nelisp--pow))", 't'),
    'nelisp--symbol-position-op': ("(subrp (symbol-function 'nelisp--symbol-position-op))", 't'),
    'nelisp--gb-char': ("(subrp (symbol-function 'nelisp--gb-char))", 't'),
    'nelisp--gb-move': ("(subrp (symbol-function 'nelisp--gb-move))", 't'),
    'nelisp--gb-reserve': ("(subrp (symbol-function 'nelisp--gb-reserve))", 't'),
    'nelisp--gb-insert': ("(subrp (symbol-function 'nelisp--gb-insert))", 't'),
    'nelisp--gb-column': ("(subrp (symbol-function 'nelisp--gb-column))", 't'),
    'nelisp--gb-delete': ("(subrp (symbol-function 'nelisp--gb-delete))", 't'),
    'nelisp--gb-substring': ("(subrp (symbol-function 'nelisp--gb-substring))", 't'),
    'nelisp--gb-count-nl': ("(subrp (symbol-function 'nelisp--gb-count-nl))", 't'),
    'nelisp--gb-overwrite': ("(subrp (symbol-function 'nelisp--gb-overwrite))", 't'),
    'nelisp--gb-count-lines': ("(subrp (symbol-function 'nelisp--gb-count-lines))", 't'),
    'nelisp--gb-find-nonascii': ("(subrp (symbol-function 'nelisp--gb-find-nonascii))", 't'),
    'nelisp--gb-find-char': ("(subrp (symbol-function 'nelisp--gb-find-char))", 't'),
    'nelisp--gb-insert-file': ("(subrp (symbol-function 'nelisp--gb-insert-file))", 't'),
    'nelisp--gb-move-column': ("(subrp (symbol-function 'nelisp--gb-move-column))", 't'),
    'nelisp--tp-find': ("(subrp (symbol-function 'nelisp--tp-find))", 't'),
    # The two scanners of the GNU syntax functions (24886f5ae).
    'nelisp--syntax-parse-run': ("(subrp (symbol-function 'nelisp--syntax-parse-run))", 't'),
    'nelisp--syntax-scan-run': ("(subrp (symbol-function 'nelisp--syntax-scan-run))", 't'),
    'type-of': ('(type-of 1)', 'integer'),
    'symbol-function': ("(not (null (symbol-function 'car)))", 't'),
    'functionp': ("(functionp #'car)", 't'),
    'symbol-name': ("(symbol-name 'arity-value)", '"arity-value"'),
    'symbol-value': ("(progn (setq arity-value 7) (symbol-value 'arity-value))", '7'),
    'fboundp': ("(fboundp 'car)", 't'),
    'boundp': ("(progn (setq arity-global 7) (boundp 'arity-global))", 't'),
    'makunbound': ("(progn (setq arity-unbind 7) (list (makunbound 'arity-unbind) (boundp 'arity-unbind)))", '(arity-unbind nil)'),
    'nelisp--declare-local-special': ("(funcall '(builtin nelisp--declare-local-special) 'arity-local-special)", 'arity-local-special'),
    'make-symbol': ('(eq (make-symbol "arity-value") (make-symbol "arity-value"))', 'nil'),
    '1+': ('(1+ 1)', '2'), '1-': ('(1- 1)', '0'),
    'number-to-string': ('(number-to-string 7)', '"7"'),
    'string-bytes': ('(string-bytes "ab")', '2'),
    'char-to-string': ('(char-to-string 65)', '"A"'),
    'string-to-char': ('(string-to-char "A")', '65'), 'lognot': ('(lognot 0)', '-1'),
    'nelisp--sha256-raw': (
        "(mapconcat (lambda (c) (format \"%02x\" c)) "
        '(append (nelisp--sha256-raw "abc") nil) "")',
        '"ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"'),
    'nelisp--pbkdf2-sha256': (
        "(mapconcat (lambda (c) (format \"%02x\" c)) "
        '(append (nelisp--pbkdf2-sha256 "passwd" "salt" 1 64) nil) "")',
        '"55ac046e56e3089fec1691c22544b605f94185216dde0465e68b9d57c20dacbc49ca9cccf179b645991664b39d77ef317c71b845b1e30bd509112041d3a19783"'),
    'cons': ('(cons 1 2)', '(1 . 2)'), 'eq': ('(eq nil nil)', 't'),
    'equal': ('(equal (list 1) (list 1))', 't'),
    'setcar': ('(setcar (list 1) 7)', '7'), 'setcdr': ('(setcdr (list 1) 7)', '7'),
    'elt': ('(elt [7] 0)', '7'), 'aref': ('(aref [7] 0)', '7'),
    'rassoc': ("(rassoc 7 '((a . 7)))", '(a . 7)'),
    'memq': ("(memq 'b '(a b c))", '(b c)'),
    'member': ("(member '(b) '((a) (b) (c)))", '((b) (c))'),
    'assq': ("(assq 'b '((a . 1) (b . 2)))", '(b . 2)'),
    'string=': ('(string= "a" "a")', 't'), 'string<': ('(string< "a" "b")', 't'),
    'make-vector': ('(make-vector 2 nil)', '[nil nil]'), 'aset': ('(aset (vector 1) 0 7)', '7'),
    'nth': ("(nth 1 '(7 9))", '9'), 'nthcdr': ("(nthcdr 1 '(7 9))", '(9)'),
    'ash': ('(ash 3 2)', '12'),
    # The native target is AMD64. A private executable page returns 42 and
    # ignores its six SysV arguments, exercising ptr-call's real success path.
    'ptr-call': (
        '(let ((code (syscall-direct 9 0 4096 7 34 -1 0))) '
        '(unwind-protect (progn '
        '(ptr-write-u8 code 0 184) (ptr-write-u8 code 1 42) '
        '(ptr-write-u8 code 2 0) (ptr-write-u8 code 3 0) '
        '(ptr-write-u8 code 4 0) (ptr-write-u8 code 5 195) '
        '(ptr-call code 1 2 3 4 5 6)) '
        '(syscall-direct 11 code 4096 0 0 0 0)))', '42'),
}


LIBM = {'sin', 'cos', 'asin', 'acos', 'tan'}


def libm_value(name, form, expected):
    """FORM for NAME, answering EXPECTED where libm is missing (static build)."""
    if name not in LIBM:
        return (form, expected)
    return (f"(condition-case e {form} (nelisp-unsupported-primitive "
            f"(if (eq (cadr e) '{name}) {expected} e)))", expected)


def fixed_contracts():
    """Read shared metadata through the nonexecuting build parser, once."""
    expression = '''(let ((table (nelisp-standalone--applyfn-reader-table)))
      (princ (json-encode
       (seq-filter (lambda (contract)
        (seq-find (lambda (entry) (equal (cadr (car entry)) (car contract))) table))
        (nelisp-standalone--builtin-fixed-arities)))))'''
    run = subprocess.run([os.environ.get('EMACS', 'emacs'), '--batch', '-Q',
                          '-L', 'lisp', '-L', 'src', '-L', 'scripts',
                          '--eval', '(setq load-prefer-newer t)',
                          '-l', 'nelisp-standalone-build', '-l', 'json', '--eval', expression],
                         cwd=ROOT, capture_output=True, text=True, timeout=15, check=True)
    return json.loads(run.stdout)


def fixed_cases(contracts):
    records = []
    for name, arity in contracts.items():
        for count in sorted({0, max(0, arity - 1), arity + 1} - {arity}):
            arguments = ' '.join(['nil'] * count)
            records.append((f"(condition-case e (apply '(builtin {name}) '({arguments})) "
                            '(wrong-number-of-arguments e))',
                            # `apply' reports the subr object, as in GNU.
                            f'(wrong-number-of-arguments #<subr {name}> {count})'))
    return records


def cases():
    records = []
    for name in ('car', 'cdr'):
        for count in (0, 2, 3):
            arguments = ' '.join(['nil'] * count)
            forms = [f'({name} {arguments})', f"(funcall #'{name} {arguments})",
                     f"(apply #'{name} '({arguments}))",
                     f"(apply '(builtin {name}) '({arguments}))"]
            for index, form in enumerate(forms):
                # As in GNU Emacs 31.1: an interpreted call form reports the
                # function's name, `funcall'/`apply' report the subr object.
                culprit = name if index == 0 else f'#<subr {name}>'
                records.append((f'(condition-case err {form} (wrong-number-of-arguments err))',
                                f'(wrong-number-of-arguments {culprit} {count})'))
        records.extend([(f'({name} nil)', 'nil'),
                        (f'(condition-case err ({name} 5) (wrong-type-argument err))',
                         '(wrong-type-argument listp 5)')])
    records.extend([("(car '(7 . 9))", '7'), ("(cdr '(7 . 9))", '9'),
                    ('(setq arity-state 40)', '40'),
                    ('(condition-case err (car (setq arity-state (+ arity-state 1)) nil) '
                     '(wrong-number-of-arguments err))', '(wrong-number-of-arguments car 2)'),
                    # GNU checks a subr's arity before evaluating the
                    # arguments, so the failed call leaves the state at 40.
                    ('arity-state', '40'), ('(+ arity-state 1)', '41')])
    return records


class BuiltinArity(unittest.TestCase):
    def test_aggregate_native_contracts(self):
        binary = Path(os.environ.get('NELISP_BIN', str(ROOT/'target/nelisp'))).resolve()
        names = ('bool-vector-p', 'char-table-p', 'recordp')
        contracts = fixed_contracts()
        selected = {name: contracts[name] for name in names}
        self.assertEqual(selected, dict.fromkeys(names, 1))
        records = fixed_cases(selected) + [FIXED_VALUES[name] for name in names]
        source = '\n'.join(f'(progn (prin1 {form}) (terpri))' for form, _ in records) + '\n(exit 0)\n'
        run = subprocess.run([str(binary), '--repl', '--no-prompt', '--no-print'],
                             input=source, text=True, capture_output=True, timeout=15)
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertEqual(run.stderr, '')
        self.assertEqual(run.stdout.splitlines(), [expected for _, expected in records])
        print(f'AGGREGATE-ARITY checked={len(records)} functions={len(selected)}')

    def test_all_fixed_native_contracts(self):
        binary = Path(os.environ.get('NELISP_BIN', str(ROOT/'target/nelisp'))).resolve()
        contracts = fixed_contracts()
        self.assertGreaterEqual(len(contracts), 40)
        self.assertEqual(set(contracts), set(FIXED_VALUES))
        records = fixed_cases(contracts) + [libm_value(name, *FIXED_VALUES[name]) for name in contracts]
        source = '\n'.join(f'(progn (prin1 {form}) (terpri))' for form, _ in records) + '\n(exit 0)\n'
        run = subprocess.run([str(binary), '--repl', '--no-prompt', '--no-print'],
                             input=source, text=True, capture_output=True, timeout=15)
        self.assertEqual(run.returncode, 0,
                         f"{run.stderr}\ncompleted={len(run.stdout.splitlines())} "
                         f"last={run.stdout.splitlines()[-3:]!r}")
        actual = run.stdout.splitlines()
        mismatches = [(index, form[:100], actual[index] if index < len(actual) else None, expected)
                      for index, (form, expected) in enumerate(records)
                      if index >= len(actual) or actual[index] != expected]
        self.assertEqual(run.stderr, '',
                         f"{run.stderr}\nrows={len(actual)}/{len(records)} "
                         f"first-mismatches={mismatches[:3]!r}")
        self.assertEqual(run.stdout.splitlines(), [expected for _, expected in records])
        print(f'FIXED-ARITY checked={len(records)} functions={len(contracts)}')

    def test_conditions_and_state_in_one_native_process(self):
        binary = Path(os.environ.get('NELISP_BIN', str(ROOT/'target/nelisp'))).resolve()
        records = cases()
        source = '\n'.join(f'(progn (prin1 {form}) (terpri))' for form, _ in records) + '\n(exit 0)\n'
        run = subprocess.run([str(binary), '--repl', '--no-prompt', '--no-print'],
                             input=source, text=True, capture_output=True, timeout=15)
        self.assertEqual(run.returncode, 0, run.stderr)
        self.assertEqual(run.stderr, '')
        self.assertEqual(run.stdout.splitlines(), [expected for _, expected in records])
        for name in ('car', 'cdr'):
            failure = subprocess.run([str(binary), '--eval', f'({name})'],
                                     text=True, capture_output=True, timeout=15)
            self.assertEqual(failure.returncode, 1, failure.stderr)
            self.assertEqual(failure.stdout, '')
            self.assertIn(f'wrong-number-of-arguments: ({name} 0)', failure.stderr)
        print(f'LIST-ARITY checked={len(records) + 2}')


if __name__ == '__main__':
    result = unittest.main(exit=False).result
    findings = len(result.failures) + len(result.errors)
    print(f'GATE-COUNT checked={result.testsRun} findings={findings}')
    raise SystemExit(not result.wasSuccessful())
