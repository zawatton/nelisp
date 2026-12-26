#!/usr/bin/env python3
"""Negative controls of tools/value-layout/word-forms.py (Doc 252)."""
from pathlib import Path
import runpy
import unittest

TOOL = runpy.run_path(str(Path(__file__).parents[1] / "tools/value-layout/word-forms.py"))
UNIT = "(defconst unit '(seq (defun f (w p) %s)))"


def families(form):
    return [row[2] for row in TOOL["scan"](UNIT % form)]


class WordForms(unittest.TestCase):
    def test_direct_uses_are_found(self):
        for form, family in (("(= (logand w 7) 2)", "test"), ("(/= (logand w 7) 6)", "test"),
                             ("(= (logand w 3) 1)", "test"), ("(ptr-read-u64 w -2)", "off"),
                             ("(ptr-read-u64 (- p 6) 8)", "addr"), ("(+ (* p 4) 1)", "fixnum"),
                             ("(+ p 6)", "ref"), ("(alloc-bytes 32 8)", "slot")):
            self.assertIn(family, families(form), form)

    def test_a_tag_folded_into_an_offset_is_found(self):
        for form in ("(ptr-read-u64 w (+ 2 (* p 8)))", "(ptr-write-u64 (+ w 2) (* p 8) 3)",
                     "(let* ((b (+ w 2 (* p 8)))) (ptr-read-u64 b 0))",
                     "(if (vw-is vectorlike w) (f (+ w 2) p) 0)"):
            self.assertEqual(families(form), ["folded"], form)
        self.assertEqual(families("(ptr-read-u64 (+ w 8) (* p 8))"), [])
        self.assertEqual(TOOL["rewrite"](UNIT % "(ptr-read-u64 w (+ 10 (* p 8)))")[0],
                         UNIT % "(ptr-read-u64 w (+ (vw-off vectorlike 16) (* p 8)))")

    def test_forms_are_not_direct_uses(self):
        self.assertEqual(families("(if (vw-is cons w) (ptr-read-u64 w (vw-off cons 8)) "
                                  "(vw-ref vectorlike (alloc-bytes (vw-slot) 8)))"), [])

    def test_ordinary_lisp_is_not_native_code(self):
        self.assertEqual(list(TOOL["scan"]("(defun f (w) (= (logand w 7) 2))")), [])

    def test_rewrite_is_stable(self):
        text, _ = TOOL["rewrite"](UNIT % "(if (= (logand w 7) 2) (ptr-read-u64 (- w 2) 8) 0)")
        self.assertIn("(vw-is cons w)", text)
        self.assertIn("(vw-addr cons w)", text)
        self.assertEqual(TOOL["rewrite"](text)[0], text)

    def test_emitter_literal(self):
        text = ("(defun e (buf tmp)\n  (nelisp-asm-x86_64-mov-imm32 buf tmp 7)\n"
                "  (nelisp-asm-x86_64-and-reg-reg buf tmp src)\n"
                "  (nelisp-asm-x86_64-cmp-imm32 buf tmp %s))")
        count = lambda n: len(list(TOOL["plain"](text % n, "emitter", TOOL["EMITTER"])))
        self.assertEqual(count("6"), 1)
        self.assertEqual(count("(nelisp-value-layout-constant :cons)"), 0)


if __name__ == "__main__":
    unittest.main()
