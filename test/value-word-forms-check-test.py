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
        for form in ("(ptr-read-u64 w (+ 2 (* p 8)))",
                     "(let* ((b (+ w 2 (* p 8)))) (ptr-read-u64 b 0))"):
            self.assertEqual(families(form), ["folded"], form)
        for form in ("(ptr-write-u64 (+ w 2) (* p 8) 3)",
                     "(if (vw-is vectorlike w) (f (+ w 2) p) 0)"):
            self.assertEqual(families(form), ["folded", "ref24"], form)
        self.assertEqual(families("(ptr-read-u64 (+ w 8) (* p 8))"), [])
        self.assertEqual(TOOL["rewrite"](UNIT % "(ptr-read-u64 w (+ 10 (* p 8)))")[0],
                         UNIT % "(ptr-read-u64 w (+ (vw-off vectorlike 16) (* p 8)))")

    def test_forms_are_not_direct_uses(self):
        self.assertEqual(families("(if (vw-is cons w) (ptr-read-u64 w (vw-off cons 8)) "
                                  "(vw-ref vectorlike (alloc-bytes (vw-slot) 8)))"), [])

    def test_word_flow_controls(self):
        for form, family in (
            ("(let ((x 3)) (seq (setq x (nl_cons_cdr_word w)) x))", "word-local"),
            ("(= (nl_cons_cdr_word w) 3)", "word-test"),
            ("(if (= p 0) 7 (nl_cons_car_word w))", "word-result"),
            ("(ptr-write-u64 (vw-addr cons w) 8 3)", "word-store"),
            ("(let ((roots (nl_root_frame p 4))) (ptr-write-u64 roots 8 3))", "word-store"),
            ("(let ((roots (nl_root_frame p 4))) (= (ptr-read-u64 roots 8) 3))", "word-test"),
            ("(seq (nelisp_reader_p_word_slot_set p w) (= (sexp-tag p) 3))", "word-test"),
            ("(wf_word_store_out p 7)", "word-argument"),
            ("(nl_directcall_hash_get_leaf_w w p 3)", "word-argument"),
            ("(nl_vci_float 3 p)", "word-argument"),
            ("(= (sar (nl_ent_w w 7) 2) 1)", "word-fixnum-decode"),
        ):
            with self.subTest(form=form):
                self.assertIn(family, families(form))
        for form in ("(if (= p 0) 3 (nl_val_tag w))", "(ptr-write-u64 p 0 3)",
                     "(let ((x 3)) (seq (setq x (nl_val_tag w)) x))",
                     "(= (nl_val_tag w) 7)", "(= (sexp-tag p) 3)", "(wf_word_store_out p (vw-t))"):
            with self.subTest(form=form):
                self.assertEqual(families(form), [])

    def test_trial_layout_controls(self):
        self.assertIn("fixnum-decode", families("(if (vw-is fixnum w) (sar w 2) 0)"))
        self.assertIn("fixnum-decode", families("(if (vw-isnt fixnum w) 0 (sar w 2))"))
        self.assertIn("fixnum-decode", families("(if (= (logand w 3) 1) (sar w 2) 0)"))
        self.assertEqual(families("(if (vw-isnt fixnum w) 0 (vw-fixnum-sar w))"), [])
        self.assertIn("fixnum-decode", families("(sar (nelisp_frame_slot_raw_word f 1) 2)"))
        self.assertIn("fixnum-decode", families("(seq (ptr-write-u64 p 8 (vw-fixnum-shl n)) (sar (ptr-read-u64 p 8) 2))"))
        self.assertEqual(families("(sar (ptr-read-u64 p 8) 2)"), [])
        self.assertIn("word-fixnum-literal", families("(= (nl_cons_car_word w) 5)"))
        self.assertEqual(families("(= (nl_cons_car_word w) (vw-fixnum-literal 1))"), [])
        self.assertIn("fixnum-mask", [row[2] for row in TOOL["scan"]("'(defun nl_bit_fixnum_w (a) (logxor a -4))")])
        self.assertIn("word-immediate", families("(= (logand (nl_cons_car_word w) 1) 1)"))
        self.assertIn("word-immediate", families("(let ((x (nl_cons_car_word w)) (y (nl_cons_cdr_word w))) (= (logand (logand x y) 1) 1))"))
        self.assertIn("view-stride", [row[2] for row in TOOL["scan"](
            "'(defun wf_bytecode_slot (slots i) (+ slots (* i 32)))")])
        self.assertEqual(families("(sar p 2)"), [])
        self.assertEqual(families("(= (logand (nl_val_tag w) 1) 1)"), [])
        self.assertEqual(families("(* p 32)"), [])
        self.assertEqual(families("(vw-both-immediate p w)"), [])

    def test_vm_fixnum_emitter_control(self):
        pattern = TOOL["VM_FIXNUM_EMITTER"]
        self.assertTrue(list(TOOL["plain"]("(vmp-shli 0 2)", "vm-fixnum", pattern)))
        self.assertTrue(list(TOOL["plain"]("(vmp-testi8 vmp-rcx 3)", "vm-fixnum", pattern)))
        self.assertFalse(list(TOOL["plain"]("(vmp-shli 0 (nelisp-value-layout-constant :fixnum-shift))", "vm-fixnum", pattern)))

    def test_regexp_context_and_aot_controls(self):
        for form in ("(let ((rx_syntax_context -3)) 0)", "(= rx_syntax_context -3)"):
            self.assertIn("rx-context-fixnum", families(form))
        self.assertNotIn("rx-context-fixnum", families("(= res -3)"))
        self.assertIn("rx-context-fixnum", [row[2] for row in TOOL["scan"](
            "'(defun m5_rx_syntax_at (state) (= state -3))")])
        self.assertIn("fixnum-decode", [row[2] for row in TOOL["scan"](
            "'(defun wf_aot_switch_sym (fh) (sar (ptr-read-u64 fh 48) 2))")])
        self.assertEqual(list(TOOL["scan"](
            "'(defun wf_aot_switch_sym (fh) (sar (ptr-read-u64 fh 0) 8))") ), [])
        self.assertIn("fixnum-delta", [row[2] for row in TOOL["scan"](
            "'(defun wf_aot_prof (lc) (+ (ptr-read-u64 lc 64) 4))")])
        self.assertTrue(list(TOOL["plain"]("(vmp-shri vmp-rdx 10)",
                                            "vm-fixnum", TOOL["VM_FIXNUM_EMITTER"])))

    def test_buffer_and_cleanup_word_controls(self):
        for source, family in (
            ("'(defun nl_buf_leaf_run (resw) (ptr-write-u64 resw 0 5))", "word-fixnum-literal"),
            ("'(defun nl_gb_modiff (inc) (+ inc 4))", "fixnum-delta"),
            ("'(defun wf_bytecode_cleanup_kind_p (word) (= word 5))", "word-fixnum-literal"),
            ("'(defun nl_sb_pop_saved_local (slot) (= (ptr-read-u64 slot 0) 13))", "word-fixnum-literal"),
        ):
            self.assertIn(family, [row[2] for row in TOOL["scan"](source)])
        self.assertNotIn("fixnum-delta", families("(+ inc 4)"))
        self.assertEqual(families("(ptr-write-u64 resw 0 5)"), [])

    def test_mapcar_cache_word_controls(self):
        self.assertIn("word-fixnum-literal", [row[2] for row in TOOL["scan"](
            "'(defun wf_mapcar_cap_setup (x) (if (= x 0) 0 (if (= x 1) 5 0)))")])
        self.assertIn("word-fixnum-literal", [row[2] for row in TOOL["scan"](
            "'(defun wf_mapcar_cap_fill (v) (ptr-write-u64 (+ v (vw-off vectorlike 8)) 0 309))")])
        self.assertEqual(families("(if (= x 1) 5 0)"), [])

    def test_regexp_division_word_control(self):
        self.assertIn("fixnum-decode-division", [row[2] for row in TOOL["scan"](
            "'(defun m5_rx_sy (sm b) (/ (- (ptr-read-u64 (+ sm (* b 8)) 0) 1) 4))")])
        self.assertNotIn("fixnum-decode-division", families("(/ (- n 8) 4)"))

    def test_word_dispatch_control(self):
        source = "'(((:lit \"f\") :word . (let ((state 3)) (if (= state 3) 7 (vw-nil)))))"
        rows = [row for row in TOOL["scan"](source) if row[2] == "word-dispatch"]
        self.assertEqual(len(rows), 1)
        self.assertEqual(rows[0][3], "(vw-t)")
        flat = "(cons '(:lit \"f\") '(:word if (= w 0) 7 3))"
        rows = [row for row in TOOL["scan"](flat) if row[2] == "word-dispatch"]
        self.assertEqual([row[3] for row in rows], ["(vw-t)", "(vw-nil)"])

    def test_host_word_generator_control(self):
        source = "(defun nelisp-cc-fxir-native--lower (n) (pcase n (:nil (cons nil 3))))"
        rows = list(TOOL["scan"](source))
        self.assertEqual([row[2] for row in rows], ["word-generator"])
        self.assertEqual(rows[0][3], "(nelisp-value-layout-constant :nil)")
        self.assertEqual(list(TOOL["scan"](source.replace("--lower", "--other"))), [])

    def test_aot_word_generator_controls(self):
        controls = (
            ("(nelisp-aot--leaf-guarded 107 '(if (vw-is cons a) 3 0))", "word-generator"),
            ("(defun nelisp-aot--emit-block () (make-list (- maxargs n) 3))", "word-generator"),
            ("(defun nelisp-aot-bytecode-dsl-defuns () `(if (< ,j argc) (ptr-read-u64 mem 8) 3))", "word-generator"),
            ("(defun nelisp-aot-bytecode-dsl-defuns () `(let* ((rl 3)) rl))", "word-generator"),
            ("'(defun wf_aot_cache_invalidate (env) 7)", "word-result"),
            ("'(defun f (env w) (= (extern-call nl_gv_fast env w) 3))", "word-test"),
        )
        for source, family in controls:
            with self.subTest(source=source):
                self.assertIn(family, [row[2] for row in TOOL["scan"](source)])
        self.assertEqual(list(TOOL["scan"]("(make-list (- maxargs n) 3)")), [])

    def test_word_result_and_fxir_guard_controls(self):
        for name in ("bf_char_table_parent_w", "nl_alloc_symbol_named_w", "nl_intern_lookup_pos_w",
                     "nl_let_collect_nil_slot", "nl_s1_case_string", "nl_s1_b64_encode", "nl_s1_b64_decode"):
            source = f"'(defun {name} (p) (if (= p 0) 3 p))"
            self.assertIn("word-result", [row[2] for row in TOOL["scan"](source)])
        source = "'(defun nl_eic_resolve_alias_w (p) (if (= p 0) 3 4))"
        self.assertEqual(list(TOOL["scan"](source)), [])
        source = "(defun nelisp-cc-fxir-native--direct-stmts () '(if (= cell 3) 0 (= (ptr-read-u64 (+ grec (vw-off vectorlike 64)) 0) 3)))"
        self.assertEqual([row[2] for row in TOOL["scan"](source)], ["word-generator", "word-generator"])
        for source in (
            "(defun nelisp-standalone--vmproto-fast-run-form () '(= (ptr-read-u64 foot 0) 3))",
            "(defun nelisp-standalone--rx-gap-form () `(= (ptr-read-u64 r 32) 7))",
        ):
            self.assertEqual([row[2] for row in TOOL["scan"](source)], ["word-generator"])

    def test_raw_kind_and_status_controls(self):
        sources = (
            ("'(defun m5_fx_first_call_apply_3 (args) (ptr-write-u64 args 0 (vw-t)))", "7"),
            ("'(defun m5_sort_value_error () (seq (bf_signal_w x 0) (vw-nil)))", "3"),
        )
        for source, raw in sources:
            with self.subTest(source=source):
                rows = list(TOOL["scan"](source))
                self.assertEqual([row[2] for row in rows], ["word-kind"])
                self.assertEqual(rows[0][3], raw)
                self.assertEqual(list(TOOL["scan"](TOOL["rewrite"](source)[0])), [])

    def test_file_byte_scan_position_is_not_a_reference(self):
        source = "(defconst unit '(seq (defun bf_scan_file_bytes_w (pos) (+ pos 6))))"
        self.assertEqual(TOOL["rewrite"](source)[0], source)
        self.assertEqual(list(TOOL["scan"](source)), [])

    def test_position_and_fixnum_arithmetic_is_not_address_construction(self):
        for name, var, expression in (
            ("bf_mksym_suffix", "s", "(+ s 6)"),
            ("m5_rx_scan", "entry", "(+ entry 6)"),
            ("nl_native_handlers_land_v2", "r", "(+ r 6)"),
            ("wf_bytecode_w_fast_run", "tail-value", "(if (vw-is fixnum tail-value) (- tail-value 4) 0)"),
            ("m5_fx_run_body", "a", "(if (vw-is fixnum a) (- a 4) 0)"),
        ):
            with self.subTest(name=name):
                source = f"(defconst unit '(seq (defun {name} ({var}) {expression})))"
                self.assertEqual(TOOL["rewrite"](source)[0], source)
                self.assertEqual(list(TOOL["scan"](source)), [])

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
