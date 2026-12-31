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
    def test_word_status_and_raw_status_are_distinguished(self):
        cases = (
            ("(= (nl_env_lookup_val_w w p 0) 2)", "status-compare"),
            ("(let ((x (nl_sym_find_value_w p w 0))) (= x 0))", "status-compare"),
            ("(if (nl_env_lookup_val_w w p 0) 1 0)", "status-truth"),
            ("(nl_abi_lookup_to_rc 2 p)", "status-argument"),
            ("(let ((x (if p (nl_env_lookup_val_w w p 0) 2))) x)", "status-branch"),
        )
        for form, family in cases:
            with self.subTest(form=form):
                self.assertIn(family, families(form))
        self.assertNotIn("status-compare", families("(= (nl_env_lookup_val_s w p 0) 2)"))
        self.assertNotIn("status-compare", families("(= (nl_env_lookup_val_w w p 0) (vw-decline))"))
        source = "(defconst unit '(seq (defun nl_env_lookup_val_w (w p o) (if p w 2))))"
        self.assertIn("status-return", [row[2] for row in TOOL["scan"](source)])
        source = ("(defconst unit '(seq (defun nl_env_lookup_val_w (w p o) "
                  "(let ((result 2)) (seq (while p (setq result 0)) result)))))")
        found = [row[2] for row in TOOL["scan"](source)]
        self.assertIn("status-init", found)
        self.assertIn("status-assignment", found)
        template = ("(let ((form `(let* ((outw (frame-alloc-or-heap 8 :word)) "
                    "(rc ,fallback)) (if (= rc 0) (ptr-read-u64 outw 0) "
                    "(if (= rc 1) 0 2))))) form)")
        self.assertEqual([row[2] for row in TOOL["scan"](template)].count("status-template"), 2)
        special_gate = "(defun gen () `(if (= ,check 1) ,arm 0))"
        self.assertIn("status-template", [row[2] for row in TOOL["scan"](special_gate)])
        self.assertNotIn("status-template", [row[2] for row in TOOL["scan"](
            special_gate.replace("0)", "(vw-exit))"))])
        self.assertIn("status-return", [row[2] for row in TOOL["scan"](
            "(defconst unit '(seq (defun nl_n3_special_cell_w (p) (if p p 2))))")])
        definer = ("(defun nelisp-standalone--abi-definer-word (form) "
                   "(cond ((eql x 2) 2) ((numberp x) (if (= x 0) 3 0)) "
                   "(t `(if (= ,call 0) 0 name-word))))")
        self.assertEqual([row[2] for row in TOOL["scan"](definer)].count("status-template"), 4)
        optional = ("(defconst unit '(seq (defun nl_aot_funcall_subr_w (p) "
                    "(let ((leaf (if p p 0))) (if (/= leaf 0) leaf (vw-decline))))))")
        self.assertNotIn("status-init", [row[2] for row in TOOL["scan"](optional)])
        self.assertNotIn("status-branch", families(
            "(seq (if p (nl_env_lookup_val_w w p 0) 0) 1)"))
        self.assertIn("status-compare", families(
            "(let ((x (vw-nil))) (seq (while p (setq x (nelisp_eval_call_w w p 0))) (= x 0)))"))
        self.assertNotIn("status-compare", families(
            "(let ((x (vw-nil))) (seq (setq x (nelisp_eval_call_w w p 0)) (setq x 4) (= x 0)))"))
        formal = "(defconst unit '(seq (defun nl_sf_while_form_done (w body env pad) (if (= w 0) 1 0))))"
        self.assertIn("status-compare", [row[2] for row in TOOL["scan"](formal)])
        self.assertIn("status-argument", families(
            "(nl_n4_finish_w (if (= rc 0) (ptr-read-u64 p 0) 0) env 0 frame)"))
        template_local = ("(let ((form `(let* ((word (m5_fx_apply_w rec args env 0))) "
                          "(if (= word 2) ,ordinary word)))) form)")
        self.assertIn("status-template", [row[2] for row in TOOL["scan"](template_local)])
        self.assertIn("status-compare", families(
            "(let ((x (cond (p (wf_rem_w w 0)) (t (if p (vw-t) (vw-nil)))))) (= x 0))"))
        shadowed = ("(if p (let ((x (wf_rem_w w 0))) (= x 0)) "
                    "(let ((x (nl_env_lookup_val_s w p 0))) (= x 0)))")
        self.assertEqual(families(shadowed).count("status-compare"), 1)
        self.assertIn("status-compare", families(
            "(let ((x 0)) (seq (setq x (nelisp_eval_call_w w p 0)) (= x 0)))"))

    def test_mixed_argument_word_and_raw_fast_probe(self):
        for name in ("m5_fx_eval_forms", "m5_fx_eval_forms_gen"):
            source = ("(defconst unit '(seq (defun " + name + " (w p) "
                      "(let ((ew (if p w (nelisp_eval_call_w w p 0)))) "
                      "(if (= ew 0) 1 0)))))")
            self.assertIn("status-compare", [row[2] for row in TOOL["scan"](source)])
        self.assertIn("status-compare", families(
            "(let ((x (wf_mapc_length_w w))) (= x 0))"))
        self.assertIn("status-compare", families(
            "(let ((x (wf_memq_walk_w w p 0))) (= x 0))"))
        self.assertNotIn("status-compare", families(
            "(let ((x (bf_fboundp_value_w w p))) (= x 0))"))

    def test_regexp_dispatch_template(self):
        source = "'(if (= (nl_rx_overflowed 0) 1) 0 7)"
        self.assertIn("status-template", [row[2] for row in TOOL["scan"](source)])
        self.assertNotIn("status-template", [row[2] for row in TOOL["scan"](
            "'(if (= (nl_rx_overflowed 0) 1) 1 0)")])

    def test_argframe_decline_templates(self):
        predicate = "((and (eq (car form) 'nl_argframe_list_only) (consp (cdr form)) (null (cddr form))) "
        indexed = ("(defun nelisp-argframe--lower-indexed (form mode) (cond "
                   + predicate + "(if mode `(if (= ,mode 0) ,form 2) 2))))")
        lw = ("(defun nelisp-argframe--lw (form) (cond "
              + predicate + "(cons 'val 2))))")
        self.assertEqual([row[2] for row in TOOL["scan"](indexed)].count("status-template"), 2)
        self.assertEqual([row[2] for row in TOOL["scan"](lw)].count("status-template"), 1)

    def test_raw_buffer_protocol_boundary(self):
        for name in ("nl_fl_w", "nl_fl_edit_w"):
            source = ("(defconst unit '(seq (defun " + name + " (p) "
                      "(let ((answer (nl_fl_run p))) "
                      "(if (/= answer 2) answer (nl_apply_function_w p p p 0))))))")
            self.assertIn("status-boundary", [row[2] for row in TOOL["scan"](source)])
            source = source.replace("answer (nl_apply_function_w", "(if (= answer 0) (vw-exit) answer) (nl_apply_function_w")
            self.assertNotIn("status-boundary", [row[2] for row in TOOL["scan"](source)])

    def test_thread_raw_startup_boundary(self):
        source = ("(defconst unit '(seq (defun bf_thread_spawn_w (p) "
                  "(let ((answer 0)) (seq (setq answer (nl_thread_spawn_start p)) answer)))))")
        self.assertIn("status-init", [row[2] for row in TOOL["scan"](source)])
        source = source.replace("p)) answer", "p)) (if (= answer 0) (vw-exit) answer)")
        self.assertNotIn("status-init", [row[2] for row in TOOL["scan"](source)])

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

    def test_named_reference_class_census(self):
        text = "(seq (vw-addr symbol w) (vw-ref float p) (vw-retag symbol vectorlike w) " \
               "(nelisp-value-layout-constant :float) (vw-is vectorlike w) (vw-class-is vectorlike k w))"
        self.assertEqual(dict(TOOL["class_spelling_counts"](text)),
                         {"symbol": 2, "float": 2, "vectorlike": 3})

    def test_packed_relocation_class_is_not_a_word_mask(self):
        for name in ("nl_cold_reloc_unpack", "nl_cold_reloc_rebase"):
            source = f"(defconst unit '(seq (defun {name} (val w) (logand val 7))))"
            self.assertEqual(list(TOOL["scan"](source)), [])
            self.assertIn("mask", [r[2] for r in TOOL["scan"](source.replace("val 7", "w 7"))])
        self.assertIn("mask", families("(logand val 7)"))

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
