"""First match wins. Input is ops.py stacks or symbols.py GNU counts."""
import collections
import re
import sys

rules = {
    "gc": r"^(nl_gc_|wf_gc_|gc_|garbage_collect|mark_object|sweep_)",
    "allocation": r"alloc|freelist|^Fcons$|_clone_into|^wf_bytecode_w_(cons|list[1-4])|^nl_(string_new|cons_new|root_frame|os_commit)",
    "conversion": r"^nl_gb_(c2b|b2c|fwd|bwd|leads|blen)$|^nl_u8_(cidx|walk)|^nl_str_(aref_byte|charlen)|buf_.*pos_to_",
    "regexp": r"^(nlre|m5_rx_|nl_rx_|re_|compile_pattern|looking_at|search_buffer|search_command|string_match|analyze_first_fastmap|execute_charset|forall_firstchar|RE_SETUP|.*match.data|.*match.beginning|.*match.end)",
    "properties": r"^nelisp--(tp-|w202-property)|text.property|text_properties|char_property|interval",
    "motion": r"^nl_(gb_|buf_|native_buf)|^nelisp-(buffer|marker|-motion|-restore-restriction)|marker|^F?(char-after|goto-char|point|forward-line|line-)|^set_point|skip_chars|find_newline|region_cache|buffer.substring",
    "bind/exit": r"bind|unwind|throw|catch|handler|^nl_env_pop|^nl_n3_pop|^nl_bt_|^nc_late_special",
    "call": r"call|apply|^nc_(d_|enter|exit|run)|^nl_n4_|^wf_(cb_|bytecode_w_function)|^nelisp_env_lookup_function|arity",
    "closure": r"^m5_fx_(watch|prepare|peek|covered|env_ok|cap_|site_)|^nl_fx_table|^wf_dirty_fx|^nl_capture",
    "bytecode": r"^wf_bytecode|^exec_byte_code",
    "other VM": r"^m5_fx_|^nl_(eic_|eval_|lex_)",
    "table": r"^nl_(ht_|intern_|sym|gv_)|^bf_.*hash",
}
groups = collections.Counter()
rxstack = total = 0
other = collections.Counter()
for line in sys.stdin:
    n, name, *stack = line.split()
    n = int(n)
    total += n
    label = next((k for k, rx in rules.items() if re.search(rx, name)), "other")
    groups[label] += n
    if label == "other":
        other[name] += n
    if any(re.search(rules["regexp"], x) for x in [name] + stack):
        rxstack += n
for label, n in groups.most_common():
    print(label, n, round(100*n/total, 2))
print("total", total, "regexp on stack", rxstack)
print(other.most_common(12))
