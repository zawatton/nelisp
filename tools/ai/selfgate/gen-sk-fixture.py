#!/usr/bin/env python3
"""Generate the self-gate source-load fixture (row sk).

Synthetic UTF-8 Emacs Lisp sources with a coding cookie and mostly
Japanese text, shaped like an input-method package: big alists of kana
rules, defcustoms with docstrings, defuns, a defmacro and its uses.
Deterministic; no third-party content.
"""
import sys, pathlib
out = pathlib.Path(sys.argv[1]); out.mkdir(parents=True, exist_ok=True)
kana = "あいうえおかきくけこさしすせそたちつてとなにぬねのはひふへほまみむめもやゆよらりるれろわをん"
kata = "アイウエオカキクケコサシスセソタチツテトナニヌネノハヒフヘホマミムメモヤユヨラリルレロワヲン"
kanji = "漢字変換辞書候補入力確定送信登録単語文節注釈補完表示設定変数関数状態開始終了"
roma = ["a","i","u","e","o","ka","ki","ku","ke","ko","sa","shi","su","se","so","ta","chi","tsu","te","to"]
def jp(i, n):
    s = kana + kanji + kata
    return "".join(s[(i * 7 + k * 3) % len(s)] for k in range(n))
for f in range(6):
    p = f"sgsk{f}"
    L = [f";;; {p}.el --- self-gate source-load fixture {f}  -*- coding: utf-8; lexical-binding: t -*-", ""]
    L.append(f'(defgroup {p} nil "{jp(f, 20)}" :group (quote convenience))')
    L.append(f"(defmacro {p}-with-state (&rest body) `(let (({p}--state t)) (ignore {p}--state) ,@body))")
    L.append(f"(defvar {p}--state nil)")
    L.append(f"(defconst {p}-rule-list")
    L.append("  '(")
    for i in range(700):
        L.append(f'    ("{roma[i % 20]}{i}" nil ("{jp(i, 2)}" . "{jp(i + 5, 2)}"))')
    L.append("    ))")
    for i in range(120):
        L.append(f'(defcustom {p}-opt-{i} "{jp(i, 6)}"')
        L.append(f'  "{jp(i, 60)}\n{jp(i + 1, 60)}"')
        L.append(f"  :type 'string :group '{p})")
    for i in range(120):
        L.append(f"(defun {p}-fn-{i} (x &optional y)")
        L.append(f'  "{jp(i + 3, 40)}"')
        L.append(f'  ({p}-with-state (if (stringp x) (concat x "{jp(i, 4)}" (or y "")) (list x y "{jp(i, 3)}"))))')
    L.append(f"(provide '{p})")
    L.append(f";;; {p}.el ends here")
    (out / f"{p}.el").write_text("\n".join(L) + "\n", encoding="utf-8")
