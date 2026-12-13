"""Write deterministic matched journals to the supplied directory."""
import datetime
import pathlib
import sys

root = pathlib.Path(sys.argv[1])
root.mkdir(exist_ok=True)
entries = []
for i in range(5600):
    day = datetime.date(2025, 1, 1) + datetime.timedelta(days=i * 365 // 3000)
    stamp = day.strftime("%Y-%m-%d %a")
    state = ("TODO", "DONE")[i % 2]
    entry = f"""* {state} {day} 観測記録と作業予定 {i} :log:test:
:PROPERTIES:
:INDEX: {i}
:END:
<{stamp} 10:00> 朝の空は晴れて風が弱い。実験用の資料を整理した。午後は測定結果を表にまとめて、次の観測の準備を進める。夕方には道具を片付け、記録を残す。
"""
    if i % 5 == 0:
        entry += """- [[https://example.invalid/][参照資料]]
- 試料の確認

| 種別 | 数量 |
| 水 | 2 |

#+begin_src emacs-lisp
(+ 1 2)
#+end_src
"""
    entries.append(entry + "\n")
for n in (30, 750, 1500, 3000, 5515):
    jp = "".join(entries[:n])
    for lang, data in (("ja", jp), ("en", "".join(c if c.isascii() else "x" for c in jp))):
        if n > 3000 and lang == "ja":
            continue
        path = root / f"{lang}{n}.org"
        path.write_bytes(data.encode())
        print(path, len(data), path.stat().st_size)
