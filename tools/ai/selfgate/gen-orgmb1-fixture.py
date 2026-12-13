"""Generate Japanese and ASCII Org fixtures with the same structure."""

import random
import sys
from pathlib import Path


TEXT = {
    "jp": (
        "今日は朝から会議があり午後は資料の整理と顧客への連絡を行った。"
        "点検結果を確認して報告書の下書きを作成した。"
    ),
    "en": "lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor ",
}


def fixture(language, headings):
    rng = random.Random(7)
    paragraph = TEXT[language] * 10

    def text(length):
        # Both languages draw the same offsets and consume the same RNG state.
        offset = rng.randrange(40)
        return paragraph[offset:offset + length]

    lines = [f"#+TITLE: {text(10)}\n#+TAGS: work home\n\n"]
    for i in range(headings):
        day, month = i % 28 + 1, i // 28 % 12 + 1
        date = f"2026-{month:02d}-{day:02d} Mon"
        keyword = rng.choice(("TODO", "DONE", "NEXT", "WAIT", ""))
        tags = rng.choice(("", " :work:", " :home:urgent:", ""))
        level = "*" * (1 + i % 3)
        prefix = keyword + " " if keyword else ""
        lines.append(f"{level} {prefix}{text(12)} {i}{tags}\n")
        if i % 4 == 0:
            lines.append(f"SCHEDULED: <{date}>\n")
        if i % 3 == 0:
            lines.append(
                f":PROPERTIES:\n:ID: id-{i}\n:CREATED: [{date} 10:00]\n:END:\n"
            )
        lines.append(
            f"{text(60)} *{text(5)}* and /{text(5)}/ with "
            f"[[https://example.com/{i}][{text(6)}]] and ={text(4)}= "
            f"at [{date} 09:{i % 60:02d}].\n{text(120)}\n"
        )
        if i % 5 == 0:
            lines.append(f"- {text(8)}\n- {text(8)} [X]\n  - {text(6)}\n- {text(8)}\n")
        if i % 7 == 0:
            lines.append(f"| {text(3)} | b | c |\n|---+---+---|\n| 1 | {text(3)} | 3 |\n")
        if i % 11 == 0:
            lines.append("#+BEGIN_SRC emacs-lisp\n(message \"hi\")\n#+END_SRC\n")
        lines.append("\n")
    return "".join(lines)


if __name__ == "__main__":
    directory = Path(sys.argv[1])
    for language, headings in (("jp", 300), ("jp", 600), ("jp", 1200), ("en", 600)):
        (directory / f"{language}{headings}.org").write_text(
            fixture(language, headings), encoding="utf-8"
        )
