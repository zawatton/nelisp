#!/usr/bin/env python3
"""Print per-line counts and parser work from syntax-entry1-python-trace.el."""

import argparse
import statistics
import sys
from collections import Counter, defaultdict


def read_trace(path):
    lines = defaultdict(Counter)
    output_hash = None
    with open(path, encoding="utf-8") as trace:
        for record in trace:
            if not record.startswith("("):
                continue
            event, *fields = record.strip().strip("()").split()
            if event == "sha256":
                output_hash = fields[0].strip('"')
                continue
            line, *values = fields
            counts = lines[int(line)]
            if event == "line":
                counts["line_chars"] = int(values[1])
            elif event == "ppss":
                counts["ppss"] += 1
            elif event == "parse":
                start, _, stop, minimum = map(int, values[:4])
                counts["parse"] += 1
                counts["logical_chars"] += max(0, stop - start)
                counts["from_min"] += start == minimum
            elif event == "interval":
                counts["intervals"] += 1
                counts["scan_chars"] += int(values[0])
            elif event == "flush":
                counts["flush"] += 1
                counts["flush_propertize"] += values[2] == "t"
            elif event == "comment" and int(values[0]) < 0:
                counts["backward_comment"] += 1
                counts["backward_right_offset"] += int(values[1]) - int(values[3])
            elif event == "comment-memo":
                counts["comment_memo_chars"] += int(values[0])
                counts["comment_memo_resets"] += values[1] == "t"
    return output_hash, lines


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("trace")
    parser.add_argument("--gnu", action="store_true", help="Use the C primitive's point advance")
    args = parser.parse_args()
    output_hash, lines = read_trace(args.trace)
    if args.gnu:
        for counts in lines.values():
            counts["scan_chars"] = counts["logical_chars"]
    fields = [
        "line_chars", "ppss", "parse", "from_min", "logical_chars", "intervals", "scan_chars",
        "flush", "flush_propertize", "backward_comment", "backward_right_offset",
        "comment_memo_chars", "comment_memo_resets",
    ]
    print("line", *fields, sep="\t")
    for line, counts in sorted(lines.items()):
        print(line, *(counts[field] for field in fields), sep="\t")
    totals = sum(lines.values(), Counter())
    totals["median_scan_chars"] = statistics.median(
        counts["scan_chars"] for line, counts in lines.items() if line > 0
    )
    print(f"output sha256 {output_hash}", file=sys.stderr)
    print(dict(totals), file=sys.stderr)


if __name__ == "__main__":
    main()
