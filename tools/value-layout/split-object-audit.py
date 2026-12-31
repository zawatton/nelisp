#!/usr/bin/env python3
"""Compare lowered unit definitions for remaining v1 object displacements.

The output is a review queue: v1's tag 6 represents symbols, floats and
vectorlike values. A constant vectorlike displacement is valid only after
establishing the narrower class (e.g. a vector header or a typed producer).
Generated names and syntactic tests provide evidence, not a whole-program
points-to analysis. A symbol/float class test on the same operand is stronger
than a generic object test, which still requires checking the consumer.
"""

import argparse
from collections import Counter
from pathlib import Path
import re
import runpy

DEFINITIONS = runpy.run_path(str(Path(__file__).with_name("changed-unexecuted.py")))["definitions"]
OPERAND = r"[a-zA-Z_][\w-]*"
TAG = re.compile(rf"\(= \(logand ({OPERAND}) 7\) ([367])\)")
OFFSET = re.compile(
    rf"\((?:(?:heap|ptr)-(?:read|write)-u(?:8|16|32|64)|\+) ({OPERAND}) (-?\d+)\b"
)
CLASS_ASSIGNMENT = re.compile(rf"\((?:setq )?({OPERAND}) \(logand ({OPERAND}) 7\)\)")
ODD_TEST = re.compile(rf"\((?:=|/=) \(logand ({OPERAND}) 1\) [01]\)")
NESTED_OFFSET = re.compile(
    r"\((?:(?:heap|ptr)-(?:read|write)-u(?:8|16|32|64)|\+) "
    r"(\((?:heap|ptr)-read-u(?:8|16|32|64) [^()]+\)) (-?\d+)\b"
)
ADDRESS = re.compile(rf"\(- ({OPERAND}) 6\)")
NAMED_OBJECT = re.compile(r"(?:^|[-_])(?:sym(?:bol)?|float|gsym|lgsy)(?:$|[-_])")
GENERIC_TEST = re.compile(
    rf"\(if \(= \(logand ({OPERAND}) 7\) 6\) 1 "
    rf"\(if \(if \(< \1 8\) 0 \(= \(logand \1 7\) 3\)\)"
)


def offsets(source):
    counts = Counter()
    for match in OFFSET.finditer(source):
        word, offset = match.groups()
        field = int(offset) + 6
        if 0 <= field <= 1024 and field % 8 in (0, 1, 4):
            counts[word, field] += 1
    for match in ADDRESS.finditer(source):
        counts[match[1], 0] += 1
    return counts


def candidates(before, trial):
    for key, body in trial.items():
        if key not in before:
            continue
        old = before[key]
        old_classes = {word for word, tag in TAG.findall(old) if tag == "6"}
        classes = {}
        for word, tag in TAG.findall(body):
            classes.setdefault(word, set()).add(int(tag))
        generic = set(GENERIC_TEST.findall(body))
        for (word, field), count in sorted((offsets(old) & offsets(body)).items()):
            if word not in old_classes and not NAMED_OBJECT.search(word):
                continue
            tags = classes.get(word, set())
            if tags & {3, 7} and word not in generic:
                evidence = "split-class-test"
            elif NAMED_OBJECT.search(word):
                evidence = "symbol-or-float-name"
            elif word in generic:
                evidence = "mixed-object-test"
            else:
                evidence = "v1-object-test"
            yield (*key, "offset", word, field, count, evidence)
        for word in sorted(old_classes):
            if 6 in classes.get(word, set()) and word not in generic and NAMED_OBJECT.search(word):
                yield (*key, "test", word, 6, 1, "symbol-or-float-name")
        # A nested dereference can load a symbol from a typed container.
        # The outer offset is shared in v1 even when the inner load is a vector slot.
        nested = Counter(NESTED_OFFSET.findall(old)) & Counter(NESTED_OFFSET.findall(body))
        for (word, offset), count in sorted(nested.items()):
            field = int(offset) + 6
            if 0 <= field <= 1024 and field % 8 == 0:
                yield (*key, "nested-offset", word, field, count, "v1-nested-field")
        # Precomputed class bits are another spelling of a dispatch on tag 6.
        # Keep the row even for a typed consumer: the caller owns that proof.
        class_vars = set(CLASS_ASSIGNMENT.findall(old)) & set(CLASS_ASSIGNMENT.findall(body))
        for variable, word in sorted(class_vars):
            test = re.compile(rf"\((?:=|/=) {re.escape(variable)} 6\)")
            if test.search(old) and test.search(body):
                yield (*key, "class-switch", word, 6, 1, "v1-class-switch")
        for word in sorted(set(ODD_TEST.findall(old)) & set(ODD_TEST.findall(body))):
            if word in old_classes or NAMED_OBJECT.search(word):
                yield (*key, "odd-test", word, 1, 1, "v1-immediate-bit")
        for match in re.finditer(rf"\(\+ ({OPERAND}) 6\)", body):
            word = match[1]
            if match[0] in old and NAMED_OBJECT.search(word):
                yield (*key, "construct", word, 6, 1, "symbol-or-float-name")


def negative_control():
    key = ("probe", 1)
    before = {key: "(defun probe (sym) (if (= (logand sym 7) 6) (ptr-read-u64 sym 18) 0))"}
    repaired = {key: "(defun probe (sym) (if (= (logand sym 7) 3) (ptr-read-u64 sym 21) 0))"}
    planted = {key: repaired[key].replace("sym 21", "sym 18")}
    assert not list(candidates(before, repaired))
    assert list(candidates(before, planted)) == [(*key, "offset", "sym", 24, 1, "split-class-test")]
    key = ("nested", 1)
    before = {key: "(defun nested (rv) (ptr-read-u64 (ptr-read-u64 rv 2) 10))"}
    repaired = {key: "(defun nested (rv) (ptr-read-u64 (ptr-read-u64 rv 2) 13))"}
    assert not list(candidates(before, repaired))
    assert list(candidates(before, before)) == [(*key, "nested-offset", "(ptr-read-u64 rv 2)", 16, 1, "v1-nested-field")]

    key = ("dispatch", 1)
    before = {key: "(defun dispatch (word) (let* ((kind (logand word 7))) (= kind 6)))"}
    repaired = {key: "(defun dispatch (word) (let* ((kind (logand word 7))) (if (= (logand word 7) 6) 1 (= (logand word 7) 3))))"}
    assert not list(candidates(before, repaired))
    assert list(candidates(before, before)) == [(*key, "class-switch", "word", 6, 1, "v1-class-switch")]



def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("before", type=Path, nargs="?")
    parser.add_argument("trial", type=Path, nargs="?")
    parser.add_argument("--self-test", action="store_true")
    args = parser.parse_args()
    if args.self_test:
        negative_control()
        print("negative controls PASS (repaired clean, planted displacement, nested field and class switch detected)")
    if args.before and args.trial:
        before, trial = [DEFINITIONS(path, True) for path in (args.before, args.trial)]
        print("definition\toccurrence\toperation\toperand\tfield-or-tag\tcount\tevidence")
        for row in candidates(before, trial):
            print(*row, sep="\t")
    elif not args.self_test:
        parser.error("provide both generated-unit files or --self-test")


if __name__ == "__main__":
    main()
