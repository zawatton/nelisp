#!/usr/bin/env python3
"""Generate synthetic Embark/Consult load fixtures in a build directory."""

import argparse
import string
from pathlib import Path


def write_library(directory, feature, forms):
    header = f";;; {feature}.el --- Synthetic load fixture -*- lexical-binding: t; -*-"
    body = "\n\n".join([header, *forms, f"(provide '{feature})"])
    (directory / f"{feature}.el").write_text(body + "\n", encoding="utf-8")


def generate(directory):
    directory.mkdir(parents=True, exist_ok=True)
    for feature, map_count, option_count, dependency in (
        ("embark", 26, 45, "compat"),
        ("consult", 8, 25, "embark"),
    ):
        forms = [
            f"(require '{dependency})",
            "(require 'cl-lib)",
            "(require 'cl-generic)",
            f'(defgroup {feature}-fixture nil "Synthetic fixture." :group \'convenience)',
            f"(cl-defun {feature}-fixture-command (&key value) (interactive) value)",
            f'(cl-defgeneric {feature}-fixture-dispatch (value) "Dispatch VALUE.")',
            f"(cl-defmethod {feature}-fixture-dispatch ((value string)) (length value))",
        ]
        for index in range(map_count):
            parent = f"  :parent {feature}-fixture-map-{index - 1}\n" if index % 4 else ""
            bindings = [f'  "{string.ascii_letters[key]}" #\'{feature}-fixture-command'
                        for key in range(10 + index % 24)]
            bindings.extend([
                f'  "C-c C-x x" #\'{feature}-fixture-command',
                f'  "<remap> <forward-char>" #\'{feature}-fixture-command',
            ])
            forms.append(
                f'(defvar-keymap {feature}-fixture-map-{index}\n'
                f'  :doc "Synthetic keymap."\n{parent}' + "\n".join(bindings) + ")"
            )
        for index in range(option_count):
            forms.append(
                f"(defcustom {feature}-fixture-option-{index} nil\n"
                '  "Synthetic option."\n'
                "  :type '(repeat (choice symbol (cons string (repeat function))))\n"
                f"  :group '{feature}-fixture)"
            )
        forms.extend([
            f"(defun {feature}-fixture-hook () nil)",
            f"(defun {feature}-fixture-advice (&rest _arguments) nil)",
            f"(advice-add '{feature}-fixture-command :before #'{feature}-fixture-advice)",
            f"(eval-after-load 'kmacro '(put '{feature}-fixture-command 'fixture-ready t))",
        ])
        write_library(directory, feature, forms)
    write_library(directory, "embark-consult", ["(require 'embark)", "(require 'consult)"])


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    generate(parser.parse_args().directory)
