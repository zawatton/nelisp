#!/usr/bin/env python3
"""Print a deterministic config-shaped package or a 300-heading Org file."""

import argparse

parser = argparse.ArgumentParser(description=__doc__)
parser.add_argument("fixture", choices=("config", "org"))
args = parser.parse_args()
if args.fixture == "org":
    for index in range(300):
        print(f"* TODO Heading {index} :synthetic:")
        print("A paragraph with [[https://example.org][a link]].")
    raise SystemExit

print(";;; gc-measure1-config.el -*- lexical-binding: t; -*-")
print("(defgroup g0-config nil \"Synthetic config.\" :group 'editing)")
print("(defvar g0-config-map (make-sparse-keymap))")
print("(defvar g0-config-entries nil)")
for index in range(300):
    print(f'(defcustom g0-config-option-{index} "{index}" "Synthetic option." :type \'string :group \'g0-config)')
    print(f'(defun g0-config-command-{index} () (interactive) (message "%s" g0-config-option-{index}))')
    print(f"(define-key g0-config-map (vector {1000 + index}) 'g0-config-command-{index})")
    print(f"(push (list 'g0-config-command-{index} g0-config-option-{index}) g0-config-entries)")
print("(provide 'gc-measure1-config)")
