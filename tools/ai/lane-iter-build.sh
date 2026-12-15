#!/usr/bin/env bash
# A full build establishes a content-verified native reuse boundary. See
# tools/ai/README.md, "Lane iteration builds" for safe inputs and final gates.
set -euo pipefail
cd "$(git rev-parse --show-toplevel)"
mkdir -p target
exec flock target/lane-iter-build.lock python3 tools/ai/lane-iter-build.py "$@"
