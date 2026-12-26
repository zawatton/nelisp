#!/bin/bash
# ci.sh "message": commit the index with the standard trailer
cd /home/user/nelisp; printf '%s\n\nClaude-Session: https://claude.ai/code/session_019VDncLURDXTzSoudcV31j7\nCo-Authored-By: Claude <noreply@anthropic.com>\n' "$1" | git commit -q -F - && git push -q -u origin cloud/gnutest1 2>&1 | tail -1; git log --oneline -1
