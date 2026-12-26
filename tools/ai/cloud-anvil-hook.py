#!/usr/bin/env python3
"""PreToolUse hook of Claude cloud sessions: Lisp sources are searched, read and edited with anvil.

Refuses (exit 2) a Bash command that searches, prints or edits *.el files below lisp/, packages/ or scripts/ of
this repository with grep, sed, awk, cat, Python and the like.  Allowed: tests, logs, data, GNU's sources, filters
in a pipe, files outside those directories, and everything when anvil-call is missing.  Any error in here allows
the command.  A command that anvil can't do starts with ANVIL_BYPASS='reason'; the reason is logged.
Log: /tmp/anvil-hook.log (one line per refusal or bypass).  Only for cloud sessions; never merged into main."""
import json, os, re, shlex, shutil, sys, time

LOG = os.environ.get("ANVIL_HOOK_LOG", "/tmp/anvil-hook.log")
SEARCH = {"grep", "egrep", "fgrep", "rg", "ag"}
READ = {"sed", "awk", "gawk", "mawk", "cat", "head", "tail", "less", "more", "nl", "bat"}
EDIT = {"perl", "ed", "ex", "tee", "patch"}
WRAP = {"sudo", "time", "nice", "env", "command", "timeout", "xargs", "then", "do", "else", "if", "while", "!", "{", "("}
SRC = re.compile(r"^(?:\./)?(?:lisp|packages|scripts)(?:/|$)")
HELP = """Lisp sources are handled with anvil in this repository (owner's rule). Instead:
  search  anvil-call defs-search name=NAME | anvil-call defs-references symbol=NAME
  read    anvil-call nested-defun-read file=lisp name=NAME      (one definition, also inside quoted units)
  edit    anvil-call nested-defun-replace ... | anvil-call file-replace-string path=FILE old-string=@A new-string=@B | file-batch
The MCP server "anvil" has the same tools; parameters: anvil-call --list.
If anvil can't do this step, start the command with ANVIL_BYPASS='why' and note the gap for a patch."""


def log(kind, text):
    try:
        with open(LOG, "a") as f:
            f.write("%s\t%s\t%s\n" % (time.strftime("%F %T"), kind, " ".join(text.split())[:300]))
    except OSError:
        pass


def source(word, root, cwd, dirs=False):
    """True when WORD names Lisp source of the repository (with DIRS also a source directory)."""
    p = os.path.normpath(os.path.join(cwd, word))
    rel = os.path.relpath(p, root)
    if not SRC.match(rel):
        return False
    return rel.endswith(".el") or (dirs and (os.path.isdir(p) or rel.endswith("*")))


def split(cmd):
    """CMD without here-document bodies, and the bodies."""
    out, bodies, end = [], [], []
    for line in cmd.split("\n"):
        if end:
            if line.strip() == end[0]:
                end.pop(0)
            else:
                bodies.append(line)
            continue
        out.append(line)
        end = re.findall(r"(?<!<)<<-?\s*['\"]?([A-Za-z_]\w*)['\"]?", line)
    return "\n".join(out), "\n".join(bodies)


def segments(cmd):
    lex = shlex.shlex(cmd.replace("\n", " ; "), posix=True, punctuation_chars=";|&()<>")
    lex.whitespace_split = True
    lex.commenters = ""
    seg, piped = [], False
    for t in lex:
        if t and set(t) <= set(";|&()"):
            yield seg, piped
            seg, piped = [], t == "|"
        else:
            seg.append(t)
    yield seg, piped


def python_edit(text):
    writes = re.search(r"write_text|\.write\(|open\([^)]*['\"][wa]\+?['\"]|fileinput", text)
    return writes and re.search(r"['\"](?:\./)?(?:lisp|packages|scripts)/[^'\"\s]*\.el['\"]", text)


def refuse(cmd, root, cwd):
    shell, bodies = split(cmd)
    uses_python = False
    for seg, _ in segments(shell):
        for i, t in enumerate(seg[:-1]):         # > lisp/x.el, >> lisp/x.el
            if t in (">", ">>") and source(seg[i + 1], root, cwd) and os.path.exists(os.path.join(cwd, seg[i + 1])):
                return "overwrites " + seg[i + 1]
        while seg and (seg[0] in WRAP or re.match(r"^\w+=", seg[0]) or re.match(r"^-|^\d+[smh]?$", seg[0])):
            seg = seg[1:]
        if not seg:
            continue
        name, args = os.path.basename(seg[0]), seg[1:]
        if name == "cd" and args:
            cwd = os.path.normpath(os.path.join(cwd, args[0]))
            continue
        if name == "git" and args[:1] == ["grep"]:
            name, args = "grep", args[1:]
        if name.startswith("python"):
            uses_python = True
            if python_edit(" ".join(args)):
                return "Python edit"
        if name in SEARCH | READ | EDIT:
            files = [a for a in args if not a.startswith("-")]
            if name in SEARCH | {"sed", "awk", "gawk", "mawk", "perl"} and not any(a == "-e" or a == "-f" for a in args):
                files = files[1:]                # the pattern or program
            for a in files:
                if source(a, root, cwd, dirs=name in SEARCH):
                    return "%s on %s" % (name, a)
    if uses_python and python_edit(bodies):
        return "Python edit"
    return None


def main():
    if os.environ.get("CLAUDE_CODE_REMOTE") != "true" or not shutil.which("anvil-call"):
        return 0
    data = json.load(sys.stdin)
    cmd = data.get("tool_input", {}).get("command", "")
    if re.match(r"\s*(?:export\s+)?ANVIL_BYPASS=\S", cmd):
        log("bypass", cmd)
        return 0
    root = os.environ.get("CLAUDE_PROJECT_DIR") or os.getcwd()
    why = refuse(cmd, root, data.get("cwd") or root)
    if not why:
        return 0
    log("refused", why + " :: " + cmd)
    print("Refused: %s.\n%s" % (why, HELP), file=sys.stderr)
    return 2


if __name__ == "__main__":
    try:
        code = main()
    except Exception as e:                       # never block a lane by a defect of this file
        log("error", repr(e))
        code = 0
    sys.exit(code)
