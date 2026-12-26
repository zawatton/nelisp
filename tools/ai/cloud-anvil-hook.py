#!/usr/bin/env python3
"""PreToolUse hook: Lisp sources of nelisp are searched, read and edited with anvil (owner's rule, 2026-12-26).

Refuses (exit 2) a Bash command that searches, prints or edits *.el files below lisp/, packages/ or scripts/ of a
nelisp tree (any checkout or worktree) with grep, sed, awk, cat, Python and the like.  Allowed: tests, logs, data,
other repositories, GNU's sources, filters in a pipe, and everything when anvil-call is missing.  Any error in here
allows the command.  A command that anvil can't do starts with ANVIL_BYPASS='reason'; the reason is logged.
Log: $ANVIL_HOOK_LOG, /tmp/anvil-hook.log in cloud sessions, ~/.cache/anvil-hook.log elsewhere.
Used by Notes/.claude/settings.json and, as tools/ai/cloud-anvil-hook.py, by the cloud base branches of nelisp
(never merged into main there).  Test: bin/claude-anvil-lisp-guard-test.py."""
import json, os, re, shlex, shutil, sys, time

REMOTE = os.environ.get("CLAUDE_CODE_REMOTE") == "true"
LOG = os.environ.get("ANVIL_HOOK_LOG") or ("/tmp/anvil-hook.log" if REMOTE else os.path.expanduser("~/.cache/anvil-hook.log"))
SEARCH = {"grep", "egrep", "fgrep", "rg", "ag"}
READ = {"sed", "awk", "gawk", "mawk", "cat", "head", "tail", "less", "more", "nl", "bat"}
EDIT = {"perl", "ed", "ex", "tee", "patch"}
WRAP = {"sudo", "time", "nice", "env", "command", "timeout", "xargs", "then", "do", "else", "if", "while", "!", "{", "("}
SRC = re.compile(r"^(?:\./)?(?:lisp|packages|scripts)(?:/|$)")
HELP = """Lisp sources are handled with anvil in this repository (owner's rule). Instead:
  search  %(anvil)s defs-search name=NAME | ... defs-references symbol=NAME
  read    %(anvil)s nested-defun-read file=lisp name=NAME      (one definition, also inside quoted units)
  edit    %(anvil)s nested-defun-replace ... | ... file-replace-string path=FILE old-string=@A new-string=@B | file-batch
Run it inside the source tree. Tool names: --list. An MCP server of anvil has the same tools.
If anvil can't do this step, start the command with ANVIL_BYPASS='why' and note the gap for a patch."""


def log(kind, text):
    try:
        with open(LOG, "a") as f:
            f.write("%s\t%s\t%s\n" % (time.strftime("%F %T"), kind, " ".join(text.split())[:300]))
    except OSError:
        pass


def tree(path):
    """The nelisp tree that holds PATH, or None."""
    while path != os.path.dirname(path):
        if os.path.isfile(os.path.join(path, "scripts", "nelisp-standalone-build.el")):
            return path
        path = os.path.dirname(path)
    return None


def source(word, cwd, dirs=False):
    """True when WORD names Lisp source of a nelisp tree (with DIRS also a source directory)."""
    p = os.path.normpath(os.path.join(cwd, os.path.expanduser(word)))
    root = tree(p)
    if not root:
        return False
    rel = os.path.relpath(p, root)
    if not SRC.match(rel):
        return False
    return rel.endswith(".el") or (dirs and (os.path.isdir(p) or rel.endswith("*")))


def expand(word, env):
    return re.sub(r"\$(?:\{(\w+)\}|(\w+))", lambda m: env.get(m[1] or m[2], m[0]), word)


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


def python_edit(text, cwd):
    if not re.search(r"write_text|\.write\(|open\([^)]*['\"][wa]\+?['\"]|fileinput", text):
        return False
    return any(source(w, cwd) for w in re.findall(r"['\"]([^'\"\s]+\.el)['\"]", text))


def refuse(cmd, cwd):
    shell, bodies = split(cmd)
    env, python = dict(os.environ), None
    for seg, _ in segments(shell):
        seg = [expand(t, env) for t in seg]
        for i, t in enumerate(seg[:-1]):         # > lisp/x.el, >> lisp/x.el
            if t in (">", ">>") and source(seg[i + 1], cwd) and os.path.exists(os.path.join(cwd, seg[i + 1])):
                return "overwrites " + seg[i + 1]
        while seg and (seg[0] in WRAP or re.match(r"^\w+=|^-|^\d+[smh]?$", seg[0])):
            m = re.match(r"^(\w+)=(.*)", seg[0], re.S)
            if m:
                env[m[1]] = expand(m[2], env)
            seg = seg[1:]
        if not seg:
            continue
        name, args = os.path.basename(seg[0]), [expand(a, env) for a in seg[1:]]
        if name == "cd" and args:
            cwd = os.path.normpath(os.path.join(cwd, os.path.expanduser(args[0])))
            continue
        if name == "git" and args[:1] == ["grep"]:
            name, args = "grep", args[1:]
        if name.startswith("python"):
            python = cwd
            if python_edit(" ".join(args), cwd):
                return "Python edit"
            # python3 - FILE.el <<'X' ... write
            if "-" in args and any(source(a, cwd) for a in args) and re.search(r"write_text|\.write\(|['\"][wa]\+?['\"]\)", bodies):
                return "Python edit"
        if name in SEARCH | READ | EDIT:
            files = [a for a in args if not a.startswith("-")]
            if name in SEARCH | {"sed", "awk", "gawk", "mawk", "perl"} and not any(a == "-e" or a == "-f" for a in args):
                files = files[1:]                # the pattern or program
            for a in files:
                if source(a, cwd, dirs=name in SEARCH):
                    return "%s on %s" % (name, a)
    if python and python_edit(bodies, python):
        return "Python edit"
    return None


def main():
    notes = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    anvil = shutil.which("anvil-call")
    if not anvil and not REMOTE:
        anvil = os.path.join(notes, "bin", "nelisp-anvil")
        if not os.access(anvil, os.X_OK) or not any(
                os.access(os.path.join(notes, "dev", d, "bin", "anvil-call"), os.X_OK)
                for d in ("anvil-worktrees/nested-tools", "anvil.el")):
            anvil = None
    if not anvil:
        return 0
    data = json.load(sys.stdin)
    cmd = data.get("tool_input", {}).get("command", "")
    if re.match(r"\s*(?:export\s+)?ANVIL_BYPASS=\S", cmd):
        log("bypass", cmd)
        return 0
    root = os.environ.get("CLAUDE_PROJECT_DIR") or os.getcwd()
    why = refuse(cmd, data.get("cwd") or root)
    if not why:
        return 0
    log("refused", why + " :: " + cmd)
    print("Refused: %s.\n%s" % (why, HELP % {"anvil": anvil}), file=sys.stderr)
    return 2


if __name__ == "__main__":
    try:
        code = main()
    except Exception as e:                       # never block a lane by a defect of this file
        log("error", repr(e))
        code = 0
    sys.exit(code)
