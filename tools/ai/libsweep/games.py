#!/usr/bin/env python3
"""Start and quit each play/ game in a terminal session, on GNU and on NeLisp.

  python3 tools/ai/libsweep/games.py [--out DIR] [--only NAME ...]

Needs tmux, the terminal runtime dump (make -f mk/emacs-lib.mk
bake-terminal-runtime-dump) and NEMACS_NELISP if the binary is not
target/nelisp.  For each game: M-x NAME, record the buffer and the echo area,
quit, then C-x C-c and check that the editor exited.
"""
import argparse, concurrent.futures, os, re, subprocess, tempfile, time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[3]
# command, keys that answer its questions, keys that leave the game
GAMES = [
    ('5x5', [], ['q']), ('animate-birthday-present', ['Enter'], []),
    ('blackbox', [], ['C-x', 'k', 'Enter']), ('bubbles', [], ['q']),
    ('decipher', [], ['C-x', 'k', 'Enter']), ('dissociated-press', [], []),
    ('doctor', [], ['C-x', 'k', 'Enter']), ('dunnet', [], ['C-x', 'k', 'Enter']),
    ('gomoku', ['n'], ['C-x', 'k', 'Enter']), ('hanoi', [], ['q']),
    ('life', ['Enter'], ['C-g', 'C-x', 'k', 'Enter']), ('mpuz', [], ['C-x', 'k', 'Enter']),
    ('pong', [], ['q']), ('snake', [], ['q']), ('solitaire', [], ['q']),
    ('tetris', [], ['q']), ('zone', ['x'], []),
]


def tmux(*args):
    return subprocess.run(['tmux', '-L', 'games', *args], capture_output=True, text=True).stdout


def screen(session):
    return tmux('capture-pane', '-p', '-t', session).split('\n')


def wait(session, test, limit):
    end = time.monotonic() + limit
    while time.monotonic() < end:
        lines = screen(session)
        if test(lines):
            return True
        time.sleep(0.25)
    return False


def mode_line(lines):
    """The buffer name of the bottom mode line, or None."""
    for line in reversed(lines):
        match = re.match(r'^\s?[-U:@*%=]{3,}\s+(?:F\d+\s+)?(\S+)', line)
        if match:
            return match.group(1)
    return None


def play(side, game, out):
    name, answers, leave = game
    session = f'{side}-{name}'
    home = tempfile.mkdtemp()
    env = f'HOME={home} LANG=C.UTF-8 LC_ALL=C.UTF-8 TERM=screen-256color'
    if side == 'gnu':
        command = f'{env} emacs -nw -Q'
    else:
        command = (f'{env} NEMACS_NELISP={os.environ.get("NEMACS_NELISP", ROOT / "target/nelisp")} '
                   f'NEMACS_RUNTIME_DUMP={ROOT}/build/nemacs-terminal-runtime.dump {ROOT}/bin/nemacs-nw -Q')
    tmux('new-session', '-d', '-s', session, '-x', '100', '-y', '40',
         f'{command}; echo EDITOR-EXITED $?; sleep 600')
    result = {'started': wait(session, mode_line, 60)}
    time.sleep(1)

    def send(*keys):
        for key in keys:
            tmux('send-keys', '-t', session, key)
            time.sleep(0.4)

    send('M-x')
    tmux('send-keys', '-t', session, '-l', name)
    send('Enter')
    time.sleep(3)
    send(*answers)
    time.sleep(1)
    lines = screen(session)
    result['buffer'] = mode_line(lines)
    tail = [l.strip() for l in lines if l.strip()]
    result['echo'] = tail[-1] if tail and mode_line([tail[-1]]) is None else ''
    (out / f'{side}-{name}.txt').write_text('\n'.join(lines))
    send(*leave)
    time.sleep(1)
    result['after'] = mode_line(screen(session))
    send('C-g', 'C-x', 'C-c')
    gone = lambda ls: any('EDITOR-EXITED' in l for l in ls)
    if not wait(session, gone, 5):
        # GNU asks before it kills a live process; answer and look again.
        tmux('send-keys', '-t', session, '-l', 'yes')
        send('Enter')
    result['exited'] = wait(session, gone, 15)
    (out / f'{side}-{name}.end.txt').write_text('\n'.join(screen(session)))
    tmux('kill-session', '-t', session)
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--out', type=Path, default=Path(tempfile.mkdtemp()))
    parser.add_argument('--only', action='append')
    parser.add_argument('--jobs', type=int, default=4)
    args = parser.parse_args()
    args.out.mkdir(parents=True, exist_ok=True)
    games = [g for g in GAMES if not args.only or g[0] in args.only]

    def both(game):
        return game[0], play('gnu', game, args.out), play('nl', game, args.out)

    with concurrent.futures.ThreadPoolExecutor(args.jobs) as pool:
        rows = list(pool.map(both, games))
    bad = 0
    for name, gnu, nl in rows:
        diffs = [f'{k}: gnu={gnu[k]!r} nl={nl[k]!r}' for k in ('started', 'buffer', 'after', 'exited')
                 if gnu[k] != nl[k]]
        bad += bool(diffs)
        print(f'{name}\t{"DIFFER" if diffs else "agree"}\t{"; ".join(diffs)}\techo gnu={gnu["echo"][:60]!r} nl={nl["echo"][:60]!r}')
    print(f'GAMES={len(rows)} AGREE={len(rows) - bad} DIFFER={bad} out={args.out}')


if __name__ == '__main__':
    main()
