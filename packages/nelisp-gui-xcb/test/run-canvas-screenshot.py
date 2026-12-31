#!/usr/bin/env python3
"""Compare canvas images on screen with the source and with GNU Emacs 32.

run-canvas-screenshot.py --gnu EMACS32 [--out DIR] [--negative]

NELISP_BIN names the reader of the already built GUI image.  Each editor
runs on its own private Xvfb.  --negative alters one expected pixel; the
run must then fail.  Needs xvfb-run and ImageMagick.
"""
import argparse
import json
import os
import resource
import subprocess
import sys
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
PALETTE = [(255, 0, 0), (0, 192, 0), (0, 0, 255), (224, 160, 0), (192, 0, 192)]
SERVER = ["xvfb-run", "-a", "-s", "-screen 0 1280x900x24 -dpi 96 -nolisten tcp"]


def source(x, y, scene):
    shift = 0 if scene < 4 else 2
    if scene == 5 and 10 <= x < 34 and 8 <= y < 29:
        shift = 3
    return PALETTE[(x // 6 + y // 5 + ((x + 3 * y) % 11 == 0) + shift) % 5]


def capture(env):
    data = subprocess.check_output(
        ["import", "-window", "root", "-depth", "8", "ppm:-"], env=env, timeout=30)
    head = data.split(b"\n", 3)
    width, height = map(int, head[1].split())
    return width, height, head[3], data


def picture(shot):
    """Return the box of saturated pixels and its pixel rows."""
    width, height, raster, _ = shot
    xs, ys = [], []
    for y in range(height):
        row = raster[3 * width * y:3 * width * (y + 1)]
        for x in range(width):
            p = row[3 * x:3 * x + 3]
            # Gray text, decorations and antialiasing stay below this.
            if max(p) - min(p) >= 150:
                xs.append(x)
                ys.append(y)
    if not xs:
        return None
    box = (min(xs), min(ys), max(xs) - min(xs) + 1, max(ys) - min(ys) + 1)
    rows = [[tuple(raster[3 * (width * y + x):3 * (width * y + x) + 3])
             for x in range(box[0], box[0] + box[2])]
            for y in range(box[1], box[1] + box[3])]
    return box, rows


def text_follows(shot, box):
    width, _, raster, _ = shot
    x0, y0, w, h = box
    return any(max(raster[3 * (width * y + x):3 * (width * y + x) + 3]) < 100
               for y in range(y0, y0 + h)
               for x in range(x0 + w, min(width, x0 + w + 80)))


def run(command, directory, env, out, name, cwd):
    """Run one editor through every scene and return its pictures."""
    display = directory / "display"
    wrapper = 'echo "$DISPLAY $XAUTHORITY" > "$0"; exec "$@"'
    log = (directory / "log").open("wb")
    process = subprocess.Popen(
        SERVER + ["sh", "-c", wrapper, str(display)] + command, cwd=cwd,
        env=env, stdout=log, stderr=log, stdin=subprocess.DEVNULL,
        start_new_session=True)
    results = {}
    try:
        for scene in range(1, 6):
            ready = directory / f"ready-{scene}"
            end = time.monotonic() + 90
            while not ready.exists():
                if (directory / f"error-{scene}").exists():
                    sys.exit(f"{name}: scene {scene}: " +
                             (directory / f"error-{scene}").read_text())
                if time.monotonic() > end or process.poll() is not None:
                    sys.exit(f"{name}: scene {scene} never appeared")
                time.sleep(0.2)
            time.sleep(1.0)
            server, authority = display.read_text().split()
            shot = capture(dict(env, DISPLAY=server, XAUTHORITY=authority))
            found = picture(shot)
            if found is None:
                sys.exit(f"{name}: scene {scene}: no picture")
            results[scene] = (found[0], found[1], text_follows(shot, found[0]))
            if out:
                subprocess.run(["convert", "ppm:-", str(out / f"{name}-scene{scene}.png")],
                               input=shot[3], check=True, timeout=30)
            (directory / f"go-{scene}").touch()
        process.wait(timeout=30)
    finally:
        if process.poll() is None:
            os.killpg(process.pid, 15)
            process.wait(timeout=30)
        log.close()
    return results


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--gnu", required=True)
    parser.add_argument("--out", type=Path)
    parser.add_argument("--negative", action="store_true")
    parser.add_argument("--load", action="append", default=[],
                        help="load this file into the GUI image first")
    args = parser.parse_args()
    reader = os.environ["NELISP_BIN"]
    bundle = ROOT / "build/nemacs-gui-bootstrap.el"
    image = subprocess.check_output(
        ["bash", str(ROOT / "tools/c-core-image.sh"), "path"], text=True, timeout=60,
        env=dict(os.environ, C_CORE_IMAGE_BUNDLE=str(bundle))).strip()
    resource.setrlimit(resource.RLIMIT_STACK,
                       (resource.RLIM_INFINITY, resource.RLIM_INFINITY))
    shots = {}
    with tempfile.TemporaryDirectory() as temporary:
        for name in ("gnu", "nemacs"):
            directory = Path(temporary) / name
            (directory / "home").mkdir(parents=True)
            env = dict(os.environ, HOME=str(directory / "home"))
            for key in ("DISPLAY", "WAYLAND_DISPLAY", "XAUTHORITY"):
                env.pop(key, None)
            start = (f"(progn (load {json.dumps(str(HERE / 'canvas-screenshot.el'))} nil t)"
                     f" (setq canvas-shot-directory {json.dumps(str(directory))})"
                     " (canvas-shot-start))")
            if name == "gnu":
                command = [args.gnu, "-Q", "--eval", start]
                cwd = directory
            else:
                loads = "".join(f"(load {json.dumps(str(Path(f).resolve()))} nil t) "
                                for f in args.load)
                options = ("(setq nemacs-main-options '(:frontend xcb :driver nelisp"
                           " :no-banner t :init-file-user nil :inhibit-startup-screen t))")
                command = [reader, "--cold-load-from", image, "--eval",
                           f"(progn {loads}{start} {options} (nemacs-main))"]
                cwd = ROOT
            shots[name] = run(command, directory, env, args.out, name, cwd)
    failures = []
    for scene in range(1, 6):
        gnu_box, gnu_rows, gnu_text = shots["gnu"][scene]
        box, rows, text = shots["nemacs"][scene]
        if args.negative and scene in (1, 4, 5):
            gnu_rows[3][3] = (1, 2, 3)
        scale = 2 if scene == 3 else 1
        if box[2:] != (60 * scale, 40 * scale) or gnu_box[2:] != box[2:]:
            failures.append(f"scene {scene}: size {box[2:]}, GNU {gnu_box[2:]}")
            continue
        differ = sum(a != b for r, s in zip(rows, gnu_rows) for a, b in zip(r, s))
        wrong = 0
        if scale == 1:
            wrong = sum(rows[y][x] != source(x, y, scene)
                        for y in range(40) for x in range(60))
        print(f"scene {scene}: {box[2]}x{box[3]}, {differ} pixels differ from GNU, "
              f"{wrong} from the source, text follows {text}")
        if differ or wrong or not text or not gnu_text:
            failures.append(f"scene {scene} failed")
    print("FAIL " + "; ".join(failures) if failures else "PASS canvas screenshots")
    sys.exit(bool(failures))


if __name__ == "__main__":
    main()
