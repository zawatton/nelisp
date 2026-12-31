#!/usr/bin/env python3
"""Compare file and :data images on screen with GNU Emacs 32.

run-image-screenshot.py --gnu EMACS32 [--out DIR] [--negative] [--load FILE]

NELISP_BIN names the reader of the already built GUI image.  Fixtures are
generated from a fixed seed in a temporary directory, and each editor runs
on its own private Xvfb.  The band between two marker images is compared.
Scenes without scaling must not differ in any pixel; scaled and lossy
scenes allow a channel difference of TOLERANCE.  --negative alters one
expected pixel; the run must then fail.  Needs xvfb-run and ImageMagick.
"""
import argparse
import importlib.util
import json
import os
import resource
import shutil
import subprocess
import sys
import tempfile
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location(
    "canvas_shot", HERE / "run-canvas-screenshot.py")
canvas = importlib.util.module_from_spec(spec)
spec.loader.exec_module(canvas)
ROOT = canvas.ROOT
SCENES = 12
# Scaled by cairo in both editors, or decoded from lossy data.
TOLERANCE = {4: 40, 5: 40}
MARKER = bytes((255, 0, 255))


def fixtures(directory):
    def magick(*arguments):
        subprocess.run(["convert", "-seed", "7", *arguments],
                       cwd=directory, check=True, timeout=30)
    magick("-size", "16x16", "xc:#ff00ff", "PNG24:marker.png")
    magick("-size", "40x30", "plasma:red-blue", "PNG24:rgb.png")
    magick("rgb.png", "(", "-size", "30x40", "gradient:", "-rotate", "90", ")",
           "-alpha", "off", "-compose", "CopyOpacity", "-composite",
           "PNG32:alpha.png")
    magick("-size", "40x30", "xc:none", "-fill", "#20a040", "-draw",
           "rectangle 5,5 30,20", "-fill", "#c08000", "-draw",
           "rectangle 12,10 36,27", "+antialias", "PNG8:palette.png")
    magick("-size", "30x20", "gradient:#000000-#ffffff", "-colorspace", "Gray",
           "-define", "png:color-type=0", "-depth", "8", "grey.png")
    magick("grey.png", "(", "-size", "20x30", "gradient:", "-rotate", "90", ")",
           "-alpha", "off", "-compose", "CopyOpacity", "-composite",
           "-define", "png:color-type=4", "grey-alpha.png")
    magick("-size", "30x20", "plasma:green-yellow", "-depth", "16",
           "PNG48:deep.png")
    magick("-size", "2000x40", "gradient:#0040ff-#40ff00", "PNG24:wide.png")
    magick("rgb.png", "bitmap.pbm")
    (directory / "damaged.png").write_bytes(
        (directory / "rgb.png").read_bytes()[:80])
    (directory / "not.png").write_text("this is not a PNG file\n")


def markers(shot):
    """Return the top-left corners of the two marker images."""
    width, height, raster, _ = shot
    found = []
    for y in range(height):
        row = raster[3 * width * y:3 * width * (y + 1)]
        x = row.find(MARKER * 16)
        if x >= 0 and (not found or y >= found[-1][1] + 16):
            found.append((x // 3, y))
    return found


def band(shot):
    """Return the height and pixel rows between the markers."""
    width, _, raster, _ = shot
    found = markers(shot)
    if len(found) != 2:
        return None
    (x, top), (_, bottom) = found
    right = min(width, x + 700)
    return bottom - top, [raster[3 * (width * y + x):3 * (width * y + right)]
                          for y in range(top + 16, bottom)]


def run(command, directory, env, out, name, cwd):
    display = directory / "display"
    wrapper = 'echo "$DISPLAY $XAUTHORITY" > "$0"; exec "$@"'
    log = (directory / "log").open("wb")
    process = subprocess.Popen(
        canvas.SERVER + ["sh", "-c", wrapper, str(display)] + command, cwd=cwd,
        env=env, stdout=log, stderr=log, stdin=subprocess.DEVNULL,
        start_new_session=True)
    results = {}
    try:
        for scene in range(1, SCENES + 1):
            ready = directory / f"ready-{scene}"
            end = time.monotonic() + 45
            while not ready.exists():
                error = directory / f"error-{scene}"
                if error.exists():
                    sys.exit(f"{name}: scene {scene}: {error.read_text()}")
                if time.monotonic() > end or process.poll() is not None:
                    sys.exit(f"{name}: scene {scene} never appeared: "
                             + (directory / "log").read_text(errors="replace")[-600:])
                time.sleep(0.1)
            time.sleep(0.6)
            server, authority = display.read_text().split()
            shot = canvas.capture(
                dict(env, DISPLAY=server, XAUTHORITY=authority))
            if out:
                subprocess.run(
                    ["convert", "ppm:-", "-crop", "720x260+0+0",
                     str(out / f"{name}-image{scene}.png")],
                    input=shot[3], check=True, timeout=30)
            results[scene] = band(shot)
            (directory / f"go-{scene}").touch()
        process.wait(timeout=30)
    finally:
        if process.poll() is None:
            os.killpg(process.pid, 15)
            process.wait(timeout=30)
        log.close()
    messages = directory / "messages"
    return results, messages.read_text() if messages.exists() else ""


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--gnu", required=True)
    parser.add_argument("--out", type=Path)
    parser.add_argument("--negative", action="store_true")
    parser.add_argument("--load", action="append", default=[])
    args = parser.parse_args()
    reader = os.environ["NELISP_BIN"]
    bundle = ROOT / "build/nemacs-gui-bootstrap.el"
    image = subprocess.check_output(
        ["bash", str(ROOT / "tools/c-core-image.sh"), "path"], text=True,
        timeout=60,
        env=dict(os.environ, C_CORE_IMAGE_BUNDLE=str(bundle))).strip()
    resource.setrlimit(resource.RLIMIT_STACK,
                       (resource.RLIM_INFINITY, resource.RLIM_INFINITY))
    shots, messages = {}, {}
    with tempfile.TemporaryDirectory() as temporary:
        source = Path(temporary) / "fixtures"
        source.mkdir()
        fixtures(source)
        for name in ("gnu", "nemacs"):
            directory = Path(temporary) / name
            shutil.copytree(source, directory)
            (directory / "home").mkdir()
            env = dict(os.environ, HOME=str(directory / "home"))
            for key in ("DISPLAY", "WAYLAND_DISPLAY", "XAUTHORITY"):
                env.pop(key, None)
            scenes = json.dumps(str(HERE / "image-screenshot.el"))
            start = (f"(progn (load {scenes} nil t)"
                     f" (setq image-shot-directory {json.dumps(str(directory))})"
                     " (image-shot-start))")
            if name == "gnu":
                command, cwd = [args.gnu, "-Q", "--eval", start], directory
            else:
                loads = "".join(
                    f"(load {json.dumps(str(Path(f).resolve()))} nil t) "
                    for f in args.load)
                options = ("(setq nemacs-main-options '(:frontend xcb"
                           " :driver nelisp :no-banner t :init-file-user nil"
                           " :inhibit-startup-screen t))")
                command = [reader, "--cold-load-from", image, "--eval",
                           f"(progn {loads}{start} {options} (nemacs-main))"]
                cwd = ROOT
            shots[name], messages[name] = run(
                command, directory, env, args.out, name, cwd)
    failures = []
    for scene in range(1, SCENES + 1):
        expected, actual = shots["gnu"][scene], shots["nemacs"][scene]
        if expected is None or actual is None:
            failures.append(f"scene {scene}: markers missing "
                            f"(GNU {expected is not None})")
            continue
        rows = [bytearray(row) for row in expected[1]]
        if args.negative and scene == 1:
            rows[3][9] ^= 0x80
        if actual[0] != expected[0]:
            failures.append(f"scene {scene}: height {actual[0]}, "
                            f"GNU {expected[0]}")
            continue
        differ, most = 0, 0
        for a, b in zip(actual[1], rows):
            if a != b:
                for x in range(0, len(b), 3):
                    delta = max(abs(a[x + c] - b[x + c]) for c in range(3))
                    differ += delta > 0
                    most = max(most, delta)
        print(f"scene {scene}: height {actual[0]}, {differ} differ, max {most}")
        if most > TOLERANCE.get(scene, 0):
            failures.append(f"scene {scene} differs")
    for wanted in ("Cannot find image file", "PNG error", "Not a PNG file"):
        for name in ("gnu", "nemacs"):
            count = messages[name].count(wanted)
            print(f"{name}: {count} x {wanted!r}")
    if args.out:
        for name in messages:
            (args.out / f"{name}-messages.txt").write_text(messages[name])
    if messages["nemacs"].count("Cannot find image file") != 1:
        failures.append("missing file not reported exactly once")
    print("FAIL " + "; ".join(failures) if failures else "PASS image screenshots")
    sys.exit(bool(failures))


if __name__ == "__main__":
    main()
