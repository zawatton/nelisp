"""Check PE overlays, resources and optional under-Wine execution."""

import hashlib
import json
import os
from pathlib import Path
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tools"))
from nelisp_project_payload import pack, unpack
from nelisp_project_pe import windows_metadata


def icon_bytes():
    pixel = struct.pack("<IIIHHIIIIII", 40, 1, 2, 1, 32, 0, 4, 0, 0, 0, 0)
    pixel += b"\x30\x60\xa0\xff" + bytes(4)
    header = struct.pack("<HHHBBBBHHII", 0, 1, 1, 1, 1, 0, 0, 1, 32, len(pixel), 22)
    return header + pixel


class ProjectPE(unittest.TestCase):
    def test_overlay_and_pe_metadata(self):
        emacs = os.environ.get("EMACS", "emacs")
        with tempfile.TemporaryDirectory(prefix="nelisp-pe-") as temp:
            root = Path(temp)
            subprocess.run([emacs, "-Q", "--batch", "-L", str(ROOT / "lisp"), "-l",
                            str(ROOT / "tools/ai/com-dll/com-sample.el"),
                            "--eval", f'(nelisp-com-sample-build-all "{root}")'],
                           check=True, capture_output=True, timeout=60)
            runtime = (root / "client.exe").read_bytes()
            source = '(princ "こんにちは")'.encode()
            for subsystem, label in (("console", "Windows CUI"), ("gui", "Windows GUI")):
                pe = windows_metadata(runtime, subsystem, "hello", "1.2.3", icon_bytes())
                binary = pack(pe, source)
                self.assertEqual(unpack(binary)[0], source)
                app = root / f"{subsystem}.exe"
                app.write_bytes(binary)
                headers = subprocess.check_output(["objdump", "-p", str(app)], text=True)
                self.assertIn(label, headers)
                self.assertIn("Resource Directory [.rsrc]", headers)
                for kind in ("0x000003", "0x00000e", "0x000010"):
                    self.assertIn(f"Entry: ID: {kind}", headers)
                self.assertIn("VS_VERSION_INFO".encode("utf-16le"), pe)
                self.assertIn("1.2.3".encode("utf-16le"), pe)
            with self.assertRaisesRegex(ValueError, "checksum"):
                unpack(binary[:-161] + bytes([binary[-161] ^ 1]) + binary[-160:])
            with self.assertRaisesRegex(ValueError, "PE signature"):
                windows_metadata(runtime[:60] + bytes(4) + runtime[64:], "console", "hello", "1.2.3")
            with self.assertRaisesRegex(ValueError, "ICO"):
                windows_metadata(runtime, "console", "hello", "1.2.3", icon_bytes()[:-1])

    @unittest.skipUnless(os.environ.get("NELISP_WINDOWS_RUNTIME") and shutil.which("wine"),
                         "Win64 application runtime or Wine unavailable")
    def test_wine_args_utf8_paths_and_damage(self):
        with tempfile.TemporaryDirectory(prefix="nelisp Win64 日本語 ") as temp:
            root = Path(temp)
            cli = [sys.executable, str(ROOT / "tools/nelisp-project.py")]
            subprocess.run([*cli, "new", "hello"], cwd=root, capture_output=True, check=True)
            project = root / "hello"
            (project / "src/main.nl").write_text(
                '(defun main () (write-region (mapconcat #\'identity command-line-args-left "|") '
                'nil "結果.txt" nil \'silent))\n', encoding="utf-8")
            icon = project / "hello.ico"
            icon.write_bytes(icon_bytes())
            for subsystem in ("console", "gui"):
                subprocess.run([*cli, "build", "--target", "windows-x86_64", "--subsystem",
                                subsystem, "--icon", str(icon)], cwd=project,
                               capture_output=True, check=True, timeout=30)
                isolated = root / f"配布 {subsystem}"
                isolated.mkdir()
                app = isolated / "実行.exe"
                shutil.copy2(project / "target/hello.exe", app)
                with (project / "target/hello.exe.build.json").open(encoding="utf-8") as stream:
                    self.assertEqual(json.load(stream)["binary_sha256"], hashlib.sha256(app.read_bytes()).hexdigest())
                run = ["wine", str(app), "", "日本語", "--help", 'a"b']
                completed = subprocess.run(run, cwd=isolated, capture_output=True, timeout=90)
                self.assertEqual(completed.returncode, 0, completed.stderr)
                output = isolated / "結果.txt"
                self.assertEqual(output.read_text(encoding="utf-8"), '|日本語|--help|a"b')
                output.unlink()
                app.write_bytes(app.read_bytes()[:-1])
                damaged = subprocess.run(run, cwd=isolated, capture_output=True, timeout=90)
                self.assertNotEqual(damaged.returncode, 0)
                self.assertFalse(output.exists())


if __name__ == "__main__":
    unittest.main()
