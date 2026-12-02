"""Integration tests for the check using Git and the pinned formatter."""

import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest


ROOT = Path(__file__).resolve().parent.parent
FORMATTED = "let f x = x + 1\n"
DRIFTED = "let f  x=x+1\n"


class FormatterCheck(unittest.TestCase):
    def setUp(self):
        checkout = tempfile.TemporaryDirectory(prefix="ochat-format-")
        self.addCleanup(checkout.cleanup)
        self.root = Path(checkout.name)
        self.env = dict(os.environ, GIT_CONFIG_GLOBAL=os.devnull, GIT_CONFIG_NOSYSTEM="1")
        (self.root / "scripts").mkdir()
        shutil.copyfile(ROOT / "scripts/check-ocamlformat.py", self.root / "scripts/check-ocamlformat.py")
        shutil.copyfile(ROOT / ".ocamlformat", self.root / ".ocamlformat")
        self.git("init", "--quiet", "--template=")
        self.git("config", "user.name", "Formatter test")
        self.git("config", "user.email", "formatter@example.invalid")
        self.git("config", "core.filemode", "true")
        self.write("legacy.ml", DRIFTED)
        self.write("clean.ml", FORMATTED)
        self.write("notes.txt", DRIFTED)
        self.git("add", ".")
        self.git("commit", "--quiet", "-m", "Baseline")
        self.base = self.git("rev-parse", "HEAD").strip()

    def write(self, path, contents):
        file = self.root / path
        file.parent.mkdir(parents=True, exist_ok=True)
        file.write_text(contents, encoding="utf-8")

    def git(self, *arguments):
        return subprocess.run(
            ["git", *arguments], cwd=self.root, env=self.env, check=True,
            capture_output=True, text=True,
        ).stdout

    def check(self, exit_code, *arguments):
        result = subprocess.run(
            [sys.executable, "check-ocamlformat.py", *arguments],
            cwd=self.root / "scripts", env=self.env, capture_output=True, text=True,
        )
        self.assertEqual(result.returncode, exit_code, result.stdout + result.stderr)
        return result

    def test_untouched_drift_and_untracked_source(self):
        self.write("untracked.ml", DRIFTED)
        self.assertIn("checked 0 files", self.check(0, "--base", self.base).stdout)
        inventory = self.check(0, "--inventory").stdout
        self.assertIn("2 files, 1 with drift", inventory)
        self.assertIn("Needs formatting: 'legacy.ml'", inventory)
        self.assertRegex(inventory, r"Drift SHA-256: [0-9a-f]{64}")
        self.assertEqual(inventory, self.check(0, "--inventory").stdout)

    def test_formatted_change_and_drift_on_changed_sources(self):
        source = "-new interface.mli"
        self.write(source, "val f : int -> int\n")
        self.git("add", "--", source)
        self.write("clean.ml", "let g y = y\n")
        self.assertIn("checked 2 files, 0 with drift", self.check(0, "--base", self.base).stdout)
        self.write(source, "val f:int->int\n")
        self.write("clean.ml", DRIFTED)
        self.env["OCAMLFORMAT"] = "disable=true"
        result = self.check(1, "--base", self.base)
        self.assertIn("Needs formatting: '-new interface.mli'", result.stdout)
        self.assertIn("Needs formatting: 'clean.ml'", result.stdout)
        self.assertEqual((self.root / source).read_text(), "val f:int->int\n")
        self.assertEqual(self.git("show", f":{source}"), "val f : int -> int\n")

    def test_committed_drift_uses_the_requested_base(self):
        self.write("new.ml", DRIFTED)
        self.git("add", "new.ml")
        self.git("commit", "--quiet", "-m", "Introduce new drift")
        self.assertIn("Needs formatting: 'new.ml'", self.check(1, "--base", self.base).stdout)
        self.assertIn("checked 0 files", self.check(0, "--base", "HEAD").stdout)

    def test_deletion_and_exact_rename_of_legacy_source(self):
        (self.root / "dir").mkdir()
        self.git("mv", "legacy.ml", "dir/renamed file.ml")
        (self.root / "clean.ml").unlink()
        self.assertIn("checked 0 files", self.check(0, "--base", self.base).stdout)
        self.write("dir/renamed file.ml", "let g  x=x*2\n")
        self.assertIn(
            "Needs formatting: 'dir/renamed file.ml'", self.check(1, "--base", self.base).stdout
        )

    def test_rename_enters_source_scope(self):
        self.git("mv", "notes.txt", "notes.ml")
        self.assertIn("Needs formatting: 'notes.ml'", self.check(1, "--base", self.base).stdout)

    def test_mode_change_leaves_legacy_drift_untouched(self):
        self.git("update-index", "--chmod=+x", "legacy.ml")
        (self.root / "legacy.ml").chmod(0o755)
        self.assertIn("checked 0 files", self.check(0, "--base", self.base).stdout)

    def test_invalid_source_and_base_are_errors(self):
        self.write("clean.ml", "let =\n")
        self.assertIn("clean.ml", self.check(2, "--base", self.base).stderr)
        self.assertIn("check-ocamlformat:", self.check(2, "--base", "absent").stderr)

    def test_wrong_formatter_version_is_an_error_without_source_changes(self):
        self.write("wrong-format", "#!/bin/sh\nprintf '0.0.0\\n'\n")
        wrong_formatter = self.root / "wrong-format"
        wrong_formatter.chmod(0o755)
        result = self.check(2, "--base", self.base, "--formatter", str(wrong_formatter))
        self.assertIn("found 0.0.0", result.stderr)


if __name__ == "__main__":
    unittest.main()
