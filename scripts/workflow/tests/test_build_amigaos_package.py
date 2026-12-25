# SPDX-License-Identifier: GPL-3.0-or-later
import json
from pathlib import Path
import re
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import build_amigaos_package as package
from release_docs import release_tag

SHA = "12" * 20


class AmigaPackageTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.native = Path(temp.name) / "native"
        self.drawer = Path(temp.name) / "drawer"
        self.target = {"common_file": "cpu-support/a/common.opn", "file": "cpu-support/a/b.opn"}
        self.manifest = {"runtime_library": "libs/opforge.library", "targets": [self.target]}
        for name in ("opforge", "libs/opforge.library", *self.target.values()):
            path = self.native / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(b"test")
        (self.native / "opforge").write_bytes(f"opForge native {release_tag()[1:]} | test".encode())

    def stage(self):
        (self.native / "manifest.json").write_text(json.dumps(self.manifest))
        package.stage(self.native, self.drawer, SHA)

    def test_classic_drawer_length(self):
        for ref in ("local", "v1.0.0-beta.1", "x" * 50):
            name = package.drawer_name(f"opforge-{ref}-amigaos-m68k")
            self.assertLessEqual(len(name.encode()), 30)
        self.assertEqual(package.drawer_name("opforge-v1.0.0-beta.1-amigaos-m68k"),
                         "opforge-v1.0.0-beta.1")

    def test_drawer_contains_only_deployable_files(self):
        (self.native / "main.asm").write_text("source")
        (self.native / "cpu-support/a/obsolete.opn").write_bytes(b"old")
        self.stage()
        self.assertEqual(
            {p.relative_to(self.drawer).as_posix() for p in self.drawer.rglob("*") if p.is_file()},
            {
                "opforge", "libs/opforge.library", "manifest.json", *self.target.values(),
                "Install-opForge", "Install-opForge.info", "README.md", "LICENSE",
                f"RELEASE_NOTES_{release_tag()}.md", "documentation/native-lha-packaging.md",
                "documentation/opForge-reference-manual.md",
                "documentation/opForge-reference-manual.pdf",
                "documentation/opForge.guide", "documentation/opForge.guide.info",
                "documentation/motorola-source-migration.md", "support/compat/mot.i",
            },
        )

    def test_motorola_module_and_installed_guide_links(self):
        self.stage()
        module = "support/compat/mot.i"
        guide = "documentation/motorola-source-migration.md"
        self.assertEqual((self.drawer / module).read_bytes(), Path(module).read_bytes())
        installed = (self.drawer / guide).read_text(encoding="utf-8")
        self.assertIn("(../support/compat/mot.i)", installed)
        self.assertIn(f"/blob/{SHA}/tools/mot_to_opforge.py", installed)
        self.assertNotIn("(../tools/mot_to_opforge.py)", installed)
        for name in ("documentation/opForge-reference-manual.pdf", "documentation/opForge.guide"):
            self.assertEqual((self.drawer / name).read_bytes(), Path(name).read_bytes())
        installer = (self.drawer / "Install-opForge").read_text()
        for directory in ("support", "documentation"):
            with self.subTest(directory=directory):
                self.assertIn(
                    f'(copyfiles\n  (source (tackon @execute-dir "{directory}"))\n'
                    f'  (dest (tackon install-drawer "{directory}"))\n  (all)\n)',
                    installer,
                )

    def test_rejects_mismatched_runtime_or_empty_catalog(self):
        for key, value in (("runtime_library", "other.library"), ("targets", [])):
            with self.subTest(key=key), patch.dict(self.manifest, {key: value}):
                with self.assertRaisesRegex(ValueError, "manifest.json"):
                    self.stage()

    def test_rejects_wrong_native_version(self):
        (self.native / "opforge").write_bytes(b"opForge native 0.1.2 | test")
        with self.assertRaisesRegex(ValueError, "Native CLI version"):
            self.stage()

    def test_rejects_missing_or_empty_cpu_files(self):
        for name in self.target.values():
            path = self.native / name
            path.unlink()
            with self.assertRaisesRegex(ValueError, re.escape(str(path))):
                self.stage()
            path.touch()
            with self.assertRaisesRegex(ValueError, re.escape(str(path))):
                self.stage()
            path.write_bytes(b"test")

    def test_rejects_out_of_tree_cpu_paths(self):
        self.target["file"] = "cpu-support/../main.asm"
        with self.assertRaisesRegex(ValueError, "Invalid CPU support path"):
            self.stage()

    def test_requires_native_writer_without_fallback(self):
        with patch.object(package.shutil, "which", return_value=None):
            with self.assertRaisesRegex(ValueError, "Native lha is required"):
                package.archiver()

    def test_rejects_wrong_writer(self):
        with patch.object(package.shutil, "which", return_value="/bin/lha"), patch.object(
            package.subprocess, "run", return_value=type("Result", (), {"stdout": "JLHA", "stderr": ""})()
        ):
            with self.assertRaisesRegex(ValueError, "Unsupported lha writer"):
                package.archiver()
