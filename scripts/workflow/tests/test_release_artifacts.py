# SPDX-License-Identifier: GPL-3.0-or-later
"""Check the real document layout with disposable binary inputs."""
from contextlib import redirect_stderr, redirect_stdout
import io
import os
from pathlib import Path
import sys
import tarfile
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import check_desktop_package as installed
import release_artifacts as artifacts
from release_docs import release_tag, source_revision, stage_documents

SHA = "12" * 20


class ArchiveTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.root = Path(temp.name)
        self.target = self.root / "target"
        self.dist = self.root / "dist"
        self.tag = release_tag()
        for directory in ("release", "release-ffi"):
            (self.target / directory).mkdir(parents=True)
        for suffix in ("", ".exe"):
            for name in ("opforge", "opforge-lsp"):
                (self.target / "release" / (name + suffix)).write_bytes(b"executable")
        for library in (*artifacts.DESKTOP.values(), "opforge.dll.lib"):
            (self.target / "release-ffi" / library).write_text(library)

    def test_platform_archives_keep_only_matching_inputs_and_pinned_links(self):
        for platform, library in artifacts.DESKTOP.items():
            with self.subTest(platform=platform):
                artifacts.build_desktop(self.target, self.dist, platform, self.tag, SHA)
                archive, sums = artifacts.pair(self.dist, self.tag, platform)
                self.assertEqual(archive.name, f"opforge-{self.tag}-{platform}.tar.gz")
                artifacts.verify_pair(archive, sums)
                drawer = archive.name.removesuffix(".tar.gz")
                with tarfile.open(archive, "r:gz") as tar:
                    paths = {m.name.removeprefix(drawer + "/") for m in tar if m.isfile()}
                    suffix = ".exe" if platform == "windows-msvc" else ""
                    expected = {
                        "opforge" + suffix, "opforge-lsp" + suffix, library, "opforge.h",
                        "README.md", "LICENSE", f"RELEASE_NOTES_{self.tag}.md", "support/compat/mot.i",
                        "documentation/motorola-source-migration.md",
                        "documentation/opForge-reference-manual.md",
                        "documentation/opForge-reference-manual.pdf",
                        "documentation/native-lha-packaging.md",
                        "documentation/libopforge-c-api.md",
                    }
                    if suffix:
                        expected.add("opforge.dll.lib")
                    self.assertEqual(paths, expected)
                    self.assertTrue(all(m.name.split("/")[0] == drawer for m in tar))
                    readme = tar.extractfile(drawer + "/README.md").read().decode()
                    self.assertIn("(support/compat/mot.i)", readme)
                    self.assertIn(f"/blob/{SHA}/", readme)
                    guide = tar.extractfile(drawer + "/documentation/libopforge-c-api.md").read().decode()
                    self.assertIn("(../opforge.h)", guide)
                    self.assertEqual(tar.extractfile(drawer + "/" + library).read(), library.encode())

    def test_missing_import_or_empty_binary_stops_before_publishing(self):
        (self.target / "release-ffi/opforge.dll.lib").unlink()
        with self.assertRaisesRegex(ValueError, "import library"):
            artifacts.build_desktop(self.target, self.dist, "windows-msvc", self.tag, SHA)
        (self.target / "release/opforge-lsp").write_bytes(b"")
        with self.assertRaisesRegex(ValueError, "opforge-lsp"):
            artifacts.build_desktop(self.target, self.dist, "linux", self.tag, SHA)
        self.assertEqual(list(self.dist.iterdir()), [])

    def test_installer_must_copy_this_versions_notes(self):
        (self.root / "Install-opForge").write_text('"RELEASE_NOTES_old.md"')
        with self.assertRaisesRegex(ValueError, "Installer must copy"):
            stage_documents(self.root, SHA, amiga=True)

    def test_refuses_partial_or_complete_existing_pair(self):
        src, sums = artifacts.pair(self.root, self.tag, artifacts.AMIGA)
        src.write_bytes(b"new")
        self.dist.mkdir()
        archive, checksum = artifacts.pair(self.dist, self.tag, artifacts.AMIGA)
        for existing in ((archive,), (checksum,), (archive, checksum)):
            for path in existing:
                path.write_bytes(b"old")
            with self.assertRaises(FileExistsError):
                artifacts.save_pair(src, sums, self.dist)
            self.assertEqual(set(self.dist.iterdir()), set(existing))
            for path in existing:
                self.assertEqual(path.read_bytes(), b"old")
                path.unlink()

    def test_check_archive_name_and_checksum_bytes(self):
        archive, sums = artifacts.pair(self.root, self.tag, "linux")
        archive.write_bytes(b"qualified")
        line = artifacts.checksum_line(archive)
        for alternate in (line.replace(b"linux", b"macos"), line.rstrip(), line + line, b""):
            sums.write_bytes(alternate)
            with self.assertRaises(ValueError):
                artifacts.verify_pair(archive, sums)
        sums.write_bytes(line)
        archive.write_bytes(b"different")
        with self.assertRaisesRegex(ValueError, "Checksum"):
            artifacts.verify_pair(archive, sums)

    def test_export_needs_full_source_revision(self):
        for value in ("", "main", "e5855249", "g" * 40):
            with patch.dict(os.environ, {"OPFORGE_SOURCE_SHA": value}), self.assertRaises(ValueError):
                source_revision(self.root)
        with patch.dict(os.environ, {"OPFORGE_SOURCE_SHA": SHA}):
            self.assertEqual(source_revision(self.root), SHA)

    def test_refuse_wrong_tag_sha_or_missing_release_notes(self):
        for args, env, reason in [
            (["--expected-tag", "v0.0.0"], {}, "workspace release"),
            (["--expected-sha", "ef" * 20], {}, "Expected checkout"),
            ([], {"GITHUB_REF_TYPE": "tag", "GITHUB_REF_NAME": "wrong"}, "Dispatched tag"),
            ([], {}, "Missing release notes"),
        ]:
            error = io.StringIO()
            with (patch.dict(os.environ, env, clear=True), patch.object(sys, "argv", ["package", *args]),
                  patch.object(artifacts, "source_revision", return_value=SHA),
                  patch.object(artifacts, "release_tag", return_value="v0.0.0-test.nonexistent"),
                  redirect_stderr(error), self.assertRaises(SystemExit)):
                artifacts.main()
            self.assertIn(reason, error.getvalue())

    def test_readme_examples_require_absence_and_restore_on_failure(self):
        tools = self.root / "tools"
        module = tools / "support/compat/mot.i"
        module.parent.mkdir(parents=True)
        module.write_bytes(b"original")
        (tools / "README.md").write_bytes(Path("README.md").read_bytes())
        project = self.root / "project"
        project.mkdir()

        def run(argv, cwd, *, missing):
            self.assertIn("--no-env", argv)
            self.assertEqual(module.exists(), not missing)
            name = argv[argv.index("--bin") + 1]
            if name == "hello.bin":
                (cwd / name).write_bytes(bytes.fromhex("A9 2A 60"))
            else:
                self.assertIn(".use compat.mot", (cwd / "entry.asm").read_text())
                self.assertTrue((cwd / argv[argv.index("-M") + 1]).samefile(module.parent))
                # Simulate a broken CLI that emitted an artifact even on failure.
                (cwd / name).write_bytes(bytes.fromhex("61 62 A0 00 FF FF 00 02 89 AB CD EF"))

        with (patch.object(installed, "run", run), redirect_stdout(io.StringIO()),
              self.assertRaisesRegex(ValueError, "still produced")):
            installed.examples(tools, project, tools / "opforge")
        self.assertEqual(module.read_bytes(), b"original")

    def test_smoke_refuses_foreign_drawer_duplicate_or_traversal(self):
        archive, sums = artifacts.pair(self.root, self.tag, "linux")
        drawer = archive.name.removesuffix(".tar.gz")
        for names in (["foreign/cli"], [drawer + "/../escape"], [drawer + "/cli"] * 2):
            with tarfile.open(archive, "w:gz") as tar:
                for name in names:
                    tar.addfile(tarfile.TarInfo(name))
            sums.write_bytes(artifacts.checksum_line(archive))
            with (patch.object(sys, "platform", "linux"), redirect_stdout(io.StringIO()),
                  self.assertRaisesRegex(ValueError, "member")):
                installed.check(archive)
