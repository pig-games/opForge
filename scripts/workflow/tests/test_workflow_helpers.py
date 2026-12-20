"""Exercise workflow links, staging and reference updates in temporary repositories."""
import importlib.util
import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[3]
SPEC = importlib.util.spec_from_file_location("links", ROOT / "scripts/workflow/check_workflow_links.py")
links = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(links)
RELEASE_SPEC = importlib.util.spec_from_file_location("release", ROOT / "scripts/workflow/check_release_notes_policy.py")
release = importlib.util.module_from_spec(RELEASE_SPEC)
RELEASE_SPEC.loader.exec_module(release)


class WorkflowHelpersTests(unittest.TestCase):
    def test_clean_is_scoped_to_its_repository_despite_cwd_and_target_override(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary).resolve()
            repo = root / "repo with spaces"
            peer = root / "neighbor"
            tools = root / "tools"
            for path in (repo, peer, tools):
                path.mkdir()
            shutil.copyfile(ROOT / "Makefile", repo / "Makefile")
            workflow = repo / "scripts/workflow"
            workflow.mkdir(parents=True)
            shutil.copyfile(ROOT / "scripts/workflow/clean_crate_targets.py",
                            workflow / "clean_crate_targets.py")
            (peer / "keep").write_text("unrelated work")
            local_target = repo / "crates/asm/target/debug"
            local_target.mkdir(parents=True)
            (local_target / "artifact").write_text("generated")
            peer_target = peer / "target"
            peer_target.mkdir()
            (peer_target / "keep").write_text("foreign artifact")
            (local_target / "foreign-link").symlink_to(peer_target / "keep")
            linked_crate = repo / "crates/linked"
            linked_crate.mkdir()
            (linked_crate / "target").symlink_to(peer_target, target_is_directory=True)
            foreign_crate = peer / "crate"
            foreign_crate.mkdir()
            (foreign_crate / "target").mkdir()
            (foreign_crate / "target/keep").write_text("symlinked crate artifact")
            (repo / "crates/foreign").symlink_to(foreign_crate, target_is_directory=True)
            command_log = root / "cargo-arguments"
            cargo = tools / "cargo"
            cargo.write_text('#!/bin/sh\nprintf "%s\\n" "$@" > "$CLEAN_COMMAND_LOG"\n')
            cargo.chmod(0o755)
            env = dict(os.environ, PATH=str(tools) + os.pathsep + os.environ["PATH"],
                       CARGO_TARGET_DIR=str(peer), CLEAN_COMMAND_LOG=str(command_log))
            result = subprocess.run(["make", "-f", str(repo / "Makefile"), "clean"],
                                    cwd=peer, env=env, capture_output=True, text=True)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(command_log.read_text().splitlines(), [
                "clean", "--manifest-path", str(repo / "Cargo.toml"),
                "--target-dir", str(repo / "target"), "--offline",
            ])
            self.assertEqual((peer / "keep").read_text(), "unrelated work")
            self.assertEqual(list((repo / "crates/asm/target").iterdir()), [])
            self.assertEqual((peer_target / "keep").read_text(), "foreign artifact")
            self.assertTrue((linked_crate / "target").is_symlink())
            self.assertEqual((foreign_crate / "target/keep").read_text(),
                             "symlinked crate artifact")
            self.assertTrue((repo / "crates/foreign").is_symlink())
            self.assertTrue((repo / "target").is_dir())
            self.assertEqual(list((repo / "target").iterdir()), [])

    def test_links_resolve_relative_paths_and_report_missing_targets(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            (root / "a b.md").touch()
            source = root / "index.md"
            source.write_text("[ok](a%20b.md#section) [missing](gone.md) [web](https://example.com)\n```\n[example](placeholder)\n```\n")
            errors = links.check(source)
            self.assertEqual(len(errors), 1)
            self.assertIn("gone.md", errors[0])

    def make_repo(self, root):
        self.git(root, "init", "-q")
        self.git(root, "config", "user.name", "Workflow Test")
        self.git(root, "config", "user.email", "workflow@example.invalid")
        target = root / "scripts/workflow/stage_and_commit.sh"
        target.parent.mkdir(parents=True)
        shutil.copyfile(ROOT / "scripts/workflow/stage_and_commit.sh", target)
        for name in ("selected file", "unrelated"):
            (root / name).write_text("original")
        self.git(root, "add", ".")
        self.git(root, "commit", "-qm", "baseline")
        return target

    def git(self, root, *args):
        return subprocess.check_output(["git", *args], cwd=root, stderr=subprocess.STDOUT)

    def test_reference_refresh_passes_generator_flags_and_preserves_existing_work(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            helper = self.make_repo(root).with_name("update_references.sh")
            shutil.copyfile(ROOT / "scripts/workflow/update_references.sh", helper)
            fixture = "examples/reference/sample file.hex"
            (root / fixture).parent.mkdir(parents=True)
            command = [
                "bash", str(helper), fixture, "--", "python3", "-c",
                'import json, os, pathlib, sys; '
                'assert os.environ["opForge_UPDATE_REFERENCE"] == "1"; '
                'assert os.environ["OPFORGE_UPDATE_REFERENCE"] == "1"; '
                'assert json.loads(os.environ["OPFORGE_REFERENCE_PATHS"]) == [sys.argv[1]]; '
                'pathlib.Path(sys.argv[1]).write_text("generated\\n")',
                fixture,
            ]
            env = dict(os.environ, opForge_UPDATE_REFERENCE="0", OPFORGE_UPDATE_REFERENCE="0")
            subprocess.run(command, cwd=root, env=env, check=True, capture_output=True)
            self.assertEqual((root / fixture).read_text(), "generated\n")
            (root / fixture).write_text("local edit")
            result = subprocess.run(command, cwd=root, env=env, capture_output=True)
            self.assertNotEqual(result.returncode, 0)
            self.assertEqual((root / fixture).read_text(), "local edit")

    def test_reference_refresh_checks_scope_and_propagates_failures(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            helper = self.make_repo(root).with_name("update_references.sh")
            shutil.copyfile(ROOT / "scripts/workflow/update_references.sh", helper)
            fixture = "examples/reference/allowed.hex"
            other = "examples/reference/other.hex"
            (root / other).parent.mkdir(parents=True)
            (root / other).touch()
            self.git(root, "add", other)
            self.git(root, "commit", "-qm", "reference")

            def refresh(path, script):
                return subprocess.run(["bash", str(helper), path, "--", "sh", "-ec", script],
                                      cwd=root, capture_output=True, text=True)

            self.assertNotEqual(refresh("examples/reference/../outside", "touch ran").returncode, 0)
            if os.name == "posix":
                link = root / "examples/reference/link"
                link.symlink_to(root, target_is_directory=True)
                escaped = refresh("examples/reference/link/test", "touch ran")
                self.assertIn("not a governed reference/golden path", escaped.stderr)
                link.unlink()
            self.assertFalse((root / "ran").exists())
            failed = refresh(fixture, "echo failure >&2; exit 17")
            self.assertEqual(failed.returncode, 17)
            self.assertIn("failure", failed.stderr)
            wrong = refresh(fixture, f"touch examples/reference/new.hex; git rm -q {other}")
            self.assertNotEqual(wrong.returncode, 0)
            self.assertIn(other, wrong.stderr)
            self.assertIn("new.hex", wrong.stderr)

    def test_unrelated_staged_work_is_preserved_and_rejected(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            helper = self.make_repo(root)
            (root / "unrelated").write_text("staged work")
            self.git(root, "add", "unrelated")
            (root / "selected file").write_text("checkpoint")
            before = self.git(root, "diff", "--cached")
            head = self.git(root, "rev-parse", "HEAD")
            result = subprocess.run(["bash", str(helper), "--message", "checkpoint", "selected file"], cwd=root, capture_output=True)
            self.assertNotEqual(result.returncode, 0)
            self.assertEqual(self.git(root, "diff", "--cached"), before)
            self.assertEqual(self.git(root, "rev-parse", "HEAD"), head)

    def test_tagged_release_notes_remain_protected_without_prose_receipts(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            self.make_repo(root)
            self.git(root, "tag", "v0.1.0")
            self.git(root, "tag", "v1.0.0-beta.1")
            self.assertTrue(release.validate_policy(root, ["RELEASE_NOTES_v1.0.0-beta.1.md"]))
            self.assertEqual(release.validate_policy(root, ["RELEASE_NOTES_v1.0.0-beta.2.md"]), [])
            self.assertTrue(release.validate_policy(root, ["RELEASE_NOTES_v0.1.0.md"]))
            self.assertEqual(release.validate_policy(root, ["RELEASE_NOTES_v0.2.0.md"]), [])
            self.assertEqual(release.validate_policy(root, ["documentation/notes.md"]), [])

    def test_explicit_checkpoint_commits_only_selected_path(self):
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            helper = self.make_repo(root)
            (root / "selected file").write_text("checkpoint")
            (root / "unrelated").write_text("unstaged work")
            result = subprocess.run(["bash", str(helper), "--message", "checkpoint", "selected file"], cwd=root, capture_output=True)
            self.assertEqual(result.returncode, 0, result.stderr.decode())
            self.assertEqual(self.git(root, "diff-tree", "--no-commit-id", "--name-only", "-r", "HEAD").decode().strip(), "selected file")
            self.assertEqual((root / "unrelated").read_text(), "unstaged work")


if __name__ == "__main__":
    unittest.main()
