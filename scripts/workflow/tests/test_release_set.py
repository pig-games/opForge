# SPDX-License-Identifier: GPL-3.0-or-later
"""Exercise promotion without a network or a release."""
import hashlib
import json
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import release_set as candidate
from release_artifacts import checksum_line, pair, PLATFORMS

TAG, SHA, RUN = "v1.0.0-beta.1", "ab" * 20, "98765-3"


class ReleaseSetTests(unittest.TestCase):
    def setUp(self):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        self.dist = Path(temp.name)
        for platform in PLATFORMS:
            archive, checksum = pair(self.dist, TAG, platform)
            archive.write_text(platform)
            checksum.write_bytes(checksum_line(archive))
        self.files, self.record, self.digest = candidate.inspect_set(self.dist, TAG, SHA, RUN)
        self.gh = self.enterContext(patch.object(candidate, "github", side_effect=self.github))
        self.ref = {"ref": "refs/tags/" + TAG, "object": {"type": "commit", "sha": SHA}}
        self.draft = {"tagName": TAG, "isDraft": True, "assets": []}
        self.remote = {}
        self.corrupt = False

    def github(self, *args):
        if args[0] == "api":
            if args[1].endswith("/git/tags/annotated"):
                return json.dumps({"object": {"type": "commit", "sha": SHA}})
            self.assertEqual(args[1], f"repos/{candidate.REPO}/git/ref/tags/{TAG}")
            return json.dumps(self.ref)
        self.assertEqual(args[:5], ("release", args[1], TAG, "--repo", candidate.REPO))
        self.assertNotIn("--clobber", args)
        if args[1] == "view":
            return json.dumps(self.draft)
        if args[1] == "upload":
            self.assertFalse(self.remote)
            self.remote = {Path(p).name: Path(p).read_bytes() for p in args[5:]}
        elif args[1] == "download":
            folder = Path(args[6])
            self.assertEqual(set(args[8::2]), set(self.remote))
            for name, data in self.remote.items():
                (folder / name).write_bytes(data)
            if self.corrupt:
                archive, sums = pair(folder, TAG, PLATFORMS[0])
                archive.write_bytes(b"other build")
                sums.write_bytes(checksum_line(archive))
        else:
            self.fail(f"Unexpected operation {args}")

    def upload(self):
        candidate.upload_to_draft(self.files, TAG, SHA, RUN, self.digest)

    def test_digest_binds_each_file_and_attempt_to_the_checkout(self):
        self.assertEqual(len(self.files), 8)
        self.assertEqual(hashlib.sha256(self.record.encode()).hexdigest(), self.digest)
        for path in self.files:
            self.assertIn(f"{hashlib.sha256(path.read_bytes()).hexdigest()}  {path.name}\n", self.record)
        for sha, run in (("cd" * 20, RUN), (SHA, "98765-4")):
            self.assertNotEqual(candidate.inspect_set(self.dist, TAG, sha, run)[2], self.digest)
        self.gh.assert_not_called()

    def test_rejects_replaced_pair_even_with_matching_checksum(self):
        archive, sums = pair(self.dist, TAG, "windows-msvc")
        archive.write_bytes(b"replacement")
        sums.write_bytes(checksum_line(archive))
        with self.assertRaisesRegex(ValueError, "approved"):
            self.upload()
        self.gh.assert_not_called()

    def test_rejects_extra_missing_and_damaged_files(self):
        stray = self.dist / "extra"
        stray.touch()
        with self.assertRaises(ValueError):
            candidate.inspect_set(self.dist, TAG, SHA, RUN)
        stray.unlink()
        self.files[0].write_bytes(b"invalid")
        with self.assertRaises(ValueError):
            candidate.inspect_set(self.dist, TAG, SHA, RUN)
        self.files[0].unlink()
        with self.assertRaises(ValueError):
            candidate.inspect_set(self.dist, TAG, SHA, RUN)

    def test_unmatched_tag_published_release_or_collision_blocks_upload(self):
        for obj, change in (
            (self.ref["object"], {"sha": "00" * 20}),
            (self.draft, {"isDraft": False}),
            (self.draft, {"tagName": "v0.0.1"}),
            (self.draft, {"assets": [{"name": self.files[3].name}]}),
        ):
            with self.subTest(change=change), patch.dict(obj, change), self.assertRaises(ValueError):
                self.upload()
            self.assertFalse(self.remote)

    def test_annotated_tag_and_readback_match_all_original_bytes(self):
        self.ref["object"] = {"type": "tag", "sha": "annotated"}
        self.upload()
        self.assertEqual(self.remote, {p.name: p.read_bytes() for p in self.files})

    def test_different_readback_is_not_success(self):
        self.corrupt = True
        with self.assertRaisesRegex(ValueError, "Downloaded draft"):
            self.upload()
