# SPDX-License-Identifier: GPL-3.0-or-later
"""Identify one immutable release set. Network access requires --upload-to-draft."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

from release_artifacts import PLATFORMS, digest, pair, verify_pair
from release_docs import release_tag, source_revision

REPO = "pig-games/opForge"


def inspect_set(directory, tag, sha, run):
    if not re.fullmatch(r"[a-zA-Z0-9._-]+", run):
        raise ValueError("Expected a build ID including the run attempt")
    paths = sorted(path for platform in PLATFORMS for path in pair(directory, tag, platform))
    if directory.is_symlink() or set(directory.iterdir()) != set(paths):
        raise ValueError("Expected only the four archive/checksum pairs in one directory")
    for platform in PLATFORMS:
        verify_pair(*pair(directory, tag, platform))
    lines = [f"tag {tag}", f"commit {sha}", f"run {run}"]
    lines.extend(f"{digest(path)}  {path.name}" for path in paths)
    record = "\n".join(lines) + "\n"
    return paths, record, hashlib.sha256(record.encode("ascii")).hexdigest()


def github(*args):
    return subprocess.check_output(["gh", *args], text=True)


def check_tag(tag, sha):
    ref = json.loads(github("api", f"repos/{REPO}/git/ref/tags/{tag}"))
    obj = ref["object"]
    # Dereference annotated tags, including nested tags.
    while obj["type"] == "tag":
        obj = json.loads(github("api", f"repos/{REPO}/git/tags/{obj['sha']}"))["object"]
    if ref["ref"] != "refs/tags/" + tag or obj["type"] != "commit" or obj["sha"] != sha:
        raise ValueError("Remote tag does not point at the qualified commit")


def upload_to_draft(paths, tag, sha, run, approved):
    """Only add files to an existing draft. Never create a tag or publish a release."""
    with tempfile.TemporaryDirectory() as tmp:
        snapshot = Path(tmp) / "snapshot"
        snapshot.mkdir()
        for path in paths:
            shutil.copyfile(path, snapshot / path.name)
        files, _, actual = inspect_set(snapshot, tag, sha, run)
        if not approved or actual != approved:
            raise ValueError("Upload requires the approved set digest")
        check_tag(tag, sha)
        release = json.loads(github("release", "view", tag, "--repo", REPO,
                                    "--json", "tagName,isDraft,assets"))
        if release["tagName"] != tag or release["isDraft"] is not True:
            raise ValueError("An existing matching draft release is required")
        names = {path.name for path in files}
        if names.intersection(asset["name"] for asset in release["assets"]):
            raise ValueError("Draft already contains a release asset. Stop and inspect it.")
        github("release", "upload", tag, "--repo", REPO, *map(str, files))
        downloaded = Path(tmp) / "downloaded"
        downloaded.mkdir()
        patterns = [arg for name in sorted(names) for arg in ("--pattern", name)]
        github("release", "download", tag, "--repo", REPO, "--dir", str(downloaded), *patterns)
        check_tag(tag, sha)
        if inspect_set(downloaded, tag, sha, run)[2] != approved:
            raise ValueError("Downloaded draft differs from the qualified set")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path)
    parser.add_argument("--expected-sha", required=True, help="Full qualified commit")
    parser.add_argument("--run", required=True, help="Build/run ID including attempt")
    parser.add_argument("--digest", help="Previously recorded SHA-256 of the entire set")
    parser.add_argument("--upload-to-draft", action="store_true",
                        help="After approval only, upload to the existing draft and verify readback")
    args = parser.parse_args()
    sha, tag = source_revision(), release_tag()
    if args.expected_sha != sha:
        parser.error(f"Checkout {sha} differs from {args.expected_sha}")
    paths, record, actual = inspect_set(args.directory, tag, sha, args.run)
    if args.digest is not None and actual != args.digest:
        parser.error("Set digest differs from the qualification record")
    print(record + "set-sha256 " + actual, flush=True)
    if args.upload_to_draft:
        if not args.digest:
            parser.error("--upload-to-draft requires the previously approved --digest")
        upload_to_draft(paths, tag, sha, args.run, args.digest)
        print("Draft download verified. Publication is a separate decision.")


if __name__ == "__main__":
    main()
