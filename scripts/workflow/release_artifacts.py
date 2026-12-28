# SPDX-License-Identifier: GPL-3.0-or-later
"""Stage Desktop packages and identify the four release archive/checksum pairs."""
import argparse
import hashlib
import os
from pathlib import Path
import shutil
import tarfile
import tempfile

from release_docs import release_tag, source_revision, stage_documents

DESKTOP = {"linux": "libopforge.so", "macos": "libopforge.dylib", "windows-msvc": "opforge.dll"}
AMIGA = "amigaos-m68k"
PLATFORMS = (*DESKTOP, AMIGA)


def pair(directory, tag, platform):
    extension = "lha" if platform == AMIGA else "tar.gz"
    return (directory / f"opforge-{tag}-{platform}.{extension}",
            directory / f"SHA256SUMS-{platform}.txt")


def digest(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def checksum_line(archive):
    return f"{digest(archive)}  {archive.name}\n".encode("ascii")


def verify_pair(archive, checksum):
    for path in (archive, checksum):
        if path.is_symlink() or not path.is_file() or not path.stat().st_size:
            raise ValueError(f"Missing, linked or empty release artifact: {path}")
    if checksum.read_bytes() != checksum_line(archive):
        raise ValueError(f"Checksum or name mismatch for {archive.name}")


def save_pair(archive, checksum, directory):
    """Create new files in the same filesystem without overwriting an earlier build."""
    checksum.write_bytes(checksum_line(archive))
    for path in (archive, checksum):
        if (directory / path.name).exists() or (directory / path.name).is_symlink():
            raise FileExistsError(f"Release output exists: {directory / path.name}")
    output = directory / archive.name
    os.link(archive, output)
    try:
        os.link(checksum, directory / checksum.name)
    except OSError:
        if output.samefile(archive):
            output.unlink()
        raise


def stage_desktop(target, drawer, platform, revision):
    suffix = ".exe" if platform == "windows-msvc" else ""
    files = [target / "release" / (name + suffix) for name in ("opforge", "opforge-lsp")]
    ffi = target / "release-ffi"
    files.extend([ffi / DESKTOP[platform], Path("crates/opforge-ffi/opforge.h")])
    if platform == "windows-msvc":
        imports = [ffi / name for name in ("opforge.dll.lib", "opforge.lib") if (ffi / name).is_file()]
        if not imports:
            raise ValueError("Missing Windows import library")
        files.extend(imports)
    drawer.mkdir()
    for path in files:
        if not path.is_file() or not path.stat().st_size:
            raise ValueError(f"Missing or empty package input: {path}")
        shutil.copy(path, drawer)
    stage_documents(drawer, revision)


def build_desktop(target, directory, platform, tag, revision):
    directory.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=directory) as tmp:
        archive, checksum = pair(Path(tmp), tag, platform)
        drawer = archive.with_name(archive.name.removesuffix(".tar.gz"))
        stage_desktop(target, drawer, platform, revision)
        with tarfile.open(archive, "x:gz") as tar:
            tar.add(drawer, arcname=drawer.name)
        save_pair(archive, checksum, directory)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--expected-tag", help="Reject a mismatch with the workspace version")
    parser.add_argument("--expected-sha", help="Reject a mismatch with the checkout")
    parser.add_argument("--platform", choices=PLATFORMS, help="Package Desktop or verify an existing LHa")
    parser.add_argument("--target", type=Path, default=Path("target"))
    parser.add_argument("--dist", type=Path, default=Path("dist"))
    args = parser.parse_args()
    tag, revision = release_tag(), source_revision()
    if args.expected_tag and args.expected_tag != tag:
        parser.error(f"Expected workspace release {tag}, got {args.expected_tag!r}")
    if os.environ.get("GITHUB_REF_TYPE") == "tag" and os.environ.get("GITHUB_REF_NAME") != tag:
        parser.error(f"Dispatched tag does not match {tag}")
    if args.expected_sha and args.expected_sha != revision:
        parser.error(f"Expected checkout {args.expected_sha}, got {revision}")
    notes = Path(f"RELEASE_NOTES_{tag}.md")
    if not notes.is_file() or not notes.stat().st_size:
        parser.error(f"Missing release notes for {tag}")
    print(f"Release {tag} from {revision}")
    if os.environ.get("GITHUB_OUTPUT"):
        with open(os.environ["GITHUB_OUTPUT"], "a", encoding="utf-8") as output:
            print(f"tag={tag}", file=output)
    if args.platform:
        if args.platform != AMIGA:
            build_desktop(args.target, args.dist, args.platform, tag, revision)
        archive, checksum = pair(args.dist, tag, args.platform)
        verify_pair(archive, checksum)
        print(checksum.read_text(encoding="ascii").strip())


if __name__ == "__main__":
    main()
