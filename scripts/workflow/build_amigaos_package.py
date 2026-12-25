# SPDX-License-Identifier: GPL-3.0-or-later
"""Build and round-trip the Workbench distribution from the repository root."""

import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile

from release_artifacts import AMIGA, checksum_line, pair, save_pair
from release_docs import release_tag, source_revision, stage_documents

INSTALLER = Path("native/motorola68000/amigaos/install")
LIBRARY = "libs/opforge.library"
DIST = Path(os.environ.get("AMIGAOS_DIST", "dist"))

# Both local packaging and CI require the pinned native writer; never Java fallback.
def archiver():
    writer = shutil.which("lha")
    if not writer:
        raise ValueError("Native lha is required; see documentation/native-lha-packaging.md")
    version = subprocess.run([writer, "--version"], capture_output=True, text=True, check=True)
    identity = version.stdout + version.stderr
    if "LHa for UNIX version 1.14i-ac20211125" not in identity:
        raise ValueError(f"Unsupported lha writer: {identity.strip()}")
    print(f"Archive writer: {writer}: {identity.strip()}", flush=True)
    return [writer]


def stage(native, drawer, revision):
    manifest = json.loads((native / "manifest.json").read_text())
    if manifest.get("runtime_library") != LIBRARY or not manifest.get("targets"):
        raise ValueError("Expected the runtime library and CPU targets in manifest.json")
    banner = f"opForge native {release_tag()[1:]} | ".encode("ascii")
    if banner not in (native / "opforge").read_bytes():
        raise ValueError("Native CLI version does not match the workspace")

    files = {name: native / name for name in ("opforge", LIBRARY, "manifest.json")}
    for target in manifest["targets"]:
        for key in ("common_file", "file"):
            name = Path(target[key])
            if name.parts[:1] != ("cpu-support",) or ".." in name.parts:
                raise ValueError(f"Invalid CPU support path: {name}")
            files[str(name)] = native / name
    for name in ("Install-opForge", "Install-opForge.info"):
        files[name] = INSTALLER / name

    for name, source in files.items():
        if not source.is_file() or not source.stat().st_size:
            raise ValueError(f"Missing or empty package input: {source}")
        destination = drawer / name
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(source, destination)
        destination.chmod(0o755 if name == "opforge" else 0o644)
    stage_documents(drawer, revision, amiga=True)


def drawer_name(name):
    # Classic FFS supports 30-byte components. Keep the public archive name.
    if len(name.encode()) <= 30:
        return name
    short = name.removesuffix("-amigaos-m68k")
    if len(short.encode()) <= 30:
        return short
    return "opforge-" + hashlib.sha256(name.encode()).hexdigest()[:16]


def main():
    if not shutil.which("bsdtar"):
        raise SystemExit("bsdtar is required to verify the archive (libarchive-tools on Ubuntu).")
    ref = os.environ.get("AMIGAOS_REF", "local").replace("/", "-")
    if not ref or any(c in ref for c in "\r\n\\:"):
        raise SystemExit("Invalid AMIGAOS_REF")
    archive_path, checksum_path = pair(DIST, ref, AMIGA)
    DIST.mkdir(parents=True, exist_ok=True)
    # A new drawer and archive prevent obsolete files surviving an incremental build.
    with tempfile.TemporaryDirectory(dir=DIST.resolve()) as tmp:
        work = Path(tmp)
        writer = archiver()
        native = work / "native-build"
        subprocess.run(
            ["cargo", "run", "--release", "--locked", "-p", "asm",
             "--example", "build_native_packages", "--", "--out-dir", native],
            check=True,
        )
        staged = work / "staged"
        drawer = drawer_name(archive_path.stem)
        stage(native, staged / drawer, source_revision())
        archive = work / archive_path.name
        subprocess.run([*writer, "ao51", archive, drawer], cwd=staged, check=True)
        print(f"Verifying {archive.name} against the staged files", flush=True)
        extracted = work / "extracted"
        extracted.mkdir()
        subprocess.run(["bsdtar", "-xf", archive, "-C", extracted], check=True)
        subprocess.run(["diff", "-qr", staged, extracted], check=True)

        checksum = work / checksum_path.name
        # A local rebuild may refresh only the previous local pair.
        if (ref == "local" and checksum_path.is_file() and archive_path.is_file()
                and not checksum_path.is_symlink() and not archive_path.is_symlink()
                and checksum_path.read_bytes() == checksum_line(archive_path)):
            checksum.write_bytes(checksum_line(archive))
            archive.replace(archive_path)
            checksum.replace(checksum_path)
        else:
            save_pair(archive, checksum, DIST)
        print(archive_path, checksum_path, sep="\n")


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, KeyError, subprocess.CalledProcessError) as error:
        sys.exit(f"AmigaOS packaging failed: {error}")
