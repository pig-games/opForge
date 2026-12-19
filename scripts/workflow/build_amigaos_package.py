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

INSTALLER = Path("native/motorola68000/amigaos/install")
LIBRARY = "libs/opforge.library"
DIST = Path("dist")
MOTOROLA_MODULE = "support/compat/mot.i"
DOCUMENTS = (
    "README.md",
    "RELEASE_NOTES_v1.0.0-beta.1.md",
    "documentation/native-lha-packaging.md",
    "LICENSE",
    "documentation/opForge-reference-manual.md",
    "documentation/opForge-reference-manual.pdf",
    "documentation/motorola-source-migration.md",
    "documentation/opForge.guide",
    "documentation/opForge.guide.info",
)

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


def stage(native, drawer):
    manifest = json.loads((native / "manifest.json").read_text())
    if manifest.get("runtime_library") != LIBRARY or not manifest.get("targets"):
        raise ValueError("Expected the runtime library and CPU targets in manifest.json")

    files = {name: native / name for name in ("opforge", LIBRARY, "manifest.json")}
    for target in manifest["targets"]:
        for key in ("common_file", "file"):
            name = Path(target[key])
            if name.parts[:1] != ("cpu-support",) or ".." in name.parts:
                raise ValueError(f"Invalid CPU support path: {name}")
            files[str(name)] = native / name
    for name in ("Install-opForge", "Install-opForge.info"):
        files[name] = INSTALLER / name
    files[MOTOROLA_MODULE] = Path(MOTOROLA_MODULE)
    for name in DOCUMENTS:
        files[name] = Path(name)

    for name, source in files.items():
        if not source.is_file() or not source.stat().st_size:
            raise ValueError(f"Missing or empty package input: {source}")
        destination = drawer / name
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(source, destination)
        destination.chmod(0o755 if name == "opforge" else 0o644)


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
    name = f"opforge-{ref}-amigaos-m68k"
    DIST.mkdir(exist_ok=True)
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
        drawer = drawer_name(name)
        stage(native, staged / drawer)
        archive = work / f"{name}.lha"
        subprocess.run([*writer, "ao51", archive, drawer], cwd=staged, check=True)
        print(f"Verifying {archive.name} against the staged files", flush=True)
        extracted = work / "extracted"
        extracted.mkdir()
        subprocess.run(["bsdtar", "-xf", archive, "-C", extracted], check=True)
        subprocess.run(["diff", "-qr", staged, extracted], check=True)

        checksum = work / "SHA256SUMS-amigaos-m68k.txt"
        digest = hashlib.sha256(archive.read_bytes()).hexdigest()
        checksum.write_text(f"{digest}  {archive.name}\n")
        for output in (archive, checksum):
            destination = DIST / output.name
            output.replace(destination)
            print(destination)


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, KeyError, subprocess.CalledProcessError) as error:
        sys.exit(f"AmigaOS packaging failed: {error}")
