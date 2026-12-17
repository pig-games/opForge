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
    "LICENSE",
    "documentation/opForge-reference-manual.md",
    "documentation/opForge-reference-manual.pdf",
    "documentation/motorola-source-migration.md",
    "documentation/opForge.guide",
    "documentation/opForge.guide.info",
)

# Use the same Java archiver as release CI without installing Debian packages.
JLHA_PACKAGES = {
    "j/jlha-utils/jlha-utils_0.1.6-5_all.deb":
        "3bc357184c36a7f44de27b55f842c4b6bbbf2f1384ac238e58a9349bbe630f71",
    "libj/libjlha-java/libjlha-java_0.0.20050504-10.1_all.deb":
        "bdc906fba0f516b997f7de3e83ec99b6e6a6b0f4b28980db3ec07d0f6271821e",
}


def verified_package(package, digest):
    path = Path("build/jlha") / Path(package).name
    cached = path.is_file()
    if cached:
        data = path.read_bytes()
    else:
        print(f"Downloading {path.name}", flush=True)
        url = f"https://archive.ubuntu.com/ubuntu/pool/universe/{package}"
        data = subprocess.check_output(["curl", "-fsSL", url])
    if hashlib.sha256(data).hexdigest() != digest:
        raise ValueError(f"SHA-256 mismatch for {path}")
    if not cached:
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)
    return data


def archiver(work):
    if shutil.which("jlha"):
        return ["jlha"]

    java = shutil.which("java")
    if sys.platform == "darwin" and java == "/usr/bin/java" and shutil.which("brew"):
        # The macOS Java launcher may be a stub even with Homebrew OpenJDK.
        prefix = subprocess.check_output(["brew", "--prefix"], text=True).strip()
        openjdk = Path(prefix) / "opt/openjdk/bin/java"
        if openjdk.is_file():
            java = str(openjdk)
    if not java or subprocess.run([java, "-version"], capture_output=True).returncode:
        raise SystemExit("Install jlha or a Java runtime (brew install openjdk on macOS).")

    for package, digest in JLHA_PACKAGES.items():
        data = verified_package(package, digest)
        payload = subprocess.check_output(["bsdtar", "-xOf", "-", "data.tar.*"], input=data)
        subprocess.run(
            ["bsdtar", "-xf", "-", "-C", work, "./usr/share/java"],
            input=payload, check=True,
        )
    return [java, "-cp", str(work / "usr/share/java/*"), "org.jlhafrontend.JLHAFrontEnd"]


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
        jlha = archiver(work)
        native = work / "native-build"
        subprocess.run(
            ["cargo", "run", "--release", "--locked", "-p", "asm",
             "--example", "build_native_packages", "--", "--out-dir", native],
            check=True,
        )
        staged = work / "staged"
        stage(native, staged / name)
        archive = work / f"{name}.lha"
        subprocess.run([*jlha, "ao51", archive, name], cwd=staged, check=True)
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
