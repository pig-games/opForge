# SPDX-License-Identifier: GPL-3.0-or-later
"""Run the README examples, LSP handshake and C registry from a trusted release tarball.

This check runs without a checkout. Only use release binaries you trust.
"""
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tarfile
import tempfile


def run(argv, cwd, payload=b"", *, missing=False):
    result = subprocess.run(argv, cwd=cwd, input=payload, capture_output=True, timeout=60)
    if missing:
        if result.returncode != 1 or b"unknown module: compat.mot" not in result.stderr + result.stdout:
            raise ValueError(f"Expected missing compat.mot diagnostic, got {result!r}")
    elif result.returncode:
        raise ValueError(f"{argv[0]} failed ({result.returncode}): {result.stderr[-500:]!r}")
    return result.stdout


def examples(tools, project, cli):
    readme = (tools / "README.md").read_text(encoding="utf-8")
    quick = readme.split("## Quick Start\n", 1)[1].split("\n#", 1)[0]
    hello, motorola = re.findall(r"^```asm\n(.*?)^```$", quick, re.S | re.M)
    module = tools / "support/compat/mot.i"
    original = module.read_bytes()
    if not original:
        raise ValueError("Empty installed mot.i")
    (project / "hello.asm").write_text(hello, encoding="utf-8")
    (project / "entry.asm").write_text(motorola, encoding="utf-8")
    search = Path("..") / tools.name / "support/compat"

    def assemble(name, expected, *args):
        path = project / name
        if path.exists():
            raise ValueError(f"Pre-existing output: {name}")
        run([cli, "--no-env", *args], project, missing=expected is None)
        if expected is None:
            if path.exists():
                raise ValueError("Missing module still produced output")
            print("Missing mot.i: exit 1, unknown module: compat.mot, no output")
        elif path.read_bytes() != bytes.fromhex(expected):
            raise ValueError(f"Wrong bytes in {name}")
        else:
            print(f"{name}: {expected}")

    assemble("hello.bin", "A9 2A 60", "--bin", "hello.bin", "hello.asm")
    expected = "61 62 A0 00 FF FF 00 02 89 AB CD EF"

    def mot(name, data):
        assemble(name, data, "entry.asm", "--bin", name, "-M", search)

    mot("out.bin", expected)
    hidden = project.parent / "outside" / "mot.i"
    hidden.parent.mkdir()
    module.rename(hidden)
    try:
        mot("missing.bin", None)
    finally:
        hidden.rename(module)
    if module.read_bytes() != original:
        raise ValueError("Restored module differs from installed bytes")
    mot("restored.bin", expected)


def check_lsp(server, project, version):
    def message(method, **fields):
        data = json.dumps(dict(jsonrpc="2.0", method=method, **fields)).encode()
        return f"Content-Length: {len(data)}\r\n\r\n".encode() + data

    request = (message("initialize", id=1, params={"capabilities": {}, "rootUri": None, "processId": None})
               + message("initialized", params={})
               + message("shutdown", id=2, params=None)
               + message("exit", params=None))
    data = run([server], project, request)
    replies = {}
    while data:
        header, data = data.split(b"\r\n\r\n", 1)
        size = int(header.removeprefix(b"Content-Length: "))
        if not 0 < size <= len(data):
            raise ValueError("Invalid LSP response length")
        response = json.loads(data[:size])
        data = data[size:]
        if "id" in response:
            replies[response["id"]] = response["result"]
    if replies[1]["serverInfo"]["version"] != version or not replies[1]["capabilities"] or replies[2] is not None:
        raise ValueError("Unexpected LSP handshake")
    print(f"LSP {version}: initialize and shutdown passed")


# Load in a child so Windows can remove the extracted DLL when the check ends.
REGISTRY = """
import ctypes as c, sys
lib = c.CDLL(sys.argv[1])
lib.opforge_registry_default.restype = c.c_void_p
lib.opforge_registry_cpu_count.argtypes = [c.c_void_p]
lib.opforge_registry_cpu_count.restype = c.c_size_t
lib.opforge_registry_free.argtypes = [c.c_void_p]
lib.opforge_registry_free.restype = None
reg = lib.opforge_registry_default()
if not reg:
    sys.exit('no registry')
try:
    count = lib.opforge_registry_cpu_count(reg)
    if not count:
        sys.exit('empty registry')
    print('C registry:', count, 'CPUs')
finally:
    lib.opforge_registry_free(reg)
"""


def check_install(tools, version, library):
    project = tools.parent / "empty project"
    project.mkdir()
    # Windows resolves the child executable before applying cwd.
    suffix = ".exe" if os.name == "nt" else ""
    cli = tools / ("opforge" + suffix)
    banner = run([cli, "--no-env", "--version"], project).decode().split()
    if banner[:2] != ["opForge", version]:
        raise ValueError(f"Unexpected version: {banner}")
    examples(tools, project, cli)
    check_lsp(tools / ("opforge-lsp" + suffix), project, version)
    print(run([sys.executable, "-B", "-c", REGISTRY, tools / library], project).decode().strip())


def check(archive):
    platform, library = {
        "linux": ("linux", "libopforge.so"),
        "darwin": ("macos", "libopforge.dylib"),
        "win32": ("windows-msvc", "opforge.dll"),
    }[sys.platform]
    match = re.fullmatch(rf"opforge-v([\w.-]+)-{platform}\.tar\.gz", archive.name)
    if not match:
        raise ValueError(f"Expected an opforge release archive for {platform}")
    checksum = archive.with_name(f"SHA256SUMS-{platform}.txt")
    if archive.is_symlink() or checksum.is_symlink():
        raise ValueError("Linked release artifact")
    with archive.open('rb') as stream:
        digest = hashlib.file_digest(stream, "sha256").hexdigest()
    if checksum.read_bytes() != f"{digest}  {archive.name}\n".encode():
        raise ValueError(f"Checksum or name mismatch for {archive.name}")
    print(f"{archive.name} SHA-256 {digest}")
    with tempfile.TemporaryDirectory() as tmp:
        base = Path(tmp).resolve()
        tools = base / archive.name.removesuffix(".tar.gz")
        with tarfile.open(archive, "r:gz") as tar:
            seen = set()
            for member in tar:
                path = Path(member.name)
                if (not (member.isfile() or member.isdir()) or path.parts[:1] != (tools.name,)
                        or ".." in path.parts or "\\" in member.name or path in seen):
                    raise ValueError(f"Unexpected member: {member.name}")
                seen.add(path)
            tar.extractall(base, filter="data")
        check_install(tools, match[1], library)


if __name__ == "__main__":
    check(Path(sys.argv[1]))
