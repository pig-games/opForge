#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Compare the loadable contents of two Amiga Hunk executables from ApolloInvaders."""
import argparse
import hashlib
import json
import subprocess
import sys
import tempfile
import time
from collections import Counter
from pathlib import Path


def image(path):
    raw = path.read_bytes()
    data = memoryview(raw)
    pos = 0

    def take(size):
        nonlocal pos
        start = pos
        pos += size
        if pos > len(data):
            raise ValueError(f"{path}: truncated Hunk at {start:#x}")
        return data[start:pos]

    def word(width=4):
        return int.from_bytes(take(width), "big")

    if (word(), word()) != (1011, 0):
        raise ValueError(f"{path}: expected executable with no resident library")
    count = word()
    if (word(), word()) != (0, count - 1):
        raise ValueError("expected contiguous hunk numbers from zero")
    sizes = [word() for _ in range(count)]
    sections, relocs, metadata = [], [], Counter()
    for index, allocation in enumerate(sizes):
        kind, size = word(), word() * 4
        if kind not in (1001, 1002, 1003) or allocation >> 30 == 3:
            raise ValueError(f"unsupported hunk {kind} or extended flags at {index}")
        payload = take(size if kind != 1003 else 0)
        sections.append((kind, allocation, size, payload))
        while (tag := word()) != 1010:
            metadata[tag] += 1
            if tag in (1004, 1015, 1020):
                width = 4 if tag == 1004 else 2
                while n := word(width):
                    target = word(width)
                    for _ in range(n):
                        offset = word(width)
                        if target >= count or offset + 4 > len(payload):
                            raise ValueError(f"invalid relocation at {pos:#x}")
                        relocs.append((index, offset, target))
                take(-pos % 4)
            elif tag == 1008:
                while n := word():
                    take(4 * n + 4)
            elif tag == 1009:
                take(4 * word())
            else:
                raise ValueError(f"{path}: unsupported record {tag} at {pos-4:#x}")
    if pos != len(data):
        raise ValueError(f"{path}: trailing data")
    return sections, Counter(relocs), dict(
        size=pos, sha256=hashlib.sha256(raw).hexdigest(), records=metadata,
        hunks=count, relocations=len(relocs), fast=sum(n >> 30 == 2 for n in sizes),
        code=sum(n for k, _, n, _ in sections if k == 1001),
        data=sum(n for k, _, n, _ in sections if k == 1002),
        bss=sum(n for k, _, n, _ in sections if k == 1003),
    )


def compare(reference, candidate):
    a, left, ref = image(reference)
    b, right, got = image(candidate)
    differences = []
    for i, (x, y) in enumerate(zip(a, b)):
        if x != y:
            at = next((p for p, (u, v) in enumerate(zip(x[3], y[3])) if u != v),
                      min(len(x[3]), len(y[3])))
            differences.append(dict(index=i, reference=x[:3], candidate=y[:3], first_offset=at,
                                    expected=x[3][at:at+16].hex(), actual=y[3][at:at+16].hex()))
    return dict(reference=ref, candidate=got, sections_different=differences,
                missing_relocations=(left-right).total(), extra_relocations=(right-left).total(),
                first_missing=sorted((left-right).elements())[:4],
                first_extra=sorted((right-left).elements())[:4],
                load_image_equal=a == b and left == right, file_equal=ref["sha256"] == got["sha256"])


VARIANTS = {"release": [], "debug": [], "meter": ["-DPERFMETER=1"], "bench": ["-DBENCH=1"]}


def build(project, opforge, vasm, variant, dest):
    """Invoke the two assemblers directly. Never run a project's build scripts."""
    source = "src/ApolloInvaders.s"
    flags = VARIANTS[variant]
    debug = variant == "debug"
    reference = dest / "reference.hunk"
    candidate = dest / "candidate.hunk"
    labels = dest / "candidate.lbl"
    print(f"Building {variant}", file=sys.stderr, flush=True)
    start = time.perf_counter()
    subprocess.run([vasm, "-quiet", "-Fhunkexe", "-m68080", "-m68881", "-opt-speed",
                    "-Iassets", "-wfail", "-linedebug" if debug else "-nosym", *flags,
                    "-o", reference, source], cwd=project, check=True, stdout=sys.stderr)
    after_vasm = time.perf_counter()
    subprocess.run([opforge, "--no-env", "--cpu", "68080", "--syntax", "mot",
                    "--syntax-optimizations", "vasm-speed", "-Iassets", *flags,
                    *(["--labels", labels] if debug else []), "--hunk", candidate, source],
                   cwd=project, check=True, stdout=sys.stderr)
    after_opforge = time.perf_counter()
    report = compare(reference, candidate)
    # Wall time for each assembler, including reading assets and writing
    # a new executable. Exclude checkout preparation and Hunk comparison.
    report["assembly_seconds"] = {
        "vasm": round(after_vasm - start, 6),
        "desktop": round(after_opforge - after_vasm, 6),
    }
    if debug:
        if not labels.stat().st_size:
            raise ValueError("empty opForge label file")
        report["debug"] = "Compared loadable contents only. opForge emitted separate labels."
    print(f"{variant} load image equal = {report['load_image_equal']}", file=sys.stderr)
    return report


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--project", required=True, type=Path, help="ApolloInvaders checkout")
    parser.add_argument("--opforge", required=True, type=Path, help="Desktop opForge executable")
    parser.add_argument("--vasm", required=True, type=Path, help="ApolloCrossDev vasmm68k_mot")
    parser.add_argument("--variant", choices=VARIANTS, action="append", help="repeatable, default all")
    args = parser.parse_args()
    project, opforge, vasm = (path.resolve(strict=True) for path in
                               (args.project, args.opforge, args.vasm))
    source = (project / "src/ApolloInvaders.s").read_bytes()
    if hashlib.sha1(f"blob {len(source)}\0".encode() + source).hexdigest() != (
        "ae0940955754769a2a8edd202c35f1702588f771"
    ):
        parser.error("Expected unchanged ApolloInvaders source at 81d8bd0e")
    reports = {}
    for variant in args.variant or VARIANTS:
        with tempfile.TemporaryDirectory(prefix="opforge-invaders-") as tmp:
            reports[variant] = build(project, opforge, vasm, variant, Path(tmp))
    print(json.dumps(dict(vasm_sha256=hashlib.sha256(vasm.read_bytes()).hexdigest(),
                          opforge_sha256=hashlib.sha256(opforge.read_bytes()).hexdigest(),
                          variants=reports), indent=2))
    return 0 if all(row["load_image_equal"] for row in reports.values()) else 1


if __name__ == "__main__":
    raise SystemExit(main())
