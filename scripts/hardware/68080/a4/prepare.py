"""Build the A4/D1 offline kit in a new directory. No AmigaCtl or target access."""
import argparse
import csv
import json
import subprocess
import tempfile
from hashlib import blake2s, sha256
from pathlib import Path
from struct import pack

from controls import JOBS, OPS, SEEDS, SIZE, patterns, predict, trials
from decoder import (
    CANDIDATE, LOAD_AT, ODS, READER, READER_START, ROWS, candidate_reader, derive, require,
)
from hunk import inspect

HERE = Path(__file__).resolve().parent


def text(name):
    return (HERE / name).read_text(encoding="utf-8").rstrip()


def expand(template, **args):
    for key, value in args.items():
        template = template.replace("@" + key + "@", str(value))
    require("@" not in template, "Unexpanded template field")
    return template


def source(probe, literal):
    ops, residues = JOBS[probe]
    context = probe == "a4reader"
    lines = {}
    blocks = []
    for op in ops:
        load = ".word $" + op.words.replace(" ", ",$") if literal else op.mnemonic + " (A4)+,D1"
        lines[op.label.upper()] = load
        blocks.append(expand(
            text("run.asm.in"), ID=op.label, FIRST=residues.start, LAST=len(residues) - 1,
            STEP=residues.step, LAST_PATTERN=len(patterns(probe)) * len(SEEDS) - 1, WIDTH=op.width,
            TEST="JSR read" + op.label if context else load))
    return expand(
        text("probe.asm.in"), NAME=probe, COUNT=len(list(trials(probe))),
        CALLS="\n".join("        BSR run" + op.label for op in ops),
        BLOCKS="\n\n".join(blocks), CAPTURE=text("../diagnostics/capture.i"),
        READERS=expand(text("readers.asm.in"), **lines) if context else "",
        PATTERNS="\n".join("        .Pair $" + data for data in patterns(probe))) + "\n"


def assemble(cli, probe, src, mode=""):
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp)
        (path / "build").mkdir()
        if mode:
            require(src.count(".cpu 68080\n") == 1, "Missing or ambiguous target")
            src = src.replace(".cpu 68080\n", ".cpu 68080\n        .apollo " + mode + "\n")
        file = probe + ".asm"
        (path / file).write_text(src, encoding="utf-8")
        subprocess.run([str(cli), "--no-env", file], cwd=path, check=True, timeout=60)
        return (path / "build" / (probe + ".hunk")).read_bytes()


def sha(data):
    return sha256(data).hexdigest()


def case_rows(probe, sites):
    for i, t in enumerate(trials(probe)):
        op, residue, data, seed = t
        prediction = predict(probe, *t)
        yield {
            "probe": probe, "case": i, "state": "NOT RUN", "instruction": op.mnemonic + " (A4)+,D1",
            "INT": ROWS[op.mnemonic], "words": op.words, "code_offset": sites[op.mnemonic],
            "record_offset": 4+i*SIZE, "start_mod16": residue,
            "aligned": residue % op.width == 0, "crosses_16": residue + op.width > 16,
            "payload_hex": data, "seed_CCR": f"{seed:02X}",
            "D1_before_load": "00000000" if probe == "a4reader" and op.width == 2 else "A55A6BC3",
            "expected_D1": prediction[:4].hex().upper(), "expected_CCR": f"{prediction[7]:02X}",
            "delta_A4": op.width, "flag_sample": "after return" if probe == "a4reader" else "after load",
        }


def fixture_digest(exe):
    envelope = b"ACF1P" + pack(">HBI", 1, 5, len(exe)) + b"probe" + exe
    return blake2s(envelope).hexdigest()


def build(out, cli, ods, candidate):
    words = derive(ods)
    require(words == {op.mnemonic: op.words for op in OPS}, "Raw words differ from INT decoder")
    if candidate:
        candidate_reader(candidate, words)
    evidence = {
        "status": "NOT RUN", "assembler_sha256": sha(cli.read_bytes()), "decoder_sha256": ODS,
        "dir080_sha256": CANDIDATE, "reader_sha256": READER, "candidate_checked": bool(candidate),
        "file_offsets": {op: READER_START+pos for op, pos in LOAD_AT.items()},
        "probes": [],
    }
    out.mkdir(parents=True, exist_ok=False)
    for sub in ("build", "raw", "mnemonic"):
        (out / sub).mkdir()
    cases = []
    for name in JOBS:
        raw = source(name, True)
        mnemonic = source(name, False)
        exe = assemble(cli, name, raw)
        for mode in ("", "on", "off"):
            for src in (raw, mnemonic):
                if not mode and src == raw:
                    continue
                require(assemble(cli, name, src, mode) == exe, f"{name} source or mode mismatch")
        sites = inspect(name, exe, words)
        labels = list(case_rows(name, sites))
        cases.extend(labels)
        for sub, src in (("raw", raw), ("mnemonic", mnemonic)):
            (out / sub / (name+".asm")).write_bytes(src.encode())
        (out / "build" / (name+".hunk")).write_bytes(exe)
        evidence["probes"].append({
            "name": name, "cases": len(labels), "capture_bytes": len(labels)*SIZE+8,
            "log": "OBS "+name+"\n", "hunk_bytes": len(exe), "hunk_sha256": sha(exe),
            "raw_sha256": sha(raw.encode()), "mnemonic_sha256": sha(mnemonic.encode()),
            "fixture_blake2s": fixture_digest(exe), "code_offsets": sites,
        })
        print(name, len(labels), "cases", len(exe), "Hunk bytes", sha(exe))
    with (out / "cases.tsv").open("w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fieldnames=cases[0].keys(), delimiter="\t", lineterminator="\n")
        writer.writeheader()
        writer.writerows(cases)
    (out / "manifest.json").write_text(json.dumps(evidence, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--opforge", type=Path, required=True)
    parser.add_argument("--decoder", type=Path, required=True)
    parser.add_argument("--candidate", type=Path, help="Local copy of dir080 to cross-check")
    parser.add_argument("out", type=Path, help="New directory for the offline artifacts")
    args = parser.parse_args()
    build(args.out, args.opforge.resolve(), args.decoder, args.candidate)
