"""Verify the offline plan or compare one downloaded OBS output to its model."""
import argparse
import csv
import json
import re
import sys
from pathlib import Path
from struct import error as StructError, unpack_from

from controls import END, FIELDS, JOBS, OPS, SIZE, START, expected, trials
from decoder import CANDIDATE, LOAD_AT, ODS, READER, READER_START, candidate_reader, derive, require
from hunk import inspect
from prepare import case_rows, fixture_digest, sha, source


def check_kit(kit, decoder=None, candidate=None):
    """Check all sources, predictions, encoder output and fixture envelopes."""
    manifest = json.loads((kit / "manifest.json").read_bytes())
    words = {op.mnemonic: op.words for op in OPS}
    require(manifest["status"] == "NOT RUN" and type(manifest["candidate_checked"]) is bool
            and re.fullmatch("[0-9a-f]{64}", manifest["assembler_sha256"]), "Invalid build plan")
    require(manifest["decoder_sha256"] == ODS and manifest["dir080_sha256"] == CANDIDATE
            and manifest["reader_sha256"] == READER, "Wrong reference digests")
    require(manifest["file_offsets"] == {op: READER_START + n for op, n in LOAD_AT.items()},
            "Wrong candidate locations")
    if decoder:
        require(derive(decoder) == words, "Decoder mismatch")
    if candidate:
        candidate_reader(candidate, words)
    probes = manifest["probes"]
    require([p["name"] for p in probes] == list(JOBS), "Wrong probes or order")
    rows = []
    for probe in probes:
        name = probe["name"]
        for sub, literal in (("raw", True), ("mnemonic", False)):
            src = (kit / sub / (name + ".asm")).read_bytes()
            require(src == source(name, literal).encode() and sha(src) == probe[sub+"_sha256"],
                    f"{name} {sub} source")
        exe = (kit / "build" / (name + ".hunk")).read_bytes()
        require(sha(exe) == probe["hunk_sha256"] and len(exe) == probe["hunk_bytes"], name+" binary")
        require(fixture_digest(exe) == probe["fixture_blake2s"], name + " fixture")
        sites = inspect(name, exe, words)
        require(sites == probe["code_offsets"], name+" code offsets")
        plan = list(case_rows(name, sites))
        require(probe["cases"] == len(plan) and len(expected(name)) == probe["capture_bytes"]
                and probe["log"] == f"OBS {name}\n", name+" dimensions")
        rows.extend({k: str(v) for k, v in row.items()} for row in plan)
    with (kit / "cases.tsv").open(encoding="utf-8", newline="") as stream:
        table = csv.DictReader(stream, delimiter="\t")
        require(table.fieldnames == list(rows[0]) and list(table) == rows, "Case table mismatch")
    return manifest


def records(probe, capture):
    """Validate framing before exposing any observation, including the first."""
    baseline = expected(probe)
    require(len(capture) == len(baseline), f"{probe} needs {len(baseline)} bytes")
    require(capture.startswith(START) and capture.endswith(END), f"{probe} capture guards")
    for i, trial in enumerate(trials(probe)):
        pos = len(START) + SIZE*i
        yield i, trial, baseline[pos:pos+SIZE], capture[pos:pos+SIZE]


def fields(record):
    return dict(zip(FIELDS, unpack_from(">8I", record)), window=record[32:].hex().upper())


def differences(probe, capture):
    for i, (op, residue, data, seed), want, got in records(probe, capture):
        if want == got:
            continue
        actual = fields(got)
        for key, value in fields(want).items():
            if actual[key] != value:
                yield (i, op.mnemonic, residue, data, seed, key, value, actual[key])


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--kit", type=Path, default=Path("."))
    parser.add_argument("--decoder", type=Path)
    parser.add_argument("--candidate", type=Path)
    parser.add_argument("--compare", nargs=2, metavar=("PROBE", "OUTPUT"))
    args = parser.parse_args()
    try:
        probes = check_kit(args.kit, args.decoder, args.candidate)["probes"]
        print("Offline plan verified,", len(probes), "programs,", sum(p["cases"] for p in probes), "cases")
        if args.compare:
            name, path = args.compare
            require(name in JOBS, f"Unknown probe {name}")
            capture = Path(path).read_bytes()
            count = 0
            for i, op, residue, data, seed, key, want, got in differences(name, capture):
                count += 1
                if key != "window":
                    want, got = f"{want:08X}", f"{got:08X}"
                print(f"{name}[{i}] {op} mod16={residue} data={data} CCRin={seed:02X} "
                      f"{key} expected {want} observed {got}")
            print(name, sha(capture), count, "field differences")
            return int(count != 0)
    except (ValueError, KeyError, TypeError, OSError, StructError, csv.Error) as exc:
        print(f"Verification failed. {exc}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    sys.exit(main())
