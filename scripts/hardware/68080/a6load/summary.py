"""Read one A6Load report, including an incomplete file. Python 3."""
import csv
import sys
from pathlib import Path


def summarize(path):
    raw = path.read_bytes()
    partial = not raw.endswith(b"\n")
    if partial:
        raw = raw[:raw.rfind(b"\n") + 1]
    records = csv.DictReader(raw.decode("ascii").splitlines())
    rows = list(records)
    if not rows or rows[0]["event"] != "START":
        raise ValueError("No complete START row")
    first = rows[0]
    prev = 0
    for i, row in enumerate(rows):
        if None in row or None in row.values() or row["mode"] != first["mode"]:
            raise ValueError(f"Inconsistent fields at line {i+2}")
        if (row["event"] == "START" and i) or (
            row["event"] in ("FAIL", "COMPLETE", "STOP") and i != len(rows)-1
        ):
            raise ValueError(f"Unexpected event order at line {i+2}")
        ms = int(row["elapsed_ms"])
        if ms < prev:
            raise ValueError(f"Elapsed time decreased at line {i+2}")
        prev = ms
    last = rows[-1]
    peak = max(rows, key=lambda x: int(x["max_gap_ms"]))
    event = last["event"]
    result = event if event in ("FAIL", "STOP", "COMPLETE") else "INCOMPLETE"
    if partial:
        print("Ignored an unterminated final line.")
        result = "INCOMPLETE"
    if result == "COMPLETE" and ms < int(first["minutes"])*60000:
        raise ValueError("Completion before requested duration")
    print(f"{first['mode']}  {result}  {len(rows)} rows  {first['local']} to {last['local']}")
    print(f"EClock {ms/1000:.3f} s   DateStamp {int(last['wall_ms'])/1000:.3f} s")
    print(f"Last row   {event}  {last['phase']}  {last['target']} +{last['offset_bytes']} bytes")
    print(f"Longest sampled gap  {peak['max_gap_ms']} ms  {peak['gap_phase']}  row at {peak['local']}")
    print(f"Minimum free Fast / Chip  {int(last['fast_min'])/1048576:.2f} / {int(last['chip_min'])/1048576:.2f} MiB")
    for field in ("ram", "write", "read"):
        amount = int(last[field+"_KiB"])/1024
        rate = f"{amount*1000/ms:.2f} MiB/s" if ms else "n/a"
        print(f"{field:5}  {amount:.2f} MiB  {rate} over the whole run")
    if last["detail"]:
        print(last["detail"])
    return 0 if result == "COMPLETE" else 1


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit("Use python3 summary.py Report.csv")
    try:
        sys.exit(summarize(Path(sys.argv[1])))
    except (OSError, KeyError, ValueError, csv.Error) as e:
        sys.exit(f"Cannot summarize this capture ({e})")
