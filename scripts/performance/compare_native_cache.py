"""Compare retained build/ofm directories from two runs on identical input.

This checks objects and configuration capture rows. It does not establish
guest completion, freshness, or input equivalence. Check those separately.
"""

import argparse
from pathlib import Path
import struct


def configuration_rows(data):
    """Read the OIC3 configuration without comparing build-specific keys."""
    def word(offset):
        return struct.unpack_from(">I", data, offset)[0]

    if len(data) < 60 or data[:4] != b"OIC3" or word(4) != len(data):
        raise ValueError("invalid OIC3 header")
    # Source guards include the 4-byte content guard. Dependencies follow.
    start = 60 + word(12) + word(16) * 280 + word(20) * 40
    size = word(48)
    end = start + size
    if end > len(data):
        raise ValueError("out-of-bounds configuration")
    if not size:
        return None
    if size < 28 or data[start:start + 4] != b"CFP2" or word(start + 4) != size:
        raise ValueError("invalid CFP2 header")
    key = (word(start + 8) + 3) & ~3
    name = (word(start + 12) + 3) & ~3
    rows = start + 28 + name + key + 4 * word(start + 20)
    if rows + word(start + 24) != end:
        raise ValueError("invalid CFP2 row bounds")
    return data[rows:end]


def compare(reference, candidate, expected):
    if expected <= 0:
        raise ValueError("expected module count must be positive")
    modules = {path.stem for path in reference.glob("*.ofm")}
    if len(modules) != expected:
        raise ValueError(f"expected {expected} objects, found {len(modules)}")
    for root in (reference, candidate):
        for suffix in (".ofm", ".ofi"):
            found = {path.stem for path in root.glob("*" + suffix)}
            if found != modules:
                raise ValueError(f"{root} has different {suffix} files {sorted(modules ^ found)}")
    total = 0
    for module in sorted(modules):
        image = module + ".ofm"
        if (reference / image).read_bytes() != (candidate / image).read_bytes():
            raise ValueError(f"{module} object differs")
        marker = module + ".ofi"
        left = configuration_rows((reference / marker).read_bytes())
        right = configuration_rows((candidate / marker).read_bytes())
        if left != right:
            raise ValueError(f"{module} configuration rows differ")
        total += len(left or b"")
    return total


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("reference", type=Path)
    parser.add_argument("candidate", type=Path)
    parser.add_argument("--expected", type=int, required=True, help="expected module count")
    args = parser.parse_args()
    try:
        total = compare(args.reference, args.candidate, args.expected)
    except (OSError, ValueError) as error:
        parser.error(str(error))
    print(f"Matched {args.expected} objects and {total} configuration row bytes")


if __name__ == "__main__":
    main()
