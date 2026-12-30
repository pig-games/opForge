"""Offline byte comparison for the paired raw_tex_xy / raw_rex_xy captures.

Bits 15 and 3 independently select the high Y and X banks.
Check the full pixel register separately. This script reads local files only.
"""
from argparse import ArgumentParser
from hashlib import sha256
from pathlib import Path
from struct import pack

POINTS = ((0, 0), (5, 2), (15, 7), (3, 15))
# Columns are 3001, 3009, B001, B009. The last two tests reuse 3001.
OFFSETS = ((0, 9, 176, 185), (37, 41, 181, 185),
           (127, 121, 191, 185), (243, 249, 179, 185))
BANKS = (
    (0x0008007A, 0, 0x00060011, 16, 0x000A005E),
    (0x0002007B, 0, 0x00010012, 13, 0x0004005F),
    (0x000D007C, 0, 0x00040013, 11, 0x00060060),
    (0x0007007D, 0, 0x00080014, 9, 0x000C0061),
)
START, END = b"\xa5" * 4, b"\x5a" * 4
ROW = 632


def prediction(store):
    """Build the complete expected file including snapshots and untouched bytes."""
    output = bytearray(START)
    for (x, y), offsets in zip(POINTS, OFFSETS):
        # A8 points at the second buffer. Neither operation should use it.
        upper = b"\xdd" * 256 if store else bytes(range(128, 256)) + bytes(range(128))
        # None is the preceding snapshot. D5, D1 and D17 have snapshot
        # indices 4, 0 and 10 respectively.
        probes = [(None, None)] + [(4, i) for i in offsets] + [(0, offsets[0]), (10, offsets[0])]
        for index, position in probes:
            lower = bytearray(b"\xcc" * 256 if store else range(256))
            data = [value for bank in BANKS for value in bank]
            if index is not None:
                if store:
                    lower[position] = data[index] & 255
                else:
                    data[index] = (data[index] & ~255) | lower[position]
            output.extend(START + lower + END + START + upper + END)
            output.extend(pack(">26I", *data, x << 16, y << 16, 9 << 16, 11 << 16, 4, 268))
    return bytes(output + END)


def compare(store, actual):
    expected = prediction(store)
    if len(actual) != len(expected):
        raise ValueError(f"{len(actual)} bytes, expected {len(expected)}")
    if actual[:4] != START or actual[-4:] != END:
        raise ValueError("File guard changed")
    different = []
    for row in range(28):
        begin = 4 + ROW * row
        a, b = actual[begin:begin + ROW], expected[begin:begin + ROW]
        if a != b:
            pos = next(i for i in range(ROW) if a[i] != b[i])
            different.append(f"row {row} +{pos} got ${a[pos]:02X}, expected ${b[pos]:02X}")
    if different:
        raise ValueError("\n".join(different))


def main():
    parser = ArgumentParser(description=__doc__)
    parser.add_argument("--tex", type=Path, help="saved TEX output.bin")
    parser.add_argument("--rex", type=Path, help="saved REX output.bin from the same target")
    args = parser.parse_args()
    if args.rex and not args.tex:
        parser.error("check the corresponding TEX capture first")
    for store, path in enumerate((args.tex, args.rex)):
        name = "REX" if store else "TEX"
        expected = prediction(store)
        print(f"{name} prediction {len(expected)} bytes, SHA-256 {sha256(expected).hexdigest()}")
        if path:
            try:
                compare(store, path.read_bytes())
            except (OSError, ValueError) as error:
                raise SystemExit(f"{name} comparison failed\n{error}") from error
            print(f"{name} bytes match the prediction. Verify the job and Hunk separately.")


if __name__ == "__main__":
    main()
