"""A4/D1 control matrix and bit-level predictions for host-side checks."""
from collections import namedtuple
from struct import pack

Operation = namedtuple("Operation", "label mnemonic width words")
BYTE = Operation("Byte", "MOVZ.B", 1, "0E1C 1016")
WORD = Operation("Word", "MOVEX.W", 2, "0E5C 1010")
LONG = Operation("Long", "MOVEX.L", 4, "0E9C 1010")
OPS = (BYTE, WORD, LONG)
# Keep the potentially unaligned wide reads out of the three natural jobs.
JOBS = {
    "a4byte": ((BYTE,), range(16)),
    "a4weven": ((WORD,), range(0, 16, 2)),
    "a4lalign": ((LONG,), range(0, 16, 4)),
    "a4lhalf": ((LONG,), range(2, 16, 4)),
    "a4wodd": ((WORD,), range(1, 16, 2)),
    "a4lodd": ((LONG,), range(1, 16, 2)),
    "a4reader": (OPS, range(16)),
}
PAYLOADS = ("817F02D4", "008AC2E0", "7FC08010", "00000000",
            "00003581", "FFFFFFFF", "80000080", "01234567")
SEEDS = (0x0B, 0x17)
START, END = b"\xa5" * 4, b"\x5a" * 4
FIELDS = ("D1", "CCR", "start_mod16", "delta_A4", "limit_from_start", "D0", "D2", "seed_CCR")
SIZE = 40


def patterns(probe):
    return PAYLOADS[:4] if probe == "a4reader" else PAYLOADS


def trials(probe):
    ops, residues = JOBS[probe]
    for op in ops:
        for residue in residues:
            for data in patterns(probe):
                for seed in SEEDS:
                    yield op, residue, data, seed


def predict(probe, op, residue, data, seed):
    """Derive one big-endian record from bytes, without an assembler or hardware."""
    width = op.width
    raw = bytes.fromhex(data)
    value = int.from_bytes(raw[:width], "little")
    extend = seed & 0x10
    if probe == "a4reader":
        # The word reader preclears D1. The final status instruction sets Z.
        d0 = 0
        ccr = 4 | (extend if width == 1 else 0)
    else:
        d0 = 0x13579BDF
        # MOVZ.B tests its zero-extended long. MOVEX.W tests its swapped low word.
        sign = 0x8000 if width == 2 else 0x80000000
        ccr = extend | (4 if value == 0 else 8 if value & sign else 0)
        if width == 2:
            value |= 0xA55A0000
    fields = pack(">8I", value, ccr, residue, width, width, d0, 0x2468ACE0, seed)
    return fields + bytes.fromhex("E76D") + raw + bytes.fromhex("39B4")


def expected(probe):
    return START + b"".join(predict(probe, *trial) for trial in trials(probe)) + END
