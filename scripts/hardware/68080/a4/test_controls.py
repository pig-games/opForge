"""Offline regression checks. No transport, emulator or assembled files required."""
import unittest
from collections import Counter

from controls import BYTE, WORD, LONG, JOBS, OPS, expected, predict, trials
from prepare import sha, source
from verify import differences, fields

# Complete binary observations from the seven epoch 61 jobs in core13062.md.
CAPTURES = {
    "a4byte": "9e5e63733b459780843e5830a5aed3694e07b6eed73b2e4fb1abe3a8abe42673",
    "a4weven": "2d7281a88836b1f29adb2e6a282ebc9316a7498efa1a6bef58b2ee5bc98f285b",
    "a4lalign": "896060ac17abe65b5dbaba267f74e0ba87ede14767ac581e5dac1e5b9e6772ea",
    "a4lhalf": "96269a5b248f6bb3e9be65a71942b6ada1b845f80145cfb52c7fc14bd05e5568",
    "a4wodd": "472ae5d1d2d1fca8718594b76ca93261b976c9b4180e9fa035dfbd06d78ded12",
    "a4lodd": "bb294e7040ffcf297a0bfc687add25f35ce049ac19503cc4c21943fb39ec3f60",
    "a4reader": "ee979ce2c65549d0c632de66f362270821a28dd197cda95663aeb2cc9a3ae1ea",
}


class Controls(unittest.TestCase):
    def test_alignment_partition(self):
        for reader, count in ((False, 16), (True, 8)):
            cases = [t for name in JOBS if (name == "a4reader") == reader for t in trials(name)]
            self.assertEqual(len(set(cases)), len(cases))
            self.assertEqual(Counter((op, phase) for op, phase, _, _ in cases),
                             {(op, i): count for op in OPS for i in range(16)})
            self.assertEqual(sum(r + op.width > 16 for op, r, _, _ in cases), 4 * count)

    def test_sources_differ_only_at_loads(self):
        for name, (ops, _) in JOBS.items():
            raw = source(name, True)
            for op in ops:
                words = ".word $" + op.words.replace(" ", ",$")
                self.assertEqual(raw.count(words), 1)
                raw = raw.replace(words, op.mnemonic + " (A4)+,D1")
            self.assertEqual(raw, source(name, False))

    def test_width_flags_and_postincrement(self):
        for name, op, data, d1, ccr in (
            ("a4byte", BYTE, "FFFFFFFF", 0xFF, 0x10),
            ("a4wodd", WORD, "008AC2E0", 0xA55A8A00, 0x18),
            ("a4wodd", WORD, "00003581", 0xA55A0000, 0x14),
            ("a4lodd", LONG, "817F02D4", 0xD4027F81, 0x18),
            ("a4reader", BYTE, "817F02D4", 0x81, 0x14),
            ("a4reader", WORD, "008AC2E0", 0x8A00, 4),
            ("a4reader", LONG, "817F02D4", 0xD4027F81, 4),
        ):
            row = fields(predict(name, op, 15, data, 0x17))
            self.assertEqual((row["D1"], row["CCR"], row["delta_A4"]), (d1, ccr, op.width))
            self.assertEqual(row["window"], "E76D" + data + "39B4")

    def test_against_recorded_digests(self):
        self.assertEqual({name: sha(expected(name)) for name in JOBS}, CAPTURES)

    def test_corrupt_framing_has_no_valid_prefix(self):
        data = expected("a4byte")
        for broken in (data[:-1], data + b"x", b"x" + data[1:], data[:-1] + b"x"):
            with self.assertRaises(ValueError):
                next(differences("a4byte", broken))

    def test_corrupt_fields_are_localized(self):
        data = bytearray(expected("a4lodd"))
        for byte in (4, 11, 12, 19, 20, 27, 28, 35, 36, len(data) - 5):
            data[byte] ^= 1
        errors = list(differences("a4lodd", bytes(data)))
        self.assertEqual([x[5] for x in errors], [
            "D1", "CCR", "start_mod16", "delta_A4", "limit_from_start", "D0", "D2",
            "seed_CCR", "window", "window",
        ])
        self.assertEqual([x[0] for x in errors], [0] * 9 + [127])


if __name__ == "__main__":
    unittest.main()
