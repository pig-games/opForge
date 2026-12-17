"""Growth-clock observations are useful only with complete, consistent evidence."""
from pathlib import Path
import sys
import unittest

sys.path.insert(0, str(Path(__file__).parents[1]))
from growth_telemetry import decode_growth_telemetry


def records(*, live=0, **changes):
    rows = [(1000, 0, 0), (3, 0, 6), (3, 0, 40), (1, 0, 9), (2, 0, 13), (128, 16, 48)]
    for key, value in changes.items():
        rows[int(key)] = value
    return "\n".join(f"progress p=4752000{i} f={f:08X} l={line:08X} r={r:08X} m={live:08X}"
                     for i, (f, line, r) in enumerate(rows))


class GrowthTests(unittest.TestCase):
    def test_control_scaled_by_call_count(self):
        data = decode_growth_telemetry(records(), terminal_complete=True, memory={"eclock_hz": 1000})
        self.assertAlmostEqual(data["allocate"]["adjusted_seconds"], 0.034)
        self.assertAlmostEqual(data["copy"]["seconds"], 0.009)
        self.assertAlmostEqual(data["copy"]["adjusted_seconds"], 0.007)
        self.assertEqual(data["release"]["bytes"], 48)

    def test_high_word_and_sub_resolution_estimate(self):
        data = decode_growth_telemetry(records(**{"2": (3, 1, 2), "3": (1, 0, 0)}),
                                       terminal_complete=True)
        self.assertEqual(data["allocate"]["ticks"], 2**32 + 2)
        self.assertLess(data["copy"]["adjusted_seconds"], 0)

    def test_missing_duplicate_unordered_and_corrupt_records(self):
        good = records()
        for bad in ("", good + "\n" + good, good[:-1], "\n".join(reversed(good.splitlines())),
                    records(live=1), records(**{"0": (1, 4, 0)}), records(**{"0": (0, 0, 0)}),
                    records(**{"0": (1000, 0, 1)}), records(**{"1": (0, 0, 0)}),
                    records(**{"3": (3, 0, 0)}), records(**{"5": (128, 49, 48)})):
            with self.subTest(bad=bad), self.assertRaises(ValueError):
                decode_growth_telemetry(bad, terminal_complete=True)
        with self.assertRaises(ValueError):
            decode_growth_telemetry(good, terminal_complete=False)
        with self.assertRaises(ValueError):
            decode_growth_telemetry(good, terminal_complete=True, memory={"eclock_hz": 999})
