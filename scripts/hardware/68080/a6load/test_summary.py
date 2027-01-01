"""Offline checks for complete and interrupted A6Load reports."""

import contextlib
import csv
import io
import tempfile
import unittest
from pathlib import Path

from summary import summarize


class ReportTests(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.path = Path(folder.name) / "Report.csv"

    def report(self, *events, minutes=1, tail=b""):
        with self.path.open("w", newline="") as stream:
            out = csv.writer(stream, lineterminator="\n")
            out.writerow("mode event minutes local elapsed_ms wall_ms max_gap_ms "
                         "gap_phase phase target offset_bytes fast_min chip_min "
                         "ram_KiB write_KiB read_KiB detail".split())
            for event, ms in events:
                detail = "expected=73 actual=53 xor=20" if event == "FAIL" else ""
                out.writerow(["Disk", event, minutes, "12:00:00", ms, ms, 9,
                              "read", "read", "A6Disk/F000.bin", 314573,
                              1048576, 524288, 0, 0, 1024, detail])
        with self.path.open("ab") as stream:
            stream.write(tail)
        text = io.StringIO()
        with contextlib.redirect_stdout(text):
            status = summarize(self.path)
        return status, text.getvalue()

    def test_completed_and_one_pass(self):
        for minutes, ms in [(1, 60001), (0, 123)]:
            status, text = self.report(("START", 0), ("COMPLETE", ms), minutes=minutes)
            self.assertEqual(status, 0)
            self.assertIn("COMPLETE", text)
            self.assertIn("1.00 MiB", text)

    def test_preserve_first_mismatch(self):
        status, text = self.report(("START", 0), ("FAIL", 14))
        self.assertEqual(status, 1)
        self.assertIn("xor=20", text)
        self.assertIn("F000.bin +314573", text)

    def test_missing_or_torn_end(self):
        for tail in (b"", b"Disk,COMPLETE,1,12:01"):
            status, text = self.report(("START", 0), ("SAMPLE", 61000), tail=tail)
            self.assertEqual(status, 1)
            self.assertIn("INCOMPLETE", text)

    def test_manual_stop(self):
        status, text = self.report(("START", 0), ("STOP", 500))
        self.assertEqual(status, 1)
        self.assertIn("STOP", text)

    def test_invalid_sequences(self):
        for events in (
            [("SAMPLE", 100)],
            [("START", 0), ("COMPLETE", 100)],
            [("START", 0), ("SAMPLE", 10), ("SAMPLE", 5)],
            [("START", 0), ("FAIL", 20), ("COMPLETE", 61000)],
            [("START", 0), ("START", 10)],
        ):
            with self.subTest(events=events), self.assertRaises(ValueError):
                self.report(*events)
