"""Only synthetic local files. No target, assembler or crash required."""
import json
from pathlib import Path
from struct import pack
import subprocess
import sys
import tempfile
import unittest

from calls import call_target
from capture import alert_fields, match_run, snapshot
from image_map import MemoryMap, digest, number, parse_hunk, read_json
from map_fault import load_build, report


def longs(*words):
    return pack(f">{len(words)}I", *words)


ENTRY = bytes.fromhex("4ef9 00000000 0000")
CODE = bytes.fromhex("4eb9 0000000e 6100 0006 4e90 4e75 4e75 a123 0000")
RAW = (longs(1011, 0, 4, 0, 3, 2, 5, 1, 1, 1001, 2) + ENTRY
       + longs(1004, 1, 1, 2, 0, 1010, 1001, 5) + CODE
       + longs(1004, 1, 1, 2, 0, 1010, 1002, 1, 123, 1010, 1003, 1, 1010))
LISTING = b"""----     1   .module stub
0000    4E F9 00 00 00 00    2  jmp code  ; [section entry]
----     3   .module sample
0000    4E B9 00 00 00 0E    4  jsr reader.byte  ; [section code]
0006    61 00 00 06          5  bsr.w reader.byte  ; [section code]
000A    4E 90                6  jsr (a0)  ; [section code]
000C    4E 75                7  rts  ; [section code]
000E    4E 75                8  rts  ; [section code]
0010    A1 23                9  .word $a123  ; [section code]
0012    +0002               10  .align 4  ; [section code]
"""
ALERT = """Task : 0x21340000 - CLI
Error: 0x8000000A - A-line
PC   : 0x12340006
Module binary Segment 1 - unknown - (0x1233FFF8) Offset 0x0000000E
CPU context:
D0: 00000000 11223344 00000002 00000003
D4: 00000004 00000005 00000006 00000007
A0: 00000008 00000009 0000000A 0000000B
A4: 00123456 00123488 0000000E 00008000
SR:     0010
PC: 12340006
SegTracker: binary
Hunk 1, Offset $00000006, SegList $22222222
Stack trace:
Module unrelated Segment 2 data (0x00100000) Offset 0x00000004
"""


class FaultMapTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.root = Path(tmp.name)
        self.save(RAW, LISTING)
        self.image = load_build(self.root)
        self.record = dict(job="0000002a00000001", epoch=42, image_sha256=digest(RAW))
        self.base = dict(code="0x12340000", entry="0x4000", data="0x3000", bss=0x2000)

    def save(self, raw, listing):
        (self.root / "opforge").write_bytes(raw)
        (self.root / "opforge.lst").write_bytes(listing)
        (self.root / "proof.json").write_text(json.dumps(dict(image=digest(raw), listing=digest(listing))))

    def render(self, alert=ALERT, **kwargs):
        return "\n".join(report(self.image, {**self.record, **kwargs}, alert))

    def test_hash_and_byte_checks(self):
        (self.root / "opforge").write_bytes(RAW+b"0")
        with self.assertRaisesRegex(ValueError, "digest"):
            load_build(self.root)
        for listing in (LISTING.replace(b"A1 23", b"A1 22"), LISTING.replace(b"0006 ", b"0004 "),
                        LISTING.replace(b"0000 ", b"0001 "), LISTING.split(b"000C")[0]):
            self.save(RAW, listing)
            with self.assertRaises(ValueError):
                load_build(self.root)

    def test_hunk_validation(self):
        group = longs(1004, 1, 1, 2, 0)
        for bad in (RAW[:-1], RAW+b"\0", RAW[4:], RAW.replace(group, longs(1004, 1, 4, 2, 0)),
                    RAW.replace(group, longs(1004, 2, 1, 2, 3, 0)), RAW.replace(group, longs(1004, 1, 1, 30, 0))):
            with self.assertRaises(ValueError):
                parse_hunk(bad)

    def test_placements_and_partial_relocation(self):
        m = MemoryMap(self.image, self.base)
        self.assertEqual(m.locate(0x12340000), ("code", 0))
        self.assertIsNone(m.locate(0x12340014))
        self.assertEqual(m.expected("code", 1, 4), [0xB9, 0x12, 0x34, 0])
        self.assertEqual(m.expected("code", 4, 3), [0, 14, 0x61])
        self.assertEqual(m.expected("entry", 3, 4), [0x34, 0, 0, 0])
        partial = MemoryMap(self.image, {"entry": 0x4000})
        self.assertEqual(partial.expected("entry", 3, 4), [None, None, None, 0])
        for bad in ({"entry": 9}, {"code": 0xFFFFFFFC}, {"code": 8, "data": 12}, {"bad": 8}):
            with self.assertRaises(ValueError):
                MemoryMap(self.image, bad)

    def test_alert_merge_and_format(self):
        fields = snapshot(self.record, self.image, ALERT)
        self.assertEqual((fields["A7"], fields["pc"], fields["D7"], fields["sr"]),
                         (0x8000, 0x12340006, 7, 16))
        out = self.render(bases=self.base, registers={"D1": "$11223344"})
        self.assertIn("Reported offset minus mapped payload offset = 8 bytes", out)
        self.assertIn("SegList $22222222", out)
        self.assertIn("Task : 0x21340000 - CLI", out)
        self.assertIn("Mapped PC code+0x6  instruction start", out)
        self.assertIn("4E B9 12 34 00 0E", out)
        self.assertIn("No captured instruction bytes", out)
        self.assertIn("No original stack bytes", out)
        self.assertIn("SYNTHETIC RECORD", self.render(synthetic=True))

    def test_ambiguous_offsets_stay_unmapped(self):
        out = self.render()
        self.assertIn("Minus 0 -> code+0xE", out)
        self.assertIn("Minus 8 -> code+0x6", out)
        self.assertNotIn("Mapped PC", out)
        self.assertNotIn("unrelated", out)
        text = self.render(alert="", pc=0x99990008, bases=self.base)
        self.assertIn("outside supplied", text)
        self.assertIn("A7 ????????", text)

    def test_partial_pc_never_inferred_from_segment_or_job(self):
        partial = ALERT.replace("12340006", "1234??06")
        out = self.render(alert=partial, bases=self.base)
        self.assertIn("saved PC unverified", out)
        self.assertIn("Partial PC transcription 0x1234??06", out)
        self.assertIn("Incomplete PC", out)
        self.assertNotIn("Mapped PC", out)
        self.assertNotIn("Listing context", out)
        self.assertNotIn("Minus 8", out)
        with self.assertRaises(ValueError):
            self.render(alert=partial, pc=0x12340008)
        with self.assertRaises(ValueError):
            self.render(alert=partial, instructions={"start": 0x12340006, "hex": "a001"})
        self.assertIn("Mapped PC code+0x6", self.render(alert=partial, pc=0x12340006, bases=self.base))

    def test_invalid_transcription_or_provenance(self):
        for alert in ("SR: 30\nError: 0x8000000A", ALERT+"\nPC: 12340008", ALERT+"\nD4: 1234",
                      ALERT.replace("Offset 0x0000000E", "Offset 0x00000006"), ALERT+"\nSR: xyz"):
            with self.assertRaises(ValueError):
                self.render(alert)
        for bad in (dict(epoch=43), dict(job="0400"), dict(image_sha256="wrong"), dict(pc=1),
                    dict(registers={"D1": 1}), dict(registers={"A8": 0}), dict(sr=65536)):
            with self.assertRaises(ValueError):
                self.render(**bad)
        with self.assertRaises(ValueError):
            alert_fields("D0: 00000000 11111110 22222222 3333333")
        for value in (True, 1.5, "12", -3, 2**32):
            with self.assertRaises(ValueError):
                number(value)
        (self.root / "bad.json").write_text('{"pc":1,"pc":2}')
        with self.assertRaises(ValueError):
            read_json(self.root / "bad.json")

    def test_instruction_comparison(self):
        window = {"start": "0x12340000", "hex": "4eb91234000e a1000006"}
        out = self.render(bases=self.base, instructions=window)
        self.assertIn("0xA100 (A-line)", out)
        self.assertIn("0x12340006 captured A1, expected 61", out)
        self.assertIn("9 equal, 1 differ, 0 unchecked", out)
        partial = self.render(alert="", pc=0x4000, bases={"entry": 0x4000},
                              instructions={"start": 0x3FFE, "hex": "0000 4ef9 12340000"})
        self.assertIn("2 equal, 0 differ, 6 unchecked", partial)
        self.assertIn("4E F9 ?? ?? ?? ??", partial)

    def test_pc_outside_an_instruction(self):
        for pc, expected in ((0x12340002, "inside instruction at +2"),
                             (0x12340001, "Odd PC"), (0x12340010, "inline data"),
                             (0x12340012, "padding"), (0x4006, "trailing alignment"),
                             (0x3000, "data allocation"), (0x2000, "data allocation")):
            out = self.render(alert="", pc=pc, bases=self.base)
            self.assertIn(expected, out)
            self.assertNotIn("instruction start", out)

    def test_matching_flanks_remain_unverified(self):
        # A local test assembly with no relocation in the comparison window.
        self.save(RAW.replace(longs(1004, 1, 1, 2, 0), b""), LISTING)
        self.image = load_build(self.root)
        self.record["image_sha256"] = self.image.sha
        win = dict(start=0x12340000, hex=(CODE[:10]+b"\xa5\x55"+CODE[12:]).hex())
        out = self.render(alert="", pc=0x1234000A, instructions=win)
        self.assertIn("Unverified 8+8 byte match", out)
        self.assertIn("possible payload 0x12340000", out)
        self.assertNotIn("Mapped PC", out)
        self.assertNotIn("Unverified 8+8", self.render(alert="", pc=0x1234000A,
                         instructions=win, bases={"data": 0x12340010}))
        win["hex"] = win["hex"][:-2]+"cc"
        self.assertNotIn("Unverified 8+8", self.render(alert="", pc=0x1234000A, instructions=win))

    def test_returns_after_calls_only(self):
        # Six longwords starting at A7+2. The last three are not return PCs.
        window = {"start": 0x7FFE, "hex": "abba f00d 12340006 1234000a 1234000c 1234000e 12340002 12340007"}
        out = self.render(bases=self.base, stack_bounds=[0x7800, 0x801A], stack=window)
        self.assertIn("A7+0x2 = 0x12340006", out)
        self.assertIn("A7+0x6 = 0x1234000A", out)
        self.assertIn("A7+0xA = 0x1234000C", out)
        self.assertEqual(out.count(" after code+"), 3)
        self.assertIn("indirect/unresolved", out)
        self.assertEqual(out.count("-> code+0xE"), 2)
        self.assertIn("not a backtrace", out)
        row = self.image.rows["code"][0]
        self.assertIsNone(call_target(self.image, "code", row._replace(data=True)))
        self.assertIsNone(call_target(self.image, "code", row._replace(text="bra.w nonsense")))

    def test_untrusted_windows(self):
        win = {"start": 0x8000, "hex": "11223344"}
        for kw in (dict(stack=win), dict(stack=win, stack_bounds=[1, 0x8003]),
                   dict(stack=win, stack_bounds=[0x8001, 0x8040]), dict(instructions=win),
                   dict(instructions={"start": 0x12340006, "hex": "00"}),
                   dict(instructions={"start": 0x12340006, "hex": "00"*257}),
                   dict(stack={**win, "hex": "00"*1025}, stack_bounds=[1, 0x10000])):
            with self.assertRaises(ValueError):
                self.render(**kw)
        with self.assertRaises(ValueError):
            self.render(alert="", pc=0x1000, stack_bounds=[0x7000, 0x8100], stack=win)
        with self.assertRaisesRegex(ValueError, "windows disagree"):
            self.render(alert="", pc=0x8002, registers={"A7": 0x8000}, stack=win,
                        stack_bounds=[0x7800, 0x8100], instructions={"start": 0x8002, "hex": "a001"})

    def test_cli_build_layouts_and_failure_exit(self):
        def run(*more):
            cmd = [sys.executable, "-B", str(Path(__file__).with_name("map_fault.py")),
                   "--build", str(self.root), *more]
            return subprocess.run(cmd, capture_output=True, text=True)
        self.assertIn("checked offline", run().stdout)
        (self.root / "build").mkdir()
        (self.root / "opforge").rename(self.root / "build/opforge")
        capture = self.root / "capture.json"
        capture.write_text(json.dumps(self.record))
        alert = self.root / "alert.txt"
        alert.write_text(ALERT)
        self.assertEqual(run("--capture", capture).returncode, 2)
        self.assertIn("0x12340006", run("--capture", capture, "--alert", alert).stdout)
        (self.root / "opforge").write_bytes(RAW)
        self.assertEqual(run().returncode, 2)

    def test_receipt_pair_preserves_missing_context(self):
        run = self.root / "run"
        receipts = self.root / "receipts"
        run.mkdir()
        receipts.mkdir()
        (run / "probe").write_bytes(b"test runner")
        plan = dict(label="example", target={"server_epoch": 42}, tool_sha256=self.image.sha)
        intent = dict(label="example", info={"server_epoch": 42}, sha256=digest(b"test runner"),
                      fixture_blake2s="a"*64)
        start = dict(id=self.record["job"], job="fixture", fixture_blake2s="a"*64)
        (run / "plan.json").write_text(json.dumps(plan))
        (receipts / "intent.json").write_text(json.dumps(intent))
        (receipts / "start.json").write_text(json.dumps(start))
        record = {}
        self.assertEqual(match_run(self.image, run, receipts, record), intent["sha256"])
        self.assertEqual(record, dict(self.record, fixture_blake2s="a"*64))
        self.assertEqual(snapshot(record, self.image, ALERT)["D1"], 0x11223344)
        with self.assertRaises(ValueError):
            match_run(self.image, run, receipts, dict(record, job="0000002a00000002"))
        with self.assertRaises(ValueError):
            match_run(self.image, run, receipts, dict(synthetic=True))
        for field in ({"label": "other"}, {"info": {"server_epoch": 43}},
                      {"fixture_blake2s": "b"*64}, {"sha256": self.image.sha}):
            (receipts / "intent.json").write_text(json.dumps(dict(intent, **field)))
            with self.assertRaises(ValueError):
                match_run(self.image, run, receipts, {})


if __name__ == "__main__":
    unittest.main()
