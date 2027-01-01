"""Mocked CLI receipt and transport checks. These never access hardware."""
from pathlib import Path
import json
import subprocess
import tempfile
import unittest

from run_probes import CORE, OS, PROBES, ProbeFailure, Runner, sha256, validate_manifest


class Fake:
    def __init__(self, core=CORE, corrupt=False, bad_receipt=False, timeout=False):
        self.core = core
        self.corrupt = corrupt
        self.bad_receipt = bad_receipt
        self.timeout = timeout
        self.remote = {}
        self.executed = []
        self.calls = []

    def __call__(self, args, **kwargs):
        self.calls.append(args)
        cmd, *rest = args[1:]
        stdout = ""
        if cmd == "ping":
            stdout = "OK"
        elif cmd == "exec":
            command = rest[-1]
            if command == "C:Echo OPFORGE-READY":
                stdout = "OPFORGE-READY"
            elif command == "ApolloControl CO":
                stdout = self.core
            else:
                name = command.split("/")[-1]
                self.executed.append(name)
                if self.timeout:
                    raise subprocess.TimeoutExpired(args, 30)
                stdout = "launch succeeded" if self.bad_receipt else "PASS " + name
        elif cmd == "put":
            self.remote[rest[1]] = Path(rest[0]).read_bytes()
        elif cmd == "get":
            data = self.remote[rest[0]]
            Path(rest[1]).write_bytes(data[:-1] if self.corrupt else data)
        return subprocess.CompletedProcess(args, 0, stdout, "")


class RunnerTests(unittest.TestCase):
    def execute(self, fake, expect_success):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for name in PROBES:
                (root / (name + ".hunk")).write_bytes(bytes.fromhex("000003f3") + name.encode())
            receipt = {"commands": [], "transfers": [], "passed": []}
            runner = Runner(["fake"], receipt, run=fake)
            if expect_success:
                runner.qualify(root, "RAM:mock", root / "evidence")
            else:
                with self.assertRaises(ProbeFailure):
                    runner.qualify(root, "RAM:mock", root / "evidence")
            return receipt

    def test_exact_receipts(self):
        fake = Fake()
        receipt = self.execute(fake, True)
        self.assertEqual(list(PROBES), receipt["passed"])
        self.assertEqual([8192] * 4, [transfer["bytes"] for transfer in receipt["transfers"][:4]])
        self.assertEqual(2, len({transfer["sha256"] for transfer in receipt["transfers"][:4]}))

    def test_wrong_core_stops_before_upload(self):
        fake = Fake(core="12991")
        self.execute(fake, False)
        self.assertFalse(fake.remote)

    def test_corruption_stops_before_execution(self):
        fake = Fake(corrupt=True)
        self.execute(fake, False)
        self.assertFalse(fake.executed)

    def test_swapped_valid_hunk_rejected_by_exact_manifest(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            candidate = "a" * 40
            hashes = {}
            for name in PROBES:
                data = bytes.fromhex("000003f3") + name.encode()
                path = root / (name + ".hunk")
                path.write_bytes(data)
                hashes[path.name] = sha256(data)
            manifest = root / "manifest.json"
            manifest.write_text(json.dumps({"candidate": candidate, "core": CORE, "os": OS, "probe_sha256": hashes}))
            self.assertEqual(sha256(manifest.read_bytes()), validate_manifest(manifest, root, candidate))
            (root / (PROBES[0] + ".hunk")).write_bytes((root / (PROBES[1] + ".hunk")).read_bytes())
            with self.assertRaises(ProbeFailure):
                validate_manifest(manifest, root, candidate)

    def test_preflight_only_does_not_execute_probes(self):
        fake = Fake()
        receipt = {"commands": [], "transfers": [], "passed": []}
        with tempfile.TemporaryDirectory() as directory:
            evidence = Path(directory) / "evidence"
            Runner(["fake"], receipt, run=fake).qualify(None, "RAM:mock", evidence, True)
            self.assertEqual(4, len(list(evidence.glob("*.get-*.bin"))))
        self.assertFalse(fake.executed)
        self.assertEqual(4, len(receipt["transfers"]))

    def test_launch_is_not_pass(self):
        fake = Fake(bad_receipt=True)
        receipt = self.execute(fake, False)
        self.assertEqual([PROBES[0]], fake.executed)
        self.assertEqual([], receipt["passed"])

    def test_timeout_is_not_pass(self):
        fake = Fake(timeout=True)
        receipt = self.execute(fake, False)
        self.assertEqual([PROBES[0]], fake.executed)
        self.assertEqual([], receipt["passed"])


if __name__ == "__main__":
    unittest.main()
