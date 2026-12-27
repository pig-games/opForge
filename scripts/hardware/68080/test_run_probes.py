"""Mocked CLI receipt and transport checks. These never access hardware."""
from pathlib import Path
import subprocess
import tempfile
import unittest

from run_probes import CORE, PROBES, ProbeFailure, Runner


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
                runner.qualify(root, "RAM:mock")
            else:
                with self.assertRaises(ProbeFailure):
                    runner.qualify(root, "RAM:mock")
            return receipt

    def test_exact_receipts(self):
        fake = Fake()
        receipt = self.execute(fake, True)
        self.assertEqual(list(PROBES), receipt["passed"])
        self.assertEqual(8192, receipt["transfers"][0]["bytes"])

    def test_wrong_core_stops_before_upload(self):
        fake = Fake(core="12990")
        self.execute(fake, False)
        self.assertFalse(fake.remote)

    def test_corruption_stops_before_execution(self):
        fake = Fake(corrupt=True)
        self.execute(fake, False)
        self.assertFalse(fake.executed)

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
