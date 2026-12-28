#!/usr/bin/env python3
"""Opt-in real hardware probes. No automatic reboot, retry, or cleanup."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import subprocess
import tempfile
import uuid

CORE = "12991"
IMAGE = "UNICORN_r12991_serial_rom9917_exp4825_s9.jic"
OS = "9.9.17b1"
PROBES = (
    "fp_transfer_roundtrip", "fp_mul_high", "fp_storem_wrap",
    "vector_storem_wrap", "data_stm_wrap", "move2_banked",
    "long_arithmetic_single", "long_arithmetic_pairs",
    "texture_banked", "clear_blocks", "mac_accumulators",
    "vmove_masks", "vector_pair_lanes", "fp_data_banks", "fp_pc_base",
)


def sha256(data):
    return hashlib.sha256(data).hexdigest()


class ProbeFailure(RuntimeError):
    pass


class Runner:
    def __init__(self, base, receipt, timeout=30, run=subprocess.run):
        self.base = base
        self.receipt = receipt
        self.timeout = timeout
        self.run = run

    def command(self, *args):
        try:
            result = self.run(
                [*self.base, *args], capture_output=True, text=True,
                stdin=subprocess.DEVNULL, timeout=self.timeout, check=False,
            )
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.receipt["commands"].append({"args": args, "error": str(exc)})
            raise ProbeFailure("Incomplete command: " + " ".join(args)) from exc
        self.receipt["commands"].append({
            "args": args, "rc": result.returncode,
            "stdout": result.stdout, "stderr": result.stderr,
        })
        if result.returncode != 0 or result.stderr.strip():
            raise ProbeFailure("Failed or incomplete command: " + " ".join(args))
        return result.stdout.strip()

    def exec(self, command):
        return self.command("exec", "--timeout", str(max(1, self.timeout - 5)), "--", command)

    def transfer(self, source, remote, destination):
        data = source.read_bytes()
        self.command("put", str(source), remote)
        self.command("get", remote, str(destination))
        if not destination.is_file() or destination.read_bytes() != data:
            raise ProbeFailure("Transfer byte comparison failed: " + remote)
        self.receipt["transfers"].append({
            "remote": remote, "bytes": len(data), "sha256": sha256(data),
        })

    def qualify(self, binaries, scratch):
        if self.command("ping") != "OK" or self.exec("C:Echo OPFORGE-READY") != "OPFORGE-READY":
            raise ProbeFailure("Short transport handshake failed")
        if self.exec("ApolloControl CO") != CORE:
            raise ProbeFailure("Unexpected core; no probe uploaded or executed")
        self.receipt["sysinfo"] = self.command("sysinfo")
        self.command("mkdir", scratch)
        with tempfile.TemporaryDirectory(prefix="opforge-68080-") as directory:
            local = Path(directory)
            control = local / "control.bin"
            control.write_bytes(bytes((index * 37 + (index >> 8)) & 255 for index in range(8192)))
            self.transfer(control, scratch + "/control.bin", local / "control.readback")
            for name in PROBES:
                # A second core check limits the chance of testing after a reset.
                if self.exec("ApolloControl CO") != CORE:
                    raise ProbeFailure("Core changed before " + name)
                source = binaries / (name + ".hunk")
                remote = scratch + "/" + name
                self.transfer(source, remote, local / (name + ".readback"))
                self.command("chmod", remote, "00000000")
                output = self.exec(remote)
                if output != "PASS " + name:
                    raise ProbeFailure("Missing exact guest PASS receipt: " + name)
                self.receipt["passed"].append(name)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--amigactl", default="amigactl")
    parser.add_argument("--host", required=True)
    parser.add_argument("--port", type=int)
    parser.add_argument("--image", required=True, help="Operator-confirmed installed core image filename")
    parser.add_argument("--os", required=True, help="Operator-confirmed ApolloOS release")
    parser.add_argument("--candidate", required=True, help="Full assembler commit SHA")
    parser.add_argument("--binary-dir", type=Path, required=True)
    parser.add_argument("--receipt", type=Path, required=True, help="New JSON receipt path")
    parser.add_argument("--timeout", type=int, default=30)
    args = parser.parse_args()
    if args.image != IMAGE or args.os != OS:
        parser.error("Exact core image and ApolloOS release must be confirmed by operator")
    if not re.fullmatch(r"[0-9a-f]{40}", args.candidate):
        parser.error("--candidate must be a full Git SHA")
    if args.timeout < 10:
        parser.error("--timeout must be at least 10 seconds")
    for name in PROBES:
        path = args.binary_dir / (name + ".hunk")
        if not path.is_file() or path.read_bytes()[:4] != bytes.fromhex("000003f3"):
            parser.error("Missing or invalid Hunk executable: " + str(path))
    prefix = [args.amigactl, "--host", args.host]
    if args.port is not None:
        prefix += ["--port", str(args.port)]
    scratch = "RAM:opforge68080-" + uuid.uuid4().hex[:12]
    receipt = {
        "candidate": args.candidate, "operator_image": args.image,
        "operator_os": args.os, "expected_live_core": CORE,
        "scratch": scratch, "commands": [], "transfers": [], "passed": [],
        "status": "incomplete",
    }
    # Exclusive creation before any real hardware action prevents accidentally
    # overwriting an existing receipt. A failure leaves scratch data available.
    try:
        with args.receipt.open("x", encoding="utf-8") as file:
            try:
                Runner(prefix, receipt, args.timeout).qualify(args.binary_dir, scratch)
                receipt["status"] = "passed"
            except ProbeFailure as exc:
                receipt["error"] = str(exc)
            finally:
                json.dump(receipt, file, indent=2)
                file.write("\n")
    except FileExistsError:
        parser.error("Receipt already exists")
    print(f"{receipt['status']}: {len(receipt['passed'])}/{len(PROBES)}; {args.receipt}")
    return 0 if receipt["status"] == "passed" else 1


if __name__ == "__main__":
    raise SystemExit(main())
