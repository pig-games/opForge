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

CORE = "13018"
OS = "9.9.19"
PROBES = (
    "fp_transfer_roundtrip", "fp_mul_high", "fp_storem_wrap",
    "vector_storem_wrap", "data_stm_wrap", "move2_banked",
    "long_arithmetic_single", "long_arithmetic_pairs",
    "texture_banked", "clear_blocks", "mac_accumulators",
    "vmove_masks", "vector_pair_lanes", "fp_data_banks", "fp_pc_base", "upper_address_ea",
)


def sha256(data):
    return hashlib.sha256(data).hexdigest()


class ProbeFailure(RuntimeError):
    pass


def validate_manifest(path, binaries, candidate):
    try:
        raw = path.read_bytes()
        manifest = json.loads(raw)
        if manifest.get("candidate") != candidate or str(manifest.get("core")) != CORE or manifest.get("os") != OS:
            raise ProbeFailure("Manifest candidate/core/OS does not match the requested qualification")
        probes = manifest.get("probe_sha256")
        if not isinstance(probes, dict) or set(probes) != {name + ".hunk" for name in PROBES}:
            raise ProbeFailure("Manifest does not describe exactly the required probes")
        for name, expected in probes.items():
            data = (binaries / name).read_bytes()
            if data[:4] != bytes.fromhex("000003f3") or sha256(data) != expected:
                raise ProbeFailure("Local Hunk does not match the candidate manifest: " + name)
        return sha256(raw)
    except (OSError, ValueError, AttributeError) as exc:
        raise ProbeFailure("Invalid or unreadable qualification manifest") from exc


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

    def preflight(self, scratch, evidence):
        if not scratch.startswith("RAM:"):
            raise ProbeFailure("Integrity preflight must use RAM:")
        if self.command("ping") != "OK" or self.exec("C:Echo OPFORGE-READY") != "OPFORGE-READY":
            raise ProbeFailure("Short transport handshake failed")
        if self.exec("ApolloControl CO") != CORE:
            raise ProbeFailure("Unexpected core; no probe uploaded or executed")
        self.receipt["sysinfo"] = self.command("sysinfo")
        self.command("mkdir", scratch)
        evidence.mkdir(exist_ok=False)
        # Two independent deterministic RAM transfers, two GETs per upload.
        # Retain exact readbacks and their hashes even on failure; no disk I/O
        # on the guest, no reboot and no automatic repeat of a failed check.
        for pattern in range(2):
            name = f"control-{pattern}.bin"
            data = bytes((index * (37 + pattern * 10) + (index >> 8) + pattern * 91) & 255 for index in range(8192))
            source = evidence / name
            source.write_bytes(data)
            remote = scratch + "/" + name
            self.command("put", str(source), remote)
            for attempt in range(2):
                destination = evidence / f"control-{pattern}.get-{attempt}.bin"
                self.command("get", remote, str(destination))
                readback = destination.read_bytes() if destination.is_file() else b""
                self.receipt["transfers"].append({
                    "remote": remote, "readback": str(destination), "bytes": len(readback),
                    "sha256": sha256(readback), "expected_sha256": sha256(data),
                })
                if readback != data:
                    raise ProbeFailure("RAM transfer byte comparison failed: " + remote)

    def qualify(self, binaries, scratch, evidence, preflight_only=False):
        self.preflight(scratch, evidence)
        if preflight_only:
            return
        with tempfile.TemporaryDirectory(prefix="opforge-68080-") as directory:
            local = Path(directory)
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
    parser.add_argument("--binary-dir", type=Path)
    parser.add_argument("--manifest", type=Path, help="Exact candidate qualification manifest, required for probe execution")
    parser.add_argument("--preflight-only", action="store_true", help="Verify only RAM transport and live core, do not upload or execute probes")
    parser.add_argument("--receipt", type=Path, required=True, help="New JSON receipt path")
    parser.add_argument("--timeout", type=int, default=30)
    args = parser.parse_args()
    if not re.search(r"(?<!\d)13018(?!\d)", args.image) or args.os != OS:
        parser.error("Operator-confirmed Core 13018 image and ApolloOS 9.9.19 required")
    if not args.preflight_only and (args.binary_dir is None or args.manifest is None):
        parser.error("--binary-dir and --manifest are required for hardware probes")
    if not re.fullmatch(r"[0-9a-f]{40}", args.candidate):
        parser.error("--candidate must be a full Git SHA")
    if args.timeout < 10:
        parser.error("--timeout must be at least 10 seconds")
    manifest_digest = None
    if not args.preflight_only:
        try:
            manifest_digest = validate_manifest(args.manifest, args.binary_dir, args.candidate)
        except ProbeFailure as exc:
            parser.error(str(exc))
    prefix = [args.amigactl, "--host", args.host]
    if args.port is not None:
        prefix += ["--port", str(args.port)]
    scratch = "RAM:opforge68080-" + uuid.uuid4().hex[:12]
    receipt = {
        "candidate": args.candidate, "operator_image": args.image,
        "operator_os": args.os, "expected_live_core": CORE,
        "scratch": scratch, "commands": [], "transfers": [], "passed": [],
        "preflight_only": args.preflight_only, "manifest_sha256": manifest_digest,
        "status": "incomplete",
    }
    # Exclusive creation before any real hardware action prevents accidentally
    # overwriting an existing receipt. A failure leaves scratch data available.
    try:
        with args.receipt.open("x", encoding="utf-8") as file:
            try:
                evidence = args.receipt.with_name(args.receipt.name + ".readbacks")
                Runner(prefix, receipt, args.timeout).qualify(args.binary_dir, scratch, evidence, args.preflight_only)
                receipt["status"] = "preflight-passed" if args.preflight_only else "passed"
            except (ProbeFailure, OSError) as exc:
                receipt["error"] = str(exc)
            finally:
                json.dump(receipt, file, indent=2)
                file.write("\n")
    except FileExistsError:
        parser.error("Receipt already exists")
    print(f"{receipt['status']}: {len(receipt['passed'])}/{len(PROBES)}; {args.receipt}")
    return 0 if receipt["status"] in ("passed", "preflight-passed") else 1


if __name__ == "__main__":
    raise SystemExit(main())
