#!/usr/bin/env python3
"""Prepare and serially run five full FS-UAE cases from validated self-host exports.

Use --prepare-only to inspect the immutable cases. Execution uses an already
built asm test binary and the existing OPFORGE_FS_UAE_* environment unchanged.
Results and copied captures persist under --output, outside the build cache.
Incremental instrumented results keep separate instrumented_memory_phases and
capture_ownership_phases records. Their observed boundary masks are not a claim
of complete single-run capture coverage. process_case_result can regenerate a
case report from retained native evidence and its actual test process exit code.
The live Rust oracle honors the staged source's .output sections and filename,
as export validation does; it does not inject an additional CLI Hunk request.
"""
import argparse
import hashlib
import json
import os
import shutil
from pathlib import Path
import subprocess

import run_a6000_comparison as comparison
import run_a6000_selfhost as runner

TEST = "fs_uae_smoke::native_full_selfhost_comparison::native_full_selfhost_comparison_fs_uae"


REPRODUCIBILITY_ENV = (
    "OPFORGE_FS_UAE_SMOKE", "OPFORGE_FS_UAE_BIN", "OPFORGE_FS_UAE_ARGS",
    "OPFORGE_FS_UAE_CONFIG_TEMPLATE", "OPFORGE_FS_UAE_MEMORY_PROFILE",
    "OPFORGE_FS_UAE_GUEST_STACK_BYTES",
    "OPFORGE_FS_UAE_TIMEOUT_MS", "OPFORGE_FS_UAE_POST_START_TIMEOUT_MS", "OPFORGE_FS_UAE_POLL_MS",
    "OPFORGE_FS_UAE_START_FILE", "OPFORGE_FS_UAE_READY_FILE", "OPFORGE_FS_UAE_EXIT_CODE_FILE",
    "OPFORGE_FS_UAE_STDOUT_FILE", "OPFORGE_FS_UAE_STDERR_FILE",
    "OPFORGE_FS_UAE_CONSOLE_DEBUGGER", "OPFORGE_FS_UAE_CONSOLE_DEBUGGER_AUTOMATE",
    "OPFORGE_FS_UAE_CONSOLE_DEBUGGER_HARNESS",
)


def reproducibility_metadata(args):
    environment = {name: os.environ.get(name) for name in REPRODUCIBILITY_ENV}
    record = {"environment": environment, "unset_values": "use existing runner defaults"}
    template = environment["OPFORGE_FS_UAE_CONFIG_TEMPLATE"]
    if template:
        path = Path(template).resolve()
        data = path.read_bytes()
        settings = {}
        # Preserve only hardware settings; the full template is identified by its digest.
        keys = {"amiga_model", "cpu", "fpu", "mmu", "jit_compiler", "cpu_speed",
                "chip_memory", "fast_memory", "zorro_iii_memory", "slow_memory",
                "accuracy", "cycle_exact", "video_sync", "graphics_card", "graphics_memory"}
        for line in data.decode("utf-8", errors="replace").splitlines():
            key, separator, value = line.partition("=")
            if separator and key.strip() in keys:
                settings[key.strip()] = value.strip()
        record["config_template"] = {"path": str(path), "sha256": hashlib.sha256(data).hexdigest(),
                                     "bytes": len(data), "hardware_settings": settings}
    for name, value in (("fs_uae_binary", environment["OPFORGE_FS_UAE_BIN"] or "fs-uae"),
                        ("test_binary", getattr(args, "test_binary", None))):
        resolved = shutil.which(str(value)) if value else None
        if resolved and Path(resolved).is_file():
            path = Path(resolved).resolve()
            record[name] = {"path": str(path), "sha256": hashlib.sha256(path.read_bytes()).hexdigest()}
        else:
            record[name] = {"requested": str(value) if value else None, "resolved": None}
    source = Path(__file__).resolve().parents[2] / "crates/opforge-asm/src/fs_uae_smoke.rs"
    record["runner_source_sha256"] = hashlib.sha256(source.read_bytes()).hexdigest()
    record["existing_profile_zorro_iii_memory_kib"] = 65536
    return record


def prepare_cases(args):
    manifest, oracle, release_cases = comparison.load_comparison(
        args.baseline_bundle, args.candidate_bundle, args.baseline_source_root)
    memory_cases = comparison.load_memory_cases(
        args.baseline_bundle, args.candidate_bundle, args.baseline_memory_bundle,
        args.candidate_memory_bundle, release_cases[0][2]["workload_sha256"])
    candidate_manifest, candidate_files, candidate_oracle, candidate_digest = runner.load_bundle(args.candidate_bundle)
    if candidate_files["opforge"] != candidate_oracle:
        raise ValueError("Candidate self-host release image differs from its own oracle")
    cases = [(row[2]["comparison_role"] + "_release", manifest, row[0], oracle, row[1], row[2])
             for row in release_cases]
    cases.extend((role, own_manifest, files, own_oracle, digest, metadata)
                 for _, own_manifest, files, own_oracle, digest, role, metadata in memory_cases)
    cases.append(("candidate_selfhost", candidate_manifest, candidate_files, candidate_oracle,
                  candidate_digest, {"result_kind": "candidate_source_selfhost",
                                     "bootstrap_bundle": str(args.candidate_bundle)}))
    reproducibility = reproducibility_metadata(args)
    specifications = []
    args.output.mkdir(parents=True, exist_ok=False)
    for index, (role, own_manifest, files, own_oracle, digest, metadata) in enumerate(cases):
        directory = args.output / f"{index + 1}-{role}"
        directory.mkdir()
        needs_external = (own_manifest.get("bootstrap_package_storage") == "external"
                          or own_manifest.get("output_package_storage") == "external")
        runtime_assets = runner.SELF_HOST_EXTERNAL_ASSETS if needs_external else ()
        if any(path not in files for path in runtime_assets):
            raise ValueError("Full FS-UAE comparison requires its CPU archive and common dictionary")
        source_files = {name: data for name, data in files.items()
                        if name.startswith("src/") or name in runtime_assets}
        if "src/main.asm" not in source_files:
            raise ValueError("Full workload requires the mapped compact CLI entry")
        spec = {"schema": 1, "case_sha256": digest, "metadata": metadata,
                "bootstrap_defines": own_manifest.get("bootstrap_defines", []),
                "capture_mode": own_manifest.get("capture_mode", "disk"),
                "native_output_file": "build/opforge",
                "record_header_bytes": own_manifest.get("_validated_capture_record_header_bytes"),
                "telemetry_manifest": {key: own_manifest[key] for key in (
                    "bootstrap_defines", "bootstrap_package_storage", "embedded_packages",
                    "output_package_storage", "output_embedded_packages", "native_validation",
                    "native_protocol_completed", "native_assembler_exit_code",
                    "native_start_to_done_host_seconds") if key in own_manifest},
                "files": []}
        if own_manifest.get("command", "").removesuffix(" --capture-dir scratch") == "opforge src":
            spec["input_command"] = "src"
        if own_manifest.get("default_capture_directory") == "build/scratch":
            spec["default_capture"] = True
        for key, filename, data in (("image", "bootstrap.hunk", files["opforge"]),
                                    ("oracle", "exported-oracle.hunk", own_oracle)):
            (directory / filename).write_bytes(data)
            spec[key] = {"path": filename, "digest": runner.fnv(data)}
        for name, data in sorted(source_files.items()):
            relative = Path("inputs") / name
            destination = directory / relative
            destination.parent.mkdir(parents=True, exist_ok=True)
            destination.write_bytes(data)
            spec["files"].append({"guest_path": name, "path": relative.as_posix(), "digest": runner.fnv(data)})
        spec["staged_inputs_sha256"] = comparison.digest_parts([
            part for row in spec["files"] for part in
            (row["guest_path"].encode(), (directory / row["path"]).read_bytes())])
        path = directory / "case.json"
        path.write_text(json.dumps(spec, indent=2, sort_keys=True) + "\n")
        specifications.append(path)
    (args.output / "plan.json").write_text(json.dumps({"cases": [str(p) for p in specifications],
                                                       "test": TEST, "reproducibility": reproducibility}, indent=2) + "\n")
    return specifications


def execute_cases(args, specifications):
    records = []
    for path in specifications:
        environment = dict(os.environ, OPFORGE_FULL_COMPARISON_CASE=str(path))
        print(f"Running {path.parent.name}", flush=True)
        with (path.parent / "test.log").open("w") as log:
            process = subprocess.run([str(args.test_binary), TEST, "--exact", "--ignored",
                                      "--nocapture", "--test-threads=1"],
                                     env=environment, stdout=log, stderr=subprocess.STDOUT)
        result = process_case_result(path, process.returncode)
        records.append({"case": path.parent.name, "result": result})
        (args.output / "results.json").write_text(json.dumps(records, indent=2, sort_keys=True) + "\n")
        print(f"{path.parent.name}: {'passed' if result['success'] else 'failed'}", flush=True)
    return all(row["result"]["success"] for row in records)


def add_incremental_telemetry(result, root, manifest, *, record_header_bytes=None):
    """Validate separate phase receipts; capture boundaries describe each phase.

    Private-module builds may acquire capture data before the final acquisition
    observation, including on a cold build. The decoder still validates every
    emitted row and observed boundary, without requiring the single-run mask 7.
    Fresh completion and exact artifact parity remain the native harness's proof.
    """
    defines = manifest.get("bootstrap_defines", [])
    phases = ["cold", "warm"]
    if result.get("changed_source") is not None:
        phases.insert(1, "changed")
    result.update({
        "measurement_mode": "instrumented", "measurement_scope": "incremental phases",
        "bootstrap_defines": defines,
        "bootstrap_package_storage": manifest.get("bootstrap_package_storage", "external"),
        "embedded_packages": manifest.get("embedded_packages", []),
        "output_package_storage": manifest.get("output_package_storage", "external"),
        "output_embedded_packages": manifest.get("output_embedded_packages", []),
        "bundle_prior_native_validation": runner.native_validation_status(manifest),
        "assembly_success": result["success"],
        "instrumented_memory_phases": {}, "capture_ownership_phases": {},
        "capture_store_phases": {}, "ordered_records_phases": {}, "record_growth_phases": {},
    })
    diagnostics = []
    if (result.get("guest_protocol_completed") is not True
            or result.get("exact_rust_match") is not True
            or result.get("cache_reuse_verified") is not True
            or result.get("assembler_exit_code") != 0):
        diagnostics.append("missing successful native incremental completion/parity proof")
    for phase in phases:
        try:
            if result.get(f"{phase}_assembler_exit_code") != 0:
                raise ValueError("missing successful phase exit")
            memory = runner.decode_memory_telemetry((root / f"{phase}.memory.bin").read_bytes())
            result["instrumented_memory_phases"][phase] = memory
            errors = memory["diagnostics"]
            if memory["allocation_failure_count"]:
                errors.append("allocation failures recorded")
            preparation = memory["instrumented_preparation_seconds"]
            assembly = memory["instrumented_assembly_seconds"]
            if preparation is None or assembly is None:
                errors.append("missing or invalid phase clocks")
            stages = memory["preparation_stage_seconds"]
            if preparation is not None and stages is not None and abs(stages - preparation) > 0.040001:
                errors.append("exclusive stage clocks disagree with preparation by more than 40 ms")
            summary = result.get(f"{phase}_memory")
            keys = ("live_owned_bytes", "peak_owned_bytes", "total_allocated_bytes", "total_freed_bytes",
                    "runtime_prefix_bytes", "packed_source_bytes", "source_bytes_read", "eclock_hz")
            if not isinstance(summary, dict) or any(summary.get(key) != memory[key] for key in keys):
                errors.append("phase MEMD differs from native memory summary")
            if "OPFORGE_CAPTURE_TELEMETRY" in defines:
                if record_header_bytes is None:
                    raise ValueError("capture telemetry requires validated bundled capture source")
                stdout = (root / f"{phase}.stdout").read_text()
                capture = runner.decode_capture_telemetry(
                    stdout, record_header_bytes=record_header_bytes)["capture_summary"]
                if capture is None:
                    raise ValueError("missing capture ownership summary")
                result["capture_ownership_phases"][phase] = capture
                result["capture_store_phases"][phase] = runner.decode_capture_store_telemetry(stdout)
                result["ordered_records_phases"][phase] = runner.decode_ordered_record_telemetry(stdout)
                result["record_growth_phases"][phase] = runner.decode_record_growth_telemetry(stdout)
            if "OPFORGE_GROWTH_TELEMETRY" in defines:
                growth = runner.decode_growth_telemetry(
                    (root / f"{phase}.stdout").read_text(),
                    terminal_complete=result["assembly_success"], memory=memory)
                result.setdefault("growth_summary_phases", {})[phase] = growth
            if "OPFORGE_HOTSPOT_TELEMETRY" in defines:
                _, config = runner.hotspot_configuration(defines)
                hotspot = runner.decode_hotspot_telemetry(
                    (root / f"{phase}.stdout").read_text(),
                    terminal_complete=result["assembly_success"])["hotspot_summary"]
                if hotspot is None:
                    raise ValueError("missing hotspot summary")
                if hotspot["eclock_hz"] != memory["eclock_hz"]:
                    raise ValueError("hotspot E-clock frequency differs from MEMD")
                if any(hotspot[key] != config[key] for key in config):
                    raise ValueError("hotspot sampling configuration differs from bundle manifest")
                result.setdefault("hotspot_summary_phases", {})[phase] = hotspot
            diagnostics.extend(f"{phase}: {error}" for error in errors)
        except (OSError, ValueError) as error:
            diagnostics.append(f"{phase}: {error}")
    result.update({"telemetry_completed": not diagnostics,
                   "telemetry_diagnostics": diagnostics,
                   "success": result["success"] and not diagnostics})
    if "linked_static_reserved_bytes" in result:
        result["linked_static_plus_peak_owned_bytes_by_phase"] = {
            phase: result["linked_static_reserved_bytes"] + memory["peak_owned_bytes"]
            for phase, memory in result["instrumented_memory_phases"].items()}


def process_case_result(path, test_exit_code):
    """Write reporting from retained raw native evidence without rerunning FS-UAE.

    The caller must supply the actual test process exit code. This never edits
    native-result.json and cannot turn failed native/test evidence into success.
    """
    path = Path(path)
    spec = json.loads(path.read_text())
    result_path = path.parent / "result/native-result.json"
    if result_path.is_file():
        result = json.loads(result_path.read_text())
        result["success"] = result["success"] and test_exit_code == 0
        if spec["bootstrap_defines"]:
            manifest = dict(spec["telemetry_manifest"])
            # Preserve the storage mode selected by the native case.
            manifest["capture_mode"] = result.get(
                "capture_mode", spec.get("capture_mode", manifest.get("capture_mode", "resident")))
            if result.get("incremental") is True:
                result["capture_mode"] = manifest["capture_mode"]
                add_incremental_telemetry(result, result_path.parent, manifest,
                                          record_header_bytes=spec["record_header_bytes"])
            else:
                runner.add_telemetry(result, result_path.parent, manifest,
                                     record_header_bytes=spec["record_header_bytes"])
                memory = result.get("instrumented_memory")
                if memory:
                    result["linked_static_plus_peak_owned_bytes"] = (
                        result["linked_static_reserved_bytes"] + memory["peak_owned_bytes"])
    else:
        result = {"success": False, "error": "Native result unavailable; inspect test.log and failure.txt"}
    result["test_exit_code"] = test_exit_code
    result["case_json_sha256"] = hashlib.sha256(path.read_bytes()).hexdigest()
    (path.parent / "result.json").write_text(json.dumps(result, indent=2, sort_keys=True) + "\n")
    return result


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("baseline-bundle", "candidate-bundle", "baseline-source-root",
                 "baseline-memory-bundle", "candidate-memory-bundle", "output"):
        parser.add_argument("--" + name, type=Path, required=True)
    parser.add_argument("--test-binary", type=Path)
    parser.add_argument("--prepare-only", action="store_true")
    args = parser.parse_args()
    for name, value in vars(args).items():
        if isinstance(value, Path):
            setattr(args, name, value.resolve())
    if not args.prepare_only and args.test_binary is None:
        parser.error("execution requires --test-binary")
    if args.output == Path.cwd() / "target" or Path.cwd() / "target" in args.output.parents:
        parser.error("durable output must be outside target")
    specifications = prepare_cases(args)
    print(f"Prepared five full cases: {args.output / 'plan.json'}", flush=True)
    return 0 if args.prepare_only or execute_cases(args, specifications) else 1


if __name__ == "__main__":
    raise SystemExit(main())
