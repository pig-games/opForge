import argparse
import contextlib
import io
import importlib.util
import json
from pathlib import Path
import shutil
import tempfile
import unittest
import struct
import sys
from unittest import mock

sys.path.insert(0, str(Path(__file__).parents[1]))

SPEC = importlib.util.spec_from_file_location(
    "a6000_selfhost", Path(__file__).parents[1] / "run_a6000_selfhost.py"
)
runner = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(runner)
LEGACY_INSTRUMENTATION_DEFINES = runner.INSTRUMENTATION_DEFINES - {
    "OPFORGE_HOTSPOT_TELEMETRY", "OPFORGE_GROWTH_TELEMETRY",
}
from test_hotspot_telemetry import profile_rows, profile_text


class HardwareCompletionTests(unittest.TestCase):
    def test_host_discovery_accepts_named_ipv4_and_ignores_banner(self):
        output = "ApolloExplorer Hosts found:\n\u00a0 V4-A6000 (UniCorn) 192.168.2.4\n"
        with mock.patch.object(runner.subprocess, "run", return_value=mock.Mock(stdout=output)) as run:
            self.assertEqual(runner.resolve_host(None, "/usr/bin/ash"),
                             ("V4-A6000 (UniCorn)", "192.168.2.4"))
        run.assert_called_once_with(["/usr/bin/ash", "-l"], check=True,
                                    capture_output=True, text=True, timeout=30)

    def test_host_discovery_rejects_missing_or_ambiguous_hosts_with_override_guidance(self):
        for output, message in (
            ("ApolloExplorer Hosts found:\n", "No A6000 hosts"),
            ("First 192.168.2.4\nSecond 192.168.2.5\n", "Ambiguous A6000 hosts"),
        ):
            with self.subTest(output=output), self.assertRaisesRegex(ValueError, message) as caught:
                runner.parse_host_discovery(output)
            self.assertIn("--host", str(caught.exception))

    def test_host_discovery_deduplicates_aliases_for_same_ipv4(self):
        output = "First Name 192.168.2.4\nAlias (Room 2) 192.168.2.4\n"
        self.assertEqual(runner.parse_host_discovery(output), ("First Name", "192.168.2.4"))

    def test_host_discovery_rejects_invalid_ipv4(self):
        with self.assertRaisesRegex(ValueError, "Invalid IPv4"):
            runner.parse_host_discovery("V4-A6000 (UniCorn) 192.168.2.999\n")

    def test_explicit_host_bypasses_discovery_and_is_validated(self):
        with mock.patch.object(runner.subprocess, "run", side_effect=AssertionError("discovery ran")):
            self.assertEqual(runner.resolve_host("192.168.2.4", "/usr/bin/ash"),
                             ("192.168.2.4", "192.168.2.4"))
            self.assertEqual(runner.resolve_host("a6000.local", "/usr/bin/ash"),
                             ("a6000.local", "a6000.local"))
        self.assertFalse(runner.valid_host("192.168.2.999"))

    def test_dry_run_does_not_look_up_tools_or_discover_host(self):
        with tempfile.TemporaryDirectory() as directory:
            bundle = Path(directory) / "bundle"
            bundle.mkdir()
            self.bundle(bundle, False)
            manifest, files, oracle, case_digest = runner.load_bundle(bundle)
            manifest["over_classic_limit_components"] = []
            args = argparse.Namespace(dry_run=True, host=None, volume="Development")
            with (mock.patch.object(runner.shutil, "which", side_effect=AssertionError("tool lookup ran")),
                  mock.patch.object(runner.subprocess, "run", side_effect=AssertionError("network ran"))):
                result, _ = runner.run_case(args, bundle, manifest, files, oracle, case_digest)
            self.assertIsNone(result)
            self.assertIsNone(args.host)

    def test_copy_only_transfers_verifies_and_stops_before_execution_callback(self):
        cases = [(False, corruption) for corruption in (
            None, "src/main.asm", runner.SELF_HOST_ARCHIVE,
            "opforge", "run-selfhost", "build/opforge")] + [(True, None)]
        for default_capture, corruption in cases:
            with self.subTest(default_capture=default_capture, corruption=corruption), tempfile.TemporaryDirectory() as directory:
                bundle = Path(directory) / "bundle"
                bundle.mkdir()
                self.external_source_directed_bundle(bundle, shorthand=True)
                if default_capture:
                    manifest = json.loads((bundle / "manifest.json").read_text())
                    manifest.update(command="opforge src", default_capture_directory="build/scratch")
                    (bundle / "manifest.json").write_text(json.dumps(manifest))
                    (bundle / "command.txt").write_text(manifest["command"])
                manifest, files, oracle, digest = runner.load_bundle(bundle)
                manifest["over_classic_limit_components"] = []
                args = argparse.Namespace(dry_run=False, copy_only=True, host="a6000.local",
                                          volume="Development", timeout=3600)
                commands = []
                uploaded = []

                def transport(command, **kwargs):
                    commands.append(command)
                    if command[0] == "acp" and Path(command[2]).is_absolute():
                        uploaded.append(Path(command[2]))
                    elif command[0] == "acp":
                        destination = Path(command[3]) / uploaded[0].name
                        shutil.copytree(uploaded[0], destination)
                        if corruption:
                            path = destination / corruption
                            path.parent.mkdir(parents=True, exist_ok=True)
                            path.write_bytes(b"changed")

                with (mock.patch.object(runner.shutil, "which", side_effect=lambda name: name),
                      mock.patch.object(runner.subprocess, "run", side_effect=transport),
                      mock.patch.object(runner, "verify_files", wraps=runner.verify_files) as verified,
                      mock.patch.object(runner, "verify_fresh_directory", wraps=runner.verify_fresh_directory) as fresh,
                      mock.patch.object(runner, "inspect_result", side_effect=AssertionError("inspection ran")),
                      mock.patch.object(runner, "add_telemetry", side_effect=AssertionError("telemetry ran")),
                      contextlib.redirect_stdout(io.StringIO()) as output):
                    callback = mock.Mock(side_effect=AssertionError("execution callback ran"))
                    if corruption:
                        with self.assertRaisesRegex(ValueError, "Pre-run transfer verification failed"):
                            runner.run_case(args, bundle, manifest, files, oracle, digest,
                                            before_execute=callback)
                    else:
                        result, local = runner.run_case(args, bundle, manifest, files, oracle, digest,
                                                        before_execute=callback)
                        self.assertIsNone(result)
                        self.assertFalse((local / "result.json").exists())
                        self.assertEqual(verified.call_count, 2)
                        fresh.assert_called_once()
                        text = output.getvalue()
                        self.assertIn("Copy verified; assembly has not been started", text)
                        capture_setup = "" if default_capture else "MakeDir scratch\n"
                        self.assertIn(f"CD Development:{uploaded[0].name}\nStack 65536\nProtect opforge +e\n"
                                      f"{capture_setup}{manifest['command']}", text)
                        if default_capture:
                            self.assertNotIn("MakeDir scratch", text)
                        self.assertIn("Execute run-selfhost", text)
                    callback.assert_not_called()
                self.assertEqual(len(commands), 3)
                self.assertEqual(commands[0], ["ash", "a6000.local", "Info Development:"])
                self.assertEqual(commands[1][:2], ["acp", "-r"])
                self.assertEqual(commands[2][:2], ["acp", "-r"])
                self.assertFalse(any(any("Execute " in part for part in command) for command in commands))

    def test_copy_only_cli_flag_reaches_transport_and_excludes_dry_run(self):
        manifest = {"command": "opforge src"}
        with (mock.patch.object(runner, "load_bundle", return_value=(manifest, {}, b"oracle", "digest")),
              mock.patch.object(runner, "run_case", return_value=(None, Path("/tmp"))) as run):
            self.assertEqual(runner.main(["--bundle", "/tmp/bundle", "--copy-only"]), 0)
            self.assertTrue(run.call_args.args[0].copy_only)
            self.assertFalse(run.call_args.args[0].dry_run)
            with contextlib.redirect_stderr(io.StringIO()), self.assertRaises(SystemExit):
                runner.main(["--copy-only", "--dry-run"])
            self.assertEqual(run.call_count, 1)

    def test_growth_requires_its_own_instrumented_bundle(self):
        required = ["OPFORGE_DEBUG_CONTRACTS", "OPFORGE_MEMORY_TELEMETRY",
                    "OPFORGE_MEMORY_TELEMETRY_LOCAL_EXPORT", "OPFORGE_GROWTH_TELEMETRY"]
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.bundle(root, True)
            path = root / "manifest.json"
            manifest = json.loads(path.read_text())
            manifest["bootstrap_defines"] = required
            path.write_text(json.dumps(manifest))
            runner.load_bundle(root)
            for extra in ("OPFORGE_HOTSPOT_TELEMETRY", "OPFORGE_BINDING_DETAIL_TELEMETRY"):
                manifest["bootstrap_defines"] = [*required, extra]
                path.write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, "isolated memory profile"):
                    runner.load_bundle(root)

    def test_hotspot_numeric_parameters_are_narrow_and_require_gate(self):
        flag = "OPFORGE_HOTSPOT_TELEMETRY"
        for period in (64, 128, 256):
            flags, config = runner.hotspot_configuration(
                [flag, f"OPFORGE_HOTSPOT_SAMPLE_PERIOD={period}", "OPFORGE_HOTSPOT_PHASE_SEED=255"])
            self.assertEqual(flags, {flag})
            self.assertEqual(config, {"sampling_period": period, "phase_seed": 255})
        self.assertEqual(runner.hotspot_configuration([flag])[1],
                         {"sampling_period": 128, "phase_seed": 0})
        bad = ["OPFORGE_HOTSPOT_SAMPLE_PERIOD=32", "OPFORGE_HOTSPOT_SAMPLE_PERIOD",
               "OPFORGE_HOTSPOT_SAMPLE_PERIOD=064", "OPFORGE_HOTSPOT_SAMPLE_PERIOD=64=128",
               "OPFORGE_HOTSPOT_PHASE_SEED=-1", "OPFORGE_HOTSPOT_PHASE_SEED=256",
               "OPFORGE_HOTSPOT_PHASE_SEED=0x1"]
        for define in bad:
            with self.subTest(define=define), self.assertRaises(ValueError):
                runner.hotspot_configuration([flag, define])
        with self.assertRaisesRegex(ValueError, "require OPFORGE_HOTSPOT"):
            runner.hotspot_configuration(["OPFORGE_HOTSPOT_PHASE_SEED=1"])
        with self.assertRaisesRegex(ValueError, "duplicate"):
            runner.hotspot_configuration([flag, "OPFORGE_HOTSPOT_PHASE_SEED=1",
                                          "OPFORGE_HOTSPOT_PHASE_SEED=2"])

    def test_hotspot_bundle_requires_report_and_excludes_dense_flags(self):
        base = {"OPFORGE_DEBUG_CONTRACTS", "OPFORGE_MEMORY_TELEMETRY",
                "OPFORGE_MEMORY_TELEMETRY_LOCAL_EXPORT", "OPFORGE_PREPARATION_PROGRESS",
                "OPFORGE_HOTSPOT_TELEMETRY"}
        for removed in (None, "OPFORGE_PREPARATION_PROGRESS", "OPFORGE_DEBUG_CONTRACTS",
                        "OPFORGE_MEMORY_TELEMETRY", "OPFORGE_MEMORY_TELEMETRY_LOCAL_EXPORT"):
            with self.subTest(removed=removed), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.bundle(root, True)
                manifest = json.loads((root / "manifest.json").read_text())
                manifest["bootstrap_defines"] = sorted(base - ({removed} if removed else set()))
                (root / "manifest.json").write_text(json.dumps(manifest))
                if removed:
                    with self.assertRaises(ValueError):
                        runner.load_bundle(root)
                else:
                    runner.load_bundle(root)
                    for define in ("OPFORGE_HOTSPOT_SAMPLE_PERIOD=64", "OPFORGE_HOTSPOT_PHASE_SEED=255"):
                        manifest["bootstrap_defines"] = sorted(base | {define})
                        (root / "manifest.json").write_text(json.dumps(manifest))
                        runner.load_bundle(root)
                    manifest["bootstrap_defines"] = sorted(base | {"OPFORGE_UNRELATED=64"})
                    (root / "manifest.json").write_text(json.dumps(manifest))
                    with self.assertRaisesRegex(ValueError, "Unsupported bootstrap"):
                        runner.load_bundle(root)
                    for flag in runner.DENSE_TELEMETRY_DEFINES:
                        manifest["bootstrap_defines"] = sorted(base | {flag})
                        (root / "manifest.json").write_text(json.dumps(manifest))
                        with self.assertRaisesRegex(ValueError, "zero dense"):
                            runner.load_bundle(root)

    def test_hotspot_summary_required_and_clock_matches_memory(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            words = [0] * 570
            words[0], words[28] = 0x4D454D44, 1000
            words[19:28] = [0, 1, 0, 0, 1, 50, 0, 1, 100]
            # MEMD stage tick pairs start at word 30. One second at 1 kHz
            # matches the one-second preparation DateStamp interval above.
            words[30:32] = [0, 1000]
            (root / "memory.bin").write_bytes(struct.pack(">570I", *words))
            manifest = {"bootstrap_defines": ["OPFORGE_HOTSPOT_TELEMETRY"]}
            for text, expected in ((None, False), ("no profile", False),
                                   (profile_text(profile_rows(period=128, frequency=2000)), False),
                                   (profile_text(profile_rows(period=64)), False),
                                   (profile_text(profile_rows(period=128, seed=1)), False),
                                   (profile_text(profile_rows(period=128)), True)):
                if text is not None:
                    (root / "assembly.stdout").write_text(text)
                for assembly_success in (True, False):
                    result = {"success": assembly_success}
                    runner.add_telemetry(result, root, manifest)
                    self.assertEqual(result["assembly_success"], assembly_success)
                    self.assertEqual(result["telemetry_completed"], expected)
                    self.assertEqual(result["success"], expected and assembly_success)
                    self.assertEqual(result["hotspot_summary"] is not None, expected)
            manifest["bootstrap_defines"] += ["OPFORGE_HOTSPOT_SAMPLE_PERIOD=64",
                                               "OPFORGE_HOTSPOT_PHASE_SEED=255"]
            (root / "assembly.stdout").write_text(profile_text(profile_rows(period=64, seed=255)))
            result = {"success": True}
            runner.add_telemetry(result, root, manifest)
            self.assertTrue(result["success"])

    def test_native_validation_status_distinguishes_candidate_failure_and_qualification(self):
        self.assertEqual(
            runner.native_validation_status({}),
            "Host-validated candidate; no native qualification.",
        )
        self.assertEqual(
            runner.native_validation_status({"native_validation": "not_run"}),
            "Host-validated candidate; no native qualification.",
        )
        self.assertEqual(
            runner.native_validation_status({"native_validation": "fresh_fs_uae_failure_capture"}),
            "Native failed candidate (fresh FS-UAE capture).",
        )
        qualified = {
            "native_validation": "fresh_fs_uae_exact_hunk",
            "native_protocol_completed": True,
            "native_assembler_exit_code": 0,
            "native_start_to_done_host_seconds": 3512.2,
        }
        status = runner.native_validation_status(qualified)
        self.assertIn("this exact bundle", status)
        self.assertIn("physical A6000 validation pending", status)

    def test_load_bundle_rejects_inconsistent_or_unknown_native_validation(self):
        bad_claims = [
            {"native_validation": "unknown"},
            {"native_validation": "fresh_fs_uae_exact_hunk", "native_protocol_completed": False,
             "native_assembler_exit_code": 0, "native_start_to_done_host_seconds": 1},
            {"native_validation": "fresh_fs_uae_exact_hunk", "native_protocol_completed": True,
             "native_assembler_exit_code": True, "native_start_to_done_host_seconds": 1},
            {"native_validation": "fresh_fs_uae_exact_hunk", "native_protocol_completed": True,
             "native_assembler_exit_code": 1, "native_start_to_done_host_seconds": 1},
            {"native_validation": "fresh_fs_uae_exact_hunk", "native_protocol_completed": True,
             "native_assembler_exit_code": 0, "native_start_to_done_host_seconds": -1},
            {"native_validation": "fresh_fs_uae_exact_hunk", "native_protocol_completed": True,
             "native_assembler_exit_code": 0, "native_start_to_done_host_seconds": float("inf")},
        ]
        for claim in bad_claims:
            with self.subTest(claim=claim), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.bundle(root, False)
                manifest = json.loads((root / "manifest.json").read_text())
                manifest.update(claim)
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, "native validation"):
                    runner.load_bundle(root)

    def test_hardware_result_metadata_includes_bundle_native_validation(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            manifest = {"native_validation": "fresh_fs_uae_failure_capture", "capture_mode": "disk"}
            result = {"success": True}
            runner.add_telemetry(result, root, manifest)
            self.assertEqual(
                result["bundle_prior_native_validation"],
                "Native failed candidate (fresh FS-UAE capture).",
            )
            self.assertEqual(result["capture_mode"], "disk")

    def test_capture_mode_defaults_to_resident_for_older_bundles(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.bundle(root, False)
            manifest, _, _, _ = runner.load_bundle(root)
            self.assertEqual(manifest["capture_mode"], "resident")
            result = {"success": True}
            runner.add_telemetry(result, root, manifest)
            self.assertEqual(result["capture_mode"], "resident")

    def test_disk_capture_requires_exact_manifest_bound_command_suffix(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.embedded_bundle(root)
            manifest = json.loads((root / "manifest.json").read_text())
            command = manifest["command"] + " --capture-dir scratch"
            manifest.update({"capture_mode": "disk", "command": command})
            (root / "command.txt").write_text(command)
            (root / "manifest.json").write_text(json.dumps(manifest))
            validated, _, _, _ = runner.load_bundle(root)
            self.assertEqual(validated["capture_mode"], "disk")

    def test_capture_mode_rejects_unknown_and_mismatched_or_injected_suffixes(self):
        cases = (
            ("invalid", None, "Unknown capture mode"),
            ("resident", " --capture-dir .", "Resident capture"),
            ("disk", "", "exact.*suffix"),
            ("disk", " --capture-dir .", "exact.*suffix"),
            ("disk", " --capture-dir src/debug", "exact.*suffix"),
            ("disk", " --capture-dir scratch --capture-dir foo", "exact.*suffix"),
        )
        for mode, suffix, error in cases:
            with self.subTest(mode=mode, suffix=suffix), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.embedded_bundle(root)
                manifest = json.loads((root / "manifest.json").read_text())
                command = manifest["command"] + (suffix or "")
                manifest.update({"capture_mode": mode, "command": command})
                (root / "command.txt").write_text(command)
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, error):
                    runner.load_bundle(root)

    def package(self, target=b""):
        package = bytearray(runner.PACKAGE_HEADER_BYTES)
        package[:4] = runner.PACKAGE_MAGIC
        package[62:64] = (10).to_bytes(2, "big")
        struct.pack_into(">H", package, runner.BUILTIN_LEN_NAME_OFFSET, 5)
        struct.pack_into(">H", package, runner.BUILTIN_SPLIT_NAME_OFFSET, 6)
        package[runner.NAMED_DS_DIRECTIVE_OFFSET:runner.NAMED_DS_DIRECTIVE_OFFSET + 2] = (4).to_bytes(2, "big")

        def append_aligned(data):
            if len(package) % 2:
                package.append(0)
            offset = len(package)
            package.extend(data)
            return offset

        row_offset = append_aligned(b"\0" * 16)
        detail_offset = append_aligned(b"\0" * 30)
        stage_offset = append_aligned(b"\0" * 12)
        projection_offset = append_aligned(b"\0" * 12)
        stage_links = append_aligned(b"\0\0")
        projection_links = append_aligned(b"\0\0")
        exclusions = append_aligned(b"\0\0")
        # Empty register and program tables both end at the first detail.
        struct.pack_into(">IIII", package, 24, detail_offset, 0, detail_offset, 0)
        for header_offset, offset in ((16, row_offset), (270, detail_offset),
                                      (278, stage_offset), (286, projection_offset)):
            struct.pack_into(">II", package, header_offset, offset, 1)
        struct.pack_into(">IIII", package, 294, stage_links, projection_links, exclusions, len(package))
        package[144:148] = runner.PACKAGE_HEADER_BYTES.to_bytes(4, "big")
        package[148:152] = (0).to_bytes(4, "big")
        head_offset = append_aligned(b"HEAD")
        package[152:156] = head_offset.to_bytes(4, "big")
        package[156:160] = (4).to_bytes(4, "big")
        declaration_offset = append_aligned(b"D" * 116)
        package[164:168] = declaration_offset.to_bytes(4, "big")
        package[168:172] = (116).to_bytes(4, "big")
        expression_offset = append_aligned(b"E")
        package[184:188] = expression_offset.to_bytes(4, "big")
        package[188:192] = (1).to_bytes(4, "big")
        loop_offset = append_aligned(b"\x99\0\0\0\1\0\0\0\2\0\3\0\3\0\4\x83\0")
        package[196:200] = loop_offset.to_bytes(4, "big")
        package[200:204] = (17).to_bytes(4, "big")
        branch_plan = bytearray((0x9A, 10))
        for index in range(10):
            branch_plan.extend((index).to_bytes(2, "big"))
            branch_plan.extend((index + 1, int(index in (0, 1, 4, 5, 8))))
        branch_plan.extend((0x83, 0))
        branch_offset = append_aligned(branch_plan)
        package[runner.BRANCH_PLAN_OFFSET:runner.BRANCH_PLAN_OFFSET + 4] = branch_offset.to_bytes(4, "big")
        package[runner.BRANCH_PLAN_BYTES_OFFSET:runner.BRANCH_PLAN_BYTES_OFFSET + 4] = len(branch_plan).to_bytes(4, "big")
        text_offset = append_aligned(b"T" * runner.TEXT_PLAN_BYTES)
        package[runner.TEXT_PLAN_OFFSET:runner.TEXT_PLAN_OFFSET + 4] = text_offset.to_bytes(4, "big")
        package[runner.TEXT_PLAN_BYTES_OFFSET:runner.TEXT_PLAN_BYTES_OFFSET + 4] = runner.TEXT_PLAN_BYTES.to_bytes(4, "big")
        if target:
            target_offset = append_aligned(target)
            package[108:112] = target_offset.to_bytes(4, "big")
            package[112:114] = len(target).to_bytes(2, "big")
        if len(package) % 2:
            package.append(0)
        runtime_bytes = len(package)
        if target:
            self.assertEqual(append_aligned(self.common_cells + self.local_cell), runtime_bytes)
            struct.pack_into(">II", package, 8, runtime_bytes, 3)
            for offset in runner.DICTIONARY_PREPARATION_OFFSETS:
                struct.pack_into(">I", package, offset, len(package))
        for header_offset, program in (
            (runner.STATEMENT_COMPILE_OFFSET, b"COMPILE"),
            (runner.STATEMENT_MATCH_OFFSET, b"MATCH"),
            (runner.STATEMENT_HEAD_OFFSET, b"HEADS"),
        ):
            program_offset = append_aligned(program)
            package[header_offset:header_offset + 4] = program_offset.to_bytes(4, "big")
            package[header_offset + 4:header_offset + 8] = len(program).to_bytes(4, "big")
        if len(package) % 2:
            package.append(0)
        package[4:8] = len(package).to_bytes(4, "big")
        package[72:76] = runtime_bytes.to_bytes(4, "big")
        return bytes(package)

    def bundle(self, root, instrumented):
        source = root / "original"
        source.mkdir()
        (source / "entry.asm").write_bytes(b"source")
        (root / "src").mkdir()
        (root / "src/entry.asm").write_bytes(b"source")
        oracle = b"release"
        bootstrap = b"profile" if instrumented else oracle
        package = self.package()
        command = "opforge --runtime-package p.bin -i src/entry.asm --hunk output.hunk"
        manifest = {
            "release_defines": [],
            "filename_mapping": "identity; source include literals are unchanged",
            "classic_filename_compatible": True,
            "source_root": str(source),
            "source_manifest_digest": runner.fnv(b"entry.asm\0source\0"),
            "source_mapping": [{"staged_path": "src/entry.asm", "logical_path": "entry.asm",
                                "bytes": 6, "digest": runner.fnv(b"source")}],
            "release_hunk_digest": runner.fnv(oracle),
            "bootstrap_hunk_digest": runner.fnv(bootstrap),
            "bootstrap_defines": sorted(LEGACY_INSTRUMENTATION_DEFINES) if instrumented else [],
            "telemetry_file": "memory.bin" if instrumented else None,
            "runtime_package_digest": runner.fnv(package), "command": command,
        }
        for name, data in {"opforge": bootstrap, "oracle.hunk": oracle, "p.bin": package,
                           "command.txt": command.encode(),
                           "manifest.json": json.dumps(manifest).encode()}.items():
            (root / name).write_bytes(data)

    def test_capture_layout_is_bound_to_validated_bootstrap_sources(self):
        for header_longs, expected in ((14, 56), (16, 64)):
            with self.subTest(header_bytes=expected), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.bundle(root, True)
                source = ("Record .struct\n" + "".join(
                    f"Field{i} .long ?\n" for i in range(header_longs)) +
                    "Tokens .byte ?\n.endstruct\nHEADER_BYTES = Record.Tokens\n").encode()
                logical = "assembler/source/capture.asm"
                for base in (root / "original", root / "src"):
                    (base / "assembler/source").mkdir(parents=True)
                    (base / logical).write_bytes(source)
                manifest = json.loads((root / "manifest.json").read_text())
                manifest["source_mapping"].append({
                    "staged_path": "src/" + logical, "logical_path": logical,
                    "bytes": len(source), "digest": runner.fnv(source)})
                manifest["source_manifest_digest"] = runner.fnv(
                    b"entry.asm\0source\0" + logical.encode() + b"\0" + source + b"\0")
                manifest["_validated_capture_record_header_bytes"] = 123  # Never trust persisted metadata.
                (root / "manifest.json").write_text(json.dumps(manifest))
                validated, files, _, _ = runner.load_bundle(root)
                self.assertEqual(validated["_validated_capture_record_header_bytes"], expected)
                files["src/" + logical] = b"different frozen workload"
                self.assertEqual(validated["_validated_capture_record_header_bytes"], expected)

    common_cells = b"\0\2\0\1\0\0aa" + b"\0\2\0\2\0\0bb"
    local_cell = b"\0\2\0\3\0\0cc"

    @classmethod
    def common_file(cls):
        return struct.pack(">4sIII", b"BCM1", len(cls.common_cells),
                           *runner.native_dictionary_digest(cls.common_cells)) + cls.common_cells

    @classmethod
    def family_archive(cls, *capsules):
        compact = []
        for raw in capsules:
            start = struct.unpack_from(">I", raw, 8)[0]
            end = start + len(cls.common_cells) + len(cls.local_cell)
            descriptor = cls.common_file()[4:16] + struct.pack(">IHHH", len(cls.local_cell), 0x8000, 0x8008, 0)
            capsule = bytearray(raw[:start] + descriptor + cls.local_cell + raw[end:])
            struct.pack_into(">II", capsule, 4, len(capsule), start | 0x80000000)
            for offset in runner.DICTIONARY_PREPARATION_OFFSETS:
                address = struct.unpack_from(">I", raw, offset)[0]
                struct.pack_into(">I", capsule, offset, address + len(descriptor) - len(cls.common_cells))
            compact.append(capsule)
        offset = 8 + len(compact) * 8
        index = bytearray()
        for capsule in compact:
            index.extend(struct.pack(">II", offset, len(capsule)))
            offset += len(capsule)
        return struct.pack(">4sHH", b"BFA2", len(compact), 0) + index + b"".join(compact)

    def external_source_directed_bundle(self, root, shorthand=False):
        self.bundle(root, False)
        manifest = json.loads((root / "manifest.json").read_text())
        package_path = runner.SELF_HOST_ARCHIVE
        package = self.package(b"m68020--motorola68k")
        (root / package_path).parent.mkdir(parents=True)
        archive = self.family_archive(package)
        (root / package_path).write_bytes(archive)
        common = self.common_file()
        (root / runner.SELF_HOST_COMMON).write_bytes(common)
        (root / "p.bin").unlink()
        sources = [("main.asm", b'.module main\n.cpu 68020\n.include "packages/catalog.i"\n.output "build/opforge", format=hunk\n'),
                   ("packages/catalog.i", b'Catalog\n.long 16\n')]
        rows = []
        identity = bytearray()
        for logical, data in sources:
            for base in (root / "original", root / "src"):
                path = base / logical
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(data)
            rows.append({"logical_path": logical, "staged_path": "src/" + logical,
                         "origin": "native", "bytes": len(data), "digest": runner.fnv(data)})
            identity.extend(logical.encode() + b"\0" + data + b"\0")
        command = ("opforge src" if shorthand else
                   "opforge -i src/main.asm -M src -I src/debug") + " --capture-dir scratch"
        manifest.update({"bootstrap_package_storage": "external", "embedded_packages": [],
                         "output_package_storage": "external", "output_embedded_packages": [],
                         "runtime_package_file": package_path, "runtime_package_digest": runner.fnv(package),
                         "runtime_package_bytes": len(package), "runtime_archive_bytes": len(archive),
                         "runtime_archive_digest": runner.fnv(archive),
                         "runtime_common_file": runner.SELF_HOST_COMMON,
                         "runtime_common_bytes": len(common), "runtime_common_digest": runner.fnv(common),
                         "source_mapping": rows, "source_manifest_digest": runner.fnv(identity),
                         "entry": "src/main.asm", "native_output_file": "build/opforge",
                         "capture_mode": "disk", "command": command})
        if shorthand:
            manifest.update(module_roots=["src"], include_roots=["src"])
        (root / "command.txt").write_text(command)
        (root / "manifest.json").write_text(json.dumps(manifest))

    def test_directory_shorthand_accepts_disk_and_resident_with_bound_identity(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.external_source_directed_bundle(root)
            explicit_digest = runner.load_bundle(root)[3]
            manifest = json.loads((root / "manifest.json").read_text())
            manifest.update(module_roots=["src"], include_roots=["src"])
            digests = []
            for mode, command in (("disk", "opforge src --capture-dir scratch"),
                                  ("resident", "opforge src")):
                manifest.update(capture_mode=mode, command=command)
                (root / "manifest.json").write_text(json.dumps(manifest))
                (root / "command.txt").write_text(command)
                validated, files, oracle, digest = runner.load_bundle(root)
                self.assertEqual(validated["capture_mode"], mode)
                self.assertEqual(validated["native_output_file"], "build/opforge")
                self.assertEqual(files["opforge"], oracle)
                self.assertIn(runner.SELF_HOST_ARCHIVE, files)
                runner.verify_files(root, files)
                self.assertIn("opforge >assembly.stdout src", runner.guest_script(
                    "Development:fresh", "uuid digest", command, capture_mode=mode))
                self.assertEqual(digest, runner.load_bundle(root)[3])
                digests.append(digest)
            self.assertEqual(len(set([explicit_digest, *digests])), 3)

    def test_directory_shorthand_rejects_overrides_and_inconsistent_metadata(self):
        cases = [
            ({"command": "opforge src -I src/debug --capture-dir scratch"}, "External-package"),
            ({"command": "opforge src --cpu 6502 --capture-dir scratch"}, "External-package"),
            ({"command": "opforge src --hunk output.hunk --capture-dir scratch"}, "External-package"),
            ({"command": "opforge src/../src --capture-dir scratch"}, "External-package"),
            ({"module_roots": ["src", "elsewhere"]}, "default src search roots"),
            ({"include_roots": ["src/debug"]}, "default src search roots"),
            ({"entry": "src/entry.asm"}, "mapped m68020 entry"),
            ({"native_output_file": "output.hunk"}, "mapped m68020 entry"),
        ]
        for change, error in cases:
            with self.subTest(change=change), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.external_source_directed_bundle(root, shorthand=True)
                manifest = json.loads((root / "manifest.json").read_text())
                manifest.update(change)
                (root / "command.txt").write_text(manifest["command"])
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, error):
                    runner.load_bundle(root)

    def test_directory_shorthand_default_disk_capture_is_bound_and_needs_no_shell_setup(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.external_source_directed_bundle(root, shorthand=True)
            manifest = json.loads((root / "manifest.json").read_text())
            manifest.update(command="opforge src", capture_mode="resident")
            (root / "command.txt").write_text(manifest["command"])
            (root / "manifest.json").write_text(json.dumps(manifest))
            resident_digest = runner.load_bundle(root)[3]
            manifest.update(capture_mode="disk", default_capture_directory="build/scratch")
            (root / "manifest.json").write_text(json.dumps(manifest))
            validated, files, _, digest = runner.load_bundle(root)
            self.assertEqual(validated["command"], "opforge src")
            self.assertEqual(validated["capture_mode"], "disk")
            self.assertEqual(validated["default_capture_directory"], "build/scratch")
            self.assertIn(runner.SELF_HOST_ARCHIVE, files)
            self.assertNotEqual(digest, resident_digest)
            self.assertEqual(digest, runner.load_bundle(root)[3])
            script = runner.guest_script("Development:fresh", "uuid digest", "opforge src", capture_mode="disk")
            self.assertIn("opforge >assembly.stdout src\n", script)
            self.assertNotIn("MakeDir scratch", script)
            self.assertNotIn("--capture-dir", script)

    def test_default_capture_requires_exact_directory_command_mode_and_roots(self):
        cases = [
            {"default_capture_directory": "build/scrath"},
            {"default_capture_directory": "../scratch"},
            {"default_capture_directory": None},
            {"command": "opforge src --capture-dir scratch"},
            {"command": "opforge src -I src/debug"},
            {"capture_mode": "resident"},
            {"module_roots": []},
            {"include_roots": ["src/debug"]},
        ]
        for change in cases:
            with self.subTest(change=change), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.external_source_directed_bundle(root, shorthand=True)
                manifest = json.loads((root / "manifest.json").read_text())
                manifest.update(command="opforge src", default_capture_directory="build/scratch")
                manifest.update(change)
                (root / "command.txt").write_text(manifest["command"])
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, "Default disk capture requires"):
                    runner.load_bundle(root)
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.external_source_directed_bundle(root, shorthand=True)
            manifest = json.loads((root / "manifest.json").read_text())
            manifest["command"] = "opforge src"
            (root / "command.txt").write_text(manifest["command"])
            (root / "manifest.json").write_text(json.dumps(manifest))
            with self.assertRaisesRegex(ValueError, "exact.*suffix"):
                runner.load_bundle(root)

    def test_directory_shorthand_preserves_live_source_cpu_and_catalog_guards(self):
        for logical, data, error in (
            ("main.asm", b'.module main\n.cpu 6502\n.include "packages/catalog.i"\n', "mapped m68020 entry"),
            ("main.asm", b'.module main\n.cpu 68020\n', "unchanged native entry and catalog"),
            ("packages/catalog.i", b'.incbin "packages/m68020--motorola68k.bin"\n', "external package catalog"),
        ):
            with self.subTest(logical=logical, data=data), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.external_source_directed_bundle(root, shorthand=True)
                manifest = json.loads((root / "manifest.json").read_text())
                (root / "src" / logical).write_bytes(data)
                row = next(row for row in manifest["source_mapping"] if row["logical_path"] == logical)
                row.update(bytes=len(data), digest=runner.fnv(data))
                manifest["source_manifest_digest"] = runner.fnv(b"".join(
                    row["logical_path"].encode() + b"\0" + (root / row["staged_path"]).read_bytes() + b"\0"
                    for row in manifest["source_mapping"]))
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, "Current source differs"):
                    runner.load_bundle(root)
                (root / "original" / logical).write_bytes(data)
                with self.assertRaisesRegex(ValueError, error):
                    runner.load_bundle(root)

    def test_external_source_directed_transfers_verified_named_package(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.external_source_directed_bundle(root)
            manifest, files, oracle, digest = runner.load_bundle(root)
            self.assertEqual(files["opforge"], oracle)
            self.assertEqual(files[manifest["runtime_package_file"]], (root / manifest["runtime_package_file"]).read_bytes())
            self.assertIn("src/packages/catalog.i", files)
            self.assertNotIn("p.bin", files)
            runner.verify_files(root, files)
            (root / runner.CPU_SUPPORT_DIR / "unrequested.bin").write_bytes(b"unexpected")
            with self.assertRaisesRegex(ValueError, "external package"):
                runner.verify_files(root, files)

    def test_external_bundle_transfers_and_checks_every_cpu_support_file(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.external_source_directed_bundle(root)
            original_digest = runner.load_bundle(root)[3]
            extra = "cpu-support/intel8080/z80.opn"
            extra_common = "cpu-support/intel8080/common.opn"
            (root / extra).parent.mkdir()
            (root / extra).write_bytes(self.family_archive(self.package(b"z80--zilog")))
            (root / extra_common).write_bytes(self.common_file())
            manifest_file = root / "manifest.json"
            manifest = json.loads(manifest_file.read_text())
            manifest["cpu_support_files"] = [
                {"path": path, "bytes": len(data), "digest": runner.fnv(data)}
                for path in (*runner.SELF_HOST_EXTERNAL_ASSETS, extra, extra_common)
                for data in [(root / path).read_bytes()]
            ]
            manifest_file.write_text(json.dumps(manifest))
            _, files, _, digest = runner.load_bundle(root)
            self.assertIn(extra, files)
            self.assertIn(extra_common, files)
            self.assertNotEqual(digest, original_digest)
            runner.verify_files(root, files)
            (root / extra).write_bytes(b"corrupt")
            with self.assertRaisesRegex(ValueError, "CPU-support file mismatch"):
                runner.load_bundle(root)

    def test_embedded_bootstrap_external_output_stages_verified_named_package(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.external_source_directed_bundle(root)
            manifest = json.loads((root / "manifest.json").read_text())
            runtime = manifest["runtime_package_file"]
            archive = (root / runtime).read_bytes()
            common = (root / runner.SELF_HOST_COMMON).read_bytes()
            package = runner.checked_archive_capsule(common, archive)
            filename = runner.SELF_HOST_TARGET + ".bin"
            bootstrap = b"embedded bootstrap:" + package
            (root / "opforge").write_bytes(bootstrap)
            manifest.update({"bootstrap_package_storage": "embedded", "embedded_packages": [filename],
                             "bootstrap_hunk_digest": runner.fnv(bootstrap)})
            (root / "manifest.json").write_text(json.dumps(manifest))
            _, files, oracle, _ = runner.load_bundle(root)
            self.assertNotEqual(files["opforge"], oracle)
            self.assertEqual(files[runtime], archive)
            self.assertEqual(files[runner.SELF_HOST_COMMON], common)
            self.assertNotIn(filename, files)
            (root / runtime).write_bytes(b"different named output package")
            with self.assertRaisesRegex(ValueError, "archive package mismatch"):
                runner.load_bundle(root)

    def test_external_source_directed_rejects_wrong_package_target_and_path(self):
        cases = ((shorthand, filename, target) for shorthand in (False, True)
                 for filename, target in ((f"{runner.CPU_SUPPORT_DIR}/motorola68000/other.opn", b"m68020--motorola68k"),
                                          (runner.SELF_HOST_ARCHIVE, b"m6502--classic")))
        for shorthand, filename, target in cases:
            with self.subTest(shorthand=shorthand, filename=filename, target=target), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.external_source_directed_bundle(root, shorthand=shorthand)
                manifest = json.loads((root / "manifest.json").read_text())
                package = self.package(target)
                archive = self.family_archive(package)
                (root / filename).write_bytes(archive if filename == runner.SELF_HOST_ARCHIVE else package)
                manifest.update({"runtime_package_file": filename, "runtime_package_digest": runner.fnv(package),
                                 "runtime_package_bytes": len(package), "runtime_archive_bytes": len(archive),
                                 "runtime_archive_digest": runner.fnv(archive)})
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, "named m68020 runtime"):
                    runner.load_bundle(root)

    def test_rejects_authenticated_archive_with_bad_index_or_capsule_identity(self):
        package = self.package(b"m68020--motorola68k")
        another = self.package(b"m68000--motorola68k")
        archive = self.family_archive(another, package)
        broken = bytearray(archive)
        broken[16:20] = (24).to_bytes(4, "big")
        reordered = bytearray(self.family_archive(package))
        dictionary = (struct.unpack_from(">I", reordered, 16 + 8)[0] & 0x7fffffff) + 16
        struct.pack_into(">HH", reordered, dictionary + 16, 0x8008, 0x8000)
        for invalid, error in [
            (bytes(broken), "family archive capsule range"),
            (archive + b"extra", "family archive trailing bytes"),
            (bytes(reordered), "Invalid ordered dictionary reference"),
            (self.family_archive(package, package), "Duplicate named m68020"),
        ]:
            with self.subTest(error=error), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.external_source_directed_bundle(root)
                (root / runner.SELF_HOST_ARCHIVE).write_bytes(invalid)
                manifest = json.loads((root / "manifest.json").read_text())
                manifest.update(runtime_archive_bytes=len(invalid), runtime_archive_digest=runner.fnv(invalid))
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, error):
                    runner.load_bundle(root)

    def test_rejects_authenticated_common_dictionary_with_bad_native_digest(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.external_source_directed_bundle(root)
            path = root / runner.SELF_HOST_COMMON
            common = bytearray(path.read_bytes())
            common[-1] ^= 1
            path.write_bytes(common)
            manifest_path = root / "manifest.json"
            manifest = json.loads(manifest_path.read_text())
            manifest["runtime_common_digest"] = runner.fnv(common)
            manifest_path.write_text(json.dumps(manifest))
            with self.assertRaisesRegex(ValueError, "Invalid family common dictionary digest"):
                runner.load_bundle(root)

    def test_external_source_directed_rejects_modified_source_or_runtime_bytes(self):
        for relative in ("src/main.asm", "src/packages/catalog.i", runner.SELF_HOST_ARCHIVE, runner.SELF_HOST_COMMON):
            with self.subTest(relative=relative), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.external_source_directed_bundle(root)
                path = root / relative
                path.write_bytes(path.read_bytes() + b"changed")
                with self.assertRaisesRegex(ValueError, "source changed|package mismatch|dictionary mismatch"):
                    runner.load_bundle(root)

    def embedded_bundle(self, root):
        self.bundle(root, False)
        target = b"m68020--motorola68k"
        package = self.package(target)
        bootstrap = b"embedded executable:" + package
        command = "opforge --cpu 68020 -i src/entry.asm --hunk output.hunk -M src"
        manifest = json.loads((root / "manifest.json").read_text())
        manifest.update({"bootstrap_package_storage": "embedded",
                         "embedded_packages": [target.decode() + ".bin"],
                         "output_package_storage": "external",
                         "runtime_package_file": target.decode() + ".bin",
                         "runtime_package_digest": runner.fnv(package),
                         "bootstrap_hunk_digest": runner.fnv(bootstrap),
                         "command": command})
        (root / (target.decode() + ".bin")).write_bytes(package)
        (root / "p.bin").unlink()
        (root / "opforge").write_bytes(bootstrap)
        (root / "command.txt").write_text(command)
        (root / "manifest.json").write_text(json.dumps(manifest))

    def replace_package(self, root, package):
        manifest = json.loads((root / "manifest.json").read_text())
        filename = manifest.get("runtime_package_file", "p.bin")
        (root / filename).write_bytes(package)
        manifest["runtime_package_digest"] = runner.fnv(package)
        if manifest.get("bootstrap_package_storage") == "embedded":
            bootstrap = b"embedded executable:" + package
            (root / "opforge").write_bytes(bootstrap)
            manifest["bootstrap_hunk_digest"] = runner.fnv(bootstrap)
        (root / "manifest.json").write_text(json.dumps(manifest))

    def test_bs55_table_regions_are_bounded(self):
        for header_offset in (16, 24, 32, 270, 278, 286):
            for field_offset, value in ((header_offset, 0), (header_offset, 311),
                                        (header_offset + 4, 0xffffffff)):
                with self.subTest(field=field_offset, value=value), tempfile.TemporaryDirectory() as directory:
                    root = Path(directory)
                    self.bundle(root, False)
                    package = bytearray(self.package())
                    struct.pack_into(">I", package, field_offset, value)
                    self.replace_package(root, package)
                    with self.assertRaisesRegex(ValueError, "table region"):
                        runner.load_bundle(root)
        for header_offset, value in ((294, 0), (298, 311), (302, 308), (306, 0xffffffff)):
            with self.subTest(field=header_offset), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.bundle(root, False)
                package = bytearray(self.package())
                struct.pack_into(">I", package, header_offset, value)
                self.replace_package(root, package)
                with self.assertRaisesRegex(ValueError, "link/exclusion regions"):
                    runner.load_bundle(root)

    def test_bs55_links_and_diagnostic_boundary(self):
        for stream, label in ((294, "stage"), (298, "projection")):
            with self.subTest(stream=stream), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.bundle(root, False)
                package = bytearray(self.package())
                offset = struct.unpack_from(">I", package, stream)[0]
                struct.pack_into(">H", package, offset, 1)
                self.replace_package(root, package)
                with self.assertRaisesRegex(ValueError, f"{label} link ID"):
                    runner.load_bundle(root)
        package = bytearray(self.package())
        end = struct.unpack_from(">I", package, 306)[0]
        struct.pack_into(">I", package, 160, end)
        runner.check_candidate_storage(package, len(package))
        struct.pack_into(">I", package, 160, end - 2)
        with self.assertRaisesRegex(ValueError, "diagnostic pool"):
            runner.check_candidate_storage(package, len(package))

    def test_bs55_compact_restoration_preserves_pre_dictionary_tables(self):
        package = bytearray(self.package(b"m68020--motorola68k"))
        restored = runner.checked_archive_capsule(self.common_file(), self.family_archive(package))
        self.assertEqual(restored, package)
        self.assertEqual(restored[270:310], package[270:310])

    def test_capsule_bounds_match_two_mib_native_contract(self):
        # A large shared cell makes compact size smaller than restored size.
        cell = struct.pack(">HHH", 100, 1, 0) + b"x" * 100
        common = struct.pack(">4sIII", b"BCM1", len(cell),
                             *runner.native_dictionary_digest(cell)) + cell
        base = self.package(b"m68020--motorola68k")
        start = struct.unpack_from(">I", base, 72)[0]

        def capsule_for_raw_size(raw_size):
            capsule = bytearray(base[:start])
            capsule.extend(common[4:16] + struct.pack(">IH", 0, 0x8000))
            tail_start = len(capsule)
            capsule.extend(b"\0" * (raw_size - start - len(cell)))
            struct.pack_into(">III", capsule, 4, len(capsule), start | 0x80000000, 1)
            for offset in runner.DICTIONARY_PREPARATION_OFFSETS:
                struct.pack_into(">I", capsule, offset, tail_start)
            return bytes(capsule)

        capsule = capsule_for_raw_size(runner.MAX_CAPSULE_BYTES)
        restored = runner.raw_archive_capsule(capsule, common)
        self.assertEqual(len(restored), 2_097_152)
        with self.assertRaisesRegex(ValueError, "raw capsule size"):
            runner.raw_archive_capsule(capsule_for_raw_size(runner.MAX_CAPSULE_BYTES + 2), common)
        empty_common = struct.pack(">4sIII", b"BCM1", 0, *runner.native_dictionary_digest(b""))
        max_compact = bytearray(base[:start])
        max_compact.extend(empty_common[4:16] + struct.pack(">I", 0))
        tail_start = len(max_compact)
        max_compact.extend(b"\0" * (runner.MAX_COMPACT_CAPSULE_BYTES - len(max_compact)))
        struct.pack_into(">III", max_compact, 4, len(max_compact), start | 0x80000000, 0)
        for offset in runner.DICTIONARY_PREPARATION_OFFSETS:
            struct.pack_into(">I", max_compact, offset, tail_start)
        self.assertEqual(len(runner.raw_archive_capsule(max_compact, empty_common)), 2_097_128)
        max_compact.append(0)
        with self.assertRaisesRegex(ValueError, "compact capsule size"):
            runner.raw_archive_capsule(max_compact, empty_common)

        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.bundle(root, False)
            package = bytearray(self.package())
            package.extend(b"\0" * (runner.MAX_CAPSULE_BYTES - len(package)))
            struct.pack_into(">I", package, 4, len(package))
            self.replace_package(root, package)
            runner.load_bundle(root)
            package.extend(b"\0\0")
            struct.pack_into(">I", package, 4, len(package))
            self.replace_package(root, package)
            with self.assertRaisesRegex(ValueError, "runtime package header"):
                runner.load_bundle(root)

    def test_runtime_package_rejects_superseded_magic_and_truncated_header(self):
        for magic, size, error in ((b"BS31", 228, "package mismatch"),
                                  (b"BS32", 228, "package mismatch"),
                                  (b"BS33", 294, "package mismatch"),
                                  (b"BS34", 298, "package mismatch"),
                                  (b"BS16", 210, "package mismatch"),
                                   (b"BS17", 210, "package mismatch"),
                                   (b"BS19", 210, "package mismatch"),
                                   (b"BS21", 210, "package mismatch"),
                                   (b"BS22", 210, "package mismatch"),
                                   (b"BS25", 210, "package mismatch"),
                                   (b"BS26", 210, "package mismatch"),
                                   (b"BS27", 210, "package mismatch"),
                                   (b"BS29", 210, "package mismatch"),
                                  (b"BS35", 236, "package mismatch"),
                                  (b"BS36", 366, "package mismatch"),
                                  (b"BS38", runner.PACKAGE_HEADER_BYTES, "package mismatch"),
                                  (b"BS39", runner.PACKAGE_HEADER_BYTES, "package mismatch"),
                                  (b"BS54", 270, "package mismatch"),
                                  (runner.PACKAGE_MAGIC, runner.PACKAGE_HEADER_BYTES - 1, "package header")):
            with self.subTest(magic=magic, size=size), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.bundle(root, False)
                package = bytearray(self.package()[:size])
                package[:4] = magic
                package[4:8] = len(package).to_bytes(4, "big")
                self.replace_package(root, package)
                with self.assertRaisesRegex(ValueError, error):
                    runner.load_bundle(root)

    def test_named_ds_directive_id_must_reference_a_package_name(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.bundle(root, False)
            package = bytearray(self.package())
            package[runner.NAMED_DS_DIRECTIVE_OFFSET:runner.NAMED_DS_DIRECTIVE_OFFSET + 2] = (10).to_bytes(2, "big")
            self.replace_package(root, package)
            with self.assertRaisesRegex(ValueError, "named DS directive ID"):
                runner.load_bundle(root)

    def test_statement_program_regions_may_follow_runtime_region(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.bundle(root, False)
            package = (root / "p.bin").read_bytes()
            runtime_bytes = int.from_bytes(package[72:76], "big")
            for header_offset in (
                runner.STATEMENT_COMPILE_OFFSET,
                runner.STATEMENT_MATCH_OFFSET,
                runner.STATEMENT_HEAD_OFFSET,
            ):
                program_offset = int.from_bytes(package[header_offset:header_offset + 4], "big")
                self.assertGreaterEqual(program_offset, runtime_bytes)
            runner.load_bundle(root)

    def test_bundle_ignores_retired_prvm_version_words(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.bundle(root, False)
            package = bytearray(self.package())
            # Only MacroReserved and DeclarationPlanReserved remain unused.
            for offset in (96, 172):
                package[offset:offset + 2] = b"\xab\xcd"
            self.replace_package(root, package)
            runner.load_bundle(root)

    def test_current_header_rejects_invalid_regions_and_reserved_words(self):
        mutations = [
            (4, 4, 209, "package header"),
            (72, 4, 198, "package region"),
            (72, 4, 0xFFFFFFFF, "package region"),
            (72, 4, 209, "package region"),
            (144, 4, 168, "member-binding table"),
            (144, 4, 201, "member-binding table"),
            (168, 4, 13, "declaration"),
            (168, 4, 23, "declaration"),
            # Byte 160 now starts the diagnostic pool offset, a full long.
            (160, 2, 0xabcd, "diagnostic pool"),
            (162, 2, 1, "diagnostic pool"),
            (runner.BUILTIN_LEN_NAME_OFFSET, 2, 6, "expression builtin IDs"),
            (runner.BUILTIN_LEN_NAME_OFFSET, 2, 65535, "expression builtin IDs"),
            (runner.BUILTIN_SPLIT_NAME_OFFSET, 2, 5, "expression builtin IDs"),
            (runner.BUILTIN_SPLIT_NAME_OFFSET, 2, 65535, "expression builtin IDs"),
            (144, 4, 219, "member-binding table"),
            (148, 4, 65535, "member-binding"),
            (148, 4, 0xFFFFFFFF, "member-binding table"),
            (184, 4, 0, "expression program"),
            (184, 4, 206, "expression program"),
            (184, 4, 257, "expression program"),
            (184, 4, 287, "expression program"),
            (188, 4, 0, "expression program"),
            (188, 4, 65536, "expression program"),
            (196, 4, 212, "loop-plan program"),
            (196, 4, 251, "loop-plan program"),
            (196, 4, 284, "loop-plan program"),
            (200, 4, 0, "loop-plan program"),
            (200, 4, 12, "loop-plan program"),
            (runner.BRANCH_PLAN_OFFSET, 4, 4, "branch-plan program"),
            (runner.BRANCH_PLAN_OFFSET, 4, 259, "branch-plan program"),
            (runner.BRANCH_PLAN_OFFSET, 4, 0xFFFFFFFF, "branch-plan program"),
            (runner.BRANCH_PLAN_BYTES_OFFSET, 4, 0, "branch-plan program"),
            (runner.BRANCH_PLAN_BYTES_OFFSET, 4, 20, "branch-plan program"),
            (runner.BRANCH_PLAN_BYTES_OFFSET, 4, 36, "branch-plan program"),
            (runner.BRANCH_PLAN_BYTES_OFFSET, 4, 0xFFFFFFFF, "branch-plan program"),
            (runner.TEXT_PLAN_OFFSET, 4, 228, "text-plan program"),
            (runner.TEXT_PLAN_OFFSET, 4, 0xFFFFFFFF, "text-plan program"),
            (runner.TEXT_PLAN_BYTES_OFFSET, 4, 0, "text-plan program"),
            (runner.TEXT_PLAN_BYTES_OFFSET, 4, 33, "text-plan program"),
            (runner.TEXT_PLAN_BYTES_OFFSET, 4, 0xFFFFFFFF, "text-plan program"),
        ]
        for start, label in ((152, "head-policy"), (164, "declaration")):
            mutations.extend([
                (start, 4, 168, label),
                (start, 4, 201, label),
                (start, 4, 227, label),
                (start + 4, 4, 0, label),
            ])
        for header_offset, label in (
            (runner.STATEMENT_COMPILE_OFFSET, "statement-compile"),
            (runner.STATEMENT_MATCH_OFFSET, "statement-match"),
            (runner.STATEMENT_HEAD_OFFSET, "statement-head"),
        ):
            mutations.extend([
                (header_offset, 4, runner.PACKAGE_HEADER_BYTES - 2, f"{label} program"),
                (header_offset, 4, 0xFFFFFFFF, f"{label} program"),
                (header_offset + 4, 4, 0, f"{label} program"),
                (header_offset + 4, 4, 0xFFFFFFFF, f"{label} program"),
            ])
            valid_offset = int.from_bytes(self.package()[header_offset:header_offset + 4], "big")
            mutations.append((header_offset, 4, valid_offset + 1, f"{label} program"))
        for offset, value in ((0, 0xFF), (1, 0xFF), (3, 0xFF), (4, 0xFF), (5, 0xFF), (35, 0xFF),
                              (37, 0), (40, 9), (41, 1), (42, 0), (43, 0xFF)):
            mutations.append((
                int.from_bytes(self.package()[runner.BRANCH_PLAN_OFFSET:runner.BRANCH_PLAN_OFFSET + 4], "big") + offset,
                1,
                value,
                "branch-plan program",
            ))
        loop_offset = int.from_bytes(self.package()[196:200], "big")
        for offset, value in ((0, 0xFF), (1, 0xFF), (3, 0xFF), (5, 0xFF),
                              (7, 0xFF), (9, 0xFF), (11, 0xFF), (12, 0xFF)):
            mutations.append((loop_offset + offset, 1, value, "loop-plan program"))
        for offset, width, value, error in mutations:
            with self.subTest(offset=offset, value=value), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.bundle(root, False)
                package = bytearray(self.package())
                package[offset:offset + width] = value.to_bytes(width, "big")
                self.replace_package(root, package)
                with self.assertRaisesRegex(ValueError, error):
                    runner.load_bundle(root)

    def test_member_binding_reserved_word_is_checked_in_current_runtime_region(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.bundle(root, False)
            package = bytearray(self.package())
            package.extend(b"\0" * 8)
            package[4:8] = len(package).to_bytes(4, "big")
            package[72:76] = len(package).to_bytes(4, "big")
            package[144:148] = (len(package) - 8).to_bytes(4, "big")
            package[148:152] = (1).to_bytes(4, "big")
            self.replace_package(root, package)
            runner.load_bundle(root)
            package[-1] = 1
            self.replace_package(root, package)
            with self.assertRaisesRegex(ValueError, "member-binding reserved"):
                runner.load_bundle(root)

    def test_embedded_target_must_be_inside_runtime_region_after_current_header(self):
        for offset in (168, len(self.package(b"m68020--motorola68k"))):
            with self.subTest(offset=offset), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.embedded_bundle(root)
                package = bytearray(self.package(b"m68020--motorola68k"))
                package[108:112] = offset.to_bytes(4, "big")
                self.replace_package(root, package)
                with self.assertRaisesRegex(ValueError, "embedded package identity"):
                    runner.load_bundle(root)

    def source_selected_embedded_bundle(
        self, root, module_line=b"\t.module main", cpu_line=b"\t.cpu 68020",
        comments=(
            b"; Shell configuration only; packed preparation and execution belong to app.",
            b"; @opforge-owner: experimental.amigaos.compact_cli",
        ),
        preceding=None,
    ):
        self.embedded_bundle(root)
        manifest = json.loads((root / "manifest.json").read_text())
        lines = [*comments]
        if preceding is not None:
            lines.append(preceding)
        lines.append(module_line)
        if cpu_line is not None:
            lines.append(cpu_line)
        source = b"\n".join(lines) + b"\n"
        (root / "original/entry.asm").write_bytes(source)
        (root / "src/entry.asm").write_bytes(source)
        row = manifest["source_mapping"][0]
        row.update({"bytes": len(source), "digest": runner.fnv(source)})
        manifest["source_manifest_digest"] = runner.fnv(b"entry.asm\0" + source + b"\0")
        manifest["entry"] = "src/entry.asm"
        command = "opforge -i src/entry.asm --hunk output.hunk -M src"
        manifest["command"] = command
        (root / "command.txt").write_text(command)
        (root / "manifest.json").write_text(json.dumps(manifest))

    def test_source_selected_embedded_command_requires_m68020_entry_preamble(self):
        accepted = [
            {},
            {
                "module_line": b" .MODULE    Main ; selected module",
                "cpu_line": b"  .CPU   M68020 ; selected target",
                "comments": (b"; changed comment", b"", b"  ; another comment"),
            },
        ]
        for options in accepted:
            with self.subTest(options=options), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.source_selected_embedded_bundle(root, **options)
                manifest, _, _, _ = runner.load_bundle(root)
                self.assertEqual(manifest["command"], "opforge -i src/entry.asm --hunk output.hunk -M src")

        rejected = [
            {"cpu_line": b"\t.cpu 6502"},
            {"cpu_line": None},
            {"preceding": b".define EARLY 1"},
        ]
        for options in rejected:
            with self.subTest(options=options), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.source_selected_embedded_bundle(root, **options)
                with self.assertRaisesRegex(ValueError, "mapped m68020 entry preamble"):
                    runner.load_bundle(root)

    def embedded_output_bundle(self, root):
        self.embedded_bundle(root)
        manifest = json.loads((root / "manifest.json").read_text())
        package_file = manifest["runtime_package_file"]
        package = (root / package_file).read_bytes()
        original = b'.include "packages/catalog.i"\n.entry native\n'
        (root / "original/experimental").mkdir()
        (root / "original/main.asm").write_bytes(original)
        sources = [
            ("main.asm", "configured_entry", original.replace(b"packages/catalog.i", b"catalog.i")),
            ("catalog.i", "generated_catalog", f'.incbin "{runner.SELF_HOST_EMBEDDED_ASSET}"\n'.encode()),
            (runner.SELF_HOST_EMBEDDED_ASSET, "package_asset", package),
        ]
        identity = bytearray(b"entry.asm\0source\0")
        for logical, origin, data in sources:
            path = root / "src" / logical
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(data)
            manifest["source_mapping"].append({"logical_path": logical, "staged_path": "src/" + logical,
                                               "origin": origin, "bytes": len(data), "digest": runner.fnv(data)})
            identity.extend(logical.encode() + b"\0" + data + b"\0")
        oracle = (root / "opforge").read_bytes()
        (root / "oracle.hunk").write_bytes(oracle)
        manifest.update({"filename_mapping": "identity; generated inputs have explicit origins",
                         "output_package_storage": "embedded", "output_embedded_packages": [package_file],
                         "release_hunk_digest": runner.fnv(oracle), "source_manifest_digest": runner.fnv(identity)})
        (root / "manifest.json").write_text(json.dumps(manifest))

    def source_directed_embedded_output_bundle(self, root):
        self.embedded_output_bundle(root)
        manifest = json.loads((root / "manifest.json").read_text())
        logical = "main.asm"
        original = (b".module main\n.cpu 68020\n"
                    b'.include "packages/catalog.i"\n.entry native\n')
        staged = original.replace(b"packages/catalog.i", b"catalog.i")
        (root / "original" / logical).write_bytes(original)
        (root / "src" / logical).write_bytes(staged)
        row = next(row for row in manifest["source_mapping"]
                   if row["logical_path"] == logical)
        row.update({"bytes": len(staged), "digest": runner.fnv(staged)})
        manifest.update({
            "entry": "src/" + logical,
            "native_output_file": "build/opforge",
            "capture_mode": "disk",
            "command": ("opforge -i src/main.asm "
                        "-M src -I src/debug --capture-dir scratch"),
        })
        manifest["source_manifest_digest"] = runner.fnv(b"".join(
            row["logical_path"].encode() + b"\0"
            + (root / row["staged_path"]).read_bytes() + b"\0"
            for row in manifest["source_mapping"]))
        (root / "command.txt").write_text(manifest["command"])
        (root / "manifest.json").write_text(json.dumps(manifest))

    def test_embedded_output_transfers_verified_sources_and_matches_oracle(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.embedded_output_bundle(root)
            manifest, files, oracle, case = runner.load_bundle(root)
            self.assertEqual(files["opforge"], oracle)
            asset = "src/" + runner.SELF_HOST_EMBEDDED_ASSET
            self.assertEqual(files[asset], (root / manifest["runtime_package_file"]).read_bytes())
            self.assertNotIn("p.bin", files)
            transfer = root / "transfer"
            for name, data in files.items():
                path = transfer / name
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(data)
            runner.verify_files(transfer, files)
            for name, data in {"start.marker": b"START fresh", "done.marker": b"DONE fresh",
                               "exitcode": b"0", "start.time": b"10:00:00", "end.time": b"10:00:01",
                               "output.hunk": oracle}.items():
                (transfer / name).write_bytes(data)
            self.assertTrue(runner.inspect_result(transfer, files, oracle, "fresh", 1.1)["success"])
            (transfer / "output.hunk").write_bytes(oracle + b"changed")
            self.assertFalse(runner.inspect_result(transfer, files, oracle, "fresh", 1.1)["success"])
            (transfer / asset).write_bytes(b"corrupt")
            with self.assertRaisesRegex(ValueError, "Remote copy differs"):
                runner.verify_files(transfer, files)
            result = {"success": True}
            runner.add_telemetry(result, root, manifest)
            self.assertEqual(result["output_package_storage"], "embedded")
            self.assertEqual(result["output_embedded_packages"], [manifest["runtime_package_file"]])

    def test_source_directed_embedded_output_is_explicit_and_hash_bound(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.source_directed_embedded_output_bundle(root)
            manifest, _, _, case_digest = runner.load_bundle(root)
            self.assertEqual(manifest["native_output_file"], "build/opforge")
            self.assertEqual(
                manifest["command"],
                "opforge -i src/main.asm "
                "-M src -I src/debug --capture-dir scratch",
            )
            self.assertEqual(case_digest, runner.load_bundle(root)[3])

    def test_default_native_output_field_preserves_existing_case_identity(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.source_selected_embedded_bundle(root)
            original = json.loads((root / "manifest.json").read_text())
            original_digest = runner.load_bundle(root)[3]
            original["native_output_file"] = "output.hunk"
            (root / "manifest.json").write_text(json.dumps(original))
            self.assertEqual(runner.load_bundle(root)[3], original_digest)

    def test_source_directed_output_rejects_mismatch_and_unsafe_paths(self):
        for output_file, command_change, error in (
            ("../build/opforge", None, "Unsupported native output file"),
            ("output.hunk", None, "Source-directed output requires"),
            ("build/opforge", " --hunk output.hunk", "Embedded test cannot override"),
        ):
            with self.subTest(output_file=output_file, command_change=command_change), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.source_directed_embedded_output_bundle(root)
                manifest = json.loads((root / "manifest.json").read_text())
                manifest["native_output_file"] = output_file
                if command_change:
                    manifest["command"] = manifest["command"].removesuffix(
                        " --capture-dir scratch") + command_change + " --capture-dir scratch"
                    (root / "command.txt").write_text(manifest["command"])
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, error):
                    runner.load_bundle(root)

    def test_embedded_output_rejects_invalid_origins_assets_and_catalogs(self):
        mutations = [
            ("configured_entry", "unknown", None, "origin"),
            ("configured_entry", "native", None, "Current source"),
            ("generated_catalog", None, b'.incbin "/host/package.bin"\n', "catalog"),
            ("generated_catalog", None, b'.incbin "packages/m68020--motorola68k.bin"\n' * 2, "catalog"),
            ("package_asset", None, b"BS35corrupt", "asset mismatch"),
        ]
        for origin, replacement_origin, data, error in mutations:
            with self.subTest(origin=origin, error=error), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.embedded_output_bundle(root)
                manifest = json.loads((root / "manifest.json").read_text())
                row = next(row for row in manifest["source_mapping"] if row.get("origin") == origin)
                if replacement_origin:
                    row["origin"] = replacement_origin
                if data is not None:
                    (root / row["staged_path"]).write_bytes(data)
                    row.update({"bytes": len(data), "digest": runner.fnv(data)})
                identity = bytearray()
                for item in manifest["source_mapping"]:
                    identity.extend(item["logical_path"].encode() + b"\0" + (root / item["staged_path"]).read_bytes() + b"\0")
                manifest["source_manifest_digest"] = runner.fnv(identity)
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, error):
                    runner.load_bundle(root)

    def test_embedded_output_rejects_missing_duplicate_and_misplaced_mapping(self):
        for mutation in ("missing", "duplicate", "case_duplicate", "misplaced", "external"):
            with self.subTest(mutation=mutation), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.embedded_output_bundle(root)
                manifest = json.loads((root / "manifest.json").read_text())
                row = manifest["source_mapping"][-1]
                if mutation == "missing":
                    manifest["source_mapping"].pop()
                elif mutation == "duplicate":
                    manifest["source_mapping"].append(dict(row))
                elif mutation == "case_duplicate":
                    copied = dict(row)
                    copied["logical_path"] = copied["logical_path"].upper()
                    copied["staged_path"] = "src/" + copied["logical_path"]
                    path = root / copied["staged_path"]
                    path.parent.mkdir(parents=True, exist_ok=True)
                    path.write_bytes((root / row["staged_path"]).read_bytes())
                    manifest["source_mapping"].append(copied)
                elif mutation == "misplaced":
                    row["staged_path"] = "packages/" + manifest["runtime_package_file"]
                else:
                    manifest.update({"output_package_storage": "external", "output_embedded_packages": []})
                identity = bytearray()
                for item in manifest["source_mapping"]:
                    path = root / "src" / item["logical_path"]
                    identity.extend(item["logical_path"].encode() + b"\0" + path.read_bytes() + b"\0")
                manifest["source_manifest_digest"] = runner.fnv(identity)
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaises(ValueError):
                    runner.load_bundle(root)

    def test_embedded_output_rejects_missing_or_duplicate_package_in_oracle(self):
        for copies in (0, 2):
            with self.subTest(copies=copies), tempfile.TemporaryDirectory() as directory:
                root = Path(directory)
                self.embedded_output_bundle(root)
                manifest = json.loads((root / "manifest.json").read_text())
                oracle = b"executable" + (root / manifest["runtime_package_file"]).read_bytes() * copies
                (root / "oracle.hunk").write_bytes(oracle)
                manifest.update({"release_hunk_digest": runner.fnv(oracle),
                                 "bootstrap_defines": sorted(LEGACY_INSTRUMENTATION_DEFINES), "telemetry_file": "memory.bin"})
                (root / "manifest.json").write_text(json.dumps(manifest))
                with self.assertRaisesRegex(ValueError, "release oracle"):
                    runner.load_bundle(root)

    def test_embedded_output_rejects_stale_native_dependency(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.embedded_output_bundle(root)
            (root / "original/entry.asm").write_bytes(b"new source")
            with self.assertRaisesRegex(ValueError, "Current source differs"):
                runner.load_bundle(root)

    def test_embedded_case_transfers_only_bootstrap_and_binds_its_bytes(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.embedded_bundle(root)
            manifest, files, oracle, case = runner.load_bundle(root)
            self.assertEqual(manifest["embedded_packages"], ["m68020--motorola68k.bin"])
            self.assertNotIn("p.bin", files)
            self.assertEqual(oracle, b"release")
            bootstrap = files["opforge"] + b"changed code"
            (root / "opforge").write_bytes(bootstrap)
            manifest["bootstrap_hunk_digest"] = runner.fnv(bootstrap)
            (root / "manifest.json").write_text(json.dumps(manifest))
            self.assertNotEqual(case, runner.load_bundle(root)[3])
            result = {"success": True}
            runner.add_telemetry(result, root, manifest)
            self.assertEqual(result["bootstrap_package_storage"], "embedded")

    def test_embedded_case_rejects_extra_targets_missing_payload_or_external_override(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.embedded_bundle(root)
            manifest = json.loads((root / "manifest.json").read_text())
            for changes, error in [
                ({"embedded_packages": manifest["embedded_packages"] + ["m6502--transparent.bin"]}, "exactly"),
                ({"bootstrap_package_storage": "unknown"}, "storage"),
            ]:
                (root / "manifest.json").write_text(json.dumps(manifest | changes))
                with self.assertRaisesRegex(ValueError, error):
                    runner.load_bundle(root)
            bootstrap = b"missing payload"
            (root / "opforge").write_bytes(bootstrap)
            changed = manifest | {"bootstrap_hunk_digest": runner.fnv(bootstrap)}
            (root / "manifest.json").write_text(json.dumps(changed))
            with self.assertRaisesRegex(ValueError, "exact package"):
                runner.load_bundle(root)
            (root / "opforge").write_bytes(b"embedded executable:" + (root / manifest["runtime_package_file"]).read_bytes())
            for base in (manifest["command"], "opforge -i src/entry.asm --hunk output.hunk -M src"):
                for option in (" -P src", " --cpu 6502", " -d zilog"):
                    command = base + option
                    (root / "command.txt").write_text(command)
                    (root / "manifest.json").write_text(json.dumps(manifest | {"command": command}))
                    with self.assertRaisesRegex(ValueError, "override"):
                        runner.load_bundle(root)

    def test_embedded_transfer_rejects_unexpected_external_package_files(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            files = {"opforge": b"embedded"}
            (root / "opforge").write_bytes(files["opforge"])
            runner.verify_files(root, files)
            for name in ("p.bin", runner.CPU_SUPPORT_DIR):
                (root / name).write_bytes(b"external")
                with self.assertRaisesRegex(ValueError, "external package"):
                    runner.verify_files(root, files)
                (root / name).unlink()

    def test_instrumented_bootstrap_is_distinct_from_release_oracle_and_case(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.bundle(root, False)
            release_case = runner.load_bundle(root)[3]
            manifest = json.loads((root / "manifest.json").read_text())
            manifest.update({"bootstrap_defines": sorted(LEGACY_INSTRUMENTATION_DEFINES),
                             "bootstrap_hunk_digest": runner.fnv(b"profile"),
                             "telemetry_file": "memory.bin"})
            (root / "manifest.json").write_text(json.dumps(manifest))
            (root / "opforge").write_bytes(b"profile")
            _, files, oracle, case = runner.load_bundle(root)
            self.assertEqual(oracle, b"release")
            self.assertEqual(files["opforge"], b"profile")
            self.assertNotIn("oracle.hunk", files)
            self.assertNotEqual(case, release_case)
            (root / "opforge").write_bytes(b"corrupt")
            with self.assertRaisesRegex(ValueError, "Bootstrap digest"):
                runner.load_bundle(root)

    def test_release_cannot_use_different_bootstrap_even_with_valid_digest(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.bundle(root, True)
            manifest = json.loads((root / "manifest.json").read_text())
            manifest.update({"bootstrap_defines": [], "telemetry_file": None})
            (root / "manifest.json").write_text(json.dumps(manifest))
            with self.assertRaisesRegex(ValueError, "Release bootstrap/oracle"):
                runner.load_bundle(root)

    def test_preexisting_output_or_telemetry_stops_before_execution(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            runner.verify_fresh_directory(root)
            for name in ("output.hunk", "memory.bin", "done.marker"):
                (root / name).write_bytes(b"old")
                with self.assertRaisesRegex(ValueError, "old result"):
                    runner.verify_fresh_directory(root)
                (root / name).unlink()

    def test_preexisting_source_directed_output_stops_before_execution(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            runner.verify_fresh_directory(root, "build/opforge")
            old_output = root / "build/opforge"
            old_output.parent.mkdir()
            old_output.write_bytes(b"stale")
            with self.assertRaisesRegex(ValueError, "old result: build/opforge"):
                runner.verify_fresh_directory(root, "build/opforge")

    def test_telemetry_required_but_cannot_replace_successful_assembly(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            manifest = {"bootstrap_defines": sorted(
                LEGACY_INSTRUMENTATION_DEFINES - {"OPFORGE_CAPTURE_TELEMETRY"}
            )}
            result = {"success": True}
            runner.add_telemetry(result, root, manifest)
            self.assertFalse(result["success"])
            self.assertTrue(result["assembly_success"])
            words = [0] * 570
            words[0], words[28] = 0x4D454D44, 1000
            words[19:28] = [0, 1, 0, 0, 1, 50, 0, 1, 100]
            words[31] = 1000
            for native_success, errors, accepted in [(True, 0, True), (False, 0, False), (True, 32, False)]:
                words[29] = errors
                (root / "memory.bin").write_bytes(struct.pack(">570I", *words))
                result = {"success": native_success}
                runner.add_telemetry(result, root, manifest)
                self.assertEqual(result["success"], accepted)
                self.assertEqual(result["assembly_success"], native_success)
            words[29], words[31] = 0, 1100
            (root / "memory.bin").write_bytes(struct.pack(">570I", *words))
            result = {"success": True}
            runner.add_telemetry(result, root, manifest)
            self.assertFalse(result["telemetry_completed"])

    def test_capture_summary_is_required_and_cannot_replace_artifact_proof(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            words = [0] * 570
            words[0], words[28] = 0x4D454D44, 1000
            words[19:28] = [0, 1, 0, 0, 1, 50, 0, 1, 100]
            words[31] = 1000
            (root / "memory.bin").write_bytes(struct.pack(">570I", *words))
            manifest = {"bootstrap_defines": sorted(LEGACY_INSTRUMENTATION_DEFINES)}
            # Exercise report/artifact authority with a fixed layout fixture;
            # keep live source-layout parsing separate from this fixture.
            record_fields = [f"Field{i} .long ?" for i in range(13)]
            capture_source = ("Record .struct\n" + "\n".join(record_fields) +
                              "\nLine .word ?\nCount .byte ?\nRootFile .byte ?\n"
                              "Tokens .byte ?\n.endstruct\nHEADER_BYTES = Record.Tokens\n")
            files = {"src/assembler/source/capture.asm": capture_source.encode()}
            result = {"success": True}
            runner.add_telemetry(result, root, manifest, files)
            self.assertFalse(result["success"])
            self.assertIsNone(result["capture_ownership"])
            phases = [*range(400, 407), *range(416, 421),
                      *range(424, 429), *range(432, 437)]
            rows = []
            for phase in phases:
                f, l, r = (1, 0, 7) if phase == 400 else (0, 0, 0)
                rows.append(f"progress p={phase:08x} f={f:08x} l={l:08x} r={r:08x} m=00000000")
            rows.extend((
                "progress p=0000016d f=00000001 l=00001000 r=00000800 m=00000000",
                "progress p=0000016e f=00002000 l=00000000 r=00000000 m=00000000",
            ))
            (root / "assembly.stdout").write_text("\n".join(rows))
            for native_success in (True, False):
                result = {"success": native_success}
                runner.add_telemetry(result, root, manifest, files)
                self.assertTrue(result["telemetry_completed"])
                self.assertEqual(result["success"], native_success)
                self.assertEqual(result["capture_ownership"]["boundary_mask"], 7)
                self.assertEqual(result["record_growth"], {
                    "completed": 1, "write_bytes": 4096, "read_bytes": 2048,
                    "released_capacity": 8192,
                })
            (root / "assembly.stdout").write_text("\n".join(rows[:-1]))
            result = {"success": True}
            runner.add_telemetry(result, root, manifest, files)
            self.assertFalse(result["success"])
            self.assertFalse(result["telemetry_completed"])

    def test_capture_bundle_requires_its_report_gate_before_transfer(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            self.bundle(root, True)
            manifest = json.loads((root / "manifest.json").read_text())
            manifest["bootstrap_defines"] = [
                "OPFORGE_DEBUG_CONTRACTS", "OPFORGE_MEMORY_TELEMETRY",
                "OPFORGE_MEMORY_TELEMETRY_LOCAL_EXPORT", "OPFORGE_CAPTURE_TELEMETRY",
            ]
            (root / "manifest.json").write_text(json.dumps(manifest))
            with self.assertRaisesRegex(ValueError, "requires preparation progress"):
                runner.load_bundle(root)

    def test_incompatible_filename_bundle_stops_before_transfer(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            (root / "manifest.json").write_text(json.dumps({
                "release_defines": [],
                "filename_mapping": "identity; source include literals are unchanged",
                "classic_filename_compatible": False,
            }))
            with self.assertRaisesRegex(ValueError, "filenames over 30 bytes"):
                runner.load_bundle(root)

    def result(self, *, rc=0, marker="fresh case", output=b"oracle", missing=False):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for name, data in {
                "input": b"source",
                "start.marker": f"START {marker}".encode(),
                "done.marker": f"DONE {marker}".encode(),
                "exitcode": str(rc).encode(),
                "start.time": b"Thursday 01-Oct-26 23:59:58",
                "end.time": b"Friday 02-Oct-26 00:00:03",
                "output.hunk": output,
            }.items():
                (root / name).write_bytes(data)
            if missing:
                (root / "input").unlink()
            return runner.inspect_result(root, {"input": b"source"}, b"oracle", "fresh case", 5.5)

    def test_exact_completed_case_has_guest_time_across_midnight(self):
        result = self.result()
        self.assertTrue(result["success"])
        self.assertEqual(result["guest_overall_seconds"], 5)

    def test_launcher_success_cannot_hide_assembler_failure_or_mismatch(self):
        self.assertFalse(self.result(rc=20)["success"])
        self.assertFalse(self.result(output=b"different")["success"])

    def test_inspect_result_reads_only_validated_source_directed_output(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            for name, data in {
                "input": b"source",
                "start.marker": b"START fresh",
                "done.marker": b"DONE fresh",
                "exitcode": b"0",
                "start.time": b"10:00:00",
                "end.time": b"10:00:01",
            }.items():
                (root / name).write_bytes(data)
            output = root / "build/opforge"
            output.parent.mkdir()
            output.write_bytes(b"oracle")
            result = runner.inspect_result(
                root, {"input": b"source"}, b"oracle", "fresh", 1.1,
                native_output_file="build/opforge")
            self.assertTrue(result["success"])
            self.assertEqual(result["output_file"], "build/opforge")
            output.write_bytes(b"different")
            self.assertFalse(runner.inspect_result(
                root, {"input": b"source"}, b"oracle", "fresh", 1.1,
                native_output_file="build/opforge")["success"])
            with self.assertRaisesRegex(ValueError, "Unsupported native output file"):
                runner.inspect_result(root, {"input": b"source"}, b"oracle", "fresh", 1.1,
                                      native_output_file="../output.hunk")

    def test_stale_markers_or_incomplete_copy_cannot_prove_completion(self):
        for options in ({"marker": "old case"}, {"missing": True}):
            with self.subTest(options=options), self.assertRaises(ValueError):
                self.result(**options)

    def test_guest_clock_failure_is_not_reported_as_zero(self):
        self.assertIsNone(runner.guest_seconds("no clock", "no clock", 5))
        self.assertIsNone(runner.guest_seconds("10:00:00", "09:00:00", 5))

    def test_guest_script_preserves_exit_before_date_and_binds_markers(self):
        script = runner.guest_script("Development:opforge-fresh", "fresh case", "opforge --runtime-package p.bin -i src/entry.asm --hunk output.hunk")
        self.assertIn("Echo $RC >exitcode\nC:Date >end.time", script)
        self.assertIn('Echo "START fresh case"', script)
        self.assertNotIn("MakeDir scratch", script)
        disk_script = runner.guest_script(
            "Development:opforge-fresh", "fresh case",
            "opforge --runtime-package p.bin -i src/entry.asm --hunk output.hunk --capture-dir scratch",
            capture_mode="disk",
        )
        self.assertLess(disk_script.index("MakeDir scratch"), disk_script.index('Echo "START fresh case"'))
        self.assertLess(disk_script.index("MakeDir scratch"), disk_script.index("C:Date >start.time"))
        self.assertIn('Echo "DONE fresh case"', script)
        self.assertLessEqual(max(map(len, script.splitlines())), 255)

    def test_invocation_uses_classic_shell_redirection_without_extra_arguments(self):
        command = "opforge --runtime-package p.bin -i src/entry.asm --hunk output.hunk -M src -I src/debug"
        script = runner.guest_script("Development:opforge-fresh", "fresh case", command)
        self.assertIn("opforge >assembly.stdout --runtime-package p.bin -i src/entry.asm --hunk output.hunk -M src -I src/debug\n", script)
        self.assertNotIn("*>", script)
        self.assertIn("If EXISTS C:CPU\nC:CPU >>environment.txt\nEndIf\n", script)


if __name__ == "__main__":
    unittest.main()
