import argparse
import importlib.util
import json
from pathlib import Path
import sys
import struct
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, str(Path(__file__).parents[1]))
SPEC = importlib.util.spec_from_file_location(
    "fs_comparison", Path(__file__).parents[1] / "run_fs_uae_selfhost_comparison.py")
module = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(module)


class FullComparisonTests(unittest.TestCase):
    def incremental_case(self, root):
        path = root / "case.json"
        manifest = {"bootstrap_defines": ["OPFORGE_CAPTURE_TELEMETRY", "OPFORGE_MEMORY_TELEMETRY"],
                    "bootstrap_package_storage": "external", "output_package_storage": "external"}
        path.write_text(json.dumps({"incremental": True, "bootstrap_defines": manifest["bootstrap_defines"],
                                    "telemetry_manifest": manifest, "record_header_bytes": 44}))
        result_root = root / "result"
        result_root.mkdir()
        native = {"success": True, "incremental": True, "guest_protocol_completed": True,
                  "exact_rust_match": True, "cache_reuse_verified": True, "assembler_exit_code": 0,
                  "capture_mode": "disk", "linked_static_reserved_bytes": 500,
                  "changed_source": None}
        for phase, allocated in (("cold", 10000), ("warm", 5000)):
            words = [0] * 570
            words[0] = 0x4D454D44
            words[2], words[3], words[4] = allocated // 2, allocated, allocated
            words[19:28] = [1, 0, 1, 1, 0, 51, 1, 0, 101]
            words[28], words[31], words[44] = 1000, 1000, 1
            data = struct.pack(">570I", *words)
            (result_root / f"{phase}.memory.bin").write_bytes(data)
            decoded = module.runner.decode_memory_telemetry(data)
            native[f"{phase}_memory"] = {key: decoded[key] for key in (
                "live_owned_bytes", "peak_owned_bytes", "total_allocated_bytes", "total_freed_bytes",
                "runtime_prefix_bytes", "packed_source_bytes", "source_bytes_read", "eclock_hz")}
            native[f"{phase}_assembler_exit_code"] = 0
            phases = list(range(400, 407)) + [base + i for base in (416, 424, 432) for i in range(5)]
            rows = []
            for number in phases:
                values = [1, 0, 6] if number == 400 else [0, 0, 0]
                rows.append("progress " + " ".join(
                    f"{key}={value:08x}" for key, value in zip(
                        ("p", "f", "l", "r", "m"), (number, *values, 0))))
            (result_root / f"{phase}.stdout").write_text("\n".join(rows))
        (result_root / "native-result.json").write_text(json.dumps(native))
        return path, native

    def test_incremental_reporting_keeps_separate_validated_phase_receipts(self):
        with tempfile.TemporaryDirectory() as directory:
            path, native = self.incremental_case(Path(directory))
            with mock.patch.object(module.runner, "add_telemetry", side_effect=AssertionError("single run decoder")):
                result = module.process_case_result(path, 0)
            self.assertTrue(result["success"])
            self.assertTrue(result["telemetry_completed"])
            self.assertEqual(result["measurement_mode"], "instrumented")
            self.assertEqual(result["capture_mode"], "disk")
            self.assertEqual(result["bootstrap_package_storage"], "external")
            self.assertNotIn("instrumented_memory", result)
            self.assertNotIn("capture_ownership", result)
            self.assertEqual(result["instrumented_memory_phases"]["cold"]["total_allocated_bytes"], 10000)
            self.assertEqual(result["instrumented_memory_phases"]["warm"]["total_allocated_bytes"], 5000)
            self.assertEqual(result["capture_ownership_phases"]["warm"]["boundary_mask"], 6)
            self.assertNotIn("acquisition", result["capture_ownership_phases"]["warm"]["stages"])
            self.assertEqual(result["linked_static_plus_peak_owned_bytes_by_phase"], {"cold": 5500, "warm": 3000})
            self.assertEqual(json.loads((path.parent / "result/native-result.json").read_text()), native)
            self.assertEqual(json.loads((path.parent / "result.json").read_text()), result)

    def test_incremental_memory_validation_rejects_corruption_and_terminal_errors(self):
        for change, message in (({0: 0}, "magic"), ({1: 4}, "remain live"),
                                ({11: 4}, "remain live"), ({4: 1}, "unbalanced"),
                                ({29: 128}, "profiling error"), ({524: 1}, "allocation failures"),
                                ({28: 0}, "E-clock"), ({19: 0, 21: 0}, "phase clocks"),
                                ({31: 2000}, "stage clocks"), ({2: 1}, "differs from native")):
            with self.subTest(change=change), tempfile.TemporaryDirectory() as directory:
                path, _ = self.incremental_case(Path(directory))
                memory_path = path.parent / "result/warm.memory.bin"
                words = list(struct.unpack(">570I", memory_path.read_bytes()))
                for offset, value in change.items():
                    words[offset] = value
                memory_path.write_bytes(struct.pack(">570I", *words))
                result = module.process_case_result(path, 0)
                self.assertFalse(result["success"])
                self.assertFalse(result["telemetry_completed"])
                self.assertIn(message, " ".join(result["telemetry_diagnostics"]))

    def test_incremental_reporting_rejects_missing_phase_receipts_and_malformed_capture(self):
        for filename in ("cold.memory.bin", "warm.memory.bin", "cold.stdout", "warm.stdout"):
            with self.subTest(filename=filename), tempfile.TemporaryDirectory() as directory:
                path, _ = self.incremental_case(Path(directory))
                (path.parent / "result" / filename).unlink()
                self.assertFalse(module.process_case_result(path, 0)["success"])
        with tempfile.TemporaryDirectory() as directory:
            path, _ = self.incremental_case(Path(directory))
            (path.parent / "result/warm.stdout").write_text("progress p=bad\n")
            result = module.process_case_result(path, 0)
            self.assertFalse(result["success"])
            self.assertIn("malformed", " ".join(result["telemetry_diagnostics"]))

    def test_single_run_still_requires_all_capture_boundaries(self):
        with tempfile.TemporaryDirectory() as directory:
            path, native = self.incremental_case(Path(directory))
            native["incremental"] = False
            root = path.parent / "result"
            (root / "native-result.json").write_text(json.dumps(native))
            (root / "memory.bin").write_bytes((root / "warm.memory.bin").read_bytes())
            (root / "assembly.stdout").write_text((root / "warm.stdout").read_text())
            result = module.process_case_result(path, 0)
            self.assertFalse(result["success"])
            self.assertIn("successful assembly lacks capture ownership boundaries",
                          result["instrumented_memory"]["diagnostics"])

    def test_incremental_optional_instrumentation_and_changed_phase_cannot_be_omitted(self):
        with tempfile.TemporaryDirectory() as directory:
            path, _ = self.incremental_case(Path(directory))
            spec = json.loads(path.read_text())
            spec["telemetry_manifest"]["bootstrap_defines"].append("OPFORGE_HOTSPOT_TELEMETRY")
            path.write_text(json.dumps(spec))
            result = module.process_case_result(path, 0)
            self.assertFalse(result["success"])
            self.assertIn("missing hotspot summary", " ".join(result["telemetry_diagnostics"]))
        with tempfile.TemporaryDirectory() as directory:
            path, native = self.incremental_case(Path(directory))
            native["changed_source"] = {"guest_path": "src/main.asm"}
            native["changed_assembler_exit_code"] = 0
            (path.parent / "result/native-result.json").write_text(json.dumps(native))
            result = module.process_case_result(path, 0)
            self.assertFalse(result["success"])
            self.assertIn("changed.memory.bin", " ".join(result["telemetry_diagnostics"]))

    def test_incremental_telemetry_never_promotes_failed_or_missing_native_proof(self):
        changes = ({"success": False}, {"guest_protocol_completed": False}, {"exact_rust_match": False},
                   {"cache_reuse_verified": False}, {"assembler_exit_code": 20},
                   {"cold_assembler_exit_code": None}, {"warm_assembler_exit_code": 20}, {"warm_memory": None})
        for change in changes:
            with self.subTest(change=change), tempfile.TemporaryDirectory() as directory:
                path, native = self.incremental_case(Path(directory))
                native.update(change)
                (path.parent / "result/native-result.json").write_text(json.dumps(native))
                self.assertFalse(module.process_case_result(path, 0)["success"])
        with tempfile.TemporaryDirectory() as directory:
            path, _ = self.incremental_case(Path(directory))
            result = module.process_case_result(path, 101)
            self.assertFalse(result["success"])
            self.assertFalse(result["assembly_success"])
            self.assertEqual(result["test_exit_code"], 101)

    def test_plan_metadata_records_hardware_and_excludes_unrelated_environment(self):
        with tempfile.TemporaryDirectory() as directory:
            template = Path(directory) / "configured.fs-uae"
            template.write_text("cpu = 68040\nchip_memory = 2048\nzorro_iii_memory = 32768\nhard_drive_0 = private-drive\n")
            with mock.patch.dict(module.os.environ, {
                "OPFORGE_FS_UAE_CONFIG_TEMPLATE": str(template),
                "OPFORGE_FS_UAE_MEMORY_PROFILE": "existing",
                "OPFORGE_FS_UAE_GUEST_STACK_BYTES": "65536",
                "OPFORGE_FS_UAE_POST_START_TIMEOUT_MS": "7200000",
                "UNRELATED_SECRET": "must-not-appear",
            }, clear=True):
                record = module.reproducibility_metadata(argparse.Namespace(test_binary=None))
            self.assertEqual(record["config_template"]["hardware_settings"]["cpu"], "68040")
            self.assertEqual(record["config_template"]["sha256"], module.hashlib.sha256(template.read_bytes()).hexdigest())
            self.assertEqual(record["environment"]["OPFORGE_FS_UAE_POST_START_TIMEOUT_MS"], "7200000")
            self.assertEqual(record["environment"]["OPFORGE_FS_UAE_GUEST_STACK_BYTES"], "65536")
            serialized = json.dumps(record)
            self.assertNotIn("must-not-appear", serialized)
            self.assertNotIn("private-drive", serialized)
            self.assertEqual(record["existing_profile_zorro_iii_memory_kib"], 65536)

    def test_stages_frozen_workload_and_distinct_bootstrap_layouts(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            args = argparse.Namespace(output=root / "cases", baseline_bundle=root / "baseline",
                                      candidate_bundle=root / "candidate", baseline_source_root=root / "source",
                                      baseline_memory_bundle=root / "old-memory", candidate_memory_bundle=root / "new-memory")
            manifest = {"bootstrap_package_storage": "embedded", "bootstrap_defines": []}
            old = {"src/main.asm": b"old source", "opforge": b"old image"}
            candidate = dict(old, opforge=b"new image")
            releases = [(old, "old-case", {"comparison_role": "baseline", "workload_sha256": "workload"}),
                        (candidate, "new-case", {"comparison_role": "candidate"})]
            memories = []
            for role, size in (("baseline_memory", 64), ("candidate_memory", 56)):
                memories.append((root, {"bootstrap_defines": ["OPFORGE_CAPTURE_TELEMETRY"],
                                        "_validated_capture_record_header_bytes": size,
                                        "bootstrap_package_storage": "embedded",
                                        "embedded_packages": ["m68020--motorola68k.bin"],
                                        "output_package_storage": "embedded",
                                        "output_embedded_packages": ["m68020--motorola68k.bin"],
                                        "native_validation": "not_run"},
                                 dict(old, opforge=role.encode()), b"old oracle", role, role, {}))
            own = dict(candidate)
            own["src/main.asm"] = b"new source"
            own_manifest = dict(manifest, command="opforge src --capture-dir scratch")
            with (mock.patch.object(module.comparison, "load_comparison", return_value=(manifest, b"old oracle", releases)),
                  mock.patch.object(module.comparison, "load_memory_cases", return_value=memories),
                  mock.patch.object(module.runner, "load_bundle", return_value=(own_manifest, own, b"new image", "selfhost"))):
                cases = module.prepare_cases(args)
            self.assertEqual(len(cases), 5)
            for path in cases:
                spec = json.loads(path.read_text())
                self.assertEqual(spec["capture_mode"], "disk")
                self.assertEqual(spec["native_output_file"], "build/opforge")
            specifications = [json.loads(path.read_text()) for path in cases]
            self.assertEqual([spec.get("input_command") for spec in specifications],
                             [None, None, None, None, "src"])
            self.assertTrue(all("default_capture" not in spec for spec in specifications))
            self.assertEqual([spec["record_header_bytes"] for spec in specifications], [None, None, 64, 56, None])
            for spec in specifications[2:4]:
                telemetry = spec["telemetry_manifest"]
                self.assertEqual(telemetry["bootstrap_package_storage"], "embedded")
                self.assertEqual(telemetry["output_package_storage"], "embedded")
                self.assertEqual(telemetry["embedded_packages"], ["m68020--motorola68k.bin"])
                self.assertEqual(telemetry["output_embedded_packages"], ["m68020--motorola68k.bin"])
                self.assertEqual(telemetry["native_validation"], "not_run")
            self.assertEqual([spec["oracle"]["digest"] for spec in specifications[:4]],
                             [module.runner.fnv(b"old oracle")] * 4)
            for path in cases[:4]:
                self.assertEqual((path.parent / "inputs/src/main.asm").read_bytes(), b"old source")
            self.assertEqual((cases[4].parent / "inputs/src/main.asm").read_bytes(), b"new source")

    def test_external_runtime_package_is_staged_with_frozen_and_current_sources(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            args = argparse.Namespace(output=root / "cases", baseline_bundle=root / "baseline",
                                      candidate_bundle=root / "candidate", baseline_source_root=root / "source",
                                      baseline_memory_bundle=None, candidate_memory_bundle=None)
            runtime = module.runner.SELF_HOST_ARCHIVE
            common = module.runner.SELF_HOST_COMMON
            manifest = {"bootstrap_package_storage": "external", "output_package_storage": "external",
                        "runtime_package_file": runtime, "bootstrap_defines": [], "command": "opforge src",
                        "capture_mode": "disk", "default_capture_directory": "build/scratch"}
            frozen = {"src/main.asm": b"frozen", "opforge": b"old", runtime: b"verified package", common: b"verified common"}
            current = {"src/main.asm": b"current", "opforge": b"new", runtime: b"verified package", common: b"verified common"}
            releases = [(frozen, "baseline", {"comparison_role": "baseline", "workload_sha256": "workload"})]
            with (mock.patch.object(module.comparison, "load_comparison", return_value=(manifest, b"old", releases)),
                  mock.patch.object(module.comparison, "load_memory_cases", return_value=[]),
                  mock.patch.object(module.runner, "load_bundle", return_value=(manifest, current, b"new", "current"))):
                cases = module.prepare_cases(args)
            self.assertEqual(len(cases), 2)
            for path in cases:
                spec = json.loads(path.read_text())
                package = next(row for row in spec["files"] if row["guest_path"] == runtime)
                self.assertEqual((path.parent / package["path"]).read_bytes(), b"verified package")
                self.assertEqual(package["digest"], module.runner.fnv(b"verified package"))
                dictionary = next(row for row in spec["files"] if row["guest_path"] == common)
                self.assertEqual((path.parent / dictionary["path"]).read_bytes(), b"verified common")
                self.assertEqual(dictionary["digest"], module.runner.fnv(b"verified common"))
                self.assertEqual(spec["native_output_file"], "build/opforge")
                self.assertEqual(spec["input_command"], "src")
                self.assertTrue(spec["default_capture"])

    def test_failed_case_does_not_prevent_later_case_execution(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            paths = []
            for index in range(2):
                case = root / str(index)
                case.mkdir()
                path = case / "case.json"
                path.write_text(json.dumps({"bootstrap_defines": []}))
                paths.append(path)
            def execute(command, *, env, stdout, stderr):
                case = Path(env["OPFORGE_FULL_COMPARISON_CASE"]).parent
                if case.name == "1":
                    (case / "result").mkdir()
                    (case / "result/native-result.json").write_text(json.dumps({"success": True}))
                return mock.Mock(returncode=1 if case.name == "0" else 0)
            args = argparse.Namespace(output=root, test_binary=root / "test-binary")
            with mock.patch.object(module.subprocess, "run", side_effect=execute) as run:
                self.assertFalse(module.execute_cases(args, paths))
            self.assertEqual(run.call_count, 2)
            records = json.loads((root / "results.json").read_text())
            self.assertEqual([row["result"]["success"] for row in records], [False, True])

    def test_raw_disk_capture_mode_survives_missing_manifest_default(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            case = root / "case"
            case.mkdir()
            path = case / "case.json"
            path.write_text(json.dumps({
                "bootstrap_defines": ["OPFORGE_CAPTURE_TELEMETRY"],
                "telemetry_manifest": {"bootstrap_defines": ["OPFORGE_CAPTURE_TELEMETRY"]},
                "record_header_bytes": None,
            }))

            def execute(command, *, env, stdout, stderr):
                result_path = Path(env["OPFORGE_FULL_COMPARISON_CASE"]).parent / "result/native-result.json"
                result_path.parent.mkdir()
                result_path.write_text(json.dumps({"success": True, "capture_mode": "disk"}))
                return mock.Mock(returncode=0)

            received = {}

            def add_telemetry(result, result_root, manifest, *, record_header_bytes=None):
                received["capture_mode"] = manifest.get("capture_mode", "resident")
                result["capture_mode"] = received["capture_mode"]
                result["assembly_success"] = result["success"]

            args = argparse.Namespace(output=root, test_binary=root / "test-binary")
            with (mock.patch.object(module.subprocess, "run", side_effect=execute),
                  mock.patch.object(module.runner, "add_telemetry", side_effect=add_telemetry)):
                module.execute_cases(args, [path])
            result = json.loads((case / "result.json").read_text())
            self.assertEqual(received["capture_mode"], "disk")
            self.assertEqual(result["capture_mode"], "disk")
            self.assertTrue(result["assembly_success"])


if __name__ == "__main__":
    unittest.main()
