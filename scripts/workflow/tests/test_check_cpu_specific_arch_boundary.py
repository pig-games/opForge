import sys
import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import check_cpu_specific_arch_boundary as boundary


class CpuSpecificArchitectureBoundaryTests(unittest.TestCase):
    def test_all_repo_files_prunes_skipped_directories_before_descent(self):
        with tempfile.TemporaryDirectory() as temp_dir:
            root = Path(temp_dir)
            (root / "native").mkdir()
            (root / "native" / "runtime.asm").write_text(".module runtime\n")
            (root / ".git" / "objects").mkdir(parents=True)
            (root / ".git" / "objects" / "ignored.asm").write_text("ignored\n")
            (root / "target" / "generated").mkdir(parents=True)
            (root / "target" / "generated" / "ignored.rs").write_text("ignored\n")

            with patch.object(boundary, "REPO_ROOT", root):
                files = boundary.all_repo_files()

        self.assertEqual(files, [root / "native" / "runtime.asm"])

    def scan_native(self, source, terms=("bsr",)):
        with tempfile.TemporaryDirectory() as temp_dir:
            path = Path(temp_dir) / "runtime.asm"
            path.write_text(source)
            return boundary.scan_native_asm_file(
                path, "native/runtime.asm", "enforced", list(terms), []
            )

    def test_declared_macro_parameter_operand_is_not_a_directive(self):
        findings = self.scan_native(
            "LEVEL .macro tighter, token\n"
            "\tbsr.w .tighter\n"
            "\tbsr .TIGHTER ; case-insensitive parameter\n"
            "\t.endmacro\n"
        )
        self.assertEqual(findings, [])

    def test_declared_macro_parameter_can_be_first_register_mask_operand(self):
        findings = self.scan_native(
            "SAVE .macro saved\n"
            "\tmovem.l .saved, -(sp)\n"
            "\t.endmacro\n",
            terms=("movem",),
        )
        self.assertEqual(findings, [])

    def test_declared_macro_parameter_can_be_indexed_address_operand(self):
        findings = self.scan_native(
            "LIFE_ADD .macro field, amount\n"
            "\tlea .field(a6), a0\n"
            "\t.endmacro\n",
            terms=("lea",),
        )
        self.assertEqual(findings, [])

    def test_declared_macro_parameter_can_have_arithmetic_suffix(self):
        findings = self.scan_native(
            "IMPORT_ENTRY .macro entrySlotArg\n"
            "\tlea .entrySlotArg+IMPORT_VIEW_SAVED_BYTES(sp), a1\n"
            "\t.endmacro\n",
            terms=("lea",),
        )
        self.assertEqual(findings, [])

    def test_segment_parameter_exception_stays_inside_its_definition(self):
        findings = self.scan_native(
            "open .segment base=4.w\n"
            "\tmovea.l .base, a6\n"
            "\t.endsegment\n"
            "\tmovea.l .base, a6\n"
            "movea .segment operand\n"
            "\t.ends\n",
            terms=("movea",),
        )
        self.assertEqual([finding.line for finding in findings], [4, 5])

    def test_macro_parameters_do_not_hide_definitions_or_data(self):
        findings = self.scan_native(
            "LEVEL .macro tighter, block, byte, word\n"
            "\tbsr .block\n"
            "\tbsr .byte 1\n"
            "\tbsr .word 1\n"
            "bsr .macro target\n"
            "\t.endmacro\n"
            "\t.endmacro\n"
        )
        self.assertEqual([finding.line for finding in findings], [2, 3, 4, 5])

    def test_macro_parameter_exception_does_not_hide_cpu_named_macro_label(self):
        findings = self.scan_native(
            "LEVEL .macro tighter\n"
            "\tbsr .tighter+bsr\n"
            "bsr .macro target\n"
            "\t.endmacro\n"
            "\t.endmacro\n"
        )
        self.assertEqual([finding.line for finding in findings], [3])

    def test_macro_parameter_exception_keeps_directives_and_labels_scanned(self):
        findings = self.scan_native(
            "bsr .macro saved, block, word, byte\n"
            "\tbsr .block, d0\n"
            "\tbsr .word, d0\n"
            "\tbsr .byte, d0\n"
            "bsr .macro target\n"
            "bsr\n"
            "\t.endmacro\n"
            "\t.endmacro\n"
        )
        self.assertEqual([finding.line for finding in findings], [1, 2, 3, 4, 5, 6])

    def test_parameter_exception_does_not_escape_its_macro(self):
        findings = self.scan_native(
            "LEVEL .macro tighter\n"
            "\tbsr.w .tighter\n"
            "\t.endmacro\n"
            "\tbsr.w .tighter\n"
            "OTHER .macro other\n"
            "\tbsr.w .tighter\n"
            "\t.endmacro\n"
        )
        self.assertEqual([finding.line for finding in findings], [4, 6])

    def test_indexed_macro_parameter_exception_does_not_escape_its_macro(self):
        findings = self.scan_native(
            "LIFE_ADD .macro field\n"
            "\tlea .field(a6), a0\n"
            "\t.endmacro\n"
            "\tlea .field(a6), a0\n"
            "OTHER .macro other\n"
            "\tlea .field(a6), a0\n"
            "\t.endmacro\n",
            terms=("lea",),
        )
        self.assertEqual([finding.line for finding in findings], [4, 6])

    def test_print_violations_can_skip_report_mutation(self):
        violation = boundary.Violation(
            path="native/runtime.asm",
            line=1,
            column=1,
            term="d0",
            text="move.l d0,d1",
            severity="error",
            scan_scope="enforced",
        )
        with (
            patch.object(boundary, "write_enforced_report") as write_enforced,
            patch.object(boundary, "write_warning_scan_report") as write_warning,
            patch.object(boundary, "clear_report") as clear_report,
        ):
            boundary.print_violations([violation], reports_enabled=False)

        write_enforced.assert_not_called()
        write_warning.assert_not_called()
        clear_report.assert_not_called()


if __name__ == "__main__":
    unittest.main()
