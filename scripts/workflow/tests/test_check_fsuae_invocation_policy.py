import sys
import textwrap
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
from check_fsuae_invocation_policy import validate_invocation


class FsUaePolicyTests(unittest.TestCase):
    def test_equivalent_prose_has_no_effect(self):
        command = textwrap.dedent("""\
            ```sh
            OPFORGE_FS_UAE_SMOKE=1 \\
            OPFORGE_FS_UAE_ARGS='{fsuae_config}' \\
            cargo test -p asm external_fs_uae_hunk_smoke -- --nocapture --test-threads=1
            ```
        """)
        for intro in ("The known-good invocation for FS-UAE is:",
                      "Pick one smoke test and run the following command.",
                      ""):
            with self.subTest(intro=intro):
                document = f"{intro}\n\n```rust\n// Unrelated example.\n```\n\n{command}"
                self.assertEqual(validate_invocation(document, "guide.md"), [])

    def test_invalid_invocations_fail(self):
        cases = (
            ("cargo test external_fs_uae_x", "requires `--test-threads=1`"),
            ("cargo test external_fs_uae_x -- --test-threads=2", "requires `--test-threads=1`"),
            ("cargo test external_fs_uae_x -- -- --test-threads=1", "requires `--test-threads=1`"),
            ("OPFORGE_FS_UAE_TESTS=1 cargo test x -- --test-threads=1", "supported"),
            ("OPFORGE_FS_UAE_SMOKE=1 cargo test -p asm -- --test-threads=1", "test filter"),
            ("export OPFORGE_FS_UAE_SMOKE=1\ncargo test x -- --test-threads=1", "attach"),
            ("OPFORGE_FS_UAE_SMOKE=1\ncargo test x -- --test-threads=1", "attach"),
            ("cargo test external_fs_uae_x # --test-threads=1", "requires `--test-threads=1`"),
            ("cargo test external_fs_uae_x; cargo test x -- --test-threads=1",
             "requires `--test-threads=1`"),
        )
        for command, message in cases:
            with self.subTest(command=command):
                document = f"Known-good invocation.\n\n```sh\n{command}\n```"
                self.assertTrue(any(message in error for error in validate_invocation(document, "guide.md")))

    def test_shell_forms_and_unrelated_commands(self):
        text = textwrap.dedent("""\
            # OPFORGE_FS_UAE_SMOKE=1 cargo test
            cargo test -p asm
            env OPFORGE_FS_UAE_SMOKE='1' cargo test --package asm selected_test -- --test-threads 1
            OPFORGE_FS_UAE_SMOKE=1 scripts/workflow/run_native_reference_parity_completion.sh --verify
            cargo test -p asm external_fs_uae_x -- --nocapture --test-threads=1
            printf 'OPFORGE_FS_UAE_SMOKE=1 cargo test'
        """)
        self.assertEqual(validate_invocation(text), [])


if __name__ == "__main__":
    unittest.main()
