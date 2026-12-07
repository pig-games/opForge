"""End-to-end test: requires OPFORGE pointing to the built desktop CLI."""
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

from render import load_tree, render


class DemoTest(unittest.TestCase):
    def test_assembled_tree(self):
        assembler = os.environ.get("OPFORGE")
        if not assembler:
            self.fail("Set OPFORGE to the desktop opforge CLI executable")
        with tempfile.TemporaryDirectory() as directory:
            binary = Path(directory) / "editor.bin"
            subprocess.run(
                [assembler, "--bin", str(binary), str(Path(__file__).with_name("editor.asm"))],
                check=True, capture_output=True, text=True,
            )
            root = load_tree(binary.read_bytes())
        self.assertEqual((root.kind, root.text), ("EditorPane", "opForge IDE"))
        self.assertEqual([node.kind for node in root.children], ["Toolbar", "Status"])
        button, = root.children[0].children
        self.assertEqual((button.kind, button.text, button.handler),
                         ("Button", "Build", "buildProject"))
        self.assertEqual(root.children[1].children, [])
        expected = Path(__file__).with_name("editor.txt").read_text(encoding="utf-8")
        self.assertEqual(render(root, ansi=False), expected)
        self.assertIn("\033[1;36m", render(root))

    def test_rejects_incomplete_data(self):
        for data in (b"", b"OFUI1\0", b"OFUI1\1Button\0Build\0handler\0"):
            with self.subTest(data=data), self.assertRaises(ValueError):
                load_tree(data)


if __name__ == "__main__":
    unittest.main()
