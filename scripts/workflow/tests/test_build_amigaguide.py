# SPDX-License-Identifier: GPL-3.0-or-later
import re
import shutil
import sys
import unittest
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import build_amigaguide as guide


class AmigaGuideTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.text = guide.GUIDE.read_text(encoding="ascii")

    def test_manual_is_current_and_covers_each_heading(self):
        self.assertTrue(self.text.startswith(f"@database {guide.GUIDE.name}\n"))
        self.assertIn(guide.source_stamp(), self.text.splitlines())
        headings = re.findall(r"^#+ ", guide.SOURCE.read_text(encoding="utf-8"), re.M)
        self.assertEqual(self.text.count("\n@node "), len(headings))
        self.assertEqual(self.text.count("\n@endnode\n"), len(headings))

    def test_navigation_and_link_buttons_reach_every_page(self):
        nodes = re.findall(r'^@node (\S+) "[^"\n]+"\n(.*?)^@endnode$', self.text, re.M | re.S)
        names = [name for name, _ in nodes]
        self.assertEqual(names[0], "MAIN")
        self.assertEqual(len(names), len(set(name.lower() for name in names)))
        self.assertIn("\n@index INDEX\n", self.text)
        self.assertIn("INDEX", names)
        links = {}
        for i, (name, body) in enumerate(nodes):
            self.assertIn("@toc MAIN\n", body)
            if i:
                self.assertIn(f"@prev {names[i - 1]}\n", body)
            if i + 1 < len(nodes):
                self.assertIn(f"@next {names[i + 1]}\n", body)
            targets = re.findall(r'@\{"[^"\n]+" link ([\w-]+)\}', body)
            self.assertEqual(len(targets), body.count('@{"'), name)
            links[name] = set(targets)
            self.assertFalse(links[name].difference(names), name)
        reached, pending = set(), {"MAIN"}
        while pending:
            name = pending.pop()
            reached.add(name)
            pending.update(links[name] - reached)
        self.assertEqual(reached, set(names))

    def test_assembly_examples_preserve_literal_guide_characters(self):
        self.assertIn(r".EMIT\@1 .value", self.text)
        self.assertIn(r"\\n  \\r  \\t  \\0  \\xHH", self.text)
        self.assertEqual(guide.escape(r"@node \@{b}"), r"\@node \\\@{b}")

    def test_workbench_project_icon_opens_multiview(self):
        icon = guide.GUIDE.with_suffix(".guide.info")
        self.assertLessEqual(len(icon.name), 30)
        data = icon.read_bytes()
        self.assertEqual(data[:4], bytes.fromhex("e3100001"))
        self.assertEqual(data[48], 4)
        self.assertIn(b"SYS:Utilities/MultiView\0", data)

    @unittest.skipUnless(shutil.which("pandoc"), "regeneration requires Pandoc")
    def test_checked_in_render_is_reproducible(self):
        self.assertEqual(guide.generate(), guide.GUIDE.read_bytes())
