# SPDX-License-Identifier: GPL-3.0-or-later
import sys
import unittest
from pathlib import Path
from unittest.mock import patch

sys.path.insert(0, str(Path(__file__).resolve().parents[1]))
import build_reference_manual as manual


class ReferenceManualTests(unittest.TestCase):
    def render(self, attributes="", notes="<th>Notes</th>"):
        html = (
            '<h3 id="a2-assignment-operators">A.2</h3><pre><code>= +=</code></pre>'
            '<h3 id="a3-scope-behavior-at-a-glance">A.3</h3><p>Scope</p>'
            f'<table><thead><tr{attributes}><th>Construct</th><th>Definition lookup</th>'
            f'<th>Expansion form</th><th>Scope impact at call site</th>{notes}</tr></thead></table>'
            '<table><thead><tr><th>Other</th></tr></thead></table>'
            '<h2 id="alphabetical-index">Index</h2>'
        )
        with patch.object(manual.subprocess, "check_output", return_value=html):
            return manual.render_html(manual.SOURCE, "main")

    def test_scope_columns_with_and_without_pandoc_header_class(self):
        for attributes in ("", ' class="header"'):
            with self.subTest(attributes=attributes):
                result = self.render(attributes)
                self.assertEqual(result.count('<table class="scope-comparison">'), 1)
                self.assertEqual(result.count('<col style="width:'), 5)
                self.assertIn('<table><thead><tr><th>Other</th>', result)

    def test_scope_layout_rejects_an_incomplete_header(self):
        with self.assertRaisesRegex(ValueError, "Expected one scope comparison table"):
            self.render(notes="")
