# SPDX-License-Identifier: GPL-3.0-or-later
import copy
from pathlib import Path
import unittest
from statement_expansion import apply_preview, ExpansionError, expand_file


class ExpansionTests(unittest.TestCase):
    def proposal(self):
        source = '; 🦀\r\n EVEN'
        target = {'uri': 'file:///main.s', 'version': 1}
        return source, {'before': source, 'after': '; 🦀\r\n .fill byte, $ & 1, 0',
            'edit': {'documentChanges': [{'textDocument': target, 'edits': [{
                'range': {'start': {'line': 1, 'character': 1}, 'end': {'line': 1, 'character': 5}},
                'newText': '.fill byte, $ & 1, 0'}]}]}}

    def test_checked_edits_preserve_crlf_unicode_and_missing_final_newline(self):
        source, proposal = self.proposal()
        self.assertEqual(apply_preview(source, proposal, 'file:///main.s', 1), proposal['after'])

    def test_stale_disabled_inconsistent_and_overlapping_edits_are_rejected(self):
        source, proposal = self.proposal()
        for mutate in [
            lambda p: p.update(disabled={'reason': 'Unsafe'}),
            lambda p: p.update(after='Wrong'),
            lambda p: p['edit']['documentChanges'][0]['textDocument'].update(version=2),
            lambda p: p['edit']['documentChanges'][0]['edits'].append(p['edit']['documentChanges'][0]['edits'][0]),
            lambda p: p['edit']['documentChanges'][0]['edits'][0]['range'].update(start={'line': 0, 'character': 3}),
        ]:
            broken = copy.deepcopy(proposal)
            mutate(broken)
            with self.assertRaises(ExpansionError):
                apply_preview(source, broken, 'file:///main.s', 1)

    def test_real_server_matches_editor_operation_without_writing(self):
        import tempfile
        server = Path(__file__).resolve().parents[1] / 'target/debug/opforge-lsp'
        if not server.exists():
            self.skipTest('build opforge-lsp for JSON-RPC integration test')
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            library = Path(__file__).resolve().parents[1] / 'support/compat/mot.i'
            (root / 'mot.i').write_bytes(library.read_bytes())
            path = root / 'main.s'
            before = b'.syntax mot\r\n.module main\r\n.use compat.mot (*)\r\n .byte 1\r\n EVEN\r\n DCB.B 2,7\r\n.endmodule\r\n'
            path.write_bytes(before)
            after = expand_file(path, server, [root], verify_binary=True)
            self.assertEqual(path.read_bytes(), before)
            self.assertEqual(after, before.replace(b'EVEN', b'.fill byte, $ & 1, 0').replace(b'DCB.B 2,7', b'.fill byte, 2, 7'))


if __name__ == '__main__':
    unittest.main()
