# SPDX-License-Identifier: GPL-3.0-or-later
"""Tests for the deliberately narrow, non-writing migration preview."""
import contextlib
import io
from pathlib import Path
import tempfile
import unittest

from mot_to_opforge import ConversionError, convert_file, main, RULES


class ConverterTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name)
        self.path = self.root / 'main.s'
        (self.root / 'data.i').write_bytes(b'    DC.B 1\n')

    def convert(self, data):
        self.path.write_bytes(data)
        result = convert_file(self.path)
        self.assertEqual(self.path.read_bytes(), data)
        return result

    def reject(self, data, reason=None):
        with self.assertRaises(ConversionError) as caught:
            self.convert(data)
        self.assertEqual(caught.exception.diagnostics[0].line, 1)
        if reason:
            self.assertIn(reason, str(caught.exception))

    def test_exact_preservation_and_idempotence(self):
        source = b'; comment\r\n\tINCLUDE "data.i" ; a\r\nbytes: DC.B $12,34 ; b\r\nlabel:\r\n\r\n'
        result = self.convert(source)
        self.assertEqual(result, b'.syntax opforge\r\n; comment\r\n\t.include "data.i" ; a\r\nbytes: .byte $12,34 ; b\r\nlabel:\r\n\r\n')
        self.assertEqual(self.convert(result), result)

    def test_local_binary_path_preserves_bytes_and_spelling(self):
        blob = self.root / 'pixels.bin'
        blob.write_bytes(b'\x00\xff')
        result = self.convert(b'    INCBIN "pixels.bin" ; raw\r\n')
        self.assertEqual(result, b'.syntax opforge\r\n    .incbin "pixels.bin" ; raw\r\n')
        self.assertEqual(self.convert(result), result)
        self.assertEqual(blob.read_bytes(), b'\x00\xff')
        self.reject(b'    INCBIN "missing.bin"')
        self.reject(b'    INCBIN "pixels.bin",1,2')

    def test_address_moves_and_sdk_banner(self):
        source = b"**Header\r\nstart: MOVE.L D0,A1 ; save\r\n\tmove.w d4,A2\n"
        result = self.convert(source)
        self.assertEqual(result, b".syntax opforge\r\n;*Header\r\nstart: movea.l D0,A1 ; save\r\n\tmovea.w d4,A2\n")
        self.assertEqual(self.convert(result), result)
        with self.assertRaisesRegex(ConversionError, 'Late .syntax'):
            self.convert(b" MOVEA.L D0,A1\n.syntax mot\n")
        for operand in (b'd8,a0', b'd1,a9', b'd1, a0', b'd1,d0', b'd1,a0 * text'):
            self.reject(b" move.l " + operand)

    def test_existing_syntax(self):
        result = self.convert(b'.syntax mot\n    DC.B 0,255,$ff\n')
        self.assertEqual(result, b'.syntax opforge\n    .byte 0,255,$ff\n')
        self.assertEqual(self.convert(result), result)

    def test_strings_and_explicit_padding_preserve_text(self):
        source = b'msg: DC.B "abc","A,B;C * D",0,\'x;*\',",",$ff ; *\r\n\tEVEN ; pad\r\n'
        result = self.convert(source)
        expected = b'.syntax opforge\r\n' + source.replace(b'DC.B', b'.byte').replace(b'EVEN', b'.fill byte, $ & 1, 0')
        self.assertEqual(result, expected)
        self.assertEqual(self.convert(result), result)

    def test_mixed_list_spacing_survives_conversion(self):
        source = b'    DC.B "text", $a0,\t0 ; keep\r\n'
        result = self.convert(source)
        self.assertEqual(result, b'.syntax opforge\r\n' + source.replace(b'DC.B', b'.byte'))
        self.assertEqual(self.convert(result), result)

    def test_unsafe_strings_and_alignment(self):
        for data in ('"unterminated', '"a""b"', '"é"', '""', r'"a\nb"', "'x',", "'x' 1",
                     '"x" ,1', '"x",*', "'x\t'", "'x' + 1"):
            with self.subTest(data=data):
                self.reject(f'    DC.B {data}\n'.encode(), 'byte')
        for line in (b'label: EVEN', b' EVEN 2', b'EVEN', b' CNOP 0,2'):
            with self.subTest(line=line):
                self.reject(line)

    def test_bytes_rejected(self):
        for operand in ('256', '-1', '+1', '$100', '1 ,2', '1 + 2', '1,,2', '$', ''):
            with self.subTest(operand=operand):
                self.reject(('    DC.B ' + operand + '\n').encode(), 'byte')

    def test_sdk_rules_are_comments_but_location_assignments_are_not(self):
        self.assertEqual(self.convert(b"*------ heading\n* === Title\n"),
                         b".syntax opforge\n;------ heading\n; === Title\n")
        self.reject(b"* = $200\n")

    def test_star_banners_preserve_text_and_line_endings(self):
        source = b"****\r\n* DC.B 9 ; ' quote\r\n*\tname\r\n*\r\n DC.B '*',1"
        result = self.convert(source)
        self.assertEqual(result, b".syntax opforge\r\n;***\r\n; DC.B 9 ; ' quote\r\n;\tname\r\n;\r\n .byte '*',1")
        self.assertEqual(self.convert(result), result)

    def test_linkage_lists_still_require_a_manual_object_decision(self):
        self.reject(b" XDEF _Left, _Right\n", "object output")
        self.reject(b" XREF _Left,_Right\n", "linker semantics")

    def test_report_groups_blockers_with_physical_lines(self):
        self.path.write_bytes(b"* Title\n XDEF _demo\n.loop:\n btst #5,$10200\n beq .loop\n"
                              b" move.w #0,$10202\n rts * text\n dc.b '*'\n")
        output = io.StringIO()
        with contextlib.redirect_stdout(output):
            self.assertEqual(main(['--report', str(self.root)]), 1)
        report = output.getvalue()
        self.assertIn('1/2 files blocked, 6 diagnostics', report)
        self.assertIn('4,6  Absolute address', report)
        self.assertIn('5  Unsized branch', report)
        self.assertIn('3  Dot-prefixed', report)
        self.assertIn('7  Inline', report)
        self.assertIn('data.i — no scanner blockers', report)
        self.assertNotIn('+++', report)
        for data, reason in [(b" beq.s destination", 'outside'), (b" move.w #0,$10000.l", 'outside'),
                             (b" move.l 'A*B',d0", 'outside')]:
            self.reject(data, reason)

    def test_ambiguity_and_unknowns(self):
        for source in (b'DC.B 1\n', b'INCLUDE "data.i"\n', b' * comment\n', b'*=$100\n', b'* = $100\n', b'    DC.B *\n', b'    move.l d0,d1\n', b'no_colon DC.B 1\n'):
            with self.subTest(source=source):
                self.reject(source)

    def test_import_only_repetition_is_not_a_source_rewrite(self):
        for op, args in [('dcb.b', '3,$7f'), ('dcb.w', '2,$1234'), ('dcb.l', '2,$89abcdef'),
                         ('dc.w', '$1234'), ('dc.l', '123456'), ('cnop', '0,4')]:
            with self.subTest(op=op):
                self.reject(f'    {op.upper()} {args}\n'.encode(), RULES[op][1])

    def test_rule_blockers(self):
        for key, (replacement, reason) in RULES.items():
            if key.startswith('@') or replacement != '-':
                continue
            with self.subTest(key=key):
                self.reject(('    ' + key.upper() + ' 1\n').encode(), reason)

    def test_include_paths(self):
        for name in ('missing.i', '../data.i', './data.i', '/data.i', 'SYS:data.i', 'data\\.i', 'data//x.i'):
            with self.subTest(name=name):
                self.reject(('    INCLUDE "' + name + '"\n').encode(), 'include')
        (self.root / 'alias.i').symlink_to(self.root / 'data.i')
        self.reject(b'    INCLUDE "alias.i"\n')
        self.reject(b'label: INCLUDE "data.i"\n')

    def test_encoding_and_line_endings(self):
        self.reject(b'; \xff\n', 'UTF-8')
        self.assertEqual(self.convert(b'; caf\xc3\xa9\r    DC.B 1'), b'.syntax opforge\r; caf\xc3\xa9\r    .byte 1')

    def test_collects_errors(self):
        self.path.write_bytes(b'    DS.B 1\n    DC.W 1\n')
        with self.assertRaises(ConversionError) as caught:
            convert_file(self.path)
        self.assertEqual([d.line for d in caught.exception.diagnostics], [1, 2])

    def test_late_invalid_and_incomplete_final_line(self):
        self.reject(b'.syntax unknown\n', 'Invalid')
        for prefix in (b'    DC.B 1\n', b'label:\n'):
            with self.assertRaises(ConversionError) as caught:
                self.convert(prefix + b'.syntax mot\n')
            self.assertEqual(caught.exception.diagnostics[0].line, 2)
        self.path.write_bytes(b'    DC.B 17')
        output = io.StringIO()
        with contextlib.redirect_stdout(output):
            self.assertEqual(main([str(self.path)]), 0)
        self.assertIn('-    DC.B 17\n\\ No newline at end of file\n+.syntax opforge\n+    .byte 17\n\\ No newline at end of file', output.getvalue())

    def test_duplicate_syntax(self):
        self.path.write_bytes(b'.syntax mot\n.syntax opforge\n')
        with self.assertRaises(ConversionError):
            convert_file(self.path)

    def test_tree_preview_is_deterministic_and_atomic(self):
        self.path.write_bytes(b'    DC.B 1\n')
        output = io.StringIO()
        with contextlib.redirect_stdout(output):
            self.assertEqual(main([str(self.root)]), 0)
        again = io.StringIO()
        with contextlib.redirect_stdout(again):
            self.assertEqual(main([str(self.root)]), 0)
        self.assertEqual(output.getvalue(), again.getvalue())
        self.assertIn('+.syntax opforge', output.getvalue())
        (self.root / 'bad.asm').write_bytes(b'    DS.B 1\n')
        output, error = io.StringIO(), io.StringIO()
        with contextlib.redirect_stdout(output), contextlib.redirect_stderr(error):
            self.assertEqual(main([str(self.root)]), 1)
        self.assertEqual(output.getvalue(), '')
        self.assertIn('bad.asm:1:', error.getvalue())
        self.assertEqual(self.path.read_bytes(), b'    DC.B 1\n')


if __name__ == '__main__':
    unittest.main()
