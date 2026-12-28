# SPDX-License-Identifier: GPL-3.0-or-later
import importlib.util
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

SPEC = importlib.util.spec_from_file_location(
    'release_docs', Path(__file__).resolve().parents[1] / 'release_docs.py')
release_docs = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(release_docs)
SHA = '1234567890abcdef' * 2 + '12345678'


class ReleaseDocsTests(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory()
        self.addCleanup(self.temp.cleanup)
        self.root = Path(self.temp.name) / 'checkout'
        self.drawer = Path(self.temp.name) / 'package'
        self.root.mkdir()
        self.drawer.mkdir()

    def write(self, name, text, shipped=False):
        source = self.root / name
        source.parent.mkdir(parents=True, exist_ok=True)
        source.write_text(text)
        if shipped:
            destination = self.drawer / name
            destination.parent.mkdir(parents=True, exist_ok=True)
            shutil.copyfile(source, destination)

    def stage(self):
        release_docs.stage_links(self.drawer, SHA, self.root)
        return (self.drawer / 'README.md').read_text()

    def test_local_files_directories_and_fragments_remain_local(self):
        text = '[manual](documentation/manual.md#intro) [dir](documentation/) [self](#intro)'
        self.write('README.md', text, True)
        self.write('documentation/manual.md', '# Intro', True)
        self.assertEqual(self.stage(), text)
        self.assertEqual((self.root / 'README.md').read_text(), text)

    def test_checkout_targets_are_pinned_and_encoded(self):
        self.write('README.md', '[file](source/a\\(b\\).rs#item) [dir](source)', True)
        self.write('source/a(b).rs', '')
        text = self.stage()
        self.assertIn(f'/blob/{SHA}/source/a%28b%29.rs#item', text)
        self.assertIn(f'/tree/{SHA}/source', text)

    def test_angle_reference_image_and_titles(self):
        self.write('source/a b.rs', '')
        self.write('source/img.png', '')
        # Markdown spaces require angle brackets; reference syntax uses them too.
        self.write('README.md', '[a](<source/a b.rs> "title")\n[ref]: <source/a b.rs> "title"\n![image](source/img.png)', True)
        text = self.stage()
        self.assertEqual(text.count(f'/blob/{SHA}/source/a%20b.rs'), 2)
        self.assertIn(' "title"', text)
        self.assertIn(f'/blob/{SHA}/source/img.png', text)

    def test_shipped_header_uses_its_installed_location(self):
        self.write('README.md', '[header](crates/opforge-ffi/opforge.h)', True)
        self.write('documentation/intro.md', '[header](../crates/opforge-ffi/opforge.h?raw=1#here)', True)
        self.write('crates/opforge-ffi/opforge.h', 'header')
        (self.drawer / 'opforge.h').write_text('header')
        self.assertEqual(self.stage(), '[header](opforge.h)')
        self.assertEqual((self.drawer / 'documentation/intro.md').read_text(),
                         '[header](../opforge.h?raw=1#here)')

    def test_code_and_external_links_are_untouched(self):
        text = ('`[x](absent)`\n``[x](absent)``\n```md\n[x](absent)\n```\n'
                '~~~\n[x](absent)\n~~~\n    [x](absent)\n'
                '[external](https://example.com/a) [mail](mailto:a@example.com)')
        self.write('README.md', text, True)
        self.assertEqual(self.stage(), text)

    def test_missing_target_fails_before_any_rewrite(self):
        text = '[valid](source.rs) [typo](missing.rs)'
        self.write('README.md', text, True)
        self.write('source.rs', '')
        with self.assertRaisesRegex(ValueError, 'missing link target'):
            self.stage()
        self.assertEqual((self.drawer / 'README.md').read_text(), text)

    def test_escape_and_absolute_paths_fail(self):
        for path in ('../outside', '%2e%2e/outside', '/etc/passwd', 'a%5cb'):
            with self.subTest(path=path):
                self.write('README.md', f'[bad]({path})', True)
                with self.assertRaises(ValueError):
                    self.stage()

    def test_sha_and_source_alias_are_rejected(self):
        for revision in ('main', 'a' * 39, 'g' * 40):
            with self.assertRaises(ValueError):
                release_docs.stage_links(self.drawer, revision, self.root)
        with self.assertRaises(ValueError):
            release_docs.stage_links(self.root, SHA, self.root)

    def test_directory_link_escape_is_rejected(self):
        self.write('README.md', '[bad](escape/file)', True)
        self.write('outside/file', 'outside the drawer')
        link = self.drawer / 'escape'
        if sys.platform == 'win32':
            # A directory junction exercises resolution without administrator rights.
            subprocess.run(['cmd.exe', '/d', '/c', 'mklink', '/J', 'escape', r'..\checkout\outside'],
                           cwd=self.drawer, capture_output=True, check=True)
        else:
            link.symlink_to(self.root / 'outside', target_is_directory=True)
        self.assertTrue(link.samefile(self.root / 'outside'))
        with self.assertRaisesRegex(ValueError, 'escapes package'):
            self.stage()

    def test_balanced_parentheses_and_nested_document(self):
        self.write('README.md', '[x](source/a(b).rs "title")', True)
        self.write('documentation/readme.md', '[x](../source/a(b).rs)', True)
        self.write('source/a(b).rs', '')
        self.assertIn('a%28b%29.rs "title"', self.stage())
        self.assertIn(f'/blob/{SHA}/source/',
                      (self.drawer / 'documentation/readme.md').read_text())


if __name__ == '__main__':
    unittest.main()
