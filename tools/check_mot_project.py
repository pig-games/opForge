#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Compare original, file-at-a-time and converted builds with a hand oracle."""
import argparse
import hashlib
from pathlib import Path
import re
import shutil
import subprocess
import tempfile

from mot_to_opforge import convert_file

FIXTURES = Path(__file__).resolve().parents[1] / 'crates/opforge-cli/tests'
VASM_SHA256 = 'f9b30ed3c4bb7e0714da67bb3900e6536a5aec0fa1d8c45bd610e56db9b4fb32'
PROJECTS = {
    'mot': (['middle.i', 'main.asm', 'leaf.i'], bytes.fromhex('12 34 56 78 9a bc'),
            {'start': 0, 'middle': 2, 'leaf': 3, 'last': 4}),
    'mot_strings': (['main.asm'], bytes.fromhex('41 2c 42 3b 43 20 2a 20 44 00 78 3b 2a 2c ff 00 01 02 5a 00'),
                    {'msg': 0, 'base': 16, 'last': 18}),
}


def verify(directory, name, args, image, expected_labels, *, vasm=False):
    binary = directory / (name + '.bin')
    labels = directory / (name + '.labels')
    subprocess.run([*args, '-o' if vasm else '-b', binary, '-L' if vasm else '--labels',
                    labels, 'main.asm'], cwd=directory, check=True)
    pattern = r'^(\w+) LAB \(0x([0-9a-fA-F]+)\)' if vasm else r'^main\.(\w+) = \$([0-9a-fA-F]+)'
    symbols = {key: int(value, 16) for key, value in re.findall(pattern, labels.read_text(), re.M)}
    data = binary.read_bytes()
    if data != image or symbols != expected_labels:
        raise ValueError(f'{name}: {data.hex()} {symbols}')
    print(f'{name}: {data.hex()} {symbols}', flush=True)


def check_statement_library(command, vasm):
    # This fixture intentionally contains a statement that the converter blocks.
    body = '    DC.B 1\n    EVEN\n    EVEN\n    DCB.B 3,$7f\nafter: DC.B 2\n'
    image = bytes.fromhex('01 00 7f 7f 7f 02')
    labels = {'after': 5}
    with tempfile.TemporaryDirectory() as temp:
        root = Path(temp)
        source = root / 'main.asm'
        if vasm:
            source.write_text(body, encoding='ascii')
            external = [vasm.resolve(), '-Fbin', '-m68000']
            verify(root, 'vasm', external, image, labels, vasm=True)
            verify(root, 'devpac', [*external, '-devpac'], image, labels, vasm=True)
        source.write_text('.module main\n.use compat.mot (EVEN, DCB.B)\n' + body + '.endmodule\n',
                          encoding='ascii')
        support = Path(__file__).resolve().parents[1] / 'support/compat'
        verify(root, 'compat.mot', [*command, '--syntax', 'mot', '-M', support], image, labels)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('opforge', type=Path)
    parser.add_argument('--vasm', type=Path, help='optional pinned external vasmm68k_mot 1.8g')
    args = parser.parse_args()
    command = [args.opforge.resolve(), '--no-env', '--cpu', '68000', '--fill', 'ab']
    if args.vasm and hashlib.sha256(args.vasm.read_bytes()).hexdigest() != VASM_SHA256:
        parser.error('unexpected vasm binary SHA-256')
    check_statement_library(command, args.vasm)
    for project, (files, image, labels) in PROJECTS.items():
        print(project, flush=True)
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            for name in files:
                shutil.copyfile(FIXTURES / project / name, root / name)
            if args.vasm:
                external = [args.vasm.resolve(), '-Fbin', '-m68000']
                verify(root, 'vasm', external, image, labels, vasm=True)
                verify(root, 'devpac', [*external, '-devpac'], image, labels, vasm=True)
            legacy = [*command, '--syntax', 'mot']
            verify(root, 'original', legacy, image, labels)
            for name in files:
                path = root / name
                converted = convert_file(path)
                path.write_bytes(converted)
                if convert_file(path) != converted:
                    raise ValueError(f'{name}: second conversion changed the file')
                verify(root, 'after-' + name, legacy, image, labels)
            verify(root, 'converted', command, image, labels)


if __name__ == '__main__':
    main()
