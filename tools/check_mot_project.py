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

FIXTURE = Path(__file__).resolve().parents[1] / 'crates/opforge-cli/tests/mot'
VASM_SHA256 = 'f9b30ed3c4bb7e0714da67bb3900e6536a5aec0fa1d8c45bd610e56db9b4fb32'
IMAGE = bytes.fromhex('12 34 56 78 9a bc')
LABELS = {'start': 0, 'middle': 2, 'leaf': 3, 'last': 4}


def verify(directory, name, args):
    binary = directory / (name + '.bin')
    labels = directory / (name + '.labels')
    vasm = name == 'vasm'
    subprocess.run([*args, '-o' if vasm else '-b', binary, '-L' if vasm else '--labels',
                    labels, 'main.asm'], cwd=directory, check=True)
    pattern = r'^(\w+) LAB \(0x([0-9a-fA-F]+)\)' if vasm else r'^main\.(\w+) = \$([0-9a-fA-F]+)'
    symbols = {key: int(value, 16) for key, value in re.findall(pattern, labels.read_text(), re.M)}
    data = binary.read_bytes()
    if data != IMAGE or symbols != LABELS:
        raise ValueError(f'{name}: {data.hex()} {symbols}')
    print(f'{name}: {data.hex()} {symbols}', flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('opforge', type=Path)
    parser.add_argument('--vasm', type=Path, help='optional pinned external vasmm68k_mot 1.8g')
    args = parser.parse_args()
    command = [args.opforge.resolve(), '--no-env', '--cpu', '68000']
    with tempfile.TemporaryDirectory() as temp:
        root = Path(temp)
        for path in FIXTURE.iterdir():
            shutil.copyfile(path, root / path.name)
        if args.vasm:
            if hashlib.sha256(args.vasm.read_bytes()).hexdigest() != VASM_SHA256:
                parser.error('unexpected vasm binary SHA-256')
            verify(root, 'vasm', [args.vasm.resolve(), '-Fbin', '-m68000'])
        legacy = [*command, '--syntax', 'mot']
        verify(root, 'original', legacy)
        for name in ['middle.i', 'main.asm', 'leaf.i']:
            path = root / name
            converted = convert_file(path)
            path.write_bytes(converted)
            if convert_file(path) != converted:
                raise ValueError(f'{name}: second conversion changed the file')
            verify(root, 'after-' + name, legacy)
        verify(root, 'converted', command)


if __name__ == '__main__':
    main()
