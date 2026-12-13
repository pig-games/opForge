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


def check_statement_library(command, vasm, body, image, labels):
    # The scanner cannot prove these bindings. Check the real imported module.
    with tempfile.TemporaryDirectory() as temp:
        root = Path(temp)
        source = root / 'main.asm'
        if vasm:
            source.write_text(body, encoding='ascii')
            external = [vasm.resolve(), '-Fbin', '-m68000']
            verify(root, 'vasm', external, image, labels, vasm=True)
            verify(root, 'devpac', [*external, '-devpac'], image, labels, vasm=True)
        source.write_text('.module main\n.use compat.mot (*)\n' + body + '.endmodule\n',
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
    check_statement_library(command, args.vasm,
                            '    DC.B 1\n    EVEN\n    EVEN\n    DCB.B 3,$7f\nafter: DC.B 2\n',
                            bytes.fromhex('01 00 7f 7f 7f 02'), {'after': 5})
    check_statement_library(command, args.vasm,
                            '    DC.B 1\n    CNOP 0,2\n    DC.B 3\n    CNOP 0,4\n    CNOP 0,4\n'
                            'table:\n    DC.W $1234\n    DC.L $89abcdef\n'
                            'copies:\n    DCB.W 2,$abcd\n    DCB.L 2,$fedcba98\nafter: DC.B 2\n',
                            bytes.fromhex('01 00 03 00 1234 89abcdef abcd abcd fedcba98 fedcba98 02'),
                            {'table': 4, 'copies': 10, 'after': 22})
    check_statement_library(command, args.vasm,
                            '    CNOP 0,4\n    DC.W $4e7a,$1809\n    DC.L $89abcdef,1\nafter: DC.B 2\n',
                            bytes.fromhex('4e7a 1809 89abcdef 00000001 02'), {'after': 12})
    check_statement_library(command, args.vasm,
                            "    DC.B 1\nINTName dc.b 'intuition.library',0\nafter: DC.B 2\n",
                            b'\x01intuition.library\x00\x02', {'INTName': 1, 'after': 19})
    check_statement_library(command, args.vasm,
                            '    DC.B "text", $a0, 0\nwords:\n'
                            '    DC.W $4e7a,$1809,0,65535,$10,1,2,3,4,5,6,7,8,9,10,11\n'
                            '    DC.L $89abcdef, 1, 0\nafter: DC.B 2\n',
                            bytes.fromhex('74657874a000 4e7a 1809 0000 ffff 0010 '
                                          '0001 0002 0003 0004 0005 0006 0007 0008 0009 000a 000b '
                                          '89abcdef 00000001 00000000 02'), {'words': 6, 'after': 50})
    check_statement_library(command, args.vasm,
                            'first DC.B -1,after-first\nwords: DC.W -2,after-words\n'
                            '    DC.L after-first\n    DCB.B 2\n    DS.W 2\nafter: DC.B 3\n',
                            bytes.fromhex('ff10 fffe 000e 00000010 0000 00000000 03'),
                            {'first': 0, 'words': 2, 'after': 16})
    check_statement_library(command, args.vasm,
                            'emit macro\n    DC.B \\1\n    endm\n    ifeq 2-2\n'
                            '    rept 2\n    emit 7\n    endr\n    else\n    DC.B 0\n'
                            '    endc\nfinished: DC.B 9\n',
                            bytes.fromhex('07 07 09'), {'finished': 2})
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
