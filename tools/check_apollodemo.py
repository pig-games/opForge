#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Probe the pinned ApolloDemo with external Apollo vasm and Desktop opForge.

The temporary adapted bodies omit linkage and have gaps for unsupported
instructions. Exit 1 signals a mismatch in the compared bytes.
"""
import argparse
import hashlib
from pathlib import Path
import re
import subprocess
import tempfile

# Git blob IDs from WDrijver/ApolloCrossDev at 96bd2d8977670fc22787c208d732317d0167cb64.
BLOBS = {
    'WaitVBL': 'a148fb792467b432562a5f0c8cdc4d8a0a3c69e7',
    'CPUDelay': '090c376a8b414bb511677286b6c8562d1688dc1f',
    'EndianSwap8': '0fcc54899dd7b57864ea6a06136198cab14a2af6',
    'TakeOver': 'a4bcda5f3bb0cd7509fde1fa97cac3656975227f',
}
COMMENTS = {'WaitVBL': (), 'CPUDelay': (9, 13, 15),
            'EndianSwap8': (12, 20, 23, 31, 34), 'TakeOver': (21, 27, 30, 34, 35)}
COMPAT = Path(__file__).resolve().parents[1] / 'support/compat'


def adapted(name, source, vectors):
    rows = source.splitlines()
    for line in COMMENTS[name]:
        rows[line - 1] = rows[line - 1].replace('*', ';', 1)
    body = '\n'.join(row for row in rows if not re.match(r'\s*(XDEF|XREF|INCLUDE)\b', row))
    imports = ''
    if name == 'WaitVBL':
        body = re.sub(r'\$dff[0-9a-f]{3}', r'\g<0>.l', body).replace('beq wait', 'beq.s wait')
    elif name == 'CPUDelay':
        imports = 'CNOP, DC.W'
        body = body.replace('bcs .WaitLoop', 'bcs.s .WaitLoop')
    elif name == 'EndianSwap8':
        imports = 'CNOP'
        body = body.replace('#@0032', '#$1a').replace('store d1,(a0)+', '\n.gap:\n    .fill byte, 4, 0')
    else:
        imports = 'CNOP, DC.B'
        body = (vectors + body.replace('clr.l a1', '\n.gap:\n    .fill byte, 2, 0')
                .replace('move.l d0,a1', 'movea.l d0,a1')
                .replace('movem.l (sp)+,a6', 'movea.l (sp)+,a6'))
    use = f'.use compat.mot ({imports})\n' if imports else ''
    return f'.module main\n{use}{body}\n.endmodule\n'


def resolve_vectors(src, sdk):
    # For Fbin bind the three external Exec references. Intuition's
    # CloseWorkBench is already defined by the original include.
    lvo = (sdk / 'lvo/lvo.i').read_text(encoding='latin1')
    vectors = ''
    for symbol in ['_LVOOpenLibrary', '_LVOFindTask', '_LVOSetTaskPri', '_LVOCloseWorkBench']:
        value = re.search(rf'^{symbol}\s+EQU\s+(-\d+)', lvo, re.M).group(1)
        definition = f'{symbol} EQU {value}'
        vectors += definition + '\n'
        if symbol != '_LVOCloseWorkBench':
            src = re.sub(rf'^[ \t]*XREF\s+{symbol}\b', definition, src, flags=re.M)
    return src, vectors


def compare(name, args, folder):
    filename = f'Apollo{name}.s'
    data = (args.project / filename).read_bytes()
    blob = hashlib.sha1(f'blob {len(data)}\0'.encode() + data).hexdigest()
    if blob != BLOBS[name]:
        raise ValueError(f'{filename} differs from the pinned project')
    src = data.decode('ascii')
    (folder / filename).write_bytes(data)
    assembler = [args.opforge, '--no-env', '--cpu', '68080', '--syntax', 'mot',
                 '-I', args.sdk, '-M', COMPAT]
    vasm = [args.vasm, '-m68080', '-m68881', '-opt-speed', f'-I{args.sdk}']
    print(filename, flush=True)
    subprocess.run([*vasm, '-Fhunk', '-linedebug', '-kick1hunks', '-o', 'original.o', filename],
                   cwd=folder, stdout=subprocess.DEVNULL, check=True)
    original = subprocess.run([*assembler, '-b', 'original.bin', filename], cwd=folder,
                              capture_output=True, text=True)
    print('  Original Hunk assembled by vasm. Desktop raw build exit', original.returncode)
    if args.verbose:
        print(original.stdout + original.stderr)

    vectors = ''
    if name == 'TakeOver':
        resolved, vectors = resolve_vectors(src, args.sdk)
        filename = 'resolved.s'
        (folder / filename).write_text(resolved)
    subprocess.run([*vasm, '-Fbin', '-o', 'reference.bin', filename], cwd=folder,
                   stdout=subprocess.DEVNULL, check=True)
    (folder / 'probe.s').write_text(adapted(name, src, vectors))
    subprocess.run([*assembler, '-b', 'probe.bin', '--labels', 'probe.labels', 'probe.s'],
                   cwd=folder, check=True)
    expected = (folder / 'reference.bin').read_bytes()
    actual = (folder / 'probe.bin').read_bytes()
    labels = (folder / 'probe.labels').read_text()
    print('  Probe symbols', ' '.join(labels.splitlines()))
    if len(actual) != len(expected):
        print(f'  Sizes differ, opForge {len(actual)}, vasm {len(expected)}')
        return False

    skip = {'EndianSwap8': (0x16, 4), 'TakeOver': (0x1c, 2)}.get(name)
    excluded = range(0)
    if skip:
        offset, size = skip
        gap = re.search(r'^main\.\S+_gap = \$([0-9A-Fa-f]+)$', labels, re.M)
        if not gap or int(gap.group(1), 16) != offset or actual[offset:offset+size] != bytes(size):
            raise ValueError('Placeholder moved, review the probe before comparing')
        excluded = range(offset, offset + size)
    differences = [i for i in range(len(actual)) if i not in excluded and actual[i] != expected[i]]
    compared = len(actual) - len(excluded)
    print(f'  Adapted body {compared - len(differences)}/{compared} bytes match, '
          f'{len(excluded)} excluded')
    for i in differences:
        print(f'  +0x{i:04X} opForge 0x{actual[i]:02X}, vasm 0x{expected[i]:02X}')
    return not differences


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ['project', 'opforge', 'vasm', 'sdk']:
        parser.add_argument('--' + name, type=lambda s: Path(s).resolve(), required=True)
    parser.add_argument('--verbose', action='store_true', help='show original Desktop diagnostics')
    args = parser.parse_args()
    passed = True
    for name in BLOBS:
        with tempfile.TemporaryDirectory() as temp:
            if not compare(name, args, Path(temp)):
                passed = False
    return 0 if passed else 1


if __name__ == '__main__':
    raise SystemExit(main())
