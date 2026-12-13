#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Probe the pinned ApolloDemo with external Apollo vasm and Desktop opForge.

The temporary adapted bodies omit linkage. Compare every emitted byte.
Exit 1 signals a mismatch in the compared bytes.
"""
import argparse
import hashlib
from pathlib import Path
import re
import struct
import subprocess
import tempfile

# Git blob IDs from WDrijver/ApolloCrossDev at 96bd2d8977670fc22787c208d732317d0167cb64.
BLOBS = {
    'WaitVBL': 'a148fb792467b432562a5f0c8cdc4d8a0a3c69e7',
    'CPUDelay': '090c376a8b414bb511677286b6c8562d1688dc1f',
    'EndianSwap8': '0fcc54899dd7b57864ea6a06136198cab14a2af6',
    'TakeOver': 'a4bcda5f3bb0cd7509fde1fa97cac3656975227f',
}
COMPAT = Path(__file__).resolve().parents[1] / 'support/compat'

# Entry offsets and loop targets from the pinned listing, before Hunk padding.
LAYOUT = {
    'WaitVBL': (20, {'wait': 0}),
    'CPUDelay': (26, {'WaitLoop': 0x10}),
    'EndianSwap8': (54, {'Loop8Byte': 0x0a, 'Go8ByteLoop': 0x1a,
                         'Loop2Byte': 0x24, 'Go2ByteLoop': 0x2c}),
    'TakeOver': (64, {'INTName': 0x2e}),
}


def adapted(name, source):
    # Compare complete bodies, leaving declarations needed only by the C
    # linker out of the flat target. The two library headers supply all
    # the symbols used by TakeOver without the OS structure definitions.
    body = '\n'.join(row for row in source.splitlines()
                     if not re.match(r'\s*(XDEF|XREF|INCLUDE)\b', row))
    imports = {
        'WaitVBL': 'SHORT_BEQ as BEQ',
        'CPUDelay': 'CNOP, DC.W, SHORT_BCS as BCS',
        'EndianSwap8': 'CNOP',
        'TakeOver': 'CNOP, DC.B, RESTORE_A as MOVEM.L',
    }[name]
    if name == 'TakeOver':
        body = '    INCLUDE <lvo/exec_lib.i>\n    INCLUDE <lvo/intuition_lib.i>\n' + body
    return f'.module main\n.use compat.mot ({imports})\n{body}\n.endmodule\n'


def resolve_vectors(src, sdk):
    # For Fbin bind the three external Exec references. Intuition's
    # CloseWorkBench is already defined by the original include.
    lvo = (sdk / 'lvo/lvo.i').read_text(encoding='latin1')
    for symbol in ['_LVOOpenLibrary', '_LVOFindTask', '_LVOSetTaskPri']:
        value = re.search(rf'^{symbol}\s+EQU\s+(-\d+)', lvo, re.M).group(1)
        definition = f'{symbol} EQU {value}'
        src = re.sub(rf'^[ \t]*XREF\s+{symbol}\b', definition, src, flags=re.M)
    return src


def commands(args):
    assembler = [args.opforge, '--no-env', '--cpu', '68080', '--syntax', 'mot',
                 '-I', args.sdk, '-M', COMPAT]
    vasm = [args.vasm, '-m68080', '-m68881', '-opt-speed', f'-I{args.sdk}']
    return assembler, vasm


def compare(name, args, folder):
    filename = f'Apollo{name}.s'
    data = (args.project / filename).read_bytes()
    blob = hashlib.sha1(f'blob {len(data)}\0'.encode() + data).hexdigest()
    if blob != BLOBS[name]:
        raise ValueError(f'{filename} differs from the pinned project')
    src = data.decode('ascii')
    (folder / filename).write_bytes(data)
    assembler, vasm = commands(args)
    print(filename, flush=True)
    subprocess.run([*vasm, '-Fhunk', '-linedebug', '-kick1hunks', '-o', 'original.o', filename],
                   cwd=folder, stdout=subprocess.DEVNULL, check=True)
    original = subprocess.run([*assembler, '-b', 'original.bin', filename], cwd=folder,
                              capture_output=True, text=True)
    print('  Original Hunk assembled by vasm. Desktop raw build exit', original.returncode)
    if args.verbose:
        print(original.stdout + original.stderr)

    if name == 'TakeOver':
        resolved = resolve_vectors(src, args.sdk)
        filename = 'resolved.s'
        (folder / filename).write_text(resolved)
    subprocess.run([*vasm, '-Fbin', '-o', 'reference.bin', filename], cwd=folder,
                   stdout=subprocess.DEVNULL, check=True)
    (folder / 'probe.s').write_text(adapted(name, src))
    subprocess.run([*assembler, '-b', 'probe.bin', '--labels', 'probe.labels', 'probe.s'],
                   cwd=folder, check=True)
    expected = (folder / 'reference.bin').read_bytes()
    actual = (folder / 'probe.bin').read_bytes()
    labels = (folder / 'probe.labels').read_text()
    print('  Probe symbols', ' '.join(line for line in labels.splitlines()
                                    if not line.startswith('main._LVO')))
    length, symbols = LAYOUT[name]
    if len(expected) != length:
        raise ValueError(f'{name} reference size changed to {len(expected)}, expected {length}')
    for symbol, address in {**symbols, f'_Apollo{name}': 0}.items():
        target = rf'^main\.(?:__mot_local_\d+_\w+_)?{symbol} = \$([0-9A-Fa-f]+)$'
        match = re.search(target, labels, re.M)
        if not match or int(match[1], 16) != address:
            raise ValueError(f'{symbol} should be at ${address:04x}')
    if len(actual) != len(expected):
        print(f'  Sizes differ, opForge {len(actual)}, vasm {len(expected)}')
        return False

    differences = [i for i in range(len(actual)) if actual[i] != expected[i]]
    print(f'  Adapted body {len(actual) - len(differences)}/{len(actual)} bytes match')
    for i in differences:
        print(f'  +0x{i:04X} opForge 0x{actual[i]:02X}, vasm 0x{expected[i]:02X}')
    return not differences


def compare_sdk(args, folder):
    """Use a real contiguous SDK excerpt, without redistributing the header."""
    dos = (args.sdk / 'dos/dos.i').read_text(encoding='latin1')
    start = re.search(r'^[ \t]+STRUCTURE\s+DateStamp,0', dos, re.M)
    end = re.search(r'^[ \t]+BITDEF\s+FIB,DELETE,0\b.*$', dos, re.M)
    if not start or not end or end.start() <= start.start():
        raise ValueError('Missing DevPac DateStamp and FileInfoBlock declarations')
    body = dos[start.start():end.end()] + """
    DC.W ds_SIZEOF,fib_DateStamp,fib_OwnerUID,fib_SIZEOF,FIBB_READ,FIBF_OTR_READ
    STRUCTURE Extra,fib_SIZEOF
    APTR Pointer
    BYTE Tag
    UBYTE Flags
    WORD Count
    ULONG Value
    LABEL EndExtra
    ENUM
    EITEM First
    ENUM 21
    EITEM Next
    DC.W Pointer,Tag,Flags,Count,Value,EndExtra,First,Next,EOFFSET
"""
    imports = ('STRUCTURE, STRUCT, APTR, LABEL, BITDEF, BYTE, UBYTE, WORD, '
               'UWORD, LONG, ULONG, ENUM, EITEM, DC.W')
    (folder / 'reference.s').write_text('    INCLUDE "exec/types.i"\n' + body)
    (folder / 'probe.s').write_text(f'.module main\n.use compat.mot ({imports})\n'
                                    + body + '.endmodule\n')
    assembler, vasm = commands(args)
    subprocess.run([*vasm, '-Fbin', '-o', 'reference.bin', 'reference.s'],
                   cwd=folder, stdout=subprocess.DEVNULL, check=True)
    subprocess.run([*assembler, '-b', 'probe.bin', 'probe.s'], cwd=folder, check=True)
    expected = (folder / 'reference.bin').read_bytes()
    actual = (folder / 'probe.bin').read_bytes()
    # Compare independently with the documented structure sizes, offsets,
    # mask and enum values, including the two adjacent byte fields.
    layout = (12, 132, 224, 260, 3, 0x8000, 260, 264, 265, 266, 268, 272, 0, 21, 22)
    if expected != struct.pack('>15H', *layout):
        raise ValueError(f'Unexpected DevPac layout from vasm: {expected.hex()}')
    if expected != actual:
        print(f'DevPac fields differ, opForge {actual.hex()}, vasm {expected.hex()}')
        return False
    print(f'DevPac fields and bits match ({len(actual)} bytes) {actual.hex()}')
    return True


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
    with tempfile.TemporaryDirectory() as temp:
        if not compare_sdk(args, Path(temp)):
            passed = False
    return 0 if passed else 1


if __name__ == '__main__':
    raise SystemExit(main())
