#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Probe the pinned ApolloDemo with external Apollo vasm and Desktop opForge.

The temporary adapted bodies omit linkage. Compare every emitted byte.
With --toolchain also replace a real object in the original Makefile build.
"""
import argparse
import difflib
import hashlib
import os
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
BUILD_FILES = {
    'Apollo.c': '8ae31248951a229299fae5bc9bfba4d0d406a4b9',
    'Apollo.h': '807483ef538e2acd9cf4d7e62768fcae55670f8b',
    'ApolloCPUDelay.h': 'd05bbd95af71dbabb68de62ff9974dc6893feb68',
    'ApolloDemo.c': '446f3eefce00a4f2e79f37019596c7b85b9c5d6c',
    'ApolloEndianSwap8.h': '5906d6d906600ecdc47224aa6471557940720ec2',
    'ApolloRegParam.h': 'c1b16643223b6d6ffd4563f31a171b1d579e7c4f',
    'ApolloTakeOver.h': 'a538568cc291b93b6512fbbcd1752eee83b4c378',
    'ApolloWaitVBL.h': 'd54745c71e423a3787975564804f398b81900698',
    'Makefile': 'ab0b474b9ece9119731d1647164094fa1fe32826',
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
    body = ''.join(row for row in source.splitlines(keepends=True)
                     if not re.match(r'\s*(XDEF|XREF|INCLUDE)\b', row))
    imports = {
        'WaitVBL': 'SHORT_BEQ as BEQ',
        'CPUDelay': 'SHORT_BCS as BCS',
        'EndianSwap8': '',
        'TakeOver': 'RESTORE_A as MOVEM.L',
    }[name]
    if name == 'TakeOver':
        body = '    INCLUDE <lvo/exec_lib.i>\n    INCLUDE <lvo/intuition_lib.i>\n' + body
    return (f'.use compat.mot ({imports})\n' if imports else '') + body


def resolve_vectors(src, sdk):
    # For Fbin bind the three external Exec references. Intuition's
    # CloseWorkBench is already defined by the original include.
    lvo = (sdk / 'lvo/lvo.i').read_text(encoding='latin1')
    for symbol in ['_LVOOpenLibrary', '_LVOFindTask', '_LVOSetTaskPri']:
        value = re.search(rf'^{symbol}\s+EQU\s+(-\d+)', lvo, re.M).group(1)
        definition = f'{symbol} EQU {value}'
        src = re.sub(rf'^[ \t]*XREF\s+{symbol}\b', definition, src, flags=re.M)
    return src


def commands(args, *, aliases=False):
    assembler = [args.opforge, '--no-env', '--cpu', '68080', '--syntax', 'mot',
                 '-I', args.sdk]
    if aliases:
        assembler.extend(['-M', COMPAT])
    vasm = [args.vasm, '-m68080', '-m68881', '-opt-speed', f'-I{args.sdk}']
    return assembler, vasm


def pinned(project, filename, expected):
    data = (project / filename).read_bytes()
    blob = hashlib.sha1(f'blob {len(data)}\0'.encode() + data).hexdigest()
    if blob != expected:
        raise ValueError(f'{filename} differs from the pinned project')
    return data


def compare(name, args, folder):
    filename = f'Apollo{name}.s'
    data = pinned(args.project, filename, BLOBS[name])
    src = data.decode('ascii')
    (folder / filename).write_bytes(data)
    assembler, vasm = commands(args)
    print(filename, flush=True)
    subprocess.run([*vasm, '-Fhunk', '-linedebug', '-kick1hunks', '-o', 'original.o', filename],
                   cwd=folder, stdout=subprocess.DEVNULL, check=True)
    original = subprocess.run([*assembler, '--hunk-object', 'direct.o', filename], cwd=folder,
                              capture_output=True, text=True)
    if name == 'TakeOver':
        if original.returncode != 1 or (folder / 'direct.o').exists() or 'XREF' not in original.stderr:
            raise ValueError('Expected an unsupported XREF diagnostic for TakeOver')
        print('  Original Desktop object blocked by XREF and SDK requirements')
    else:
        original.check_returncode()
        reference = routine_code((folder / 'original.o').read_bytes(), name)
        direct = routine_code((folder / 'direct.o').read_bytes(), name)
        # Without the explicit speed aliases the two branches use word
        # displacements. Verify both differences, including Hunk padding.
        if name == 'WaitVBL':
            expected = reference[:8] + bytes.fromhex('6700 fff6') + reference[10:] + bytes.fromhex('4e71')
        elif name == 'CPUDelay':
            expected = reference[:22] + bytes.fromhex('6500 fff8') + reference[24:26]
        else:
            expected = reference
        if direct != expected:
            raise ValueError(f'Unexpected direct object code for {name}: {direct.hex()}')
        print('  Unmodified Desktop source, export at zero, CODE',
              'matches' if direct == reference else 'differs by branch width and padding')
    if args.verbose:
        print(original.stdout + original.stderr)

    if name == 'TakeOver':
        resolved = resolve_vectors(src, args.sdk)
        filename = 'resolved.s'
        (folder / filename).write_text(resolved)
    subprocess.run([*vasm, '-Fbin', '-o', 'reference.bin', filename], cwd=folder,
                   stdout=subprocess.DEVNULL, check=True)
    filename = f'Apollo{name}.s'
    assembler, _ = commands(args, aliases=name != 'EndianSwap8')
    body = adapted(name, src)
    if args.verbose:
        print(''.join(difflib.unified_diff(src.splitlines(True), body.splitlines(True),
                                           filename, 'flat/' + filename)))
    (folder / filename).write_text(body)
    subprocess.run([*assembler, '-b', 'probe.bin', '--labels', 'probe.labels', filename],
                   cwd=folder, check=True)
    expected = (folder / 'reference.bin').read_bytes()
    actual = (folder / 'probe.bin').read_bytes()
    labels = (folder / 'probe.labels').read_text()
    print('  Probe symbols', ' '.join(line for line in labels.splitlines()
                                    if not line.startswith(f'Apollo{name}._LVO')))
    length, symbols = LAYOUT[name]
    if len(expected) != length:
        raise ValueError(f'{name} reference size changed to {len(expected)}, expected {length}')
    for symbol, address in {**symbols, f'_Apollo{name}': 0}.items():
        target = rf'^Apollo{name}\.(?:__mot_local_\d+_\w+_)?{symbol} = \$([0-9A-Fa-f]+)$'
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
    (folder / 'reference.s').write_text('    INCLUDE "exec/types.i"\n' + body)
    (folder / 'probe.s').write_text(body)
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


def routine_code(obj, name):
    """Check all linker-visible records of one export-only ApolloDemo routine."""
    tag, words = struct.unpack_from('>II', obj)
    offset = 8 + words * 4
    header = struct.pack('>II4sI', 1000, 1, b'CODE', 1001)
    if tag != 999 or not obj.startswith(header, offset):
        raise ValueError('Expected HUNK_UNIT with a CODE section')
    offset += len(header)
    size = 4 * struct.unpack_from('>I', obj, offset)[0]
    offset += 4
    # No relocation records. One EXT_DEF at zero, then optional symbols/debug.
    symbol = f'_Apollo{name}'.encode('ascii')
    words = (len(symbol) + 3) // 4
    definition = struct.pack(f'>II{words*4}sII', 1007, 0x01000000 | words, symbol, 0, 0)
    if not obj.startswith(definition, offset + size):
        raise ValueError(f'Expected only {symbol!r} at offset zero')
    code = obj[offset:offset+size]
    pos = offset + size + len(definition)
    while obj[pos:] != struct.pack('>I', 1010):
        record, size = struct.unpack_from('>II', obj, pos)
        pos += 8
        if record == 1008:  # HUNK_SYMBOL
            while size:
                pos += size * 4 + 4
                size, = struct.unpack_from('>I', obj, pos)
                pos += 4
        elif record == 1009:  # HUNK_DEBUG
            pos += size * 4
        else:
            raise ValueError(f'Unexpected Hunk record {record}')
    return code


def compare_link(args, folder):
    project = folder / 'ApolloDemo'
    project.mkdir()
    sources = {f'Apollo{name}.s': blob for name, blob in BLOBS.items()}
    for filename, blob in {**sources, **BUILD_FILES}.items():
        (project / filename).write_bytes(pinned(args.project, filename, blob))

    binary = project / 'ApolloDemo'
    tools = args.toolchain / 'bin'
    env = dict(os.environ, PATH=str(tools) + os.pathsep + os.environ['PATH'])
    target = project / 'ApolloWaitVBL.o'
    print('Makefile comparison, vasm SHA-256', hashlib.sha256(args.vasm.read_bytes()).hexdigest(),
          flush=True)

    def build():
        try:
            subprocess.run(['make', f'PREFIX={args.toolchain}', f'S_COMPILER={args.vasm}',
                            f'S_INCLUDE={args.sdk}', 'build'], cwd=project, check=True, env=env)
        except subprocess.CalledProcessError:
            log = project / 'ApolloDemo-log.txt'
            if log.exists():
                print(log.read_text(errors='replace'))
            raise
        symbols = subprocess.check_output([tools / 'm68k-amigaos-nm', binary], text=True)
        if re.findall(r'^([0-9a-fA-F]+) T _ApolloWaitVBL$', symbols, re.M) != ['00000094']:
            raise ValueError('Expected one _ApolloWaitVBL at $94 in linked text')
        return binary.read_bytes()

    reference = build()
    baseline = target.read_bytes()
    others = {p: p.read_bytes() for p in project.glob('*.o') if p != target}
    if len(others) != 5:
        raise ValueError('Expected two C and four assembly objects')

    # Keep both the source and the Makefile wildcard lists unchanged.
    stage = folder / 'opforge'
    stage.mkdir()
    (stage / 'ApolloWaitVBL.s').write_bytes((project / 'ApolloWaitVBL.s').read_bytes())
    (stage / 'wrapper.s').write_text('.use compat.mot (SHORT_BEQ as BEQ)\n'
                                     '    INCLUDE "ApolloWaitVBL.s"\n')
    assembler, _ = commands(args, aliases=True)
    subprocess.run([*assembler, '--hunk-object', target.name, 'wrapper.s'], cwd=stage, check=True)
    candidate = (stage / target.name).read_bytes()
    code = routine_code(baseline, 'WaitVBL')
    if len(code) != 20 or routine_code(candidate, 'WaitVBL') != code:
        raise ValueError('ApolloWaitVBL code differs')
    target.write_bytes(candidate)
    binary.unlink()  # Force a fresh link even on coarse timestamp filesystems.
    actual = build()
    if target.read_bytes() != candidate or any(p.read_bytes() != old for p, old in others.items()):
        raise ValueError('An object changed during relink')
    if actual != reference:
        raise ValueError('Linked ApolloDemo differs')
    print(f'ApolloWaitVBL.o {len(baseline)} -> {len(candidate)} bytes, CODE 20/20, '
          'EXT_DEF +0, no relocations, linked at $94, five other objects unchanged')
    print(f'ApolloDemo identical, {len(actual)} bytes, SHA-256 {hashlib.sha256(actual).hexdigest()}')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ['project', 'opforge', 'vasm', 'sdk']:
        parser.add_argument('--' + name, type=lambda s: Path(s).resolve(), required=True)
    parser.add_argument('--verbose', action='store_true', help='show original diagnostics and flat source diffs')
    parser.add_argument('--toolchain', type=lambda s: Path(s).resolve(),
                        help='Apollo GCC-6.50-Dev prefix for the optional Makefile link comparison')
    args = parser.parse_args()
    passed = True
    for name in BLOBS:
        with tempfile.TemporaryDirectory() as temp:
            if not compare(name, args, Path(temp)):
                passed = False
    with tempfile.TemporaryDirectory() as temp:
        if not compare_sdk(args, Path(temp)):
            passed = False
    if args.toolchain:
        with tempfile.TemporaryDirectory() as temp:
            compare_link(args, Path(temp))
    return 0 if passed else 1


if __name__ == '__main__':
    raise SystemExit(main())
