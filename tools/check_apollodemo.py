#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Probe the pinned ApolloDemo with external Apollo vasm and Desktop opForge.

The temporary adapted bodies omit linkage. Compare every emitted byte.
With --toolchain also compare external addends, object swaps and clean Makefile builds.
With --fs-uae compare the flat probes, SDK spelling collisions and native objects.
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
ALIASES = {
    'WaitVBL': 'SHORT_BEQ=BEQ',
    'CPUDelay': 'SHORT_BCS=BCS',
    'TakeOver': 'RESTORE_A=MOVEM.L',
}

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
    if name == 'TakeOver':
        body = '    INCLUDE <lvo/exec_lib.i>\n    INCLUDE <lvo/intuition_lib.i>\n' + body
    return body


def resolve_vectors(src, sdk):
    # For Fbin bind the three external Exec references. Intuition's
    # CloseWorkBench is already defined by the original include.
    lvo = (sdk / 'lvo/lvo.i').read_text(encoding='latin1')
    for symbol in ['_LVOOpenLibrary', '_LVOFindTask', '_LVOSetTaskPri']:
        value = re.search(rf'^{symbol}\s+EQU\s+(-\d+)', lvo, re.M).group(1)
        definition = f'{symbol} EQU {value}'
        src = re.sub(rf'^[ \t]*XREF\s+{symbol}\b', definition, src, flags=re.M)
    return src


def commands(args, routine=None):
    assembler = [args.opforge, '--no-env', '--cpu', '68080', '--syntax', 'mot',
                 '-I', args.sdk]
    if routine in ALIASES:
        assembler.extend(['--syntax-alias', ALIASES[routine]])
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
    if args.verbose or original.returncode:
        print(original.stdout + original.stderr)
    original.check_returncode()
    reference = routine_code((folder / 'original.o').read_bytes(), name)
    direct = routine_code((folder / 'direct.o').read_bytes(), name)
    # Check the three explicit size decisions independently of the link.
    if name == 'WaitVBL':
        expected = reference[:8] + bytes.fromhex('6700 fff6') + reference[10:] + bytes.fromhex('4e71')
    elif name == 'CPUDelay':
        expected = reference[:22] + bytes.fromhex('6500 fff8') + reference[24:26]
    elif name == 'TakeOver':
        # The longer restore moves INTName and its PC-relative displacement by two.
        expected = (reference[:10] + bytes.fromhex('0026') + reference[12:42]
                    + bytes.fromhex('4cdf 4000') + reference[44:] + bytes.fromhex('4e71'))
    else:
        expected = reference
    if direct != expected:
        raise ValueError(f'Unexpected direct object code for {name}: {direct.hex()}')
    print('  Unmodified Desktop source, export at zero, CODE',
          'matches' if direct == reference else 'matches expected default width and padding')
    assembler, _ = commands(args, name)
    subprocess.run([*assembler, '--hunk-object', 'candidate.o', filename], cwd=folder, check=True)
    if routine_code((folder / 'candidate.o').read_bytes(), name) != reference:
        raise ValueError(f'Apollo{name} object differs with size aliases')

    # Compare complete objects with the same unit name. The preset applies
    # to the whole project, including files that need no size override.
    candidate = (folder / 'candidate.o').read_bytes()
    (folder / 'candidate.o').unlink()
    base, _ = commands(args)
    preset = [*base, '--syntax-optimizations', 'vasm-speed']
    subprocess.run([*preset, '--hunk-object', 'candidate.o', filename], cwd=folder, check=True)
    if (folder / 'candidate.o').read_bytes() != candidate:
        raise ValueError(f'Apollo{name} preset differs from the individual size choices')
    print('  vasm-speed matches the complete Desktop object with individual choices')

    if args.native_probes:
        # The unit name comes from the object basename on both editions.
        (args.native_probes / filename).write_bytes(data)
        subprocess.run([*preset, '--hunk-object', f'Apollo{name}.o', filename],
                       cwd=args.native_probes, check=True)
    if name == 'TakeOver':
        resolved = resolve_vectors(src, args.sdk)
        filename = 'resolved.s'
        (folder / filename).write_text(resolved)
    subprocess.run([*vasm, '-Fbin', '-o', 'reference.bin', filename], cwd=folder,
                   stdout=subprocess.DEVNULL, check=True)
    filename = f'Apollo{name}.s'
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
    if not differences and args.native_probes:
        save_probe(args.native_probes, name, body, expected)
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
    if args.native_probes:
        save_probe(args.native_probes, 'Fields', body, expected)
    print(f'DevPac fields and bits match ({len(actual)} bytes) {actual.hex()}')
    return True


def compare_sdk_equates(args, folder):
    """Derive the field names from the external assembler, including macro output."""
    source = pinned(args.project, 'ApolloTakeOver.s', BLOBS['TakeOver']).decode('ascii')
    headers = ''.join(row for row in source.splitlines(keepends=True)
                      if re.match(r'\s*INCLUDE\b', row))
    probe = folder / 'fields.s'
    probe.write_text(headers + ' DC.B 42\n')
    assembler, vasm = commands(args)
    reference = [*vasm, '-Fbin', '-devpac', '-o', 'fields.bin']
    subprocess.run([*reference, '-L', 'headers.lst', probe.name],
                   cwd=folder, stdout=subprocess.DEVNULL, check=True)
    listing = (folder / 'headers.lst').read_text(encoding='latin1')
    names = list(dict.fromkeys(re.findall(r"^\s*\d+[:M]\s+([A-Za-z_]\w*)\s+equ\b",
                                          listing, re.I | re.M | re.ASCII)))
    collisions = len(names) - len({name.upper() for name in names})
    if (len(names), collisions) != (2741, 78):
        raise ValueError(f'Unexpected SDK listing: {len(names)} equates, {collisions} case variants')
    probe.write_text(headers + ' DC.B 42\n EVEN\n' + ''.join(f' DC.L {name}\n' for name in names))
    subprocess.run([*reference, probe.name], cwd=folder, stdout=subprocess.DEVNULL, check=True)
    subprocess.run([*assembler, '-b', 'actual.bin', probe.name], cwd=folder, check=True)
    expected = (folder / 'fields.bin').read_bytes()
    actual = (folder / 'actual.bin').read_bytes()
    if len(expected) != 2 + 4 * len(names) or expected[:2] != b'\x2a\x00':
        raise ValueError('Unexpected DevPac probe size or padding')
    if actual != expected:
        for index, name in enumerate(names):
            start = 2 + index * 4
            if actual[start:start+4] != expected[start:start+4]:
                raise ValueError(f'SDK value differs for {name}')
        raise ValueError('SDK size or padding differs')
    if args.native_probes:
        # Derive the exact guest include graph from the reference run.
        stage = args.native_probes
        paths = sorted(set(re.findall(r'^Source: "([^"]+\.i)"', listing, re.M | re.I)))
        if len(paths) != 30:
            raise ValueError(f'Unexpected SDK header count {len(paths)}')
        for path in paths:
            if not re.fullmatch(r'[\w-]+/[\w-]+\.i', path, re.ASCII | re.I):
                raise ValueError(f'Unexpected SDK relative path {path!r}')
            dst = stage / 'sdk' / path
            dst.parent.mkdir(parents=True, exist_ok=True)
            dst.write_bytes((args.sdk / path).read_bytes())
        (stage / 'headers.txt').write_text('\n'.join(paths) + '\n')
        (stage / 'ApolloEquates.s').write_bytes(probe.read_bytes())
        (stage / 'Equates.bin').write_bytes(expected)
        subprocess.run([*assembler, '--hunk-object', 'ApolloEquates.o', 'ApolloEquates.s'],
                       cwd=stage, check=True)
        # Keep the actual spelling pairs from this listing. Give every name a
        # distinct value so an alias cannot conceal a folded read. This isolates
        # resolution from other constructs in the rest of the SDK.
        groups = {}
        for name in names:
            groups.setdefault(name.upper(), []).append(name)
        pairs = [group for group in groups.values() if len(group) > 1]
        if len(pairs) != 78 or any(len(group) != 2 for group in pairs):
            raise ValueError('SDK spelling pair inventory changed')
        spellings = [name for pair in pairs for name in pair]
        body = ''.join(f'{name} EQU {i}\n' for i, name in enumerate(spellings, 1))
        body += ''.join(f' DC.W {a},{b}\n' for a, b in pairs)
        probe.write_text(body)
        subprocess.run([*reference, probe.name], cwd=folder, stdout=subprocess.DEVNULL, check=True)
        reference_bytes = (folder / 'fields.bin').read_bytes()
        if reference_bytes != struct.pack('>156H', *range(1, 157)):
            raise ValueError('Unexpected SDK spelling probe values')
        save_probe(args.native_probes, 'Spellings', body, reference_bytes)
        print(f'SDK spelling probe, {len(pairs)} pairs, {len(reference_bytes)} bytes')
    print(f'DevPac {len(names)} equates including {collisions} case variants, '
          f'{len(actual)} bytes identical')


def routine_code(obj, name):
    """Check all linker-visible records of one ApolloDemo routine."""
    tag, words = struct.unpack_from('>II', obj)
    offset = 8 + words * 4
    header = struct.pack('>II4sI', 1000, 1, b'CODE', 1001)
    if tag != 999 or not obj.startswith(header, offset):
        raise ValueError('Expected HUNK_UNIT with a CODE section')
    offset += len(header)
    size = 4 * struct.unpack_from('>I', obj, offset)[0]
    offset += 4
    def record(kind, symbol, *values):
        encoded = symbol.encode('ascii')
        words = (len(encoded) + 3) // 4
        return struct.pack(f'>I{words*4}s{len(values)}I', (kind << 24) | words, encoded, *values)

    definition = struct.pack('>I', 1007)  # HUNK_EXT
    if name == 'TakeOver':
        for symbol, field in [('_LVOOpenLibrary', 0x10), ('_LVOFindTask', 0x20),
                              ('_LVOSetTaskPri', 0x28)]:
            definition += record(131, symbol, 1, field)
            if obj[offset+field:offset+field+2] != bytes(2):
                raise ValueError(f'Expected zero addend for {symbol}')
        definition += record(2, '_LVOCloseWorkBench', 0xffffffb2)
    definition += record(1, f'_Apollo{name}', 0) + bytes(4)
    if not obj.startswith(definition, offset + size):
        raise ValueError(f'Unexpected external definitions or references in Apollo{name}')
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


def compare_sections(args, folder):
    """Use the same object fixture as the native guest and Desktop checks."""
    source = (Path(__file__).parent / 'fixtures/mot/sections.s').read_text(encoding='ascii')
    (folder / 'sections.s').write_text(source, encoding='ascii')
    # Both assemblers now consume the same section bodies, including DS.
    reference = '\n'.join(line for line in source.splitlines()
                          if not line.startswith(('.syntax ', '.cpu ', '.output ')))
    (folder / 'reference.s').write_text(reference + '\n', encoding='ascii')
    assembler, vasm = commands(args)
    subprocess.run([*vasm, '-Fhunk', '-kick1hunks', '-nosym', '-o', 'reference.o', 'reference.s'],
                   cwd=folder, stdout=subprocess.DEVNULL, check=True)
    subprocess.run([*assembler, 'sections.s'], cwd=folder, check=True)
    actual = (folder / 'out.bin').read_bytes()
    if len(actual) != 260 or unit_body(actual) != unit_body((folder / 'reference.o').read_bytes()):
        raise ValueError('Section fixture differs in names, memory, payloads, relocations or exports')
    print('Section fixture matched 244 bytes after HUNK_UNIT (fast CODE, chip DATA, BSS)')


def unit_body(data):
    """Skip only the basename. vasm uses the input, opForge uses the output."""
    tag, words = struct.unpack_from('>II', data)
    if tag != 999 or not 0 < words < (len(data) - 8) // 4:
        raise ValueError('Invalid HUNK_UNIT name')
    return data[8 + 4 * words:]


def compare_templates(args, folder):
    """One source exercises local macro names, name lists and relocated DC.L."""
    source = r"""    XREF _A,_B
    XDEF _Fetch,_Next
pair MACRO
\@Here:
    DC.L \1+4,\2-4,\@Here
    ENDM
_Fetch:
    pair _A,_B
_Next:
    pair _B,_A
    rts
"""
    (folder / 'templates.s').write_text(source, encoding='ascii')
    assembler, vasm = commands(args)
    subprocess.run([*vasm, '-Fhunk', '-kick1hunks', '-nosym', '-o', 'reference.o', 'templates.s'],
                   cwd=folder, stdout=subprocess.DEVNULL, check=True)
    subprocess.run([*assembler, '--hunk-object', 'templates.o', 'templates.s'],
                   cwd=folder, check=True)

    def sections(name):
        return unit_body((folder / name).read_bytes())

    # Two 12-byte rows, then RTS and NOP padding. The two macro-local
    # pointers target offsets 0 and 12 and must each be relocated at load.
    fields = struct.pack('>II4sII6IHH5I', 1000, 1, b'CODE', 1001, 7,
                         4, 0xfffffffc, 0, 4, 0xfffffffc, 12, 0x4e75, 0x4e71,
                         1004, 2, 0, 8, 20)
    reference = sections('reference.o')
    if not reference.startswith(fields) or sections('templates.o') != reference:
        raise ValueError('Template probe differs in code, relocations or external records')
    print('Template probe matched 28 CODE bytes, 2 local relocations, 4 external references and 2 exports')


def compare_addends(args, folder):
    """Link only. The vector calls exercise relocation fields, not a real library."""
    assembler, vasm = commands(args)
    vasm += ['-Fhunk', '-kick1hunks']
    (folder / 'caller.c').write_text(
        'extern void *Fetch(void); int External[2];\n'
        'int main(void) { return Fetch() != &External[1]; }\n')
    (folder / 'vector.s').write_text(' XDEF _Vector\n_Vector EQU -78\n nop\n')
    (folder / 'fetch.s').write_text(
        ' XDEF _Fetch,_Pointers\n XREF _Vector,_External\n_Fetch:\n'
        ' jsr _Vector(a6)\n jsr _Vector+4(a6)\n move.l #_External+4,d0\n rts\n'
        '_Pointers:\n DC.L _External,_External+4,_External-4\n')
    tools = args.toolchain / 'bin'
    env = dict(os.environ, PATH=str(tools) + os.pathsep + os.environ['PATH'])

    def run(command):
        subprocess.run(command, cwd=folder, env=env, check=True, stdout=subprocess.DEVNULL)

    run([*vasm, '-o', 'vector.o', 'vector.s'])
    run([*vasm, '-o', 'reference.o', 'fetch.s'])
    run([*assembler, '--hunk-object', 'desktop.o', 'fetch.s'])
    gcc = [tools / 'm68k-amigaos-gcc', '-noixemul', '-O2', '-m68080', '-m68881']
    run([*gcc, '-c', 'caller.c', '-o', 'caller.o'])
    for name in ['reference', 'desktop']:
        run([*gcc, 'caller.o', name + '.o', 'vector.o', '-o', name])
    reference = (folder / 'reference').read_bytes()
    if reference != (folder / 'desktop').read_bytes():
        raise ValueError('Linked external addend probe differs')
    calls = bytes.fromhex('4eae ffb2 4eae ffb6 203c')
    if reference.count(calls) != 1:
        raise ValueError('Expected absolute vectors -78 and -74 in linked code')
    offset = reference.index(calls) + len(calls)
    immediate, rts, base, plus, minus = struct.unpack_from('>IHIII', reference, offset)
    if rts != 0x4e75 or (immediate, plus, minus) != (base + 4, base + 4, base - 4):
        raise ValueError('Linked instruction and data addends disagree')
    print('Identical C link with vectors -78 and -74, immediate +4 and DC.L addends 0, +4, -4')


def compare_link(args, folder):
    project = folder / 'ApolloDemo'
    project.mkdir()
    sources = {f'Apollo{name}.s': blob for name, blob in BLOBS.items()}
    for filename, blob in {**sources, **BUILD_FILES}.items():
        (project / filename).write_bytes(pinned(args.project, filename, blob))

    binary = project / 'ApolloDemo'
    tools = args.toolchain / 'bin'
    env = dict(os.environ, PATH=str(tools) + os.pathsep + os.environ['PATH'])
    print('Makefile comparison, vasm SHA-256', hashlib.sha256(args.vasm.read_bytes()).hexdigest(),
          flush=True)

    def build(*, desktop=False):
        assembler = [f'S_COMPILER={args.vasm}', f'S_INCLUDE={args.sdk}']
        if desktop:
            # GNU make expands $@ in the original assembly recipe, which
            # already supplies -o and the unmodified input path.
            flags = ['--no-env', '--cpu 68080', '--syntax mot', f'-I{args.sdk}']
            flags.append('--syntax-optimizations vasm-speed')
            flags.append('--hunk-object $@')
            assembler = [f'S_COMPILER={args.opforge}', 'S_FLAGS=' + ' '.join(flags)]
        try:
            subprocess.run(['make', f'PREFIX={args.toolchain}', *assembler, 'build'],
                           cwd=project, check=True, env=env)
        except subprocess.CalledProcessError:
            log = project / 'ApolloDemo-log.txt'
            if log.exists():
                print(log.read_text(errors='replace'))
            raise
        symbols = subprocess.check_output([tools / 'm68k-amigaos-nm', binary], text=True)
        for name, address in {'CPUDelay': 0, 'EndianSwap8': 0x1c,
                              'TakeOver': 0x54, 'WaitVBL': 0x94}.items():
            matches = re.findall(rf'^([0-9a-fA-F]+) T _Apollo{name}$', symbols, re.M)
            if [int(m, 16) for m in matches] != [address]:
                raise ValueError(f'Expected _Apollo{name} at ${address:x} in linked text')
        return binary.read_bytes()

    reference = build()
    baseline = {p.name: p.read_bytes() for p in project.glob('*.o')}
    if len(baseline) != 6:
        raise ValueError('Expected two C and four assembly objects')

    def replace(objects):
        expected = {**baseline, **objects}
        for filename, payload in expected.items():
            path = project / filename
            if path.read_bytes() != payload:
                path.write_bytes(payload)
        binary.unlink()  # Force a fresh link even on coarse timestamp filesystems.
        actual = build()
        if {p.name: p.read_bytes() for p in project.glob('*.o')} != expected:
            raise ValueError('An object changed during relink')
        if actual != reference:
            raise ValueError(f'Linked ApolloDemo differs for {list(objects)}')
        print('  Identical link with', ', '.join(objects), flush=True)

    if args.native_probes:
        native = {}
        print('  Swapping FS-UAE objects into the original C build', flush=True)
        for name in BLOBS:
            filename = f'Apollo{name}.o'
            guest = (args.native_probes / f'guest-{name}.o').read_bytes()
            if routine_code(guest, name) != routine_code(baseline[filename], name):
                raise ValueError(f'Native {filename} differs from the original vasm code or export')
            print(f'  {filename} matches vasm code and export, '
                  f'guest SHA-256 {hashlib.sha256(guest).hexdigest()}')
            native[filename] = guest
            replace({filename: guest})
        replace(native)

    replacements = {}
    for name in BLOBS:
        stage = folder / name
        stage.mkdir()
        source = f'Apollo{name}.s'
        filename = f'Apollo{name}.o'
        (stage / source).write_bytes((project / source).read_bytes())
        assembler, _ = commands(args, name)
        subprocess.run([*assembler, '--hunk-object', filename, source], cwd=stage, check=True)
        candidate = (stage / filename).read_bytes()
        code = routine_code(baseline[filename], name)
        if len(code) != (LAYOUT[name][0] + 3) // 4 * 4 or routine_code(candidate, name) != code:
            raise ValueError(f'Apollo{name} code differs')
        refs = '3 EXT_REF16, 1 EXT_ABS' if name == 'TakeOver' else 'no relocations'
        print(f'{filename} {len(baseline[filename])} -> {len(candidate)} bytes, '
              f'CODE {len(code)}/{len(code)}, EXT_DEF +0, {refs}', flush=True)
        replacements[filename] = candidate
        replace({filename: candidate})
        if len(replacements) == 3:
            replace(replacements)
    replace(replacements)
    # Also test the actual source-to-object Makefile rules from scratch.
    binary.unlink()
    for filename in baseline:
        (project / filename).unlink()
    rebuilt = build(desktop=True)
    for filename, payload in {**baseline, **replacements}.items():
        if (project / filename).read_bytes() != payload:
            raise ValueError(f'Clean Makefile build changed {filename}')
    if rebuilt != reference:
        raise ValueError('Clean Makefile build with opForge differs')
    print('Clean Makefile build with opForge passed (two C files, four assembly files)')
    print(f'ApolloDemo identical, {len(reference)} bytes, SHA-256 {hashlib.sha256(reference).hexdigest()}')


def save_probe(directory, name, body, expected):
    (directory / f'{name}.s').write_text(body)
    (directory / f'{name}.bin').write_bytes(expected)
    (directory / f'{name}.alias').write_text(ALIASES.get(name, ''))


def verify_guest(args):
    # Stage only live external inputs, never a stored golden or a vendored SDK.
    for header in ['exec_lib.i', 'intuition_lib.i']:
        (args.native_probes / header).write_bytes((args.sdk / 'lvo' / header).read_bytes())
    subprocess.run(['cargo', 'test', '--locked', '-p', 'asm', '--lib',
                    '--', 'native_apollodemo_fs_uae', 'apollo_object_fs_uae', 'takeover_object_fs_uae',
                    'sdk_equates_object_fs_uae', '--ignored', '--nocapture',
                    '--test-threads=1'], cwd=Path(__file__).resolve().parents[1],
                   env={**os.environ, 'OPFORGE_APOLLO_PROBES': str(args.native_probes)},
                   check=True)
    # Cargo also succeeds when the test filter matches nothing.
    required = ['guest-complete', 'guest-Equates.o', *(f'guest-{name}.o' for name in BLOBS)]
    if not all((args.native_probes / f).is_file() for f in required):
        raise RuntimeError('No completed AmigaOS comparison in this run')
    unit = (args.native_probes / 'guest-Equates.o').read_bytes()
    expected = (args.native_probes / 'Equates.bin').read_bytes()
    tag, words = struct.unpack_from('>II', unit)
    pos = 8 + 4 * words
    code = struct.pack('>II4sII', 1000, 1, b'CODE', 1001, (len(expected) + 3) // 4)
    if tag != 999 or not unit.startswith(code + expected, pos):
        raise ValueError('Guest SDK equate data differs from vasm')
    print(f'Guest SDK matched 30 headers, 2741 equates, {len(expected)} data bytes')


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ['project', 'opforge', 'vasm', 'sdk']:
        parser.add_argument('--' + name, type=lambda s: Path(s).resolve(), required=True)
    parser.add_argument('--verbose', action='store_true', help='show original diagnostics and flat source diffs')
    parser.add_argument('--toolchain', type=lambda s: Path(s).resolve(),
                        help='Apollo GCC-6.50-Dev prefix for the optional Makefile link comparison')
    parser.add_argument('--fs-uae', action='store_true',
                        help='compare flat probes and standalone CODE objects in FS-UAE')
    args = parser.parse_args()
    with tempfile.TemporaryDirectory() as temp:
        args.native_probes = Path(temp) if args.fs_uae else None
        return run_checks(args)


def run_checks(args):
    passed = True
    for name in BLOBS:
        with tempfile.TemporaryDirectory() as temp:
            if not compare(name, args, Path(temp)):
                passed = False
    with tempfile.TemporaryDirectory() as temp:
        if not compare_sdk(args, Path(temp)):
            passed = False
    with tempfile.TemporaryDirectory() as temp:
        compare_templates(args, Path(temp))
    with tempfile.TemporaryDirectory() as temp:
        compare_sections(args, Path(temp))
    with tempfile.TemporaryDirectory() as temp:
        compare_sdk_equates(args, Path(temp))
    if args.fs_uae and passed:
        verify_guest(args)
    if args.toolchain and passed:
        with tempfile.TemporaryDirectory() as temp:
            compare_addends(args, Path(temp))
        with tempfile.TemporaryDirectory() as temp:
            compare_link(args, Path(temp))
    return 0 if passed else 1


if __name__ == '__main__':
    raise SystemExit(main())
