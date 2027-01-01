"""Check the exact A4 harness, including loop branches and writable ranges."""
from hashlib import sha256
from struct import pack, unpack_from

from controls import END, JOBS, SEEDS, SIZE, START, patterns, trials
from decoder import LOAD_AT, READER, require

# Existing scalar_transfers DOS capture, excluding pointers and two byte counts.
CAPTURE = "28db1f9b8325c8f59eb9a17081721b3b6e419f5be70eafc90d9a83048a0814e2"
ENTRY = {"Byte": 0, "Word": 16, "Long": 48}


def inspect(probe, hunk, words):
    ops, residues = JOBS[probe]
    context = probe == "a4reader"
    header = unpack_from(">8I", hunk)
    size = header[-1]
    require(header == (1011, 0, 1, 0, 0, size, 1001, size), "Unexpected Hunk header")
    code = hunk[32:32+4*size]
    relocs = []

    def step(at, data):
        require(code[at:at+len(data)] == data, f"{probe} code mismatch at {at:#x}")
        return at + len(data)

    def pointer(at, dest):
        relocs.append(at)
        return step(at, pack(">I", dest))

    # Work backwards from the trailing guard independently of source labels.
    count = len(list(trials(probe)))
    length = SIZE*count + 8
    results = len(code) - length
    scratch = results - 64
    table = scratch - len(patterns(probe))*len(SEEDS)*12
    step(results, START + b"\xcc"*(SIZE*count) + END)
    step(scratch, b"\xda"*64)
    at = table
    for data in patterns(probe):
        for seed in SEEDS:
            at = step(at, pack(">I", seed) + bytes.fromhex("E76D"+data+"39B4"))
    require(at == scratch and table % 4 == 0, "Misplaced input table")
    # Check every long-aligned load address modulo 16.
    for load in (0, 4, 8, 12):
        start = ((load+scratch+31) & ~15) - load
        for offset in residues:
            addr = start + offset
            require((addr+load) % 16 == offset and scratch <= addr-2 and addr+5 < results,
                    "Unbounded or wrong-phase source window")

    step(0, bytes.fromhex("48E7 3F3E 43F9"))
    pointer(6, results+4)
    io = 10 + 4*len(ops)
    names = io + 148
    capture = bytearray(code[io:names])
    for off, dest in [(2,names), (26,names+12), (54,results), (106,names+23)]:
        pointer(io+off, dest)
        capture[off:off+4] = bytes(4)
    for off in (62, 74):
        step(io+off, pack(">I", length))
        capture[off:off+4] = bytes(4)
    require(sha256(capture).hexdigest() == CAPTURE, "Unexpected output routine")
    p = step(names, b"dos.library\0output.bin\0OBS " + probe.encode() + b"\n\0")
    p = step(p, bytes(-p % 4))
    sites = {}
    reader = None
    for index, op in enumerate(ops):
        branch = 10 + 4*index
        step(branch, pack(">Hh", 0x6100, p-branch-2))
        p = pointer(step(p, bytes.fromhex("47F9")), scratch+31)
        p = step(p, bytes.fromhex("2E0B 0287 FFFF FFF0 2647 47EB"))
        p = step(p, pack(">HH", residues.start, 0x7800 | (len(residues)-1)))
        outer = p
        p = pointer(step(p, bytes.fromhex("41F9")), table)
        p = step(p, pack(">H", 0x7600 | (len(patterns(probe))*len(SEEDS)-1)))
        inner = p
        p = step(p, bytes.fromhex("244B 284B 4BEC") + pack(">H", op.width))
        p = step(p, bytes.fromhex("2C18 1958 FFFE 1958 FFFF 1898 1958 0001 1958 0002 "
                                  "1958 0003 1958 0004 1958 0005 203C 1357 9BDF "
                                  "223C A55A 6BC3 243C 2468 ACE0 44C6"))
        raw = bytes.fromhex(words[op.mnemonic])
        if context:
            if reader is None:
                reader, = unpack_from(">I", code, p+2)
                require(sha256(code[reader:reader+80]).hexdigest() == READER, "Reader body changed")
            p = pointer(step(p, bytes.fromhex("4EB9")), reader+ENTRY[op.label])
            site = reader+LOAD_AT[op.mnemonic]
            step(site, raw)
        else:
            site = p
            p = step(p, raw)
        sites[op.mnemonic] = site
        p = step(p, bytes.fromhex("42C5 0285 0000 001F 22C1 22C5 2A0A 0285 0000 000F "
                                  "22C5 99CA 22CC 9BCA 22CD 22C0 22C2 22C6 12EA FFFE "
                                  "12EA FFFF 12D2 12EA 0001 12EA 0002 12EA 0003 "
                                  "12EA 0004 12EA 0005"))
        p = step(p, pack(">HhH", 0x51CB, inner-p-2, 0x508B | (residues.step << 9)))
        p = step(p, pack(">HhH", 0x51CC, outer-p-2, 0x4E75))
    if context:
        require(p == reader, "Unexpected reader location")
        p += 80
    require(step(p, bytes(-p % 4)) == table, "Unexpected code length")
    entries = [1004, len(relocs), 0, *relocs, 0, 1010]
    require(hunk[32+len(code):] == pack(f">{len(entries)}I", *entries), "Hunk relocations")
    return sites
