"""Read the four-segment, source-linked opForge CLI Hunk and matching listing."""
from bisect import bisect_right
from dataclasses import dataclass
from hashlib import sha256
import json
from pathlib import Path
import re
from struct import unpack_from
from typing import Dict, NamedTuple

NAMES = ("entry", "code", "data", "bss")
KINDS = (1001, 1001, 1002, 1003)
CODE = NAMES[:2]
HEADER, RELOC32, END = 1011, 1004, 1010


def require(condition, detail):
    if not condition:
        raise ValueError(detail)


def digest(data):
    return sha256(data).hexdigest()


def number(value, bits=32):
    """JSON integers are decimal. Strings must carry a hexadecimal prefix."""
    if isinstance(value, str) and re.fullmatch(r"(?:0[xX]|\$)[0-9a-fA-F]+", value):
        value = int(value.removeprefix("$"), 16)
    require(type(value) is int and 0 <= value < 1 << bits, f"Invalid {bits}-bit number {value!r}")
    return value


def unique(pairs):
    result = {}
    for key, value in pairs:
        require(key not in result, f"Duplicate field {key}")
        result[key] = value
    return result


def read_json(path):
    value = json.loads(Path(path).read_bytes(), object_pairs_hook=unique)
    require(isinstance(value, dict), "Expected a JSON object")
    return value


@dataclass
class Segment:
    size: int
    start: int  # First byte in the file, never a run-time address
    content: bytes
    relocs: Dict[int, str]


def parse_hunk(raw):
    pos = 0

    def take():
        nonlocal pos
        require(pos + 4 <= len(raw), "Truncated Hunk")
        value, = unpack_from(">I", raw, pos)
        pos += 4
        return value

    require([take() for _ in range(5)] == [HEADER, 0, 4, 0, 3], "Expected four CLI segments")
    sizes = [4 * take() for _ in NAMES]
    result = {}
    for name, kind, size in zip(NAMES, KINDS, sizes):
        require(take() == kind and 4 * take() == size and 0 < size < 2**32,
                f"Unexpected {name} type or allocation")
        start = pos
        if name != "bss":
            pos += size
        require(pos <= len(raw), f"Truncated {name}")
        content = raw[start:pos]
        relocs = {}
        tag = take()
        while tag == RELOC32:
            count = take()
            while count:
                target = take()
                require(target < len(NAMES) and count <= (len(raw) - pos) // 4,
                        "Invalid relocation group")
                for _ in range(count):
                    offset = take()
                    # Packed data tables can contain unaligned address fields.
                    require(offset + 4 <= len(content)
                            and not any(i in relocs for i in range(offset - 3, offset + 4)),
                            f"Invalid or overlapping relocation in {name} at {offset:#x}")
                    relocs[offset] = NAMES[target]
                count = take()
            tag = take()
        require(tag == END, f"Unexpected record in {name}")
        result[name] = Segment(size, start, content, relocs)
    require(pos == len(raw), "Trailing Hunk data")
    return result


class Row(NamedTuple):
    offset: int
    size: int
    module: str
    line: int
    listing_line: int
    text: str
    data: bool


MODULE = re.compile(r"^----\s+\d+\s+\.module\s+(\S+)")
ROW = re.compile(r"^([0-9A-F]{4,8}) +([0-9A-F]{2}(?: [0-9A-F]{2})*|\+[0-9A-F]+)"
                 r" +(\d+)  (.*)  ; \[section (code|entry)\]$")
DATA = re.compile(r"(?:^|\s)\.(?:byte|long|word|fill|align|incbin|res|ascii|text)\b", re.I)


def listing_rows(text, segments):
    rows = {name: [] for name in CODE}
    cursor = dict.fromkeys(CODE, 0)
    module = None
    for index, line in enumerate(text.splitlines(), 1):
        if line.startswith("----"):
            match = MODULE.match(line)
            if match:
                module = match[1]
            continue
        if not line.endswith(("[section code]", "[section entry]")):
            continue
        match = ROW.match(line)
        require(match and module, f"Unrecognized listing line {index}")
        address, raw, line_no, source, name = match.groups()
        offset = int(address, 16)
        require(offset == cursor[name], f"Sequence error at listing line {index}")
        segment = segments[name]
        if raw.startswith("+"):
            count = int(raw[1:], 16)
            require(count <= segment.size - offset and not any(segment.content[offset:offset+count]),
                    f"Unexpected padding at listing line {index}")
        else:
            data = bytes.fromhex(raw)
            count = len(data)
            require(data == segment.content[offset:offset+count], f"Bytes differ at listing line {index}")
        if count:
            source = source.strip()
            inline = raw.startswith("+") or bool(DATA.search(source.split(";", 1)[0]))
            rows[name].append(Row(offset, count, module, int(line_no), index, source, inline))
            cursor[name] += count
    for name in CODE:
        rest = segments[name].content[cursor[name]:]
        require(rows[name] and len(rest) < 4 and not any(rest), f"Incomplete {name} listing")
    return rows


class Image:
    def __init__(self, binary, listing, proof):
        raw = Path(binary).read_bytes()
        source = Path(listing).read_bytes()
        self.sha = digest(raw)
        self.listing_sha = digest(source)
        require(proof["image"] == self.sha and proof["listing"] == self.listing_sha,
                "Hunk or listing digest differs from the build proof")
        self.segments = parse_hunk(raw)
        self.rows = listing_rows(source.decode("utf-8"), self.segments)
        self.index = {s: [r.offset for r in rows] for s, rows in self.rows.items()}

    def find(self, section, offset):
        if section not in CODE:
            return None
        index = bisect_right(self.index[section], offset) - 1
        if index >= 0:
            row = self.rows[section][index]
            if offset < row.offset + row.size:
                return index
        return None

    def original(self, section, row):
        return self.segments[section].content[row.offset:row.offset+row.size]


class MemoryMap:
    """Map only supplied payload addresses. Never assume contiguous segments."""
    def __init__(self, image, bases):
        self.image = image
        self.bases = {}
        require(isinstance(bases, dict) and bases.keys() <= set(NAMES), "Unknown segment base")
        for name, raw in bases.items():
            base = number(raw)
            end = base + image.segments[name].size
            require(base and not base % 4 and end <= 2**32, f"Invalid {name} base")
            for other, lower in self.bases.items():
                require(end <= lower or lower + image.segments[other].size <= base,
                        f"Overlapping {name} and {other} segments")
            self.bases[name] = base

    def locate(self, address):
        for name, base in self.bases.items():
            if base <= address < base + self.image.segments[name].size:
                return name, address - base
        return None

    def expected(self, section, start, count):
        """Relocate a small span. Unknown bytes, including partial fixups, become None."""
        seg = self.image.segments[section]
        end = start + count
        require(0 <= start <= end <= len(seg.content), "Range outside initialized bytes")
        data = list(seg.content[start:end])
        for off in range(max(0, start-3), end):
            target = seg.relocs.get(off)
            if not target:
                continue
            addend, = unpack_from(">I", seg.content, off)
            relocated = [None] * 4
            if target in self.bases:
                relocated = ((self.bases[target] + addend) & 0xFFFFFFFF).to_bytes(4, "big")
            for pos in range(max(start, off), min(end, off+4)):
                data[pos-start] = relocated[pos-off]
        return data
