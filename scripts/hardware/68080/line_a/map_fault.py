"""Map an existing AmigaOS alert or captured bytes offline. No device I/O."""
import argparse
from pathlib import Path
import sys

from calls import stack_candidates
from capture import REGS, match_run, snapshot
from image_map import CODE, NAMES, Image, MemoryMap, number, read_json, require


def load_build(directory):
    paths = [p for p in (directory / "opforge", directory / "build/opforge") if p.is_file()]
    require(len(paths) == 1, "Expected exactly one of opforge or build/opforge")
    return Image(paths[0], directory / "opforge.lst", read_json(directory / "proof.json"))


def hexbytes(data):
    return " ".join("??" if byte is None else f"{byte:02X}" for byte in data)


def summary(image):
    yield f"Hunk SHA-256     {image.sha}"
    yield f"Listing SHA-256  {image.listing_sha}"
    for name, seg in image.segments.items():
        rows = image.rows.get(name)
        extra = f", {len(rows)} listing rows" if rows else ""
        yield f"{name:5} {seg.size:8} bytes, {len(seg.relocs):5} relocations{extra}"


def row_text(row):
    return f"{row.module} (listing {row.listing_line}, source field {row.line})  {row.text}"


def describe(image, name, offset):
    seg = image.segments[name]
    if not 0 <= offset < seg.size:
        return "outside this segment"
    if name not in CODE:
        return "data allocation, no instruction attribution"
    i = image.find(name, offset)
    if i is None:
        return "trailing alignment bytes"
    row = image.rows[name][i]
    within = offset - row.offset
    kind = "inline data/padding" if row.data else "instruction start"
    if within:
        kind = f"inside {'data' if row.data else 'instruction'} at +{within}"
    return f"{kind}, file +0x{seg.start+offset:X}, {row_text(row)}"


def alert_notes(memory, fields):
    for line in fields.get("reporter", []):
        yield f"Raw reporter text  {line}"
    mod = fields.get("module")
    if not mod:
        return
    index = mod["index"]
    yield (f"Reported Module {mod['name']} Segment {index} {mod['section']} "
           f"(0x{mod['start']:08X}) Offset 0x{mod['offset']:08X}")
    if "pc" not in fields:
        return
    if index >= len(NAMES):
        yield "Segment number is outside this four-segment Hunk."
        return
    name = NAMES[index]
    location = memory.locate(fields["pc"])
    if location:
        section, offset = location
        if section != name or mod["offset"] - offset not in (0, 8):
            yield "WARNING: Module line disagrees with supplied bases or segment convention."
        else:
            yield f"Reported offset minus mapped payload offset = {mod['offset']-offset} bytes."
        return
    yield "Unverified hypotheses only, assuming this module and zero-based segment numbering."
    for bias in (0, 8):
        offset = mod["offset"] - bias
        if offset < 0:
            yield f"  Minus {bias} would fall before the payload."
            continue
        yield (f"  Minus {bias} -> {name}+0x{offset:X}, possible payload 0x{mod['start']+bias:08X}, "
               + describe(memory.image, name, offset))
        if name not in memory.bases:
            yield from nearby(memory, name, offset, radius=2)


def context(memory, pc):
    location = memory.locate(pc)
    if pc % 2:
        yield "WARNING: Odd PC. Check the original transcription."
    if location is None:
        yield "PC is outside supplied payload ranges. No confirmed listing attribution."
        return
    name, offset = location
    image = memory.image
    yield f"Mapped PC {name}+0x{offset:X}  " + describe(image, name, offset)
    if name in CODE and offset+2 <= image.segments[name].size:
        yield "Expected bytes at PC  " + hexbytes(memory.expected(name, offset, 2))
    yield from nearby(memory, name, offset, radius=4)


def nearby(memory, name, offset, radius):
    image = memory.image
    index = image.find(name, offset)
    if index is None:
        return
    rows = image.rows[name]
    yield "Listing context, expected bytes after known relocations (?? = unavailable)"
    for row in rows[max(0, index-radius):index+radius+1]:
        count = min(16, row.size)
        data = hexbytes(memory.expected(name, row.offset, count))
        if count < row.size:
            data += " ..."
        marker = ">" if row == rows[index] else " "
        address = f"0x{memory.bases[name]+row.offset:08X}" if name in memory.bases else "unverified"
        yield f"{marker} {address} +{row.offset:06X}  {data:28} {row.text}"


def dump(window):
    for i in range(0, len(window.data), 16):
        yield f"  0x{window.start+i:08X}  {hexbytes(window.data[i:i+16])}"


def neighbor_matches(memory, pc, window):
    """Find exact unchanged flanks without assuming that the faulting word survived."""
    i = pc - window.start
    if i < 8 or i+10 > len(window.data) or pc % 2:
        return
    before, after = window.data[i-8:i], window.data[i+2:i+10]
    for name in CODE:
        if name in memory.bases:
            continue
        seg = memory.image.segments[name]
        start = seg.content.find(before)
        while start >= 0:
            offset = start + 8
            base = pc - offset
            if (base > 0 and base % 4 == 0 and base+seg.size <= 2**32
                    and seg.content[offset+2:offset+10] == after
                    and not any(k in seg.relocs for k in range(start-3, start+18))
                    and all(base+seg.size <= other or other+memory.image.segments[key].size <= base
                            for key, other in memory.bases.items())):
                yield name, offset, base
            start = seg.content.find(before, start+1)


def instructions(memory, fields):
    pc = fields["pc"]
    window = fields.get("instructions")
    if window is None:
        yield "No captured instruction bytes. The word at PC is unknown."
        return
    index = pc - window.start
    word = int.from_bytes(window.data[index:index+2], "big")
    family = "A-line" if word >> 12 == 10 else "outside A-line"
    yield f"Captured word at PC 0x{word:04X} ({family})"
    yield from dump(window)
    location = memory.locate(pc)
    if not location or location[0] not in CODE:
        yield "No instruction comparison without a mapped executable segment."
        if not location:
            for i, (name, offset, base) in enumerate(neighbor_matches(memory, pc, window)):
                if i == 3:
                    yield "  Further possible matches omitted."
                    break
                yield (f"  Unverified 8+8 byte match excluding PC word, {name}+0x{offset:X}, "
                       f"possible payload 0x{base:08X}, " + describe(memory.image, name, offset))
        return
    name = location[0]
    base = memory.bases[name]
    start = max(base, window.start)
    end = min(base + memory.image.segments[name].size, window.end)
    expected = memory.expected(name, start-base, end-start)
    matches = mismatches = 0
    for address, byte in enumerate(expected, start):
        actual = window.data[address-window.start]
        if byte is None:
            continue
        if actual == byte:
            matches += 1
        else:
            mismatches += 1
            yield f"  0x{address:08X} captured {actual:02X}, expected {byte:02X}"
    skipped = len(window.data) - matches - mismatches
    yield f"Captured bytes vs relocated listing: {matches} equal, {mismatches} differ, {skipped} unchecked."


def stack(memory, fields):
    a7 = fields.get("A7")
    if "stack_bounds" in fields:
        low, high = fields["stack_bounds"]
        yield f"Original stack bounds [0x{low:08X}, 0x{high:08X})"
        if a7 is not None and not low <= a7 < high:
            yield "WARNING: Saved A7 is outside supplied bounds."
    window = fields.get("stack")
    if window is None:
        yield "No original stack bytes. No return addresses recovered."
        return
    yield "Captured original stack"
    yield from dump(window)
    yield "Possible return addresses after listed calls, not a backtrace"
    found = False
    for address, value, name, row, (target, offset) in stack_candidates(memory, window, a7):
        found = True
        dest = target if offset is None else f"{target}+0x{offset:X}"
        yield (f"  A7+0x{address-a7:X} = 0x{value:08X} after {name}+0x{row.offset:X} "
               f"{row_text(row)} -> {dest}")
    if not found:
        yield "  None identified with the supplied bases."


def report(image, record, alert=""):
    fields = snapshot(record, image, alert)
    memory = MemoryMap(image, record.get("bases", {}))
    if record.get("synthetic"):
        yield "SYNTHETIC RECORD. No hardware observation."
    yield f"Job {record['job']}, epoch {number(record['epoch'])}"
    yield "Fixture BLAKE2s  " + record.get("fixture_blake2s", "unavailable")
    for name, base in memory.bases.items():
        yield f"Supplied {name} payload 0x{base:08X}"
    error = f"0x{fields['error']:08X}" if "error" in fields else "unknown"
    sr = f"0x{fields['sr']:04X}" if "sr" in fields else "unknown"
    pc = f"0x{fields['pc']:08X}" if "pc" in fields else "unverified"
    yield f"Alert {error}   saved PC {pc}   SR {sr}"
    if "pc_mask" in fields:
        yield f"Partial PC transcription 0x{fields['pc_mask']}"
    if "pc" in fields and fields["pc"] == fields.get("error"):
        yield "WARNING: PC equals alert number. Check the original photograph."
    for start in range(0, len(REGS), 4):
        yield "  ".join(f"{r} " + (f"{fields[r]:08X}" if r in fields else "????????")
                        for r in REGS[start:start+4])
    yield from alert_notes(memory, fields)
    if "pc" in fields:
        yield from context(memory, fields["pc"])
        yield from instructions(memory, fields)
    else:
        yield "Incomplete PC. No instruction attribution or byte comparison."
    yield from stack(memory, fields)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--build", required=True, type=Path, help="directory with Hunk, listing and proof")
    parser.add_argument("--capture", type=Path, help="job metadata and optional observed state (JSON)")
    parser.add_argument("--alert", type=Path, help="verbatim alert transcription (UTF-8)")
    parser.add_argument("--job-files", nargs=2, type=Path, metavar=("RUN", "RECEIPTS"),
                        help="read local launch metadata, check runner and Hunk")
    args = parser.parse_args()
    if args.alert and not (args.capture or args.job_files):
        parser.error("--alert requires --capture or --job-files")
    try:
        image = load_build(args.build)
        lines = list(summary(image))
        record = read_json(args.capture) if args.capture else {}
        if args.job_files:
            sha = match_run(image, *args.job_files, record)
            lines.append(f"Runner SHA-256   {sha}")
            lines.append("Launch files agree. This does not establish completion.")
        if args.capture or args.alert:
            text = args.alert.read_text(encoding="utf-8") if args.alert else ""
            lines.extend(report(image, record, text))
        else:
            if args.job_files:
                lines.append(f"Job {record['job']}, epoch {record['epoch']}")
                lines.append("Fixture BLAKE2s  " + record["fixture_blake2s"])
            lines.append("Image and listing checked offline. No runtime capture supplied.")
    except (OSError, KeyError, ValueError, TypeError) as exc:
        print(f"Cannot map capture: {exc}", file=sys.stderr)
        return 2
    print("\n".join(lines))
    return 0


if __name__ == "__main__":
    sys.exit(main())
