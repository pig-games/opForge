"""Recognize potential saved return PCs using verified instruction boundaries."""
from image_map import CODE


def call_target(image, section, row):
    """Return a static target, or an explicit indirect form, for a call row only."""
    if row.data or row.offset % 2:
        return None
    data = image.original(section, row)
    word = int.from_bytes(data[:2], "big")
    opcode = row.text.split(None, 1)[0].lower() if row.text else ""
    if word & 0xFF00 == 0x6100 and opcode.split(".")[0] == "bsr":
        size = {0: 4, 255: 6}.get(word & 255, 2)
        if len(data) != size:
            return None
        offset = row.offset + 2 + int.from_bytes(data[1 if size == 2 else 2:], "big", signed=True)
        return section, offset
    if word & 0xFFC0 == 0x4E80 and opcode == "jsr":
        if word == 0x4EB9 and len(data) == 6:
            target = image.segments[section].relocs.get(row.offset + 2)
            return target or "absolute", int.from_bytes(data[2:], "big")
        if word == 0x4EBA and len(data) == 4:
            return section, row.offset + 2 + int.from_bytes(data[2:], "big", signed=True)
        return "indirect/unresolved", None
    return None


def stack_candidates(memory, window, a7):
    """Each even slot is independent. A plausible value is not a verified frame."""
    for address in range(a7 + (a7 & 1), window.end - 3, 2):
        i = address - window.start
        value = int.from_bytes(window.data[i:i+4], "big")
        location = memory.locate(value)
        if value % 2 or not location or location[0] not in CODE:
            continue
        section, offset = location
        index = memory.image.find(section, offset)
        if not index:
            continue
        rows = memory.image.rows[section]
        before, after = rows[index-1], rows[index]
        if after.offset != offset or after.data or before.offset + before.size != offset:
            continue
        target = call_target(memory.image, section, before)
        if target:
            yield address, value, section, before, target
