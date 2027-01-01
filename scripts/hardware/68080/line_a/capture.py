"""Parse a copied m68k alert or a bounded offline snapshot. No target access."""
from dataclasses import dataclass
import re

from image_map import digest, number, read_json, require

REGS = [bank + str(i) for bank in "DA" for i in range(8)]
HEX = r"(?:0[xX]|\$)?([A-Fa-f0-9]{1,8})"
REGISTER = re.compile(r"^(D0|D4|A0|A4)\s*:\s*(.+)$", re.I)
SCALAR = re.compile(r"^(PC|SR|Error)\s*:\s*" + HEX + r"(?:\s+-.*)?$", re.I)
MASKED_PC = re.compile(r"^PC\s*:\s*(?:0x|\$)?([0-9A-F?]{8})$", re.I)
MODULE = re.compile(r"^Module (.+?) Segment (\d+) (.+?) \(" + HEX + r"\) Offset " + HEX + "$", re.I)


def put(values, key, value):
    require(key not in values or values[key] == value, f"Contradictory {key} values")
    values[key] = value


def alert_fields(text):
    """Preserve the reporter's offset convention, even if a segment is named."""
    fields = {}
    after_pc = False
    for raw in text.splitlines():
        line = raw.strip()
        if not line:
            continue
        row = REGISTER.fullmatch(line)
        single = SCALAR.fullmatch(line)
        masked = MASKED_PC.fullmatch(line)
        segment = MODULE.fullmatch(line)
        if row:
            start = REGS.index(row[1].upper())
            parts = row[2].split()
            require(len(parts) == 4, f"Expected four registers in {row[1]} row")
            for i, word in enumerate(parts):
                require(re.fullmatch(r"(?:0[xX]|\$)?[0-9A-Fa-f]{8}", word), "Incomplete register")
                put(fields, REGS[start+i], int(word.removeprefix("$"), 16))
        elif single:
            key = single[1].lower()
            value = number(int(single[2], 16), 16 if key == "sr" else 32)
            put(fields, key, value)
        elif masked:
            put(fields, "pc_mask", masked[1].upper())
        elif segment and after_pc:
            # Only the Module line attached to the original PC is relevant.
            put(fields, "module", dict(name=segment[1], index=int(segment[2]), section=segment[3],
                                       start=int(segment[4], 16), offset=int(segment[5], 16)))
        elif re.match(r"^(?:Task\s*:|Function |Stack\s*:|SegTracker:|Hunk )", line, re.I):
            fields.setdefault("reporter", []).append(line)
        elif re.match(r"^(PC|SR|Error|[AD]\d)\s*:", line, re.I):
            raise ValueError(f"Unrecognized alert field {line.split(':')[0]}")
        after_pc = masked is not None or (single is not None and single[1].lower() == "pc")
    return fields


@dataclass
class Window:
    start: int
    data: bytes

    @property
    def end(self):
        return self.start + len(self.data)

    @classmethod
    def read(cls, obj, limit):
        require(isinstance(obj, dict) and set(obj) == {"start", "hex"}, "Need start and hex")
        start = number(obj["start"])
        require(isinstance(obj["hex"], str), "Expected hexadecimal bytes")
        data = bytes.fromhex(obj["hex"])
        require(0 < len(data) <= limit and start + len(data) <= 2**32, "Invalid captured range")
        return cls(start, data)


def check_job(record, image):
    require(record["image_sha256"] == image.sha, "Capture belongs to another executable")
    job = record["job"]
    require(isinstance(job, str) and re.fullmatch(r"[a-f0-9]{16}", job)
            and int(job[:8], 16) == number(record["epoch"]), "Job and epoch do not agree")
    if "fixture_blake2s" in record:
        value = record["fixture_blake2s"]
        require(isinstance(value, str) and re.fullmatch("[0-9a-f]{64}", value),
                "Invalid fixture digest")


def match_run(image, run, receipts, record):
    """Cross-check a local optimization run. Ignore paths and commands inside the files."""
    require(not record.get("synthetic"), "Keep synthetic records separate from launch files")
    plan = read_json(run / "plan.json")
    intent = read_json(receipts / "intent.json")
    start = read_json(receipts / "start.json")
    require(plan["label"] == intent["label"] and plan["label"], "Run and receipt labels differ")
    require(start["job"] == "fixture" and start["fixture_blake2s"] == intent["fixture_blake2s"],
            "Fixture receipts disagree")
    epoch = number(intent["info"]["server_epoch"])
    require(epoch == number(plan["target"]["server_epoch"]), "Launch epochs disagree")
    require(digest((run / "probe").read_bytes()) == intent["sha256"], "Runner digest differs")
    for key, value in (("job", start["id"]), ("epoch", epoch), ("image_sha256", plan["tool_sha256"]),
                       ("fixture_blake2s", start["fixture_blake2s"])):
        put(record, key, value)
    check_job(record, image)
    return intent["sha256"]


def snapshot(record, image, alert=""):
    """Fail closed on mismatched provenance. Missing evidence stays missing."""
    check_job(record, image)
    require(type(record.get("synthetic", False)) is bool, "Expected a Boolean synthetic flag")
    fields = alert_fields(alert)
    registers = record.get("registers", {})
    require(isinstance(registers, dict) and registers.keys() <= set(REGS), "Unknown register name")
    for key, value in registers.items():
        put(fields, key, number(value))
    for key in ("pc", "sr", "error"):
        if key in record:
            put(fields, key, number(record[key], 16 if key == "sr" else 32))
    require("pc" in fields or "pc_mask" in fields, "Need original PC or explicitly masked PC")
    if "pc_mask" in fields and "pc" in fields:
        require(all(a == "?" or a == b for a, b in zip(fields["pc_mask"], f"{fields['pc']:08X}")),
                "Observed PC disagrees with partial transcription")
    if "module" in fields and "pc" in fields:
        mod = fields["module"]
        require(mod["start"] + mod["offset"] == fields["pc"], "Module offset does not match PC")
    for key, limit in (("instructions", 256), ("stack", 1024)):
        if key in record:
            fields[key] = Window.read(record[key], limit)
    if "instructions" in fields:
        require("pc" in fields, "An instruction window requires a complete saved PC")
        data = fields["instructions"]
        require(data.start <= fields["pc"] and fields["pc"] + 2 <= data.end,
                "Instruction window does not cover the reported PC word")
    if "stack_bounds" in record:
        require(isinstance(record["stack_bounds"], list) and len(record["stack_bounds"]) == 2,
                "Expected stack_bounds [low, highExclusive]")
        low, high = map(number, record["stack_bounds"])
        require(low < high, "Invalid task stack bounds")
        fields["stack_bounds"] = (low, high)
    if "stack" in fields:
        data = fields["stack"]
        require("A7" in fields and "stack_bounds" in fields,
                "Need saved A7 and original stack bounds for stack bytes")
        require(low <= data.start <= fields["A7"] < data.end <= high,
                "Stack bytes outside original bounds or missing saved A7")
        if "instructions" in fields:
            code = fields["instructions"]
            for pos in range(max(code.start, data.start), min(code.end, data.end)):
                require(code.data[pos-code.start] == data.data[pos-data.start],
                        "Overlapping windows disagree")
    return fields
