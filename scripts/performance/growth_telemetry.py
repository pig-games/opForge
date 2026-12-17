"""Decode the six terminal growth records after independent native artifact proof."""
import re

_ROW = re.compile(r"progress p=4752000([0-5]) f=([0-9A-F]{8}) l=([0-9A-F]{8}) "
                  r"r=([0-9A-F]{8}) m=([0-9A-F]{8})")


def decode_growth_telemetry(text, *, terminal_complete, memory=None):
    """Report raw ticks and empty-window cost separately. Never silently clamp noise."""
    if not terminal_complete:
        raise ValueError("incomplete growth run")
    lines = [line for line in text.splitlines() if line.startswith("progress p=4752")]
    if len(lines) != 6:
        raise ValueError("missing or duplicate growth records")
    rows = []
    for index, line in enumerate(lines):
        match = _ROW.fullmatch(line)
        if not match or int(match[1]) != index or int(match[5], 16):
            raise ValueError("invalid growth record, order or live allocation balance")
        rows.append(tuple(int(field, 16) for field in match.groups()[1:4]))
    hz, errors, failures = rows[0]
    if not hz or errors or failures:
        raise ValueError("invalid growth clock, accounting or allocation failure")
    if memory is not None and hz != memory["eclock_hz"]:
        raise ValueError("growth E-clock frequency differs from MEMD")
    result = {"eclock_hz": hz}
    amounts = (0, *rows[5])
    for name, row, amount in zip(("control", "allocate", "copy", "release"), rows[1:5], amounts):
        count, high, low = row
        ticks = (high << 32) | low
        invalid_amount = name != "control" and (bool(count) != bool(amount) or amount < count)
        if (not count and ticks) or invalid_amount:
            raise ValueError("inconsistent growth counts, bytes or ticks")
        result[name] = {"calls": count, "bytes": amount, "ticks": ticks, "seconds": ticks / hz}
    control = result["control"]
    if (control["calls"] != result["allocate"]["calls"]
            or result["release"]["calls"] > control["calls"]
            or result["copy"]["calls"] > result["release"]["calls"]
            or not amounts[2] <= amounts[3] <= amounts[1]):
        raise ValueError("inconsistent growth scope totals")
    overhead = control["seconds"] / control["calls"] if control["calls"] else 0
    for name in ("allocate", "copy", "release"):
        row = result[name]
        row["adjusted_seconds"] = row["seconds"] - row["calls"] * overhead
    return result
