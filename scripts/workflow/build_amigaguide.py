# SPDX-License-Identifier: GPL-3.0-or-later
"""Render the reference manual's Pandoc GFM blocks as a classic AmigaGuide."""

from dataclasses import dataclass, field
import hashlib
import json
from pathlib import Path
import re
import subprocess
import sys

SOURCE = Path("documentation/opForge-reference-manual.md")
GUIDE = SOURCE.with_name("opForge.guide")
WIDTH = 74
ASCII = str.maketrans({
    "’": "'", "“": '"', "”": '"', "–": "-", "−": "-", "—": " -- ", "…": "...",
    "✓": "[yes]", "✗": "[no]", "§": "section ", "·": "/",
})


def escape(text):
    return text.translate(ASCII).replace("\\", "\\\\").replace("@", "\\@")


def button(label, name):
    # The AmigaGuide command parser does not accept escaped quotes.
    label = label.replace('"', "'")
    if any(c in label for c in "{}\n"):
        raise ValueError(f"Invalid link label: {label}")
    return '@{"%s" link %s}' % (label, name)


def inline(items, links=None):
    """Render plain labels when links is None, formatted prose otherwise."""
    out = []
    for item in items:
        kind, data = item["t"], item.get("c")
        if kind in ("Space", "SoftBreak"):
            out.append(" ")
        elif kind == "LineBreak" or (kind == "RawInline" and data[1] == "<br>"):
            out.append("\n")
        elif kind in ("Str", "Code"):
            out.append(escape(data if kind == "Str" else data[1]))
        elif kind in ("Strong", "Emph"):
            text = inline(data, links)
            if links is not None and not text.startswith('@{"'):
                style = "b" if kind == "Strong" else "i"
                text = "@{" + style + "}" + text + "@{u" + style + "}"
            out.append(text)
        elif kind == "Link":
            label, dest = inline(data[1]), data[2][0]
            if links is None:
                out.append(label)
            elif dest.startswith("#"):
                out.append(button(label, links[dest[1:]]))
            else:
                # Keep repository paths and web addresses readable offline.
                out.append(label if label == dest else f"{label} ({escape(dest)})")
        else:
            raise ValueError(f"Unsupported inline: {item}")
    return "".join(out)


def wrap(text, indent):
    # Count the displayed label and button edges, keeping each command intact.
    for paragraph in text.splitlines():
        line, used = [], len(indent)
        for word in re.findall(r'(?:@\{"[^"]+" link [^}]+\}|\S)+', paragraph):
            visible = re.sub(r'@\{"([^"]+)" link [^}]+\}', r'[\1]', word)
            visible = re.sub(r'@\{u?[bi]\}', '', visible)
            if line and used + len(visible) + 1 > WIDTH:
                yield indent + " ".join(line)
                line, used = [], len(indent)
            used += len(visible) + bool(line)
            line.append(word)
        yield indent + " ".join(line)


def table(data, links, indent):
    # GFM tables have one header row and a single body of plain cells.
    header, bodies = data[3:5]
    rows = []
    for _, cells in header[1] + bodies[0][3]:
        rows.append([inline(cell[-1][0]["c"], links) for cell in cells])
    widths = [max(map(len, col)) for col in zip(*rows)]
    if sum(widths) + 2 * len(widths) - 2 + len(indent) <= WIDTH:
        rows.insert(1, ["-" * n for n in widths])
        for row in rows:
            yield indent + "  ".join(s.ljust(n) for s, n in zip(row, widths)).rstrip()
    else:
        # Long comparison rows read better as records than narrow columns.
        for n, row in enumerate(rows[1:]):
            if n:
                yield ""
            for key, value in zip(rows[0], row):
                yield from wrap(f"{key}: {value}", indent)


def blocks(items, links, indent=""):
    for n, item in enumerate(items):
        kind, data = item["t"], item["c"]
        if n and items[n - 1]["t"] not in ("Plain", "RawBlock"):
            yield ""
        if kind in ("Para", "Plain"):
            yield from wrap(inline(data, links), indent)
        elif kind == "CodeBlock":
            for line in data[1].splitlines():
                yield indent + "  " + escape(line) if line else ""
        elif kind in ("BulletList", "OrderedList"):
            ordered = kind == "OrderedList"
            start, entries = (data[0][0], data[1]) if ordered else (1, data)
            for i, entry in enumerate(entries, start):
                marker = f"{i}. " if ordered else "- "
                lines = blocks(entry, links, indent + " " * len(marker))
                yield indent + marker + next(lines).lstrip()
                yield from lines
        elif kind == "Table":
            yield from table(data, links, indent)
        elif kind == "RawBlock" and data[0] == "html":
            # The cover is HTML and the contents list has a div wrapper.
            text = re.sub("<[^>]+>", "", data[1].replace("<br>", " ")).strip()
            if text:
                yield from wrap(escape(text), indent)
        else:
            raise ValueError(f"Unsupported block: {kind}")


@dataclass
class Page:
    name: str
    title: str
    parent: str
    body: list = field(default_factory=list)
    children: list = field(default_factory=list)


def pages_from(items):
    pages, links, stack = [], {}, []
    for item in items:
        if item["t"] != "Header":
            pages[-1].body.append(item)
            continue
        level, (anchor, _, _), title = item["c"]
        name = "MAIN" if level == 1 else anchor[:30]
        if anchor == "alphabetical-index":
            name = "INDEX"
        if not re.fullmatch("[a-zA-Z0-9-]+", name) or anchor in links:
            raise ValueError(f"Invalid or duplicate node: {anchor}")
        links[anchor] = name
        del stack[level - 1:]
        page = Page(name, inline(title), stack[-1].name if stack else "MAIN")
        if '"' in page.title or "\n" in page.title:
            raise ValueError(f"Invalid AmigaGuide title: {page.title}")
        if stack:
            stack[-1].children.append(page)
        pages.append(page)
        stack.append(page)
    if len(set(p.name.lower() for p in pages)) != len(pages):
        raise ValueError("Duplicate AmigaGuide node name")
    return pages, links


def menu(page, links):
    children = page.children
    if page.name == "MAIN":
        yield "  ".join(button(label, links[dest]) for label, dest in (
            ("Install", "install-on-amigaos"), ("CLI options", "91-command-line-options"),
            ("Directives", "a1-directives"), ("Index", "alphabetical-index"),
        ))
        # Group the introductory pages before the numbered chapters.
        first = next(i for i, p in enumerate(children) if p.title.startswith("1. "))
        yield from wrap(" ".join(button(p.title, p.name) for p in children[:first]), "")
        children = children[first:]
        yield ""
    if page.name == "INDEX":
        yield button(children[0].title, children[0].name)
        for start in range(1, len(children), 8):
            yield "  ".join(button(p.title, p.name) for p in children[start:start + 8])
    else:
        for child in children:
            yield "  " + button(child.title, child.name)


def source_stamp():
    source = SOURCE.read_text(encoding="utf-8").encode("utf-8")
    return "@remark Markdown SHA-256 " + hashlib.sha256(source).hexdigest()


def generate():
    data = subprocess.check_output(["pandoc", "-f", "gfm", "-t", "json", SOURCE])
    pages, links = pages_from(json.loads(data)["blocks"])
    lines = [f"@database {GUIDE.name}", source_stamp(), "@index INDEX"]
    for i, page in enumerate(pages):
        lines.extend(["", f'@node {page.name} "{page.title}"', "@toc MAIN"])
        if i:
            lines.append("@prev " + pages[i - 1].name)
        if i + 1 < len(pages):
            lines.append("@next " + pages[i + 1].name)
        lines.append("@{b}" + page.title + "@{ub}")
        if page.parent != "MAIN":
            lines.append(button("Up", page.parent) + "  " + button("Contents", "MAIN"))
        body = "\n".join(blocks(page.body, links)).strip("\n")
        if body:
            lines.extend(["", body])
        if page.children:
            lines.extend(["", *menu(page, links)])
        lines.append("@endnode")
    return ("\n".join(lines) + "\n").encode("ascii")


if __name__ == "__main__":
    if "--check" in sys.argv:
        if not GUIDE.exists() or source_stamp() not in GUIDE.read_text("ascii").splitlines():
            sys.exit("Reference guide missing or stale. Run make manual-guide with Pandoc.")
    else:
        GUIDE.write_bytes(generate())
        print(GUIDE)
