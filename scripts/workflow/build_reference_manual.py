# SPDX-License-Identifier: GPL-3.0-or-later
"""Render the reference manual's review layout using Pandoc GFM and WeasyPrint.

Run from the repository root with Pandoc, WeasyPrint and Liberation fonts.
MANUAL_GITHUB_REF can pin repository-relative links to a source revision.
"""
import html
import os
from pathlib import Path
import posixpath
import re
import subprocess
from urllib.parse import urlsplit

SOURCE = Path("documentation/opForge-reference-manual.md")
OUTPUT = SOURCE.with_suffix(".pdf")
STYLESHEET = SOURCE.with_name("reference-manual-print.css")


def render_html(source, ref):
    body = subprocess.check_output(
        ["pandoc", "--from=gfm", "--to=html5", "--wrap=none", "--no-highlight", str(source)],
        text=True,
    )
    body = re.sub(
        r'(<h1 id="opforge-reference-manual">\s*<strong>opForge</strong>)\s+Reference\s+Manual',
        r'\1 <br>Reference Manual', body, count=1,
    )
    # Keep product/edition names bold in prose, but never alter code.
    parts = re.split(r"(<[^>]+>)", body)
    stack = []
    for i, part in enumerate(parts):
        if part.startswith("<"):
            close = re.match(r"</(strong|b|code|pre)>", part, re.I)
            start = re.match(r"<(strong|b|code|pre)(?:\s|>)", part, re.I)
            if close and stack and stack[-1] == close.group(1).lower():
                stack.pop()
            elif start:
                stack.append(start.group(1).lower())
        elif not stack:
            parts[i] = re.sub(
                r"(?<![\w.-])(opForge|PC edition|AmigaOS)(?![\w.-])",
                r"<strong>\1</strong>", part,
            )
    body = "".join(parts)
    body = body.replace(
        '<h2 id="alphabetical-index">',
        '<section class="index"><h2 id="alphabetical-index">', 1,
    ) + "</section>"
    # Keep the five-column scope comparison readable without applying a global
    # table layout that would make the other tables unnecessarily narrow.
    pattern = (
        r'(<h3 id="a3-scope-behavior-at-a-glance">.*?</h3>\s*<p>.*?</p>\s*)'
        r'<table>(?=\s*<thead>\s*<tr(?: class="header")?>\s*<th>Construct</th>'
        r'\s*<th>Definition lookup</th>\s*<th>Expansion form</th>'
        r'\s*<th>Scope impact at call site</th>\s*<th>Notes</th>\s*</tr>)'
    )
    columns = "".join(f'<col style="width:{width}%">' for width in (15, 24, 21, 19, 21))
    body, count = re.subn(
        pattern, r'\1<table class="scope-comparison"><colgroup>' + columns + "</colgroup>",
        body, flags=re.S,
    )
    if count != 1:
        raise ValueError("Expected one scope comparison table")
    # Break the operator list between operators, never within one.
    def operator_spans(match):
        return match[1] + re.sub(
            r"[^\s]+", lambda token: '<span class="operator-token">' + token[0] + "</span>",
            match[2],
        ) + match[3]

    body, count = re.subn(
        r'(<h3 id="a2-assignment-operators">.*?</h3>\s*<pre><code>)(.*?)(</code></pre>)',
        operator_spans, body, flags=re.S,
    )
    if count != 1:
        raise ValueError("Expected one assignment operator list")

    def rewrite(match):
        href = html.unescape(match[1])
        url = urlsplit(href)
        if url.scheme or href.startswith(("#", "//")):
            return match[0]
        path = posixpath.normpath(posixpath.join("documentation", url.path))
        kind = "tree" if url.path.endswith("/") else "blob"
        target = f"https://github.com/pig-games/opForge/{kind}/{ref}/{path}"
        if url.fragment:
            target += "#" + url.fragment
        return 'href="' + html.escape(target, quote=True) + '"'

    body = re.sub(r'href="([^"]+)"', rewrite, body)
    ids = set(re.findall(r'\bid="([^"]+)"', body))
    unresolved = set(re.findall(r'href="#([^"]+)"', body)) - ids
    if unresolved:
        raise ValueError(f"Unresolved manual anchors: {sorted(unresolved)}")
    return (
        '<!doctype html><html lang="en"><head><meta charset="utf-8">'
        '<title>opForge Reference Manual</title><meta name="generator" content="pandoc">'
        "</head><body>" + body + "</body></html>"
    )


def main():
    from weasyprint import CSS, HTML

    ref = os.environ.get("MANUAL_GITHUB_REF", "main")
    HTML(string=render_html(SOURCE, ref), base_url=str(SOURCE.parent.resolve())).write_pdf(
        str(OUTPUT), stylesheets=[CSS(filename=str(STYLESHEET))]
    )


if __name__ == "__main__":
    main()
