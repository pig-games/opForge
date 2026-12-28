# SPDX-License-Identifier: GPL-3.0-or-later
"""Rewrite only staged Markdown links, retaining shipped targets locally.

Checkout-only targets use immutable GitHub URLs. The bounded Markdown scanner
supports inline/image links, reference definitions, angle destinations, escaped
punctuation and balanced parentheses. It leaves code and external URLs alone.
"""

import os
from pathlib import Path
import re
import shutil
import subprocess
import tomllib
from urllib.parse import quote, unquote, urlsplit


def release_tag(root: Path = Path('.')) -> str:
    with (root / 'Cargo.toml').open('rb') as manifest:
        version = tomllib.load(manifest)['workspace']['package']['version']
    if not re.fullmatch(r'\d+\.\d+\.\d+(?:-[\w.-]+)?', version, re.ASCII):
        raise ValueError(f'Unsupported release version: {version}')
    return 'v' + version


def source_revision(root: Path = Path('.')) -> str:
    if (root / '.git').exists():
        revision = subprocess.check_output(
            ['git', 'rev-parse', '--verify', 'HEAD'], cwd=root, text=True).strip()
    else:
        # Exported source bundles have no Git metadata.
        revision = os.environ.get('OPFORGE_SOURCE_SHA', '')
    if not re.fullmatch(r'[0-9a-f]{40}', revision):
        raise ValueError('Need a Git checkout or full OPFORGE_SOURCE_SHA for exported sources')
    return revision


def stage_documents(drawer: Path, revision: str, *, amiga: bool = False) -> None:
    """Include the matching documentation and compatibility module on both hosts."""
    notes = f'RELEASE_NOTES_{release_tag()}.md'
    names = [
        'README.md', 'LICENSE', notes, 'support/compat/mot.i',
        'documentation/opForge-reference-manual.md',
        'documentation/opForge-reference-manual.pdf',
        'documentation/motorola-source-migration.md',
        'documentation/native-lha-packaging.md',
    ]
    if amiga:
        installer = (drawer / 'Install-opForge').read_text(encoding='utf-8')
        if f'"{notes}"' not in installer:
            raise ValueError(f'Installer must copy {notes}')
        names.extend(['documentation/opForge.guide', 'documentation/opForge.guide.info'])
    else:
        names.append('documentation/libopforge-c-api.md')
    for name in names:
        source = Path(name)
        if not source.is_file() or not source.stat().st_size:
            raise ValueError(f'Missing or empty package input: {source}')
        destination = drawer / name
        destination.parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(source, destination)
    stage_links(drawer, revision)


def _prose(text: str) -> str:
    """Mask code without moving offsets into the original document."""
    lines = []
    fence = None
    for line in text.splitlines(keepends=True):
        match = re.match(r" {0,3}(`{3,}|~{3,})", line)
        if fence:
            if match and match[1][0] == fence[0] and len(match[1]) >= len(fence):
                fence = None
            lines.append(' ' * len(line))
        elif match:
            fence = match[1]
            lines.append(' ' * len(line))
        elif line.startswith(('    ', '\t')):
            lines.append(' ' * len(line))
        else:
            lines.append(line)
    prose = ''.join(lines)
    return re.sub(r'(`+)(?!`)([\s\S]*?)(?<!`)\1(?!`)',
                  lambda match: ' ' * len(match[0]), prose)


def _destinations(text: str):
    prose = _prose(text)
    starts = [match.end() for match in re.finditer(r'(?<!\\)\]\(\s*', prose)]
    starts += [match.end() for match in re.finditer(
        r'^ {0,3}\[[^\]\n]+\]:[ \t]*', prose, re.MULTILINE)]
    for start in sorted(set(starts)):
        if start >= len(prose):
            continue
        angle = prose[start] == '<'
        if angle:
            start += 1
        end, depth = start, 0
        while end < len(prose):
            char = prose[end]
            if char == '\\':
                end += 2
                continue
            if angle:
                if char == '>':
                    break
            else:
                if char.isspace() or (char == ')' and depth == 0):
                    break
                if char == '(':
                    depth += 1
                elif char == ')':
                    depth -= 1
            end += 1
        if end > start:
            yield start, end


def stage_links(drawer: Path, revision: str, root: Path = Path('.')) -> None:
    """Validate and rewrite links in Markdown copies already staged in drawer.

    ``revision`` must identify the matching checkout with its full Git SHA. A
    relative target must exist either in the drawer or checkout; escaping either
    tree is an error. Rewrites are deferred until every document validates.
    """
    if not re.fullmatch(r'[0-9a-fA-F]{40}', revision):
        raise ValueError('Release documentation requires a full 40 hex Git SHA')
    root, drawer = root.resolve(), drawer.resolve()
    if root == drawer or root.is_relative_to(drawer):
        raise ValueError('Release drawer must be separate from checkout documents')
    if not drawer.is_dir():
        raise ValueError(f'Missing release drawer: {drawer}')
    updates = []
    errors = []
    for document in sorted(drawer.rglob('*.md')):
        if document.is_symlink() or not document.resolve().is_relative_to(drawer):
            raise ValueError(f'Unsafe staged document: {document}')
        relative = document.relative_to(drawer)
        source_document = root / relative
        if source_document.exists() and document.samefile(source_document):
            raise ValueError(f'Staged document aliases checkout: {relative}')
        original = document.read_text(encoding='utf-8')
        replacements = []
        for start, end in _destinations(original):
            raw = original[start:end]
            target = re.sub(r'\\([!"#$%&\'()*+,\-./:;<=>?@\[\]\\^_`{|}~])', r'\1', raw)
            parsed = urlsplit(target)
            if parsed.scheme or parsed.netloc or target.startswith('#'):
                continue
            path = unquote(parsed.path)
            if not path:
                continue
            if '\\' in path or '\x00' in path or path.startswith('/'):
                errors.append(f'{relative}: unsafe relative link {raw}')
                continue
            local = (document.parent / path).resolve()
            source = (source_document.parent / path).resolve()
            if not local.is_relative_to(drawer) or not source.is_relative_to(root):
                errors.append(f'{relative}: link escapes package/checkout: {raw}')
            elif local.exists():
                continue
            elif not source.exists():
                errors.append(f'{relative}: missing link target: {raw}')
            else:
                # The desktop distribution installs its public header at top level.
                relocated = {'crates/opforge-ffi/opforge.h': 'opforge.h'}.get(
                    source.relative_to(root).as_posix())
                if relocated and (drawer / relocated).is_file():
                    path = Path(os.path.relpath(drawer / relocated, document.parent))
                    url = quote(path.as_posix(), safe='/')
                else:
                    kind = 'tree' if source.is_dir() else 'blob'
                    url = f'https://github.com/pig-games/opForge/{kind}/{revision}/'
                    url += quote(source.relative_to(root).as_posix(), safe='/')
                if parsed.query:
                    url += '?' + parsed.query
                if parsed.fragment:
                    url += '#' + parsed.fragment
                replacements.append((start, end, url))
        revised = original
        for start, end, url in reversed(replacements):
            revised = revised[:start] + url + revised[end:]
        if revised != original:
            updates.append((document, revised))
    if errors:
        raise ValueError('Invalid release documentation links:\n' + '\n'.join(errors))
    for document, revised in updates:
        document.write_text(revised, encoding='utf-8', newline='\n')
