#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Conservative, UTF-8 preserving MOT migration preview. Never writes source files."""
from __future__ import annotations

import argparse
from collections import Counter
from dataclasses import dataclass
import difflib
from pathlib import Path
import re
import sys

RULES_PATH = Path(__file__).resolve().parents[1] / 'crates/opforge-families/src/m68k/mot_rules.tsv'
RULES = {key: (replacement, reason) for key, replacement, reason in
         (line.split('\t') for line in RULES_PATH.read_text(encoding='utf-8').splitlines())}
LABEL = re.compile(r'([A-Za-z_][A-Za-z0-9_]*:)([ \t]*)(.*)', re.ASCII)
NUMBER = re.compile(r'(?:\$[0-9a-fA-F]+|[0-9]+)', re.ASCII)
LOCAL = re.compile(r'\.[A-Za-z_][A-Za-z0-9_]*:', re.ASCII)
BRANCH = re.compile(r'b(?:ra|sr|cc|cs|eq|ne|hi|ls|hs|lo|ge|gt|le|lt|mi|pl|vc|vs)')
ABSOLUTE = re.compile(r'(?:^|,)\$[0-9a-fA-F]+(?:,|$)')
INCLUDE = re.compile(r'"([A-Za-z0-9_./-]+)"', re.ASCII)


@dataclass(frozen=True)
class Diagnostic:
    path: Path
    line: int
    reason: str

    def __str__(self):
        return f'{self.path}:{self.line}: {self.reason}'


class ConversionError(ValueError):
    def __init__(self, diagnostics):
        self.diagnostics = diagnostics
        super().__init__('\n'.join(map(str, diagnostics)))


def _split_unquoted(line, delimiter):
    quote = None
    for index, char in enumerate(line):
        if quote is not None:
            if char == quote:
                quote = None
        elif char in "\"'":
            quote = char
        elif char == delimiter:
            return line[:index], line[index:]
    return line, ''


def _review_reason(key, operand):
    """Explain common blockers without inferring instruction encodings."""
    if key in RULES:
        return RULES[key][1]
    if LOCAL.fullmatch(key):
        return RULES['@local'][1]
    if BRANCH.fullmatch(key):
        return RULES['@branch'][1]
    if _split_unquoted(operand, '*')[1]:
        return RULES['@inline'][1]
    if key in ('move.w', 'btst') and ABSOLUTE.search(operand):
        return RULES['@absolute'][1]
    return RULES['@unsupported'][1]


def _valid_bytes(operand):
    pos = 0
    while pos < len(operand):
        if operand[pos] in "\"'":
            end = operand.find(operand[pos], pos + 1)
            if end <= pos + 1 or any(c == '\\' or not ' ' <= c <= '~'
                                     for c in operand[pos + 1:end]):
                return False
            pos = end + 1
        else:
            match = NUMBER.match(operand, pos)
            if not match:
                return False
            value = match[0]
            try:
                if (int(value[1:], 16) if value.startswith('$') else int(value)) > 255:
                    return False
            except ValueError:
                return False
            pos = match.end()
        if pos == len(operand):
            return True
        if operand[pos] != ',':
            return False
        pos += 1
        while pos < len(operand) and operand[pos] in ' \t':
            pos += 1
    return False


def _local_include(path, operand):
    match = INCLUDE.fullmatch(operand)
    if not match:
        return False
    name = match[1]
    parts = name.split('/')
    if name.startswith('/') or any(p in ('', '.', '..') for p in parts):
        return False
    target = path.parent
    for part in parts:
        target = target / part
        if target.is_symlink():
            return False
    return target.is_file()


def convert_file(path: Path) -> bytes:
    """Return a complete safe conversion, or raise ConversionError. No file writes."""
    path = Path(path)
    return _convert(path, path.read_bytes())


def _convert(path, source):
    try:
        text = source.decode('utf-8')
    except UnicodeDecodeError as error:
        number = source.count(b'\n', 0, error.start) + 1
        raise ConversionError([Diagnostic(path, number, RULES['@encoding'][1])]) from None
    result, errors = [], []
    header_seen = started = False
    newline = '\r\n' if '\r\n' in text else '\r' if '\r' in text else '\n'
    for number, line in enumerate(text.splitlines(keepends=True), 1):
        body = line.rstrip('\r\n')
        ending = line[len(body):]
        if body.startswith('*'):
            tail = body[1:]
            title = tail.strip(' \t')
            if (tail.startswith(('*', '------')) or not title.strip('*')
                    or (tail.startswith((' ', '\t')) and title.startswith('==='))
                    or (tail.startswith((' ', '\t')) and not title.startswith('='))):
                result.append(RULES['@comment'][0] + tail + ending)
                started = True
                continue
        code, comment = _split_unquoted(body, ';')
        stripped = code.strip(' \t')
        if not stripped:
            result.append(line)
            continue
        prefix = code[:len(code) - len(code.lstrip(' \t'))]
        statement = code[len(prefix):]
        label = LABEL.fullmatch(statement)
        has_label = bool(label)
        if label:
            started = True
            prefix += label[1] + label[2]
            statement = label[3]
            if not statement:
                result.append(line)
                continue
        match = re.fullmatch(r'([^ \t]+)([ \t]*)(.*?)([ \t]*)', statement)
        mnemonic, spacing, operand, trailing = match.groups()
        key = mnemonic.lower()
        reason = None
        if statement.startswith('*'):
            reason = RULES['@ambiguous'][1]
        elif key == '.syntax':
            if header_seen:
                reason = 'Duplicate .syntax directive requires manual migration'
            elif started:
                reason = 'Late .syntax directive requires manual migration'
            elif operand not in ('mot', 'opforge'):
                reason = 'Invalid .syntax directive, expected mot or opforge'
            else:
                header_seen = True
                result.append(prefix + '.syntax' + spacing + 'opforge' + trailing + comment + ending)
                continue
        elif not prefix and not key.startswith('.'):
            reason = RULES['@ambiguous'][1]
        elif key in ('include', '.include', 'incbin', '.incbin'):
            if has_label or not _local_include(path, operand):
                reason = RULES['@path'][1]
        elif key in ('dc.b', '.byte'):
            if not _valid_bytes(operand):
                reason = RULES['dc.b'][1]
        elif (key in ('move.l', 'move.w', 'movea.l', 'movea.w')
              and re.fullmatch(r'[Dd][0-7],[Aa][0-7]', operand)):
            key = '@' + key if key.startswith('move.') else mnemonic
        elif key == 'even':
            if has_label or operand:
                reason = RULES['even'][1]
        elif not has_label and key + ' ' + operand == RULES['even'][0]:
            # Recognize the exact padding emitted by a previous pass.
            pass
        else:
            reason = _review_reason(key, operand)
        started = True
        if reason:
            errors.append(Diagnostic(path, number, reason))
        else:
            replacement = RULES.get(key, (key, ''))[0]
            result.append(prefix + replacement + spacing + operand + trailing + comment + ending)
    if errors:
        raise ConversionError(errors)
    if not header_seen:
        result.insert(0, '.syntax opforge' + newline)
    return ''.join(result).encode('utf-8')


def preview(path, expand=None):
    before = path.read_bytes()
    after = expand(path) if expand else _convert(path, before)
    diff = difflib.unified_diff(
        before.decode('utf-8').splitlines(keepends=True),
        after.decode('utf-8').splitlines(keepends=True),
        fromfile=str(path), tofile=str(path) + ' (preview)',
    )
    return ''.join(line if line.endswith(('\n', '\r')) else
                   line + '\n\\ No newline at end of file\n' for line in diff)


def report(paths, errors):
    """Group each file's diagnostics by reason, retaining physical line numbers."""
    by_file = {}
    totals = Counter()
    for error in errors:
        by_file.setdefault(error.path, {}).setdefault(error.reason, []).append(error.line)
        totals[error.reason] += 1
    for path in paths:
        reasons = by_file.get(path)
        if not reasons:
            print(f'{path} — no scanner blockers')
            continue
        print(f'{path} — {sum(map(len, reasons.values()))} blockers')
        for reason, lines in reasons.items():
            print(f'  {",".join(map(str, lines))}  {reason}')
    print(f'{len(by_file)}/{len(paths)} files blocked, {len(errors)} diagnostics')
    for reason, count in totals.most_common():
        print(f'  {count}  {reason}')


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('path', type=Path, help='source file or directory tree; preview only')
    parser.add_argument('--report', action='store_true',
                        help='group blockers by file, line and reason instead of producing a diff')
    parser.add_argument('--expand-statements', action='store_true',
                        help='opt in to assembler-backed whole-file statement expansion; keeps syntax and imports')
    parser.add_argument('--lsp-path', type=Path, help='opforge-lsp executable (required for expansion)')
    parser.add_argument('--module-path', action='append', type=Path, default=[])
    parser.add_argument('--include-path', action='append', type=Path, default=[])
    parser.add_argument('--verify-binary', action='store_true',
                        help='compare fresh original and expanded binary images in memory (requires --expand-statements)')
    parser.add_argument('--cpu', default='68000', help='CPU for assembler-backed expansion')
    args = parser.parse_args(argv)
    if args.expand_statements and (not args.lsp_path or args.report):
        parser.error('--expand-statements requires --lsp-path and cannot be combined with --report')
    if args.verify_binary and not args.expand_statements:
        parser.error('--verify-binary requires --expand-statements')
    expand = None
    if args.expand_statements:
        from statement_expansion import expand_file
        expand = lambda path: expand_file(path, args.lsp_path.resolve(), args.module_path, args.include_path, args.cpu, verify_binary=args.verify_binary)
    if not args.path.exists():
        parser.error('path does not exist')
    paths = [args.path]
    if args.path.is_dir():
        extensions = {'.s', '.asm', '.i', '.inc'}
        paths = sorted(p for p in args.path.rglob('*')
                       if p.is_file() and p.suffix.lower() in extensions)
    previews, errors = [], []
    for path in paths:
        if path.is_symlink():
            errors.append(Diagnostic(path, 1, RULES['@path'][1]))
            continue
        try:
            if args.report:
                convert_file(path)
            else:
                previews.append(preview(path, expand))
        except ConversionError as error:
            errors.extend(error.diagnostics)
        except (OSError, ValueError) as error:
            errors.append(Diagnostic(path, 1, str(error)))
    if args.report:
        report(paths, errors)
        return int(bool(errors))
    if errors:
        print('\n'.join(map(str, errors)), file=sys.stderr)
        print('Conversion blocked. No files changed.', file=sys.stderr)
        return 1
    sys.stdout.write(''.join(previews))
    return 0


if __name__ == '__main__':
    raise SystemExit(main())
