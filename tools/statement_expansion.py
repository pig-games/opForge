# SPDX-License-Identifier: GPL-3.0-or-later
"""Opt-in JSON-RPC client for the editor's checked, non-writing expansion."""
from __future__ import annotations

import json
from pathlib import Path
import subprocess
import threading


class ExpansionError(ValueError):
    pass


def apply_preview(source, preview, uri, version):
    """Apply exactly the server's UTF-16 versioned edits in memory."""
    if 'disabled' in preview:
        raise ExpansionError(preview['disabled']['reason'])
    changes = preview['edit']['documentChanges']
    if len(changes) != 1 or changes[0]['textDocument'] != {'uri': uri, 'version': version}:
        raise ExpansionError('Unexpected document or version in expansion')
    if preview['before'] != source:
        raise ExpansionError('Expansion source changed')
    lines = source.split('\n')
    def offset(position):
        line, column = position['line'], position['character']
        if line < 0 or line >= len(lines) or column < 0:
            raise ExpansionError('Invalid expansion position')
        encoded = lines[line].removesuffix('\r').encode('utf-16-le')
        try:
            prefix = encoded[:column * 2].decode('utf-16-le')
        except UnicodeDecodeError:
            raise ExpansionError('Expansion position splits a UTF-16 character') from None
        if column * 2 > len(encoded):
            raise ExpansionError('Invalid expansion column')
        return sum(len(text) + 1 for text in lines[:line]) + len(prefix)
    edits = sorted((offset(e['range']['start']), offset(e['range']['end']), e['newText'])
                   for e in changes[0]['edits'])
    if not edits or any(end < start for start, end, _ in edits) or any(
            left[1] > right[0] for left, right in zip(edits, edits[1:])):
        raise ExpansionError('Invalid or overlapping expansion edits')
    result = source
    for start, end, text in reversed(edits):
        result = result[:start] + text + result[end:]
    if result != preview['after']:
        raise ExpansionError('Expansion preview does not match edits')
    return result


def expand_file(path, server, module_paths=(), include_paths=(), cpu='68000', timeout=60, verify_binary=False):
    """Use the same assembler-backed server operation as VS Code. No file writes."""
    path = Path(path).resolve()
    source = path.read_bytes().decode('utf-8')
    uri = path.as_uri()
    process = subprocess.Popen([str(server)], stdin=subprocess.PIPE, stdout=subprocess.PIPE,
                               stderr=subprocess.DEVNULL)
    timed_out = threading.Event()
    def expire():
        timed_out.set()
        process.kill()
    timer = threading.Timer(timeout, expire)
    timer.start()
    counter = 0
    def send(method, params=None, request=False):
        nonlocal counter
        message = {'jsonrpc': '2.0', 'method': method}
        if params is not None:
            message['params'] = params
        if request:
            counter += 1
            message['id'] = counter
        payload = json.dumps(message).encode('utf-8')
        process.stdin.write(f'Content-Length: {len(payload)}\r\n\r\n'.encode() + payload)
        process.stdin.flush()
        if not request:
            return None
        while True:
            headers = {}
            while True:
                line = process.stdout.readline()
                if not line:
                    raise ExpansionError('Expansion server timed out' if timed_out.is_set()
                                         else 'Expansion server exited before responding')
                if line in (b'\r\n', b'\n'):
                    break
                name, value = line.decode('ascii').split(':', 1)
                headers[name.lower()] = value.strip()
            response = json.loads(process.stdout.read(int(headers['content-length'])))
            if response.get('id') == counter:
                if 'error' in response:
                    raise ExpansionError(response['error'].get('message', 'Expansion failed'))
                return response['result']
    try:
        send('initialize', {'capabilities': {}, 'initializationOptions': {'opforgeLsp': {
            'roots': [str(path.parent)], 'modulePaths': [str(Path(p).resolve()) for p in module_paths if Path(p).resolve() != path.parent],
            'includePaths': [str(Path(p).resolve()) for p in include_paths], 'defaultCpu': cpu,
            'defaultSyntax': 'mot', 'validation': {'debounceMs': 0}}}}, True)
        send('initialized', {})
        send('textDocument/didOpen', {'textDocument': {
            'uri': uri, 'version': 1, 'languageId': 'opforge', 'text': source}})
        preview = send('opforge/previewStatementExpansion', {
            'textDocument': {'uri': uri, 'version': 1}, 'wholeFile': True, 'verifyBinary': verify_binary}, True)
        result = apply_preview(source, preview, uri, 1)
        if verify_binary and preview.get('binaryComparison', {}).get('equal') is not True:
            raise ExpansionError('Server did not verify binary equality')
        send('shutdown', None, True)
        send('exit')
        return result.encode('utf-8')
    finally:
        timer.cancel()
        if process.poll() is None:
            process.kill()
        process.wait()
        process.stdin.close()
        process.stdout.close()
