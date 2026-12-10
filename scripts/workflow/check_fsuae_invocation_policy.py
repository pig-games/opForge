#!/usr/bin/env python3
"""Validate documented or scripted FS-UAE invocation policy."""

from __future__ import annotations

import argparse
import re
import shlex
import sys
from collections.abc import Iterator
from pathlib import Path

from native_porting_common import read_text, selected_paths


SMOKE = "OPFORGE_FS_UAE_SMOKE=1"
UNSUPPORTED_GATE = "OPFORGE_FS_UAE_TESTS=1"
FENCE = re.compile(r"^[ \t]*```([^\n]*)\n(.*?)^[ \t]*```[ \t]*$", re.M | re.S)
SHELL_LANGUAGES = {"", "bash", "sh", "shell", "zsh"}
CARGO_VALUE_OPTIONS = {
    "-p", "--package", "--exclude", "--manifest-path", "--target", "--target-dir",
    "--profile", "-F", "--features", "--bin", "--example", "--test", "--bench",
    "-j", "--jobs", "--color", "--config", "--message-format", "-Z",
}


def shell_commands(text: str) -> Iterator[list[str]]:
    """Split literal shell commands without interpreting shell expansions."""
    for line in text.replace("\\\n", "").splitlines():
        lexer = shlex.shlex(line, posix=True, punctuation_chars=True)
        lexer.whitespace_split = True
        try:
            tokens = list(lexer)
        except ValueError:
            continue
        command = []
        for token in tokens + [";"]:
            if token and all(char in ";&|()<>" for char in token):
                if command:
                    yield command
                    command = []
            else:
                command.append(token)


def test_filter(args: list[str]) -> str:
    args = iter(args)
    for arg in args:
        if arg in CARGO_VALUE_OPTIONS:
            next(args, None)
        elif not arg.startswith("-"):
            return arg
    return ""


def validate_invocation(text: str, source: str = "<input>") -> list[str]:
    if Path(source).suffix.lower() == ".md":
        text = "\n".join(
            body for language, body in FENCE.findall(text) if language.strip() in SHELL_LANGUAGES
        )
    errors: list[str] = []
    for command in shell_commands(text):
        while command and command[0] in {"if", "elif", "then", "do", "!", "env", "command"}:
            command = command[1:]
        exported = command[:1] == ["export"]
        if exported:
            command = command[1:]

        assignments = []
        while command and re.match(r"[A-Za-z_]\w*=", command[0]):
            assignments.append(command[0])
            command = command[1:]
        if UNSUPPORTED_GATE in assignments:
            errors.append(f"{source}: use the supported `{SMOKE}` opt-in")

        cargo_test = (
            not exported
            and command[1:2] == ["test"]
            and (Path(command[0]).name == "cargo" or command[0] == "${cargo_bin}")
        )
        opted_in = SMOKE in assignments
        if opted_in and (exported or not command):
            errors.append(f"{source}: attach `{SMOKE}` to the test or runner command")
        if not cargo_test:
            continue

        args = command[2:]
        separator = args.index("--") if "--" in args else len(args)
        scope = test_filter(args[:separator])
        if opted_in and not scope:
            errors.append(f"{source}: `{SMOKE}` requires an explicit test filter")
        if not (opted_in or "fs_uae" in scope):
            continue

        test_args = args[separator + 1:]
        if "--" in test_args:
            test_args = test_args[:test_args.index("--")]
        thread_counts = [
            arg.split("=", 1)[1] if "=" in arg else next_arg
            for arg, next_arg in zip(test_args, test_args[1:] + [""])
            if arg == "--test-threads" or arg.startswith("--test-threads=")
        ]
        if thread_counts != ["1"]:
            errors.append(f"{source}: FS-UAE cargo test invocation requires `--test-threads=1`")
    return errors


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("paths", nargs="*")
    parser.add_argument("--root", default=".")
    parser.add_argument("--staged", action="store_true")
    args = parser.parse_args()
    root = Path(args.root).resolve()
    errors: list[str] = []
    for path in selected_paths(root, args.paths, args.staged):
        if Path(path).suffix.lower() not in {".md", ".sh"}:
            continue
        errors.extend(validate_invocation(read_text(root, path), path))
    for error in errors:
        print(f"FAIL: {error}", file=sys.stderr)
    if errors:
        return 1
    print("PASS: FS-UAE invocation policy checks passed")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
