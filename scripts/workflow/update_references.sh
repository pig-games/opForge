#!/usr/bin/env bash
set -euo pipefail

usage() {
  cat <<'EOF'
Usage:
  scripts/workflow/update_references.sh <allowed-reference-path> [more-paths...] -- <command> [args...]

Behavior:
  - Requires one or more explicit reference/golden paths to allow.
  - Sets opForge_UPDATE_REFERENCE=1 for the Rust tests and retains OPFORGE_UPDATE_REFERENCE=1.
  - Restricts Rust example reference writes to the listed files.
  - Checks the resulting Git changes against the allowlist. Does not undo writes.

Example:
  scripts/workflow/update_references.sh \
    examples/reference/riscv32/rv32i_integer.hex \
    examples/reference/riscv32/rv32i_integer.lst \
    -- cargo test --locked -p asm examples_match_reference_outputs -- --nocapture
EOF
}

if [[ "${1:-}" == "--help" || "${1:-}" == "-h" ]]; then
  usage
  exit 0
fi

allowed_paths=()
command=()
seen_separator=0

while [[ $# -gt 0 ]]; do
  if [[ "$1" == "--" ]]; then
    seen_separator=1
    shift
    command=("$@")
    break
  fi
  allowed_paths+=("$1")
  shift
done

if [[ ${#allowed_paths[@]} -eq 0 || $seen_separator -ne 1 || ${#command[@]} -eq 0 ]]; then
  usage >&2
  exit 1
fi

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
cd "${repo_root}"

check_paths() {
  python3 - "$1" "${allowed_paths[@]}" <<'PY'
import json
import os
from pathlib import Path
import subprocess
import sys

roots = ("examples/reference", "crates/opforge-asm/tests/goldens")
allowed = set()
for raw in sys.argv[2:]:
    path = Path(raw)
    if (".." in path.parts or not any(Path(root) in path.parents for root in roots)
            or path.resolve() != Path.cwd() / path or path.is_dir()):
        sys.exit(f"FAIL: allowlist path is not a governed reference/golden path: {raw}")
    allowed.add(path.as_posix())

# Use NUL-delimited paths. A rename must account for both the old and new names.
status = subprocess.check_output([
    "git", "status", "--porcelain=v1", "--no-renames", "-z", "-uall", "--", *roots
])
changed = {os.fsdecode(row[3:]) for row in status.split(b"\0") if row}
if sys.argv[1] == "before":
    if changed:
        sys.exit("FAIL: preserve existing reference changes before refreshing: " + ", ".join(sorted(changed)))
    print(json.dumps(sorted(allowed)))
elif changed - allowed:
    sys.exit("FAIL: update changed reference/golden outside allowlist: " + ", ".join(sorted(changed - allowed)))
else:
    print(f"PASS: reference update stayed within explicit allowlist ({len(changed)} file(s))")
PY
}

OPFORGE_REFERENCE_PATHS="$(check_paths before)"
export OPFORGE_REFERENCE_PATHS
command_status=0
opForge_UPDATE_REFERENCE=1 OPFORGE_UPDATE_REFERENCE=1 "${command[@]}" || command_status=$?
scope_status=0
check_paths after || scope_status=$?
if ((command_status != 0)); then
  exit "$command_status"
fi
exit "$scope_status"
