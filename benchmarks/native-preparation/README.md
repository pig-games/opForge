# Native preparation benchmarks

`modules` exercises four modules, repeated include definitions, qualified whole-block references, constants, sections and an unused block. `macros` contains four modules and 1,000 explicit varied calls with nested/default macro arguments. Both target 68020 and emit source-directed `build/out.bin` and `build/out.hunk`. The native adapter requests these source outputs and compares both artifacts with live Rust outputs.

Use source-only output selection, matching existing native section controls. A CLI
BIN request combined with Hunk geometry is outside this comparison. Full-extension
indexed MOVE is also excluded: the preserved reference rejects that form. No
production parity repair was made to qualify these workloads.

## Current evidence (2026-10-23)

The current `modules` workload passes fresh native artifact checks on the
reference at `4bf7d4ee` and the S1 candidate. Both release and heap images produce
the exact live Rust artifacts: 104-byte BIN and 204-byte Hunk. In the heap runs,
reference and candidate both peak at 1,021,784 B; cumulative allocation/free
changes from 2,785,056 to 2,784,880 B. Source bytes read and packed bytes are 1,494 B
and 464 B in both runs, and terminal tracked ownership is zero. The observed
host durations, 0.517 s and 0.253 s, are too short for a speed claim. This
workload does not establish release speed or 2 MiB fit.

The current `macros` workload has no native runtime or memory qualification. Fresh
reference and candidate runs both exit 20 at `draw.asm:8`, on the first imported
`.R 0` after `ops` has been published; the live Rust oracle passes. Earlier success
under older capture policies does not qualify the current workload. The failure's
specific cause has not been established.

Run the ignored `native_preparation_benchmark_fs_uae` test with
`OPFORGE_PREPARATION_IMAGE`, `OPFORGE_PREPARATION_WORKLOAD` set to `modules` or
`macros`, and a
fresh absolute `OPFORGE_PREPARATION_RESULT_DIR` outside `target`. Use the
[FS-UAE environment](../../agents/rules/fs-uae.md). The adapter freezes inputs
and creates live Rust oracles. It stages the current
`packages/m68020--motorola68k.bin` external runtime package for the guest and
records its path, byte length and digest in `native-result.json`. When the image
includes memory telemetry, the result also includes the captured memory summary.
The result retains both exact artifact proofs and adds no production selector or
observer.

For the bounded disk-capture policy, set `OPFORGE_PREPARATION_CAPTURE_MODE=disk`;
`resident` or unset selects the reference storage policy. Disk mode supplies
`--capture-dir Work:` on the host-backed guest volume. Results identify the mode
and reject retained scratch payload files. The old disk-capture heap figures and
macro successes are not current qualifications. See the
[full-workload measurements](../../documentation/plans/native-performance-diagnosis.md).
