# libopforge Embedding Cookbook

This cookbook collects short `libopforge` embedding recipes for common host shapes.

Use the host API and examples from the same checkout during the beta.

## 1. Quick chooser

| If your host needs... | Start with | Why | Reference example |
|---|---|---|---|
| a short-lived Rust build or validation command | `libopforge::asm::Assembler::builder(...)` | borrowed builder flow with minimal host-owned state | `documentation/libopforge-developer-guide-examples/libopforge_borrowed.rs` |
| a long-lived service, worker, GUI, or callback-driven integration | `libopforge::asm::AssemblerSession::builder(...)` | owned/session shape keeps host state stable across requests | `documentation/libopforge-developer-guide-examples/libopforge_filesystem.rs` |
| in-memory sources or outputs | `libopforge::io::MemorySourceProvider` and `MemoryOutputSink` | avoids filesystem assumptions and fits editors, tests, and sandboxed hosts | `documentation/libopforge-developer-guide-examples/libopforge_in_memory.rs` |
| dependency inspection before final emission | `prepare()` or `AssemblerSession::prepare()` | exposes CPU choice, source map, and dependency files before output emission | `documentation/libopforge-developer-guide-examples/libopforge_prepared.rs` |
| a C or C++ host boundary | `crates/opforge-ffi` session and request APIs | mirrors the same owned/session model without inventing a second orchestration layer | [embed.c](../crates/opforge-ffi/examples/embed.c) |

## 2. Recipe: short-lived Rust build command

This recipe fits hosts that already own filesystem paths and only need one request at a time.

1. Start with `Assembler::builder(root_path)`.
2. Set only the request-specific knobs your command actually owns, such as `output_format(...)` or `cpu_override(...)`.
3. Call `check()` for validation-only commands or `assemble()` when you want emitted artifacts.

Use `check()` for background validation because it suppresses normal output-side effects. Use `assemble()` for real builds.

Reference example: `documentation/libopforge-developer-guide-examples/libopforge_borrowed.rs`.

## 3. Recipe: long-lived or callback-driven host

This recipe fits hosts with a request pipeline, worker pool, GUI session, or other owned state that should outlive a single borrowed call.

1. Start with `AssemblerSession::builder(root_path)`.
2. Attach host-owned source and output adapters, explicit `output_base`, and any reusable config.
3. Reuse the session entry shape across validation and assembly requests.

This is the default recommendation for new integrations because it adapts cleanly to services, FFI handles, and non-filesystem hosts.

Reference examples:

- `documentation/libopforge-developer-guide-examples/libopforge_filesystem.rs`
- `documentation/libopforge-developer-guide-examples/libopforge_in_memory.rs`

## 4. Recipe: in-memory editor or test host

This recipe fits hosts that keep sources and outputs outside the filesystem.

1. Build a `MemorySourceProvider` with virtual file paths.
2. Capture outputs in `MemoryOutputSink`.
3. Use `bytes()` for arbitrary artifacts and `text()` only for text outputs.

This is the right fit for editors, browser-like hosts, tests, and worker-based integrations that keep source state outside the filesystem.

Reference example: `documentation/libopforge-developer-guide-examples/libopforge_in_memory.rs`.

## 5. Recipe: build preview before emission

Prepared flows are useful when the host needs metadata before deciding whether to emit outputs.

1. Call `prepare()` or `AssemblerSession::prepare()`.
2. Inspect `root_module_id()`, `cpu_name()`, `source_map()`, and `dependency_files()`.
3. Choose `assemble()` or `check()` for the prepared value.

This is useful for IDE previews, dependency-graph reconciliation, and build systems that separate expansion from output emission.

Reference example: `documentation/libopforge-developer-guide-examples/libopforge_prepared.rs`.

## 6. Recipe: background validation in an existing tool

This recipe focuses on diagnostics without generating listings, hex, labels, or other outputs.

1. Map your source abstraction onto `SourceProvider`.
2. Map your artifact abstraction onto `OutputSink` only if your host also performs real assembly.
3. Call `check()` for validation commands.
4. Surface `Diagnostic` values directly instead of flattening them early.

If your tool also exposes line-level editing features, pair this with `libopforge::opcore`, `libopforge::processing`, or `libopforge::asm::opasm` rather than reparsing every edit as a full build.

## 7. Embedding from C or C++

For an assembler that owns layout, use the [single-instruction
API](libopforge-c-api.md#single-68080-instructions) to obtain the exact
bytes of a self-contained 68080 instruction. For example, `move.l (a1)+,-(a2)`
returns `25 19` and `move.l 4(a0),-8(a1)` returns `23 68 00 04 FF F8`.
Both are complete without a relocation. When using GCC inline assembly,
declare any updated pointer as a read/write address register (`"+a"`) and
describe memory and condition-code effects.

Use `move.l 4+_Table,d0` to read the second longword,
`move.l d0,8+_Table` to write the third,
and `lea 4+_Table,a0` or `movea.l #4+_Table,a0` to obtain the second
element's address. Call the [symbolic fragment API](libopforge-c-api.md#symbolic-absolute-operands)
and record the absolute 32-bit fixup and its signed addend in the host
assembler. Leave the placeholder zero until the host applies the fixup.

Use the returned byte offset for each instruction. In
`movem.l d0-d3,4+_Table`, the register mask occupies bytes 2–3 and the
address occupies bytes 4–7. In `move.l 4+_Table,12(a1)`, the address
occupies bytes 2–5 and the displacement occupies bytes 6–7. Copy the full
instruction and patch only the four address bytes. In GCC inline assembly,
use `%c` with an `"i"` address constant to retain a symbolic memory address
when optimizing. Declare the memory read or write separately with `"m"`
or `"=m"` so GCC can track the effect.

For `lea _Table+4(pc),a0`, use the [PC-relative template API](libopforge-c-api.md#pc-relative-templates)
and defer the displacement until section layout is known. Add the reported
byte offset to the instruction address to find the PC base. For example,
at `0x1000` with `_Table` at `0x1010`, `movem.l _Table(pc),d0-d3` uses
`0x1004` and becomes `4C FA 00 0F 00 0C`. At the same instruction address,
`move.l _Table(pc),-12(a1)` uses `0x1002` and becomes `23 7A 00 0E FF F4`.
Both templates occupy six bytes. A host without relaxation must reject a
displacement outside the signed 16-bit range. Apollo GAS can grow either
instruction to ten bytes and recheck the final displacement.

For an [integer branch](libopforge-c-api.md#integer-branch-templates),
call `opforge_asm_encode_fragment` in `OPFORGE_FRAGMENT_RELAXABLE` mode and require a relocatable
result with kind `OPFORGE_FIXUP_BRANCH_BE`. For `bne .L2-4` at `0x1000`
with `.L2` at `0x1010` after layout, the displacement is
`0x1010 - 4 - 0x1002 = 10`. A host that selects the short form emits
`66 0A`. Recompute the displacement if either address changes.

In the companion Apollo GAS build, GCC can supply a local label directly.
Keep the flag-setting instruction and its consumer in the same `asm goto`
and list the destination so GCC sees both control-flow paths.

```c
int is_zero(unsigned value)
{
    __asm__ goto ("tst.l %0\n\t.opforge \"beq %l[zero]\""
                  : : "d"(value) : "cc" : zero);
    return 0;
zero:
    return 1;
}
```

[Build and run the complete C example](libopforge-c-api.md#build-and-package)
to create a Hunk object directly from Motorola source. It uses the same
request as a filesystem build. Include [opforge.h](../crates/opforge-ffi/opforge.h)
and initialize the request before setting fields.

```c
opforge_asm_request q;
if (opforge_asm_request_init(&q, sizeof q) != OPFORGE_STATUS_OK) return 1;
q.source.root_path = "callable.s";
q.source.syntax = OPFORGE_SYNTAX_MOT;
q.execution.cpu_override = "68080";
q.output.emit_outputs = OPFORGE_DEFAULT_OUTPUTS_DISABLE;
q.output.hunk_object_name_override = "callable.o";
q.output.capture_outputs = 1;
opforge_asm_report *r = opforge_asm_assemble(&q);
if (!r) return 1;
int ok = opforge_asm_report_status(r) == OPFORGE_STATUS_OK;
if (ok) {
    opforge_output_view object = opforge_asm_report_output(r, 0);
    /* Copy or consume object.data and object.len here. */
    ok = object.path && object.len != 0;
}
opforge_asm_report_free(r);
return ok ? 0 : 1;
```

The [fixture](../crates/opforge-ffi/tests/fixtures/desktop/callable.s) needs
object output because it has an unresolved external reference. Disabling
default outputs avoids unrelated absolute artifacts. To write the file on
disk, leave `capture_outputs` at zero and inspect the report status. To select
a Hunk executable or S-record for absolute source, set `hunk_name_override`
or `srec_name_override`. For syntax aliases, supply an array of UTF-8 strings
such as `"SHORT_BEQ=BEQ"` and its count in `source.syntax_aliases`.

### Choosing I/O

- For an unsaved editor buffer, set `source.text` and keep a logical
  `source.root_path` for naming and filesystem dependency lookup.
- For a virtual tree, set `source.provider` and `source.user_data`. Implement
  read, stat, directory listing and canonicalization, including binary reads.
  Return missing for lookup misses and error for failed operations. The
  [host I/O client](../crates/opforge-ffi/tests/host_io.c) supplies the root,
  an imported module, an include and an embedded binary.
- For either memory source, capture outputs, install `output.callbacks`, or
  do both. The library buffers complete files and delivers them in path order
  after assembly succeeds. Honor dependency append in the host when requested.
  A rejected write fails the report. Earlier writes may already be visible.
- Use `opforge_asm_check` for validation without writes. Set
  `output.no_outputs` to suppress every output on an assembly run, including
  source-directed files, labels and dependencies.

### Reusing work and handling errors

1. Call `opforge_asm_session_create(&q, &session)`. Check and free its owned
   report. The session copies strings and callback tables. Keep callback code
   and context alive until the last related handle is freed.
2. Use `opforge_asm_session_check` or `opforge_asm_session_assemble` to pick up
   changes to provider files. To reuse prepared work, call
   `opforge_asm_session_prepare` and inspect the borrowed `opforge_prepared_error`
   before accessing origins, file snapshots, CPU and dependencies.
3. Run `opforge_prepared_asm_session_assemble` or `opforge_prepared_asm_session_check`.
   Inspect the workflow code and message on failure. Enumerate diagnostics
   with `opforge_diag_count_from_asm_report` and the indexed diagnostic queries
   for source locations, related spans, notes, help and fixits.
4. Free each run report after consuming its borrowed data. Release handles
   with `opforge_prepared_asm_session_free` and `opforge_asm_session_free`.
   Independent sessions can run concurrently. Serialize each session family.

## 8. Common rules that hold across recipes

- Prefer `libopforge` over lower-level workspace crates unless you are intentionally extending opForge internals.
- Start with `AssemblerSession` unless borrowed lifetimes are clearly the better fit for the host.
- Set `output_base` explicitly when artifact names must not be derived from `root_path`.
- Use memory-backed providers and sinks for tests, editors, overlays, and sandboxed environments.
- Use prepared flows when your host needs dependency or source-map metadata before emission.

Execution-mode selection, continuation-head choices, and lockstep parity workflows are documented in `documentation/libopforge-execution-modes-and-lockstep-guide.md`.
