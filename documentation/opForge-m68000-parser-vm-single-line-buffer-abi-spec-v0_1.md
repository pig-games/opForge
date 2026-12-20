# opForge Native AmigaOS 68020-Baseline Parser VM Single-Line Buffer ABI Spec v0.1

Current implementation note: boundary selection and resume state follow the
latest contract below. The Rust expression bridge builds ASTs; the existing full
native CLI service still supplies opaque slots for downstream parsing. Native
boundary smoke checks prove request/state behavior, not full expression AST parity.

## Summary

This specification defines the first native buffer ABI for the AmigaOS-native
`68020` baseline implementation of the opasm statement parser VM v1.

The native entry symbol is `prvmRun68000`. The symbol name follows the
existing tokenizer-native naming family while the first implementation target
remains `.cpu 68020`.

The scope is deliberately narrow: one newline-free source line, caller-owned
source/token/lexeme input buffers, caller-owned result/diagnostic/resume
buffers, and deterministic status returns that let host-side tests compare the
decoded native result against the Rust `parse_statement_line_with_model` path.
Generated macro calls use entry 2 with transient TKVM records. Packed file/data
services instead validate their own binary inputs through the service dispatcher.

## Problem

The Rust PRVM v1 implementation is now the behavioral authority for delegated
opasm statement parsing, but the native AmigaOS path cannot begin safely until
the memory and host-bridge contract is explicit.

Without this ABI, the first `prvmRun68000` assembly slice could choose ad hoc
record layouts for tokens, parser results, diagnostics, or expression sub-call
state. That would make host-side parity tests fragile and would blur the
required boundary between native opasm statement parsing and Rust/opcore-owned
expression parsing.

This specification provides the narrow native contract that must exist before
native parser assembly or native parser fixtures land.

## Goals

- [ ] Define the first single-line native `prvmRun68000` ABI for delegated
  opasm statement parsing.
- [ ] Reserve `prvmRun68000` for statement execution; document the experimental
  macro-only entry separately.
- [ ] Define `.cpu 68020` as the first native implementation baseline while
  keeping the `68000` symbol-name convention.
- [ ] Define a caller-owned request frame that references source, token, lexeme,
  parser-program, result, diagnostic, resume, expression-request, and
  expression-result buffers.
- [ ] Define deterministic return registers and status codes for success,
  diagnostics, invalid input, output overflow, newline rejection, entry-boundary
  violation, and expression pause/resume.
- [ ] Define the result/event, diagnostic, expression-request, expression-result,
  and resume-state records needed by host-side decoders.
- [ ] Keep expression parsing Rust/opcore-owned by defining only an explicit
  token-range pause/resume sub-call protocol.

## Non-Goals

- [ ] Do not define a native expression parser.
- [ ] Do not define native opcore line routing or whole-file parsing.
- [ ] Do not define macro expansion, module graph execution, symbol resolution,
  instruction selection, or instruction encoding.
- [ ] Do not define the final AmigaOS CLI/file I/O harness UX.
- [ ] Do not define a stable serialized form for every Rust `LineAst` or `Expr`
  variant.
- [ ] Do not require emulator execution as a default local or CI quality gate.

## Invariants / Constraints

The active worktree `AGENTS.md` workflow and execution rules remain binding for
any plan or implementation derived from this specification.

This ABI is for the first AmigaOS-native `68020` baseline only. Spec-derived
native PRVM interpreter code must target `.cpu 68020` unless a later
specification revises that baseline explicitly.

`prvmRun68000` is the only reserved native parser VM entry symbol for this
v0.1 statement contract. The experimental macro-only entry described below
uses the same request frame and register contract for entries 2, 3 and 4.

This ABI starts after opcore has classified the line and delegated it as
`ProcessingRequestKind::Processor { processor: "asm", kind: "statement" }`.
Native PRVM code must not classify raw opForge lines or decide opcore/opasm
ownership.

This ABI is single-line only. The source byte range in the request frame must
not contain `0x0A` or `0x0D`. Whole-file parsing, refillable streams, and
line-splitting remain out of scope.

The primary parser input is the caller-owned token record array plus the
source/lexeme buffers needed for spans, text, diagnostics, and report rendering.
Native PRVM must not re-tokenize raw source bytes.

All integer fields stored in memory use Motorola 68000 big-endian byte order.

Spans use the same one-based, half-open column convention as the portable Rust
tokenizer path: `col_start` is the first byte column and `col_end` is one past
the last byte column.

Token ranges are zero-based token indexes into the input token record array and
are half-open: `start_token` is inclusive and `end_token` is exclusive.

The native interpreter remains generic to parser VM bytecode and package data.
CPU-family statement semantics must live in package-provided PRVM bytecode and
data, not in native interpreter branches.

Expression parsing remains Rust/opcore-owned. Native PRVM may request an
expression parse only by returning the ABI-defined expression-request status and
record. It must never parse the expression locally.

## Behavioral Contract

### Call Shape

The first native call shape is:

- `A0`: pointer to a `PRVM_REQUEST_FRAME` record
- `D0`: size of the request frame in bytes

Return-register contract:

- `D0`: signed PRVM status code
- `D1`: result record count on success, expression slot index on expression
  request, or committed diagnostic count on diagnostic failure
- `D2`: status-specific cursor, token index, or source-byte offset as defined
  in the status table below
- `D3`: result buffer bytes committed on success, resume-state bytes committed
  on expression request, or diagnostic buffer bytes committed on diagnostic
  failure

Register preservation contract for `prvmRun68000` v0.1:

- caller-saved: `D0-D3`, `A0-A3`
- callee-preserved: `D4-D7`, `A4-A6`

The request frame carries all additional buffer addresses and capacities so the
ABI can grow without consuming more call registers.

### Request Frame

The native `PRVM_REQUEST_FRAME` occupies 106 bytes. Producers and executors
use the same compiled layout. A caller that places a four-byte-aligned owner
after the frame must round up the next address independently. Padding between
owners does not count toward the request size. Rust validates the parser
contract when reading a canonical package. BS40 identifies the prepared native
container.

| Offset | Size | Field | Meaning |
|---|---:|---|---|
| `0` | 4 | `magic` | ASCII `OPRP` (`0x4F505250`). |
| `4` | 2 | `frame_size` | Must be at least `106`. |
| `6` | 2 | `call_mode` | `0` start, `1` resume after expression result. |
| `8` | 2 | `entry_kind` | `1` delegated opasm statement; `2` macro descriptors; `4` raw call fragments. |
| `10` | 4 | `line_num` | Source line number for spans and diagnostics. |
| `14` | 4 | `source_ptr` | Pointer to source bytes; selected services own their input interpretation. |
| `18` | 4 | `source_len` | Source byte length. |
| `22` | 4 | `token_ptr` | Pointer to input token records. |
| `26` | 4 | `token_count` | Number of complete input token records. |
| `30` | 2 | `token_record_size` | Must be `20` for lexical input; unused by raw fragment entry 4. |
| `32` | 2 | `reserved0` | Must be `0`; ignored by readers. |
| `34` | 4 | `lexeme_ptr` | Pointer to token lexeme bytes. |
| `38` | 4 | `lexeme_len` | Valid lexeme byte length. |
| `42` | 4 | `program_ptr` | Pointer to parser VM bytecode. |
| `46` | 4 | `program_len` | Parser VM bytecode length in bytes. |
| `50` | 4 | `result_ptr` | Pointer to result/event output records. |
| `54` | 4 | `result_capacity` | Result buffer capacity in bytes. |
| `58` | 4 | `diagnostic_ptr` | Pointer to diagnostic records. |
| `62` | 4 | `diagnostic_capacity` | Diagnostic buffer capacity in bytes. |
| `66` | 4 | `resume_ptr` | Pointer to resume-state bytes. |
| `70` | 4 | `resume_capacity` | Resume-state buffer capacity in bytes. |
| `74` | 4 | `expr_request_ptr` | Pointer to one expression-request record. |
| `78` | 4 | `expr_request_size` | Must be at least `30`. |
| `82` | 4 | `expr_result_ptr` | Pointer to expression-result slot records. |
| `86` | 4 | `expr_result_count` | Number of expression-result slot records. |
| `90` | 4 | `step_budget` | Maximum native interpreter steps for this call. |
| `94` | 4 | `flags` | Must be `0` for v0.1. |
| `98` | 4 | `reserved1` | Must be `0`; ignored by readers. |
| `102` | 4 | `reserved2` | Must be `0`; ignored by readers. |

For statement entry 1, pointer fields may be `0` only when their matching length or capacity is `0`
and the field is not required for the requested operation. Required nonzero
pointers for `call_mode = 0` are `source_ptr`, `token_ptr` when `token_count >
0`, `program_ptr`, `result_ptr`, `diagnostic_ptr`, `resume_ptr`,
`expr_request_ptr`, and `expr_result_ptr` when `expr_result_count > 0`.

`entry_kind` values:

- `1`: delegated opasm statement request
- `2`: macro descriptor request, described below
- `4`: experimental raw call-fragment request, described below

These three values are accepted by `prvmRun68000`. Its statement interpreter
supports START and RESUME. Its other two entries delegate to
`opforge.vm.prvm.macro_runtime.run`, the START-only service dispatcher. Direct
callers of that dispatcher can also select file (5), data (6), metadata (7),
target bootstrap (8), declaration (9) and text (10). Each service owns its
program grammar, flag interpretation and result bounds. An unrecognized entry
returns ENTRY_BOUNDARY at the statement entry and INVALID_ARGUMENT at the
service dispatcher. At the statement interpreter, bad magic, a short declared
frame or an invalid call mode takes precedence over an unsupported entry.

The native [request validator](../native/motorola68000/amigaos/vm/prvm/request.asm)
checks the OPRP magic and the minimum declared size. The eight START-only services
also use it to check the supplied byte count, expected entry kind and call mode.
Both dispatchers reject a negative supplied byte count. Direct services compare
it as unsigned. Entries 4 through 10 reject odd frame addresses. Entry 2 has no alignment check of its own. Payload validation, including flags and
program errors, stays with the selected entry.

The file, data, metadata, declaration and text services each choose where to
charge a step. Their [shared tick routine](../native/motorola68000/amigaos/vm/prvm/packed_tick.i)
decrements a positive budget once. At zero it returns BUDGET_EXCEEDED (12)
and preserves the service’s current error offset in D2.

File, data, metadata and declaration each stage a single result. They
[check the destination and final budget](../native/motorola68000/amigaos/vm/prvm/packed_record_check.i)
before filling their own fields, then [publish the complete record](../native/motorola68000/amigaos/vm/prvm/packed_publish.i)
in one step. Text sizes its header and operand records together and publishes
them separately. All five use the same [status and register exits](../native/motorola68000/amigaos/vm/prvm/packed_finish.i).

Entry 8 has an existing wire discrepancy. The native CLI writes the token
stride as a single big-endian longword at offset 30, and the target-bootstrap
service reads it the same way. It accepts `00 00 00 14` there. The documented
word stride and zero padding (`00 14 00 00`) return INVALID_ARGUMENT for
this entry. This field is outside the shared header check.

`opforge.vm.prvm.abi` defines the shared frame, statuses and results.
`opforge.vm.prvm.runtime` owns the statement resume state. Macro entries
require source/program/result pointers and do not require statement diagnostics,
resume or expression slots. Entry 3 additionally requires zero token pointer/count.

`call_mode` values:

- `0`: start a new PRVM parse from token cursor `0`
- `1`: resume from the state saved in `resume_ptr` after the host has filled
  the requested expression-result slot

All other values are invalid runtime contract input.

### Status Codes

The v0.1 PRVM status codes and return-register meanings are:

| Code | Name | Meaning | `D1` | `D2` | `D3` |
|---:|---|---|---|---|---|
| `0` | `PRVM_STATUS_OK` | A final parser result was emitted. | Result record count. | Final token cursor. | Result bytes committed. |
| `1` | `PRVM_STATUS_EXPR_REQUEST` | Native paused and requests Rust/opcore expression parsing. | Requested expression slot index. | Current token cursor. | Resume-state bytes committed. |
| `2` | `PRVM_STATUS_NEWLINE_UNSUPPORTED` | Text input contains `0x0A` or `0x0D` (entries 1 and 2). | `0`. | Source-byte offset of first newline. | `0`. |
| `3` | `PRVM_STATUS_ENTRY_BOUNDARY` | `entry_kind` is not a supported entry. | `0`. | `0`. | `0`. |
| `4` | `PRVM_STATUS_INVALID_ARGUMENT` | Request frame, pointer, capacity, or mode is invalid. | `0`. | `0`. | `0`. |
| `5` | `PRVM_STATUS_INVALID_TOKEN` | Token record or lexeme reference is malformed. | `0`. | Offending token index, or `0` if unavailable. | `0`. |
| `6` | `PRVM_STATUS_INVALID_PROGRAM` | Invalid parser bytecode. | `0`. | Current token cursor, or `0` before execution. | `0`. |
| `7` | `PRVM_STATUS_OUTPUT_OVERFLOW` | Result, diagnostic, expression-request, or resume capacity was exceeded. | Fully committed record count for the buffer being written, or `0` for expression-request/resume overflow. | Current token cursor. | Fully committed bytes for the buffer being written, or `0` for expression-request/resume overflow. |
| `8` | `PRVM_STATUS_DIAGNOSTIC` | Parser failed with one or more committed diagnostics. | Diagnostic record count. | Current token cursor. | Diagnostic bytes committed. |
| `9` | `PRVM_STATUS_UNSUPPORTED_OPCODE` | Bytecode uses an opcode outside the implemented native slice. | `0`. | Current token cursor. | `0`. |
| `10` | `PRVM_STATUS_INVALID_RESUME` | Resume state is absent, malformed, or for a different request. | `0`. | Resume cursor if recoverable, otherwise `0`. | `0`. |
| `11` | `PRVM_STATUS_EXPR_RESULT_INVALID` | Requested expression slot is missing or invalid on resume. | Requested expression slot index if recoverable, otherwise `0`. | Resume cursor if recoverable, otherwise `0`. | `0`. |
| `12` | `PRVM_STATUS_BUDGET_EXCEEDED` | Step, stack, or checkpoint budget was exceeded. | `0`. | Current token cursor. | `0`. |

On success, `D1` is the number of committed result records and `D3` is the
number of result-buffer bytes committed.

On `PRVM_STATUS_EXPR_REQUEST`, `D1` is the requested expression slot index,
`D2` is the current token cursor, and `D3` is the number of resume-state bytes
committed.

On diagnostic failure, `D1` is the number of committed diagnostic records and
`D3` is the number of diagnostic-buffer bytes committed.

On all failures, native PRVM must leave only fully committed records readable.
Partially written result, diagnostic, expression-request, or resume records are
not valid output.

For hard failures with `D1 == 0` and `D3 == 0`, host decoders must ignore
result, diagnostic, expression-request, and resume buffers unless the status
description above explicitly says committed records are readable.

### Token Input Records

The PRVM input token record format is the tokenizer ABI's 20-byte token record.
The request frame `token_record_size` must be `20` for v0.1.

| Offset | Size | Field | Meaning |
|---|---:|---|---|
| `0` | 2 | `kind_code` | Token kind code from the tokenizer ABI table. |
| `2` | 2 | `reserved` | Must be `0`; ignored by readers. |
| `4` | 4 | `col_start` | One-based start column. |
| `8` | 4 | `col_end` | One-based exclusive end column. |
| `12` | 4 | `lexeme_offset` | Zero-based byte offset into `lexeme_ptr`. |
| `16` | 4 | `lexeme_len` | Lexeme byte length. |

Native PRVM must validate that every token lexeme range is within
`lexeme_ptr[0..lexeme_len)` before it reads token text.

Token `kind_code` values are inherited from
`documentation/opForge-m68000-tokenizer-vm-single-line-buffer-abi-spec-v0_1.md`.
Codes outside that table are invalid for this parser ABI.

### Result/Event Records

The result buffer is an array of 32-byte `PRVM_RESULT_RECORD_V1` records. The
host decoder reads only the first `D1` records on success.

| Offset | Size | Field | Meaning |
|---|---:|---|---|
| `0` | 2 | `record_kind` | Result record kind. |
| `2` | 2 | `flags` | Must be `0` in v0.1 unless specified by kind. |
| `4` | 4 | `span_line` | Source line number for this record. |
| `8` | 4 | `col_start` | One-based start column, or `0` when not applicable. |
| `12` | 4 | `col_end` | One-based exclusive end column, or `0` when not applicable. |
| `16` | 4 | `arg0` | Kind-specific value. |
| `20` | 4 | `arg1` | Kind-specific value. |
| `24` | 4 | `arg2` | Kind-specific value. |
| `28` | 4 | `arg3` | Kind-specific value. |

Result `record_kind` values:

| Code | Name | Meaning |
|---:|---|---|
| `1` | `BEGIN_STATEMENT` | Begin a decoded `LineAst::Statement`. |
| `2` | `LABEL_TEXT` | Optional leading label text. |
| `3` | `MNEMONIC_TEXT` | Statement mnemonic text. |
| `4` | `OPERAND_EXPR_SLOT` | Operand expression reference by expression slot. |
| `5` | `FINISH_LINE` | Finalize the decoded statement result. |
| `6` | `DIRECTIVE_TEXT` | Shared directive name; `arg0/arg1` select its lexeme. |
| `7` | `OPERAND_TEXT` | Bounded source span and token range for a requested operand, including empty ranges. |

For `LABEL_TEXT` and `MNEMONIC_TEXT`, `arg0` is `lexeme_offset` and `arg1` is
`lexeme_len` into the request lexeme buffer.

For `OPERAND_EXPR_SLOT`, `arg0` is `operand_index`, `arg1` is
`expr_slot_index`, `arg2` is the inclusive operand `start_token`, and `arg3` is
the exclusive operand `end_token`.

The v0.1 final successful statement event sequence is:

1. `BEGIN_STATEMENT`
2. optional `LABEL_TEXT`
3. exactly one `MNEMONIC_TEXT`
4. zero or more `OPERAND_EXPR_SLOT` records in operand order
5. `FINISH_LINE`

Host decoders must reject out-of-order or duplicate structural records as a
malformed native result rather than guessing a Rust AST.

### Diagnostic Records

The diagnostic buffer is an array of 32-byte `PRVM_DIAGNOSTIC_RECORD_V1`
records. The host decoder reads only the first `D1` records when status is
`PRVM_STATUS_DIAGNOSTIC`.

| Offset | Size | Field | Meaning |
|---|---:|---|---|
| `0` | 2 | `diag_code` | Stable diagnostic code from the table below. |
| `2` | 2 | `flags` | Must be `0` in v0.1. |
| `4` | 4 | `span_line` | Diagnostic line number. |
| `8` | 4 | `col_start` | One-based start column. |
| `12` | 4 | `col_end` | One-based exclusive end column. |
| `16` | 4 | `token_index` | Token index associated with the diagnostic, or `0xFFFFFFFF`. |
| `20` | 4 | `message_offset` | Lexeme-buffer offset for optional message text, or `0xFFFFFFFF`. |
| `24` | 4 | `message_len` | Message byte length, or `0`. |
| `28` | 4 | `reserved` | Must be `0`; ignored by readers. |

Diagnostic codes:

| Code | Meaning |
|---:|---|
| `1` | missing mnemonic |
| `2` | malformed operand separator |
| `3` | unexpected trailing token |
| `4` | parser ended without result |
| `5` | reserved diagnostic number |
| `6` | parser checkpoint depth exceeded |
| `7` | forbidden cross-contract opcode |
| `8` | misrouted opcore directive |
| `9` | invalid parser opcode or operand |
| `10` | unsupported native parser opcode in the current slice |

The diagnostic code table is intentionally compact. The host may map these
codes onto Rust-side diagnostic strings for parity reporting, but the native ABI
must preserve span fields and any message text it emits.

### Expression Pause/Resume Protocol

Native PRVM requests Rust/opcore expression parsing by writing exactly one
30-byte `PRVM_EXPR_REQUEST` record and returning
`PRVM_STATUS_EXPR_REQUEST`.

| Offset | Size | Field | Meaning |
|---|---:|---|---|
| `0` | 2 | `range_mode` | `0` explicit static range; `1` scanned dynamic boundary. Other values are invalid. |
| `2` | 4 | `operand_index` | Zero-based range ordinal within the active scan. |
| `6` | 4 | `expr_slot_index` | Expression-result slot the host must fill. |
| `10` | 4 | `start_token` | Inclusive token index for Rust/opcore expression parsing. |
| `14` | 4 | `end_token` | Exclusive token index for Rust/opcore expression parsing. |
| `18` | 4 | `boundary_line` | Boundary span line used when range is empty. |
| `22` | 4 | `boundary_col_start` | Boundary start column. |
| `26` | 4 | `boundary_col_end` | Boundary exclusive end column. |

The host bridge must parse exactly `tokens[start_token..end_token]` through the
existing Rust/opcore expression parser. It must not widen the range to the rest
of the line or reclassify the line. A dynamic first empty boundary supplies numeric
zero; static or later dynamic empty ranges supply an expression error. The
`operand_index` is the ordinal within this scan, independent of the result-slot
index and any operands already accumulated by the builder.

Expression-result slots are 32-byte `PRVM_EXPR_RESULT_SLOT_V1` records in the
buffer referenced by `expr_result_ptr`.

| Offset | Size | Field | Meaning |
|---|---:|---|---|
| `0` | 2 | `slot_state` | `0` empty, `1` ready expression, `2` ready expression error. |
| `2` | 2 | `flags` | Must be `0` in v0.1. |
| `4` | 4 | `expr_slot_index` | Slot index; must match the requested slot. |
| `8` | 4 | `span_line` | Expression or expression-error span line. |
| `12` | 4 | `col_start` | One-based start column. |
| `16` | 4 | `col_end` | One-based exclusive end column. |
| `20` | 4 | `host_expr_handle` | Host-owned opaque handle/index for decoded Rust `Expr`. |
| `24` | 4 | `reserved0` | Must be `0xFFFFFFFF` in v0.1. |
| `28` | 4 | `reserved1` | Must be `0` in v0.1. |

The native interpreter treats `host_expr_handle` as opaque. Its only native
responsibility is to verify that the requested slot is ready on resume and to
emit `OPERAND_EXPR_SLOT` records that preserve operand order and slot indexes.
The host decoder replaces those slot references with the Rust `Expr` values it
already owns.

For both `slot_state = 1` and `slot_state = 2`, `host_expr_handle` is the sole
authoritative expression payload. For `slot_state = 2`, the handle identifies a
host-owned Rust `Expr::Error` or equivalent normalized expression-error object;
the native ABI does not serialize expression-error message text in v0.1.

`PRVM_STATUS_EXPR_REQUEST` requires native PRVM to commit enough resume state to
continue deterministically after the host fills the expression-result slot.
Resume state is native-owned opaque bytes. The current record occupies 466 bytes. Its first 14 bytes identify the continuation:

| Offset | Size | Field | Meaning |
|---|---:|---|---|
| `0` | 4 | `magic` | ASCII `PRRS` (`0x50525253`). |
| `4` | 2 | `record_size` | Must be `466`; the caller capacity must be at least this size. |
| `6` | 4 | `continuation_id` | Native continuation identifier. |
| `10` | 4 | `requested_expr_slot` | Slot index requested before pause. |

The remaining prefix stores the program continuation as an offset, cursor,
result count, operand count and pending token range. A 428-byte native state
snapshot follows at offset 38. It retains loaded-token/label metadata, completion
and predicate state, cumulative step count, scan origin/end/next/ordinal and all
four bounded parser checkpoints. It contains offsets and values, not pointers.
Callers allocate using the runtime
`PRVM_RESUME_STATE_SIZE` symbol rather than duplicating its numeric value.

`0x41` selects comma boundaries with independent signed parentheses/bracket/brace
depths. Dynamic `0x50` consumes that scan without advancing the token cursor;
without a scan it emits no operands. Scan state survives cursor changes,
`BeginStatement`, checkpoint rollback and expression suspension. Repeated dynamic
parsing starts at the scan origin again. A ready expression error is emitted and
stops further operands for that invocation. The expression host owns parsing;
these routines only select binary token ranges.

The host must pass the same request frame back with `call_mode = 1`, the same
source/token/lexeme/program buffers, the same resume buffer contents, and the
requested expression-result slot set to ready.

## Boundary Cases

Unsupported newline input:

- If any source byte is `0x0A` or `0x0D`, `prvmRun68000` must return
  `PRVM_STATUS_NEWLINE_UNSUPPORTED` before committing result or diagnostic
  records.

Non-delegated entry request:

- If `entry_kind` is not `1`, `2` or `4`, `prvmRun68000` must return
  `PRVM_STATUS_ENTRY_BOUNDARY` and must not execute parser bytecode.

Invalid request frame:

- Invalid magic, undersized frame, impossible pointer
  and capacity combinations, unsupported `call_mode`, or unsupported flags
  must return `PRVM_STATUS_INVALID_ARGUMENT`.

Malformed token records:

- Invalid token kind codes, decreasing spans, or lexeme ranges outside the
  lexeme buffer must return `PRVM_STATUS_INVALID_TOKEN` before token text is
  consumed.

Output overflow:

- If the next complete result, diagnostic, expression-request, or resume record
  cannot fit, native PRVM must return `PRVM_STATUS_OUTPUT_OVERFLOW` and expose
  only earlier fully committed records.

Expression request with empty range:

- Empty operand ranges follow the explicit request mode and operand ordinal:
  dynamic ordinal zero yields numeric zero; static or later dynamic ranges yield
  an expression error. Each request carries a bounded half-open token range and
  boundary span. An empty scan produces no requests.

Expression result missing on resume:

- If `call_mode = 1` but the requested expression slot is not ready, has a
  mismatched slot index, or has nonconforming reserved fields, native PRVM must
  return `PRVM_STATUS_EXPR_RESULT_INVALID`.

Invalid resume state:

- Missing `PRRS` magic, incorrect record size, mismatched continuation, or
  state that does not match the current request must return
  `PRVM_STATUS_INVALID_RESUME`.

Unsupported native opcode during early implementation slices:

- Until native opcode coverage reaches the full Rust PRVM v1 authority corpus,
  unsupported but otherwise valid parser opcodes must return
  `PRVM_STATUS_UNSUPPORTED_OPCODE` rather than silently diverging.

## Acceptance Criteria

- [ ] The statement ABI reserves `prvmRun68000`; macro-only clients can use the
  experimental thin entry under the same frame/register contract.
- [ ] The ABI states `.cpu 68020` as the first native implementation baseline.
- [ ] The call contract uses a caller-owned request frame and deterministic
  return registers.
- [ ] The request frame references source, token, lexeme, parser-program,
  result, diagnostic, resume, expression-request, and expression-result buffers.
- [ ] Token input records are compatible with the tokenizer single-line buffer
  ABI.
- [ ] Result/event records are sufficient to decode a `LineAst::Statement` with
  optional label, mnemonic, ordered operand expression slots, spans, and an
  explicit finish event.
- [ ] Diagnostic records carry stable codes and token-derived spans.
- [ ] Expression sub-calls use explicit half-open token ranges and named
  expression-result slots.
- [ ] Newline-containing source and non-delegated entry requests are explicit
  failure cases.
- [ ] The spec does not authorize native expression parsing, native opcore
  routing, native instruction encoding, or a full assembler pass.

## Validation Expectations

This specification must pass:


Choose implementation validation according to the current repository workflow
and the affected behavior; the focused ABI cases below remain useful.

The first host-side ABI tests derived from this spec should decode:

- one success result with label, mnemonic, and operand expression slot records,
- one diagnostic result with span and diagnostic code,
- one expression request with bounded operand token range and resume state,
- one expression-result resume path,
- newline rejection,
- entry-boundary rejection.

## Open Questions

No open questions block v0.1. Later work items may revise this specification if
host-side decode tests prove that additional result record kinds or expression
slot metadata are required for Rust PRVM v1 parity.

## Experimental macro descriptor entry

Compact clients can call `opforge.vm.prvm.macro_runtime.run` directly with A0/D0
and the register contract above. It validates the request pointer and available
frame size, then dispatches entries 2 through 10 to their executors. The general
`prvmRun68000` entry delegates entries 2 through 4 to the same wrapper. One optional
VM profiling invocation surrounds each macro service call. The thin entry has no statement interpreter or resume
storage; it changes linkage, not the frame ABI or macro bytecode contract.

Entry 2 requires `call_mode = 0`.
The required inputs are immutable original source bytes, ordered initial lexical
records and a package-selected descriptor program. Token columns remain one-based
byte offsets; the service consumes their spans, not decoded string lexemes.
Resume, expression and diagnostic buffers are unused. The output capacity is in
bytes; at most 64 complete records are produced. The entry has bounded call-stack
staging, validates the complete program and publishes atomically. Failure leaves
the caller's result bytes unchanged and returns zero count/committed bytes.

On success D1 is the descriptor count, D2 is zero and D3 is count times 32.
On failure D0 identifies invalid input/grammar (4), lexical span (5), program (6),
capacity (7) or work budget (12). D2 identifies the failing source or program byte
offset where available, and is zero for a work-budget failure. These are the macro
entry's status-specific meanings; statement entry return meanings above persist.

| Opcode | Operands | Effect |
|---|---|---|
| `0x80` | mode, flags | Select call (1) or header (2) envelope. Flags enable labels (1), outer parentheses (2), leading comma (4, call only), unquoted semicolon comments (8). |
| `0x81` | depth policy, separator | Split arguments using saturating delimiter depths (policy 1) and comma (44). |
| `0x82` | default policy | Select typed/name formals and first raw equals defaults (policy 1). Header only. |
| `0x83` | none | Mark the complete descriptor set for publication. |
| `0x00` | none | End and publish; no trailing bytes allowed. |

The normal call/header programs select flags 15/11. Unknown policies and invalid
operation ordering fail. Work budget counts opcodes, traversed source regions and
record construction; it is an abstract bound, not elapsed time.

The macro event layout is distinct from statement events despite the same size:

| Offset | Size | Field |
|---|---:|---|
| 0 | 2 | Kind: line 8, argument 9, formal 10, default 11. |
| 2 | 2 | Line role: call 1, macro 2, segment 3; zero for children. |
| 4 | 4 | Inclusive token index. |
| 8 | 4 | Exclusive token index. |
| 12 | 4 | Inclusive original source-byte offset. |
| 16 | 4 | Exclusive original source-byte offset. |
| 20 | 4 | Auxiliary 0. |
| 24 | 4 | Auxiliary 1. |
| 28 | 4 | Auxiliary 2. |

Absent indices use `0xffffffff`. A line's token range selects its name, source
range preserves the supplied full list, and auxiliaries select first child,
supplied child count and optional label token. Argument/default records select
both executable tokens and spelling. A formal selects its name; auxiliary 0
selects an optional type token, auxiliary 1 an optional default descriptor, and
auxiliary 2 is reserved. Defaults follow the contiguous formal region. An empty
default has an explicit empty span; it differs from an absent default.

Hosts bind identities and copy VM-selected spelling fragments; they must not
resplit commas, scan equals, trim whitespace or decode original spelling again.
This service is connected to physical and generated compact macro plans. The
[frontend contract](plans/compact-frontend-vm-boundary.md) describes retained
consumers and proof limits.


## Generated macro-call integration

Generated arguments are tokenized once with a transient `.x ` grammar prefix.
The ordinary entry-2 call program, including outer-parenthesis and leading-comma
policy, selects the argument and spelling spans. Those same lexical records feed
operand packing. The adapter retains the writer's complete token-to-packed map,
including the terminal boundary and shared starts for composite recipes, and
translates descriptor ordinals into packed offsets through ordinary plan creation.

The synthetic head supplies grammar shape only; the actual bound numeric head
and optional label remain in the execution record. Selected spelling is copied
into the plan arena; fragment recipes preserve declaration context. Request
pointers and temporary spelling do not enter serialized plans. Entry 3 and its
packed inventory program, separate spelling lexer and ordinal merger are removed.
Unrecognized-entry rejection applies to 3; no compatibility executor remains.

## Experimental generated-call fragment entry

Entry 4 uses the same 106-byte frame with start
mode, zero flags and no lexical tokens. Source is the selected raw call-list
spelling, at most 253 bytes. This service recognizes fragments; it does not bind
formal names, expand values, decode strings or scan inserted text.

The package program is `86 policy positional-marker named-marker first-digit
last-digit open-brace close-brace 83 00`. Policy 1 selects ASCII alphanumeric and
underscore names, preserving the compact path's current bounded spelling policy.
Four distinct ASCII punctuation operands select markers/braces; digit bounds lie
within `1`–`9`. Operands affect recognition, including alternate-marker programs.
Unknown policy, invalid operands, order, extent or trailing bytes return status 6.
This is not a claim of complete Rust named-marker or string-substitution parity.

The 32-byte records have zero flags and token fields, contiguous source spans,
and these kinds:

| Kind | Meaning | Auxiliary fields |
|---|---|---|
| 13 | Literal bytes | Zero |
| 14 | Positional value | Aux0: zero-based selected index |
| 15 | Named value | Aux0/Aux1: selected name start/end |
| 16 | Supplied list | Zero |

The host binds names against header formal spans. An unresolved name retains its
original marker spelling. Records use byte offsets, including UTF-8 literal spans.
The service stages at most 64 records and publishes atomically after validation;
empty source succeeds with zero records. Return meanings follow the other macro
entries. Capacity/work-budget errors use the failing fragment/inspection offset;
invalid frame or program returns offset zero. The budget charges ten program
bytes, each outer source inspection, each name byte and each emitted record.
