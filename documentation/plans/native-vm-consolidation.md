# Current VM contracts

Status, 9 November 2026: the remaining contract migration is implemented and
qualified. Focused Rust/native controls and full cold/warm 8 MiB comparisons pass;
timing and allocation runs are separate.
PRVM and ValueVM were consolidated earlier. There is one current v1 per VM,
with no legacy executor. Container revisions are separate from VM contracts.

## Program kind and current capabilities

SEMV/CSEM describes several executors. Kind selects an executor; it is not a
revision selector. Each executor has its own current v1 contract:

| Semantic kind | Wire kind | Capabilities |
| --- | ---: | --- |
| Fixed emission | 1 | Fixed bytes and operand emission |
| Scalar encoding | 2 | Literals, checked and truncating scalars, bit fields, input bit fields and integer-to-IEEE conversion |
| Structured encoding | 3 | Current portable operand-record operations |
| Fixup | 4 | Ordinary and transformed projections, deferred values and relocation identities |
| Branch | 5 | Current candidate, width, interval and displacement operations |

`SemanticProgramDescriptor` and runtime maps retain kind and bytes. The canonical
package codec writes kind plus revision 1, validates both on decoding, and drops
the revision. Runtime dispatch rejects the wrong kind even when two kinds happen
to accept the same byte sequence. OPCP container revision **2** rejects the old
kindless layout; there is no OPCP revision-1 reader.

OPRD v1 includes all twelve existing constructors: register, scalar, immediate,
indirect, updated indirect, tuple, nested address, register pair, register range,
register list, field and composite. Its v2/v3 constants and feature gates are gone.
ValueVM, PRVM, TKVM, EXVM, ExprVM, selector, state and table execution retain their
single current capabilities. User metadata named `version` is unrelated and stays.

Rust scalar encoding retains IEEE conversion. The native executor's existing
IEEE gap remains an explicit operation-based admission barrier for ordinary and
sequence recipes; kind alone cannot certify native support. This migration does
not claim new CPU-family parity.

## Scalar encoding operations

EncodingVM v1 includes `TRUNCATED_SCALAR` (`0x06`), represented by
`EncodingStep::TruncatedScalar`. Its four-byte instruction is opcode, input index,
width and endian tag. Scalar encoding units support widths of 1 through 4 bytes.
Endian 0 selects big-endian output and 1 selects little-endian output. The
truncating operation emits the low `8 * width` bits of the selected scalar without a
range constraint. For example, width 2 emits `ff ff` for -1 and `00 00` for 65536.
The package selects this policy explicitly; existing `SCALAR` (`0x02`) retains
its minimum/maximum checks.

The program decoder checks complete headers, valid width/endian tags, final END
and absence of trailing bytes. Execution checks the input index and reuses the
shared output writer. Native emission checks the caller's output capacity before
writing each unit. Rust retains i64 inputs; native uses its existing signed
32-bit scalar transport. This operation does not expand native input transport,
alter the container layout, or introduce another VM revision.

EncodingVM v1 also includes `INTEGER_TO_IEEE754` (`0x05`), represented by
`EncodingStep::IntegerToIeee754`. Its instruction uses the same opcode,
input index, width and endian layout. Width 4 emits binary32 with
round-to-nearest, ties-to-even. Width 8 emits binary64. Native converts the
existing signed 32-bit input using integer arithmetic, and each binary64
result represents that input exactly. Rust also accepts its wider signed
64-bit inputs. The native writer checks capacity for the entire result
before emitting either word of a binary64 value.

## Branch candidate encoding

BranchVM v1 stores an optional opcode override in bit 7 of the candidate's
suffix-length byte. When set, one literal opcode follows before the suffix.
The low seven bits give the suffix length, bounded to eight bytes. The
override replaces the common first byte without changing instruction size.
Position proof retains the common input opcode and the chosen candidate so
forced replay applies the same override.

Bit 7 of the program's bounded candidate-count byte enables a sizing target
estimate for an automatic request. Sizing uses the ordinary candidate order
and falls back to the configured unresolved candidate when the estimate
fits none. Provisional geometry requests the existing bounded scalar replay.
Final emission and live source acquisition require resolved geometry.

## Fixup operations and field coverage

Fixup v1 has two operations in one decoder and executor:

- `PROJECT` uses `transform: None` and retains ordinary cancellation eligibility.
- `PROJECT_TRANSFORMED` uses `Some(transform)`, including `Some(Identity)`, and
  retains the transformed operation's conservative native proof policy.

Plain fields keep their previous wire length. No projected-builder alias,
`for_version` wrapper or revision-selected transform path remains. Native input
transport stays signed 32-bit; Rust retains its existing 64-bit values. Opaque
source/section identity and emitted field width remain independent.

Every emitted field needs its own relocation or position-independence coverage.
A symbolic value emitted without either cannot borrow a sibling relative field's
proof, even when both fields use the same input index. Rust reports such value
fields in `unrepresented_absolute_inputs`; consumers still distinguish constants.
Native records an unrepresented known target as **3**. Its cancellation states
are absent (0), sole eligible proof (1), multiple same-target proofs (2), and
unproven coverage (3). Different targets also produce state 3; later fields and
sequence stages cannot erase it. Instruction Hunk coverage accepts states 1 and 2
only for the sole source section, without absolute relocation records. Module
replay and exact-field recipes still require state 1.
Ordinary branches and valid relative-plus-constant VM output retain their behavior.
The module owner's narrower sole-field proof remains distinct from instruction
Hunk coverage.

The shared accounting repair is covered through Rust selector-to-Hunk tests,
native VM tests in both orders and across successive executions, and full native
CLI Hunk controls. The CLI controls cover plain and transformed relative fields,
plus signed constant inputs in both field orders; negatives use an unrepresented symbolic
absolute value and identify the instruction's source line. The canonical sequence
builder now admits Constant fixup inputs. The native adapter shares ordinary
encoding's literal decoder and emits resolved, identity-free numeric records,
independently of an earlier unresolved symbolic input. Value-program-wrapped
literals remain outside the shared selector contract. No wire layout changes.

## Native compiled package boundary

**BS43** carries no VM revisions. Its program record is 10 bytes:

| Field | Offset | Bytes |
| --- | ---: | ---: |
| Kind | 0 | 2 |
| Package-relative program offset | 2 | 4 |
| Program byte length | 6 | 4 |

Semantic kinds use 1–5 above; native table and value programs use 6 and 7. Native
calls select by kind and pass bounded byte spans, with no revision argument,
stack word or comparison. The tokenizer header is also 10 bytes: start state,
state count and case policy (u16 each), then step budget (u32). State offsets and
program bytes follow. Both package validation and frontend configuration consume
that layout; neither interprets the start state as a revision.

Keep container identity, unknown-kind rejection, stage/kind compatibility,
alignment, overflow, spans, state bounds and opcode validation. All positions in
the package are offsets, not process pointers. Regenerate canonical and native
packages together; old OPCP/BS40 containers are deliberately rejected before 1.0.

## Qualification and reference

The package-owned operand-source form descriptor, its PRVM v1 plan and the
BS43 native header fields are specified in the maintained
[operand source-form contract](../architecture/operand-source-forms.md). That
contract documents the wire and ownership boundaries; it does not qualify the
native implementation.

The frozen reference is the qualified pre-migration executable/package set from
`7079eedc`, preserved outside build cache. The comparison uses identical complete
candidate source on both engines, separate allocation and uninstrumented timing
runs, and the installed-Workbench/plain-backdrop **8 MiB** profile with a 64 KiB
stack. A successful reference comparison is not a claim that the old executable
reproduces itself from the changed source.

Current evidence is under `/private/tmp/opforge-vm-contracts-04fd8rqn`.
The [runtime/memory status](native-performance-diagnosis.md) owns final numbers;
[structural status](native-structural-evolution.md) owns net source accounting.
A timeout, partial artifact or unrelated early rejection is not qualification.
