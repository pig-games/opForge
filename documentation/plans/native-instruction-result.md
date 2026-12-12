# Complete instruction-result handoff

Implemented and qualified on 10 November 2026. Frozen reference: `cf13e33f`
(production source unchanged from `05e6ba56`). Native production source falls
**115,547→115,390 physical lines: 157 removed**. Release output falls
**329,208→328,176 B**. This changes result ownership and transport, without
changing language, package programs or stored object layouts.

## Decision and ownership

Publish one borrowed result from `assembler.layout.encoding.encode`. Its numeric
VM facts occupy their actual execution storage; they are not copied into a
second selected-output structure. Include the existing instruction byte buffer,
fixup arrays, branch recipe identity and conservative source-reference summary.

Keep source analysis in `assembly.statement` at its present point: only when
`Context.Relocatable && Context.Pass == 2`, before failure stage 12, including
unselected Hunk sections. It does not become eager numeric evaluation. Shared
DATA analysis, typed-expression routing and the private exact-pair exception stay
unchanged. There is no new ExprVM mode, per-operand cache or analyzer replacement.

Ownership remains explicit:

- The encoding VM owns executed numeric proof fields and their accumulation.
- The encoder owns candidate selection, cumulative failed-candidate geometry,
  the selected byte buffer, fixup arrays and branch program/source identity.
- Assembly owns selected-output admission, section-relative normalization,
  relocation callbacks and emission.
- Private module layout owns fragment/owner eligibility and its durable pending
  recipes. It consumes the result synchronously and retains no result pointer.

There is no classified copy, storage reinterpretation phase, generic result
framework, new owner module or production selection switch.

## One result, from selection through emission

```text
assembly: existing bounded source analysis
    |
    | status + saturated source-reference count
    v
encoding: select candidate / execute package stages
    | VM writes its numeric result in place
    v
borrowed selected Result
    |
    +--> assembly: Hunk admission and fixup normalization
    |        bytes and corresponding addends change together
    |        AddReloc callback for each normalized fixup
    |
    +--> optional Instruction callback: private fragment/recipe capture
    |        accepted numeric facts copied into owned PendingRow
    |
    +--> immediate byte emission
             next encoding attempt invalidates the borrow
```

`encode` returns `D0=status`, `A0=result` on success. Existing `A1=bytes` and
`D1=used` remain convenient register results; they are not another stored
representation or an alternate execution path. Failure returns `A0=0`, alongside
the existing null/zero byte result. Other preservation and CCR guarantees remain.

The retained mutation entry takes `A0=the current Result`, `D0=unsigned fixup
index`, `D1=normalized addend`, `A2=package Context`, and returns `D0/CCR=status`.
It preserves the other registers as the current operation does. Reject a foreign
result address and an out-of-range full-width index before scaling or writing;
retain the existing field-width, output-bound and byte-order checks. This is one
owner operation, not a generic result mutator. Successful result inspection is
direct bounded reading, with no replacement getter layer.

The mandatory new input is `D2`: source status in its low word and count in its
high word. Capture it immediately after saving registers, before `splitOperands`
or another scratch user. Initialize it at all eight direct call sites:
one production assembly call and seven probe calls. The encoder preserves D2 as
before, now returning the caller's packed input value in that preserved register.

`NOT_REQUESTED=3` distinguishes the existing scan-skipped cases and standalone
encoder-only probes from a proved-clear source. It carries count zero. Source
`BAD` still rejects at the existing assembly boundary before encoding. A selected
final-pass Hunk consumer must reject missing/unknown proof status; it must not
interpret `NOT_REQUESTED` as absolute. Counts remain saturated at two.

The result is **normalizable**, not immutable throughout its lifetime.
`patchOutputFixup` still changes both the selected bytes and their retained
addend. After normalization, the instruction callback borrows stable metadata
until it returns. No generation counter, result history, extra frame pointer or
heap allocation is introduced. The existing non-reentrant encoder contract stays.

## Concrete layout

The named **52-byte VM Result suffix** is inside the encoding VM Context. Its fields are the current four word fields (fixup count, dependence,
proof count/target), position-fixup count/identity, 24-byte relative-field evidence
and branch candidate/opcode/value/original-request fields. They keep their exact
current meanings. The VM request prefix contains 62 existing bytes plus two bytes
of explicit alignment, making `Context.Result=64` and `ContextBytes=116`.

Place the assembler's result directly after that request prefix. The first
52 bytes are the same physical VM suffix. This is ordinary adjacent storage,
not a copy or an overlay that changes interpretation after execution.

| Public Result field | Offset | Bytes |
| --- | ---: | ---: |
| VM numeric Result | 0 | 52 |
| Used byte count | 52 | 4 |
| Exact branch recipe source identity | 56 | 4 |
| Fixup offsets | 60 | 64 |
| Fixup addends | 124 | 64 |
| Fixup widths | 188 | 32 |
| Fixup target sections | 220 | 32 |
| Fixup source identities | 252 | 64 |
| Branch recipe program | 316 | 2 |
| Cumulative geometry state | 318 | 2 |
| Original source-reference status | 320 | 2 |
| Original source-reference count | 322 | 2 |
| Selected instruction payload | 324 | 4,096 |
| **Complete Result** | | **4,420** |

The five existing parallel fixup arrays retain their 16-slot capacity. No
array-of-rows conversion is needed. The payload is the existing fixed `Output`
buffer moved into the owned result extent: it is never retargeted. A second
output pointer is unnecessary. Request pointers still refer to this payload and
these arrays while the VM executes. The independent replay context continues
to accept an external destination.

The VM request prefix stays private. Adjacent Execution/Selected/Output BSS
labels make request/result adjacency structural; constant assertions check field
extents. Genuine labels retain relocatable identities for private module sealing;
address-valued assignment aliases would force a general-path fallback.
Define fields once at their owner and use named offsets in VM, assembler and
probes. This is an ephemeral native ABI migration, not a new bytecode version.
Package programs, stored source and `.ofm` layouts do not change.

One Result is reused for the active encoder. It is not allocated or retained per
instruction or per compiled module.

## Preserve the different proofs

The result carries the facts needed by different consumers; it does not conflate
their judgments into one "safe" flag.

| Existing distinction | Required behavior |
| --- | --- |
| Affine identity versus original source references | Same-section `a-b` can be absolute without a fixup. `a-b+c` may have one surviving base while still having conservative source count two. Keep existing non-evaluating analysis and its timing. |
| Candidate evidence versus history | Reset selected proof at exactly the current candidate-entry points. Preserve `GeometryState` across failed candidates. Successful sequence stages accumulate into the shared suffix; no stage-entry reset is added. |
| Hunk admission | Assembly retains the final-pass/selected-section gate and the current proof/count/section comparisons before normalization or callbacks. |
| Branch replay versus cancellation | In private layout, try a valid ordinary branch recipe first. It can remain valid despite geometry that disallows the narrower cancellation proof. |
| Relative field versus whole cancellation | After cancellation eligibility succeeds once, signed field evidence selects relative-field handling; otherwise use whole cancellation. Invalid signed width/endian/extent still rejects rather than falling through to whole cancellation. |
| Stale fields versus valid evidence | Branch fields are readable as a recipe only with the existing program/proof/count/identity guards. Relative-field bytes require SINGLE evidence and the existing eligibility conditions. Old bytes are not automatically cleared or treated as proof. |
| Identity versus section/addend | Retain full-width source identities, `CURRENT_PC_BASE`, section-only evidence and `NO_BASE`. Equal values or equal sections do not prove common fragment ownership. |
| Requested versus selected branch width | Preserve the original AUTO/explicit request separately from the VM's selected candidate. Reconstruct the packed opcode/candidate argument at its actual consumer. |
| Failure versus published output | Failed encoding publishes no result. A later successful candidate must still report the earlier failed candidate's geometry observations. |

`compiler.capturePair` first asks `hunk_references.scalarDifference` for an
exact symbol pair. For a complete instruction operand only, the shared affine
walk can also identify one cancelling symbol pair with absolute adjustments,
such as `end-start-1`. No symbol or current-PC base may survive. The compiler
temporarily relaxes the position policy for evaluation and still requires the
independent final same-fragment and owner proof. Data relocations retain the
exact-pair rule. The VM result format is unchanged.

## Replaced responsibilities

- Ten `output*` queries are deleted. Assembly and private layout read the same
  borrowed result directly, retaining their distinct eligibility decisions.
- Forty bytes of mirrored VM scalars, 36 copy instructions and three branch
  shadow fields/stores are removed. Branch arguments are packed at the consumer.
- Assembly's two source-reference singleton words become explicit encode input.
- `patchOutputFixup` remains the checked owner operation; bytes and addend change
  together. Full unsigned index bounds are checked before scaling.
- The instruction callback forwards the borrow in A4. Private layout's frame
  falls 80→56 B after removing its copied 24-byte relative-field evidence.

Retain `positionInterval`, `patchPosition`, separate `ReplayExecution` and replay
records. Later object linking uses durable recipes and explicit destinations;
it cannot borrow a previous selected instruction's result. Retain DATA/object
`AddReloc`, `markDataReloc`, `data_emit.i`, `affineTarget`, `targets`, geometry
scans, typed analysis and numeric expression evaluation.

## Measured resource impact and qualification

Declared selected-encoder/replay/source-summary storage falls **4,644→4,600 B**:
44 B saved. This is static storage, not a per-instruction or heap saving. The
callback frame saves another 24 B only while active. There are no new heap owners,
page budgets, retained result pointers or production experiment switches.

The [measurement report](native-performance-diagnosis.md#qualified-simplification-comparisons)
records the identical-input comparison and separate current-source self-host.
Release cold/warm times are **188/50 s reference versus 187/49 s candidate**;
this one-second difference does not establish a speedup. Cold/warm owned-heap
peaks are identical at **3,087,936 / 2,972,064 B**. Instrumented linked reservation
falls **392,012→391,288 B**; executable bytes fall by 1,032 B. The linked change
is 680 B less code plus 44 B less BSS; the executable also loses 352 B of
serialized relocation records.

Fresh native controls cover numeric identity, branch/geometry/shared-section and
mixed Hunk relocation. Expanded ABI probes cover full-width rejected indices,
foreign result pointers, unchanged result on rejection, little/big-endian byte
and addend normalization, register/CCR preservation, missing source proof,
failed/null publication, stale fields and successful fallback after failed
candidates. Actual current-source cold/warm self-hosting also passes under the
maintained 8 MiB Workbench profile, with exact live Rust bytes and cache proof.

A reporting bug exposed during qualification is corrected separately in the
comparison helper: incremental memory receipts are decoded for cold and warm
individually rather than applying a single-run capture-boundary requirement to
warm output. Missing/corrupt receipts, nonzero phase exits, failed parity,
unbalanced allocations and incomplete native/test proof still fail reporting.
Raw native evidence is retained unchanged; no new native observer was added.

## Reassessment of the broader review

| Earlier finding | Current disposition |
| --- | --- |
| Borrowed result replacing getters: 50–90 lines | Superseded by this complete handoff. Shared VM storage removes actual duplicated state as well as queries. Do not add the old estimate to this one. |
| Delete the affine analyzer through ExprVM provenance | Still unsupported. The analyzer and exact-pair exception remain necessary; this design intentionally changes no evaluation timing. |
| Fuse the two nonnumeric compact analyzers: perhaps 30–70 lines | Separate optional work, not needed here and not in this budget. Source-only scans should not acquire unnecessary affine work or altered errors. |
| Retire the contiguous Hunk emitter | Subsequently implemented as a separate slice: [stream-only output](native-code-review.md#stream-only-hunk-output), 118 fewer native production lines. The instruction-result handoff itself removes no serializer responsibility. |
| Remove repeated admitted-package geometry checks | Still independent. Result ownership proves neither descriptor-reference kinds nor execution/input bounds; the earlier 120–170 production-line estimate is not included here. |
| Merge root/private compilation or object/interface windows | Earlier blockers remain. Fragment/publication obligations and live borrows across resolver callbacks are unchanged. |
| One ExprVM encoding | Still a broader migration for modest savings; scalar/typed availability, depth, coercion and error policies remain separate concerns. |

The implemented handoff improves ownership clarity with a modest code reduction.
It does not substantiate a large removal of the assembly pipeline or justify a
wider semantic redesign in the same slice.
