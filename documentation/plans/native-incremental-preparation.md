# Module configuration reuse

The normal CLI persists preparation input only as a sparse configuration program
in the existing `.ofi` transaction beside its `.ofm`. The physical `.bcp` cache,
projection builder and suspended-cache replay/prefix-recovery path are removed.
The frozen pre-change executable/source remains outside production; no production
reference switch or legacy cache executor is retained.

## Current flow and ownership

Entry acquisition and current declaration discovery remain live. Before acquiring
a dependency, `source.program` may load its guarded unbound configuration program.
The existing graph and configuration evaluator consume real, body-incomplete
capture records. They evaluate current parameters, conditions and values; final
`.ofm` admission still waits for dependency order and ordinary provider/key checks.
This reuses configuration input rather than evaluated ambient state. It does not
provide eight-second warm builds or a second scheduling pipeline.

The current sparse configuration program retains the captured lexical view of
each `.use` statement. Qualified module names and aliases pass through the same
resolver on cold and warm builds. Older sparse programs miss early admission.

On an absent, ineligible or damaged program, ordinary physical acquisition reads
the selected source and static includes once, retaining complete BODY recipes.
The capture region becomes complete only after the whole subtree closes. Static
children share normal scanner state, including definitions spanning file
boundaries. There is no cached-parent escape or prefix reread. Complete spans
serve private compilation and shared replay directly. A sparse program followed
by a late object miss still materializes the selected physical BODY once.

Acquisition owns reader suspension, selection, authored include lookup, current
origins, source recording and capture leases. Sparse installation remains
incomplete. Original spans retain graph ownership; separately materialized bodies
retire after their last consumer. Producer/cache borrows end before graph
acknowledgement. Residual publication uses retained origins rather than already
freed discovery paths. Ordinary storage/integrity failures retain their policy.

`modules.incremental` initializes the shared tool/package/settings invariant before
acquisition. Optional identity allocation failures disable reuse without failing
normal assembly. Source freshness remains timestamp/size-based; `--rebuild`
bypasses object and configuration-program reuse. Old `.bcp` files are ignored;
this code does not read, create or update them. Remove old generated files manually
when reclaiming an existing cache; fresh cache directories contain none.

## Configuration program contract

The offset-only program retains assignments, every schema row, module/use/control
syntax and ordinary diagnostic witnesses, while omitting balanced templates and
ordinary body runs. It preserves declaration context and stores no process
pointers, resolved values or global lexical IDs. Local occurrence numbers index
the existing source-guard table; acquisition allocates fresh origins on install.

Cached records contain only their header, TKVM tokens and lexemes. Whole-line
recipes and copied source spelling are omitted using the existing `LINE_ABSENT`
form. Original source geometry and line/origin are preserved; fresh complete BODY
captures retain their plans and exact spelling. No version/reader switch is needed.

Eligibility requires literal, recipe-free static includes that selected their
first definition-directory candidate. Search-root fallback uses ordinary source
acquisition, so a newly shadowing local include takes precedence. Current static
preprocessing uses its fixed namespace; ordinary expression conditions defer.
Source-include rows inside schemas remain because dropping them can incorrectly
make unavailable geometry valid. Source paths, authorization, stamps, read access
and complete program geometry are checked before publication. A guard change
while origins are registered aborts before accepting stale configuration. Once
installation mutates state, failure cannot fall through over partial effects.

The latest OFI container holds the optional program before origin guards and
checks its payload digest. Lookup enumerates bounded filenames once, then checks
exact module name, authored source/selector and immutable build identity. It
stores no second schedule. One <=256 KiB program is borrowed through installation
or commit and released afterward. Final object reuse retains its independent
configuration, source/asset/provider and persisted-origin checks.

## Qualification and resource cost

The maintained path is qualified for the exact current-source and frozen-input
cold/edited/warm cases in [runtime and memory status](native-performance-diagnosis.md).
That page owns current bytes, timing, heap, source/package identities and limits.
Self-host success does not close the [product parity gaps](native-runtime-reset.md#remaining-parity-and-qualification-gaps).

CFP compaction preserves all 21,379 records' tokens, lexemes and source geometry,
while removing unused whole-line recipes/copied spelling using `LINE_ABSENT`.
The payload is `align4(HEADER_BYTES + Count*TOKEN_BYTES + LexemeBytes)`;
`RecipeCount`, `CopyStart`, `CopyBytes` and padding are cleared. Caller iteration
still advances by the original capture extent. Full BODY captures keep plans and
exact substitution text. Installed sparse regions remain BODY-incomplete.

On the separately identified 195-program workload, CFP payload fell
5,333,744→3,076,628 B (−2,257,116 B / 42.3%) with all `.ofm` bytes unchanged.
Native source grew 26 lines / 80 executable bytes. Matched release times were
204/43/33→202/44/32 s cold/edited/warm: no established runtime gain. The resource
status retains separate heap/allocation effects; persistent bytes are not RAM.

## Closed alternatives

The performance phase is paused. These decisions prevent rediscovering discarded
representations; they are not instructions to implement them.

- **Whole-module configuration replay skipping:** rejected. Final exports do not
  reproduce source-order imports, repeated aliases, first-pass availability,
  unavailable schemas/values or shared declaration ownership. Early `.ofi`
  input admission is not final `.ofm` admission. Ordinary binding/declaration and
  immutable/mutable/conditional ownership checks must survive hits and misses.
- **Reset/reindex fallback after speculative omission:** unproved. Acquisition
  has static guard/include binding, consumed source rows and origin registration
  effects absent from retained captures. Partial installation failure is fatal;
  a second replay must not run against partially published effects.
- **Terminal literal evaluation omission:** a conservative read-only terminal
  scan could suppress at most seven literal snapshot evaluations, keeping all
  binding/declaration checks. A 195-CFP/21,379-record analysis reconstructed the
  196-name processing order and qualified zero whole declaration/schema records
  or binding callbacks. The runtime predicate was not implemented or natively
  tested. This is too little work to justify a special path.
- **Prepared configuration rows with occurrence recipes:** rejected as the next
  speed investment. Contextual names, aliases, member geometry and declaration
  ownership still require live binding. Estimated net growth 650–1,250 lines
  would mainly remove only 0.2–0.4 s packing and 0.1 s normalization from an older
  selected-record boundary dominated by about 9.2 s binding.
- **General evaluated-state reuse:** no selected design. Outgoing imports,
  typed parameter claims, maps, unavailable values, declaration flags and seed
  ownership are not a ready-made export snapshot. The older 8–13 s saving and
  neutral-memory forecasts were withdrawn. Do not add an evaluated cache beside
  CFP or revive the deleted `.bcp` projection/recovery path.

Reference controls preserve ordinary outcomes for duplicate dotted/conditional
symbols, conflicting parameters, later value-guarded imports, unavailable schema
geometry, missing includes, mutable writes and valid schema/module-prefix
coexistence. A value-guarded dependency not otherwise discoverable remains a Rust
discovery limitation, not a successful behavior oracle. Corruption, stale tool/
package/provider/source guards, partial installs, late BODY misses and origin
changes retain their existing admission/failure rules. The investigations did
not provide fresh native fault-injection proof of an optimized alternative.

Unmeasured follow-ups are repeated schema field-literal evaluation and duplicate
schema arenas. Retained proof scripts/results are outside production under
`/private/tmp/opforge-eligibility-proof-16Bn7f/`; detailed discarded specifications
are in Git. Any future proposal needs a new measured opportunity and complete
ownership/fit proof, not an assumption that all configuration work can be removed.
