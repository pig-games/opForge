# opForge package viewer proposal

Build a read-only host tool for inspecting installed `.opasm` and `.opn`
packages. Start with `opforge-inspect` and a JSON report, then use the same
report in a graphical viewer. The first workflow is to open a CPU package,
select a dialect, find a mnemonic or program, and see its stored records and
byte ranges. This gives package authors a way to inspect the artifacts they
are investigating during native parity work.

## Package formats

The baseline is `codex/native-parity-sections` at `2abbdcf7` from the
“Continue native parity work” chat. Commit `e1d3963d` introduced the `.opn`
extension for installed native CPU support. Identify inputs by magic bytes.

| Magic | File | What the viewer can show |
| --- | --- | --- |
| `OPCP` | Combined `.opasm` or a family `common.opasm` | Little-endian v2 chunk directory, hierarchy, aliases, execution properties, scoped tables and programs. The family common file carries family and dialect rows. |
| `CPS1` | Per-CPU `.opasm` | Family, CPU, common-file fingerprint and CPU-scoped rows in a nested `OPCP` body. A verified `common.opasm` enables the combined target view. |
| `BFA2` | Per-CPU `.opn` | Big-endian archive directory and one compact `BS55` capsule per dialect. Each capsule stores its target key. A verified `common.opn` supplies shared dictionary entries. |
| `BCM1` | Family `common.opn` | Shared dictionary entries, extent and digest. The owning family can be shown from the opened path or a paired archive as context. |
| `BS55` | Raw native capsule, such as an embedded build input | Target key, execution and preparation regions, candidate rows, program entries, and the capsule's local or inline dictionary data. Useful as a later standalone input. |

Opening a CPU file by itself should show its own structure and mark the views
that require its companion. Offer the sibling `common.opasm` or `common.opn`
and accept an explicit `--common <file>` for files copied out of the install
tree. Verify the fingerprint for `CPS1` and the common dictionary size, digest
and references for compact `BS55`. A missing companion permits a partial view.
An incompatible companion gets a specific diagnostic and blocks the combined
view. The package bytes establish identity and the installed path provides a
lookup hint.

## Inspection interface

```text
opforge-inspect hierarchy.opasm
opforge-inspect portable/intel8080/z80.opasm --dialect zilog --mnemonic bit
opforge-inspect cpu-support/intel8080/z80.opn --dialect zilog --mnemonic bit --json
```

- **Overview.** Show format, file size, family/CPU/dialect information where
  present, companion status, and chunk or capsule offsets and lengths. Preserve
  physical tags such as `CFOR` and `CMSE` in the directory while rendering the
  same logical forms and selectors as their uncompressed counterparts.
- **Records.** Show portable records with their stored family, CPU or dialect
  owner. Show native rows with their capsule key, numeric IDs, owner rank,
  shape, priority, recipe and linked program ranges. Use dictionary spellings
  where available and keep uncovered IDs visible as numbers. The native
  dictionary maps source spellings to IDs and may contain aliases or omit IDs
  used internally. A native rejection row shows a stored rejection path. Any
  claim about reachable instructions or encoding parity needs execution evidence.
- **Programs and bytes.** Show program kind, ID or index, byte length and a
  bounded on-demand hex view. Record ranges identify the original input file and
  absolute file offset, so a common dictionary entry can link to `common.opn`
  and a program can link into its archive. Add offset-aware bytecode listings
  after the inventory works, using the owning VM's decode helpers where they
  exist.
- **Output.** Emit deterministic text and versioned JSON from the same report.
  Include source file references and stable record keys for navigation. Plain
  reports support shell diffs. A later side-by-side view can align records by
  target and available spelling and keep unresolved native IDs visible.

## Implementation order

1. **Portable inspection.** Add `opforge-inspect` as a separate binary in the
   existing CLI crate. Use `package::decode_hierarchy_chunks` and expose the
   existing codec's checked chunk directory for the physical view. Factor a
   bounded `CPS1` envelope reader out of `decode_cpu_support_cpu` so the viewer
   and runtime share the same header, scope and length checks. With a companion,
   reuse `validate_cpu_support_common`, `cpu_support_common_identity` and
   `append_cpu_support_cpu`. Use the existing hierarchy resolver for CPU and
   dialect selection. Label records by scope and use existing runtime queries
   where an effective lookup is shown.
2. **Native inspection.** Add a read-only host reader next to the native package
   codec code. Share Rust wire constants with the writer. Extract checked
   archive ranges from `native_package_build.rs`'s test-only archive walker and
   reuse the dictionary cell and digest logic in `native_common_dictionary.rs`.
   Read the capsule key from the bounded target span identified by the
   `BS55` header. Follow the [candidate ID streams](../architecture/native-package-candidates.md)
   to list each reference in order and count each stored record once. Use
   borrowed byte ranges for the archive, capsule and common dictionary. Follow
   shared/local references to the original cells. The existing test-only
   capsule restoration is a useful oracle for this view. Use `packages/format.asm`
   and the loader and validator under `native/motorola68000/amigaos/` as the
   native contract. The host report describes the checks it performed.
3. **Graphical viewer.** Extend the existing VS Code client with an opt-in,
   read-only package view backed by the inspector's JSON. Show the file tree and
   target selector alongside searchable tables and a detail pane with program
   bytes. Include a control to locate a missing companion. A separate desktop
   application is a later option if the viewer needs to reach users outside VS
   Code. Keep bytecode interpretation and package validation in Rust.

## Acceptance checks

- Generate a combined portable package, a portable common/CPU pair, and a native
  common/CPU pair with the live builders. Compare the viewer's summaries against
  the decoded portable data and native archive ranges. Use the Z80 archive to
  check both dialects and check a package with compact portable chunks.
- Exercise standalone and paired views, missing and mismatched companions,
  truncation, invalid counts, region overflow, archive overlap or trailing
  bytes, and malformed dictionary references. Every displayed byte range must
  come from a checked slice. Use contextual errors with the offending file and
  field or byte offset. Cover the new readers with bounded arbitrary-byte tests.
- Run the native archive restoration and package validation checks if the
  implementation extracts shared reader logic. Compare reconstructed fixture
  capsules to the producer's raw output and confirm generated package bytes stay
  identical. Viewer checks establish inspection correctness. Real-native
  execution claims remain subject to the repository's fresh-run parity contract.

## Verified baseline

The builders ran from a clean copy of `2abbdcf7`. The combined portable export
was `OPCP` v2, and the Z80 `CPS1` header matched the fingerprint of its sibling
`common.opasm`. The generated 128,172-byte `z80.opn` contained an Intel 8080
capsule at file offset 24 and a Zilog capsule at offset 58,452. Both compact
capsules carried the same common descriptor as the generated `common.opn`.
