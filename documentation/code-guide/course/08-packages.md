# 8. Separate target packages from compiled source

[Course](README.md) · [Previous: layout](07-layout-and-reachability.md) · [Next: tokenization](09-tokenizer-and-parser.md)

**Outcome:** follow a target definition into a runtime model without confusing
it with a module object. **18 minutes:** 3 recap, 6 reading, 6 tracing, 3 checking.

## Recap — 3 minutes

The course source asks for 6502 instruction meaning. The executable doing the
assembly can run on a modern host or on an Amiga. Which CPU is the host, and
which is the assembled target?

## Read — 6 minutes

1. [Family registration](../../../crates/opforge-families/src/lib.rs),
   `register_mos6502_family_stack` and `register_motorola68000_family_stack`.
   Read the registration calls only; do not enter each CPU module.
2. [Runtime model](../../../crates/opforge-vm/src/runtime_model_core.rs),
   `RuntimeModelCore::from_registry` and `from_package_bytes` (about 10 lines).
   Then scan `RuntimeModelCore`'s fields (about 40 lines).
3. [Native package builder](../../../crates/opforge-asm/src/native_package_build.rs),
   read `build_catalog_capsules` and the loop in `external_cpu_support` up to
   `cpu_archive`. Find where names become shared and where targets split by CPU.

Use [the format table](../packages-and-vms.md#the-different-binary-formats) as a
lookup sheet, not an additional reading assignment.

## Trace — 6 minutes

Draw the path from family registrations through hierarchy bytes and the runtime
model to a catalog of target capsules. The model loader accepts package bytes.
The catalog builder resolves each CPU/dialect and seeds their numeric names
consistently. Draw two files under one family directory for an external target.
Which holds a dictionary shared with its siblings? Which indexes its dialects?

Put these items in separate columns: package tokenizer grammar, 6502 register
descriptors, the source symbol `COUNT`, and the output byte at `$0801`.
Which describe reusable target behavior, and which belong to this assembly?

Then imagine two unrelated source projects choosing 6502. Explain why they can
share a runtime package even though their symbol bindings and emitted bytes differ.

## Check — 3 minutes

1. Where do the reusable target definitions come from?
2. Is `.ofm` another extension for the target runtime package?
3. Does a package-aware Amiga assembler imply a 68000-only assembled target?

<details><summary>Check your reasoning</summary>

1. Registered family/CPU definitions feed the hierarchy. `common.opn` contains
   the shared dictionary and `<cpu>.opn` indexes compact BS53 capsules.
   The project supplies `COUNT` later.
2. No. Native `.ofm` stores compiled module/interface/link information; CPU support
   packages describe target execution. They have different consumers.
3. No. Host machine code and assembled target are independent roles. Shared
   language behavior remains shared when selecting another CPU package.

</details>

**Deliverable:** the four-box package diagram plus your two-column classification.
The current pipeline also contains specialized family services; this lesson
does not claim every instruction route is already pure bytecode.

## Optional chapter — CPU, family and dialect are different selections

Allow about 10 extra minutes; this is outside the core lesson.

A CPU selection identifies more than a mnemonic table. A family supplies shared
instruction machinery, a CPU selects a concrete variant, and a dialect controls
accepted surface conventions. Keeping these roles separate allows variants to
share behavior while retaining their own capabilities and validation. The
package/model represents those relationships; the CLI should not recreate them
with its own instruction-specific switches.

Read `AsmRegistry::resolve_pipeline` in
[the registry](../../../crates/opforge-registry/src/registry.rs). It finds the
CPU, then its family, then the dialect. An explicit dialect override must exist
for that family. With no override it tries the CPU's default dialect and then
the family's canonical dialect. The returned `ResolvedPipeline` bundles IDs,
handlers, the selected dialect and the CPU validator. It borrows those services
from the registry rather than copying an instruction implementation into each call.

Compare this with `RuntimeModelCore::resolve_pipeline` in
[the runtime model](../../../crates/opforge-vm/src/runtime_model_core.rs).
That entry delegates through its runtime bridge and returns a resolved hierarchy.
The two entry points serve corresponding resolution roles but return different
representations. A registry handler reference and a serialized package identity
are not interchangeable objects.

For a concrete check, open [the package round-trip test](../../../crates/opforge-asm/src/native_package_build.rs)
`external_cpu_support_restores_raw_capsules`. It restores each capsule using
the common dictionary and the CPU archive, compares it with the original, then
damages a copy of the dictionary. Predict which assertion enforces the pairing.

**Explore:** if an explicit dialect override is missing, does registry resolution
quietly choose the family default?

<details><summary>Reasoning hint</summary>

No. An explicit missing override returns `MissingDialect`. The default-selection
fallback applies when no override was requested. Silent fallback would make an
explicitly selected source dialect unreliable.

</details>
