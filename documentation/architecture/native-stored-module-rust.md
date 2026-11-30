# Rust access to native stored modules

The `asm::stored_module` API reads the native `.ofm` boundary without rebuilding
its source frontend. The ordinary Rust assembler remains the independent source
oracle. These tools do not change native output or add resident native data.

## Inspect an object

From the repository root:

```sh
cargo run -p asm --example inspect_native_module -- build/ofm/your-module.ofm
```

For the checked-in native-produced regression fixture:

```sh
cargo run -p asm --example inspect_native_module -- \
  crates/opforge-asm/src/stored_module/fixtures/declaration.ofm
```

The JSON shows initialized and allocated fragment sizes, lexical owners, local
sections, relocation targets, imports, exports, member identities, and template
bindings. Offsets and identity domains are labeled. The filename is a storage
locator; it is not proof of the original qualified module name. Configuration
identity belongs to companion incremental metadata and is not decoded by this
command. Historical reachability reasons are not retained and are reported as
unavailable, rather than inferred from the surviving fragments.

## Boundaries and ownership

- `image::Image::read` validates OFMI geometry, canonical payload placement,
  nonoverlapping patch spans and the flat interface's structural envelope.
- `ofma` contains generated fixed-width views from the
  [authoritative OFMA field table](../../scripts/generate_ofma_layout.py).
  Constructors check fixed prefixes; bounded region methods check arithmetic and
  containing slices. They do not certify stage semantics.
- `interface::Interface::read` validates the single flat directory, filenames,
  padding and cross-region dependency bounds. Its `values()` and `templates()`
  views expose exports, members, descriptors, bindings and capsules from that
  same immutable tail. There are no separate value/template image decoders.
- `link::fragment` consumes explicit placement and target resolution, returning a
  separately owned initialized payload. Reusing an image at another address does
  not mutate its bytes or retain the previous placement.

Readers borrow the caller's immutable file buffer. They allocate no copied
interface or payload arena. A view cannot outlive that buffer. BSS has allocation
extent but no initialized payload. Lexical whole-block ownership and emitted
fragment identity are different domains; the reader does not independently infer
reachability or discard internal labels.

The parser is **structural**, not a replacement for full native validation:
compound cells, nominal dependency closure, packed bodies, template defaults,
PRVM plans and other VM semantics remain owned by their executors. Successfully
inspecting a file does not prove it is safe to execute as a module.

## Explicit fragment linking

The resolver receives either an object-local fragment ID or a zero-based import
ordinal. Imports map through OFMA to an exact dependency filename and that
provider's local entity. The caller supplies resolved addresses and global section
identities; this API does not load a dependency graph or guess global IDs.

Shared recipes support absolute BE32 fields, word/long data differences with low
bits retained, and signed relative fields with checked fit. Addends are unsigned
and checked for address overflow. Every non-absolute recipe, including a package
instruction patch, must remain within the same placed global section. Package
program IDs and arguments are opaque; a compatible caller-supplied package
executor must return exactly the requested patch span. CPU encoding rules do not
belong here.

Native objects can retain static-library declarations between the relocation
table and the first fragment payload. The payload offset also bounds this
optional stream. An absolute 32-bit library relocation uses target tag
`0x80010000` with a 16-bit binding ordinal. The ordinal belongs to the
object's declaration stream. Assembly assigns its project-wide slot when it
encounters the object, and Hunk output resolves the exact external name
against the archive. The original source's lexical IDs stay local to the
object and have no role in final linking.

The incremental journal tracks archives separately from the prepared source
list. An explicit binding to an archive in the declaring file's directory
guards its presence. Replacing the archive body keeps the caller object and
lets final linking resolve its external name against the replacement. An
archive namespace depends on its enumerated exports, so that form currently
guards the archive's content stamp. A path chosen through a search root
retains the regular source guard.

This is raw fragment linking, not a complete Hunk writer, relaxation engine or
source assembler. Hunk relocation publication remains with its output owner. No
output payload is returned on a resolution or patch failure. The immutable input
remains available for retry with corrected caller inputs.

## Validation

Run `cargo test -p asm --lib stored_module` for independent literal OFMA bytes,
malformed geometry and overflow cases, native-produced objects, repeated placement,
section checks, and generic relocation comparison against live Rust source
assembly. The real fixture's provenance is documented beside it. Native self-host
qualification remains separate; stored fixture tests never substitute for it.

After editing the OFMA table, run `python3 scripts/generate_ofma_layout.py`, then
`python3 scripts/generate_ofma_layout.py --check`. The checked-in native include
keeps self-hosting independent of Python/Rust tooling. Layout generation does not
move the builder call ABI or native stage-specific validation into a generic schema.
