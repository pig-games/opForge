# Packages, VMs and stored modules

There are two independent questions: **what language/target behavior is loaded?**
and **what work has this source project already assembled?** Runtime packages
answer the first; native module objects answer the second. Neither is another
name for tokenized source.

## From definitions to a target runtime package

1. [Families](../../crates/opforge-families/src/lib.rs) register concrete families,
   CPUs and dialects. Current registration includes Intel 8080, Motorola 6800,
   Motorola 68000 and MOS 6502 stacks, with their registered variants.
2. [Registry](../../crates/opforge-registry/src/lib.rs) provides resolution and
   processor interfaces. It connects IDs to the active hierarchy and behavior.
3. [Package descriptors/codecs](../../crates/opforge-package/src/package.rs)
   describe tables, programs and contracts. `HierarchyChunks` is decoded package
   content, not an already assembled source module.
4. [VM building](../../crates/opforge-vm/src/builder.rs) derives hierarchy packages
   from registry definitions. [RuntimeModelCore](../../crates/opforge-vm/src/runtime_model_core.rs)
   loads registry-derived, chunk-derived or serialized state. The
   [execution model](../../crates/opforge-vm/src/execution_model.rs) uses it to
   resolve and run target pipelines.
5. [Native package building](../../crates/opforge-asm/src/native_package_build.rs)
   selects target packages and generates catalog/bootstrap assembly. Its
   [runtime serializer](../../crates/opforge-asm/src/native_runtime_package.rs)
   `prepare_package` writes the current BS43 runtime package for a resolved target.

That last preparation is **source-project independent**. It does not compile
your program or bind its symbols. A package can be embedded or loaded externally;
external loading is the native default. A target such as m68020 can use a
family-named package file: filename spelling is not an opcode or CPU revision.

Native package generation is a Rust build tool. Running the native assembler is
not a mandatory extra step to make those runtime package bytes. The generated
catalog/bootstrap source is assembly that an assembler can subsequently consume.

## The different binary formats

| Representation | Contains | Does not mean |
|---|---|---|
| Hierarchy package/container | Family/CPU/dialect descriptors and VM programs; OPCP container machinery lives in `package` | A project's compiled modules |
| BS43 native runtime package | Resolved tables/programs arranged for the native reader | Source-specific symbol binding or final opcodes for a project |
| Captured / packed prepared source | A build's source records, tokens, bindings and plans at successive stages | A finalized link object |
| `.ofi` | Native incremental metadata and optional unbound configuration program | A fully validated reusable output object by itself |
| `.ofm` | Native stored module image and published interface, with fragments/fixups | Automatically linked output, or a cache used by the ordinary Rust source path |

Current native stored images use OFMI and their flat interfaces use OFMA.
Their checked layouts and Rust reader are documented in
[native stored modules in Rust](../architecture/native-stored-module-rust.md).
These are internal contracts: BS43 is not an EXVM/PRVM version number, and
`.ofm` is not a target package.

## Several small machines, different jobs

The following is a navigation map of selected machines, not a claim that every
statement executes all of them. Follow an entry's actual caller and request type.

| Machine / stage | Question it answers | Rust entry area | Native entry area |
|---|---|---|---|
| TKVM | What tokens and exact source spans does this line contain? | [tokenizer VM](../../crates/opforge-vm/src/execution_model/tokenizer_bridge.rs) | [tkvm](../../native/motorola68000/amigaos/vm/tkvm/) |
| PRVM | What statement/descriptor structure is represented? | [parser VM](../../crates/opforge-vm/src/execution_model/parser_vm.rs) | [prvm](../../native/motorola68000/amigaos/vm/prvm/) |
| EXVM grammar | How do expression tokens form an expression/program? | [expression grammar](../../crates/opforge-vm/src/vm_opcore.rs) | [exvm](../../native/motorola68000/amigaos/vm/exvm/) |
| Expression value VM | What value does that program produce under this context? | [expression VM](../../crates/opforge-core/src/expr_vm.rs) | [expr](../../native/motorola68000/amigaos/vm/exprvm/) |
| Operand/selector/semantic/encoding stages | Which target form applies, and what bytes/effects does it produce? | [runtime model](../../crates/opforge-vm/src/runtime_model_core.rs) and its executors | [native map](native.md#package-programs-and-native-vm-executors) |
| Fixup stage | How does a symbolic result become an encoded field/relocation? | [fixup VM](../../crates/opforge-vm/src/fixup_vm.rs) | [encoding/fixups](../../native/motorola68000/amigaos/vm/encoding/) |

**Expression parsing and expression evaluation are different contracts.** A
grammar can recognize `1+2` and generate a value program; the value VM later
evaluates that program. Native EXVM consumes bound numeric tokens; host adapters
can enter from source tokens/AST processing. Numeric token tags, bytecode opcodes and assembled target
opcodes also belong to different namespaces. Prefer their owning ABI names over
assuming that the same byte value has the same meaning everywhere.

The facades `vm_core`, `vm_opcore` and `vm_opasm` group public entry points and
reexports. They are useful navigation surfaces, not three isolated source trees.
Actual implementation modules still live alongside them in the `vm` crate.

## Execution modes and architecture limits

Host `ExecutionMode::{Rust, Vm, Lockstep}` chooses/checks supported processing
stages. It is not a switch that replaces the entire host assembler with the
native executable. A native proof requires running that executable with fresh
source/package inputs and checking completion and output.

Package/family ownership is the design rule. The current implementation still
contains specialized family services, callbacks and intrinsic execution paths.
Inspect the route before describing a path as pure bytecode. Likewise, generic
data directives must not be explained as a 6502 or 68000 feature just because a
test chooses that CPU.

Each VM has its own consolidated current v1 contract. There is no legacy VM
executor requirement before 1.0. Rust/package admission may check contract
identifiers; native executors assume their compiled contract and still validate
container integrity and bounds. A container revision and a per-VM contract ID
serve different purposes.

The [current scalar encoding contract](../plans/native-vm-consolidation.md#scalar-encoding-operations)
distinguishes range-checked scalar emission from explicitly truncating low-bit
emission. Both use the shared encoding writer.

Package-defined structural rewrites inside instruction operands use the
[operand source-form contract](../architecture/operand-source-forms.md). It
documents the OSFM metadata, shared PRVM operation and host/native adapters.
