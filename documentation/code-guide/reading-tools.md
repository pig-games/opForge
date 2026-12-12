# Reading tools and vocabulary

You need basic Rust and 68000 reading ability, not mastery of every executor.
At each call boundary, write down **input, output, owner and lifetime**. If one
is unclear, locate the type or ABI comment before following more calls.

## Navigate by responsibility

From the repository root, use narrow searches:

```sh
rg -n 'fn prepare_assembly_session' crates/opforge-engine/src/lib.rs
rg -n 'struct PreparedAssemblySession' crates/opforge-engine/src/lib.rs
rg -n 'process_instruction_ast' crates/opforge-asm/src
rg -n '^\s*\.(module|use|include)' native/motorola68000/amigaos/main.asm
```

Use an editor's symbol search or definition jump next. Read the signature, its
immediate caller and a focused test before reading a whole implementation.
`rg --files crates/opforge-vm/src` helps when a public facade reexports code
from another file. Search comments and tests too; do not infer ownership from a
filename alone.

## Enough Rust to follow a handoff

| Syntax | What to ask while reading |
|---|---|
| `&T`, `&[T]`, `&str` | Who owns the borrowed object, and how long must it remain valid? |
| `&mut T` | Which caller grants exclusive access to changing state? |
| `Vec<T>`, `String` | What allocates/retains this owned storage? Does `.clone()` duplicate it? |
| `Option<T>` | What does absence mean here: unsupported, unresolved, or intentionally omitted? |
| `Result<T, E>`, `?` | Where does failure become a user diagnostic? |
| `enum`, `match` | Which cases are represented explicitly, and which are rejected? |
| `dyn Trait` | Which interchangeable service is borrowed, e.g. source provider or output sink? |
| `Arc<T>` | Which owners share the same allocation? It does not imply parallel execution. |
| `#[cfg(...)]` | Which implementation is compiled in this build profile? |
| `mod`, `pub use` | Is this the implementation, or a public reexport of it? |

Cargo package names, Rust imports and directory names may differ. The CLI's
`api` is an alias for package `libopforge`; `-p asm` selects directory
`crates/opforge-asm`. Keep the [crate table](rust.md#first-establish-the-names)
open until those names become familiar.

## Enough native assembly to follow ownership

Read module entry comments before instructions. They state input/output
registers, preserved registers, error results and borrowed versus owned storage.
These conventions vary by routine; there is no substitute for its ABI comment.

In 68000 code, `.b`, `.w`, `.l` select operand widths. `(a0)` dereferences an
address, `(a0)+` also advances it, and `Field(a0)` accesses an offset from a
base. `jsr` calls and `rts` returns. Read condition-code dependent branches
together with the instruction that sets their flags.

opForge source `.struct` definitions provide named field offsets and sizes;
they do not allocate an object by themselves. `.macro`, conditionals and loops
generate source behavior during assembly. `.use` imports a module interface;
`.include` incorporates another source facet. Neither is Rust's `use` keyword.

When reading a conditional call site, identify the active build defines.
For example, search for `OPFORGE_LINK_OPFORGE_LIBRARY` in
[main.asm](../../native/motorola68000/amigaos/main.asm). A1 carries an engine
entry into the CLI only on linked paths that supply one. At the assembly API
call, A1 has a new role as the address of the result record. Reusing the
register is safe once the CLI has saved the entry it needs.

Raw pointers exist while native code runs. Persisted/binary representations use
IDs and offsets according to their contract; a stored offset becomes an address
only relative to the correct loaded base. A number that happens to be an address
in one run is not a portable symbol identity.

## A small vocabulary

| Term | Meaning to verify at the call site |
|---|---|
| Token | A classified lexical item, with spelling/span or compact payload |
| AST | Parsed expression/statement structure; not emitted machine code |
| Binding | A reference associated with a symbol/owner/identity |
| Plan/program | Prepared work that still needs context to execute |
| Candidate | A possible target instruction form; not necessarily selected |
| Section | A collection of code/data with layout and output properties |
| Fragment / block | A retained unit with bytes and potentially unresolved effects; scope depends on its contract |
| Fixup | Work needed to encode a value at a particular site |
| Relocation | Information allowing an address-bearing field to move with placement/loading |
| Publication | Making an owned definition/interface available to consumers |
| Admission | Deciding that stored work is valid for current inputs/configuration |
| Peak memory | Maximum simultaneous live storage; not the sum of all allocations over time |

When stuck, reduce the question to a single statement: “This function borrows X,
changes Y, returns Z, and leaves W alive for its consumer.” An accurate sentence
with one acknowledged gap is more useful than a diagram with invented steps.
