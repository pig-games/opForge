# Understand the opForge code

This guide explains the implementation you can open in this repository. It is
for reading, tracing and discussing code, rather than learning assembler syntax
or proposing a future architecture. Start here when a crate or native module
feels disconnected from the rest of the product.

The guide was checked against opForge 1.0.0-beta.1 on local `main` (source revision `a668f243`). Source symbols are
the reading landmarks; approximate line ranges in lessons are only navigation
aids. When code moves, search for the symbol before trusting the line number.

## Choose a route

| If you want to… | Start with… |
|---|---|
| Build a mental model of the whole assembler | [Architecture and data flow](architecture.md) |
| Locate a Rust responsibility or understand crate dependencies | [Rust source map](rust.md) |
| Follow the promoted Amiga assembler | [Native source map](native.md) |
| Understand what packages and VMs actually do | [Packages and VMs](packages-and-vms.md) |
| Decode unfamiliar ownership, binding or representation terms | [Reading tools and vocabulary](reading-tools.md) |
| Learn through short guided sessions | [18-lesson course](course/README.md) |

The course introduces a concept in Rust, then revisits the native implementation.
Each lesson aims for 15–20 minutes of guided reading and tracing. You can follow
it interactively with an agent: bring your sketch or answers, ask it to challenge
them against the named source, and move on once the handoff makes sense.

## Keep these distinctions visible

- **Host versus target:** the Amiga executable runs 68000-family machine code;
  its selected package describes the CPU whose code it assembles. A 6502 target
  does not remove modules, macros or shared directives.
- **Language versus execution:** opcore owns shared language services. Families
  and packages own CPU semantics. A VM stage is a specific processor, not a
  second name for the complete assembler.
- **Rust versus native:** they share contracts and are compared for correctness,
  but their source acquisition, storage and execution pipelines differ.
- **Reference versus evidence:** a source explanation is not a successful native
  run. Self-hosting proves a substantial workload, not complete language parity.

## Relationship to the other documentation

Use the [language reference](../opForge-reference-manual.md) for syntax and
[native usage guide](../../native/README.md) for building/running the product.
Use the [library guide](../libopforge-developer-guide.md) for supported API usage.
This set helps you understand the code behind those interfaces.

The [completion plan](../plans/native-runtime-reset.md) records remaining parity
work. Plans and older specifications can describe intentions; they do not
override what the source and tests currently demonstrate. The
[workflow](../workflow/README.md) governs engineering work, not the lesson order.

When changing a boundary, update its source map and any lesson whose trace or
answer changes. Prefer replacing stale explanations to keeping a chronology of
refactors. Git holds the previous versions.
