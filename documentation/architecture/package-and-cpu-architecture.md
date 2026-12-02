# Package and CPU architecture

This appendix describes the modular architecture that allows opForge to support
multiple CPU targets through a common framework, including Intel 8080-family
CPUs, MOS 6502-family CPUs, Motorola 6800-family CPUs, and the shipped
Motorola 68000-family lineage through `m68080`.

It is written for readers who want to understand how CPU support is organized
internally, not just which directives are available at source level.

### Overview

The assembler is organized into layers with hierarchical parsing and encoding.
The diagram below is schematic and does not attempt to list every currently
registered family or CPU:

```
┌─────────────────────────────────────────────────────────────┐
│                    Assembler Core                           │
│  (preprocessing, macro expansion, symbol table, output)     │
└─────────────────────────────────────────────────────────────┘
                  │
                  ▼
┌─────────────────────────────────────────────────────────────┐
│                    Generic Parser                           │
│  Handles: labels, directives, macros, scopes, expressions   │
│  Extracts: mnemonic + operand expressions for instructions  │
│  Does NOT interpret addressing mode syntax                  │
└─────────────────────────────────────────────────────────────┘
                  │
                  ▼
┌─────────────────────────────────────────────────────────────┐
│                 Module Registry                             │
│  Registers CPU families + CPU variants                      │
│  Binds dialect + family + cpu into a pipeline               │
└─────────────────────────────────────────────────────────────┘
                  │
                  ▼
┌─────────────────────────────────────────────────────────────┐
│                    Syntax Dialect (optional)                │
│  Maps dialect-specific mnemonics to canonical forms         │
│  Can rewrite family-level operands                          │
└─────────────────────────────────────────────────────────────┘
                  │
                  ▼
┌─────────────────────────────────────────────────────────────┐
│                    CPU Family Layer                         │
│  - Parses operands into family addressing modes             │
│  - Encodes instructions common to all family members        │
│  - Falls through to CPU-specific for extensions             │
└─────────────────────────────────────────────────────────────┘
       │                               │
       ▼                               ▼
┌───────────────────┐           ┌───────────────────┐
│   Intel8080       │           │    MOS6502        │
│   Family          │           │    Family         │
│                   │           │                   │
│ Dialects:         │           │ Dialect:          │
│  • Intel (8085)   │           │  • Transparent    │
│  • Zilog (Z80)    │           │                   │
└───────────────────┘           └───────────────────┘
       │                               │
    ┌─────┴─────┐                   ┌─────┴─────┐
    ▼           ▼                   ▼           ▼
┌───────┐  ┌───────┐           ┌───────┐  ┌───────┐  ┌───────┐
│ 8085  │  │  Z80  │           │ 6502  │  │ 65C02 │  │ 65816 │
│ CPU   │  │ CPU   │           │ CPU   │  │ CPU   │  │ CPU   │
└───────┘  └───────┘           └───────┘  └───────┘  └───────┘
```

### Assembler pipeline (CPU family/dialect)

Read this pipeline from top to bottom: each stage narrows a parsed instruction
from generic syntax into a family-specific form and finally into a concrete CPU
encoding.

#### Registry

- Families and CPUs are registered in Rust at startup.
- CPU names are case-insensitive and resolved via the registry.

#### Selection

- `.cpu <name>` selects the active CPU.
- There is **no `.dialect` directive**.
- Dialect mapping (when present) is selected by CPU default or family canonical dialect.

#### Encoding pipeline

1. Parse operands with the **family handler**.
2. Apply **dialect mapping** (mnemonic + operand rewrite).
3. Attempt **family pre-encode** (optional).
4. Resolve operands with the **CPU handler**.
5. Run **CPU validator** (trait exists, currently unused by CPUs).
6. Encode with **family handler**; fall back to **CPU handler** for extensions.

#### VM hierarchy bridge (v1)

See also:
- [VM Boundary & Protocol Specification (v1)](../vm-boundary-protocol-v1.md) (host/VM
  boundary + strictness rules)
- [VM Ultimate64 ABI Contract (v1)](../vm-ultimate64-abi-contract-v1.md) (constrained-runtime ABI for `*.opasm`)

- The VM runtime bridge provides host-facing target selection:
  - `set_active_cpu(cpu_id)`
  - `resolve_pipeline(cpu_id, dialect_override?)`
- Dialect override is host policy only; source still has **no `.dialect` directive**.
- The bridge validates override compatibility against family ownership + optional CPU allow-list.
- Dialect modules are rewrite-only surfaces; instruction encoding remains family/CPU owned.

#### VM runtime package source selection

`make build-vm-package` exports the built-in CPU support files to
`target/vm/cpu-support/`. Each family directory contains `common.opasm` and one
`.opasm` file per canonical CPU. The common file and each individual CPU file
must fit together within 384 KiB. To choose another root, run
`cargo run -p cli --bin build_vm_package -- --family-dir DIR`.

Use `opforge --package-path target/vm/cpu-support -i program.asm` to assemble
with the exported packages. The initial CPU comes from `--cpu` or the default
8085 profile. Each executed `.cpu` can load a new CPU file, and reached CPUs
in the same family reuse one family model.
An unbundled executable looks for `cpu-support/` beside itself, so the same
installation works from any working directory. `make vm-only-build-unbundled`
and `make vm-only-release-unbundled` build that directory beside the executable.
A program that selects its CPU in the source preamble can run with just the
common and CPU-specific files for the target it selects.

For Rust builds, `--opasm-package <FILE>` or `OPFORGE_OPASM_PACKAGE` selects one
explicit package. `make build-vm-runtime-artifact` produces a combined file
for tools that need a single package. `--package-path` takes precedence over
the environment variable. The high-level assembly and session APIs accept a
package file or family directory through the existing package path option.
Builds with `vm-runtime-opasm-artifact` also support
`target/vm/opforge-vm-runtime.opasm` when no installed directory is present.
Bundled builds continue to provide their built-in runtime packages.

The native executable uses the same `--cpu`, source `.cpu`, and `--package-path`
selection rules. Native packages live at `cpu-support/<family>/<cpu>.opn`
and include the CPU's dialects. Reached CPUs share their family's
`common.opn` dictionary during preparation. An embedded target takes precedence
over its external files. The A6000 release and self-host bundle includes
packages for all supported native families. The self-host source selects
68020. To upgrade a native deployment that used `.bin` package filenames,
rebuild the loader and regenerate its `.opn` package tree together using
the [native package builder](../../native/README.md).

- Runtime packages may carry optional [CPU execution properties (`CPEX`
  v2)](../cpu-execution-properties-v2.md), including canonical CPU word size, address
  bounds and data byte order. Earlier CPEX versions are rejected; regenerate packages
  with the current builder. Missing metadata remains explicit, and native numeric data
  emission requires it. This metadata transport alone does not add reservation behavior.
- Lower-level engine/editor helpers such as `libopforge::processing`,
  `editor_parse_line`, and `editor_route_line` do not broaden this into CLI-style
  fallback behavior.
- In `vm-runtime-only` mode, those helpers should be called with an explicit runtime
  model via the `*_with_model` entrypoints, or with the default artifact file present
  when `vm-runtime-opasm-artifact` is enabled.
- If neither an explicit model nor the default artifact is available, those helpers
  report an unavailable runtime model instead of generating or bundling one implicitly.

### VM boundary (certified families)

For certified families, the per-line assembly hot path uses VM contracts for
tokenization, parser envelope execution, expression parsing/evaluation, and
authoritative encode tables.

Expression work uses two named VM contracts:
- `EXVM` is the expression parser VM. It parses covered mathematical expression
  token ranges such as literals, symbols, grouping, operators, ternaries,
  ranges, lists, struct literals, member access, and index access.
- `EXPR` is the portable expression evaluator VM. It evaluates the compact
  expression program compiled from a parsed expression AST.

The parser VM (`PRVM`) still owns statement shapes and CPU-family operand
wrappers. When PRVM crosses into `EXVM`, it passes only the pure expression range
inside an operand. Immediate prefixes, m68k tuple/postincrement/predecrement
forms, register pairs, bitfield suffixes, long-indirect bracket forms, and other
operand-shape syntax remain outside `EXVM`. Calls and placeholders are retained
as explicit compatibility/out-of-scope value nodes; they are not covered `EXVM`
grammar and strict execution reports deterministic unsupported diagnostics for
them.

Canonical host/VM boundary and failure/strictness rules:
- [VM Boundary & Protocol Specification (v1)](../vm-boundary-protocol-v1.md)

### Layer responsibilities

These layers are intentionally separated so that syntax, CPU selection, and
byte emission can evolve without collapsing into one monolithic encoder.

**Assembler Core**
- File inclusion and preprocessing
- Output generation (listing files, hex files)
- Error collection and reporting
- Two-pass assembly coordination

**Generic Parser**
- Labels, directives, macros, scopes, expressions, comments
- Extracts instruction mnemonic + operand expressions
- Does **not** interpret addressing mode syntax

**Module Registry**
- Registers family and CPU handlers
- Resolves pipeline (family + CPU + dialect mapping)

**Family Handler**
- Parses family-common operand syntax
- Encodes family-common instructions
- Falls through to CPU handler for extensions

**CPU Handler**
- Resolves ambiguous operands
- Encodes CPU-specific instructions
- Validates CPU-specific constraints

### Hierarchical processing

1. Generic parser extracts mnemonic + operand expressions.
2. Family handler parses expressions into family operands.
3. Dialect mapping rewrites mnemonic/operands (if needed).
4. Family pre-encode (optional) attempts encoding from family operands.
5. CPU handler resolves ambiguous operands to CPU-specific operands and applies CPU validation.
6. Encode with family handler first; CPU handler encodes extensions when family returns `NotFound`.

### Family extensions

The tables below show the practical shape of family inheritance: a base family
defines the common forms, and richer CPUs widen the accepted syntax or mnemonic
set without changing the surrounding assembler model.

**MOS 6502 Family**

Operand syntax extensions:

| Syntax | 6502 (Base) | 65C02 (Extended) |
|--------|-------------|------------------|
| `#$20` | Immediate ✓ | Immediate ✓ |
| `$20` | Zero Page ✓ | Zero Page ✓ |
| `($20,X)` | Indexed Indirect ✓ | Indexed Indirect ✓ |
| `($20),Y` | Indirect Indexed ✓ | Indirect Indexed ✓ |
| `($20)` | ✗ Invalid | Zero Page Indirect ✓ |
| `($1234,X)` | ✗ Invalid | Absolute Indexed Indirect ✓ |

Instruction extensions:

| Instruction | 6502 (Base) | 65C02 (Extended) |
|-------------|-------------|------------------|
| `LDA` | ✓ All modes | ✓ All modes + ($zp) |
| `BRA` | ✗ | ✓ Branch Always |
| `PHX`, `PLX` | ✗ | ✓ Push/Pull X |
| `PHY`, `PLY` | ✗ | ✓ Push/Pull Y |
| `STP`, `WAI` | ✗ | ✓ Stop/Wait |
| `DEC A`/`INC A` | ✗ | ✓ Accumulator mode (`DEA`/`INA` aliases) |
| `BIT #imm`, `BIT zp,X`, `BIT abs,X` | ✗ | ✓ Extended BIT modes |
| `STZ` | ✗ | ✓ Store Zero |
| `TRB`, `TSB` | ✗ | ✓ Test and Reset/Set Bits |
| `BBSn`, `BBRn` | ✗ | ✓ Branch on Bit Set/Reset |
| `RMBn`, `SMBn` | ✗ | ✓ Reset/Set Memory Bit |

**MOS 6502 Family (65816 additions)**

Currently implemented 65816-specific additions:
- `BRL`, `JML`, `JSL`, `RTL`
- `JMP [$nnnn]` (alias for `JML [$nnnn]`)
- `REP`, `SEP`, `XCE`, `XBA`
- `PHB`, `PLB`, `PHD`, `PLD`, `PHK`, `TCD`, `TDC`, `TCS`, `TSC`
- `PEA`, `PEI`, `PER`, `COP`, `WDM`
- `MVN`, `MVP`
- operand forms: `d,S`, `(d,S),Y`, bracketed indirect (`[...]`, `[...,Y]`) for supported instructions
- runtime-state directives: see §3.11.2.1

**Intel 8080 Family**

Operand syntax extensions:

| Syntax | 8080/8085 (Base) | Z80 (Extended) |
|--------|------------------|----------------|
| `A`, `B`, `HL` | Register ✓ | Register ✓ |
| `(HL)` | Indirect ✓ | Indirect ✓ |
| `(IX+d)`, `(IY+d)` | ✗ | CB-prefix targets only ✓ (general forms not yet encoded) |

Instruction extensions:

The Z80 adds `DJNZ`, `JR` (with conditions), `EX`, `EXX`, block operations
(`LDI`, `LDIR`, etc.), bit operations (`BIT`, `SET`, `RES`), and shifts/rotates
including `SLL`. Z80-specific registers include `IX`, `IY`, `IXH`, `IXL`, `IYH`,
and `IYL`.

### Syntax dialects (8080 vs Z80)

This table is a reminder that opForge treats dialect differences as syntax
surface over a shared underlying instruction family. The byte encoding is the
same where the instruction semantics line up.

| Operation | 8080/8085 Dialect | Z80 Dialect | Opcode |
|-----------|-------------------|-------------|--------|
| Move register | `MOV A,B` | `LD A,B` | 78 |
| Move immediate | `MVI A,55h` | `LD A,55h` | 3E 55 |
| Load direct | `LDA 1234h` | `LD A,(1234h)` | 3A 34 12 |
| Store direct | `STA 1234h` | `LD (1234h),A` | 32 34 12 |
| Jump | `JMP 1000h` | `JP 1000h` | C3 00 10 |
| Jump if zero | `JZ 1000h` | `JP Z,1000h` | CA 00 10 |
| Call | `CALL 1000h` | `CALL 1000h` | CD 00 10 |
| Return | `RET` | `RET` | C9 |
| Add register | `ADD B` | `ADD A,B` | 80 |
| Add immediate | `ADI 10h` | `ADD A,10h` | C6 10 |

### Core abstractions

- **CpuType**: concrete processor (I8085, Z80, M6502, M65C02, M65816, M45GS02, M6809, HD6309)
- **CpuFamily**: processor family (Intel8080, MOS6502, Motorola6800)

### Handler traits (summary)

**FamilyHandler** provides:
- Operand parsing for family-common syntax
- Optional pre-encoding using family operands
- Instruction encoding for family-common mnemonics
- Register and condition code recognition

**CpuHandler** provides:
- Resolution of ambiguous operands to CPU-specific forms
- Instruction encoding for CPU-specific mnemonics
- Query methods for supported mnemonics

### Instruction resolution architecture

```
┌─────────────────────────────────────────────────────────────────┐
│                      Dialect Layer                               │
│  Maps dialect mnemonic → canonical mnemonic + operand transform │
│  Operates on family operands                                     │
└─────────────────────────────────────────────────────────────────┘
                  ↓
┌─────────────────────────────────────────────────────────────────┐
│            Family Pre-Encode (optional)                          │
│  (canonical mnemonic, family operands) → bytes or NotFound       │
└─────────────────────────────────────────────────────────────────┘
                  ↓
┌─────────────────────────────────────────────────────────────────┐
│           CPU Operand Resolution + Validation                    │
│  family operands → CPU operands (+ optional validator)           │
└─────────────────────────────────────────────────────────────────┘
                  ↓
┌─────────────────────────────────────────────────────────────────┐
│        Family Base Encoder (resolved operands)                   │
│  (canonical mnemonic, CPU operands) → bytes or NotFound          │
└─────────────────────────────────────────────────────────────────┘
                  ↓
┌─────────────────────────────────────────────────────────────────┐
│                  CPU Extension Encoder                           │
│  CPU-only mnemonics and encodings                                │
└─────────────────────────────────────────────────────────────────┘
```

### Module interfaces (summary)

```rust
pub trait FamilyModule: Send + Sync {
    fn family_id(&self) -> CpuFamily;
    fn family_cpu_id(&self) -> Option<CpuType> { None }
    fn family_cpu_name(&self) -> Option<&'static str> { None }
    fn cpu_names(&self, registry: &ModuleRegistry) -> Vec<String>;
    fn canonical_dialect(&self) -> &'static str;
    fn dialects(&self) -> Vec<Box<dyn DialectModule>>;
    fn handler(&self) -> Box<dyn FamilyHandlerDyn>;
}

pub trait CpuModule: Send + Sync {
    fn cpu_id(&self) -> CpuType;
    fn family_id(&self) -> CpuFamily;
    fn cpu_name(&self) -> &'static str;
    fn default_dialect(&self) -> &'static str;
    fn handler(&self) -> Box<dyn CpuHandlerDyn>;
    fn validator(&self) -> Option<Box<dyn CpuValidator>> { None }
}

pub trait DialectModule: Send + Sync {
    fn dialect_id(&self) -> &'static str;
    fn family_id(&self) -> CpuFamily;
    fn map_mnemonic(
        &self,
        mnemonic: &str,
        operands: &dyn FamilyOperandSet,
    ) -> Option<(String, Box<dyn FamilyOperandSet>)>;
}
```
