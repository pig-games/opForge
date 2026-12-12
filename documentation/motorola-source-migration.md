# Migrating Motorola source one file at a time

Experimental PC edition slice, based on main at `632b4d8e0b1e1518d4656fc06ec7ed97100761b3`.
Start with a data file and compare the build after each change. From the repository root run

```sh
cargo build --locked --bin opforge --bin opforge-lsp
target/debug/opforge --no-env --cpu 68000 --syntax mot -i crates/opforge-cli/tests/mot/main.asm -b target/demo.bin --labels target/demo.labels
python3 -B tools/mot_to_opforge.py crates/opforge-cli/tests/mot/middle.i
```

The [preview](../tools/mot_to_opforge.py) writes a unified diff to stdout. Review it, change
the middle file in your project and keep building with the same flags. The example becomes

```asm
.syntax opforge
middle: .byte $56
        .include "leaf.i"
```

The caller and leaf can stay in their original notation. Once every file is converted,
drop `--syntax mot`. The tool also accepts a directory and visits `.s`, `.asm`, `.i` and
`.inc` in sorted order. Any blocker suppresses the entire preview and reports path, line
and reason on stderr. Run it on one file to narrow the review. The tool has no write
mode. It preserves UTF-8 comments, whitespace, line endings and the quoted path. It
declines other encodings, symlinks, unsafe string literals and unknown statements. Even an
instruction that assembles successfully can be outside this small conversion vocabulary.

## Selecting the grammar

Highest precedence first, the file's `.syntax mot` or `.syntax opforge` overrides
`--syntax mot|opforge`, then `OPFORGE_SYNTAX`, then the built-in `opforge` default.
The PC CLI validates the build default before loading files. A blank environment
value counts as absent. An explicit option supersedes even an invalid syntax variable.
Use `--no-env` to skip reading and validating all CLI configuration variables.
It leaves the OS environment, including PATH and developer instrumentation, alone.
`--cpu` overrides `OPFORGE_CPU`, and `.cpu` can still change the active CPU.
`-D NAME=value` overrides that name in comma-separated `OPFORGE_DEFINES`, ignoring case.

Allow blank lines and semicolon comments before the single optional header. A second,
invalid or late declaration is an error at the physical file and line. **Provisional
include rule** — every unmarked file starts with the build default. A caller's
override never leaks into the target or back to its caller. For the reverse migration,
leave the build default at `opforge` and mark each legacy file with `.syntax mot`.
Macro body lines retain the defining file's profile. An included file still chooses
its own profile, including when a macro requests it.

The profile does not select a CPU, package dialect or output. The compatibility
scanner runs only for an active 68000-family CPU and effective `mot` notation.
Selecting another CPU leaves its grammar intact. Shared opForge statements,
including `.module`, `.section`, `.output`, `.statement` and dotted directives,
remain available. Existing package rules still determine instructions and operands.
The AmigaOS package option `--dialect` selects that separate instruction dialect.

## Safe subset

| Input | Treatment |
|---|---|
| Indented `INCLUDE "gfx/data.i"` | Local to the physical source directory. Use ASCII letters, digits, dot, underscore, hyphen and slash. No empty, `.` or `..` components, escapes, assigns or search-path fallback. Rewrites to `.include`. |
| Indented `DC.B $12,34` or `tag: DC.B $12,34` | Unsigned decimal or dollar-hex bytes, optionally mixed with strings. No whitespace between items. Rewrites to `.byte`. Use ASCII identifiers and explicit colons for labels. |
| `msg: DC.B "A,B;C * D",0,'x;*'` | Single or double quotes enclosing nonempty printable ASCII, without backslashes or embedded matching quotes. Spaces, commas, semicolons and stars inside the quotes are data. Preserves the entire operand list. |
| Indented `EVEN` | No label or operands. Emits one zero byte at an odd address and nothing at an even address. Rewrites to `.fill byte, $ & 1, 0`. |
| Blank lines, standalone colon labels and semicolon comments | Preserved. Directive names are case insensitive. |
| Ordinary opForge source | Continues through existing handlers. The formatter and symbol navigation have no new legacy grammar. |

The default 68000 path already accepts undotted `DC.B/W/L`. The adapter adds no
duplicate data encoders. In `mot`, word and long forms deliberately require review.
A byte of 1 followed by `DC.W $1234` produced `01 12 34` with the pinned vasm defaults
and `01 00 12 34` with `-devpac`. Decide on padding and label placement explicitly.
The [vasm Motorola syntax manual](https://sun.hasenbraten.de/vasm/release/vasm.html#Mot-Syntax-Module)
also describes column-one labels, operand whitespace and the different meanings of
`*`. The prototype rejects column-one legacy directives, ambiguous label forms,
star comments and unquoted stars in legacy data. It does not reinterpret existing opForge expressions.

The alignment rule uses explicit zero emission. With `--fill ab`, opForge's `.align 2`
leaves an internal gap filled with `ab` and omits trailing padding from a raw binary.
The pinned vasm emits `00` in both positions. At offset 1, `mark: EVEN` places
`mark` at 2 in vasm while a label on the replacement would bind at 1. Put a label on
its own line after the padding if you need the aligned address. A standalone label
before `EVEN` binds before the padding in both tools. Escape handling also differs.
For `DC.B "A\n",0` the external assembler emitted `41 5c 6e 00` and an opForge
`.byte` substitution emitted `41 0a 00`. Review escapes, encodings and custom character maps.

Review DS/DCB, BSS, implicit alignment, CNOP, legacy macros and conditionals, SECTION/Chip RAM,
XDEF/XREF, Amiga assigns and include search order by hand. Verify that local paths
refer to the same files as in the original build. Check the original build options.
[ApolloDemo's pinned Makefile](https://github.com/WDrijver/ApolloCrossDev/blob/96bd2d8977670fc22787c208d732317d0167cb64/Projects/ApolloDemo/Makefile#L52-L107)
uses vasm Hunk objects and the GCC linker. Keep that stage for mixed C and assembly.
The raw binary comparison below establishes no linkable object equivalence.

## Editor and implementation

Set `opforgeLsp.defaultSyntax` to `mot` and `opforgeLsp.defaultCpu` to `68000` to
match the example. Set include paths and defines to match the build. The in-process
server uses explicit client configuration independently of the shell. Request a
quick fix on a supported line or **Convert selection to opForge notation** on a range.
The action works on touched lines in the current buffer, excluding an ending line
at column zero. It sends one UTF-16 token edit per rewrite in one versioned document
change. A blocked form disables the group. All supported replacements coexist with
legacy source, so the action never changes the header. Saving never converts source.

An existing `.statement EVEN` can expand before the family scanner sees an invocation.
The action conservatively declines possible template collisions, including statement
prefixes in the workspace index and local import aliases. This can block a fix when a
definition is out of scope. An unindexed caller can still supply definitions. The
Python preview works file by file without a symbol index. Check callers for shadowing
before applying its diff to a shared include.

The physical file reader tracks the header and records the profile on source origins.
The registry's optional family hook supplies the [68000 adapter](../crates/opforge-families/src/m68k/mot.rs).
It runs before active include acquisition, with the current CPU, after macro expansion.
An adapter can leave a supported spelling for the package, request a local include,
or supply a token replacement to the ordinary parser. A translated line skips the
prepared parse of its original spelling. All Motorola-specific choices stay in the family.
The editor uses the same scanner and the Python preview reads the same
[spelling and diagnostic table](../crates/opforge-families/src/m68k/mot_rules.tsv).
The scanners tokenize independently. Rust builders accept `.source_syntax(SourceSyntax::Mot)`.
Code constructing full Rust source option or engine request literals must supply the
new `syntax` field. Defaults stay unchanged. Acquired-source keys include origins.
Replacing a source map invalidates prepared lines and runtime parsing on a default
or per-line profile change. Configuration changes revalidate open editor buffers.

### AmigaOS follow-up

Design only. No native implementation or emulator result in this slice. Under
[native/motorola68000/amigaos](../native/motorola68000/amigaos/), parse flags in
`cli/arguments.asm` before reading native environment defaults. Merge explicit
arguments in `cli/entry.asm` and carry the resolved profile separately from the
package dialect through `assembler/api.asm` and `assembler/driver.asm`. Use native
DOS environment lookup for syntax, CPU and defines, honoring `--no-env` first.

Give each reader in `assembler/source/acquisition.asm` a fresh header state.
Keep declaration scanning and selected-line capture consistent. Retain the
profile on template origins through replay. Generate the small family table from
the same rules for the active package before `assembler/prepare/frontend.asm`.
Include effective profiles and rule identity in reuse checks for
`assembler/driver_prepared_store.i` and `assembler/modules/incremental_key.i`.
Validate dependencies including header changes before object reuse. Exercise
cold, warm and syntax-only changes with fresh guest completion and byte checks
before claiming parity. No changes to startup files or native package contracts.

## Reproduce the comparison

```sh
python3 -B tools/check_mot_project.py target/debug/opforge
python3 -B tools/check_mot_project.py target/debug/opforge --vasm "$(command -v vasmm68k_mot)"
python3 -B -m unittest discover -s tools -p 'test_mot*.py'
```

The second command is optional. It checks an external vasm 1.8g, Motorola syntax
3.13, SHA-256 `f9b30ed3c4bb7e0714da67bb3900e6536a5aec0fa1d8c45bd610e56db9b4fb32`,
using `-Fbin -m68000 -o FILE -L LIST main.asm` with and without `-devpac` in temporary
fixture copies. The opForge builds use `--no-env --cpu 68000 --fill ab`.
The [fixture](../crates/opforge-cli/tests/mot/main.asm) contributes two initial
bytes, one middle byte, one leaf byte and two final bytes. Expect
`12 34 56 78 9a bc` and offsets `start=0`, `middle=2`, `leaf=3`, `last=4`.
The check converts one temporary file per step and repeats the last build with
the built-in default.

The [string and padding fixture](../crates/opforge-cli/tests/mot_strings/main.asm)
starts with 15 bytes. Padding advances the next label to offset 16, the second
alignment emits nothing at 18, and a final zero follows the last character.
Expect `41 2c 42 3b 43 20 2a 20 44 00 78 3b 2a 2c ff 00 01 02 5a 00` with
`msg=0`, `base=16` and `last=18`. The checker uses distinct output files for
each assembler and step, and checks the converted source for idempotence.
