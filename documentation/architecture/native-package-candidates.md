# BS55 instruction candidates

BS55 is the native capsule format for every AmigaOS target and host profile.
The [Rust builder](../../crates/opforge-asm/src/native_runtime_package.rs)
lowers one resolved CPU and dialect at a time. The
[native format](../../native/motorola68000/amigaos/packages/format.asm)
defines the fields. All multibyte integers are big-endian.

Embedded targets use complete capsules. An external BFA2 file contains
one compact capsule per dialect and uses the family's BCM1 dictionary.
The candidate region is identical in both representations and stays in the
retained `RuntimeBytes` prefix. Only the dictionary and subsequent preparation
data need different storage. Rebuild the CLI, runtime library and CPU support
files together. A mismatched capsule fails admission.

## Lookup and sharing

A candidate represents one possible encoding, diagnostic or rejection
in the resolver's original order. Candidates can share values without
sharing identity. Even two identical keys may have different owners,
priorities, guards or operand requirements. Never sort or deduplicate
the candidate slots themselves.

The first four bytes remain the search key. The regular matcher can compare
it with a single long load. Diagnostic rows still match name and qualifier
before testing arity and other predicates.

| Slot offset | Field | Stored value |
|---:|---|---|
| 0 | Name | 16-bit mnemonic ID |
| 2 | Qualifier | Encoded qualifier byte |
| 3 | Shape | Structural shape byte |
| 4 | Owner | Owner rank byte |
| 5 | Recipe | Recipe byte, including sequence 9 and diagnostic 10 |
| 6 | Detail | Zero-based 16-bit ID in the detail table |
| 8 | Inputs | 32-bit offset to stage IDs for a sequence, otherwise projection IDs |
| 12 | RoleInputs | 32-bit offset to the independent operand-role projection IDs |

The [serializer](../../crates/opforge-asm/src/native_runtime_package/candidate_tables.rs)
assigns IDs on first occurrence and compares all finalized bytes. For example,
the input lists `[A, B, A]` and `[B, A]` store just two projection descriptors.
Their ordered ID lists are `[0, 1, 0]` and `[1, 0]`. An identical list used
again can reuse the same offset. A change to a value program, branch flag
or operand class changes descriptor identity. A failed lowering cannot
publish a partially built candidate.

## Storage and bounds

The 310-byte header locates the following contiguous tables. Header offsets
and list offsets are relative to the beginning of the capsule. Each offset
or count in this directory occupies four bytes. Table counts are bounded
by 65,535 records. ID streams can contain more than 65,535 references.

| Header offset | Count field | Table | Record bytes |
|---:|---:|---|---:|
| 16 | 20 | Candidate slots | 16 |
| 24 | 28 | Registers | 6 |
| 32 | 36 | Program index | 12 |
| 270 | 274 | Details | 30 |
| 278 | 282 | Sequence stages | 12 |
| 286 | 290 | Projections | 12 |
| 294 | Ends at the offset in 298 | Stage IDs | 2 |
| 298 | Ends at the offset in 302 | Projection IDs | 2 |
| 302 | Ends at the offset in 306 | Exclusion lists | Variable |

The path arena starts at byte 312 after alignment. The candidate tables
follow the paths and masks. The exclusive end of the exclusions precedes
diagnostic text, program bodies and the remaining plans. If present,
the diagnostic pool starts at that end. Its offset is the long at 160.

| Detail offset | Contents |
|---:|---|
| 0, 2, 4 | Priority, program and input count, each a word |
| 6–9 | Width rank, unstable widening, excluded members and forms for the first two operands |
| 10, 12 | Mode and tuple classes |
| 14 | Exclusion-list offset, or zero. A list has a count word followed by operand/name word pairs |
| 18, 20 | Table program and one-based state guard, with zero meaning unguarded |
| 22, 23 | Third operand form and tuple class |
| 24 | One-based diagnostic offset, or zero |
| 26, 28 | Independent role count and reserved zero word |

A sequence stage holds its kind at byte 0, program at 2, input count at 4
and projection-ID stream offset at 8. Byte 1 and the word at 6 are reserved
zero. Zero is a valid record ID. Empty spans use count and offset zero.
Nonempty spans must fit their own stream. Each sequence uses 1–8 stages.
Projection and role spans have at most 16 entries.

## Native lifetime

[Package admission](../../native/motorola68000/amigaos/packages/candidate_validation.i)
checks ordered extents, alignment, IDs and spans before consumers borrow
a capsule. The loader owns the storage. Preparation reads the roles,
and layout uses the same IDs to read operands and apply fixups.
[Encoding](../../native/motorola68000/amigaos/assembler/layout/encoding.asm)
allocates a 52-byte scratch area on the stack. It binds a matching slot
and its detail there, so stage execution can modify the active program
without changing shared data. It never expands the complete candidate
table or selects a second executor. The VM contracts, target definitions
and host ABI stay unchanged.

See [package measurements](../performance/apollo-68080-package-growth.md)
for catalog sizes, validation and the limits of timing comparisons.
