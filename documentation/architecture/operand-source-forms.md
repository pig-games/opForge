# Operand source forms

Operand source forms are package-owned rules for recognizing a structural form
inside one instruction operand. They let a package describe a source spelling
whose parsed expression is assembled from existing expression children. The
form does not select an instruction, validate its CPU/qualifier, bind registers,
or encode it; those responsibilities remain with the existing selector,
binding and encoding stages.

## Package metadata and lowering

The `OSFM` package chunk stores `OperandSourceFormDescriptor` records scoped to
family, CPU or dialect owners. A descriptor identifies a mnemonic, qualifier
match (`Any`, `Absent` or exact), operand ordinal and form. Forms are
`OuterSeparatedCall { separator, callee }` and `PostfixDirectionCall { callee }`.
Validation rejects invalid operands, form discriminators and overlapping selectors
within one owner scope.

For a resolved target, the active owner descriptors are canonicalized and
lowered once using the package's numeric name and qualifier dictionaries. The
same lowering and plan format feed host execution and native package serialization;
values use each consumer's selected identity domain. Name IDs
use the ordinary dictionary range, including zero; qualifier zero represents
absence, while exact qualifiers are encoded as their zero-based ID plus one.
The any-qualifier flag is separate and requires qualifier zero. Seeded native
packages preserve deterministic identity remapping. Exact source-form qualifiers also contribute
qualified-head acquisition dictionary entries, so their encoded IDs have the
same dictionary witnesses required by the native package reader. Explicit
aliases retain precedence; package production rejects an exact qualifier if
aliasing leaves it without an acquisition dictionary witness.

The Motorola 68000 family currently supplies seven any-qualifier rows: CAS2
operands 0, 1 and 2, plus operand 1 for DIVS, DIVU, DIVSL and DIVUL. Each maps
an outer colon to the existing dotted `.pair` call form.

## PRVM v1 wire contract

All multibyte values are big endian. The plan is `6 + 8N` bytes, for zero to 256
rows. It contains operation `0xaa`, a zero reserved byte, a u16 row count, the
rows below, then the existing two-byte publish/end marker `83 00`. Rows are
canonicalized and validated as a whole before matching.

| Row offset | Bytes | Meaning |
| --- | ---: | --- |
| 0 | 2 | Mnemonic dictionary ID |
| 2 | 1 | Qualifier encoding: zero absent, otherwise ID plus one |
| 3 | 1 | Operand ordinal (0–2) |
| 4 | 2 | Callee dictionary ID |
| 6 | 1 | Form discriminator: outer colon 5, optional directional postfix 24 |
| 7 | 1 | Bit 0 any qualifier; bit 1 dotted callee; other bits reserved |

The operation uses PRVM entry 13 and result kind 23. Its request is 114 bytes:
the common 106-byte PRVM prefix followed by mnemonic ID at 106, qualifier at 108,
operand at 109 and four reserved zero bytes at 110. It borrows the complete
selected operand as up to 256 existing 20-byte `TokenRecord` facets. Facets carry
lexical kind and half-open source offsets; lexeme and numeric fields are zero.
Opaque lexical atoms remain opaque facets, so punctuation inside a literal or
capsule cannot become a separator.

On a matching row, the service recognizes one outer separator while checking
balanced grouping delimiters. The existing 32-byte result descriptor (kind 23)
returns the whole token/source span, callee ID, separator token index and dotted
callee flag. The two child ranges exclude the separator and must both be
nonempty. A missing separator or context match returns no descriptor. Malformed
tokens, plans or matching structures fail without publishing a partial result.
Capacity is measured in bytes. The service does not parse child expressions;
callers pass each child through the existing wrapped-operand/expression parser.

For a directional row, a single trailing outer `<<` or `>>` is optional;
interior or repeated outer modifiers fail. The same result record sets bit 2
of its flags, stores the exclusive prefix token count in aux[1] and a signed
32-bit direction in aux[2] (0 absent, +1 left, -1 right). The source prefix is
parsed normally; the adapter synthesizes a numeric second argument. The
direction is a language-level quantity, not an instruction encoding. A CPU
package decides how to validate and encode it.

## Host and native responsibility

Rust compiles the active plan into the existing immutable resolved parser-route
payload, which already follows the CPU/dialect route-cache lifecycle. It does
not create a second operand-source cache or prepare a separate package for each
operand. During instruction operand parsing, the shared PRVM service recognizes
the form, then the existing expression parser parses both children and builds
the existing `Expr::Call`. Other family operand adapters remain available for
their separate syntaxes.

Native preparation checks demand for original names before reserving the
observation frame. A visitor still receives every operand in the service's
domain, including operands with no selected row. Without a visitor, an empty
plan needs no operand scratch. For a nonempty validated plan, PRVM can rule
out a mnemonic by numeric ID. In that case the adapter keeps the bounded raw
span and separator checks and skips building lexical facets and a request.
It uses the same token framing as the facet builder. The 256-byte packed
record bounds the token count even when every token is one byte.

Every potential match, uncertain plan length or visitor takes the full PRVM
v1 path. Only PRVM selects qualifiers, operand positions and forms. Successful
descriptors stage canonical call envelopes while preserving child bytes and
source provenance. The adapter checks aggregate growth against caller capacity
and the 256-byte record bound before publishing the complete record. A dotted
call adds seven packed bytes and an undotted call adds six. Directional
calls add six more for the comma and numeric argument, minus one when
consuming a postfix token. The active adapter
uses about 5.6 KiB of stack scratch, including the facet and staging buffers.
Existing register proofs and reference-policy masks operate on the resulting
offsets, and only existing projections can promote register candidates.

The native call-value projection reads a selected packed number only when
the entire bounded child is one number token. This covers the signed
direction argument generated by the surface adapter. The package value
program still checks and transforms it. Prepared expression capsules retain
their normal evaluator and reference observations. Unselected call arguments
remain syntax.

BS43 retains the operand-source plan offset and byte length at bytes 246
and 250. Expression paths begin on a four-byte boundary after the 266-byte
header. The operand-source plan uses the existing even-aligned program spans.
The native package reader validates its bounds and rows before execution.
The PRVM contract remains v1.

For expression paths, the scale terminal (operation 6) uses argument 0 to
require an explicit multiplication. Argument 1 (canonical path terminal
`si`) also accepts an unmultiplied leaf as an identity scale, returning zero
without scalar evaluation. Products still require a valid 1/2/4/8 factor and
retain scalar observations. The package pairs this projection with the
qualified-register predicate; no instruction or register spelling is
interpreted in the path evaluator. Both forms require parameter zero.

For a parenthesis step followed by tuple selection, a prepared scalar
immediately before the opening parenthesis counts as child zero.
`6(A0,D1.W*4)` and `(6,A0,D1.W*4)` therefore share the same child numbers.
The native path evaluator uses the bounded tuple selector for the prefix
form and the existing nested traversal for a leading parenthesis. The
package still supplies the register classes, scale and displacement rules.

The native binder reads the physical statement head selected by PRVM.
A dotted displacement such as `target.W` can be a package member before
the opening parenthesis or in the first slot inside it. The active package
must have a tuple projection for that head, qualifier, operand position,
field, item and arity. A whole-operand member rule alone cannot select a
tuple field. Exact register names keep priority. A visible declaration
for the full spelling, such as `Frame.w`, supplies its scalar value in
either position. The scope lookup allocates no identities. Nested source
names outside the package dictionary compile as scalar expressions,
preserving their fixups.

A later declaration of the exact dotted name also takes priority over an
inferred suffix. The host requests layout stabilization when an unresolved
suffix can change the instruction width and all following addresses. The
native binder retains both the full spelling and the possible base until
the lexical scope is complete. If the full name wins, identity remapping
marks the suffix in the prepared record. The tuple reader then selects
the scalar and advances past the entire member without resizing the
record. Otherwise the base and package field remain separate. An explicit
`(target).W` continues to request the package field.

The BS43 header adds an eight-byte identifier for the ordered spelling domain
at offset 254 and a four-byte dictionary capacity at offset 262. Both use
big-endian order. Packages generated together carry the same domain and capacity.
Only active package dictionaries supply instruction, operand and directive roles.

The [completion inventory](../plans/native-runtime-reset.md) records current
qualification. This reference defines the wire and responsibility boundaries.

### Syntax constructor observation

EXVM's opt-in native `MODE_SYNTAX=3` uses the unchanged request's
`Output`, `OutputBytes` and success-only `Used` fields for a bounded postfix
constructor tape. The Rust `parse_expression_syntax_tokens` backend runs the same
canonical grammar over token spans expressed as packed-view byte offsets. Neither
path evaluates expressions, binds references, promotes names or enforces builtin
call semantics. Callers supply a structure-preserving numeric syntax view before
ordinary preparation can fold it.

Each 12-byte big-endian event is `Kind:u8, Detail:u8, Arity:u16, Start:u16,
End:u16, NameStart:u16, NameEnd:u16`. Ranges are half-open offsets into that
view and must fit the 16-bit token domain. Kinds 1–16 are Identifier, Register,
Number, String, Placeholder, CurrentAddress, Unary, Binary, Ternary, Range, List,
Call, Struct, StructField, Index and Member. Unary/binary details use the existing
`ExvmOperatorKind`; range detail uses the existing inclusive/step flags; other
details are zero. Children precede their constructor in source order. Call heads,
member keys, struct type names and field keys are metadata name ranges rather
than identifier children; absent name ranges are zero. A field wrapper has one
value child. Grouping forwards its child without an event. Tuple and operand
wrapper construction remains at the existing caller boundary.

Composite event ranges cover their subtree, independently of the Rust AST's
operator diagnostic spans. The parser's current depth/construction limits apply;
capacity failure publishes `Used=0`, as do all failed parses. Bytes already written
into caller scratch are not published. Syntax events supply observations only;
text-category and name-uniqueness policy remain in their existing consumers.

The native workspace is 4,180 bytes (previously 3,376): 36 bytes of constructor
state, 512 bytes for token bounds in 64 fragment slots, and a 256-byte bounded
operator-offset stack. Sequence stack frames grow from 24 to 28 bytes. Normal
scalar/typed/field modes skip token-bound fragment copies, operator-offset
recording and event helper register saves. They still clear the larger state,
perform mode checks/no-op helper calls, and write small constructor discriminants
and envelope metadata. These are static costs, not a performance claim.

### Recursive name observation

The shared distinct/duplicate-name selector predicate uses original source
spelling. Rust visits Identifier/Register leaves in source order through List,
Tuple, Call arguments and Divide children; other constructors discard their
subtrees, and call heads do not contribute. Equality uses ASCII-casefolded
original spelling: SP and A7 remain different names even if their encoded values
coincide.

`prepare.name_observations` and Rust's `name_observation::Accumulator` reduce the
syntax tape without an AST, binding lookup or reference consumption. `begin`,
`add` and `finish` let the existing operand owner compose child expressions.
Each `add` starts a fresh constructor stack, accepts a packed-view base and a
KEEP/DISCARD decision, and rolls accumulated names back on failure. `observe`
remains the single-tape convenience. Spellings come from one borrowed original
lexical view; no name arena or callback survives that observation. Native caller
scratch is 1,300 bytes: 128 constructor summaries, up to 128 retained name spans,
and transient space for one child before ignored subtrees are discarded. It is
opt-in storage, separate from EXVM's workspace and normal preparation state.

Package projection kind 28 is `NameUniqueness { operand, expected_unique }` in the
existing 12-byte projection slot: Class=0, Literal=0/1, ValueProgram=$ffff and
Reserved=0. Both `duplicate_registerN` rejection roles and `distinct_registerN`
match inputs use it. Demand is the union of matching head/qualifier RoleInputs,
independent of which candidate eventually succeeds. A valid contradictory fact
can disprove a rejection conjunct; an unavailable fact supplies no such proof.
A matching duplicate rejection retains the existing terminal unsupported barrier,
rather than becoming a soft failed encoder followed by a later accepting row.

Canonical instructions optionally end with the four-byte typed token `$88,
ValidMask, DuplicateMask, Bytes=4`. Only bits0..2 are allowed; duplicate bits
must also be valid. No existing record flag, recipe handle or name identity is
repurposed. Recognition occurs at an existing token boundary, never by matching
bytes inside expression capsules. Append preflights record/capacity limits before
publication. Shared framing/reference/remap walkers validate and skip this
identity-free payload; ordinary record copies preserve it. Acquisition-only
closed templates do not carry this canonical tail.

The source collector captures original operand ranges through the existing
`operand_surface.lineWithVisitor` traversal before rewriting. It observes those
ranges after the adapter returns, using `prepare.syntax_view`, the same lexical
packing owner used by output text projection. This keeps adapter and observer
scratch lifetimes sequential. Transient facts feed `operand_binding.lineWithFacts`
and append after ordinary expression preparation; each source record and failure
clears them. Demanded template bodies retain the existing required raw-line recipe.
A wrapped operand is ignored by the predicate, whereas parentheses inside explicit
call arguments are grouping. Synthesized colon-call children use the existing
wrapped-operand boundary and one accumulating reducer, preserving cross-child
name equality without re-parsing rewritten calls. A directional envelope
observes only its original prefix; the synthesized numeric argument cannot
contribute an original spelling.

All 30 fresh native operand-source controls pass with the integrated candidate,
including all five formerly failing divide-pair positives, duplicate-name
rejections, fixed and substituted macro operands, inactive statements and fact
reset between calls. The direct collector component passes all 50 comparisons.
Broader combined qualification remains pending at this checkpoint. The frozen executable is 737,512 bytes, SHA-256
`681e7f5e5819566128741431141ca628999a529f4f24d2dcf6dc530be227ac83`.

The direct original-lexical collector component compares shared expression-parser
constructor semantics, including nested Divide/Add inside explicit `.pair(...)`
arguments. Bare suffix-parenthesis operands can instead enter the m68k family
postfix-tuple parser; `d0/(d1/d0)` and `d0+(d0/d0)` remain separate instruction
rejection controls. Component agreement does not establish that family frontier.
