# Operand projection semantics and storage

[BS55 storage](../architecture/native-package-candidates.md) shares immutable
projection records and ordered ID lists. It retains the fixed-descriptor
executor. The earlier array experiment below records its own baseline.

## Retained responsibilities

Fixed projection descriptors, expression paths and candidate syntax predicates
share existing compact raw/prepared operand storage and the expression executor.
They introduce no AST, raw-expression sidecar, source rereading or runtime cache.

The preparation family is 4,127 native lines, but most of it cannot disappear:
`prepare` also handles assignments, shared directives, data, loops and text;
`nested_operands`, `products`, `tuples`, wrappers, masks and shapes supply real
syntax/value services. Moving those services into opcode handlers earns no
code-reduction credit.

`operand_record_vm` constructs records from already-projected inputs. It is not
a parser or a replacement for those services. Rust production selection still
uses `semantic_plan_inputs` and expression-path logic in
[selector_encoding.rs](../../crates/opforge-vm/src/execution_model/selector_encoding.rs).
Mapping the 27 current numeric `Projection` variants is not proof of complete
Rust plan-language coverage. Target call-value/member paths, nonidentity scale,
named ranges and register-index transforms also occur there. No deletion of that
Rust implementation is included in the native budget below.

## Execution effects

A package-relative offset and count select an ordered span of 16-bit IDs.
Each ID names a 12-byte projection descriptor. Repeated IDs preserve repeated
uses. Constants need no source operand. Expression paths use their existing
bounded four-byte operations. References and programs
contain offsets and numeric package identities, never process pointers.

Refutation, raw register-role binding and prepared evaluation retain different
effects even where they share structural navigation. Their transient operands
and trial views remain borrowed; evaluation uses the existing scalar, identity
and placement-observation channels. There is no new per-record cursor or owner.

Three modes have deliberately different effects:

| Mode | Result and permitted effects |
| --- | --- |
| Refute | Disproven / Possible / Invalid. Syntax and package-name/class checks only; no scalar evaluation or publication. Possible does not authorize a candidate. |
| Bind | Proven / No proof / Invalid. Check raw scalar syntax, stage register-role changes in the private trial, then merge only a complete row proof. Never execute value transforms or evaluate scalars. |
| Evaluate | Success / Mismatch / Invalid, plus existing unresolved/identity/observation results. Evaluate prepared operands in program order; discard candidate outputs on failure, retain required placement observations from failed attempts. |

Keep role clauses separate from execution-input clauses. The same instruction
language does not make their purposes or ordering interchangeable. Binding reads
original identities even after an earlier trial promotion. Unproven products or
value-dependent paths publish nothing.

Candidate selection retains owner/priority order, mnemonic/qualifier checks,
shape discrimination and ordered state guards before refutation and unsupported
recipe handling. Binding intentionally does not use state/value acceptance as
permission to promote names. A first migration must preserve conservative
unsupported barriers. Stronger predicates can improve admission, but require an
explicit parity change and tests rather than a silent cleanup claim.

## Complete current projection mapping

Notation: S = exact scalar service; R = register class/qualifier; N = exact name
predicate returning zero; U = exact wrapper; T = bounded tuple selection. These
are shared operations backed by existing services, not deletion of those services.

| Projection variant(s) | Service requirements | Distinction to preserve |
| --- | --- | --- |
| Expression | Optional hash; S | Raw syntax only in Bind; optional branch-address identity in Evaluate |
| ScalarExpression | Scalar-root check; S | Exclude structured roots |
| ImmediateExpression | Required hash; S | Wrapper mandatory |
| IndirectValue | Scalar U; S | Exact compiled wrapper bounds |
| TargetExpression | Optional hash; target-presence terminal | Zero result; symbol/relocatable-target presence, capture and failure observations |
| AtomicTargetExpression | Optional hash; exact-target terminal | Exact symbol/PC rules; PC requires relocatable current section |
| TargetMember | Member(field); target/scalar terminal | Retain fixup identity and current match-stage admission limit |
| Register | R(class) | Trial promotion versus prepared class/index lookup |
| IndirectRegister | Parenthesized-name U; R | Exact six-byte prepared form |
| UpdatedIndirectRegister | Post-plus/pre-minus U; R | Package-selected update and exact seven-byte form |
| NamedRegister | N(name) | Unqualified identity; zero result |
| Member | Member(field); S | Exact numeric field and scalar observations |
| MemberShape | Member(field); zero | Never evaluate the base |
| TupleRegister, TupleQualifiedRegister | T; optional identity product; R | Exact arity/qualifier, identity factor 1; unproven raw products do not bind |
| TupleValue | T; S | Selected scalar, unresolved state and identity |
| TupleIdentityScale | T; strict identity product; emit 1 | Known 64-bit factor and right-first failure/unresolved barriers |
| TupleArity, TupleArityThree | Require and emit arity 2/3 | Preserve arity even when absent from flat scalar input ABI |
| TupleNamedRegister | Specialized scalar/name tuple; N | First scalar remains opaque |
| CallArgumentRegister, CallArgumentIndirectRegister | Call child; optional U; R | Bounded child; no added callee-name or exact-arity predicate |
| RegisterMask | Mask classes/shifts/reversal | Whole-mask proof after trial promotions; reuse mask parser |
| ExpressionPath | Existing containers/terminal | Current raw proof is unavailable; PATH factor choice differs from strict tuple identity |
| ValueProgram, RequiredValueProgram | Source program; post-transform | Current native admission and transform failure; Bind checks source syntax only |
| Constant | Literal terminal | Current native i32 admission; no operand required |

Do not merge strict tuple identity with PATH product-factor choice. The former
retains known nonmatch/unresolved barriers; the latter can choose the opposite
child of the first successful known scalar. Preserve 64-bit factor knowledge
before narrowing to the encoding ABI.

## Unsupported candidate gates

Refutation must cover exact root-name exclusions; indirect/update wrappers;
arbitrary/exact tuple arity; member/scalar/named-root incompatibility; known
nested-path forms; and scalar-first tuple register-class contradictions. Unknown,
qualified or incomplete shapes remain Possible. For downgraded sequences,
leading match predicates supply class/arity facts. A required TupleValue(item0)
in any stage may establish the scalar-first prerequisite for a leading tuple
register-class fact; current generation explicitly permits that necessary shape
proof. Arbitrary later/unknown stages provide no general permission to bypass an
unsupported ordering barrier. Contradictory exact arities are not wildcard arity.

## Broader VM disposition

A single projection program was reviewed but not selected for substantial native
simplification. The complete budget, including replacement handlers and callers,
was about 1,441 old lines versus 1,010–1,580 replacement lines: **139 lines growth
through 431 reduction**. Scalar, tuple/product, identity, shape/family-rank and
relocation services would remain. Moving them behind opcodes earns no deletion
credit. Additional dispatch has no measured runtime benefit. The broader
[quality assessment](native-structural-evolution.md#deferred-adversarial-decisions)
also retains the specialized effect policies: a common executor would add modes
and cross-stage coupling while the underlying services survive. Exact-array
sharing obtains the package saving without that redesign. Narrow structural
operations can still be shared when their effects are actually identical.

## Shared immutable array storage

The original BS40 experiment at `079e1f5d` measured these changes in the
68020 package. See [BS55 measurements](../performance/apollo-68080-package-growth.md)
for the current catalog.

| Item | Reference | Shared arrays |
| --- | ---: | ---: |
| Whole package | 478,010 B | 346,070 B |
| Logical projection-array references | 9,355 | 9,355 |
| Distinct stored arrays | 6,665 | 2,224 |
| Projection-array bytes | 211,860 B | 79,920 B |

The saving is **131,940 B (27.6% of the package)**. The 24,763 individual
descriptor references were never 24,763 separately stored records: role arrays
already shared storage. Storage budgets must count distinct physical spans.

Package generation interns exact finalized ordered arrays across roles, ordinary
execution and sequence-stage inputs. Operand, class, qualifier, arity, value
program and affine flags are part of the full compared bytes. Candidate arrays
and complete sequences validate privately before publication; rejected arrays
cannot leave a stale shared offset. Accepted output is append-only. Branch flags
are applied before interning. Native consumers read arrays and sequence execution
modifies only its private row copy. No native/schema change or runtime cache is
needed. The effective Rust production delta is three lines; focused tests cover
sharing order, rejection and flag isolation.

All 16 generated target/dialect packages preserve decoded logical contents after
relocating storage offsets. Full cold/warm 8 MiB self-host and separate peak-heap
comparisons pass; the heap saving is 131,944 B including eight-byte allocation
rounding. Runtime shows no consistent change. See the
[measurement status](native-performance-diagnosis.md) for exact inputs, timings,
accounting limits and qualification scope.

## Verification boundary

Keep candidate order, ambiguous register/value names, failed-row nonpublication,
tuple/product policy, unresolved values, affine relocations and failed-candidate
geometry observations unchanged. Preserve array bounds and immutable references.
Future changes still need exact live Rust comparisons and separate release
runtime and peak-heap measurements on identical inputs; full cold/warm native
qualification uses the maintained 8 MiB Workbench profile.

Current evidence is at `/private/tmp/opforge-projection-sharing-smduclqi`:
`package-comparison.json`, `candidate-array-inventory.json`, frozen packages,
executables, cases and `comparison-summary.json`. The read-only
`compare_packages.py` verifies all logical package regions while ignoring relocated
storage offsets. The preserved reference package is
`fnv1a64:e3001c55f9201d83`; the shared package is `fnv1a64:32d6387b2171b837`.
