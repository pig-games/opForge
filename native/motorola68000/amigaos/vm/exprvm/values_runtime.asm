; Canonical typed expressions with immutable session-owned compound descriptors.
; @opforge-owner: opforge.vm.exprvm.values_runtime
	.module opforge.vm.exprvm.values_runtime
	.cpu 68020
	.use opforge.assembler.values.values as values
	.use opforge.assembler.values.records as records
	.use opforge.assembler.values.structs as structs
	.use opforge.assembler.symbols.bindings as bindings
	.use opforge.platform.memory as memory
	.use opforge.vm.exprvm.runtime as runtime
	.include "../../debug/telemetry_macros.i"
	.pub
STATUS_OK = 0
STATUS_MALFORMED = 1
STATUS_STORAGE = 2
STATUS_DEPTH = 3
; Scalar entry diagnostics preserve the compact/folding evaluator contract.
STATUS_MISSING_END = 51
STATUS_UNKNOWN_OPCODE = 52
STATUS_LITERAL_READ = 53
STATUS_LITERAL_DEPTH = 54
STATUS_REQUIRE_SCALAR = 55
STATUS_END_STACK = 56
MAX_DEPTH = 128
STEP_LIMIT = 65536
UNAVAILABLE_KIND = -1; private stack cell; never published as a values Kind
LEN_ID = 1
SPLIT_ID = 2
MODE_COMPACT_BIT = 0
MODE_ASSEMBLER_BIT = 1
MODE_SCALAR_BIT = 2
MODE_STABILITY_BIT = 3
MODE_BOTH_OBSERVATIONS_BIT = 4
MODE_SECTION_OFFSETS_BIT = 5
POSITION_OBSERVATION_POLICY_BIT = 0
SOURCE_AVAILABILITY_POLICY_BIT = 2
SOURCE_PROVISIONAL_POLICY_BIT = 3
POSITION_SEEN = 1
POSITION_UNSAFE = 2
Frame	.struct
Values	.long ?
Defined	.long ?
Count	.long ?
Pc	.long ?
High	.long ?
Owner	.long ?
Kind	.long ?
SectionIds	.long ?
CurrentSection	.word ?
Reserved	.word ?
Provenance	.long ?
.endstruct
FRAME_BYTES = Frame.Provenance+4
Cell	.struct
Low	.long ?
High	.long ?
Kind	.long ?
Provenance	.long ?
.endstruct
CELL_BYTES = 16
State	.struct
Unresolved	.long ?
Symbols	.long ?
Unstable	.long ?
Steps	.long ?
Operator	.long ?
Count	.long ?
Provenance	.long ?
Mode	.long ?
ArenaStart	.long ?
TypeOffset	.long ?
Nominal	.long ?
PositionObserved	.long ?
SectionOrigin	.long ?
.endstruct
STACK = State.SectionOrigin+4
SCALAR_WORK_BYTES = STACK+runtime.EXPRVM_STACK_CAPACITY*CELL_BYTES
PACKED = STACK+MAX_DEPTH*CELL_BYTES
WORK_BYTES = PACKED+MAX_DEPTH*values.FIELD_BYTES
	.section code, kind=code

; A0/D0=canonical program/bytes,A2=Frame (40 bytes). D0/CCR=status;
; D1=low,D2=unresolved,D3=kind (values.SCALAR through values.STRING_LIST),
; D4=symbol presence. Frame.Provenance receives section identity or -1 unsafe.
; Frame.High receives scalar high (zero for compounds). A0=after End on success.
; Preserves D5-D7/A1-A6. Scratch lives in Owner.Work, reserved once at entry;
; compound construction grows only Owner.Arena. No program/version selection state.
evaluate	.block
	moveq #0, d4
	bra.w evaluateMode
	.bend  ; evaluate

; Same ABI as evaluate; compact scalar literals/operators retain typed symbol cells.
; Compound defaults are projected by the shared arithmetic boundary.
evaluateCompact	.block
	moveq #1, d4
	bra.w evaluateMode
	.bend  ; evaluateCompact

; Same ABI as evaluate. Enforces assembler list scalar projections when built
; and absolute fields on a captured final struct instance. Raw evaluation
; retains unrestricted list shapes and projected scalar provenance.
evaluateAssembler	.block
	moveq #1<<MODE_ASSEMBLER_BIT, d4
	bra.w evaluateMode
	.bend  ; evaluateAssembler

; Allocation-free scalar execution. A1 points to SCALAR_WORK_BYTES caller
; scratch, A2=Frame; Owner is unused. Other inputs/results match evaluate.
; Scratch is even-aligned, writable and disjoint from Frame/program/tables.
; Frame.Values contains runtime.Value (Low/High) cells for both formats;
; callers transporting u32 values set High=0. Frame.Defined is byte per ID.
; Numeric symbols retain provisional values and report unresolved separately.
; Canonical scalar binary operands use runtime's native IDs, not dense typed IDs.
; Depth is eight; End must exactly exhaust the bounded program. Scalar failure
; returns partial D2/D4 observations and clears Frame.High; CCR reflects D0.
; Preserves D5-D7/A1-A6; clobbers D0-D4/A0 and caller scratch.
evaluateScalar	.block
	moveq #1<<MODE_SCALAR_BIT, d4
	bra.w evaluateMode
	.bend  ; evaluateScalar

; Same scalar ABI, with compact literal widths and arithmetic opcodes.
evaluateScalarCompact	.block
	moveq #(1<<MODE_SCALAR_BIT)|(1<<MODE_COMPACT_BIT), d4
	bra.w evaluateMode
	.bend  ; evaluateScalarCompact

; Assembly selection observations reuse the same interpreter and symbol reads.
; Same ABI as the corresponding ordinary entry, with D4=unstable rather than
; symbol presence. Unavailable values are unstable even without an epoch.
evaluateCompactStability	.block
	moveq #(1<<MODE_COMPACT_BIT)|(1<<MODE_STABILITY_BIT), d4
	bra.w evaluateMode
	.bend  ; evaluateCompactStability

evaluateAssemblerStability	.block
	moveq #(1<<MODE_ASSEMBLER_BIT)|(1<<MODE_STABILITY_BIT), d4
	bra.w evaluateMode
	.bend  ; evaluateAssemblerStability

evaluateScalarCompactStability	.block
	moveq #(1<<MODE_SCALAR_BIT)|(1<<MODE_COMPACT_BIT)|(1<<MODE_STABILITY_BIT), d4
	bra.w evaluateMode
	.bend  ; evaluateScalarCompactStability

; Stability ABI with D7=nonzero section origin. The caller supplies the
; offset PC. Only direct scalar labels of Frame.CurrentSection may be read.
evaluateCompactOffsets	.block
	moveq #(1<<MODE_COMPACT_BIT)|(1<<MODE_STABILITY_BIT)|(1<<MODE_SECTION_OFFSETS_BIT), d4
	bra.w evaluateMode
	.bend  ; evaluateCompactOffsets

evaluateAssemblerOffsets	.block
	moveq #(1<<MODE_ASSEMBLER_BIT)|(1<<MODE_STABILITY_BIT)|(1<<MODE_SECTION_OFFSETS_BIT), d4
	bra.w evaluateMode
	.bend  ; evaluateAssemblerOffsets

; D4 observation bits: bit0=symbol presence, bit1=instability.
evaluateCompactObservations	.block
	moveq #(1<<MODE_COMPACT_BIT)|(1<<MODE_STABILITY_BIT)|(1<<MODE_BOTH_OBSERVATIONS_BIT), d4
	bra.w evaluateMode
	.bend  ; evaluateCompactObservations

evaluateAssemblerObservations	.block
	moveq #(1<<MODE_ASSEMBLER_BIT)|(1<<MODE_STABILITY_BIT)|(1<<MODE_BOTH_OBSERVATIONS_BIT), d4
	bra.w evaluateMode
	.bend  ; evaluateAssemblerObservations

evaluateScalarCompactObservations	.block
	moveq #(1<<MODE_SCALAR_BIT)|(1<<MODE_COMPACT_BIT)|(1<<MODE_STABILITY_BIT)|(1<<MODE_BOTH_OBSERVATIONS_BIT), d4
	bra.w evaluateMode
	.bend  ; evaluateScalarCompactObservations

	.priv
evaluateMode	.block
	movem.l d5-d7/a1-a6, -(sp)
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_EXPRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_EXPRESSION_EVALUATOR
	bsr.w initialize
	bne.w failed
next
	addq.l #1, State.Steps(a3)
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	bne.w stepReady
	cmpi.l #STEP_LIMIT, State.Steps(a3)
	bhi.w malformed
stepReady
	; Record section observations before an operation can cancel provenance.
	; The private module producer opts in; ordinary evaluator behavior is zero.
	btst #POSITION_OBSERVATION_POLICY_BIT, Frame.Reserved+1(a6)
	beq.w observationReady
	tst.l d7
	beq.w observationReady
	bsr.w top
	tst.l Cell.Provenance(a1)
	beq.w observationReady
	tst.l State.PositionObserved(a3)
	bne.w observationReady
	move.l #POSITION_SEEN, State.PositionObserved(a3)
observationReady
	bsr.w byte
	bne.w missingEnd
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_EXPRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_EXPRESSION_EVALUATOR
	tst.l d1
	beq.w finish
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_LITERAL, d1
	beq.w canonicalLiteral
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_CURRENT_ADDR, d1
	beq.w pushPc
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_SYMBOL, d1
	beq.w symbol
	cmpi.b #runtime.EXPRVM_OPCODE_PUSH_STRING_LITERAL, d1
	bne.w afterStringOpcode
	; The compact byte-literal opcode shares this byte in its own mode.
	btst #MODE_COMPACT_BIT, State.Mode+3(a3)
	beq.w stringLiteral
afterStringOpcode
	cmpi.b #runtime.EXPRVM_OPCODE_APPLY_UNARY, d1
	beq.w unary
	cmpi.b #runtime.EXPRVM_OPCODE_APPLY_BINARY, d1
	beq.w binary
	cmpi.b #runtime.SELECT, d1
	beq.w select
	cmpi.b #runtime.EXPRVM_OPCODE_REQUIRE_SCALAR, d1
	beq.w scalar
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	bne.w compactOpcode
	cmpi.b #runtime.EXPRVM_OPCODE_BUILD_LIST, d1
	beq.w list
	cmpi.b #runtime.EXPRVM_OPCODE_BUILD_RANGE, d1
	beq.w range
	cmpi.b #runtime.EXPRVM_OPCODE_BUILD_STRUCT, d1
	beq.w structLiteral
	cmpi.b #runtime.EXPRVM_OPCODE_GET_MEMBER, d1
	beq.w member
	cmpi.b #runtime.EXPRVM_OPCODE_INDEX_VALUE, d1
	beq.w index
	cmpi.b #runtime.EXPRVM_OPCODE_CALL_BUILTIN, d1
	beq.w builtin
compactOpcode
	btst #MODE_COMPACT_BIT, State.Mode+3(a3)
	beq.w unknownOpcode
	cmpi.b #runtime.COMPACT_I8, d1
	beq.w compactByte
	cmpi.b #runtime.COMPACT_I16, d1
	beq.w compactWord
	cmpi.b #runtime.COMPACT_I32, d1
	beq.w compactLong
	cmpi.b #runtime.COMPACT_U32, d1
	beq.w compactUnsigned
	cmpi.b #runtime.COMPACT_I64, d1
	beq.w literal
	cmpi.b #runtime.COMPACT_NEGATE, d1
	beq.w compactNegate
	cmpi.b #runtime.COMPACT_ADD, d1
	beq.w compactAdd
	cmpi.b #runtime.COMPACT_SUBTRACT, d1
	beq.w compactSubtract
	cmpi.b #runtime.COMPACT_MULTIPLY, d1
	beq.w compactMultiply
unknownOpcode
	moveq #STATUS_UNKNOWN_OPCODE, d0
	bra.w scalarError
compactByte
	moveq #1, d2
	bsr.w literalAdmission
	bne.w literalReadError
	bsr.w push
	bne.w literalDepthError
	bsr.w byte
	bne.w malformed
	ext.w d1
	ext.l d1
	bra.w compactSigned
compactWord
	moveq #2, d2
	bsr.w literalAdmission
	bne.w literalReadError
	bsr.w push
	bne.w literalDepthError
	bsr.w wordLe
	bne.w malformed
	ext.l d1
	bra.w compactSigned
compactLong
	moveq #4, d2
	bsr.w literalAdmission
	bne.w literalReadError
	bsr.w push
	bne.w literalDepthError
	bsr.w longLe
	bne.w malformed
compactSigned
	move.l d1, Cell.Low(a1)
	moveq #0, d0
	tst.l d1
	bpl.w compactHigh
	moveq #-1, d0
compactHigh
	move.l d0, Cell.High(a1)
	bra.w next
compactUnsigned
	moveq #4, d2
	bsr.w literalAdmission
	bne.w literalReadError
	bsr.w push
	bne.w literalDepthError
	bsr.w longLe
	bne.w malformed
	move.l d1, Cell.Low(a1)
	clr.l Cell.High(a1)
	bra.w next
compactNegate
	moveq #1, d6
	moveq #runtime.EXPRVM_UNARY_MINUS, d1
	bra.w arithmeticKnown
compactAdd
	moveq #runtime.EXPRVM_BINARY_ADD, d1
	bra.w compactBinary
compactSubtract
	moveq #runtime.EXPRVM_BINARY_SUBTRACT, d1
	bra.w compactBinary
compactMultiply
	moveq #runtime.EXPRVM_BINARY_MULTIPLY, d1
compactBinary
	moveq #2, d6
	bra.w arithmeticKnown
stringLiteral
	bsr.w wordLe
	bne.w malformed
	move.l a5, d0
	sub.l a4, d0
	cmp.l d1, d0
	blo.w malformed
	move.l d1, d6
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	bne.w numericString
	movea.l Frame.Owner(a6), a0
	movea.l a4, a1
	move.l d6, d0
	jsr values.storeString
	tst.l d0
	bne.w storage
	adda.l d6, a4
	move.l d1, d6
	bsr.w push
	bne.w literalDepthError
	move.l d6, Cell.Low(a1)
	clr.l Cell.High(a1)
	move.l #values.STRING, Cell.Kind(a1)
	bra.w next
numericString
	movea.l a4, a0
	jsr runtime.evaluateString
	tst.l d0
	bne.w malformed
	adda.l d6, a4
	move.l d1, d6
	bsr.w push
	bne.w literalDepthError
	move.l d6, Cell.Low(a1)
	clr.l Cell.High(a1)
	bra.w next

canonicalLiteral
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	beq.w literal
	btst #MODE_COMPACT_BIT, State.Mode+3(a3)
	bne.w unknownOpcode
literal
	moveq #8, d2
	bsr.w literalAdmission
	bne.w literalReadError
	bsr.w push
	bne.w literalDepthError
	bsr.w longLe
	bne.w malformed
	move.l d1, Cell.Low(a1)
	bsr.w longLe
	bne.w malformed
	move.l d1, Cell.High(a1)
	bra.w next
pushPc
	bsr.w push
	bne.w depth
	move.l Frame.Pc(a6), Cell.Low(a1)
	clr.l Cell.High(a1)
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	bne.w next
	moveq #0, d0
	move.w Frame.CurrentSection(a6), d0
	move.l d0, Cell.Provenance(a1)
	bne.w next
	; A private interface has no section. Its ambient PC is still an address
	; observation, never an immutable absolute value; ordinary mode is unchanged.
	btst #POSITION_OBSERVATION_POLICY_BIT, Frame.Reserved+1(a6)
	beq.w next
	move.l #POSITION_UNSAFE, State.PositionObserved(a3)
	bra.w next
symbol
	bsr.w wordLe
	bne.w malformed
	cmp.l Frame.Count(a6), d1
	bhs.w malformed
	move.l d1, d6
	moveq #1, d0
	move.l d0, State.Symbols(a3)
	bsr.w observeStability
	bne.w malformed
	btst #SOURCE_PROVISIONAL_POLICY_BIT, Frame.Reserved+1(a6)
	beq.w symbolReady
	movea.l Frame.Owner(a6), a0
	move.l d6, d1
	jsr values.getSourceReady
	bne.w malformed
	tst.l d2
	bne.w symbolReady
	bsr.w push
	bne.w depth
	move.l #1, State.Unresolved(a3)
	clr.l Cell.Low(a1)
	clr.l Cell.High(a1)
	bra.w next
symbolReady
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	bne.w scalarSymbol
	bsr.w push
	bne.w depth
	movea.l Frame.Owner(a6), a0
	move.l d6, d1
	jsr bindings.declaration
	tst.l d0
	bne.w malformed
	cmpi.l #bindings.ACTIVE, d2
	bne.w unavailableSymbol
	; A retained proxy plan owns resolution even if a previous traversal left
	; a numeric cell. Select its actual declaration before availability/kind.
	move.l a1, -(sp)
	jsr bindings.getBinding
	movea.l (sp)+, a1
	cmpi.l #values.BOUNDS, d0
	beq.w ordinarySymbol
	tst.l d0
	bne.w malformed
	tst.l State.SectionOrigin(a3)
	bne.w malformed
	bsr.w bindingSymbol
	tst.l d0
	beq.w next
	cmpi.l #values.BOUNDS, d0
	bne.w malformed
	bra.w unavailableSymbol
ordinarySymbol
	movea.l Frame.Defined(a6), a2
	move.l a2, d0
	beq.w malformed
	tst.b 0(a2, d6.l)
	bne.w kind
	bra.w unavailableSymbol
kind
	movea.l Frame.Owner(a6), a0
	move.l d6, d1
	jsr values.getKind
	tst.l d0
	bne.w malformed
	cmpi.l #values.STRING_LIST, d2
	bhi.w malformed
	move.l d2, Cell.Kind(a1)
	tst.l d2
	bne.w symbolCell
	movea.l Frame.Defined(a6), a2
	tst.b 0(a2, d6.l)
	beq.w unresolved
symbolCell
	movea.l Frame.Defined(a6), a2
	tst.b 0(a2, d6.l)
	beq.w symbolValues
	movea.l Frame.SectionIds(a6), a2
	move.l a2, d0
	beq.w symbolValues
	moveq #0, d0
	move.b 0(a2, d6.l), d0
	move.l d0, Cell.Provenance(a1)
symbolValues
	tst.l Cell.Kind(a1)
	beq.w symbolScalar
	clr.l Cell.Provenance(a1)
symbolScalar
	movea.l Frame.Values(a6), a2
	move.l a2, d0
	beq.w malformed
	lsl.l #3, d6
	move.l 0(a2, d6.l), Cell.Low(a1)
	move.l 4(a2, d6.l), Cell.High(a1)
	tst.l State.SectionOrigin(a3)
	bne.w symbolOffset
	tst.l Cell.Kind(a1)
	beq.w next
	tst.l Cell.High(a1)
	bne.w malformed
	cmpi.l #records.TYPED_LIST, Cell.Kind(a1)
	blo.w legacyCompound
	jsr records.validateCell
	tst.l d0
	bne.w malformed
	bra.w next
legacyCompound
	; Compound aliases must name a complete immutable descriptor.
	move.l Cell.Low(a1), d1
	jsr values.compoundLength
	tst.l d0
	bne.w malformed
	bra.w next
symbolOffset
	; Use the declaration's provenance before an operator can erase it.
	tst.l Cell.Kind(a1)
	bne.w malformed
	tst.l Cell.High(a1)
	bne.w malformed
	moveq #0, d0
	move.w Frame.CurrentSection(a6), d0
	beq.w malformed
	cmp.l Cell.Provenance(a1), d0
	bne.w malformed
	move.l State.SectionOrigin(a3), d0
	sub.l d0, Cell.Low(a1)
	bcs.w malformed
	bra.w next
unresolved
	clr.l Cell.Low(a1)
	clr.l Cell.High(a1)
	bra.w next
scalarSymbol
	movea.l Frame.Defined(a6), a2
	tst.b 0(a2, d6.l)
	bne.w scalarDefined
	move.l #1, State.Unresolved(a3)
scalarDefined
	btst #MODE_COMPACT_BIT, State.Mode+3(a3)
	beq.w scalarValues
	tst.b 0(a2, d6.l)
	bmi.w malformed
scalarValues
	movea.l Frame.Values(a6), a2
	lsl.l #3, d6
	; A bare scalar reference needs only its live cell. Identity, epoch,
	; provisional status and compact availability were checked above.
	; Fuse End only for a complete one-symbol program with an empty stack.
	cmpi.l #1, State.Steps(a3)
	bne.w stacked
	move.l a5, d0
	sub.l a4, d0
	cmpi.l #1, d0
	bne.w stacked
	cmpi.b #runtime.EXPRVM_OPCODE_END, (a4)
	bne.w stacked
	addq.l #1, a4
	addq.l #1, State.Steps(a3)
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_EXPRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_EXPRESSION_EVALUATOR
	move.l runtime.Value.Low(a2, d6.l), d1
	move.l runtime.Value.High(a2, d6.l), Frame.High(a6)
	moveq #0, d3
	bra.w publish
stacked
	bsr.w push
	bne.w depth
	move.l runtime.Value.Low(a2, d6.l), Cell.Low(a1)
	move.l runtime.Value.High(a2, d6.l), Cell.High(a1)
	bra.w next
unavailableSymbol
	move.l #1, State.Unresolved(a3)
	clr.l Cell.Low(a1)
	clr.l Cell.High(a1)
	clr.l Cell.Provenance(a1)
	move.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	bra.w next
scalar
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	beq.w scalarTop
	btst #MODE_COMPACT_BIT, State.Mode+3(a3)
	bne.w unknownOpcode
	cmpi.l #1, d7
	bne.w requireScalarError
scalarTop
	bsr.w top
	bne.w malformed
	bsr.w project
	bne.w malformed
	bra.w next
select
	cmpi.l #3, d7
	blo.w malformed
	bsr.w top
	suba.l #2*CELL_BYTES, a1
	; Project only the condition, including nested record defaults. Branch
	; cells retain their kind, descriptor offset and section provenance.
	move.l #MAX_DEPTH, d6
condition
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	beq.w unavailableSelect
	bsr.w project
	bne.w malformed
	tst.l Cell.Kind(a1)
	beq.w truth
	subq.l #1, d6
	beq.w malformed
	bra.w condition
truth
	btst #POSITION_OBSERVATION_POLICY_BIT, Frame.Reserved+1(a6)
	beq.w conditionReady
	tst.l Cell.Provenance(a1)
	beq.w conditionReady
	move.l #POSITION_UNSAFE, State.PositionObserved(a3)
conditionReady
	lea CELL_BYTES(a1), a2
	move.l Cell.Low(a1), d0
	or.l Cell.High(a1), d0
	bne.w selected
	adda.l #CELL_BYTES, a2
selected
	move.l Cell.Low(a2), Cell.Low(a1)
	move.l Cell.High(a2), Cell.High(a1)
	move.l Cell.Kind(a2), Cell.Kind(a1)
	move.l Cell.Provenance(a2), Cell.Provenance(a1)
	subq.l #2, d7
	bra.w next
unavailableSelect
	subq.l #2, d7
	bra.w unavailableSymbol
unary
	moveq #1, d6
	bra.w arithmetic
binary
	moveq #2, d6
arithmetic
	bsr.w byte
	bne.w malformed
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	beq.w canonicalIds
	cmpi.l #2, d6
	bne.w arithmeticKnown
	cmpi.b #runtime.EXPRVM_TERNARY_SELECT, d1
	beq.w select
	bra.w arithmeticKnown
canonicalIds
	btst #MODE_COMPACT_BIT, State.Mode+3(a3)
	bne.w arithmeticKnown
	cmpi.l #2, d6
	bne.w arithmeticKnown
	; Canonical typed operands have Rust's dense binary IDs. The internal
	; scalar calculator consumes the compact/native IDs; provenance shares
	; that calculator boundary after this one bounded translation.
	cmpi.l #runtime.CAN_BINARY_COUNT, d1
	bhs.w malformed
	lea CanonicalBinaryMap, a0
	move.b 0(a0, d1.l), d1
arithmeticKnown
	move.l d1, State.Operator(a3)
	cmp.l d6, d7
	blo.w malformed
	bsr.w top
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	beq.w unavailableArithmetic
	cmpi.l #2, d6
	bne.w arithmeticOperands
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind-CELL_BYTES(a1)
	beq.w unavailableArithmetic
arithmeticOperands
	cmpi.l #2, d6
	bne.w numericOperands
	cmpi.l #values.STRING, Cell.Kind(a1)
	bne.w numericOperands
	cmpi.l #values.STRING, Cell.Kind-CELL_BYTES(a1)
	bne.w numericOperands
	cmpi.l #runtime.EXPRVM_BINARY_EQ, State.Operator(a3)
	beq.w stringCompare
	cmpi.l #runtime.EXPRVM_BINARY_NE, State.Operator(a3)
	beq.w stringCompare
numericOperands
	bsr.w project
	bne.w malformed
	cmpi.l #2, d6
	bne.w provenance
	suba.l #CELL_BYTES, a1
	bsr.w project
	adda.l #CELL_BYTES, a1
	tst.l d0
	bne.w malformed
provenance
	bsr.w arithmeticProvenance
prepare
	move.l d6, -(sp)  ; arity outlives the shared operator scratch register
	cmpi.l #2, d6
	bne.w applyUnary
	move.l Cell.High(a1), d0
	move.l Cell.Low(a1), d1
	move.l Cell.High-CELL_BYTES(a1), d2
	move.l Cell.Low-CELL_BYTES(a1), d3
	move.l State.Operator(a3), d6
	jsr runtime.applyBinary64
	bra.w arithmeticChecked
applyUnary
	move.l Cell.High(a1), d2
	move.l Cell.Low(a1), d3
	move.l State.Operator(a3), d6
	jsr runtime.applyUnary64
arithmeticChecked
	move.l (sp)+, d6
	tst.l d0
	bne.w malformed
	cmpi.l #2, d6
	bne.w arithmeticResult
	subq.l #1, d7
arithmeticResult
	bsr.w top
	move.l d3, Cell.Low(a1)
	move.l d2, Cell.High(a1)
	move.l State.Provenance(a3), Cell.Provenance(a1)
	bra.w next
unavailableArithmetic
	cmpi.l #2, d6
	bne.w unavailableSymbol
	subq.l #1, d7
	bsr.w top
	bra.w unavailableSymbol
list
	bsr.w wordLe
	bne.w malformed
	cmp.l d7, d1
	bhi.w malformed
	move.l d1, State.Count(a3)
	clr.l State.Operator(a3)
	move.l d7, d6
	sub.l d1, d6
	move.l d6, d0
	mulu.w #CELL_BYTES, d0
	lea STACK(a3), a1
	adda.l d0, a1
	lea PACKED(a3), a2
	move.l d1, d5
	beq.w append
	bsr.w unavailableChildren
	bne.w unavailableAggregate
classify
	tst.l Cell.Provenance(a1)
	bne.w typedList
	tst.l Cell.Kind(a1)
	bne.w typedList
	adda.l #CELL_BYTES, a1
	subq.l #1, d5
	bne.w classify
	move.l d6, d0
	mulu.w #CELL_BYTES, d0
	lea STACK(a3), a1
	adda.l d0, a1
	move.l State.Count(a3), d5
pack
	move.l Cell.Low(a1), (a2)+
	move.l Cell.High(a1), (a2)+
	adda.l #CELL_BYTES, a1
	subq.l #1, d5
	bne.w pack
append
	movea.l Frame.Owner(a6), a0
	lea PACKED(a3), a1
	move.l State.Count(a3), d0
	move.l d0, d1
	lsl.l #3, d1
	jsr values.appendList
	bra.w listReady
typedList
	btst #MODE_ASSEMBLER_BIT, State.Mode+3(a3)
	beq.w typedAppend
	bsr.w listProjection
	bne.w malformed
typedAppend
	; Work storage never aliases Arena; child descriptors remain owner offsets.
	move.l d6, d0
	mulu.w #CELL_BYTES, d0
	lea STACK(a3), a1
	adda.l d0, a1
	movea.l Frame.Owner(a6), a0
	move.l #records.TYPED_LIST, State.Operator(a3)
	move.l State.Count(a3), d0
	move.l d0, d1
	lsl.l #4, d1
	jsr records.appendList
listReady
	tst.l d0
	bne.w storage
	move.l d6, d7
	bsr.w push
	bne.w depth
	move.l d2, Cell.Low(a1)
	clr.l Cell.High(a1)
	move.l #values.LIST, Cell.Kind(a1)
	tst.l State.Operator(a3)
	beq.w next
	move.l #records.TYPED_LIST, Cell.Kind(a1)
	bra.w next
structLiteral
	; Resolve the nominal schema through the same typed symbol table as aliases.
	bsr.w wordLe
	bne.w malformed
	cmp.l Frame.Count(a6), d1
	bhs.w malformed
	move.l d1, d6
	moveq #1, d0
	move.l d0, State.Symbols(a3)
	bsr.w observeStability
	bne.w malformed
	movea.l Frame.Defined(a6), a0
	move.l a0, d0
	beq.w malformed
	tst.b 0(a0, d6.l)
	beq.w replaySchema
	movea.l Frame.Owner(a6), a0
	jsr values.getKind
	tst.l d0
	bne.w malformed
	cmpi.l #structs.TYPE, d2
	bne.w malformed
	movea.l Frame.Values(a6), a1
	move.l a1, d0
	beq.w malformed
	lsl.l #3, d6
	tst.l runtime.Value.High(a1, d6.l)
	bne.w malformed
	move.l runtime.Value.Low(a1, d6.l), d1
	bra.w schemaReady
replaySchema
	; Pruned code does not execute its declaration. Only preparation-certified
	; nominal metadata may be copied, without publishing a symbol or owner.
	movea.l Frame.Owner(a6), a0
	move.l d6, d1
	jsr structs.materializeNominal
	tst.l d0
	bne.w malformed
	move.l d2, d1
schemaReady
	move.l d1, State.TypeOffset(a3)
	move.l d1, d0
	jsr records.validate
	tst.l d0
	bne.w malformed
	jsr values.view
	tst.l d0
	bne.w malformed
	cmpi.l #structs.TYPE, values.StructRecord.Kind(a1)
	bne.w malformed
	move.l values.StructRecord.Nominal(a1), State.Nominal(a3)
	move.l values.StructRecord.Count(a1), d5
	bsr.w wordLe
	bne.w malformed
	cmp.l d5, d1
	bne.w malformed
	cmp.l d7, d1
	bhi.w malformed
	move.l d1, State.Count(a3)
	move.l d7, d6
	sub.l d1, d6
	move.l d6, d0
	mulu.w #CELL_BYTES, d0
	lea STACK(a3), a1
	adda.l d0, a1
	lea PACKED(a3), a2
	clr.l State.Operator(a3)  ; unresolved children defer the complete constructor
	tst.l d5
	beq.w structAppend
structField
	bsr.w wordLe
	bne.w malformed
	move.l d1, values.Field.Member(a2)
	; Membership plus exact count and constructor uniqueness proves completeness.
	movem.l d2-d5/a1-a2, -(sp)
	movea.l Frame.Owner(a6), a0
	move.l State.TypeOffset(a3), d0
	jsr structs.member
	movem.l (sp)+, d2-d5/a1-a2
	tst.l d0
	bne.w malformed
	move.l #MAX_DEPTH, d2
structProjection
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	beq.w unavailableField
	bsr.w project
	bne.w malformed
	tst.l Cell.Kind(a1)
	beq.w structScalar
	subq.l #1, d2
	beq.w malformed
	bra.w structProjection
structScalar
	move.l Cell.Low(a1), values.Field.Value+values.Cell.Low(a2)
	move.l Cell.High(a1), values.Field.Value+values.Cell.High(a2)
	clr.l values.Field.Value+values.Cell.Kind(a2)
	move.l Cell.Provenance(a1), values.Field.Value+values.Cell.Provenance(a2)
	bra.w nextField
unavailableField
	move.l #1, State.Operator(a3)
nextField
	adda.l #CELL_BYTES, a1
	adda.l #values.FIELD_BYTES, a2
	subq.l #1, d5
	bne.w structField
structAppend
	tst.l State.Operator(a3)
	bne.w unavailableAggregate
	movea.l Frame.Owner(a6), a0
	lea PACKED(a3), a1
	move.l State.Nominal(a3), d0
	move.l State.Count(a3), d1
	move.l d1, d3
	mulu.w #values.FIELD_BYTES, d3
	jsr structs.appendLiteral
	tst.l d0
	beq.w structReady
	cmpi.l #values.STORAGE, d0
	beq.w storage
	bra.w malformed
structReady
	move.l d6, d7
	bsr.w push
	bne.w depth
	move.l d2, Cell.Low(a1)
	clr.l Cell.High(a1)
	move.l #structs.LITERAL, Cell.Kind(a1)
	bra.w next
range
	bsr.w byte
	bne.w malformed
	cmpi.l #3, d1
	bhi.w malformed
	move.l d1, State.Operator(a3)
	moveq #2, d5
	btst #0, d1
	beq.w rangeCount
	addq.l #1, d5
rangeCount
	cmp.l d7, d5
	bhi.w malformed
	move.l d7, d6
	sub.l d5, d6
	move.l d6, d0
	mulu.w #CELL_BYTES, d0
	lea STACK(a3), a1
	adda.l d0, a1
	lea PACKED(a3), a2
	move.l d5, State.Count(a3)
	bsr.w unavailableChildren
	bne.w unavailableAggregate
rangePairs
	tst.l Cell.Provenance(a1)
	bne.w malformed
	tst.l Cell.Kind(a1)
	bne.w malformed
	move.l Cell.Low(a1), (a2)+
	move.l Cell.High(a1), (a2)+
	adda.l #CELL_BYTES, a1
	subq.l #1, d5
	bne.w rangePairs
	movea.l Frame.Owner(a6), a0
	lea PACKED(a3), a1
	move.l State.Operator(a3), d0
	move.l State.Count(a3), d1
	lsl.l #3, d1
	jsr values.appendRange
	tst.l d0
	bne.w malformed
	move.l d6, d7
	bsr.w push
	bne.w depth
	move.l d2, Cell.Low(a1)
	clr.l Cell.High(a1)
	move.l #values.RANGE, Cell.Kind(a1)
	bra.w next
unavailableAggregate
	; Consume the operands without publishing a descriptor containing unknown
	; kinds. The program's member/constructor envelopes were still validated.
	move.l d6, d7
	bsr.w push
	bne.w depth
	bra.w unavailableSymbol
member
	bsr.w wordLe
	bne.w malformed
	move.l d1, d6
	bsr.w top
	bne.w malformed
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	beq.w next  ; defer only this unresolved member base, never unrelated cells
	move.l Cell.Low(a1), d0
	move.l d6, d1
	movea.l Frame.Owner(a6), a0
	cmpi.l #records.ADDRESS_RECORD, Cell.Kind(a1)
	beq.w addressMember
	cmpi.l #structs.TYPE, Cell.Kind(a1)
	beq.w structMember
	cmpi.l #structs.LITERAL, Cell.Kind(a1)
	bne.w malformed
structMember
	jsr structs.member
	bra.w recordResult
addressMember
	jsr records.member
	bra.w recordResult
index
	cmpi.l #2, d7
	blo.w malformed
	bsr.w top
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	beq.w unavailableIndex
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind-CELL_BYTES(a1)
	beq.w unavailableIndex
	bsr.w project
	bne.w malformed
	tst.l Cell.High(a1)
	bne.w malformed
	tst.l Cell.Provenance(a1)
	bne.w malformed
	cmpi.l #values.STRING_LIST, Cell.Kind-CELL_BYTES(a1)
	beq.w stringListIndex
	cmpi.l #values.STRING, Cell.Kind-CELL_BYTES(a1)
	beq.w stringIndex
	cmpi.l #records.TYPED_LIST, Cell.Kind-CELL_BYTES(a1)
	beq.w typedIndex
	tst.l Cell.Kind-CELL_BYTES(a1)
	beq.w malformed
	cmpi.l #values.RANGE, Cell.Kind-CELL_BYTES(a1)
	bhi.w malformed
	move.l Cell.Low(a1), d2
	move.l Cell.High(a1), d3
	move.l Cell.Low-CELL_BYTES(a1), d1
	movea.l Frame.Owner(a6), a0
	jsr values.compoundGet
	tst.l d0
	bne.w malformed
	move.l d2, d3
	move.l d1, d2
	moveq #0, d4
	moveq #0, d5
	bra.w elementResult
typedIndex
	move.l Cell.Low(a1), d1
	move.l Cell.Low-CELL_BYTES(a1), d0
	movea.l Frame.Owner(a6), a0
	jsr records.get
elementResult
	tst.l d0
	bne.w malformed
	subq.l #1, d7
	bsr.w top
recordResult
	tst.l d0
	bne.w malformed
	move.l d2, Cell.Low(a1)
	move.l d3, Cell.High(a1)
	move.l d4, Cell.Kind(a1)
	move.l d5, Cell.Provenance(a1)
	bra.w next
unavailableIndex
	subq.l #1, d7
	bsr.w top
	bra.w unavailableSymbol
builtin
	bsr.w byte
	bne.w malformed
	cmpi.l #SPLIT_ID, d1
	beq.w splitBuiltin
	cmpi.l #LEN_ID, d1
	bne.w malformed
	bsr.w wordLe
	bne.w malformed
	cmpi.l #1, d1
	bne.w malformed
	bsr.w top
	bne.w malformed
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	beq.w next
	cmpi.l #structs.TYPE, Cell.Kind(a1)
	beq.w structLength
	cmpi.l #values.STRING, Cell.Kind(a1)
	beq.w stringLength
	cmpi.l #values.STRING_LIST, Cell.Kind(a1)
	beq.w compoundLength
	tst.l Cell.Kind(a1)
	beq.w malformed
	cmpi.l #records.TYPED_LIST, Cell.Kind(a1)
	bhi.w malformed
compoundLength
	move.l Cell.Low(a1), d1
	movea.l Frame.Owner(a6), a0
	jsr values.compoundLength
	tst.l d0
	bne.w malformed
	move.l d1, Cell.Low(a1)
	move.l d2, Cell.High(a1)
	clr.l Cell.Kind(a1)
	clr.l Cell.Provenance(a1)
	bra.w next
structLength
	; Schema byte size is independent of field count and arena descriptor bytes.
	move.l Cell.Low(a1), d1
	movea.l Frame.Owner(a6), a0
	jsr values.view
	tst.l d0
	bne.w malformed
	cmpi.l #structs.TYPE, values.StructRecord.Kind(a1)
	bne.w malformed
	move.l values.StructRecord.Size(a1), d1
	bra.w scalarLength
stringLength
	move.l Cell.Low(a1), d1
	movea.l Frame.Owner(a6), a0
	jsr values.resolveString
	tst.l d0
	bne.w malformed
scalarLength
	bsr.w top
	move.l d1, Cell.Low(a1)
	clr.l Cell.High(a1)
	clr.l Cell.Kind(a1)
	clr.l Cell.Provenance(a1)
	bra.w next
stringListIndex
	move.l Cell.Low(a1), d1
	move.l Cell.Low-CELL_BYTES(a1), d0
	movea.l Frame.Owner(a6), a0
	jsr values.stringListGet
	tst.l d0
	bne.w malformed
	moveq #0, d3
	moveq #values.STRING, d4
	moveq #0, d5
	bra.w elementResult
stringIndex
	move.l Cell.Low(a1), d6
	move.l Cell.Low-CELL_BYTES(a1), d1
	movea.l Frame.Owner(a6), a0
	jsr values.resolveString
	tst.l d0
	bne.w malformed
	cmp.l d1, d6
	bhs.w malformed
	moveq #0, d2
	move.b 0(a1, d6.l), d2
	moveq #0, d3
	moveq #0, d4
	moveq #0, d5
	bra.w elementResult
stringCompare
	move.l Cell.Low-CELL_BYTES(a1), d1
	movea.l Frame.Owner(a6), a0
	jsr values.resolveString
	tst.l d0
	bne.w malformed
	movea.l a1, a2
	move.l d1, d5
	bsr.w top
	move.l Cell.Low(a1), d1
	jsr values.resolveString
	tst.l d0
	bne.w malformed
	moveq #0, d3
	cmp.l d1, d5
	bne.w comparedStrings
compareBytes
	tst.l d5
	beq.w equalStrings
	cmpm.b (a1)+, (a2)+
	bne.w comparedStrings
	subq.l #1, d5
	bra.w compareBytes
equalStrings
	moveq #1, d3
comparedStrings
	cmpi.l #runtime.EXPRVM_BINARY_NE, State.Operator(a3)
	bne.w stringBoolean
	eori.l #1, d3
stringBoolean
	subq.l #1, d7
	bsr.w top
	move.l d3, Cell.Low(a1)
	clr.l Cell.High(a1)
	clr.l Cell.Kind(a1)
	clr.l Cell.Provenance(a1)
	bra.w next
splitBuiltin
	bsr.w wordLe
	bne.w malformed
	cmpi.l #2, d1
	bne.w malformed
	cmpi.l #2, d7
	blo.w malformed
	bsr.w top
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	beq.w unavailableIndex
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind-CELL_BYTES(a1)
	beq.w unavailableIndex
	cmpi.l #values.STRING, Cell.Kind(a1)
	bne.w malformed
	cmpi.l #values.STRING, Cell.Kind-CELL_BYTES(a1)
	bne.w malformed
	bsr.w splitStrings
	tst.l d0
	bne.w malformed
	subq.l #1, d7
	bsr.w top
	move.l d2, Cell.Low(a1)
	clr.l Cell.High(a1)
	move.l #values.STRING_LIST, Cell.Kind(a1)
	clr.l Cell.Provenance(a1)
	bra.w next

finish
	bsr.w complete
	bne.w failed
publish
	move.l State.Unresolved(a3), d2
	bsr.w observations
	movea.l a4, a0
	moveq #STATUS_OK, d0
	bra.w done
missingEnd
	moveq #STATUS_MISSING_END, d0
	bra.w scalarError
literalReadError
	moveq #STATUS_LITERAL_READ, d0
	bra.w scalarError
literalDepthError
	moveq #STATUS_LITERAL_DEPTH, d0
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	bne.w failed
	bra.w depth
requireScalarError
	moveq #STATUS_REQUIRE_SCALAR, d0
	bra.w scalarError
scalarError
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	bne.w failed
malformed
	moveq #STATUS_MALFORMED, d0
	bra.w failed
storage
	moveq #STATUS_STORAGE, d0
	bra.w failed
depth
	moveq #STATUS_DEPTH, d0
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	beq.w failed
	moveq #STATUS_MALFORMED, d0
failed
	bsr.w abort
done
	.TELEMETRY_VM_LEAVE
	movem.l (sp)+, d5-d7/a1-a6
	tst.l d0
	rts
	.bend  ; evaluateMode

	.priv
; A0/D0=program/bytes,A1=caller scalar scratch,A2=Frame,D4=entry mode.
; D7=section origin in the offsets mode.
; D0/CCR=status; A3=initialized Work on success, zero on pre-init failure;
; A4/A5=cursor/end,A6=Frame,D7=zero depth. Clobbers D1/A0. No result is published.
initialize	.block
	movea.l a0, a4
	suba.l a3, a3
	movea.l a2, a6
	clr.l Frame.High(a6)
	move.l a4, d1
	add.l d0, d1
	bcs.w invalid
	movea.l d1, a5
	btst #MODE_SCALAR_BIT, d4
	beq.w ownedWork
	movea.l a1, a3
	bra.w workReady
ownedWork
	movea.l Frame.Owner(a6), a0
	move.l a0, d1
	beq.w invalid
	lea values.Owner.Work(a0), a0
	move.l #WORK_BYTES, d0
	jsr memory.reserve
	tst.l d0
	bne.w noSpace
	movea.l memory.Block.Pointer(a0), a3
	move.l #WORK_BYTES, memory.Block.Used(a0)
workReady
	move.l d4, State.Mode(a3)
	clr.l State.Unresolved(a3)
	clr.l State.Unstable(a3)
	clr.l State.Symbols(a3)
	clr.l State.PositionObserved(a3)
	clr.l State.SectionOrigin(a3)
	btst #MODE_SECTION_OFFSETS_BIT, d4
	beq.w originReady
	move.l d7, State.SectionOrigin(a3)
originReady
	clr.l State.Steps(a3)
	clr.l State.ArenaStart(a3)
	btst #MODE_SCALAR_BIT, d4
	bne.w initialized
	movea.l Frame.Owner(a6), a0
	move.l values.Owner.Arena+memory.Block.Used(a0), State.ArenaStart(a3)
initialized
	clr.l Frame.Provenance(a6)
	clr.l Frame.High(a6)
	moveq #0, d7
	moveq #STATUS_OK, d0
	rts
invalid
	moveq #STATUS_MALFORMED, d0
	rts
noSpace
	moveq #STATUS_STORAGE, d0
	rts
	.bend  ; initialize

; A1=separator cell with text below,A6=Frame. D0/CCR=status,D2=list offset.
; Preserve D3-D7/A0-A5. Temporary table holds at most 256 immutable string cells.
; Re-resolve arena offsets after every append because allocation can move Arena.
splitStrings	.block
	movem.l d3-d7/a0-a5, -(sp)
	suba.w #memory.Block.Used+4, sp
	clr.l memory.Block.Pointer(sp)
	clr.l memory.Block.Capacity(sp)
	clr.l memory.Block.Used(sp)
	move.l Cell.Low(a1), d4
	move.l Cell.Low-CELL_BYTES(a1), d3
	movea.l Frame.Owner(a6), a0
	move.l d3, d1
	jsr values.resolveString
	bne.w done
	cmpi.l #255, d1
	bls.w fieldCapacity
	move.l #255, d1
fieldCapacity
	addq.l #1, d1
	lsl.l #4, d1
	move.l d1, d0
	movea.l sp, a0
	jsr memory.reserveExact
	bne.w noSpace
	movea.l memory.Block.Pointer(sp), a3
	moveq #0, d5  ; first byte of current field
	moveq #0, d6  ; output field count
field
	movea.l Frame.Owner(a6), a0
	move.l d4, d1
	jsr values.resolveString
	tst.l d0
	bne.w done
	movea.l a1, a2
	move.l d1, d7
	beq.w bad
	move.l d3, d1
	jsr values.resolveString
	tst.l d0
	bne.w done
	movea.l a1, a4
	move.l d1, d2
	move.l d5, d1
scan
	move.l d2, d0
	sub.l d1, d0
	cmp.l d7, d0
	blo.w lastField
	lea 0(a4, d1.l), a0
	movea.l a2, a1
	move.l d7, d0
compare
	cmpm.b (a0)+, (a1)+
	bne.w advance
	subq.l #1, d0
	bne.w compare
	bra.w emit
advance
	addq.l #1, d1
	bra.w scan
lastField
	move.l d2, d1
emit
	cmpi.l #256, d6
	bhs.w bad
	move.l d1, -(sp)
	move.l d2, -(sp)
	lea 0(a4, d5.l), a1
	move.l d1, d0
	sub.l d5, d0
	movea.l Frame.Owner(a6), a0
	jsr values.storeString
	move.l (sp)+, d2
	move.l (sp)+, d5
	tst.l d0
	bne.w done
	move.l d6, d0
	lsl.l #4, d0
	lea 0(a3, d0.l), a1
	move.l d1, Cell.Low(a1)
	clr.l Cell.High(a1)
	move.l #values.STRING, Cell.Kind(a1)
	clr.l Cell.Provenance(a1)
	addq.l #1, d6
	cmp.l d2, d5
	beq.w append
	add.l d7, d5
	bra.w field
append
	movea.l a3, a1
	move.l d6, d0
	move.l d0, d1
	lsl.l #4, d1
	movea.l Frame.Owner(a6), a0
	jsr values.storeStringList
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
	bra.w done
noSpace
	moveq #STATUS_STORAGE, d0
done
	movem.l d0/d2, -(sp)
	lea 8(sp), a0
	jsr memory.release
	movem.l (sp)+, d0/d2
	adda.w #memory.Block.Used+4, sp
	movem.l (sp)+, d3-d7/a0-a5
	tst.l d0
	rts
	.bend  ; splitStrings

; A3=active Work,A4/A5=cursor/end,A6=Frame,D7=depth. Validate End and publish
; one result: D0/CCR=status,D1=low,D3=kind. Clobbers A0-A2 and D2/D4.
; Frame.High/Provenance updated on success. The caller publishes observations.
; Scalar results rewind transient descriptors; compound results retain offsets.
complete	.block
	cmpa.l a5, a4
	bne.w endStack
	cmpi.l #1, d7
	bne.w endStack
	bsr.w top
	; A producer cannot freeze an address observation that has become absolute
	; or unsafe. Compound observations also stay closed in this bounded slice.
	cmpi.l #POSITION_UNSAFE, State.PositionObserved(a3)
	beq.w invalid
	tst.l State.PositionObserved(a3)
	beq.w positionReady
	tst.l Cell.Kind(a1)
	bne.w invalid
	tst.l Cell.Provenance(a1)
	ble.w invalid
positionReady
	btst #MODE_ASSEMBLER_BIT, State.Mode+3(a3)
	beq.w captureReady
	cmpi.l #structs.LITERAL, Cell.Kind(a1)
	bne.w captureReady
	; Conversion to an assembler instance requires absolute final fields;
	; temporary member access above retains the raw scalar provenance.
	movea.l Frame.Owner(a6), a0
	move.l Cell.Low(a1), d0
	jsr structs.assemblerLiteral
	tst.l d0
	bne.w invalid
captureReady
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	bne.w availableResult
	clr.l Cell.Kind(a1)
availableResult
	move.l Cell.Low(a1), d1
	move.l Cell.High(a1), Frame.High(a6)
	move.l Cell.Kind(a1), d3
	move.l Cell.Provenance(a1), Frame.Provenance(a6)
	tst.l d3
	bne.w retained
	bsr.w discard
	bra.w result
retained
	clr.l Frame.High(a6)
result
	moveq #STATUS_OK, d0
	rts
endStack
	moveq #STATUS_END_STACK, d0
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	bne.w returned
invalid
	moveq #STATUS_MALFORMED, d0
returned
	tst.l d0
	rts
	.bend  ; complete

; D6=source symbol ID, A3=State,A6=Frame. Observe before binding fallback;
; the execution owner supplies facts without another lookup or reference read.
observeStability	.block
	movem.l d1-d2/a0, -(sp)
	btst #MODE_STABILITY_BIT, State.Mode+3(a3)
	beq.w good
	move.l d6, d1
	movea.l Frame.Owner(a6), a0
	btst #SOURCE_AVAILABILITY_POLICY_BIT, Frame.Reserved+1(a6)
	beq.w finalized
	jsr values.getSourceReady
	bra.w observed
finalized
	jsr values.getFinalized
observed
	bne.w done
	tst.l d2
	bne.w good
	move.l #1, State.Unstable(a3)
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; observeStability

; A3=State. D4=the entry's observation; other registers preserved.
observations	.block
	move.l State.Symbols(a3), d4
	btst #MODE_STABILITY_BIT, State.Mode+3(a3)
	beq.w done
	move.l State.Unstable(a3), d4
	or.l State.Unresolved(a3), d4
	btst #MODE_BOTH_OBSERVATIONS_BIT, State.Mode+3(a3)
	beq.w done
	add.l d4, d4
	or.l State.Symbols(a3), d4
done
	rts
	.bend  ; observations

; D0=failure status,A3=active Work or zero,A6=Frame. Preserve D0; D1/D3=zero.
; Scalar failures retain partial D2/D4 observations; typed/pre-init failures clear
; them. Transient descriptor bytes rewind through the existing owner boundary.
; Clobbers A0; CCR reflects D0. No telemetry or caller frame is unwound here.
abort	.block
	; Entry failures have not initialized scratch and cannot have appended.
	cmpa.l #0, a3
	beq.w clearResult
	bsr.w discard
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	beq.w clearResult
	move.l State.Unresolved(a3), d2
	bsr.w observations
	moveq #0, d1
	moveq #0, d3
	bra.w returned
clearResult
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
	moveq #0, d4
returned
	tst.l d0
	rts
	.bend  ; abort

; D2=literal width,A4/A5=operand/end. D0/CCR=status; others preserved.
; Typed admission checks depth first. Scalars retain read-before-depth errors.
literalAdmission	.block
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	beq.w good
	move.l a5, d0
	sub.l a4, d0
	cmp.l d2, d0
	blo.w bad
good
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_MALFORMED, d0
	rts
	.bend  ; literalAdmission

; Rewind only transient descriptor bytes. Arena allocation may have moved;
; its current pointer/capacity and all existing descriptors remain intact.
; A3=scratch,A6=Frame. Preserves all data registers and CCR; clobbers A0.
discard	.block
	move.w ccr, -(sp)
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	bne.w done
	movea.l Frame.Owner(a6), a0
	move.l State.ArenaStart(a3), values.Owner.Arena+memory.Block.Used(a0)
done
	move.w (sp)+, ccr
	rts
	.bend  ; discard

; D7=depth,A3=scratch. D0/CCR=status,A1=top. Others preserved.
top	.block
	tst.l d7
	beq.w bad
	move.l d7, d0
	subq.l #1, d0
	mulu.w #CELL_BYTES, d0
	lea STACK(a3), a1
	adda.l d0, a1
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_MALFORMED, d0
	rts
	.bend  ; top

; Reserve one scalar cell. D0/CCR=status,A1=new cell,D7=new depth.
push	.block
	btst #MODE_SCALAR_BIT, State.Mode+3(a3)
	beq.w typedDepth
	cmpi.l #runtime.EXPRVM_STACK_CAPACITY, d7
	bhs.w bad
typedDepth
	cmpi.l #MAX_DEPTH, d7
	bhs.w bad
	addq.l #1, d7
	bsr.w top
	clr.l Cell.Kind(a1)
	clr.l Cell.Provenance(a1)
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_DEPTH, d0
	rts
	.bend  ; push

; A1=destination cell,D6=undefined full ID,A6=Frame,A3=active VM scratch.
; D0/CCR=OK resolved,BOUNDS unavailable,MALFORMED invalid plan. Others preserved.
; Execute numeric member chains on this VM stack; never re-enter Owner.Work.
bindingSymbol	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l Frame.Owner(a6), a0
	move.l d6, d1
	move.l Frame.Count(a6), d2
	move.l #STEP_LIMIT, d0
	sub.l State.Steps(a3), d0
	bcs.w bad
	move.l a1, -(sp)
	jsr bindings.selectedCandidate
	movea.l a1, a2
	movea.l (sp)+, a1
	move.l d0, d4
	add.l d3, State.Steps(a3)
	move.l d4, d0
	bne.w done
	move.l d2, d7
	movea.l Frame.Defined(a6), a0
	move.l a0, d0
	beq.w bad
	tst.b 0(a0, d1.l)
	bne.w availableCandidate
	bra.w unavailableWhole  ; the active declaration commits before availability
availableCandidate
	movea.l Frame.Owner(a6), a0
	jsr values.getKind
	tst.l d0
	bne.w bad
	tst.l d7
	beq.w candidateKind
	cmpi.l #records.ADDRESS_RECORD, d2
	beq.w candidateKind
	cmpi.l #structs.TYPE, d2
	beq.w candidateKind
	cmpi.l #structs.LITERAL, d2
	bne.w bad  ; an available longest scalar commits; never shorten by kind
candidateKind
	move.l d2, d4
	moveq #0, d5
	tst.l d4
	bne.w candidateValues
	movea.l Frame.SectionIds(a6), a0
	move.l a0, d0
	beq.w candidateValues
	move.b 0(a0, d1.l), d5
candidateValues
	lsl.l #3, d1
	movea.l Frame.Values(a6), a0
	move.l a0, d0
	beq.w bad
	tst.l d7
	beq.w wholeValues
	tst.l runtime.Value.High(a0, d1.l)
	bne.w bad
wholeValues
	move.l runtime.Value.Low(a0, d1.l), d2
	move.l runtime.Value.High(a0, d1.l), d3
	tst.l d7
	beq.w membersReady
member
	; The longest actual compound prefix commits resolution; a missing member
	; cannot be reinterpreted through a shorter prefix.
	addq.l #1, State.Steps(a3)
	cmpi.l #STEP_LIMIT, State.Steps(a3)
	bhi.w bad
	move.l d2, d0
	moveq #0, d1
	move.w (a2)+, d1
	movea.l Frame.Owner(a6), a0
	cmpi.l #records.ADDRESS_RECORD, d4
	beq.w addressMember
	cmpi.l #structs.TYPE, d4
	beq.w structMember
	cmpi.l #structs.LITERAL, d4
	bne.w bad
structMember
	jsr structs.member
	bra.w memberResult
addressMember
	jsr records.member
memberResult
	tst.l d0
	bne.w bad
	subq.l #1, d7
	bne.w member
membersReady
	move.l d2, Cell.Low(a1)
	move.l d3, Cell.High(a1)
	move.l d4, Cell.Kind(a1)
	move.l d5, Cell.Provenance(a1)
	movea.l Frame.Owner(a6), a0  ; whole values did not call a member accessor
	jsr records.validateCell
	bra.w done
unavailableWhole
	moveq #values.BOUNDS, d0
	bra.w done
bad
	moveq #values.MALFORMED, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; bindingSymbol

; A1=first operand,D5=operand count. D0/CCR=0 available,1 unavailable.
; Other registers preserved. Unknown child cells never enter descriptor arenas.
unavailableChildren	.block
	movem.l d1/a1, -(sp)
	move.l d5, d1
next
	tst.l d1
	beq.w good
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	beq.w unknown
	adda.l #CELL_BYTES, a1
	subq.l #1, d1
	bra.w next
good
	moveq #0, d0
	bra.w done
unknown
	moveq #1, d0
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; unavailableChildren

; A1=cell,A6=Frame. Project record defaults and numeric character strings.
; D0/CCR=status. Preserves D1-D7/A0-A2, including arithmetic arity.
project	.block
	cmpi.l #UNAVAILABLE_KIND, Cell.Kind(a1)
	beq.w ok
	tst.l Cell.Kind(a1)
	beq.w ok
	cmpi.l #values.STRING, Cell.Kind(a1)
	beq.w string
	cmpi.l #records.ADDRESS_RECORD, Cell.Kind(a1)
	bne.w bad
	movem.l d1-d7/a0-a2, -(sp)
	move.l Cell.Low(a1), d0
	movea.l Frame.Owner(a6), a0
	jsr records.project
	tst.l d0
	bne.w restored
	move.l d2, Cell.Low(a1)
	move.l d3, Cell.High(a1)
	move.l d4, Cell.Kind(a1)
	move.l d5, Cell.Provenance(a1)
	; Arithmetic can project two records and cancel them within one VM step.
	btst #POSITION_OBSERVATION_POLICY_BIT, Frame.Reserved+1(a6)
	beq.w restored
	tst.l d5
	beq.w restored
	tst.l State.PositionObserved(a3)
	bne.w restored
	move.l #POSITION_SEEN, State.PositionObserved(a3)
restored
	movem.l (sp)+, d1-d7/a0-a2
	tst.l d0
	rts
string
	movem.l d1-d7/a0-a2, -(sp)
	movea.l a1, a2
	move.l Cell.Low(a2), d1
	movea.l Frame.Owner(a6), a0
	jsr values.resolveString
	tst.l d0
	bne.w restored
	movea.l a1, a0
	jsr runtime.evaluateString
	tst.l d0
	bne.w restored
	move.l d1, Cell.Low(a2)
	clr.l Cell.High(a2)
	clr.l Cell.Kind(a2)
	clr.l Cell.Provenance(a2)
	bra.w restored
ok
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_MALFORMED, d0
	rts
	.bend  ; project

; A1=right/top cell,D6=arity. Stores scalar provenance; preserves inputs.
arithmeticProvenance	.block
	movem.l d0-d2, -(sp)
	move.l Cell.Provenance(a1), d0
	moveq #0, d2
	cmpi.l #2, d6
	bne.w unary
	move.l Cell.Provenance-CELL_BYTES(a1), d1
	move.l d0, d2
	or.l d1, d2
	beq.w done
	moveq #-1, d2
	cmpi.l #runtime.EXPRVM_BINARY_ADD, State.Operator(a3)
	beq.w add
	cmpi.l #runtime.EXPRVM_BINARY_SUBTRACT, State.Operator(a3)
	bne.w done
	tst.l d0
	beq.w left
	cmp.l d0, d1
	bne.w done
	tst.l d0
	bmi.w done
	moveq #0, d2
	bra.w done
add
	tst.l d0
	beq.w left
	tst.l d1
	bne.w done
	move.l d0, d2
	bra.w done
left
	move.l d1, d2
	bra.w done
unary
	tst.l d0
	beq.w done
	cmpi.l #runtime.EXPRVM_UNARY_PLUS, State.Operator(a3)
	bne.w unsupportedUnary
	move.l d0, d2
	bra.w done
unsupportedUnary
	moveq #-1, d2
done
	; Once arithmetic erases an address observation, a later address cannot
	; make its frozen addend safe again. Keep that failure sticky to End.
	btst #POSITION_OBSERVATION_POLICY_BIT, Frame.Reserved+1(a6)
	beq.w policyReady
	tst.l d2
	bgt.w policyReady
	cmpi.l #2, d6
	bne.w policyUnary
	or.l d1, d0
policyUnary
	tst.l d0
	beq.w policyReady
	move.l #POSITION_UNSAFE, State.PositionObserved(a3)
policyReady
	move.l d2, State.Provenance(a3)
	movem.l (sp)+, d0-d2
	rts
	.bend  ; arithmeticProvenance

; A4/A5=cursor/end. D0/CCR=status,D1=unsigned byte,A4 advances on success.
byte	.block
	cmpa.l a5, a4
	bhs.w bad
	moveq #0, d1
	move.b (a4)+, d1
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_MALFORMED, d0
	rts
	.bend  ; byte

; D0/CCR=status,D1=unsigned little-endian word. Preserves D2.
wordLe	.block
	move.l d2, -(sp)
	bsr.w byte
	bne.w done
	move.l d1, d2
	bsr.w byte
	bne.w done
	lsl.l #8, d1
	or.l d2, d1
done
	movem.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; wordLe

; D0/CCR=status,D1=little-endian long. Preserves D2.
longLe	.block
	move.l d2, -(sp)
	bsr.w wordLe
	bne.w done
	move.l d1, d2
	bsr.w wordLe
	bne.w done
	swap d1
	or.l d2, d1
done
	movem.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; longLe

; A3=Work,A6=Frame,D6=first cell index. D0/CCR=status; others preserved.
; Validate assembler list projections; pack short character literals as scalars.
listProjection	.block
	movem.l d1-d5/a0-a1, -(sp)
	move.l d6, d0
	mulu.w #CELL_BYTES, d0
	lea STACK(a3), a1
	adda.l d0, a1
	move.l State.Count(a3), d1
	movea.l Frame.Owner(a6), a0
scan
	tst.l d1
	beq.w good
	move.l Cell.Low(a1), d2
	move.l Cell.Kind(a1), d4
	move.l #MAX_DEPTH, d5
	cmpi.l #values.STRING, d4
	bne.w projectDefault
	; The sole consumer of an immediate .len({...}) counts cells. A string
	; stays one cell regardless of its encoded width. Other consumers still
	; require a scalar projection. The builtin checks its own arity and bounds.
	move.l a5, d0
	sub.l a4, d0
	cmpi.l #2, d0
	blo.w scalarString
	cmpi.b #runtime.EXPRVM_OPCODE_CALL_BUILTIN, (a4)
	bne.w scalarString
	cmpi.b #LEN_ID, 1(a4)
	beq.w advance
scalarString
	bsr.w project
	bne.w done
	bra.w advance
projectDefault
	tst.l d4
	beq.w advance
	cmpi.l #records.ADDRESS_RECORD, d4
	bne.w bad
	subq.l #1, d5
	beq.w bad
	move.l d5, -(sp)
	move.l d2, d0
	jsr records.project
	move.l (sp)+, d5
	tst.l d0
	bne.w done
	bra.w projectDefault
advance
	adda.l #CELL_BYTES, a1
	subq.l #1, d1
	bra.w scan
good
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_MALFORMED, d0
done
	movem.l (sp)+, d1-d5/a0-a1
	tst.l d0
	rts
	.bend  ; listProjection
	.endsection
	.section data, kind=data
CanonicalBinaryMap
	.byte runtime.EXPRVM_BINARY_MULTIPLY, runtime.EXPRVM_BINARY_DIVIDE
	.byte runtime.EXPRVM_BINARY_MOD, runtime.EXPRVM_BINARY_POWER
	.byte runtime.EXPRVM_BINARY_SHIFT_LEFT, runtime.EXPRVM_BINARY_SHIFT_RIGHT
	.byte runtime.EXPRVM_BINARY_ADD, runtime.EXPRVM_BINARY_SUBTRACT
	.byte runtime.EXPRVM_BINARY_EQ, runtime.EXPRVM_BINARY_NE
	.byte runtime.EXPRVM_BINARY_GE, runtime.EXPRVM_BINARY_GT
	.byte runtime.EXPRVM_BINARY_LE, runtime.EXPRVM_BINARY_LT
	.byte runtime.EXPRVM_BINARY_BIT_AND, runtime.EXPRVM_BINARY_BIT_OR
	.byte runtime.EXPRVM_BINARY_BIT_XOR, runtime.EXPRVM_BINARY_LOGIC_AND
	.byte runtime.EXPRVM_BINARY_LOGIC_OR, runtime.EXPRVM_BINARY_LOGIC_XOR
	.endsection
	.endmodule
