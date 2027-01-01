; Numeric instruction selection for packed source records and an admitted package.
; @opforge-owner: opforge.assembler.layout.encoding

	.module opforge.assembler.layout.encoding
	.cpu 68020
	.include "../../debug/telemetry_macros.i"
	.include "../../debug/memory_telemetry.i"
	.use opforge.packages.candidate_ranges as candidateRanges
	.use opforge.packages.format as package
	.include "../../packages/candidate_tables.i"
	.use opforge.platform.memory as memory
	.use opforge.assembler.layout.state as state
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.prepare.shapes as shapes
	.use opforge.assembler.prepare.operand_wrappers as wrappers
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.assembler.prepare.tuples as tuples
	.use opforge.assembler.prepare.products as products
	.use opforge.assembler.prepare.operand_paths as paths
	.use opforge.assembler.layout.dependencies as dependencies
	.use opforge.assembler.symbols.mutable as mutable
	.use opforge.assembler.layout.hunk_references as references
	.use opforge.assembler.prepare.register_mask as register_mask
	.use opforge.assembler.prepare.expression as expression
	.use opforge.vm.exprvm.runtime as exprvm
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.encoding.runtime as encoding
	.use opforge.vm.value.runtime as value
	.pub
REQUEST_AUTO = encoding.REQUEST_AUTO
SCALAR_UNHANDLED = 0
SCALAR_HANDLED = 1
SCALAR_INVALID = 2
SOURCE_NOT_REQUESTED = 3
FIXUP_CAPACITY = 16
MISSING_PROGRAM = $ffff
Result	.struct
Vm	.res encoding.RESULT_BYTES
Used	.long ?
RecipeIdentity	.long ?
FixupOffsets	.res 4*FIXUP_CAPACITY
FixupAddends	.res 4*FIXUP_CAPACITY
FixupWidths	.res 2*FIXUP_CAPACITY
FixupTargets	.res 2*FIXUP_CAPACITY
FixupIdentities	.res 4*FIXUP_CAPACITY
RecipeProgram	.word ?
Geometry	.word ?
SourceStatus	.word ?
SourceCount	.word ?
Unresolved	.word ?
Payload	.res 4096
	.endstruct
RESULT_BYTES = Result.Payload+4096
.if Result.Vm != 0
.error "instruction result must begin with the VM result"
.endif
.if Result.Used != 52 || Result.RecipeIdentity != 56
.error "instruction result scalar offsets changed"
.endif
.if Result.FixupOffsets != 60 || Result.FixupAddends != 124 || Result.FixupWidths != 188
.error "instruction result fixup offsets changed"
.endif
.if Result.FixupTargets != 220 || Result.FixupIdentities != 252 || Result.RecipeProgram != 316
.error "instruction result fixup extent changed"
.endif
.if Result.Geometry != 318 || Result.SourceStatus != 320 || Result.SourceCount != 322
.error "instruction result metadata offsets changed"
.endif
.if Result.Unresolved != 324 || Result.Payload != 326 || RESULT_BYTES != 4422
.error "instruction result payload extent changed"
.endif
	.priv

SHAPE_EMPTY = package.SHAPE_EMPTY
SHAPE_SINGLE = package.SHAPE_SINGLE
SHAPE_PREFIXED = package.SHAPE_PREFIXED
SHAPE_PREFIXED_PAIR = package.SHAPE_PREFIXED_PAIR
SHAPE_PAIR = package.SHAPE_PAIR
SHAPE_REGISTER_PAIR = package.SHAPE_REGISTER_PAIR
SHAPE_VALUE_REGISTER = package.SHAPE_VALUE_REGISTER
SHAPE_PREFIXED_VALUE = package.SHAPE_PREFIXED_VALUE
SHAPE_REGISTER = package.SHAPE_REGISTER
SHAPE_VALUE_PAIR = package.SHAPE_VALUE_PAIR
SHAPE_VALUE_TRIPLE = package.SHAPE_VALUE_TRIPLE
SHAPE_REGISTER_PREFIX_TRIPLE = package.SHAPE_REGISTER_PREFIX_TRIPLE
SHAPE_VALUE_PREFIX_TRIPLE = package.SHAPE_VALUE_PREFIX_TRIPLE
SHAPE_REGISTER_PREFIX_PAIR = package.SHAPE_REGISTER_PREFIX_PAIR
SHAPE_REGISTER_VALUE_TRIPLE = package.SHAPE_REGISTER_VALUE_TRIPLE
SHAPE_REGISTER_TRIPLE = package.SHAPE_REGISTER_TRIPLE
MAX_OPERANDS = package.OPERAND_LIMIT

RECIPE_NONE = 0
RECIPE_U8 = 1
RECIPE_U16 = 2
RECIPE_REL8 = 3
RECIPE_SEMANTIC_INPUTS = 4
RECIPE_SEMANTIC_BRANCH = 5
RECIPE_UNSUPPORTED = 6
RECIPE_SEMANTIC_TABLE = 7
RECIPE_SEMANTIC_SEQUENCE = 9

PROJECTION_EXPRESSION = 0
PROJECTION_MEMBER = 2
PROJECTION_TARGET_MEMBER = 16
PROJECTION_MEMBER_SHAPE = 19
PROJECTION_WRAPPED_SCALAR = 20
PROJECTION_TUPLE_NAMED = 21
PROJECTION_SCALAR_EXPRESSION = 22
PROJECTION_TUPLE_IDENTITY = 23
PROJECTION_CALL_REGISTER = 24
PROJECTION_HASH_SCALAR = 25
PROJECTION_PATH = 26
PROJECTION_CALL_WRAPPED_REGISTER = 27
GEOMETRY_DEPENDENT_BIT = 0
GEOMETRY_FIXUP_BIT = 1
HEADER_BYTES = package.HEADER_BYTES
ROW_BYTES = package.ROW_BYTES
PROJECTION_BYTES = package.PROJECTION_BYTES
PROGRAM_BYTES = package.PROGRAM_BYTES
; Only the matched row is mutable. Its stage overwrites program, input span
; and guard after the guard check. The package and outer cursor stay borrowed.
Attempt	.struct
Key	.res package.ROW_BYTES
Detail	.res package.Detail.RoleReserved  ; omit the validated trailing zero
Cursor	.long ?
ProjectionLink	.long ?
	.endstruct
ATTEMPT_BYTES = Attempt.ProjectionLink+4
SEQUENCE_PHASE = Attempt.Detail+package.Detail.StateGuard
TARGET_LITERAL_MISMATCH = -1; a target predicate cannot match an exact numeric literal
STABLE_PROJECTION_MISMATCH = -2; an absolute operand failed before encoding
; The branch VM consumes four fixed scalar records; no source tokens survive.
	.priv
ReplayInput	.struct
Opcode	.res encoding.SCALAR_INPUT_BYTES
Target	.res encoding.SCALAR_INPUT_BYTES
Candidate	.res encoding.SCALAR_INPUT_BYTES
Class	.res encoding.SCALAR_INPUT_BYTES
	.endstruct
REPLAY_INPUT_BYTES = ReplayInput.Class+encoding.SCALAR_INPUT_BYTES
ScalarCall	.struct
Cursor	.long ?
Temporary	.long ?
	.endstruct
SCALAR_CALL_BYTES = ScalarCall.Temporary+4

	.section bss, kind=bss
	.priv
ValueDiagnostic	.res byte, package.DIAGNOSTIC_RESULT_BYTES
OperandStart	.res long, MAX_OPERANDS
OperandEnd	.res long, MAX_OPERANDS
OperandCount	.res word, 1
OperandNameFacts	.res byte, source.NAME_FACTS_BYTES
OperandShape	.res word, 1
MemberMask	.res word, 1
Unresolved	.res word, 1
UnstableZero	.res word, 1
ScalarObservation	.res word, 1
StabilityOperand	.res word, 1
Records	.res byte, 128
; Adjacent BSS labels preserve both the suffix layout and relocatable identities.
; Address-valued assignment aliases cannot be sealed as private module fixups.
Execution	.res byte, encoding.REQUEST_PREFIX_BYTES
Selected	.res byte, Result.Payload
Output	.res byte, 4096
.if Result.Vm+encoding.RESULT_BYTES != Result.Used
.error "instruction VM result suffix extent changed"
.endif
InputIdentities	.res long, FIXUP_CAPACITY
ScalarProvider	.res long, 1
ReplayExecution	.res byte, encoding.CONTEXT_BYTES
ReplayRecords	.res byte, REPLAY_INPUT_BYTES
ProjectedTarget	.res word, 1
ProjectedIdentity	.res long, 1
ScalarTarget	.res word, 1
ScalarOriginalIdentity	.res long, 1
CheckedBranch	.res word, 1
BranchOwner	.res long, 1
BranchCursor	.res long, 1
BranchWidths	.res byte, memory.Block.Used+4
	.pub
; Set only by the sizing caller. Any dependency clears this proof for
; the whole selection, including candidates that lose.
SizingIndependent	.res word, 1
	.priv
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
.ifdef OPFORGE_PREPARATION_PROGRESS
	.pub
Selection	.res byte, SelectionPosition.Projection+4
	.priv
.endif
.endif
.endif
	.endsection

	.section code, kind=code
	.pub

; A0=operand token cursor, A1=bounded end, A2=package.Context,
; D0.W=base mnemonic id, D1.B=0 or qualifier-index+1.
; D2=source status in low word, saturated source-reference count in high word.
; Returns D0=0, A0=borrowed Result, D1=byte count, A1=payload on success;
; failure returns D0=1,A0/A1=null,D1=0. The next attempt invalidates the borrow.
; D2-D7/A2-A6 are preserved; CCR reflects D0. No source spelling is consulted.
encode	.block
	.SELECTION_POSITION_CLEAR Selection
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_SELECTION
	movem.l d2-d7/a2-a6, -(sp)
	suba.w #ATTEMPT_BYTES, sp
	clr.l ValueDiagnostic+package.DiagnosticResult.Text
	move.w d2, Selected+Result.SourceStatus
	swap d2
	move.w d2, Selected+Result.SourceCount
	clr.w Selected+Result.Vm+encoding.Result.FixupCount
	clr.w Selected+Result.Vm+encoding.Result.PositionDependent
	clr.w Selected+Result.Vm+encoding.Result.PositionProofCount
	clr.l Selected+Result.Vm+encoding.Result.PositionFixupCount
	move.l #references.NO_BASE, Selected+Result.Vm+encoding.Result.PositionFixupIdentity
	move.w #MISSING_PROGRAM, Selected+Result.RecipeProgram
	move.l #references.NO_BASE, Selected+Result.RecipeIdentity
	clr.w Selected+Result.Geometry
	move.w d0, d6
	moveq #0, d7
	move.b d1, d7
	bsr.w splitOperands
	tst.l d0
	bne.w fail
	; The growing placed prefix uses both selection and position observations.
	; Admit one position-independent scalar with only package-register peers.
	btst #package.STABLE_SELECTION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w operandsReady
	btst #package.POSITION_OBSERVATION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w operandsReady
	tst.w OperandCount
	beq.w operandsReady
	cmpi.w #SHAPE_PREFIXED, OperandShape
	beq.w checkLiteral
	cmpi.w #SHAPE_PREFIXED_PAIR, OperandShape
	beq.w checkLiteral
	cmpi.w #package.SHAPE_PREFIXED_REGISTER_QUAD, OperandShape
	beq.w checkLiteral
	cmpi.w #SHAPE_SINGLE, OperandShape
	beq.w checkLiteral
	cmpi.w #SHAPE_VALUE_REGISTER, OperandShape
	bne.w fail
checkLiteral
	movea.l OperandStart, a0
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w literalSpan
	addq.l #1, a0
literalSpan
	movea.l OperandEnd, a1
	jsr expression.literalCapsule
	beq.w operandsReady
	jsr references.proveIndependent
	bne.w fail
operandsReady
	clr.w MemberMask
	moveq #0, d4
memberOperand
	cmp.w OperandCount, d4
	bhs.w shapesReady
	move.w d4, d0
	lsl.w #2, d0
	lea OperandStart, a0
	movea.l 0(a0, d0.w), a0
	lea OperandEnd, a1
	movea.l 0(a1, d0.w), a1
	bsr.w skipHashPrefix
	jsr shapes.isMember
	lsl.w d4, d0
	or.w d0, MemberMask
	addq.w #1, d4
	bra.w memberOperand
shapesReady
	movea.l package.Context.Package(a2), a5
	move.l a5, d0
	beq.w fail
	move.l package.Header.Bytes(a5), d0
	cmpi.l #HEADER_BYTES, d0
	blo.w fail
	move.l package.Header.Rows(a5), d2
	move.l package.Header.RowCount(a5), d3
	cmpi.l #$ffff, d3
	bhi.w fail
	move.l d3, d0
	mulu.w #ROW_BYTES, d0
	add.l d2, d0
	bcs.w fail
	cmp.l package.Header.Bytes(a5), d0
	bhi.w fail
	adda.l d2, a5
	movea.l package.Context.Package(a2), a0
	; The first long of an ordinary row is its exact big-endian key.
	; Diagnostic rows match only the name and qualifier, irrespective of shape.
	move.w d6, d5
	swap d5
	move.w d7, d5
	lsl.w #8, d5
	move.b OperandShape+1, d5
	jsr candidateRanges.first
rowLoop
	tst.l d3
	beq.w rangeEnd
	cmpi.b #package.RECIPE_DIAGNOSTIC, package.Row.Recipe(a5)
	beq.w refusalRow
	cmp.l package.Row.Name(a5), d5
	bne.w advance
	movea.l sp, a1
	bsr.w bindCandidate
	; Guards wrap the nested plan: skip refused candidates before inspecting
	; their predicates or unsupported recipes. A later candidate may succeed.
	moveq #0, d0
	move.w Attempt.Detail+package.Detail.StateGuard(a5), d0
	beq.w guardReady
	movem.l a2, -(sp)
	sf SizingIndependent
	movea.l package.Context.Package(a2), a2
	jsr state.check
	movem.l (sp)+, a2
	cmpi.l #state.GUARD_INVALID, d0
	beq.w fail
	tst.l d0
	bne.w nextRow
guardReady
	moveq #0, d0
	move.b Attempt.Detail+package.Detail.MemberExcluded(a5), d0
	and.w MemberMask, d0
	bne.w nextRow  ; a necessary package match predicate is conclusively false
	; Keep active predicates in their original order and retain their errors.
	move.l Attempt.Detail+package.Detail.Exclusions(a5), d0
	beq.w formsReady
	bsr.w excludedName
	cmpi.l #2, d0
	beq.w fail
	tst.l d0
	bne.w nextRow
formsReady
	move.b Attempt.Detail+package.Detail.RequiredForms(a5), d0
	or.b Attempt.Detail+package.Detail.RequiredForm2(a5), d0
	beq.w classesReady
	bsr.w requiredForms
	cmpi.l #2, d0
	beq.w fail
	tst.l d0
	bne.w nextRow
classesReady
	move.w Attempt.Detail+package.Detail.TupleClasses(a5), d0
	or.b Attempt.Detail+package.Detail.TupleClass2(a5), d0
	tst.w d0
	beq.w rolesReady
	bsr.w tupleClasses
	cmpi.l #2, d0
	beq.w fail
	tst.l d0
	bne.w nextRow
rolesReady
	; The name helper also validates the role span. Skip only the empty span.
	tst.w Attempt.Detail+package.Detail.RoleCount(a5)
	bne.w checkNames
	tst.l package.Row.RoleInputs(a5)
	beq.w predicatesReady
checkNames
	bsr.w namePredicates
	cmpi.l #2, d0
	beq.w fail
	tst.l d0
	bne.w nextRow
predicatesReady
	.SELECTION_POSITION_CANDIDATE Selection, Attempt.Detail+package.Detail.Priority(a5), package.Row.Recipe(a5)
	cmpi.b #RECIPE_UNSUPPORTED, package.Row.Recipe(a5)
	beq.w fail
	movem.l d3/d5-d7/a2/a5, -(sp)
	clr.w Selected+Result.Vm+encoding.Result.FixupCount
	clr.w Selected+Result.Vm+encoding.Result.PositionDependent
	clr.w Selected+Result.Vm+encoding.Result.PositionProofCount
	clr.l Selected+Result.Vm+encoding.Result.PositionFixupCount
	move.l #references.NO_BASE, Selected+Result.Vm+encoding.Result.PositionFixupIdentity
	move.w #MISSING_PROGRAM, Selected+Result.RecipeProgram
	move.l #references.NO_BASE, Selected+Result.RecipeIdentity
	bsr.w tryRow
	movem.l (sp)+, d3/d5-d7/a2/a5
	; A candidate that observed an unsettled value cannot authorize source IO,
	; even if another candidate could provide a provisional instruction width.
	btst #package.STABLE_SELECTION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w candidateReady
	tst.w Unresolved
	bne.w fail
	tst.w UnstableZero
	bne.w fail
	btst #encoding.POSITION_SIZING_BIT, Selected+Result.Vm+encoding.Result.PositionDependent+1
	bne.w fail
	; When acquisition also needs position proof, an attempted candidate can
	; hide a PC-dependent refusal or a deferred width behind the selected row.
	tst.l d0
	beq.w selectedStability
	cmpi.l #STABLE_PROJECTION_MISMATCH, d0
	beq.w nextRow
	cmpi.l #TARGET_LITERAL_MISMATCH, d0
	bne.w unprovenCandidate
	cmpi.b #RECIPE_SEMANTIC_SEQUENCE, package.Row.Recipe(a5)
	beq.w nextRow
	bra.w unprovenCandidate
selectedStability
	tst.b Attempt.Detail+package.Detail.Unstable(a5)
	beq.w candidateReady
unprovenCandidate
	bsr.w geometryUnproven
candidateReady
	tst.l d0
	bne.w nextRow
	bra.w success
refusalRow
	cmp.w package.Row.Name(a5), d6
	bne.w advance
	cmp.b package.Row.Qualifier(a5), d7
	bne.w advance
	movea.l sp, a1
	bsr.w bindCandidate
	bsr.w matchRefusal
nextRow
	movea.l Attempt.Cursor(a5), a5
advance
	adda.w #ROW_BYTES, a5
	subq.l #1, d3
	bra.w rowLoop
rangeEnd
	movea.l package.Context.Package(a2), a0
	jsr candidateRanges.next
	tst.l d3
	bne.w rowLoop
	bra.w fail
success
	move.w Unresolved, Selected+Result.Unresolved
	move.l d1, Selected+Result.Used
	lea Selected, a0
	adda.w #ATTEMPT_BYTES, sp
	movem.l (sp)+, d2-d7/a2-a6
	.TELEMETRY_SERVICE_LEAVE
	tst.l d0
	rts
fail
	clr.w Selected+Result.Vm+encoding.Result.PositionDependent
	clr.w Selected+Result.Vm+encoding.Result.PositionProofCount
	clr.l Selected+Result.Vm+encoding.Result.PositionFixupCount
	move.l #references.NO_BASE, Selected+Result.Vm+encoding.Result.PositionFixupIdentity
	clr.w Selected+Result.Vm+encoding.Result.FixupCount
	move.w #MISSING_PROGRAM, Selected+Result.RecipeProgram
	move.l #references.NO_BASE, Selected+Result.RecipeIdentity
	moveq #1, d0
	moveq #0, d1
	suba.l a0, a0
	suba.l a1, a1
	adda.w #ATTEMPT_BYTES, sp
	movem.l (sp)+, d2-d7/a2-a6
	.TELEMETRY_SERVICE_LEAVE
	tst.l d0
	rts
	.bend  ; encode

; Diagnostic-only rows follow ordinary candidates within an owner. Refusal
; accumulates while later owners may still provide a valid encoding.
matchRefusal	.block
	tst.l ValueDiagnostic+package.DiagnosticResult.Text
	bne.w done
	movem.l d1-d7/a0-a1/a3-a4, -(sp)
	moveq #0, d0
	move.b Attempt.Detail+package.Detail.Program+1(a5), d0
	cmp.w OperandCount, d0
	seq d0
	btst #package.DIAGNOSTIC_ARITY_INVERT_BIT, Attempt.Detail+package.Detail.Program(a5)
	beq.w checkArity
	not.b d0
checkArity
	tst.b d0
	beq.w restored
	moveq #0, d4
	move.w Attempt.Detail+package.Detail.TableProgram(a5), d4
	cmpi.w #MISSING_PROGRAM, d4
	beq.w projection
	btst #package.DIAGNOSTIC_SPELLING_BIT+8, d4
	bne.w restored  ; preparation proved and retained the original spelling
	moveq #0, d0
	move.b d4, d0
	bsr.w operandIndexSpan
	bne.w restored
	lsr.w #8, d4
	cmpi.w #package.DIAGNOSTIC_ROOT, d4
	beq.w checkLeaf
	cmpi.w #package.DIAGNOSTIC_PAREN, d4
	beq.w unwrapLeaf
	subi.w #package.DIAGNOSTIC_TUPLE_FIRST, d4
	cmpi.w #1, d4
	bhi.w restored
	moveq #2, d0
	move.l d4, d1
	jsr tuples.select
	bne.w restored
	bra.w checkLeaf
unwrapLeaf
	moveq #nested.RAW_PAREN_OPEN, d1
	jsr nested.unwrap
	bne.w restored
checkLeaf
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	bne.w projection
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a0)
	bls.w restored
projection
	tst.w Attempt.Detail+package.Detail.InputCount(a5)
	beq.w matched
	clr.w Unresolved
	bsr.w project
	tst.l d0
	bne.w restored
matched
	moveq #0, d0
	moveq #0, d1
	moveq #0, d3
	bsr.w rememberValueRefusal
	bset #7, ValueDiagnostic+package.DiagnosticResult.Prefix
restored
	movem.l (sp)+, d1-d7/a0-a1/a3-a4
done
	rts
	.bend  ; matchRefusal

; Preserve the terminal selection's borrowed template for the assembly owner.
; A0=destination diagnostic result. D0 and A0 scratch; other registers kept.
copyFailureDiagnostic	.block
	move.l ValueDiagnostic+package.DiagnosticResult.Text, (a0)
	move.l ValueDiagnostic+package.DiagnosticResult.Prefix, package.DiagnosticResult.Prefix(a0)
	move.l ValueDiagnostic+package.DiagnosticResult.High, package.DiagnosticResult.High(a0)
	move.l ValueDiagnostic+package.DiagnosticResult.Low, package.DiagnosticResult.Low(a0)
	rts
	.bend  ; copyFailureDiagnostic

; A0=optional scalar provider; D0/CCR=0, other registers preserved.
; The assembly owner must clear this borrowed callback before retiring state.
; Provider(A0/A1=bounded expression,A2=Context) returns SCALAR_* classification,
; A0=cursor,D1=value,D2=unknown when handled; D3-D7/A1-A6 preserved. Unhandled
; must leave A0 unchanged. It may permit only a deferred, exact layout proof.
configureScalarCapture	.block
	move.l a0, ScalarProvider
	moveq #0, d0
	rts
	.bend  ; configureScalarCapture

; A0=admitted package,D1=branch program,D2=retained recipe arguments,
; D3/D4=signed target-minus-PC bounds. D0/CCR=0 proves AUTO width invariance;
; other registers preserved. The branch owner interprets its candidate table.
positionInterval	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	cmp.l package.Header.ProgramCount(a4), d1
	bhs.w bad
	cmpi.l #$ffff, d1
	bhi.w bad
	move.l d2, d5
	andi.l #$ffff0000, d5
	bne.w bad
	andi.l #$ff, d2
	mulu.w #PROGRAM_BYTES, d1
	add.l package.Header.Programs(a4), d1
	lea 0(a4, d1.l), a3
	cmpi.w #package.PROGRAM_BRANCH, package.Program.Kind(a3)
	bne.w bad
	move.l package.Program.Offset(a3), d0
	move.l package.Program.Bytes(a3), d1
	movea.l a4, a1
	adda.l d0, a1
	jsr encoding.validateBranchInterval
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; positionInterval

; Replay the same package program with a forced candidate after placement.
; A0=admitted package,A1=output,D0=capacity,D1=program,D2=arguments,D3=PC,D4=target.
; D0/CCR=status,D1=bytes; preserves D2-D7/A0-A6. Scratch is non-reentrant.
patchPosition	.block
	movem.l d2-d7/a0-a6, -(sp)
	lea ReplayExecution, a6
	move.l a1, encoding.Context.OUTPUT(a6)
	move.l d0, encoding.Context.Capacity(a6)
	cmpi.l #$ffff, d0
	bhi.w bad
	move.l d3, encoding.Context.Pc(a6)
	clr.w encoding.Context.WriteOffset(a6)
	clr.w encoding.Context.Result+encoding.Result.PositionDependent(a6)
	clr.w encoding.Context.Result+encoding.Result.PositionProofCount(a6)
	clr.l encoding.Context.Result+encoding.Result.PositionFixupCount(a6)
	move.l #references.NO_BASE, encoding.Context.Result+encoding.Result.PositionFixupIdentity(a6)
	clr.w encoding.Context.Result+encoding.Result.FixupCount(a6)
	clr.l encoding.Context.InputIdentities(a6)
	clr.l encoding.Context.FixupIdentities(a6)
	move.w #$ffff, encoding.Context.InputTarget(a6)
	move.w #2, encoding.Context.Pass(a6)
	clr.w encoding.Context.Unstable(a6)
	clr.w encoding.Context.HasSymbol(a6)
	clr.b encoding.Context.Defer(a6)
	clr.w encoding.Context.MnemonicLength(a6)
	move.l #ReplayRecords, encoding.Context.Input(a6)
	move.w #4, encoding.Context.InputCount(a6)
	move.w #encoding.SCALAR_VALUE_BYTES, encoding.Context.FirstInputLen(a6)
	move.l d2, d5
	andi.l #$ffff0000, d5
	bne.w bad
	lea ReplayRecords, a3
	moveq #0, d5
	move.w d2, d5
	lsr.w #8, d5
	clr.l ReplayInput.Opcode+encoding.ScalarInput.Value(a3)
	move.b d5, ReplayInput.Opcode+encoding.ScalarInput.Value(a3)
	move.b #encoding.SCALAR_VALUE_BYTES, ReplayInput.Opcode+encoding.ScalarInput.Bytes(a3)
	move.l d4, d5
	ror.w #8, d5
	swap d5
	ror.w #8, d5
	move.l d5, ReplayInput.Target+encoding.ScalarInput.Value(a3)
	move.b #encoding.SCALAR_VALUE_BYTES, ReplayInput.Target+encoding.ScalarInput.Bytes(a3)
	clr.l ReplayInput.Candidate+encoding.ScalarInput.Value(a3)
	move.b d2, ReplayInput.Candidate+encoding.ScalarInput.Value(a3)
	move.b #encoding.SCALAR_VALUE_BYTES, ReplayInput.Candidate+encoding.ScalarInput.Bytes(a3)
	clr.l ReplayInput.Class+encoding.ScalarInput.Value(a3)
	move.b #encoding.SCALAR_VALUE_BYTES, ReplayInput.Class+encoding.ScalarInput.Bytes(a3)
	movea.l a0, a4
	cmp.l package.Header.ProgramCount(a4), d1
	bhs.w bad
	cmpi.l #$ffff, d1
	bhi.w bad
	mulu.w #PROGRAM_BYTES, d1
	add.l package.Header.Programs(a4), d1
	lea 0(a4, d1.l), a3
	cmpi.w #package.PROGRAM_BRANCH, package.Program.Kind(a3)
	bne.w bad
	move.l package.Program.Offset(a3), d0
	move.l package.Program.Bytes(a3), d1
	cmpi.l #$ffff, d1
	bhi.w bad
	movea.l a4, a1
	adda.l d0, a1
	jsr encoding.branchProgram
	tst.l d0
	bne.w bad
	bra.w done
bad
	moveq #1, d0
	moveq #0, d1
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; patchPosition

; Replace a proven absolute-long fixup field after placement normalization.
; A0=current Result,D0=unsigned index,D1=section-relative addend,A2=Context.
; D0/CCR=status; other registers preserved. Validate the borrow and full index
; before scaling; package execution owns the field width/offset and byte order.
patchOutputFixup	.block
	movem.l d1-d5/a0-a1, -(sp)
	cmpa.l #Selected, a0
	bne.w bad
	moveq #0, d2
	move.w Result.Vm+encoding.Result.FixupCount(a0), d2
	cmp.l d2, d0
	bhs.w bad
	move.l d1, d5
	move.l d0, d4
	add.l d0, d0
	lea Result.FixupWidths(a0), a1
	cmpi.w #4, 0(a1, d0.l)
	bne.w bad
	lsl.l #2, d4
	move.l Result.FixupOffsets(a0, d4.l), d1
	cmpi.l #4092, d1
	bhi.w bad
	lea Result.Payload(a0), a1
	adda.l d1, a1
	movea.l package.Context.Package(a2), a0
	tst.w package.Header.LittleEndian(a0)
	beq.w bigEndian
	ror.w #8, d5
	swap d5
	ror.w #8, d5
bigEndian
	move.l d5, (a1)
	lea Selected+Result.FixupAddends, a0
	move.l (sp), d1
	move.l d1, 0(a0, d4.l)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d5/a0-a1
	tst.l d0
	rts
	.bend  ; patchOutputFixup

	.priv

; A5=checked slot, A2=context, A1=caller-owned Attempt. A5 returns the
; active view used by the predicates and all stages. D0/A0/A1/A3/CCR scratch.
bindCandidate	.block
	move.l a5, Attempt.Cursor(a1)
	movea.l package.Context.Package(a2), a3
	.CANDIDATE_DETAIL a3, a5, a0, d0
	movea.l a5, a3
	movea.l a1, a5
	.for package.ROW_BYTES / 4
	move.l (a3)+, (a1)+
	.endfor
	.for package.Detail.RoleReserved / 4
	move.l (a0)+, (a1)+
	.endfor
	rts
	.bend  ; bindCandidate

; Disprove a necessary name predicate before unsupported rejection selection.
; A true duplicate rejection retains the existing terminal unsupported failure.
namePredicates	.block
	movem.l d1-d7/a0-a6, -(sp)
	moveq #0, d7
	move.w Attempt.Detail+package.Detail.RoleCount(a5), d7
	cmpi.w #16, d7
	bhi.w invalid
	move.l d7, d0
	mulu.w #package.LINK_BYTES, d0
	add.l package.Row.RoleInputs(a5), d0
	bcs.w invalid
	movea.l package.Context.Package(a2), a6
	cmp.l package.Header.Bytes(a6), d0
	bhi.w invalid
	movea.l a6, a3
	adda.l package.Row.RoleInputs(a5), a3
next
	tst.w d7
	beq.w good
	.LINKED_PROJECTION a6, a3, a4, d0
	cmpi.b #package.PROJECTION_NAME_UNIQUENESS, package.Projection.Kind(a4)
	bne.w advance
	bsr.w matchNameFacts
	cmpi.l #3, d0
	beq.w advance
	tst.l d0
	bne.w done
advance
	addq.l #package.LINK_BYTES, a3
	subq.w #1, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
invalid
	moveq #2, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; namePredicates

; A4=kind28 projection. D0=match0/mismatch1/malformed2/unknown3.
; Only a valid contradictory observation disproves a rejection conjunct.
matchNameFacts	.block
	movem.l d1-d2, -(sp)
	tst.w package.Projection.Class(a4)
	bne.w invalid
	cmpi.l #1, package.Projection.Literal(a4)
	bhi.w invalid
	cmpi.w #$ffff, package.Projection.ValueProgram(a4)
	bne.w invalid
	tst.w package.Projection.Reserved(a4)
	bne.w invalid
	moveq #0, d1
	move.b package.Projection.Operand(a4), d1
	cmpi.w #3, d1
	bhs.w invalid
	cmp.w OperandCount, d1
	bhs.w mismatch
	moveq #0, d2
	move.b OperandNameFacts+source.NameFacts.Valid, d2
	btst d1, d2
	beq.w unknown
	move.b OperandNameFacts+source.NameFacts.Duplicate, d2
	btst d1, d2
	sne d2
	andi.l #1, d2
	eori.l #1, d2
	cmp.l package.Projection.Literal(a4), d2
	bne.w mismatch
	moveq #0, d0
	bra.w done
unknown
	moveq #3, d0
	bra.w done
mismatch
	moveq #1, d0
	bra.w done
invalid
	moveq #2, d0
done
	movem.l (sp)+, d1-d2
	tst.l d0
	rts
	.bend  ; matchNameFacts

; Nested separators remain inside their operand. Empty and over-limit operands reject.
splitOperands	.block
	clr.w OperandNameFacts
	move.l a0, OperandStart
	move.l a1, OperandEnd
	clr.w OperandCount
	clr.w OperandShape
	cmpa.l a1, a0
	beq.w emptyOperands
	moveq #0, d2
	moveq #0, d3  ; current slot
	movea.l a0, a4  ; current bounded operand start
	movea.l a0, a3
scan
	cmpa.l a1, a3
	bhs.w scanned
	moveq #0, d0
	move.b (a3), d0
	cmpi.b #source.TOKEN_NAME_FACTS, d0
	beq.w nameFacts
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_BRACKET, d0
	beq.w opening
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, d0
	bne.w close
opening
	addq.w #1, d2
	bra.w step
close
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_BRACKET, d0
	beq.w closing
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, d0
	bne.w comma
closing
	tst.w d2
	beq.w malformed
	subq.w #1, d2
	bra.w step
comma
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, d0
	bne.w step
	tst.w d2
	bne.w step
	cmpa.l a4, a3
	beq.w malformed
	move.w d3, d0
	lsl.w #2, d0
	lea OperandEnd, a6
	move.l a3, 0(a6, d0.w)
	addq.w #1, d3
	cmpi.w #MAX_OPERANDS, d3
	bhs.w malformed
	addq.l #1, a3
	cmpa.l a1, a3
	bhs.w malformed
	movea.l a3, a4
	move.w d3, d0
	lsl.w #2, d0
	lea OperandStart, a6
	move.l a3, 0(a6, d0.w)
	bra.w scan
nameFacts
	tst.w d2
	bne.w malformed
	cmpa.l a4, a3
	beq.w malformed
	move.l a0, -(sp)
	movea.l a3, a0
	jsr payloads.nameFacts
	movea.l (sp)+, a0
	bne.w malformed
	move.b d1, OperandNameFacts+source.NameFacts.Valid
	move.b d2, OperandNameFacts+source.NameFacts.Duplicate
	clr.l d2
	movea.l a3, a1
scanned
	tst.w d2
	bne.w malformed
	move.w d3, d0
	lsl.w #2, d0
	lea OperandEnd, a6
	move.l a1, 0(a6, d0.w)
	addq.w #1, d3
	move.w d3, OperandCount
	moveq #1, d0
	lsl.w d3, d0
	subq.w #1, d0
	not.w d0
	moveq #0, d1
	move.b OperandNameFacts+source.NameFacts.Valid, d1
	move.w d1, d2
	lsr.w #source.ABSOLUTE_FACT_SHIFT, d2
	andi.w #7, d1
	or.w d2, d1
	and.w d1, d0
	bne.w malformed
	cmpi.w #1, d3
	beq.w one
	cmpi.w #3, d3
	beq.w triple
	cmpi.w #MAX_OPERANDS, d3
	beq.w quad
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	beq.w prefixedPair
	movea.l OperandStart+4, a0
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	beq.w registerPrefixedPair
	move.w #SHAPE_PAIR, OperandShape
	movea.l OperandStart+4, a0
	movea.l OperandEnd+4, a1
	bsr.w knownRegister
	tst.l d0
	bne.w secondValue
	move.w #SHAPE_VALUE_REGISTER, OperandShape
	movea.l OperandStart, a0
	movea.l OperandEnd, a1
	bsr.w knownRegister
	tst.l d0
	bne.w pairReady
	move.w #SHAPE_REGISTER_PAIR, OperandShape
	bra.w pairReady
registerPrefixedPair
	move.w #SHAPE_VALUE_PAIR, OperandShape
	movea.l OperandStart, a0
	movea.l OperandEnd, a1
	bsr.w knownRegister
	tst.l d0
	bne.w pairReady
	move.w #SHAPE_REGISTER_PREFIX_PAIR, OperandShape
	bra.w pairReady
secondValue
	movea.l OperandStart, a0
	movea.l OperandEnd, a1
	bsr.w knownRegister
	tst.l d0
	beq.w pairReady
	move.w #SHAPE_VALUE_PAIR, OperandShape
pairReady
	moveq #0, d0
	rts
step
	bsr.w skipToken
	tst.l d0
	bne.w malformed
	bra.w scan
triple
	move.w #SHAPE_VALUE_TRIPLE, OperandShape
	movea.l OperandStart+8, a0
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w triplePrefix
	move.w #SHAPE_VALUE_PREFIX_TRIPLE, OperandShape
triplePrefix
	movea.l OperandStart, a0
	movea.l OperandEnd, a1
	bsr.w knownRegister
	tst.l d0
	bne.w tripleReady
	movea.l OperandStart+4, a0
	movea.l OperandEnd+4, a1
	bsr.w knownRegister
	tst.l d0
	bne.w tripleReady
	movea.l OperandStart+8, a0
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w tripleDestination
	move.w #SHAPE_REGISTER_PREFIX_TRIPLE, OperandShape
	bra.w tripleReady
tripleDestination
	move.w #SHAPE_REGISTER_VALUE_TRIPLE, OperandShape
	movea.l OperandEnd+8, a1
	bsr.w knownRegister
	tst.l d0
	bne.w tripleReady
	move.w #SHAPE_REGISTER_TRIPLE, OperandShape
tripleReady
	moveq #0, d0
	rts
quad
	movea.l OperandStart, a0
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w quadValue
	moveq #4, d4
quadRegister
	lea OperandStart, a0
	movea.l 0(a0, d4.w), a0
	lea OperandEnd, a1
	movea.l 0(a1, d4.w), a1
	bsr.w knownRegister
	tst.l d0
	bne.w quadValue
	addq.w #4, d4
	cmpi.w #MAX_OPERANDS*4, d4
	blo.w quadRegister
	move.w #package.SHAPE_PREFIXED_REGISTER_QUAD, OperandShape
	moveq #0, d0
	rts
quadValue
	move.w #package.SHAPE_VALUE_QUAD, OperandShape
	moveq #0, d0
	rts
one
	move.w #1, OperandCount
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w singleOperand
	move.w #SHAPE_PREFIXED, OperandShape
	moveq #0, d0
	rts
singleOperand
	bsr.w knownRegister
	tst.l d0
	bne.w valueOperand
	move.w #SHAPE_REGISTER, OperandShape
	moveq #0, d0
	rts
valueOperand
	move.w #SHAPE_SINGLE, OperandShape
	moveq #0, d0
	rts
prefixedPair
	movea.l OperandStart+4, a0
	movea.l OperandEnd+4, a1
	bsr.w knownRegister
	tst.l d0
	beq.w prefixedRegister
	move.w #SHAPE_PREFIXED_VALUE, OperandShape
	moveq #0, d0
	rts
prefixedRegister
	move.w #SHAPE_PREFIXED_PAIR, OperandShape
	moveq #0, d0
	rts
emptyOperands
	moveq #0, d0
	rts
malformed
	moveq #1, d0
	rts
	.bend  ; splitOperands

; D0=0 for an active register in the admitted package, 1 for another operand.
; Preserves all other registers; CCR reflects D0.
knownRegister	.block
	movem.l d1-d4/a0-a1/a6, -(sp)
	bsr.w exactName
	tst.l d0
	bne.w done
	moveq #-1, d3
	bsr.w findRegisterClass
done
	movem.l (sp)+, d1-d4/a0-a1/a6
	tst.l d0
	rts
	.bend  ; knownRegister

; D1.W=name ID, D3.W=required class (0..254) or -1 for any class.
; D0=1 for unknown, 0 with D2.W=class for a known name. Prefer a row
; of the required class. A different class proves a mismatch only after
; checking every occurrence of that name. Clobbers D4/A6.
findRegisterClass	.block
	movea.l package.Context.Package(a2), a6
	jsr candidateRanges.registerSpan
	move.l d0, d4
	moveq #1, d0
loop
	tst.l d4
	beq.w done
	cmp.w (a6), d1
	bne.w next
	moveq #0, d0
	moveq #0, d2
	move.w 2(a6), d2
	tst.w d3
	bmi.w done
	cmp.w d2, d3
	beq.w done
next
	addq.l #package.REGISTER_BYTES, a6
	subq.l #1, d4
	bra.w loop
done
	tst.l d0
	rts
	.bend  ; findRegisterClass

; D0=nonzero exclusion offset on entry. Returns 1 only when an exact package
; name disproves the row, 0 otherwise, or 2 for malformed metadata.
; Other registers are preserved.
excludedName	.block
	movem.l d1-d4/a0-a1/a3-a4/a6, -(sp)
	movea.l package.Context.Package(a2), a6
	move.l d0, d2
	addq.l #2, d2
	bcs.w malformed
	cmp.l package.Header.Bytes(a6), d2
	bhi.w malformed
	movea.l a6, a3
	adda.l d0, a3
	moveq #0, d3
	move.w (a3)+, d3
	move.l d3, d4
	lsl.l #2, d4
	add.l d2, d4
	bcs.w malformed
	cmp.l package.Header.Bytes(a6), d4
	bhi.w malformed
	moveq #0, d4
loop
	tst.l d3
	beq.w complete
	moveq #0, d0
	move.w (a3)+, d0
	cmpi.w #MAX_OPERANDS, d0
	bhs.w malformed
	move.w (a3)+, d2
	cmp.w package.Header.NameCount(a6), d2
	bhs.w malformed
	cmp.w OperandCount, d0
	bhs.w next
	lsl.w #2, d0
	lea OperandStart, a4
	movea.l 0(a4, d0.w), a0
	lea OperandEnd, a4
	movea.l 0(a4, d0.w), a1
	bsr.w exactName
	tst.l d0
	bne.w next
	cmp.w d1, d2
	bne.w next
	moveq #1, d4
next
	subq.l #1, d3
	bra.w loop
complete
	move.l d4, d0
	bra.w done
malformed
	moveq #2, d0
done
	movem.l (sp)+, d1-d4/a0-a1/a3-a4/a6
	tst.l d0
	rts
	.bend  ; excludedName

; Prove that an unsupported sequence cannot match its required packed wrapper.
; Zero permits normal handling, one skips the row, two rejects bad metadata.
requiredForms	.block
	movem.l d1-d4/a0-a1/a6, -(sp)
	moveq #0, d2
	move.b Attempt.Detail+package.Detail.RequiredForm2(a5), d2
	lsl.w #8, d2
	move.b Attempt.Detail+package.Detail.RequiredForms(a5), d2
	moveq #0, d3
next
	move.l d2, d4
	andi.l #15, d4
	cmpi.l #13, d4
	bhi.w malformed
	tst.l d4
	beq.w advance
	cmp.w OperandCount, d3
	bhs.w mismatch
	move.l d3, d1
	lsl.l #2, d1
	lea OperandStart, a0
	movea.l 0(a0, d1.l), a0
	lea OperandEnd, a1
	movea.l 0(a1, d1.l), a1
	cmpi.l #12, d4
	bhs.w exactWrapper
	cmpi.l #10, d4
	bhs.w exactTuple
	cmpi.l #5, d4
	bhs.w wrappedFirstItem
	cmpi.l #4, d4
	beq.w tuple
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #1, d4
	beq.w plain
	cmpi.l #7, d0
	bne.w mismatch
	cmpi.l #2, d4
	beq.w tailUpdate
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_MINUS, (a0)
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, 1(a0)
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -1(a1)
	bne.w mismatch
	bra.w advance
tailUpdate
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -2(a1)
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_PLUS, -1(a1)
	bne.w mismatch
	bra.w advance
plain
	cmpi.l #6, d0
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -1(a1)
	bne.w mismatch
	bra.w advance
exactWrapper
	cmpi.l #12, d4
	bne.w bracketWrapper
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -1(a1)
	bne.w mismatch
	bra.w advance
bracketWrapper
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_BRACKET, (a0)
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_BRACKET, -1(a1)
	bne.w mismatch
	bra.w advance
exactTuple
	; Forms 10/11 retain an exact canonical tuple arity 2/3. Only complete
	; tuple bounds disprove that necessary match fact. Complete non-tuple
	; roots reuse the common structural proof; unknown shapes stay closed.
	bsr.w tupleArity
	beq.w tuple
	addq.l #8, d0
	cmp.l d4, d0
	bne.w mismatch
	bra.w advance
wrappedFirstItem
	; A named register/range cannot match a compiled scalar expression.
	; Preserve the unsupported barrier for names and other unknown forms.
	cmpi.l #7, d4
	bne.w otherStructuredRoot
	jsr shapes.isScalar
	tst.l d0
	bne.w mismatch
	; A complete indirect/update wrapper is not a bare named root either.
	jsr shapes.isWrappedName
	tst.l d0
	bne.w mismatch
	jsr shapes.isMember
	tst.l d0
	bne.w mismatch
	; A complete tuple cannot satisfy a bare register/named-range root.
	bsr.w tupleArity
	tst.l d0
	bne.w mismatch
	bra.w advance
otherStructuredRoot
	; A complete scalar has no member or indirect path root. Form 6
	; requires the scalar itself and must retain its matching barrier.
	cmpi.l #6, d4
	beq.w scalarRoot
	jsr shapes.isScalar
	tst.l d0
	bne.w mismatch
	cmpi.l #5, d4
	bne.w notMemberForm
	; A complete raw name/range list cannot satisfy a member root.
	jsr shapes.isNameSequence
	tst.l d0
	bne.w mismatch
	; A complete indirect/update wrapper also has no member tail.
	jsr shapes.isWrappedName
	tst.l d0
	bne.w mismatch
notMemberForm

	cmpi.l #8, d4
	blo.w scalarRoot
	; Path forms 8/9 require a nested first tuple item. A complete
	; wrapper around one name cannot match that required structure.
	jsr shapes.isWrappedName
	tst.l d0
	bne.w mismatch
	; A complete member root likewise has no outer indirect tuple. Its
	; scalar payload remains opaque; only the complete wrapper proves this.
	jsr shapes.isMember
	tst.l d0
	bne.w mismatch
scalarRoot
	cmpi.l #9, d4
	bne.w rootArity
	movem.l d1/d3/a0-a1, -(sp)
	moveq #0, d0
	moveq #0, d1
	jsr tuples.select
	bne.w firstReady
	cmpi.b #products.BINARY_TAG, (a0)
	beq.w binaryFirst
firstReady
	movem.l (sp)+, d1/d3/a0-a1
	bra.w rootArity
binaryFirst
	movem.l (sp)+, d1/d3/a0-a1
	bra.w advance
rootArity
	bsr.w tupleArity
	tst.l d0
	bne.w mismatch
	bra.w advance
tuple
	; Only complete non-tuple roots disprove an arbitrary tuple projection.
	; Register-first pairs are not displacement-prefix tuples.
	jsr shapes.isScalar
	tst.l d0
	bne.w mismatch
	jsr shapes.isWrappedName
	tst.l d0
	bne.w mismatch
	jsr shapes.isMember
	tst.l d0
	bne.w mismatch
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	bne.w advance
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a0)
	bls.w mismatch
advance
	lsr.l #4, d2
	addq.l #1, d3
	cmpi.l #3, d3  ; packed wrapper facts carry three slots
	blo.w next
	moveq #0, d0
	bra.w done
mismatch
	moveq #1, d0
	bra.w done
malformed
	moveq #2, d0
done
	movem.l (sp)+, d1-d4/a0-a1/a6
	tst.l d0
	rts
	.bend  ; requiredForms

; Disprove a row only when a complete packed tuple contains a known register
; with a different class. D0=0 unknown/matches, 1 mismatch, 2 bad metadata.
; The caller supplies a row with nonzero tuple class fields.
; All other caller state is preserved; CCR reflects D0.
tupleClasses	.block
	movem.l d1-d4/a0-a1/a4, -(sp)
	lea Attempt.Detail+package.Detail.TupleClasses(a5), a4
	moveq #0, d3
next
	moveq #0, d4
	cmpi.w #2, d3
	beq.w thirdClass
	move.b 0(a4, d3.w), d4
	bra.w classReady
thirdClass
	move.b Attempt.Detail+package.Detail.TupleClass2(a5), d4
classReady
	tst.b d4
	beq.w advance
	cmp.w OperandCount, d3
	bhs.w malformed
	move.w d3, d1
	lsl.w #2, d1
	lea OperandStart, a0
	movea.l 0(a0, d1.w), a0
	lea OperandEnd, a1
	movea.l 0(a1, d1.w), a1
	bsr.w tupleOperandClass
	tst.l d0
	bne.w done
advance
	addq.w #1, d3
	cmpi.w #3, d3  ; packed tuple class facts carry three slots
	blo.w next
	moveq #0, d0
	bra.w done
malformed
	moveq #2, d0
done
	movem.l (sp)+, d1-d4/a0-a1/a4
	tst.l d0
	rts
	.bend  ; tupleClasses

; A0/A1 bound one operand, D4.B is required class + 1. Accept only the
; exact scalar(name[,name]) or (scalar,name[,name]) shape. The same
; package-class requirement applies to the second tuple item in both.
; D0=0 unknown/matches, 1 mismatch; others preserved.
tupleOperandClass	.block
	movem.l d1-d5/a0-a1/a3/a6, -(sp)
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #9, d0
	blo.w unknown
	moveq #abi.PRVM_TOKEN_KIND_OPEN_PAREN, d5
	cmp.b (a0), d5
	bne.w scalarStart
	addq.l #1, a0
	moveq #abi.PRVM_TOKEN_KIND_COMMA, d5
scalarStart
	jsr expression.capsuleSpan
	tst.l d0
	bne.w unknown
	move.l a1, d0
	sub.l a0, d0
	sub.l d1, d0
	cmpi.l #6, d0
	beq.w oneName
	cmpi.l #11, d0
	bne.w unknown
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, 5(a0, d1.l)
	bne.w unknown
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, 10(a0, d1.l)
	bne.w unknown
	bra.w baseName
oneName
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, 5(a0, d1.l)
	bne.w unknown
baseName
	lea 0(a0, d1.l), a3
	cmp.b (a3), d5
	bne.w unknown
	lea 1(a3), a0
	lea 5(a3), a1
	bsr.w exactName
	tst.l d0
	bne.w unknown
	move.w d1, d5
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, 5(a3)
	bne.w lookup
	; The second complete name token may carry a package qualifier. Its
	; meaning is irrelevant to the necessary class of the first name.
	cmpi.b #abi.PRVM_TOKEN_KIND_IDENTIFIER, 6(a3)
	beq.w lookup
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, 6(a3)
	bne.w unknown
lookup
	move.w d5, d1
	move.w d4, d3
	subq.w #1, d3
	bsr.w findRegisterClass
	bne.w unknown
	cmp.w d2, d3
	beq.w unknown
	moveq #1, d0
	bra.w result
unknown
	moveq #0, d0
result
	movem.l (sp)+, d1-d5/a0-a1/a3/a6
	tst.l d0
	rts
	.bend  ; tupleOperandClass

; Advance A3 over one bounded binary token.
skipToken	.block
	move.l a0, -(sp)
	movea.l a3, a0
	jsr expression.capsuleSpan
	movea.l (sp)+, a0
	tst.l d0
	bne.w ordinary
	adda.l d1, a3
	rts
ordinary
	cmpi.l #expression.STATUS_NOT_CAPSULE, d0
	bne.w bad
	cmpa.l a1, a3
	bhs.w bad
	moveq #0, d0
	move.b (a3)+, d0
	cmpi.b #products.BINARY_TAG, d0
	beq.w compiled
	cmpi.b #3, d0
	beq.w string
	cmpi.b #source.TOKEN_WIDE_NUMBER, d0
	beq.w wideNumber
	cmpi.b #2, d0
	bhi.w ok
	moveq #3, d1
	cmpi.b #2, d0
	blo.w sized
	moveq #4, d1
	bra.w sized
wideNumber
	moveq #source.WIDE_NUMBER_BYTES-1, d1
	bra.w sized
compiled
	cmpa.l a1, a3
	bhs.w bad
	moveq #0, d1
	move.b (a3)+, d1
	tst.l d1
	beq.w bad
	bra.w sized
string
	cmpa.l a1, a3
	bhs.w bad
	moveq #0, d1
	move.b (a3)+, d1
sized
	move.l a1, d0
	sub.l a3, d0
	cmp.l d1, d0
	blo.w bad
	adda.l d1, a3
ok
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; skipToken

tryRow	.block
	clr.w CheckedBranch
	clr.w Unresolved
	clr.w UnstableZero
	clr.w StabilityOperand
	move.w #$ffff, ScalarTarget
	move.l #references.NO_BASE, ScalarOriginalIdentity
	moveq #0, d0
	move.b package.Row.Recipe(a5), d0
	cmpi.b #RECIPE_NONE, d0
	beq.w tableNone
	cmpi.b #RECIPE_SEMANTIC_SEQUENCE, d0
	beq.w sequenceCandidate
	cmpi.b #RECIPE_SEMANTIC_INPUTS, d0
	beq.w semantic
	cmpi.b #RECIPE_SEMANTIC_TABLE, d0
	beq.w semantic
	sf SizingIndependent
	cmpi.b #RECIPE_U8, d0
	beq.w tableU8
	cmpi.b #RECIPE_U16, d0
	beq.w tableU16
	cmpi.b #RECIPE_REL8, d0
	beq.w tableRel8
	cmpi.b #RECIPE_SEMANTIC_BRANCH, d0
	beq.w semantic
	bra.w bad
tableU8
	bsr.w evaluateOperandZero
	tst.l d0
	bne.w bad
	bsr.w unstableWiden
	bne.w bad
	tst.w Unresolved
	bne.w unresolvedFixed
	tst.l d1
	bmi.w bad
	cmpi.l #255, d1
	bhi.w bad
	move.b d1, Records
	moveq #1, d5
	moveq #1, d6
	bra.w table
tableU16
	bsr.w evaluateOperandZero
	tst.l d0
	bne.w bad
	bsr.w unstableWiden
	bne.w bad
	tst.w Unresolved
	bne.w unresolvedFixed
	tst.l d1
	bmi.w bad
	cmpi.l #65535, d1
	bhi.w bad
	bsr.w storeWord
	moveq #1, d5
	moveq #2, d6
	bra.w table
tableRel8
	bsr.w evaluateOperandZero
	tst.l d0
	bne.w bad
	bsr.w unstableWiden
	bne.w bad
	tst.w Unresolved
	bne.w unresolvedFixed
	sub.l package.Context.Pc(a2), d1
	subq.l #2, d1
	cmpi.l #-128, d1
	blt.w bad
	cmpi.l #127, d1
	bgt.w bad
	move.w #1, Selected+Result.Vm+encoding.Result.PositionDependent
	move.b d1, Records
	moveq #1, d5
	moveq #1, d6
	bra.w table
unresolvedFixed
	cmpi.w #1, package.Context.Pass(a2)
	bne.w bad
	clr.l d1
	cmpi.b #RECIPE_U16, package.Row.Recipe(a5)
	beq.w unresolvedWord
	clr.b Records
	moveq #1, d5
	moveq #1, d6
	bra.w table
unresolvedWord
	clr.w Records
	moveq #1, d5
	moveq #2, d6
	bra.w table
tableNone
	moveq #0, d5
	moveq #0, d6
table
	bsr.w program
	tst.l d0
	bne.w bad
	cmpi.w #package.PROGRAM_TABLE, d2
	bne.w bad
	lea Records, a3
	bsr.w prepareExecution
	jsr encoding.table
	rts
; D0/CCR=nonzero when this package row yields to a supported wider row.
; No instruction names or numeric widths participate in this policy.
unstableWiden	.block
	tst.w UnstableZero
	beq.w stable
	tst.b Attempt.Detail+package.Detail.Unstable(a5)
	beq.w stable
	bsr.w hasWiderRow
	tst.l d0
	rts
stable
	moveq #0, d0
	rts
	.bend  ; unstableWiden

; Conservative metadata scan; no register spellings or target widths.
hasWiderRow	.block
	movem.l d1-d4/a0-a1/a3, -(sp)
	movea.l package.Context.Package(a2), a0
	move.l package.Header.RowCount(a0), d1
	movea.l a0, a1
	adda.l package.Header.Rows(a0), a1
next
	tst.l d1
	beq.w no
	move.w package.Row.Name(a5), d2
	cmp.w package.Row.Name(a1), d2
	bne.w advance
	move.b package.Row.Qualifier(a5), d2
	cmp.b package.Row.Qualifier(a1), d2
	bne.w advance
	move.b package.Row.Shape(a5), d2
	cmp.b package.Row.Shape(a1), d2
	bne.w advance
	move.b package.Row.Owner(a5), d2
	cmp.b package.Row.Owner(a1), d2
	bne.w advance
	.CANDIDATE_DETAIL a0, a1, a3, d0
	move.b Attempt.Detail+package.Detail.WidthRank(a5), d2
	cmp.b package.Detail.WidthRank(a3), d2
	bhs.w advance
	cmpi.b #RECIPE_UNSUPPORTED, package.Row.Recipe(a1)
	beq.w advance
	moveq #1, d0
	bra.w done
advance
	adda.w #ROW_BYTES, a1
	subq.l #1, d1
	bra.w next
no
	moveq #0, d0
done
	movem.l (sp)+, d1-d4/a0-a1/a3
	rts
	.bend  ; hasWiderRow

semantic
	bsr.w project
	tst.l d0
	bne.w return
	; A checked branch competing with a wider form must prove that
	; its positional reference cancels an actual same-section address.
	tst.w CheckedBranch
	beq.w ordinaryWiden
	tst.b Attempt.Detail+package.Detail.Unstable(a5)
	beq.w resolvedInputs
	bsr.w hasWiderRow
	tst.l d0
	beq.w resolvedInputs
	bsr.w branchEligibility
	bne.w bad
	bra.w resolvedInputs
ordinaryWiden
	; Package metadata widens an unstable first operand independently of
	; numeric availability. Retained forward values are not execution proof.
	bsr.w unstableWiden
	bne.w bad
resolvedInputs
	bsr.w program
	tst.l d0
	bne.w bad
	bsr.w prepareExecution
	move.l package.Context.Pc(a2), encoding.Context.Pc(a6)
	move.w package.Context.Pass(a2), encoding.Context.Pass(a6)
	move.b Attempt.Detail+package.Detail.Unstable(a5), encoding.Context.Unstable(a6)
	move.b UnstableZero+1, encoding.Context.TargetEpochUnstable(a6)
	clr.w encoding.Context.Defer(a6)
	tst.w Unresolved
	beq.w branchStateReady
	move.b #1, encoding.Context.Defer(a6)
	move.b #1, encoding.Context.HasSymbol(a6)
branchStateReady
	move.l #Records, encoding.Context.Input(a6)
	move.w Attempt.Detail+package.Detail.InputCount(a5), encoding.Context.InputCount(a6)
	move.w #4, encoding.Context.FirstInputLen(a6)
	tst.w CheckedBranch
	beq.w ordinary
	; A checked target retains the position proof, but replaying a
	; bare fixup recipe would bypass validation of the final address.
	bsr.w sizedBranch
	tst.l d0
	bne.w bad
	bra.w recipeReady
ordinary
	; Only a plain encoding VM is restricted to its projected inputs.
	; Branch and fixup VMs may read PC even on a failed alternative.
	cmpi.w #package.PROGRAM_ENCODING, d2
	beq.w executeSemantic
	sf SizingIndependent
executeSemantic
	jsr encoding.semantic
	tst.l d0
	bne.w bad
	; Only an ordinary branch row can publish a replayable selected recipe.
	cmpi.b #RECIPE_SEMANTIC_BRANCH, package.Row.Recipe(a5)
	bne.w recipeReady
	cmpi.w #1, Selected+Result.Vm+encoding.Result.PositionProofCount
	bne.w recipeReady
	tst.w Selected+Result.Vm+encoding.Result.FixupCount
	bne.w recipeReady
	cmpi.l #references.NO_BASE, ScalarOriginalIdentity
	beq.w recipeReady
	move.l ScalarOriginalIdentity, Selected+Result.RecipeIdentity
	move.w Attempt.Detail+package.Detail.Program(a5), Selected+Result.RecipeProgram
recipeReady
	moveq #0, d0
	cmpi.b #RECIPE_SEMANTIC_TABLE, package.Row.Recipe(a5)
	bne.w return
	; Semantic inputs are dead. Reuse their storage so TABL output cannot
	; overwrite its own source while inserting the package opcode prefix.
	cmpi.l #24, d1
	bhi.w bad
	move.l d1, d6
	lea Records, a3
	move.l d1, d0
copyPayload
	tst.l d0
	beq.w payloadReady
	move.b (a1)+, (a3)+
	subq.l #1, d0
	bra.w copyPayload
payloadReady
	moveq #0, d0
	move.w Attempt.Detail+package.Detail.TableProgram(a5), d0
	bsr.w programId
	tst.l d0
	bne.w bad
	cmpi.w #package.PROGRAM_TABLE, d2
	bne.w bad
	moveq #0, d5
	tst.l d6
	beq.w tablePayloadReady
	moveq #1, d5
tablePayloadReady
	lea Records, a3
	bsr.w prepareExecution
	jsr encoding.table
return
	rts
sequenceCandidate
	bsr.w sequence
	tst.l d0
	bne.w return
	; A width-selecting position fixup must cancel its source section
	; before it can win. A cross-section reference tries the wider row.
	tst.b Attempt.Detail+package.Detail.Unstable(a5)
	bne.w checkedWidth
	; A narrow range may have rejected an unavailable value. Keep
	; the fallback during discovery, then reselect before allocation.
	tst.b Attempt.Detail+package.Detail.WidthRank(a5)
	beq.w ordinaryWidth
	tst.w Unresolved
	bne.w replayWidth
	bra.w ordinaryWidth
checkedWidth
	tst.w Selected+Result.Vm+encoding.Result.PositionProofCount
	beq.w pendingWidth
	; A narrow numeric field cannot account for an address, even in
	; a flat image. Try the next candidate that retains its identity.
	cmpi.w #encoding.POSITION_PROOF_SINGLE, Selected+Result.Vm+encoding.Result.PositionProofCount
	bne.w bad
	tst.w package.Context.Relocatable(a2)
	beq.w replayWidth
	move.w Selected+Result.Vm+encoding.Result.PositionProofTarget, d0
	cmp.w package.Context.CurrentSection(a2), d0
	bne.w bad
	bra.w replayWidth
pendingWidth
	tst.w Unresolved
	bne.w replayWidth
	; A resolved forward expression can still read the previous epoch.
	; When the fixup VM proved a scalar (no section or relocation),
	; replay the range choice along with other position-dependent widths.
	; Stable acquisition still rejects this observation in candidateReady.
	tst.w UnstableZero
	beq.w ordinaryWidth
	tst.w package.Context.Relocatable(a2)
	beq.w ordinaryWidth
	tst.w Selected+Result.Vm+encoding.Result.FixupCount
	bne.w ordinaryWidth
replayWidth
	cmpi.w #1, package.Context.Pass(a2)
	bne.w fixedWidth
	bset #encoding.POSITION_SIZING_BIT, Selected+Result.Vm+encoding.Result.PositionDependent+1
fixedWidth
	moveq #0, d0
	rts
ordinaryWidth
	; Sequence restored the original row and output borrow. Its temporary row
	; rewrites never own width policy; all VM writes remain candidate-private.
	bsr.w unstableWiden
	rts
bad
	moveq #1, d0
	rts
	.bend  ; tryRow

; Execute a bounded package-owned sequence using the ordinary projection and
; SEMV interfaces. Match stages validate projections; encode stages append bytes.
sequence	.block
	movem.l d2-d7/a2-a5, -(sp)
	moveq #0, d7
	move.w Attempt.Detail+package.Detail.InputCount(a5), d7
	beq.w bad
	cmpi.w #8, d7
	bhi.w bad
	movea.l package.Context.Package(a2), a4
	move.l package.Row.Inputs(a5), d0
	move.l d7, d1
	mulu.w #package.LINK_BYTES, d1
	add.l d0, d1
	bcs.w bad
	cmp.l package.Header.ProjectionLinks(a4), d1
	bhi.w bad
	adda.l d0, a4
	; The caller already owns the active copy. No package writes or second copy.
	clr.w SEQUENCE_PHASE(a5)
	moveq #0, d6
	moveq #0, d0
	move.w Attempt.Detail+package.Detail.TableProgram(a5), d0
	cmpi.w #MISSING_PROGRAM, d0
	beq.w loop
	; Package table prefix precedes operand-only semantic stages. Programs
	; that emit the instruction themselves carry no table prefix descriptor.
	movem.l d7/a4, -(sp)
	bsr.w programId
	tst.l d0
	bne.w prefixBad
	cmpi.w #package.PROGRAM_TABLE, d2
	bne.w prefixBad
	; The table owns the opcode and its operand slot. The sequence supplies
	; that slot later, so bind one empty operand for prefix emission.
	moveq #1, d5
	lea Records, a3
	bsr.w prepareExecution
	jsr encoding.table
	tst.l d0
	bne.w prefixBad
	move.l d1, d6
	movem.l (sp)+, d7/a4
	bra.w loop
prefixBad
	movem.l (sp)+, d7/a4
	bra.w bad
loop
	movem.l d6-d7/a4, -(sp)
	move.w (a4), d0
	mulu.w #package.STAGE_BYTES, d0
	movea.l package.Context.Package(a2), a4
	add.l package.Header.Stages(a4), d0
	adda.l d0, a4
	moveq #0, d0
	move.b package.SequenceStage.Kind(a4), d0
	cmpi.b #2, d0
	bhi.w stageBad
	tst.b package.SequenceStage.Reserved(a4)
	bne.w stageBad
	tst.w package.SequenceStage.Reserved2(a4)
	bne.w stageBad
	tst.w package.SequenceStage.InputCount(a4)
	beq.w stageBad
	move.w package.SequenceStage.Program(a4), Attempt.Detail+package.Detail.Program(a5)
	move.w package.SequenceStage.InputCount(a4), Attempt.Detail+package.Detail.InputCount(a5)
	move.l package.SequenceStage.Inputs(a4), package.Row.Inputs(a5)
	move.w d0, -(sp)
	cmpi.w #2, d0
	beq.w fixupProjection
	tst.w d0
	bne.w projectStage
	tst.w SEQUENCE_PHASE(a5)
	bne.w discardKind
	cmpi.w #MISSING_PROGRAM, Attempt.Detail+package.Detail.Program(a5)
	bne.w discardKind
projectStage
	bsr.w project
	tst.l d0
	bne.w projectionBad
	tst.w Unresolved
	beq.w projected
	cmpi.w #1, package.Context.Pass(a2)
	bne.w projectionBad
projected
	move.w (sp)+, d0
	beq.w next
	bra.w encodeStage
fixupProjection
	sf SizingIndependent
	bset #GEOMETRY_FIXUP_BIT, Selected+Result.Geometry+1
	bsr.w projectFixup
	bclr #GEOMETRY_FIXUP_BIT, Selected+Result.Geometry+1
	tst.l d0
	beq.w fixupProjected
	bsr.w failedProjectionGeometry
	bra.w projectionBad
fixupProjected
	addq.w #2, sp
	bra.w fixupStage
encodeStage
	bsr.w program
	tst.l d0
	bne.w stageBad
	cmpi.w #package.PROGRAM_ENCODING, d2
	bne.w stageBad
	move.w #1, SEQUENCE_PHASE(a5)
	bsr.w prepareExecution
	; Saved sequence output length is at the top of the stage frame.
	move.w 2(sp), encoding.Context.WriteOffset(a6)
	move.l package.Context.Pc(a2), encoding.Context.Pc(a6)
	move.w package.Context.Pass(a2), encoding.Context.Pass(a6)
	clr.w encoding.Context.Unstable(a6)
	clr.b encoding.Context.HasSymbol(a6)
	move.l #Records, encoding.Context.Input(a6)
	move.w Attempt.Detail+package.Detail.InputCount(a5), encoding.Context.InputCount(a6)
	move.w #4, encoding.Context.FirstInputLen(a6)
	jsr encoding.semantic
	tst.l d0
	bne.w stageBad
	move.l d1, (sp)
	bra.w next
fixupStage
	tst.w SEQUENCE_PHASE(a5)
	beq.w stageBad
	bsr.w program
	tst.l d0
	bne.w stageBad
	cmpi.w #package.PROGRAM_FIXUP, d2
	bne.w stageBad
	bsr.w prepareExecution
	move.w 2(sp), encoding.Context.WriteOffset(a6)
	move.l package.Context.Pc(a2), encoding.Context.Pc(a6)
	move.w package.Context.Pass(a2), encoding.Context.Pass(a6)
	move.l #Records, encoding.Context.Input(a6)
	move.w Attempt.Detail+package.Detail.InputCount(a5), encoding.Context.InputCount(a6)
	move.w #7, encoding.Context.FirstInputLen(a6)
	jsr encoding.semantic
	tst.l d0
	beq.w fixupExecuted
	; A failed VM may have read implicit PC before rejecting a range. Operand
	; independence alone cannot certify that failure as placement-invariant.
	bsr.w geometryUnproven
	bra.w stageBad
fixupExecuted
	move.l d1, (sp)
	bra.w next
next
	movem.l (sp)+, d6-d7/a4
	addq.l #package.LINK_BYTES, a4
	subq.w #1, d7
	bne.w loop
	tst.w SEQUENCE_PHASE(a5)
	beq.w bad
	move.l d6, d1
	lea OUTPUT, a1
	moveq #0, d0
	bra.w done
projectionBad
	; A failed projection can prove refusal before the first encoding VM.
	; A target mismatch is meaningful only as a MATCH predicate.
	cmpi.l #STABLE_PROJECTION_MISMATCH, d0
	beq.w beforeEncoding
	cmpi.l #TARGET_LITERAL_MISMATCH, d0
	bne.w discardKind
	tst.w (sp)
	bne.w discardKind
beforeEncoding
	tst.w SEQUENCE_PHASE(a5)
	bne.w discardKind
	cmpi.w #MISSING_PROGRAM, Attempt.Detail+package.Detail.TableProgram(a5)
	bne.w discardKind
	addq.l #2, sp
	movem.l (sp)+, d6-d7/a4
	bra.w done
discardKind
	addq.l #2, sp
stageBad
	movem.l (sp)+, d6-d7/a4
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a2-a5
	rts
	.bend  ; sequence

; An inconclusive encoding attempt cannot certify selection invariance. Caller
; owns failure status; preserve every register. Ordinary assembly skips proof.
geometryUnproven	.block
	btst #package.POSITION_OBSERVATION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w done
	bset #GEOMETRY_DEPENDENT_BIT, Selected+Result.Geometry+1
done
	rts
	.bend  ; geometryUnproven

; Observe bounded operands before path/product helpers evaluate scalar leaves.
; D0/CCR scratch; preserves other registers. Ordinary policy skips the scan.
observeOperandGeometry	.block
	btst #package.POSITION_OBSERVATION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w done
	tst.w Selected+Result.Geometry
	bne.w done
	movem.l d1/a0, -(sp)
	jsr references.geometryTokens
	tst.l d0
	beq.w independent
	bset #GEOMETRY_DEPENDENT_BIT, Selected+Result.Geometry+1
independent
	movem.l (sp)+, d1/a0
done
	rts
	.bend  ; observeOperandGeometry

; Failed projection predicates do not necessarily evaluate a scalar: a wrapper
; or register shape may simply mismatch. Only fully absolute original operands
; prove such failure placement-invariant. Unknown or malformed spans fail closed.
; Preserve D0 and other registers; never clear an earlier candidate observation.
; Failed VM execution has its separate implicit-PC guard above.
failedProjectionGeometry	.block
	btst #package.POSITION_OBSERVATION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w done
	tst.w Selected+Result.Geometry
	bne.w done
	movem.l d0-d2/a0-a1, -(sp)
	moveq #0, d2
next
	cmp.w OperandCount, d2
	bhs.w restored
	move.w d2, d1
	lsl.w #2, d1
	lea OperandStart, a0
	movea.l 0(a0, d1.w), a0
	lea OperandEnd, a1
	movea.l 0(a1, d1.w), a1
	bsr.w observeOperandGeometry
	tst.w Selected+Result.Geometry
	bne.w restored
	addq.w #1, d2
	bra.w next
restored
	movem.l (sp)+, d0-d2/a0-a1
done
	rts
	.bend  ; failedProjectionGeometry

; Provider calls occur only under the private observation policy. Preserve
; the original cursor on every non-handled return; no callback survives its owner.
captureScalar	.block
	btst #package.POSITION_OBSERVATION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w unhandled
	tst.l ScalarProvider
	beq.w unhandled
	movem.l a0/a3, -(sp)
	movea.l ScalarProvider, a3
	jsr (a3)
	movea.l ScalarCall.Temporary(sp), a3
	cmpi.l #SCALAR_HANDLED, d0
	beq.w handled
	movea.l ScalarCall.Cursor(sp), a0
handled
	adda.w #SCALAR_CALL_BYTES, sp
	tst.l d0
	rts
unhandled
	moveq #SCALAR_UNHANDLED, d0
	rts
	.bend  ; captureScalar

; Project a known scalar through the package's bounded 32-bit bridge.
; A0/A1=expression, A2=package.Context. Expression ABI and registers retained.
; D0/CCR=status; reject values outside signed-i32/unsigned-u32 representation.
evaluateScalar	.block
	tst.b SizingIndependent
	beq.w scalarReady
	; A compiled numeric leaf cannot observe symbols, the PC or loop state.
	jsr expression.literalCapsule
	beq.w scalarReady
	sf SizingIndependent
scalarReady
	move.l d4, -(sp)
	; Fixed VM programs have static emitted geometry. Their candidate ranges,
	; value programs and opcode inputs must not observe movable addresses unless
	; the field is explicitly owned by a later fixup. Retain observations across
	; every attempted row, including one that subsequently fails its range.
	btst #package.POSITION_OBSERVATION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w evaluate
	btst #GEOMETRY_DEPENDENT_BIT, Selected+Result.Geometry+1
	bne.w evaluate
	btst #GEOMETRY_FIXUP_BIT, Selected+Result.Geometry+1
	beq.w observe
	; Acquisition must prove the inputs of any selected absolute fixup.
	btst #package.STABLE_SELECTION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w fixupScalar
observe
	movem.l d1/a0, -(sp)
	jsr references.geometryExpression
	tst.l d0
	beq.w independent
	movem.l (sp)+, d1/a0
	bsr.w captureScalar
	cmpi.l #SCALAR_HANDLED, d0
	beq.w captured
	bset #GEOMETRY_DEPENDENT_BIT, Selected+Result.Geometry+1
	bra.w evaluate
independent
	movem.l (sp)+, d1/a0
	bra.w evaluate
fixupScalar
	; Fixup projections suppress ordinary geometry observations, but still
	; need an exact-pair provider before the strict evaluator may cancel bases.
	bsr.w captureScalar
	cmpi.l #SCALAR_HANDLED, d0
	beq.w captured
evaluate
	jsr expression.evaluateWithObservations
	move.w d4, ScalarObservation
	lsr.l #1, d4
	bra.w evaluated
captured
	move.w #3, ScalarObservation
	moveq #0, d4
	moveq #0, d0
evaluated
	tst.l d0
	bne.w done
	bsr.w observeInstability
	tst.l d2
	bne.w done
	tst.l package.Context.High(a2)
	beq.w done
	cmpi.l #-1, package.Context.High(a2)
	bne.w bad
	tst.l d1
	bmi.w ready
bad
	moveq #1, d0
	bra.w done
ready
	moveq #0, d0
done
	move.l (sp)+, d4
	tst.l d0
	rts
	.bend  ; evaluateScalar

; D2=unavailable,D4=epoch instability. Only operand zero drives widening;
; pre-resolved dependency cells still require an executed source declaration.
; All registers preserved; CCR scratch. No semantic storage policy is changed.
observeInstability	.block
	btst #package.SOURCE_AVAILABILITY_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w ordinary
	tst.l d4
	beq.w ordinary
	move.w #1, Unresolved
ordinary
	tst.w StabilityOperand
	beq.w observe
	btst #package.STABLE_SELECTION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w done
observe
	tst.l d2
	bne.w unstable
	tst.l d4
	beq.w done
unstable
	move.w #1, UnstableZero
done
	rts
	.bend  ; observeInstability

evaluateOperandZero	.block
	movea.l OperandStart, a0
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w cursorReady
	addq.l #1, a0
cursorReady
	movea.l OperandEnd, a1
	bsr.w evaluateScalar
	tst.l d0
	bne.w return
	cmpa.l a1, a0
	bne.w malformed
	tst.l d2
	beq.w return
	move.w #1, Unresolved
return
	rts
malformed
	moveq #1, d0
	rts
	.bend  ; evaluateOperandZero

storeWord	.block
	movea.l package.Context.Package(a2), a4
	tst.w package.Header.LittleEndian(a4)
	beq.w big
	move.b d1, Records
	lsr.w #8, d1
	move.b d1, Records+1
	rts
big
	move.w d1, Records
	rts
	.bend  ; storeWord

; Resolve Row.Program. Returns D0 status, D2 kind, A1/D1 bytes.
program	.block
	moveq #0, d0
	move.w Attempt.Detail+package.Detail.Program(a5), d0
	bra.w programId
	.bend  ; program

; D0=program ID; same outputs as program. D5 is preserved.
programId	.block
	movea.l package.Context.Package(a2), a4
	cmp.l package.Header.ProgramCount(a4), d0
	bhs.w bad
	mulu.w #PROGRAM_BYTES, d0
	add.l package.Header.Programs(a4), d0
	movea.l a4, a3
	adda.l d0, a3
	moveq #0, d2
	move.w package.Program.Kind(a3), d2
	move.l package.Program.Offset(a3), d1
	movea.l a4, a1
	adda.l d1, a1
	move.l package.Program.Bytes(a3), d1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	tst.l d0
	rts
	.bend  ; programId

; Materialize Row projections in the existing CSEM little-endian scalar ABI.
project	.block
	moveq #0, d7
	move.w Attempt.Detail+package.Detail.InputCount(a5), d7
	cmpi.w #16, d7
	bhi.w bad
	move.l d7, d0
	mulu.w #package.LINK_BYTES, d0
	move.l package.Row.Inputs(a5), d1
	add.l d1, d0
	bcs.w bad
	movea.l package.Context.Package(a2), a4
	cmp.l package.Header.Bytes(a4), d0
	bhi.w bad
	adda.l d1, a4
	move.l a4, Attempt.ProjectionLink(a5)
	lea Records, a3
	moveq #0, d6
loop
	cmp.w d7, d6
	bhs.w done
	tst.w d6
	beq.w recordReady
	move.b #4, (a3)+
recordReady
	movea.l Attempt.ProjectionLink(a5), a4
	movea.l package.Context.Package(a2), a0
	.LINKED_PROJECTION a0, a4, a4, d0
	clr.w ScalarObservation
	moveq #0, d0
	move.b package.Projection.Operand(a4), d0
	move.w d0, StabilityOperand
	.SELECTION_POSITION_PROJECTION Selection, package.Projection.Kind(a4)
	moveq #0, d0
	move.b package.Projection.Kind(a4), d0
	cmpi.b #0, d0
	beq.w expressionValue
	cmpi.b #1, d0
	beq.w registerValue
	cmpi.b #PROJECTION_MEMBER, d0
	beq.w memberValue
	cmpi.b #package.PROJECTION_CONSTANT, d0
	beq.w constantValue
	cmpi.b #4, d0
	beq.w namedValue
	cmpi.b #package.PROJECTION_BARE_REGISTER_UPDATE, d0
	beq.w namedValue
	cmpi.b #8, d0
	beq.w wrappedRegister
	cmpi.b #9, d0
	beq.w wrappedRegister
	cmpi.b #10, d0
	beq.w wrappedRegister
	cmpi.b #11, d0
	beq.w tupleItem
	cmpi.b #package.PROJECTION_TUPLE_VALUE, d0
	beq.w tupleItem
	cmpi.b #13, d0
	beq.w tupleItem
	cmpi.b #14, d0
	beq.w tupleItem
	cmpi.b #PROJECTION_TUPLE_IDENTITY, d0
	beq.w tupleItem
	cmpi.b #15, d0
	beq.w targetExpression
	cmpi.b #PROJECTION_TARGET_MEMBER, d0
	beq.w memberValue
	cmpi.b #17, d0
	beq.w atomicTarget
	cmpi.b #18, d0
	beq.w registerMask
	cmpi.b #PROJECTION_MEMBER_SHAPE, d0
	beq.w memberShape
	cmpi.b #PROJECTION_WRAPPED_SCALAR, d0
	beq.w wrappedScalar
	cmpi.b #PROJECTION_TUPLE_NAMED, d0
	beq.w tupleNamed
	cmpi.b #PROJECTION_SCALAR_EXPRESSION, d0
	beq.w scalarExpression
	cmpi.b #PROJECTION_CALL_REGISTER, d0
	beq.w callRegister
	cmpi.b #PROJECTION_CALL_WRAPPED_REGISTER, d0
	beq.w callRegister
	cmpi.b #PROJECTION_HASH_SCALAR, d0
	beq.w hashScalar
	cmpi.b #package.PROJECTION_NAME_UNIQUENESS, d0
	beq.w nameUniqueValue
	cmpi.b #PROJECTION_PATH, d0
	beq.w pathValue
	cmpi.b #package.PROJECTION_CALL_INDEX, d0
	beq.w callIndexValue
	cmpi.b #package.PROJECTION_BOUNDED_REGISTER, d0
	beq.w boundedValue
	cmpi.b #package.PROJECTION_REGISTER_INDEX, d0
	beq.w registerIndexValue
	cmpi.b #package.PROJECTION_CALL_REGISTER_CHOICE, d0
	beq.w callRegisterChoice
	cmpi.b #package.PROJECTION_CALL_VALUE, d0
	beq.w callScalarValue
	cmpi.b #package.PROJECTION_TUPLE_MEMBER, d0
	beq.w tupleMemberShape
	bra.w bad
expressionValue
	move.w package.ScalarProjection.Flags(a4), d0
	beq.w plainExpression
	cmpi.w #package.SCALAR_ADDRESS_IDENTITY, d0
	bne.w bad
	cmpi.b #RECIPE_SEMANTIC_BRANCH, package.Row.Recipe(a5)
	bne.w bad
	cmpi.w #1, d6
	bne.w bad
	tst.b package.Projection.Operand(a4)
	bne.w bad
	bsr.w projectionExpression
	tst.l d0
	bne.w bad
	bsr.w scalarIdentity
	bra.w valueReady
plainExpression
	bsr.w projectionExpression
	bra.w valueReady
targetExpression
	bsr.w projectionTargetExpression
	bra.w targetReady
atomicTarget
	bsr.w projectionAtomicTarget
targetReady
	cmpi.l #TARGET_LITERAL_MISMATCH, d0
	beq.w return
	bra.w valueReady
registerMask
	bsr.w projectionRegisterMask
	bra.w valueReady
registerValue
	bsr.w projectionRegister
	bra.w valueReady
callIndexValue
	bsr.w projectionCallIndex
	bra.w valueReady
boundedValue
	bsr.w projectionBoundedRegister
	bra.w valueReady
registerIndexValue
	bsr.w projectionRegisterIndex
	bra.w valueReady
callRegisterChoice
	bsr.w projectionCallRegisterChoice
	bra.w valueReady
callScalarValue
	bsr.w projectionCallValue
	bra.w valueReady
namedValue
	bsr.w projectionNamed
	bra.w valueReady
memberValue
	bsr.w projectionMember
	bra.w valueReady
memberShape
	bsr.w projectionMemberShape
	bra.w valueReady
wrappedRegister
	bsr.w projectionWrappedRegister
	bra.w valueReady
tupleMemberShape
	bsr.w tupleProjectionSpan
	bne.w valueReady
	bsr.w memberBase
	moveq #0, d3
	bra.w valueReady
tupleItem
	bsr.w projectionTupleItem
	bra.w valueReady
wrappedScalar
	bsr.w projectionWrappedScalar
	bra.w valueReady
tupleNamed
	bsr.w projectionTupleNamed
	bra.w valueReady
callRegister
	cmpi.w #$ffff, package.Projection.Class(a4)
	beq.w bad
	bsr.w operandSpan
	bne.w valueReady
	moveq #0, d1
	move.w package.Projection.Reserved(a4), d1
	cmpi.w #1, d1
	bhi.w bad
	tst.l package.Projection.Literal(a4)
	bne.w bad
	cmpi.b #PROJECTION_CALL_WRAPPED_REGISTER, package.Projection.Kind(a4)
	beq.w wrappedCall
	jsr tuples.callArgument
	bra.w callSelected
wrappedCall
	jsr tuples.callWrappedRegister
callSelected
	bne.w valueReady
	bsr.w register
	bra.w valueReady
scalarExpression
	bsr.w projectionScalarExpression
	bra.w valueReady
nameUniqueValue
	bsr.w matchNameFacts
	moveq #0, d3
	bra.w valueReady
pathValue
	sf SizingIndependent
	bsr.w operandSpan
	bne.w valueReady
	move.l d4, -(sp)
	btst #package.POSITION_OBSERVATION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w ordinaryPath
	; The path owner observes only scalar terminals actually evaluated. A
	; container mismatch is independent of the values inside that container.
	jsr paths.evaluateGeometryWithStability
	tst.l d1
	beq.w pathEvaluated
	bset #GEOMETRY_DEPENDENT_BIT, Selected+Result.Geometry+1
	bra.w pathEvaluated
ordinaryPath
	jsr paths.evaluateWithStability
pathEvaluated
	tst.l d0
	bne.w pathRestored
	bsr.w observeInstability
	tst.l d2
	beq.w pathRestored
	move.w #1, Unresolved
pathRestored
	move.l (sp)+, d4
	bra.w valueReady
hashScalar
	bsr.w projectionHashScalar
	bra.w valueReady
constantValue
	bsr.w projectionConstant
valueReady
	tst.l d0
	bne.w projectionRefused
	cmpi.b #PROJECTION_WRAPPED_SCALAR, package.Projection.Kind(a4)
	beq.w scalarDomain
	cmpi.b #PROJECTION_SCALAR_EXPRESSION, package.Projection.Kind(a4)
	beq.w scalarDomain
	cmpi.b #PROJECTION_PATH, package.Projection.Kind(a4)
	bne.w valueConstraint
scalarDomain
	btst #package.SCALAR_EXACT_SIGNED_BIT, package.Projection.Reserved+1(a4)
	beq.w valueConstraint
	; A lossless signed scalar may still be unresolved during the first pass.
	; The shared evaluator admits unsigned u32 as well; do not mistake it for
	; a negative number when this package explicitly requires signed input.
	tst.l d2
	bne.w valueConstraint
	moveq #0, d1
	tst.l d3
	bpl.w signedHigh
	moveq #-1, d1
signedHigh
	cmp.l package.Context.High(a2), d1
	beq.w valueConstraint
	move.l package.Context.High(a2), d1
	moveq #0, d0
	bsr.w rememberValueRefusal
	bra.w projectionRefused
valueConstraint
	move.w package.Projection.ValueProgram(a4), d0
	cmpi.w #MISSING_PROGRAM, d0
	beq.w store
	cmpi.b #RECIPE_SEMANTIC_BRANCH, package.Row.Recipe(a5)
	bne.w ordinaryValue
	; Keep label identity only for a check that preserved its input.
	move.l d3, -(sp)
	bsr.w valueProgram
	move.l (sp)+, d1
	tst.l d0
	bne.w bad
	move.w #1, CheckedBranch
	cmp.l d1, d3
	bne.w store
	bsr.w scalarIdentity
	bne.w bad
	bra.w store
ordinaryValue
	bsr.w valueProgram
	tst.l d0
	bne.w bad
store
	ror.w #8, d3
	swap d3
	ror.w #8, d3
	move.l d3, (a3)+
	addq.l #package.LINK_BYTES, Attempt.ProjectionLink(a5)
	addq.w #1, d6
	bra.w loop
done
	tst.w Unresolved
	beq.w ok
	cmpi.w #1, package.Context.Pass(a2)
	bne.w bad
ok
	moveq #0, d0
return
	rts
projectionRefused
	btst #package.STABLE_SELECTION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w bad
	btst #package.POSITION_OBSERVATION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w bad
	bsr.w failedProjectionGeometry
	tst.w Selected+Result.Geometry
	bne.w bad
	moveq #STABLE_PROJECTION_MISMATCH, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; project

; A4=projection. D3=literal, D0/CCR=status. Constants carry no scalar identity.
projectionConstant	.block
	tst.w package.Projection.Reserved(a4)
	bne.w bad
	move.l package.Projection.Literal(a4), d3
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectionConstant

; Match a scalar expression containing a symbol, including absolute constants.
; ExprVM supplies symbol presence. Relocatable current-PC expressions also name
; an address base, classified by the shared bounded reference proof.
projectionTargetExpression	.block
	movem.l d1-d2/d4/a0-a1/a6, -(sp)
	bsr.w targetOperand
	bne.w done
	movea.l a0, a6
	jsr expression.evaluateWithObservations
	tst.l d0
	beq.w evaluated
	movea.l a6, a0
	bsr.w captureScalar
	cmpi.l #SCALAR_HANDLED, d0
	bne.w captureFailed
	moveq #1, d4  ; the provider permits only exact symbol-pair expressions
	bra.w evaluated
captureFailed
	bsr.w failedProjectionGeometry
	moveq #1, d0
	bra.w done
evaluated
	move.l d4, -(sp)
	lsr.l #1, d4
	bsr.w observeInstability
	move.l (sp)+, d4
	andi.l #1, d4
	cmpa.l a1, a0
	bne.w bad
	tst.l d4
	bne.w targetPresent
	tst.w package.Context.Relocatable(a2)
	beq.w bad
	movea.l a6, a0
	jsr references.targets
	cmpi.l #references.STATUS_SECTION, d0
	bne.w bad
targetPresent
	tst.l d2
	beq.w matched
	move.w #1, Unresolved
matched
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/d4/a0-a1/a6
	moveq #0, d3
	tst.l d0
	rts
	.bend  ; projectionTargetExpression

; Match an immediate or direct operand that names exactly one relocation
; target. This is a package predicate, so it projects zero rather than the
; current target address; the later fixup stage resolves and records the ID.
projectionAtomicTarget	.block
	bsr.w targetOperand
	bne.w return
	bsr.w exactTarget
	tst.l d0
	bne.w return
	moveq #0, d3
return
	rts
	.bend  ; projectionAtomicTarget

; A0/A1=target operand after its optional hash. D0/CCR=status.
targetOperand	.block
	sf SizingIndependent
	bsr.w operandSpan
	bne.w done
	cmpa.l a1, a0
	bhs.w invalid
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w observe
	addq.l #1, a0
observe
	btst #package.STABLE_SELECTION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w ready
	btst #package.POSITION_OBSERVATION_POLICY_BIT, package.Context.ExpressionPolicy+1(a2)
	beq.w ready
	jsr expression.literalCapsule
	bne.w ready
	moveq #TARGET_LITERAL_MISMATCH, d0
	rts
ready
	moveq #0, d0
done
	rts
invalid
	moveq #1, d0
	rts
	.bend  ; targetOperand

; Build the package fixup VM's seven-byte numeric input records. Scalar
; expressions transport identity only when the generic affine proof succeeds.
; Hunk targets are canonical section IDs, so a PC base needs no fabricated symbol.
; The Hunk caller rejects section-bearing operands without a package fixup.
projectFixup	.block
	moveq #0, d7
	move.w Attempt.Detail+package.Detail.InputCount(a5), d7
	beq.w bad
	cmpi.w #16, d7
	bhi.w bad
	move.l d7, d0
	mulu.w #package.LINK_BYTES, d0
	move.l package.Row.Inputs(a5), d1
	add.l d1, d0
	bcs.w bad
	movea.l package.Context.Package(a2), a4
	cmp.l package.Header.Bytes(a4), d0
	bhi.w bad
	adda.l d1, a4
	move.l a4, Attempt.ProjectionLink(a5)
	lea Records, a3
	moveq #0, d6
nextFixupInput
	cmp.w d7, d6
	bhs.w good
	tst.w d6
	beq.w inputReady
	move.b #7, (a3)+
inputReady
	movea.l Attempt.ProjectionLink(a5), a4
	movea.l package.Context.Package(a2), a0
	.LINKED_PROJECTION a0, a4, a4, d0
	.SELECTION_POSITION_PROJECTION Selection, package.Projection.Kind(a4)
	cmpi.b #package.PROJECTION_CONSTANT, package.Projection.Kind(a4)
	beq.w constantValue
	cmpi.b #15, package.Projection.Kind(a4)
	beq.w scalarTarget
	; Scalar fixups share the same bounded identity proof; literals have no target.
	cmpi.b #PROJECTION_EXPRESSION, package.Projection.Kind(a4)
	beq.w scalarTarget
	cmpi.b #PROJECTION_TARGET_MEMBER, package.Projection.Kind(a4)
	beq.w memberTarget
	cmpi.b #package.PROJECTION_TUPLE_MEMBER, package.Projection.Kind(a4)
	beq.w tupleMemberTarget
	cmpi.b #package.PROJECTION_TUPLE_VALUE, package.Projection.Kind(a4)
	bne.w bad
	bsr.w operandSpan
	tst.l d0
	bne.w bad
	bsr.w tupleProjectionSpan
	tst.l d0
	bne.w bad
	bra.w targetSpanReady
tupleMemberTarget
	bsr.w tupleProjectionSpan
	bne.w bad
	bsr.w memberBase
	bne.w bad
	bra.w targetSpanReady
memberTarget
	bsr.w operandSpan
	tst.l d0
	bne.w bad
	bsr.w memberBase
	bne.w bad
	bra.w targetSpanReady
scalarTarget
	bsr.w operandSpan
	tst.l d0
	bne.w bad
targetSpanReady
	move.w #$ffff, ProjectedTarget
	move.l #references.NO_BASE, ProjectedIdentity
	cmpa.l a1, a0
	bhs.w bad
	; Validate the scalar before proving relocation identity. In pass one an
	; undefined label has no usable section provenance yet; ExprVM owns that
	; unresolved decision. Preserve the bounded span for resolved-value proof.
	movem.l a0-a1, -(sp)
	cmpi.b #package.PROJECTION_TUPLE_VALUE, package.Projection.Kind(a4)
	bne.w scalarValue
	bsr.w projectionTupleItem
	bra.w valueProjected
scalarValue
	cmpi.b #package.PROJECTION_TUPLE_MEMBER, package.Projection.Kind(a4)
	bne.w ordinaryScalar
	bsr.w evaluateScalar
	tst.l d0
	bne.w valueProjected
	cmpa.l a1, a0
	bne.w badTupleMember
	move.l d1, d3
	tst.l d2
	beq.w valueProjected
	move.w #1, Unresolved
	moveq #0, d0
	bra.w valueProjected
badTupleMember
	moveq #1, d0
	bra.w valueProjected
ordinaryScalar
	cmpi.b #PROJECTION_TARGET_MEMBER, package.Projection.Kind(a4)
	bne.w expressionValue
	bsr.w projectionMember
	bra.w valueProjected
expressionValue
	bsr.w projectionExpression
valueProjected
	movem.l (sp)+, a0-a1
	tst.l d0
	bne.w bad
	tst.w Unresolved
	bne.w targetReady
	; The immediate marker is syntax, not part of the target identity.
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w targetName
	addq.l #1, a0
targetName
	cmpa.l a1, a0
	bhs.w bad
	; Exact-name probing may advance even on failure. The bounded proof starts
	; at the original operand, not at the probe's failure cursor.
	move.l a0, -(sp)
	bsr.w exactTarget
	movea.l (sp)+, a0
	tst.l d0
	beq.w exactIdentity
	; The generic postfix proof transports one base through absolute addends.
	; Numeric evaluation still belongs to ExprVM; unsafe address algebra fails.
	cmpi.b #expression.VALUE_TAG, (a0)
	beq.w affineIdentity
	cmpi.b #expression.COMPILED_TAG, (a0)
	bne.w targetReady
affineIdentity
	; Flat arithmetic erases address provenance. A tuple fixup still
	; distinguishes an absolute displacement from a label plus an addend,
	; including when the row has a fixed width. The package owns the PC bias.
	tst.w package.Context.Relocatable(a2)
	bne.w ordinaryAffine
	cmpi.b #package.PROJECTION_TUPLE_VALUE, package.Projection.Kind(a4)
	beq.w flatTarget
	cmpi.b #package.PROJECTION_TUPLE_MEMBER, package.Projection.Kind(a4)
	beq.w flatTarget
	; Only the first scalar operand drives width selection.
	tst.b Attempt.Detail+package.Detail.Unstable(a5)
	beq.w ordinaryAffine
	tst.b package.Projection.Operand(a4)
	bne.w ordinaryAffine
	cmpi.b #PROJECTION_EXPRESSION, package.Projection.Kind(a4)
	bne.w ordinaryAffine
flatTarget
	jsr references.proveTranslation
	cmpi.l #references.STATUS_CLEAR, d0
	beq.w targetReady
	cmpi.l #references.STATUS_SECTION, d0
	bne.w bad
	; A typed section or the current PC cannot name a flat symbol.
	cmp.l package.Context.Count(a2), d1
	bhs.w bad
	bra.w bindTarget
ordinaryAffine
	jsr references.affineTarget
	cmpi.l #references.STATUS_BAD, d0
	beq.w bad
	cmpi.l #references.STATUS_SECTION, d0
	bne.w targetReady
	bra.w bindTarget
exactIdentity
	cmpi.l #references.CURRENT_PC_BASE, d1
	beq.w bindTarget
	cmp.l package.Context.Count(a2), d1
	bhs.w bad
	movea.l package.Context.Defined(a2), a0
	tst.b 0(a0, d1.l)
	beq.w targetReady
	cmpi.b #dependencies.ABSOLUTE, 0(a0, d1.l)
	beq.w targetReady
	cmpi.b #mutable.DEFINED, 0(a0, d1.l)
	beq.w targetReady
	cmpi.b #mutable.SNAPSHOT_ABSOLUTE, 0(a0, d1.l)
	beq.w targetReady
bindTarget
	; Keep a source identity separate from canonical Hunk section provenance.
	; Typed section-only proofs cannot identify a module fragment or import.
	cmpi.l #references.CURRENT_PC_BASE, d1
	bhi.w identityReady
	move.l d1, ProjectedIdentity
identityReady
	tst.w package.Context.Relocatable(a2)
	beq.w storeTarget
	jsr references.baseSection
	bne.w bad
storeTarget
	move.w d1, ProjectedTarget
targetReady
	moveq #0, d0
	cmpi.w #$ffff, ProjectedTarget
	beq.w targetFlagReady
	moveq #1, d0
targetFlagReady
	tst.w Unresolved
	beq.w valueReady
	cmpi.w #1, package.Context.Pass(a2)
	bne.w bad
	ori.b #2, d0
	move.w #$ffff, ProjectedTarget
	move.l #references.NO_BASE, ProjectedIdentity
valueReady
	move.l d6, d1
	lsl.l #2, d1
	lea InputIdentities, a0
	move.l ProjectedIdentity, 0(a0, d1.l)
	move.b d0, (a3)+
	ror.w #8, d3
	swap d3
	ror.w #8, d3
	move.l d3, (a3)+
	move.w ProjectedTarget, (a3)+
	addq.l #package.LINK_BYTES, Attempt.ProjectionLink(a5)
	addq.w #1, d6
	bra.w nextFixupInput
constantValue
	; Fixup literals are resolved independently of earlier symbolic inputs.
	; The selector contract does not admit value-program-wrapped literals.
	cmpi.w #MISSING_PROGRAM, package.Projection.ValueProgram(a4)
	bne.w bad
	bsr.w projectionConstant
	bne.w bad
	move.w #$ffff, ProjectedTarget
	move.l #references.NO_BASE, ProjectedIdentity
	moveq #0, d0
	bra.w valueReady
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectFixup

projectionExpression	.block
	bsr.w operandSpan
	tst.l d0
	bne.w return
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w ready
	addq.l #1, a0
ready
	bsr.w evaluateScalar
	tst.l d0
	bne.w return
	cmpa.l a1, a0
	bne.w bad
	move.l d1, d3
	tst.l d2
	beq.w return
	move.w #1, Unresolved
return
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectionExpression

; Require the package-selected immediate wrapper before ordinary scalar
; evaluation. A4=projection; D0=status, D3=value on success; CCR unspecified.
projectionHashScalar	.block
	tst.w package.Projection.Class(a4)
	bne.w bad
	tst.l package.Projection.Literal(a4)
	bne.w bad
	tst.w package.Projection.Reserved(a4)
	bne.w bad
	bsr.w operandSpan
	bne.w done
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w bad
	bra.w projectionExpression
bad
	moveq #1, d0
done
	rts
	.bend  ; projectionHashScalar

; Bind optional scalar address identity after expression validation. In Hunk
; mode the bounded affine proof supplies a canonical section for symbols or PC.
; Flat mode retains exact symbol identity; unresolved and absolute values have none.
; D0/CCR=status; all projected values and caller registers are retained.
scalarIdentity	.block
	movem.l d1-d3/a0-a1, -(sp)
	bsr.w operandSpan
	tst.l d0
	bne.w done
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w target
	addq.l #1, a0
target
	tst.w package.Context.Relocatable(a2)
	beq.w exact
	tst.w Unresolved
	bne.w absent
	cmpi.b #expression.VALUE_TAG, (a0)
	beq.w affineIdentity
	cmpi.b #expression.COMPILED_TAG, (a0)
	bne.w exact
affineIdentity
	jsr references.affineTarget
	cmpi.l #references.STATUS_BAD, d0
	beq.w bad
	cmpi.l #references.STATUS_SECTION, d0
	bne.w absent
	bra.w bind
exact
	bsr.w exactTarget
	tst.l d0
	bne.w absent
	cmp.l package.Context.Count(a2), d1
	bhs.w bad
	movea.l package.Context.Defined(a2), a0
	tst.b 0(a0, d1.l)
	beq.w absent
	cmpi.b #dependencies.ABSOLUTE, 0(a0, d1.l)
	beq.w absent
	cmpi.b #mutable.DEFINED, 0(a0, d1.l)
	beq.w absent
	cmpi.b #mutable.SNAPSHOT_ABSOLUTE, 0(a0, d1.l)
	beq.w absent
bind
	move.l d1, ScalarOriginalIdentity
	tst.w package.Context.Relocatable(a2)
	beq.w store
	jsr references.baseSection
	bne.w bad
store
	move.w d1, ScalarTarget
absent
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; scalarIdentity

projectionRegister	.block
	bsr.w operandSpan
	tst.l d0
	bne.w return
	bsr.w register
return
	rts
	.bend  ; projectionRegister

	.include "branch_sizing.i"
	.include "register_constraints.i"

; Package register-index projection, with an optional alternative class or second lookup.
; The result is the unsigned index (or XOR), shifted then masked.
projectionRegisterIndex	.block
	cmpi.b #16, package.RegisterIndexProjection.Shift(a4)
	bhs.w bad
	cmpi.w #$ffff, package.Projection.Class(a4)
	beq.w bad
	cmpi.b #$ff, package.RegisterIndexProjection.OtherOperand(a4)
	bne.w primaryPair
	cmpi.w #$ffff, package.RegisterIndexProjection.OtherClass(a4)
	beq.w primaryOnly
	move.w package.RegisterIndexProjection.OtherClass(a4), d0
	cmp.w package.Projection.Class(a4), d0
	beq.w bad
	bsr.w projectionRegister
	beq.w project
	; Another class for the very same operand. Retry only its register lookup.
	move.l a4, -(sp)
	suba.w #PROJECTION_BYTES, sp
	move.b package.Projection.Operand(a4), package.Projection.Operand(sp)
	move.w package.RegisterIndexProjection.OtherClass(a4), package.Projection.Class(sp)
	movea.l sp, a4
	bsr.w projectionRegister
	adda.w #PROJECTION_BYTES, sp
	movea.l (sp)+, a4
	tst.l d0
	bne.w done
	bra.w project
primaryOnly
	bsr.w projectionRegister
	bne.w done
	bra.w project
primaryPair
	bsr.w projectionRegister
	bne.w done
paired
	cmpi.b #MAX_OPERANDS-1, package.RegisterIndexProjection.OtherOperand(a4)
	bhi.w bad
	cmpi.w #$ffff, package.RegisterIndexProjection.OtherClass(a4)
	beq.w bad
	move.l d3, -(sp)
	move.l a4, -(sp)
	suba.w #PROJECTION_BYTES, sp
	move.b package.RegisterIndexProjection.OtherOperand(a4), package.Projection.Operand(sp)
	move.w package.RegisterIndexProjection.OtherClass(a4), package.Projection.Class(sp)
	movea.l sp, a4
	bsr.w projectionRegister
	adda.w #PROJECTION_BYTES, sp
	movea.l (sp)+, a4
	move.l (sp)+, d1
	tst.l d0
	bne.w done
	eor.w d1, d3
project
	moveq #0, d1
	move.b package.RegisterIndexProjection.Shift(a4), d1
	lsr.w d1, d3
	and.w package.RegisterIndexProjection.Mask(a4), d3
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; projectionRegisterIndex

projectionCallRegisterChoice	.block
	cmpi.b #16, package.RegisterIndexProjection.Shift(a4)
	bhs.w bad
	move.w package.Projection.Class(a4), d0
	cmpi.w #$ffff, d0
	beq.w bad
	move.w package.RegisterIndexProjection.OtherClass(a4), d1
	cmpi.w #$ffff, d1
	beq.w bad
	cmp.w d0, d1
	beq.w bad
	bsr.w operandSpan
	bne.w bad
	moveq #0, d1
	move.b package.RegisterIndexProjection.OtherOperand(a4), d1
	cmpi.w #1, d1
	bhi.w bad
	jsr tuples.callArgument
	bne.w bad
	movem.l a0-a1, -(sp)
	bsr.w register
	movem.l (sp)+, a0-a1
	tst.l d0
	beq.w project
	move.l a4, -(sp)
	suba.w #PROJECTION_BYTES, sp
	move.w package.RegisterIndexProjection.OtherClass(a4), package.Projection.Class(sp)
	movea.l sp, a4
	bsr.w register
	adda.w #PROJECTION_BYTES, sp
	movea.l (sp)+, a4
	tst.l d0
	bne.w bad
project
	moveq #0, d1
	move.b package.RegisterIndexProjection.Shift(a4), d1
	lsr.w d1, d3
	and.w package.RegisterIndexProjection.Mask(a4), d3
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectionCallRegisterChoice

projectionCallValue	.block
	tst.w package.Projection.Class(a4)
	bne.w bad
	tst.l package.Projection.Literal(a4)
	bne.w bad
	bsr.w operandSpan
	bne.w bad
	moveq #0, d1
	move.w package.Projection.Reserved(a4), d1
	cmpi.w #1, d1
	bhi.w bad
	jsr tuples.callArgument
	bne.w bad
	; Dotted calls preserve numeric syntax, including literals supplied by
	; operand surfaces. An exact number has no references or placement effects.
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #source.NUMBER_BYTES, d0
	bne.w capsule
	cmpi.b #abi.PRVM_TOKEN_KIND_NUMBER, (a0)
	bne.w capsule
	move.l source.NumberToken.Value(a0), d3
	moveq #0, d2
	bra.w done
capsule
	bsr.w evaluateScalar
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	move.l d1, d3
	tst.l d2
	beq.w done
	move.w #1, Unresolved
done
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectionCallValue

projectionNamed	.block
	bsr.w operandSpan
	tst.l d0
	bne.w return
	cmpi.b #package.PROJECTION_BARE_REGISTER_UPDATE, package.Projection.Kind(a4)
	bne.w name
	jsr nested.rawRegisterUpdate
	bne.w return
	cmp.l package.Projection.Literal(a4), d1
	bne.w bad
name
	bsr.w exactName
	tst.l d0
	bne.w return
	cmp.w package.Projection.Class(a4), d1
	bne.w bad
	moveq #0, d3
	moveq #0, d0
return
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectionNamed

; A0/A1=bounded member wrapper, A4=package projection. Return the compiled
; scalar base in A0/A1 after validating the package's numeric field identity.
; D0/CCR=status; clobbers A0/A1/A6. No field spelling or value is interpreted.
; A0/A1 bound a complete operand. Preserve the hash in the operand record,
; while structural member checks inspect the expression inside it.
skipHashPrefix	.block
	cmpa.l a1, a0
	bhs.w done
	cmpi.b #abi.PRVM_TOKEN_KIND_HASH, (a0)
	bne.w done
	addq.l #1, a0
done
	rts
	.bend  ; skipHashPrefix

memberBase	.block
	bsr.w skipHashPrefix
	jsr shapes.isMember
	beq.w bad
	movea.l a1, a6
	subq.l #6, a6
	moveq #0, d0
	move.b 3(a6), d0
	lsl.w #8, d0
	move.b 4(a6), d0
	cmp.w package.Projection.Class(a4), d0
	bne.w bad
	addq.l #1, a0
	movea.l a6, a1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; memberBase

; Shape-only package predicates validate the wrapper without evaluating its
; base. Forward and section-bearing names therefore remain valid matches.
projectionMemberShape	.block
	bsr.w operandSpan
	tst.l d0
	bne.w return
	bsr.w memberBase
return
	moveq #0, d3
	tst.l d0
	rts
	.bend  ; projectionMemberShape

projectionMember	.block
	bsr.w operandSpan
	tst.l d0
	bne.w return
	bsr.w memberBase
	bne.w return
	bsr.w evaluateScalar
	tst.l d0
	bne.w return
	cmpa.l a1, a0
	bne.w bad
	move.l d1, d3
	tst.l d2
	beq.w return
	move.w #1, Unresolved
return
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectionMember

projectionWrappedRegister	.block
	bsr.w operandSpan
	tst.l d0
	bne.w return
	move.l a1, d0
	sub.l a0, d0
	cmpi.b #9, package.Projection.Kind(a4)
	beq.w tailUpdate
	cmpi.b #10, package.Projection.Kind(a4)
	beq.w headUpdate
	cmpi.l #6, d0
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)+
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -1(a1)
	bne.w bad
	subq.l #1, a1
	bra.w projectRegister
tailUpdate
	cmpi.l #7, d0
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)+
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -2(a1)
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_PLUS, -1(a1)
	bne.w bad
	subq.l #2, a1
	bra.w projectRegister
headUpdate
	cmpi.l #7, d0
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_MINUS, (a0)+
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)+
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -1(a1)
	bne.w bad
	subq.l #1, a1
projectRegister
	bsr.w register
return
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectionWrappedRegister

; Tuple fields retain exact arity and item index from the package selector.
; Shared bounds expose scalar/name leaves; classes and qualifiers remain package data.
; Tuple structure and plain register names are fixed in the prepared view.
; Scalar leaves use evaluateScalar's normal proof. Products may evaluate
; another expression before exposing a register, even on a failed candidate.
projectionTupleItem	.block
	cmpi.b #14, package.Projection.Kind(a4)
	beq.w arity
	bsr.w tupleProjectionSpan
	bne.w return
	cmpi.b #package.PROJECTION_TUPLE_VALUE, package.Projection.Kind(a4)
	beq.w scalar
	cmpi.b #PROJECTION_TUPLE_IDENTITY, package.Projection.Kind(a4)
	beq.w identity
	bsr.w tupleRegisterLeaf
	bne.w return
	cmpi.b #11, package.Projection.Kind(a4)
	beq.w register
	cmpi.b #13, package.Projection.Kind(a4)
	bne.w bad
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	bne.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a0)
	bhi.w bad
	moveq #0, d0
	move.b 3(a0), d0
	cmp.w package.Projection.Literal+2(a4), d0
	bne.w bad
	moveq #0, d1
	move.b 1(a0), d1
	lsl.w #8, d1
	move.b 2(a0), d1
	bra.w lookupRegister
identity
	sf SizingIndependent
	bsr.w observeOperandGeometry
	movem.l d4-d5, -(sp)
	moveq #1, d4
	moveq #0, d5
	move.w package.Projection.Class(a4), d5
	jsr products.resolveIdentity
	movem.l (sp)+, d4-d5
	bra.w return
scalar
	bsr.w evaluateScalar
	tst.l d0
	bne.w return
	cmpa.l a1, a0
	bne.w bad
	move.l d1, d3
	tst.l d2
	beq.w return
	move.w #1, Unresolved
	bra.w return
arity
	bsr.w operandSpan
	bne.w return
	moveq #0, d0
	move.w package.Projection.Class(a4), d0
	moveq #0, d1
	jsr tuples.select
return
	tst.l d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; projectionTupleItem

; A0/A1=selected tuple leaf, A4=package projection. Unscaled names stay
; intact. A product may expose its opposite child only after ExprVM proves
; the package-selected identity. A0/A1=selected name; D0/CCR=status.
tupleRegisterLeaf	.block
	cmpi.b #products.BINARY_TAG, (a0)
	bne.w plain
	sf SizingIndependent
	bsr.w observeOperandGeometry
	movem.l d4-d5, -(sp)
	moveq #0, d4
	moveq #0, d5
	move.w package.Projection.Literal(a4), d5
	jsr products.resolveIdentity
	movem.l (sp)+, d4-d5
	rts
plain
	moveq #0, d0
	rts
	.bend  ; tupleRegisterLeaf

; A4=descriptor. Return A0/A1 as its bounded tuple leaf, D0/CCR=status.
; Other clobbers match operandSpan and tuples.select; no value is evaluated.
tupleProjectionSpan	.block
	bsr.w operandSpan
	bne.w done
	moveq #0, d0
	move.b package.Projection.Reserved(a4), d0
	beq.w arityReady
	cmpi.l #2, d0
	blo.w bad
	cmpi.l #3, d0
	bhi.w bad
arityReady
	moveq #0, d1
	move.b package.Projection.Reserved+1(a4), d1
	jsr tuples.select
	bra.w done
bad
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; tupleProjectionSpan

; Complete tuple structure disproves a scalar root without evaluating values.
; D0=arity (2/3), or zero unknown; other registers preserved.
tupleArity	.block
	movem.l d3/a0-a1, -(sp)
	jsr tuples.count
	tst.l d0
	bne.w unknown
	move.l d3, d0
	bra.w done
unknown
	moveq #0, d0
done
	movem.l (sp)+, d3/a0-a1
	tst.l d0
	rts
	.bend  ; tupleArity

projectionScalarExpression	.block
	bsr.w operandSpan
	bne.w done
	jsr shapes.isScalar
	cmpi.l #1, d0
	bne.w bad
	bra.w projectionExpression
bad
	moveq #1, d0
done
	rts
	.bend

projectionWrappedScalar	.block
	bsr.w operandSpan
	bne.w done
	tst.w package.Projection.Class(a4)
	beq.w parenthesized
	cmpi.w #1, package.Projection.Class(a4)
	bne.w strictParenthesis
	jsr wrappers.bracket
	bra.w wrapped
strictParenthesis
	cmpi.w #2, package.Projection.Class(a4)
	bne.w bad
	move.l a6, -(sp)
	movea.l package.Context.Package(a2), a6
	moveq #0, d0
	move.b package.Header.TargetFlags(a6), d0
	movea.l (sp)+, a6
	beq.w bad
	subq.w #1, d0
	cmp.l package.Projection.Literal(a4), d0
	bne.w bad
	moveq #0, d0
	move.b package.Projection.Operand(a4), d0
	addi.w #source.ABSOLUTE_FACT_SHIFT, d0
	moveq #0, d1
	move.b OperandNameFacts+source.NameFacts.Valid, d1
	btst d0, d1
	beq.w bad
parenthesized
	jsr wrappers.scalar
wrapped
	bne.w done
	bsr.w evaluateScalar
	tst.l d0
	bne.w done
	cmpa.l a1, a0
	bne.w bad
	move.l d1, d3
	tst.l d2
	beq.w done
	move.w #1, Unresolved
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	rts
	.bend

projectionTupleNamed	.block
	bsr.w operandSpan
	bne.w done
	jsr wrappers.tuple
	bne.w done
	movea.l a6, a0
	lea 4(a0), a1
	bsr.w exactName
	bne.w done
	cmp.w package.Projection.Class(a4), d1
	bne.w bad
	moveq #0, d3
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	rts
	.bend

; Project a package-mapped register mask through the reusable bounded list
; parser. The map and reversal reside in this row's projection metadata.
projectionRegisterMask	.block
	bsr.w operandSpan
	tst.l d0
	bne.w return
	movem.l a4-a5, -(sp)
	movea.l package.Context.Package(a2), a5
	jsr register_mask.project
	movem.l (sp)+, a4-a5
return
	rts
	.bend  ; projectionRegisterMask

operandSpan	.block
	moveq #0, d0
	move.b package.Projection.Operand(a4), d0
	bra.w operandIndexSpan
	.bend  ; operandSpan

operandIndexSpan	.block
	cmp.w OperandCount, d0
	bhs.w bad
	lsl.w #2, d0
	lea OperandStart, a1
	movea.l 0(a1, d0.w), a0
	lea OperandEnd, a1
	movea.l 0(a1, d0.w), a1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; operandIndexSpan

; A0/A1=operand; D0=status,D1=numeric symbol ID or CURRENT_PC_BASE.
; Exact ExprVM leaves retain their identity without evaluating source syntax.
; The PC leaf is a target only inside relocatable output; flat PC is absolute.
exactTarget	.block
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	bne.w symbol
	cmpi.b #expression.COMPILED_TAG, (a0)
	bne.w plain
	cmpi.b #2, 1(a0)
	bne.w bad
	cmpi.b #exprvm.EXPRVM_OPCODE_PUSH_CURRENT_ADDR, 2(a0)
	bne.w bad
	tst.b 3(a0)
	bne.w bad
	tst.w package.Context.Relocatable(a2)
	beq.w bad
	tst.w package.Context.CurrentSection(a2)
	beq.w bad
	move.l #references.CURRENT_PC_BASE, d1
	bra.w ready
symbol
	cmpi.l #6, d0
	bne.w plain
	cmpi.b #expression.COMPILED_TAG, (a0)
	bne.w plain
	cmpi.b #4, 1(a0)
	bne.w bad
	cmpi.b #exprvm.EXPRVM_OPCODE_PUSH_SYMBOL, 2(a0)
	bne.w bad
	tst.b 5(a0)
	bne.w bad
	moveq #0, d1
	move.b 4(a0), d1
	lsl.w #8, d1
	move.b 3(a0), d1
ready
	movea.l a1, a0
	moveq #0, d0
	rts
plain
	bsr.w exactName
	rts
bad
	moveq #1, d0
	rts
	.bend  ; exactTarget

; A0/A1=operand; D0=status, D1=name ID on success. Advances A0; CCR=D0.
; Only an exact unqualified numeric name can prove a package predicate.
exactName	.block
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	bne.w bad
	moveq #0, d0
	move.b (a0)+, d0
	cmpi.b #abi.PRVM_TOKEN_KIND_IDENTIFIER, d0
	beq.w symbol
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, d0
	bne.w bad
symbol
	moveq #0, d1
	move.b (a0)+, d1
	lsl.w #8, d1
	move.b (a0)+, d1
	tst.b (a0)+
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; exactName

; Exact numeric name plus package register-class lookup.
register	.block
	bsr.w exactName
	tst.l d0
	beq.w lookup
	rts
lookup
	bra.w lookupRegister
	.bend  ; register

lookupRegister	.block
	movea.l package.Context.Package(a2), a6
	jsr candidateRanges.registerSpan
	move.l d0, d2
loop
	tst.l d2
	beq.w bad
	cmp.w (a6), d1
	bne.w next
	move.w package.Projection.Class(a4), d0
	cmp.w 2(a6), d0
	beq.w matchClass
	; Match-only distinct call pairs can name an alternative class.
	cmpi.b #package.PROJECTION_CALL_INDEX, package.Projection.Kind(a4)
	bne.w wrappedChoice
	cmpi.b #package.CALL_INDEX_DISTINCT_CHOICE, package.CallIndexProjection.Alignment(a4)
	bne.w next
	move.w package.CallIndexProjection.Mask(a4), d0
	bra.w compareChoice
wrappedChoice
	; Wrapped register projections may declare a second acceptable class.
	; Other projection kinds retain their exact single-class semantics.
	cmpi.b #8, package.Projection.Kind(a4)
	blo.w next
	cmpi.b #10, package.Projection.Kind(a4)
	bhi.w next
	cmpi.w #1, package.Projection.Literal+2(a4)
	bne.w next
	move.w package.Projection.Literal(a4), d0
compareChoice
	cmp.w 2(a6), d0
	bne.w next
matchClass
	moveq #0, d3
	move.w 4(a6), d3
	moveq #0, d0
	rts
next
	addq.l #package.REGISTER_BYTES, a6
	subq.l #1, d2
	bra.w loop
bad
	moveq #1, d0
	rts
	.bend  ; lookupRegister

valueProgram	.block
	movem.l d1-d2/d4-d7/a0-a6, -(sp)
	movea.l package.Context.Package(a2), a6
	moveq #0, d1
	move.w d0, d1
	cmp.l package.Header.ProgramCount(a6), d1
	bhs.w bad
	mulu.w #PROGRAM_BYTES, d1
	add.l package.Header.Programs(a6), d1
	movea.l a6, a0
	adda.l d1, a0
	cmpi.w #package.PROGRAM_VALUE, package.Program.Kind(a0)
	bne.w bad
	moveq #1, d2
	moveq #0, d4
	move.w package.Program.Context(a0), d0
	beq.w inputs
	sf SizingIndependent
	cmpi.w #package.PROGRAM_CONTEXT_PC, d0
	beq.w position
	cmpi.w #package.PROGRAM_CONTEXT_SYMBOL, d0
	beq.w symbol
	subi.w #package.PROGRAM_CONTEXT_STATE, d0
	movea.l a6, a2
	jsr state.read
	bne.w bad
	move.l d1, d4
	bra.w contextual
position
	move.l package.Context.Pc(a2), d4
	bset #GEOMETRY_DEPENDENT_BIT, Selected+Result.Geometry+1
	bra.w contextual
symbol
	move.w ScalarObservation, d0
	btst #0, d0
	beq.w contextual
	moveq #2, d4
	btst #1, d0
	beq.w contextual
	moveq #1, d4
contextual
	addq.l #1, d2
inputs
	movea.l a6, a1
	adda.l package.Program.Offset(a0), a1
	move.l package.Program.Bytes(a0), d1
	movea.l 32(sp), a0  ; expression context saved at entry
	move.l d4, -(sp)
	move.l d3, -(sp)
	movea.l sp, a2
	; A bounded member expression retains its evaluator high word. Do not
	; reinterpret a genuine negative as an unsigned literal or infer the
	; domain of unrelated register/constant projections from stale state.
	tst.l d3
	bpl.w signedInput
	cmpi.b #PROJECTION_MEMBER, package.Projection.Kind(a4)
	beq.w memberInput
	cmpi.b #PROJECTION_TARGET_MEMBER, package.Projection.Kind(a4)
	bne.w signedInput
memberInput
	tst.l package.Context.High(a0)
	bne.w signedInput
	jsr value.executeUnsigned
	bra.w evaluated
signedInput
	jsr value.execute
evaluated
	addq.l #8, sp
	cmpi.l #2, d0
	bne.w done
	move.l d4, d0
	moveq #0, d1
	tst.l d3
	bpl.w refusedValue
	moveq #-1, d1
refusedValue
	movea.l 32(sp), a2  ; retained package context
	bsr.w rememberValueRefusal
	moveq #2, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/d4-d7/a0-a6
	tst.l d0
	rts
	.bend  ; valueProgram

; D0=constraint kind (0 range or 1 alignment), D1/D3=high/low scalar.
; A2/A5=context/row. Retain the first applicable failure while other forms run.
rememberValueRefusal	.block
	tst.l ValueDiagnostic+package.DiagnosticResult.Text
	bne.w done
	tst.w Attempt.Detail+package.Detail.Diagnostic(a5)
	beq.w done
	movem.l d1-d2/a0-a1, -(sp)
	movea.l package.Context.Package(a2), a0
	adda.l package.Header.DiagnosticPool(a0), a0
	moveq #0, d2
	move.w Attempt.Detail+package.Detail.Diagnostic(a5), d2
	lea -1(a0, d2.l), a0
	lea package.DIAGNOSTIC_LENGTHS(a0), a1
	moveq #0, d2
	tst.l d0
	beq.w lengths
	move.b (a0)+, d2
	adda.l d2, a1
	move.b (a0)+, d2
	adda.l d2, a1
lengths
	move.b (a0)+, d2
	move.w d2, ValueDiagnostic+package.DiagnosticResult.Prefix
	move.b (a0), d2
	move.w d2, ValueDiagnostic+package.DiagnosticResult.Suffix
	or.b -(a0), d2
	beq.w restored
	move.l a1, ValueDiagnostic+package.DiagnosticResult.Text
	move.l d1, ValueDiagnostic+package.DiagnosticResult.High
	move.l d3, ValueDiagnostic+package.DiagnosticResult.Low
restored
	movem.l (sp)+, d1-d2/a0-a1
done
	rts
	.bend  ; rememberValueRefusal

; Own the minimal execution state; no service or assembler globals are imported.
; A6=context; D2 program kind and all other registers remain live.
; Fixups are a bounded numeric side channel consumed by the assembly layer.
prepareExecution	.block
	lea Execution, a6
	move.l #OUTPUT, encoding.Context.OUTPUT(a6)
	move.l #4096, encoding.Context.Capacity(a6)
	clr.w encoding.Context.WriteOffset(a6)
	move.w #FIXUP_CAPACITY, encoding.Context.FixupCapacity(a6)
	move.l #Selected+Result.FixupOffsets, encoding.Context.FixupOffsets(a6)
	move.l #Selected+Result.FixupAddends, encoding.Context.FixupAddends(a6)
	move.l #Selected+Result.FixupWidths, encoding.Context.FixupWidths(a6)
	move.l #Selected+Result.FixupTargets, encoding.Context.FixupTargets(a6)
	move.l #InputIdentities, encoding.Context.InputIdentities(a6)
	move.l #Selected+Result.FixupIdentities, encoding.Context.FixupIdentities(a6)
	move.w ScalarTarget, encoding.Context.InputTarget(a6)
	clr.w encoding.Context.MnemonicLength(a6)
	rts
	.bend  ; prepareExecution
	.endsection
	.endmodule
