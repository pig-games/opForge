; Resolve numeric register candidates in their consuming package projections.
; @opforge-owner: opforge.assembler.prepare.operand_binding
	.module opforge.assembler.prepare.operand_binding
	.cpu 68020
	.include "../../debug/telemetry_macros.i"
	.use opforge.packages.format as package
	.use opforge.packages.candidate_ranges as candidateRanges
	.include "../../packages/candidate_tables.i"
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.assembler.prepare.register_mask as masks
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.prepare.products as products
	.use opforge.vm.prvm.abi as abi
	.priv
STATUS_OK = 0
STATUS_MISMATCH = 1
STATUS_INVALID = 2
MAX_OPERANDS = package.OPERAND_LIMIT
.if MAX_OPERANDS > 8
.error "whole operand coverage must fit one byte"
.endif
TOKEN_HASH = 8
TOKEN_MINUS = 19
TOKEN_LIST = 22
NameToken	.struct
Kind	.byte ?
Name	.word ?
Qualifier	.byte ?
	.endstruct
NAME_BYTES = NameToken.Qualifier+1
Work	.struct
NameFacts	.res source.NAME_FACTS_BYTES
Record	.long ?
Capacity	.long ?
Package	.long ?
Scopes	.long ?
Bytes	.word ?
Name	.word ?
Qualifier	.byte ?
Shape	.byte ?
Count	.word ?
Starts	.res MAX_OPERANDS*2
Ends	.res MAX_OPERANDS*2
Trial	.res source.MAX_LINE
Result	.res source.MAX_LINE
Policy	.long ?
Tail	.word ?
Proven	.word ?
TrialCall	.word ?
CallProven	.word ?
TrialAdditive	.word ?
ResultAdditive	.word ?
FactsOutput	.long ?
TrialAbsolute	.byte ?
ResultAbsolute	.byte ?
TrialWhole	.byte ?
ResultWhole	.byte ?
TrialUsed	.res scopes.REFERENCE_MASK_BYTES
ResultUsed	.res scopes.REFERENCE_MASK_BYTES
Diagnostic	.long ?  ; template in high word, packed source offset+1 in low word
KnownMnemonic	.word ?
Owners	.long ?
Resume	.word ?
SyntaxStart	.long ?
SyntaxEnd	.long ?
SyntaxStatus	.long ?
Flat	.word ?  ; first byte set only for unnested operands without candidates
	.endstruct
WORK_BYTES = Work.Flat+2
	.section code, kind=code
	.pub

; A0/A1=bounded packed record. D0=0 instruction,1 skipped,2 malformed;
; success A0=instruction head. Other registers preserved; CCR reflects D0.
; Shared label/head frontier for normalization and consuming register proofs.
instructionHead	.block
	move.b 1(a0), d0
	andi.b #source.FLAG_OMIT+source.FLAG_LAYOUT+source.FLAG_PLAN+scopes.LEXICAL_BLOCK, d0
	bne.w skip
	lea 4(a0), a0
	cmpa.l a1, a0
	bhs.w skip
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a0)
	bhi.w skip
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	blo.w malformed
	cmpi.l #5, d0
	blo.w head
	cmpi.b #abi.PRVM_TOKEN_KIND_COLON, 4(a0)
	bne.w declaration
	addq.l #5, a0
	bra.w head
declaration
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, 4(a0)
	beq.w skip
	cmpi.b #source.TOKEN_MUTABLE_DECLARATION, 4(a0)
	beq.w skip
	cmpi.b #source.TOKEN_CONDITIONAL_DECLARATION, 4(a0)
	beq.w skip
	cmpi.b #source.TOKEN_IGNORED_DECLARATION, 4(a0)
	beq.w skip
	cmpi.b #source.TOKEN_UPDATE_FIRST, 4(a0)
	blo.w head
	cmpi.b #source.TOKEN_UPDATE_LAST, 4(a0)
	bls.w skip
head
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	blo.w skip
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a0)
	bhi.w skip
	moveq #STATUS_OK, d0
	rts
skip
	moveq #STATUS_MISMATCH, d0
	rts
malformed
	moveq #STATUS_INVALID, d0
	rts
	.bend  ; instructionHead

; A0=mutable raw writer record,A1=validated package,A2=scope state.
; D0/CCR=status (zero success); all other registers preserved. Scratch is
; stack-owned. Every row probes a private copy; failed projections cannot
; publish names or lose source origins. Scalar projections never promote.
line	.block
	move.l a3, -(sp)
	suba.l a3, a3
	bsr.w lineWithReferences
	movea.l (sp)+, a3
	tst.l d0
	rts
	.bend  ; line

; Same ABI as line, A3=caller-owned REFERENCE_POLICY_BYTES (or zero).
; The descriptor is invalid until a complete structural row proof publishes it.
lineWithReferences	.block
	move.l a4, -(sp)
	moveq #0, d0  ; legacy borrowed records have no growth capacity
	suba.l a4, a4
	bsr.w lineWithFacts
	movea.l (sp)+, a4
	tst.l d0
	rts
	.bend  ; lineWithReferences

; A4 optionally names original syntax facts; D0 is writable record capacity.
; An absent fact cannot establish a complete NameUniqueness row proof.
lineWithFacts	.block
	move.l d1, -(sp)
	bsr.w lineWithRefusal
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; lineWithFacts

; As lineWithFacts; D1 is zero or a template and its packed source offset+1.
lineWithRefusal	.block
	moveq #0, d1
	bra.w lineWithIndex
	.bend  ; lineWithRefusal

; Same ABI as lineWithRefusal. D1 in = index for A1 or zero to scan
; the entire table. Owner traversal is local to this invocation.
lineWithIndex	.block
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_OPERAND
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #WORK_BYTES, sp
	movea.l sp, a6
	move.l d1, Work.Owners(a6)
	clr.l Work.SyntaxStart(a6)  ; no span in this frame starts at zero
	move.l d0, Work.Capacity(a6)
	move.l a0, Work.Record(a6)
	move.l a1, Work.Package(a6)
	move.l a2, Work.Scopes(a6)
	move.l a3, Work.Policy(a6)
	move.l a3, d0
	beq.w policyReady
	clr.w scopes.ReferencePolicy.Valid(a3)
	clr.w scopes.ReferencePolicy.Additive(a3)
	clr.w scopes.ReferencePolicy.Update(a3)
policyReady
	move.l a4, Work.FactsOutput(a6)
	clr.l Work.Diagnostic(a6)
	clr.w Work.KnownMnemonic(a6)
	clr.w Work.NameFacts(a6)
	move.l a4, d0
	beq.w factsReady
	moveq #0, d1
	moveq #0, d2
	move.b source.NameFacts.Valid(a4), d1
	move.b source.NameFacts.Duplicate(a4), d2
	jsr payloads.nameFactMasks
	bne.w invalid
	move.b d1, Work.NameFacts+source.NameFacts.Valid(a6)
	move.b d2, Work.NameFacts+source.NameFacts.Duplicate(a6)
factsReady
	clr.w Work.Proven(a6)
	clr.w Work.CallProven(a6)
	clr.b Work.ResultWhole(a6)
	clr.w Work.ResultAdditive(a6)
	clr.b Work.ResultAbsolute(a6)
	lea Work.ResultUsed(a6), a3
	moveq #scopes.REFERENCE_MASK_BYTES/4-1, d0
clearPolicy
	clr.l (a3)+
	dbra d0, clearPolicy
	moveq #0, d0
	move.b (a0), d0
	addq.w #1, d0
	move.w d0, Work.Bytes(a6)
	cmpi.w #4, d0
	blo.w invalid
	movea.l a0, a1
	adda.w d0, a1
	jsr instructionHead
	cmpi.l #STATUS_MISMATCH, d0
	beq.w done
	tst.l d0
	bne.w invalid
	move.w NameToken.Name(a0), Work.Name(a6)
	move.b NameToken.Qualifier(a0), Work.Qualifier(a6)
	addq.l #4, a0
	move.l a0, d0
	sub.l Work.Record(a6), d0
	move.w d0, Work.Tail(a6)
	movea.l Work.Package(a6), a5
	move.w package.Header.TargetFlags(a5), d0
	andi.w #package.TARGET_WHOLE_REGISTER_LIST+package.TARGET_DEFAULT_SCALAR, d0
	beq.w ordinaryRoles
	bsr.w normalizeOperandSurface
	cmpi.l #STATUS_INVALID, d0
	beq.w invalid
	tst.l d0
	beq.w done
ordinaryRoles
	st Work.Flat(a6)
	bsr.w needsCandidates
	cmpi.l #STATUS_INVALID, d0
	beq.w invalid
	tst.l d0
	bne.w checkDiagnostics
	sf Work.Flat(a6)  ; register promotion or policy proof required
	bra.w splitRoles
checkDiagnostics
	tst.l Work.Policy(a6)
	beq.w done
	tst.l package.Header.DiagnosticPool(a5)
	beq.w done
splitRoles
	bsr.w split
	bne.w invalid
	bsr.w shape
	bne.w invalid
	movea.l Work.Record(a6), a0
	lea Work.Result(a6), a1
	bsr.w copyRecord
	movea.l Work.Package(a6), a5
	move.l package.Header.Rows(a5), d0
	move.l package.Header.RowCount(a5), d5
	cmpi.l #$ffff, d5
	bhi.w invalid
	move.l d5, d1
	mulu.w #package.ROW_BYTES, d1
	bsr.w table
	bne.w invalid
	movea.l a0, a5
	clr.w Work.Resume(a6)
	tst.b Work.Flat(a6)
	beq.w span
	bsr.w needsTrials
	beq.w done
span
	bsr.w keySpan
	beq.w publish
row
	move.w Work.Name(a6), d0
	cmp.w package.Row.Name(a5), d0
	bne.w nextRow
	move.b Work.Qualifier(a6), d0
	cmp.b package.Row.Qualifier(a5), d0
	bne.w nextRow
	cmpi.b #package.RECIPE_DIAGNOSTIC, package.Row.Recipe(a5)
	beq.w nextRow
	move.w #1, Work.KnownMnemonic(a6)
	move.b Work.Shape(a6), d0
	cmp.b package.Row.Shape(a5), d0
	bne.w nextRow
	; Binding proves structural register roles, not candidate acceptance.
	; Ordered STVM state and value constraints belong to later selection.
	movea.l Work.Record(a6), a0
	lea Work.Trial(a6), a1
	bsr.w copyRecord
	clr.w Work.TrialCall(a6)
	clr.w Work.TrialAdditive(a6)
	clr.b Work.TrialAbsolute(a6)
	clr.b Work.TrialWhole(a6)
	bsr.w rowProjections
	cmpi.l #STATUS_INVALID, d0
	beq.w invalid
	tst.l d0
	bne.w nextRow
	; Merge complete row proofs. Roots already use the package's numeric
	; shape precedence, so a scalar row cannot override accumulator/mask roles.
	lea Work.Trial(a6), a0
	lea Work.Result(a6), a1
	bsr.w merge
	move.w Work.TrialAdditive(a6), d0
	or.w d0, Work.ResultAdditive(a6)
	move.b Work.TrialAbsolute(a6), d0
	or.b d0, Work.ResultAbsolute(a6)
	move.w #1, Work.Proven(a6)
	; A complete proof contributes its whole operands even if another
	; matched row supplies the only call with a partial argument.
	move.b Work.TrialWhole(a6), d0
	or.b d0, Work.ResultWhole(a6)
	tst.w Work.TrialCall(a6)
	beq.w nextRow
	move.w #1, Work.CallProven(a6)
	lea Work.TrialUsed(a6), a0
	lea Work.ResultUsed(a6), a1
	moveq #scopes.REFERENCE_MASK_BYTES/4-1, d0
mergeUsed
	move.l (a0)+, d1
	or.l d1, (a1)+
	dbra d0, mergeUsed
nextRow
	adda.w #package.ROW_BYTES, a5
	subq.l #1, d5
	bne.w row
	tst.w Work.Resume(a6)
	bne.w span
publish
	tst.w Work.Proven(a6)
	bne.w publishFacts
	tst.l Work.Policy(a6)
	beq.w publishFacts
	movea.l Work.Package(a6), a4
	tst.l package.Header.DiagnosticPool(a4)
	beq.w publishFacts
	bsr.w matchUnaccepted
publishFacts
	movea.l Work.FactsOutput(a6), a0
	cmpa.w #0, a0
	beq.w publishReferences
	move.b Work.ResultAbsolute(a6), d0
	or.b d0, source.NameFacts.Valid(a0)
publishReferences
	bsr.w publishPolicy
	lea Work.Result(a6), a0
	movea.l Work.Record(a6), a1
	bsr.w copyRecord
done
	moveq #STATUS_OK, d0
	bra.w return
invalid
	moveq #STATUS_MISMATCH, d0
return
	move.l Work.Diagnostic(a6), WORK_BYTES(sp)
	adda.w #WORK_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	.TELEMETRY_SERVICE_LEAVE
	tst.l d0
	rts
	.bend  ; lineWithIndex
	.priv

; Start with the checked full table in A5/D5. Return the next span
; in the same registers. Scanning by name and qualifier preserves the
; known-mnemonic observation even if no shape is structurally compatible.
keySpan	.block
	movea.l Work.Package(a6), a0
	movea.l Work.Owners(a6), a1
	move.l Work.Name(a6), d0
	move.w Work.Resume(a6), d1
	jsr candidateRanges.keySpan
	move.w d0, Work.Resume(a6)
	tst.l d5
	rts
	.bend  ; keySpan

; After split and shape checks, a flat list without register candidates
; cannot promote names or consume call arguments. A role match can still
; suppress a diagnostic in another owner. Inspect all spans before skipping
; trials. Unknown names also need the normal diagnostic path.
; A5/D5=checked row table, A6=Work. D0/CCR=0 for no observable change.
; On fallback restore the row cursor and restart with no mnemonic proof.
needsTrials	.block
	movem.l d5/a5, -(sp)
	tst.l Work.Owners(a6)
	beq.w full
	movea.l Work.Package(a6), a3
span
	bsr.w keySpan
	beq.w finished
row
	cmpi.b #package.RECIPE_DIAGNOSTIC, package.Row.Recipe(a5)
	beq.w full
	move.w Work.Name(a6), d0
	cmp.w package.Row.Name(a5), d0
	bne.w advance
	move.b Work.Qualifier(a6), d0
	cmp.b package.Row.Qualifier(a5), d0
	bne.w advance
	st Work.KnownMnemonic(a6)  ; a shape mismatch still proves the name
	move.b Work.Shape(a6), d0
	cmp.b package.Row.Shape(a5), d0
	bne.w advance
	.CANDIDATE_DETAIL a3, a5, a4, d0
	moveq #0, d7
	move.w package.Detail.RoleCount(a4), d7
	cmpi.w #16, d7
	bhi.w full
	move.l d7, d1
	mulu.w #package.LINK_BYTES, d1
	move.l package.Row.RoleInputs(a5), d0
	bsr.w table
	bne.w full
check
	tst.w d7
	beq.w advance
	.LINKED_PROJECTION a3, a0, a4, d0
	; A path can fail its table check before reading the operand.
	; Keep projections that validate metadata or publish syntax facts
	; on the full path. Review this guard when adding a projection.
	move.b package.Projection.Kind(a4), d0
	cmpi.b #package.PROJECTION_TUPLE_MEMBER, d0
	bhi.w full
	cmpi.b #package.PROJECTION_PATH, d0
	beq.w full
	cmpi.b #package.PROJECTION_WRAPPED_SCALAR, d0
	beq.w full
	cmpi.b #package.PROJECTION_NAME_UNIQUENESS, d0
	beq.w full
	addq.l #package.LINK_BYTES, a0
	subq.w #1, d7
	bra.w check
advance
	adda.w #package.ROW_BYTES, a5
	subq.l #1, d5
	bne.w row
	tst.w Work.Resume(a6)
	bne.w span
finished
	tst.w Work.KnownMnemonic(a6)
	beq.w full
	moveq #0, d0
	bra.w done
full
	clr.w Work.KnownMnemonic(a6)
	clr.w Work.Resume(a6)
	moveq #1, d0
done
	movem.l (sp)+, d5/a5
	tst.l d0
	rts
	.bend  ; needsTrials

; No ordinary structural row proved this operand list. A proven diagnostic
; is terminal once reached, so its operands need no value definitions.
; Keep ordinary emission and scope/conditional selection in their owners.
matchUnaccepted	.block
	movea.l Work.Package(a6), a4
	tst.w Work.KnownMnemonic(a6)
	beq.w unknownMnemonic
	move.l package.Header.RowCount(a4), d5
	move.l package.Header.Rows(a4), d0
	movea.l a4, a5
	adda.l d0, a5
	clr.w Work.Resume(a6)
span
	bsr.w keySpan
	beq.w done
next
	cmpi.b #package.RECIPE_DIAGNOSTIC, package.Row.Recipe(a5)
	bne.w advance
	move.w Work.Name(a6), d0
	cmp.w package.Row.Name(a5), d0
	bne.w advance
	move.b Work.Qualifier(a6), d0
	cmp.b package.Row.Qualifier(a5), d0
	bne.w advance
	movea.l Work.Package(a6), a0
	.CANDIDATE_DETAIL a0, a5, a4, d0
	moveq #0, d0
	move.b package.Detail.Program+1(a4), d0
	cmp.w Work.Count(a6), d0
	seq d0
	tst.b package.Detail.Program(a4)
	beq.w exactArity
	tst.b d0
	beq.w consume
	bra.w advance
exactArity
	tst.b d0
	beq.w advance
	moveq #0, d6
	move.w package.Detail.TableProgram(a4), d6
	cmpi.w #$ffff, d6
	beq.w advance  ; a general fallback is still owned by layout
	move.w d6, d7
	bclr #package.DIAGNOSTIC_SPELLING_BIT+8, d6
	moveq #0, d0
	move.b d6, d0
	cmp.w Work.Count(a6), d0
	bhs.w advance
	bsr.w originalSpan
	lsr.w #8, d6
	tst.w d6
	beq.w name
	cmpi.w #package.DIAGNOSTIC_PAREN, d6
	beq.w unwrapLeaf
	subi.w #package.DIAGNOSTIC_TUPLE_FIRST, d6
	cmpi.w #1, d6
	bhi.w advance
	moveq #2, d0
	move.l d6, d1
	jsr nested.rawTuple
	bne.w advance
	bra.w name
unwrapLeaf
	moveq #nested.RAW_PAREN_OPEN, d1
	jsr nested.unwrap
	bne.w advance
name
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #NAME_BYTES, d0
	bne.w nonIdentifier
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a0)
	bhi.w nonIdentifier
	btst #package.DIAGNOSTIC_SPELLING_BIT+8, d7
	beq.w advance
	moveq #-1, d4
	moveq #0, d3
	bsr.w registerName
	cmpi.l #STATUS_MISMATCH, d0
	bne.w advance
	move.l a0, d6
	sub.l Work.Record(a6), d6
	addq.w #1, d6
	bra.w guards
nonIdentifier
	btst #package.DIAGNOSTIC_SPELLING_BIT+8, d7
	bne.w advance
	moveq #0, d6
guards
	moveq #0, d7
	move.w package.Detail.InputCount(a4), d7
	beq.w witnessed
	movea.l Work.Record(a6), a0
	lea Work.Trial(a6), a1
	bsr.w copyRecord
	clr.w Work.TrialCall(a6)
	move.l package.Row.Inputs(a5), d0
	bsr.w projections
	bne.w advance
witnessed
	tst.w d6
	beq.w consume
	move.w package.Detail.Diagnostic(a4), d0
	beq.w advance
	bra.w remember
unknownMnemonic
	movea.l Work.Record(a6), a0
	moveq #0, d6
	move.w Work.Tail(a6), d6
	subq.w #NAME_BYTES, d6
	cmpi.w #source.RECORD_HEADER_BYTES, d6
	bhi.w emitting
	move.b 1(a0), d0
	andi.b #source.FLAG_INDENT, d0
	beq.w done
emitting
	move.l package.Header.DiagnosticPool(a4), d0
	move.w 0(a4, d0.l), d0
	beq.w done
	addq.w #1, d6
remember
	swap d0
	move.w d6, d0
	move.l d0, Work.Diagnostic(a6)
consume
	clr.b Work.ResultWhole(a6)
	move.w #1, Work.Proven(a6)
	move.w #1, Work.CallProven(a6)
	lea Work.ResultUsed(a6), a0
	moveq #scopes.REFERENCE_MASK_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	bra.w done
advance
	adda.w #package.ROW_BYTES, a5
	subq.l #1, d5
	bne.w next
	tst.w Work.Resume(a6)
	bne.w span
done
	rts
	.bend  ; matchUnaccepted

; A0/A1=whole raw operand tail,A6=Work. Package roles select these
; exact source forms before root splitting. Mutation follows complete proof
; and writable-capacity checks. An unclaimed input returns mismatch.
normalizeOperandSurface	.block
	movem.l d1-d5/a0-a1/a4-a5, -(sp)
	movea.l Work.Package(a6), a5
	moveq #1, d4  ; whole list role count
	cmpa.l a1, a0
	bhs.w listEnabled
	btst #5, package.Header.TargetFlags+1(a5)
	beq.w listEnabled
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a0)
	beq.w defaultShape
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #abi.PRVM_NUMBER_BYTES+1, d0
	blo.w listEnabled
	cmpi.b #abi.PRVM_TOKEN_KIND_NUMBER, (a0)
	bne.w listEnabled
	tst.l 1(a0)
	bne.w listEnabled
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, abi.PRVM_NUMBER_BYTES(a0)
	bne.w listEnabled
defaultShape
	moveq #2, d4  ; default scalar followed by an exact register role
	bra.w rows
listEnabled
	btst #3, package.Header.TargetFlags+1(a5)
	beq.w absent
rows
	move.l package.Header.Rows(a5), d0
	move.l package.Header.RowCount(a5), d5
	cmpi.l #$ffff, d5
	bhi.w invalid
	move.l d5, d1
	mulu.w #package.ROW_BYTES, d1
	bsr.w table
	bne.w invalid
	movea.l a0, a5
next
	tst.l d5
	beq.w absent
	move.w Work.Name(a6), d0
	cmp.w package.Row.Name(a5), d0
	bne.w advance
	move.b Work.Qualifier(a6), d0
	cmp.b package.Row.Qualifier(a5), d0
	bne.w advance
	movea.l Work.Package(a6), a0
	.CANDIDATE_DETAIL a0, a5, a4, d0
	cmp.w package.Detail.RoleCount(a4), d4
	bne.w advance
	move.l package.Row.RoleInputs(a5), d0
	move.l d4, d1
	mulu.w #package.LINK_BYTES, d1
	bsr.w table
	bne.w invalid
	movea.l Work.Package(a6), a1
	.LINKED_PROJECTION a1, a0, a4, d0
	cmpi.w #2, d4
	beq.w defaultRole
	cmpi.b #package.PROJECTION_WHOLE_REGISTER_LIST, package.Projection.Kind(a4)
	beq.w project
	bra.w advance
defaultRole
	cmpi.w #package.PROJECTION_DEFAULT_SCALAR<<8, package.Projection.Kind(a4)
	bne.w advance
	addq.l #package.LINK_BYTES, a0
	.LINKED_PROJECTION a1, a0, a4, d0
	cmpi.w #package.PROJECTION_BARE_REGISTER_UPDATE<<8|1, package.Projection.Kind(a4)
	beq.w defaultUpdate
	cmpi.w #package.PROJECTION_NAMED<<8|1, package.Projection.Kind(a4)
	bne.w advance
	bsr.w normalizeDefaultScalar
	bra.w defaultResult
defaultUpdate
	bsr.w normalizeDefaultUpdate
defaultResult
	cmpi.l #STATUS_MISMATCH, d0
	bne.w done
advance
	adda.w #package.ROW_BYTES, a5
	subq.l #1, d5
	bra.w next
project
	movea.l Work.Record(a6), a0
	lea Work.Trial(a6), a1
	bsr.w copyRecord
	lea Work.Trial(a6), a0
	movea.l a0, a1
	adda.w Work.Tail(a6), a0
	adda.w Work.Bytes(a6), a1
	bsr.w candidateNames
	bne.w invalid
	movea.l Work.Package(a6), a5
	jsr masks.projectRegisterList
	bne.w invalid
	moveq #0, d0
	move.w Work.Tail(a6), d0
	move.l d0, d1
	addq.l #abi.PRVM_NUMBER_BYTES, d1
	cmp.l Work.Capacity(a6), d1
	bhi.w invalid
	cmpi.l #source.MAX_LINE, d1
	bhi.w invalid
	movea.l Work.Record(a6), a0
	move.b #abi.PRVM_TOKEN_KIND_NUMBER, 0(a0, d0.l)
	move.l d3, 1(a0, d0.l)
	subq.l #1, d1
	move.b d1, (a0)
	moveq #STATUS_OK, d0
	bra.w done
absent
	moveq #STATUS_MISMATCH, d0
	bra.w done
invalid
	moveq #STATUS_INVALID, d0
done
	movem.l (sp)+, d1-d5/a0-a1/a4-a5
	tst.l d0
	rts
	.bend  ; normalizeOperandSurface

; A4=second of two proved roles,A6=Work. Require the full omitted-left form
; and the package's exact right name before inserting an ordinary zero token.
normalizeDefaultScalar	.block
	moveq #0, d0
	move.w Work.Bytes(a6), d0
	sub.w Work.Tail(a6), d0
	cmpi.w #1+source.NAME_TOKEN_BYTES, d0
	bne.w mismatch
	movea.l Work.Record(a6), a0
	adda.w Work.Tail(a6), a0
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a0)+
	bne.w mismatch
	lea source.NAME_TOKEN_BYTES(a0), a1
	moveq #0, d3
	bsr.w exactName
	bne.w done
	cmp.w package.Projection.Class(a4), d1
	bne.w mismatch
	bsr.w insertDefaultScalar
	bne.w done
	adda.w #abi.PRVM_NUMBER_BYTES, a0
	move.w d1, NameToken.Name(a0)
	move.b d2, NameToken.Qualifier(a0)
	bra.w done
mismatch
	moveq #STATUS_MISMATCH, d0
done
	tst.l d0
	rts
	.bend  ; normalizeDefaultScalar

; The whole raw second operand must match before an authored literal zero
; or an omitted value can authorize keeping its register and signs.
normalizeDefaultUpdate	.block
	move.l Work.Policy(a6), d0
	beq.w mismatch
	movea.l Work.Record(a6), a0
	movea.l a0, a1
	adda.w Work.Tail(a6), a0
	adda.w Work.Bytes(a6), a1
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a0)+
	beq.w update
	adda.w #abi.PRVM_NUMBER_BYTES, a0  ; consumed exact zero and comma
update
	jsr nested.rawRegisterUpdate
	bne.w mismatch
	cmp.l package.Projection.Literal(a4), d1
	bne.w mismatch
	moveq #0, d3
	bsr.w exactName
	bne.w done
	cmp.w package.Projection.Class(a4), d1
	bne.w mismatch
	movea.l Work.Record(a6), a1
	adda.w Work.Tail(a6), a1
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a1)
	bne.w promote
	bsr.w insertDefaultScalar
	bne.w done
	adda.w #abi.PRVM_NUMBER_BYTES, a0
promote
	move.w d1, NameToken.Name(a0)
	move.b d2, NameToken.Qualifier(a0)
	movea.l Work.Policy(a6), a1
	move.w #2, scopes.ReferencePolicy.Update(a1)
	moveq #STATUS_OK, d0
	bra.w done
mismatch
	moveq #STATUS_MISMATCH, d0
done
	tst.l d0
	rts
	.bend  ; normalizeDefaultUpdate

; Insert a zero number at the outer comma, retaining every byte in the tail.
; Keep A0 and the resolved name registers so callers can promote the name.
insertDefaultScalar	.block
	movem.l a1/a2-a3, -(sp)
	moveq #0, d0
	move.w Work.Bytes(a6), d0
	addq.l #abi.PRVM_NUMBER_BYTES, d0
	cmp.l Work.Capacity(a6), d0
	bhi.w invalid
	cmpi.l #source.MAX_LINE, d0
	bhi.w invalid
	movea.l Work.Record(a6), a2
	movea.l a2, a1
	adda.w Work.Bytes(a6), a1
	lea abi.PRVM_NUMBER_BYTES(a1), a3
	adda.w Work.Tail(a6), a2
copy
	move.b -(a1), -(a3)
	cmpa.l a2, a1
	bhi.w copy
	move.b #abi.PRVM_TOKEN_KIND_NUMBER, (a2)
	clr.l 1(a2)
	movea.l Work.Record(a6), a1
	subq.l #1, d0
	move.b d0, (a1)
	moveq #STATUS_OK, d0
	bra.w done
invalid
	moveq #STATUS_INVALID, d0
done
	movem.l (sp)+, a1/a2-a3
	tst.l d0
	rts
	.bend  ; insertDefaultScalar

; Copy the bounded whole record. D0-D1/A0-A1 scratch.
copyRecord	.block
	moveq #0, d0
	move.w Work.Bytes(a6), d0
copy
	move.b (a0)+, (a1)+
	subq.w #1, d0
	bne.w copy
	rts
	.bend  ; copyRecord

; Enter package row proof for source register candidates, or dotted operand
; syntax when a caller requests reference consumption. Syntax only triggers the
; scan: complete package CALL projection proof alone permits a selective policy.
needsCandidates	.block
	movem.l d1-d4/a0-a3, -(sp)
	movea.l Work.Package(a6), a3
next
	cmpa.l a1, a0
	bhs.w absent
	tst.l Work.Policy(a6)
	beq.w token
	cmpi.b #nested.RAW_MEMBER, (a0)
	beq.w policyCandidate
token
	jsr nested.rawTokenBytes
	bne.w invalid
	move.l d1, d4
	cmpi.b #nested.RAW_PAREN_OPEN, (a0)
	beq.w nestedToken
	cmpi.b #nested.RAW_BRACKET_OPEN, (a0)
	bne.w checkSurface
nestedToken
	sf Work.Flat(a6)
checkSurface
	btst #4, package.Header.TargetFlags+1(a3)
	beq.w additiveCandidate
	cmpi.b #nested.RAW_PAREN_OPEN, (a0)
	beq.w policyCandidate
additiveCandidate
	btst #2, package.Header.TargetFlags+1(a3)
	beq.w nameCandidate
	cmpi.b #nested.RAW_PAREN_OPEN, (a0)
	bne.w nameCandidate
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #source.NAME_TOKEN_BYTES+4, d0
	blo.w nameCandidate
	cmpi.b #nested.RAW_NAME_MAX, 1(a0)
	bhi.w nameCandidate
	cmpi.b #products.ADD, 1+source.NAME_TOKEN_BYTES(a0)
	beq.w policyCandidate
	cmpi.b #products.SUBTRACT, 1+source.NAME_TOKEN_BYTES(a0)
	beq.w policyCandidate
nameCandidate
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a0)
	bhi.w step
	moveq #0, d0
	move.w NameToken.Name(a0), d0
	cmp.w package.Header.NameCount(a3), d0
	blo.w step
	movem.l a0-a1, -(sp)
	movea.l Work.Scopes(a6), a0
	jsr scopes.registerCandidate
	movem.l (sp)+, a0-a1
	cmpi.l #STATUS_INVALID, d0
	beq.w invalid
	tst.l d0
	beq.w done
step
	adda.l d4, a0
	bra.w next
policyCandidate
	moveq #STATUS_OK, d0
	bra.w done
absent
	moveq #STATUS_MISMATCH, d0
	bra.w done
invalid
	moveq #STATUS_INVALID, d0
done
	movem.l (sp)+, d1-d4/a0-a3
	tst.l d0
	rts
	.bend  ; needsCandidates

; Offsets are relative to the immutable source record, also valid in Trial.
split	.block
	movem.l d2-d4/a2-a5, -(sp)
	clr.w Work.Count(a6)
	moveq #0, d4
next
	cmpa.l a1, a0
	beq.w complete
	cmpi.w #MAX_OPERANDS, d4
	bhs.w bad
	move.l a0, d2
	sub.l Work.Record(a6), d2
	move.w d4, d3
	add.w d3, d3
	move.w d2, Work.Starts(a6, d3.w)
	move.l a6, -(sp)
	jsr nested.rawSpan
	move.l a6, d2
	movea.l (sp)+, a6
	tst.l d0
	bne.w bad
	move.l d2, d0
	sub.l Work.Record(a6), d0
	move.w d0, Work.Ends(a6, d3.w)
	cmp.l a0, d2
	beq.w bad
	movea.l d2, a0
	addq.w #1, d4
	cmpa.l a1, a0
	beq.w complete
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a0)+
	bne.w bad
	cmpa.l a1, a0
	beq.w bad
	bra.w next
complete
	move.w d4, Work.Count(a6)
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_MISMATCH, d0
done
	movem.l (sp)+, d2-d4/a2-a5
	tst.l d0
	rts
	.bend  ; split

; Reuse the package numeric shape contract. Only exact register roots affect
; the register mask; names in scalar expressions or containers do not.
shape	.block
	movem.l d2-d7/a0-a5, -(sp)
	moveq #0, d5  ; exact root register bits
	moveq #0, d6  ; hash bits
	moveq #0, d7
next
	cmp.w Work.Count(a6), d7
	bhs.w choose
	move.l d7, d0
	bsr.w originalSpan
	cmpi.b #TOKEN_HASH, (a0)
	bne.w root
	bset d7, d6
	bra.w advance
root
	moveq #-1, d4
	moveq #0, d3
	bsr.w registerName
	cmpi.l #STATUS_INVALID, d0
	beq.w bad
	tst.l d0
	bne.w advance
	bset d7, d5
advance
	addq.w #1, d7
	bra.w next
choose
	moveq #0, d0
	tst.w d7
	beq.w selected
	cmpi.w #1, d7
	beq.w one
	cmpi.w #3, d7
	beq.w three
	cmpi.w #MAX_OPERANDS, d7
	beq.w four
	lea PairShapes, a0
	lsl.w #2, d6
	add.w d6, d5
	bra.w lookup
one
	lea SingleShapes, a0
	add.w d6, d6
	add.w d6, d5
	bra.w lookup
three
	lea TripleShapes, a0
	andi.w #4, d6
	add.w d6, d6
	add.w d6, d5
lookup
	move.b 0(a0, d5.w), d0
	bra.w selected
four
	cmpi.w #14, d5  ; three exact register roots after the first operand
	bne.w valueQuad
	cmpi.w #1, d6  ; only the first operand has a hash wrapper
	bne.w valueQuad
	moveq #package.SHAPE_PREFIXED_REGISTER_QUAD, d0
	bra.w selected
valueQuad
	moveq #package.SHAPE_VALUE_QUAD, d0
selected
	move.b d0, Work.Shape(a6)
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_INVALID, d0
done
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; shape

; Indexed by exact root-register bits, then immediate wrapper bits. These are
; the existing BS32 shapes, independent of target names, classes or values.
SingleShapes
	.byte package.SHAPE_SINGLE, package.SHAPE_REGISTER, package.SHAPE_PREFIXED, package.SHAPE_PREFIXED
PairShapes
	.byte package.SHAPE_VALUE_PAIR, package.SHAPE_PAIR, package.SHAPE_VALUE_REGISTER, package.SHAPE_REGISTER_PAIR
	.byte package.SHAPE_PREFIXED_VALUE, package.SHAPE_PREFIXED_VALUE, package.SHAPE_PREFIXED_PAIR, package.SHAPE_PREFIXED_PAIR
	.byte package.SHAPE_VALUE_PAIR, package.SHAPE_REGISTER_PREFIX_PAIR, package.SHAPE_VALUE_PAIR, package.SHAPE_REGISTER_PREFIX_PAIR
	.byte package.SHAPE_PREFIXED_VALUE, package.SHAPE_PREFIXED_VALUE, package.SHAPE_PREFIXED_PAIR, package.SHAPE_PREFIXED_PAIR
TripleShapes
	.byte package.SHAPE_VALUE_TRIPLE, package.SHAPE_VALUE_TRIPLE, package.SHAPE_VALUE_TRIPLE, package.SHAPE_REGISTER_VALUE_TRIPLE, package.SHAPE_VALUE_TRIPLE, package.SHAPE_VALUE_TRIPLE, package.SHAPE_VALUE_TRIPLE, package.SHAPE_REGISTER_TRIPLE
	.byte package.SHAPE_VALUE_PREFIX_TRIPLE, package.SHAPE_VALUE_PREFIX_TRIPLE, package.SHAPE_VALUE_PREFIX_TRIPLE, package.SHAPE_REGISTER_PREFIX_TRIPLE, package.SHAPE_VALUE_PREFIX_TRIPLE, package.SHAPE_VALUE_PREFIX_TRIPLE, package.SHAPE_VALUE_PREFIX_TRIPLE, package.SHAPE_REGISTER_PREFIX_TRIPLE
	.align 2

; D0=operand index -> A0/A1=raw immutable operand; other registers retained.
originalSpan	.block
	movea.l Work.Record(a6), a0
	bra.w span
	.bend  ; originalSpan
trialSpan	.block
	lea Work.Trial(a6), a0
	bra.w span
	.bend  ; trialSpan
span	.block
	add.w d0, d0
	movea.l a0, a1
	adda.w Work.Starts(a6, d0.w), a0
	adda.w Work.Ends(a6, d0.w), a1
	rts
	.bend  ; span

; D0=package-relative offset,D1=extent -> A0=table. D0=invalid or zero.
table	.block
	movea.l Work.Package(a6), a0
	move.l d0, d2
	add.l d1, d2
	bcs.w bad
	cmp.l package.Header.Bytes(a0), d2
	bhi.w bad
	adda.l d0, a0
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_INVALID, d0
	rts
	.bend  ; table

rowProjections	.block
	movem.l d3-d4/d6-d7/a3-a5, -(sp)
	moveq #0, d7
	movea.l Work.Package(a6), a0
	.CANDIDATE_DETAIL a0, a5, a4, d0
	move.w package.Detail.RoleCount(a4), d7
	bne.w haveRoles
	bsr.w conservativePolicy
haveRoles
	move.l package.Row.RoleInputs(a5), d0
	bsr.w projections
	bra.w done
done
	movem.l (sp)+, d3-d4/d6-d7/a3-a5
	tst.l d0
	rts
	.bend  ; rowProjections

; D0=projection link offset,D7=count. Preserve the row cursor and count.
projections	.block
	movem.l d3-d4/d6-d7/a3-a5, -(sp)
	cmpi.w #16, d7
	bhi.w bad
	move.l d7, d1
	mulu.w #package.LINK_BYTES, d1
	bsr.w table
	bne.w done
	movea.l a0, a5
next
	tst.l d7
	beq.w ok
	movea.l Work.Package(a6), a0
	.LINKED_PROJECTION a0, a5, a4, d0
	bsr.w projection
	bne.w done
	addq.l #package.LINK_BYTES, a5
	subq.w #1, d7
	bra.w next
ok
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_INVALID, d0
done
	movem.l (sp)+, d3-d4/d6-d7/a3-a5
	tst.l d0
	rts
	.bend  ; projections

; A4=projection. Only proven numeric register views mutate Trial.
projection	.block
	moveq #0, d0
	move.b package.Projection.Kind(a4), d0
	cmpi.b #package.PROJECTION_CONSTANT, d0
	beq.w ok  ; literal has no operand
	moveq #0, d0
	move.b package.Projection.Operand(a4), d0
	cmp.w Work.Count(a6), d0
	bhs.w mismatch
	cmpi.b #package.PROJECTION_NAME_UNIQUENESS, package.Projection.Kind(a4)
	beq.w nameUniqueness
	cmpi.b #package.PROJECTION_CALL_REGISTER, package.Projection.Kind(a4)
	beq.w projectedSpan
	cmpi.b #package.PROJECTION_CALL_WRAPPED_REGISTER, package.Projection.Kind(a4)
	beq.w projectedSpan
	cmpi.b #package.PROJECTION_CALL_REGISTER_CHOICE, package.Projection.Kind(a4)
	beq.w projectedSpan
	cmpi.b #package.PROJECTION_CALL_VALUE, package.Projection.Kind(a4)
	beq.w projectedSpan
	; Split already checked these entire spans. Delay their byte masks
	; until publication. Calls below select only part of an operand.
	bset d0, Work.TrialWhole(a6)
projectedSpan
	bsr.w trialSpan
	moveq #0, d0
	move.b package.Projection.Kind(a4), d0
	cmpi.b #package.PROJECTION_REGISTER, d0
	beq.w plain
	cmpi.b #package.PROJECTION_NAMED, d0
	beq.w named
	cmpi.b #package.PROJECTION_WRAPPED_REGISTER, d0
	beq.w wrapped
	cmpi.b #package.PROJECTION_POST_REGISTER, d0
	beq.w wrapped
	cmpi.b #package.PROJECTION_PRE_REGISTER, d0
	beq.w wrapped
	cmpi.b #package.PROJECTION_TUPLE_REGISTER, d0
	beq.w tupleRegister
	cmpi.b #package.PROJECTION_QUALIFIED_TUPLE_REGISTER, d0
	beq.w tupleRegister
	cmpi.b #package.PROJECTION_TUPLE_VALUE, d0
	beq.w tupleValue
	cmpi.b #package.PROJECTION_TUPLE_MEMBER, d0
	beq.w tupleMember
	cmpi.b #package.PROJECTION_TUPLE_ARITY, d0
	beq.w tupleArity
	cmpi.b #package.PROJECTION_MASK, d0
	beq.w mask
	cmpi.b #package.PROJECTION_TUPLE_NAMED, d0
	beq.w tupleNamed
	cmpi.b #package.PROJECTION_CALL_REGISTER, d0
	beq.w callRegister
	cmpi.b #package.PROJECTION_CALL_WRAPPED_REGISTER, d0
	beq.w callWrapped
	cmpi.b #package.PROJECTION_CALL_REGISTER_CHOICE, d0
	beq.w callChoice
	cmpi.b #package.PROJECTION_CALL_VALUE, d0
	beq.w callValue
	cmpi.b #package.PROJECTION_REGISTER_INDEX, d0
	beq.w registerChoice
	cmpi.b #package.PROJECTION_HASH_SCALAR, d0
	beq.w hashScalar
	cmpi.b #package.PROJECTION_PATH, d0
	beq.w rolePath  ; other value-dependent paths remain conservative
	cmpi.b #package.PROJECTION_DEFAULT_SCALAR, d0
	beq.w scalarExact
	cmpi.b #package.PROJECTION_EXPRESSION, d0
	beq.w scalar
	cmpi.b #package.PROJECTION_TARGET, d0
	beq.w scalar
	cmpi.b #package.PROJECTION_ATOMIC_TARGET, d0
	beq.w scalar
	cmpi.b #package.PROJECTION_SCALAR, d0
	beq.w scalarExact
	cmpi.b #package.PROJECTION_WRAPPED_SCALAR, d0
	beq.w wrappedScalar
	cmpi.b #package.PROJECTION_MEMBER, d0
	beq.w member
	cmpi.b #package.PROJECTION_TARGET_MEMBER, d0
	beq.w member
	cmpi.b #package.PROJECTION_MEMBER_SHAPE, d0
	beq.w member
unprovenPolicy
	bsr.w conservativePolicy
	bra.w mismatch  ; unknown predicates cannot authorize a partial row
nameUniqueness
	tst.w package.Projection.Class(a4)
	bne.w invalidFact
	cmpi.w #$ffff, package.Projection.ValueProgram(a4)
	bne.w invalidFact
	tst.w package.Projection.Reserved(a4)
	bne.w invalidFact
	cmpi.l #1, package.Projection.Literal(a4)
	bhi.w invalidFact
	moveq #0, d1
	move.b Work.NameFacts+source.NameFacts.Valid(a6), d1
	btst d0, d1
	beq.w mismatch
	moveq #0, d1
	move.b Work.NameFacts+source.NameFacts.Duplicate(a6), d1
	btst d0, d1
	sne d1
	andi.l #1, d1
	eori.l #1, d1
	cmp.l package.Projection.Literal(a4), d1
	bne.w mismatch
	bra.w ok
invalidFact
	moveq #STATUS_INVALID, d0
	rts

ok
	moveq #STATUS_OK, d0
	rts
plain
	moveq #0, d3
	bra.w className
named
	moveq #0, d3
	moveq #0, d4
	move.w package.Projection.Class(a4), d4
	bsr.w exactName
	bne.w return
	cmp.w d4, d1
	bne.w mismatch
	bra.w promote
wrapped
	move.l a1, d1
	sub.l a0, d1
	cmpi.b #package.PROJECTION_WRAPPED_REGISTER, d0
	bne.w updated
	cmpi.l #6, d1
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)+
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -1(a1)
	bne.w mismatch
	subq.l #1, a1
	bra.w wrappedClass
updated
	cmpi.l #7, d1
	bne.w mismatch
	cmpi.b #package.PROJECTION_POST_REGISTER, d0
	bne.w before
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)+
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -2(a1)
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_OP_PLUS, -1(a1)
	bne.w mismatch
	subq.l #2, a1
	bra.w wrappedClass
before
	cmpi.b #TOKEN_MINUS, (a0)+
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a0)+
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, -1(a1)
	bne.w mismatch
	subq.l #1, a1
	bra.w wrappedClass
wrappedClass
	tst.l package.Projection.Literal(a4)
	beq.w plain
	cmpi.w #1, package.Projection.Literal+2(a4)
	bne.w mismatch
	moveq #0, d3
	moveq #0, d4
	move.w package.Projection.Class(a4), d4
	bsr.w registerName
	beq.w promote
	cmpi.l #STATUS_MISMATCH, d0
	bne.w return
	moveq #0, d4
	move.w package.Projection.Literal(a4), d4
	bsr.w registerName
	bne.w return
	bra.w promote

tupleRegister
	bsr.w tupleLeaf
	bne.w return
	moveq #0, d3
	cmpi.b #package.PROJECTION_QUALIFIED_TUPLE_REGISTER, package.Projection.Kind(a4)
	bne.w className
	move.b package.Projection.Literal+3(a4), d3
className
	moveq #0, d4
	move.w package.Projection.Class(a4), d4
	bsr.w registerName
	bne.w return
promote
	move.w d1, NameToken.Name(a0)
	move.b d2, NameToken.Qualifier(a0)
	moveq #STATUS_OK, d0
return
	tst.l d0
	rts
tupleMember
	bsr.w tupleLeaf
	bne.w return
	bra.w member
tupleValue
	bsr.w tupleLeaf
	bne.w return
	bra.w scalarExact
tupleArity
	moveq #0, d0
	move.w package.Projection.Class(a4), d0
	moveq #0, d1
	jsr nested.rawTuple
	bra.w return
tupleNamed
	moveq #2, d0
	moveq #1, d1
	jsr nested.rawTuple
	bne.w return
	bra.w named
callRegister
	moveq #0, d1
	move.w package.Projection.Reserved(a4), d1
	jsr nested.rawCall
	bne.w return
	bsr.w consumeCall
	bra.w plain
callChoice
	moveq #0, d1
	move.b package.RegisterIndexProjection.OtherOperand(a4), d1
	cmpi.w #1, d1
	bhi.w mismatch
	jsr nested.rawCall
	bne.w return
	bsr.w consumeCall
	bra.w alternative
registerChoice
	cmpi.b #$ff, package.RegisterIndexProjection.OtherOperand(a4)
	bne.w mismatch
alternative
	moveq #0, d3
	moveq #0, d4
	move.w package.Projection.Class(a4), d4
	bsr.w registerName
	beq.w promote
	cmpi.l #STATUS_MISMATCH, d0
	bne.w return
	moveq #0, d4
	move.w package.RegisterIndexProjection.OtherClass(a4), d4
	cmpi.w #$ffff, d4
	beq.w mismatch
	bsr.w registerName
	bne.w return
	bra.w promote
callValue
	moveq #0, d1
	move.w package.Projection.Reserved(a4), d1
	cmpi.w #1, d1
	bhi.w mismatch
	jsr nested.rawCall
	bne.w return
	bsr.w consumeCall
	bra.w scalarExact
callWrapped
	moveq #0, d1
	move.w package.Projection.Reserved(a4), d1
	jsr nested.rawCall
	bne.w return
	bsr.w consumeCall
	moveq #package.PROJECTION_WRAPPED_REGISTER, d0
	bra.w wrapped
hashScalar
	cmpi.b #TOKEN_HASH, (a0)
	bne.w mismatch
	addq.l #1, a0
	bra.w scalarExact
scalar
	cmpi.b #TOKEN_HASH, (a0)
	bne.w scalarExact
	addq.l #1, a0
scalarExact
	bsr.w scalarSyntax
	bra.w return
wrappedScalar
	moveq #nested.RAW_PAREN_OPEN, d1
	tst.w package.Projection.Class(a4)
	beq.w unwrapScalar
	cmpi.w #1, package.Projection.Class(a4)
	bne.w absoluteRole
	moveq #nested.RAW_BRACKET_OPEN, d1
unwrapScalar
	jsr nested.unwrap
	bne.w return
	bra.w scalarExact
absoluteRole
	cmpi.w #2, package.Projection.Class(a4)
	bne.w invalidFact
	movea.l Work.Package(a6), a2
	moveq #0, d4
	move.b package.Header.TargetFlags(a2), d4
	beq.w invalidFact
	subq.w #1, d4
	cmp.l package.Projection.Literal(a4), d4
	bne.w invalidFact
	jsr nested.unwrap
	bne.w return
	jsr products.absoluteShape
	beq.w absoluteFact
	cmpi.l #2, d0
	bne.w mismatch
	moveq #0, d3
	bsr.w registerName
	beq.w mismatch
	cmpi.l #STATUS_INVALID, d0
	beq.w return
absoluteFact
	moveq #0, d0
	move.b package.Projection.Operand(a4), d0
	addi.w #source.ABSOLUTE_FACT_SHIFT, d0
	bset d0, Work.TrialAbsolute(a6)
	bra.w ok

member
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #NAME_BYTES+1, d0
	bls.w mismatch
	lea -NAME_BYTES-1(a1), a2
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a2)
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, 1(a2)
	bhi.w mismatch
	tst.b 1+NameToken.Qualifier(a2)
	bne.w mismatch
	move.w 1+NameToken.Name(a2), d0
	cmp.w package.Projection.Class(a4), d0
	bne.w mismatch
	movea.l a2, a1
	bra.w scalar
mask
	; Candidate names are changed only in this row's private operand copy.
	; The existing mask parser proves separators, ordering and mapped classes.
	movem.l a0-a1/a5, -(sp)
	bsr.w candidateNames
	bne.w maskDone
	movea.l Work.Package(a6), a5
	jsr masks.project
maskDone
	movem.l (sp)+, a0-a1/a5
	bra.w return
mismatch
	moveq #STATUS_MISMATCH, d0
	rts
	.bend  ; projection

; A0/A1=Trial operand, A4=path projection, A6=binding Work.
; Prove complete parenthesized register roles before promoting source IDs.
; An additive signed scalar companion follows its proven register base.
rolePath	.block
	movem.l d3-d5/a2-a3/a5, -(sp)
	moveq #0, d1
	move.w package.Projection.Class(a4), d1
	cmpi.w #2*package.PATH_STEP_BYTES, d1
	beq.w pathBytes
	cmpi.w #3*package.PATH_STEP_BYTES, d1
	bne.w conservative
pathBytes
	movea.l a0, a2
	move.l package.Projection.Literal(a4), d0
	cmpi.l #package.HEADER_BYTES, d0
	blo.w conservative
	move.l d0, d2
	andi.l #3, d2
	bne.w conservative
	bsr.w table
	bne.w finish
	movea.l a0, a3
	movea.l a2, a0
	cmpi.l #package.PATH_UNWRAP_PAREN<<24, (a3)
	bne.w conservative
	cmpi.w #2*package.PATH_STEP_BYTES, package.Projection.Class(a4)
	beq.w wrappedLeaf
	cmpi.b #package.PATH_TUPLE_CHILD, package.PATH_STEP_BYTES(a3)
	beq.w tuplePath
	moveq #0, d5
	move.b package.PATH_STEP_BYTES+1(a3), d5
	cmpi.b #products.ADD, d5
	beq.w operator
	cmpi.b #products.SUBTRACT, d5
	bne.w conservative
operator
	tst.w package.PATH_STEP_BYTES+2(a3)
	bne.w conservative
	moveq #0, d3
	move.b package.Projection.Operand(a4), d3
	add.w d3, d3
	cmpi.b #products.SUBTRACT, d5
	bne.w side
	addq.w #1, d3
side
	cmpi.b #package.PATH_ADDITIVE_RIGHT, package.PATH_STEP_BYTES(a3)
	beq.w right
	cmpi.b #package.PATH_ADDITIVE_LEFT, package.PATH_STEP_BYTES(a3)
	bne.w conservative
	cmpi.w #package.PATH_REGISTER_VALUE<<8, 2*package.PATH_STEP_BYTES(a3)
	bne.w conservative
	moveq #0, d4
	move.w 2*package.PATH_STEP_BYTES+2(a3), d4
	moveq #nested.RAW_PAREN_OPEN, d1
	jsr nested.unwrap
	bne.w mismatch
	; Preserve the role ordinal and trial/work pointers across the grammar call.
	move.l a6, -(sp)
	move.l d5, d1
	jsr products.rawNamedBinary
	movea.l (sp)+, a6
	bne.w mismatch
	lea source.NAME_TOKEN_BYTES(a0), a1
	move.l d3, d5
	moveq #0, d3
	bsr.w registerName
	bne.w finish
	move.w d1, NameToken.Name(a0)
	move.b d2, NameToken.Qualifier(a0)
	moveq #1, d0
	lsl.w d5, d0
	or.w d0, Work.TrialAdditive(a6)
	bra.w success
right
	cmpi.b #package.PATH_SIGNED_WORD, 2*package.PATH_STEP_BYTES(a3)
	bne.w conservative
	moveq #0, d0
	move.w Work.TrialAdditive(a6), d0
	btst d3, d0
	beq.w mismatch
	bra.w success
tuplePath
	; Placeholder path is shape-only, never promotes a name.
	cmpi.w #package.PATH_PLACEHOLDER<<8, 2*package.PATH_STEP_BYTES(a3)
	bne.w conservative
	tst.w 2*package.PATH_STEP_BYTES+2(a3)
	bne.w conservative
	tst.w package.PATH_STEP_BYTES+2(a3)
	bne.w conservative
	moveq #0, d1
	move.b package.PATH_STEP_BYTES+1(a3), d1
	cmpi.w #2, d1
	bhi.w conservative
	moveq #3, d0
	jsr nested.rawTuple
	bne.w mismatch
	cmpa.l a0, a1
	beq.w success
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #1, d0
	bne.w mismatch
	cmpi.b #nested.RAW_PLACEHOLDER, (a0)
	bne.w mismatch
	bra.w success
wrappedLeaf
	tst.w package.Projection.Reserved(a4)
	bne.w conservative
	moveq #-1, d4
	cmpi.w #package.PATH_NAMED_REGISTER<<8, package.PATH_STEP_BYTES(a3)
	beq.w unwrapLeaf
	cmpi.w #package.PATH_REGISTER_VALUE<<8, package.PATH_STEP_BYTES(a3)
	bne.w conservative
	moveq #0, d4
	move.w package.PATH_STEP_BYTES+2(a3), d4
unwrapLeaf
	moveq #nested.RAW_PAREN_OPEN, d1
	jsr nested.unwrap
	bne.w mismatch
	moveq #0, d3
	bsr.w registerName
	bne.w finish
	tst.l d4
	bpl.w promoteLeaf
	cmp.w package.PATH_STEP_BYTES+2(a3), d1
	bne.w mismatch
promoteLeaf
	move.w d1, NameToken.Name(a0)
	move.b d2, NameToken.Qualifier(a0)
success
	moveq #STATUS_OK, d0
	bra.w finish
conservative
	bsr.w conservativePolicy
mismatch
	moveq #STATUS_MISMATCH, d0
finish
	movem.l (sp)+, d3-d5/a2-a3/a5
	tst.l d0
	rts
	.bend  ; rolePath

tupleLeaf	.block
	moveq #0, d0
	move.b package.Projection.Reserved(a4), d0
	moveq #0, d1
	move.b package.Projection.Reserved+1(a4), d1
	jsr nested.rawTuple
	rts
	.bend  ; tupleLeaf

ScalarSyntaxLocal	.struct
Tokens	.res source.MAX_LINE
Output	.res source.MAX_LINE
.endstruct
SCALAR_SYNTAX_LOCAL_BYTES = ScalarSyntaxLocal.Output+source.MAX_LINE
; Check an exact scalar with the installed shared EXVM grammar. No value is
; evaluated and no bytes persist. Lexical qualification is preparation metadata:
; normalize it only in this private syntax copy, before scopes.line processes
; the original record. Package qualifiers and reserved member/field facets stay
; unchanged, and failed rows cannot publish a partial register-role proof.
; A trial span maps to the same immutable original bytes in every row.
; Retain just the last syntax verdict, including mismatch, in this line's
; frame. Both limits must match. No emitted bytes or promoted names escape.
scalarSyntax	.block
	cmpa.l Work.SyntaxStart(a6), a0
	bne.w compile
	cmpa.l Work.SyntaxEnd(a6), a1
	bne.w compile
	move.l Work.SyntaxStatus(a6), d0
	rts
compile
	movem.l d1-d3/a0-a4, -(sp)
	suba.w #SCALAR_SYNTAX_LOCAL_BYTES, sp
	; Scalar checking sees original source IDs, even if this trial row already
	; promoted another register leaf.
	lea Work.Trial(a6), a3
	suba.l a3, a0
	suba.l a3, a1
	adda.l Work.Record(a6), a0
	adda.l Work.Record(a6), a1
	move.l a0, d2
	move.l a1, d0
	sub.l d2, d0
	beq.w mismatch
	cmpi.l #source.MAX_LINE, d0
	bhi.w mismatch
	; Keep the existing no-copy path for already normalized scalar syntax.
	movea.l Work.Package(a6), a2
	lea ScalarSyntaxLocal.Output(sp), a3
	lea SCALAR_SYNTAX_LOCAL_BYTES(sp), a4
	jsr expression.compileUnfolded
	tst.l d0
	bne.w findQualified
	cmpa.l a1, a0
	beq.w good
findQualified
	movea.l d2, a0
	movea.l Work.Package(a6), a2
	moveq #0, d3
	move.w package.Header.NameCount(a2), d3
scan
	cmpa.l a1, a0
	beq.w mismatch
	bhi.w mismatch
	jsr nested.rawTokenBytes
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a0)
	bhi.w scanNext
	cmpi.b #source.QUALIFIED_NAME_QUALIFIER, NameToken.Qualifier(a0)
	bne.w scanNext
	moveq #0, d0
	move.w NameToken.Name(a0), d0
	cmp.l d3, d0
	bhs.w copyQualified
scanNext
	adda.l d1, a0
	bra.w scan
copyQualified
	movea.l d2, a0
	move.l a1, d0
	sub.l d2, d0
	lea ScalarSyntaxLocal.Tokens(sp), a2
copy
	move.b (a0)+, (a2)+
	subq.l #1, d0
	bne.w copy
	movea.l a2, a1
	lea ScalarSyntaxLocal.Tokens(sp), a0
	jsr expression.normalizeSyntax
	tst.l d0
	bne.w mismatch
	lea ScalarSyntaxLocal.Tokens(sp), a0
	movea.l Work.Package(a6), a2
	lea ScalarSyntaxLocal.Output(sp), a3
	lea SCALAR_SYNTAX_LOCAL_BYTES(sp), a4
	jsr expression.compileUnfolded
	tst.l d0
	bne.w mismatch
	cmpa.l a1, a0
	bne.w mismatch
good
	moveq #STATUS_OK, d0
	bra.w done
mismatch
	moveq #STATUS_MISMATCH, d0
done
	adda.w #SCALAR_SYNTAX_LOCAL_BYTES, sp
	movem.l (sp)+, d1-d3/a0-a4
	move.l a0, Work.SyntaxStart(a6)
	move.l a1, Work.SyntaxEnd(a6)
	move.l d0, Work.SyntaxStatus(a6)
	rts
	.bend  ; scalarSyntax

; Exact name A0/A1 -> package candidate D1/D2 without following aliases.
; D3=expected qualifier. Existing package names remain valid numeric leaves.
exactName	.block
	movem.l a0-a1, -(sp)
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #4, d0
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a0)
	bhi.w mismatch
	moveq #0, d0
	move.w NameToken.Name(a0), d0
	moveq #0, d2
	move.b NameToken.Qualifier(a0), d2
	move.l d0, d1
	movea.l Work.Package(a6), a1
	cmp.w package.Header.NameCount(a1), d0
	blo.w qualifier
	movea.l Work.Scopes(a6), a0
	jsr scopes.registerCandidate
	tst.l d0
	bne.w done
qualifier
	cmp.b d3, d2
	bne.w mismatch
	moveq #STATUS_OK, d0
	bra.w done
mismatch
	moveq #STATUS_MISMATCH, d0
done
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; exactName

; A0/A1=exact name,D4=class (-1 any),D3=qualifier. Package is admitted.
; D0=status,D1/D2=package name/qualifier. Other registers retained.
registerName	.block
	movem.l d5-d7/a2-a3, -(sp)
	bsr.w exactName
	bne.w done
	move.l d1, d7
	move.l d2, d6
	movea.l Work.Package(a6), a3
	move.l package.Header.RegisterRows(a3), d0
	move.l package.Header.RegisterCount(a3), d5
	movea.l a3, a2
	adda.l d0, a2
next
	tst.l d5
	beq.w mismatch
	cmp.w (a2), d7
	bne.w advance
	tst.l d4
	bmi.w matched
	cmp.w 2(a2), d4
	beq.w matched
advance
	addq.l #6, a2
	subq.w #1, d5
	bra.w next
matched
	move.l d7, d1
	move.l d6, d2
	moveq #STATUS_OK, d0
	bra.w done
mismatch
	moveq #STATUS_MISMATCH, d0
	bra.w done
done
	movem.l (sp)+, d5-d7/a2-a3
	tst.l d0
	rts
	.bend  ; registerName

; Promote candidate names in a private mask view; masks.project owns grammar.
candidateNames	.block
	movem.l d3-d4/a0-a2, -(sp)
	movea.l a0, a2
next
	cmpa.l a1, a2
	beq.w ok
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a2)
	bhi.w separator
	move.l a1, d0
	sub.l a2, d0
	cmpi.l #4, d0
	blo.w mismatch
	movea.l a2, a0
	movem.l a1, -(sp)
	lea 4(a0), a1
	moveq #0, d3
	moveq #-1, d4
	bsr.w registerName
	movea.l (sp)+, a1
	bne.w done
	move.w d1, NameToken.Name(a2)
	move.b d2, NameToken.Qualifier(a2)
	addq.l #4, a2
	bra.w next
separator
	; Separators are still untrusted; mask grammar validates them afterward.
	cmpi.b #TOKEN_MINUS, (a2)
	beq.w step
	cmpi.b #TOKEN_LIST, (a2)
	beq.w step
	cmpi.b #package.PROJECTION_WHOLE_REGISTER_LIST, package.Projection.Kind(a4)
	bne.w mismatch
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a2)
	bne.w mismatch
step
	addq.l #1, a2
	bra.w next
ok
	moveq #STATUS_OK, d0
	bra.w done
mismatch
	moveq #STATUS_MISMATCH, d0
done
	movem.l (sp)+, d3-d4/a0-a2
	tst.l d0
	rts
	.bend  ; candidateNames

; A0/A1=call argument. Initialize partial coverage once per trial.
consumeCall	.block
	movem.l d0/a2, -(sp)
	tst.w Work.TrialCall(a6)
	bne.w mark
	move.w #1, Work.TrialCall(a6)
	lea Work.TrialUsed(a6), a2
	moveq #scopes.REFERENCE_MASK_BYTES/4-1, d0
clear
	clr.l (a2)+
	dbra d0, clear
mark
	lea Work.TrialUsed(a6), a2
	bsr.w consumeSpan
	movem.l (sp)+, d0/a2
	rts
	.bend  ; consumeCall

; A0/A1=selected Trial span, A2=byte coverage mask. All registers preserved.
; Record framing bounds each span by source.MAX_LINE.
consumeSpan	.block
	movem.l d0-d3/a0-a1, -(sp)
	move.l a0, d0
	move.l a1, d1
	lea Work.Trial(a6), a0
	adda.w Work.Tail(a6), a0
	sub.l a0, d0
	bcs.w conservative
	sub.l a0, d1
	bcs.w conservative
	cmp.l d1, d0
	bhi.w conservative
	moveq #0, d2
	move.w Work.Bytes(a6), d2
	sub.w Work.Tail(a6), d2
	cmp.l d2, d1
	bhi.w conservative
	cmpi.l #source.MAX_LINE, d1
	bhi.w conservative
next
	cmp.l d1, d0
	bhs.w done
	move.l d0, d2
	lsr.l #3, d2
	move.l d0, d3
	movea.l a2, a0
	adda.l d2, a0
	bset d3, (a0)
	addq.l #1, d0
	bra.w next
conservative
	bsr.w conservativePolicy
done
	movem.l (sp)+, d0-d3/a0-a1
	rts
	.bend  ; consumeSpan

; Any matching opaque/empty role plan preserves ordinary reference handling.
conservativePolicy	.block
	movem.l d0/a0, -(sp)
	lea Work.ResultUsed(a6), a0
	moveq #scopes.REFERENCE_MASK_BYTES/4-1, d0
next
	move.l #-1, (a0)+
	dbra d0, next
	movem.l (sp)+, d0/a0
	rts
	.bend  ; conservativePolicy

publishPolicy	.block
	movem.l d0-d1/a0-a1, -(sp)
	movea.l Work.Policy(a6), a0
	move.l a0, d0
	beq.w done
	tst.w Work.Proven(a6)
	beq.w done
	move.w Work.ResultAdditive(a6), scopes.ReferencePolicy.Additive(a0)
	tst.w Work.CallProven(a6)
	beq.w done
	; Add the union of complete operands to the partial argument masks.
	movem.l a0/a2, -(sp)
	lea Work.ResultUsed(a6), a2
	moveq #0, d1
operand
	cmp.w Work.Count(a6), d1
	bhs.w ready
	btst d1, Work.ResultWhole(a6)
	beq.w advance
	move.l d1, d0
	bsr.w trialSpan
	bsr.w consumeSpan
advance
	addq.w #1, d1
	bra.w operand
ready
	movem.l (sp)+, a0/a2
	move.w Work.Bytes(a6), d0
	sub.w Work.Tail(a6), d0
	move.w d0, scopes.ReferencePolicy.TailBytes(a0)
	move.w Work.Name(a6), scopes.ReferencePolicy.Opcode(a0)
	move.b Work.Qualifier(a6), scopes.ReferencePolicy.Qualifier(a0)
	clr.b scopes.ReferencePolicy.Reserved(a0)
	lea scopes.ReferencePolicy.Used(a0), a1
	lea Work.ResultUsed(a6), a0
	moveq #scopes.REFERENCE_MASK_BYTES/4-1, d0
next
	move.l (a0)+, (a1)+
	dbra d0, next
	movea.l Work.Policy(a6), a0
	move.w #1, scopes.ReferencePolicy.Valid(a0)
done
	movem.l (sp)+, d0-d1/a0-a1
	rts
	.bend  ; publishPolicy

; Compare raw framed tokens, merging only changed numeric name payloads.
; A0=Trial,A1=Result; source token framing was checked by nested.rawSpan.
merge	.block
	movem.l d1-d4/a0-a3, -(sp)
	movea.l Work.Record(a6), a2
	movea.l a2, a3
	adda.w Work.Bytes(a6), a3
	addq.l #4, a0
	addq.l #4, a1
	addq.l #4, a2
next
	cmpa.l a3, a2
	bhs.w done
	movem.l a0-a1, -(sp)
	movea.l a2, a0
	movea.l a3, a1
	jsr nested.rawTokenBytes
	movem.l (sp)+, a0-a1
	cmpi.b #abi.PRVM_TOKEN_KIND_REGISTER, (a2)
	bhi.w advance
	move.l (a0), d0
	cmp.l (a2), d0
	beq.w advance
	move.l d0, (a1)
advance
	adda.l d1, a0
	adda.l d1, a1
	adda.l d1, a2
	bra.w next
done
	movem.l (sp)+, d1-d4/a0-a3
	rts
	.bend  ; merge
	.endsection
	.endmodule
