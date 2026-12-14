; Conditional preparation selection over numeric writer records. Unavailable
; guards retain remaining branch envelopes for shared numeric runtime replay;
; selected preparation controls become empty records before expression lowering.
; @opforge-owner: opforge.assembler.language.conditionals
	.module opforge.assembler.language.conditionals
	.cpu 68020
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.assembler.symbols.imports as imports
	.use opforge.assembler.symbols.preparation_values as prep
	.use opforge.assembler.values.values as values
	.use opforge.packages.format as package
	.use opforge.vm.prvm.packed_branch as branches
	.use opforge.vm.prvm.packed_loop as loop_parser
	.use opforge.vm.prvm.abi as loop_abi
	.use opforge.vm.prvm.abi as abi
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.defines as defines
	.use opforge.packages.names as names
	.pub
; Assembler declarations and templates never populate the CLI define namespace.
LIMIT = 16
EXPRESSION = 0
DEFINED = 1
NOT_DEFINED = 2
MATCH_KIND = 3
MATCH_STATIC = 0
MATCH_LIVE = 1
MATCH_INSPECTED = 2
Slot	.struct
Parent	.byte ?
Taken	.byte ?
ElseSeen	.byte ?
Kind	.byte ?
ValueLow	.long ?
PreprocessorArm	.byte ?  ; local selection, independent of assembler activity
MatchMode	.byte ?  ; scoped scalar, live sizing or inspected mnemonic selector
Reserved	.res 2
Unavailable	.long ?
	.endstruct
State	.struct
Depth	.word ?
Active	.word ?
Deferred	.word ?
Static	.word ?  ; configuration discovery can retain unavailable controls
Uncertain	.word ?  ; earliest unavailable conditional depth+1, zero when known
Materializing	.word ?  ; selected source iterations evaluate current known guards
OperandOffset	.word ?  ; shared PRVM offset from the original record
LabelBytes	.word ?  ; validated numeric label prefix, including optional colon
LabelParent	.word ?  ; enclosing branch activity before this control
Acquisition	.word ?  ; capture policy retains every expression guard
PublishBytes	.word ?  ; consumed control prefix for ordinary scope preparation
AuthoredDefine	.word ?  ; zero unavailable, one absent, two defined
Inverse	.word ?  ; current scalar guard inverts successful truth
LocalBoundary	.word ?  ; outgoing preparation arm depth, zero without a boundary
InspectedOperand	.word ?  ; this frontend record materialized a node string
OptionalTruth	.word ?  ; zero ordinary, one false, two true
LayoutOptional	.word ?  ; inspection or presence reads an execution slot
GuardOwner	.long ?  ; optional replay frontend for live selection
SelectGuard	.long ?  ; A0=owner,A1/A2=raw guard,D2=line. D0=status,D1=truth
SelectMatch	.long ?  ; as SelectGuard, D3=selector/candidate/availability,A1=raw end
	.endstruct
SLOTS = State.SelectMatch+4
SLOT_BYTES = Slot.Unavailable+4
SLOT_SHIFT = 4
DEFERRED_SLOTS = SLOTS+LIMIT*SLOT_BYTES
DeferredSlot	.struct
LoopDepth	.word ?
PreparationDepth	.word ?
ElseSeen	.byte ?
Kind	.byte ?
Padding	.res 2
	.endstruct
DEFERRED_SLOT_BYTES = DeferredSlot.Padding+2
DEFERRED_SLOT_SHIFT = 3
SCRATCH_BYTES = DEFERRED_SLOTS+LIMIT*DEFERRED_SLOT_BYTES
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif

; A0=state. Start a strict semantic source with no open conditionals.
begin	.block
	clr.l State.GuardOwner(a0)
	clr.l State.SelectGuard(a0)
	clr.l State.SelectMatch(a0)
	bra.w reset
	.bend  ; begin

; A0=state. Reset per-file branch state, keeping the replay callback.
reset	.block
	clr.w State.InspectedOperand(a0)
	clr.w State.OptionalTruth(a0)
	clr.w State.LayoutOptional(a0)
	clr.w State.LocalBoundary(a0)
	clr.w State.Depth(a0)
	clr.w State.Deferred(a0)
	move.w #1, State.Active(a0)
	clr.w State.Static(a0)
	clr.w State.Uncertain(a0)
	clr.w State.Materializing(a0)
	clr.w State.Acquisition(a0)
	clr.w State.AuthoredDefine(a0)
	moveq #0, d0
	rts
	.bend  ; reset

; A0=state. Start configuration discovery with no open conditionals. Unavailable
; scalar expressions select false, matching Rust's static source-graph scan;
; malformed conditional structure still fails. D0/CCR=status, others preserved.
beginStatic	.block
	bsr.w begin
	move.w #1, State.Static(a0)
	moveq #0, d0
	rts
	.bend  ; beginStatic

	; A0=state. Static source capture executes only preprocessor guards. Scalar
; expression controls remain envelopes, including known .if selectors.
beginAcquisition	.block
	bsr.w begin
	move.w #1, State.Acquisition(a0)
	moveq #0, d0
	rts
	.bend  ; beginAcquisition

; A0=state. D0/CCR=status; reject a conditional crossing a file boundary.
endFile	.block
	moveq #0, d0
	tst.w State.Deferred(a0)
	bne.w unbalanced
	tst.w State.Depth(a0)
	beq.w done
unbalanced
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; endFile

; A0=state. D0/CCR: 1 for source visible to template preparation, 0 hidden.
; Ordinary assembly guards do not remove source from this phase.
preprocessorActive	.block
	movem.l d1/a1, -(sp)
	tst.w State.Active(a0)
	bne.w active
	lea SLOTS(a0), a1
	moveq #0, d1
	move.w State.Depth(a0), d1
	lsl.w #SLOT_SHIFT, d1
next
	tst.w d1
	beq.w active
	subi.w #SLOT_BYTES, d1
	cmpi.b #DEFINED, Slot.Kind(a1, d1.w)
	beq.w preprocessor
	cmpi.b #NOT_DEFINED, Slot.Kind(a1, d1.w)
	bne.w next
preprocessor
	tst.b Slot.PreprocessorArm(a1, d1.w)
	bne.w next
	moveq #0, d0
	bra.w done
active
	moveq #1, d0
done
	movem.l (sp)+, d1/a1
	rts
	.bend  ; preprocessorActive

; A0=writer record,A1=scope state,A2=conditional state.
; D0/CCR=status, D1=one when the normal scope/preparation path should run.
; Control lines and inactive body lines are consumed here; no text is retained.
line	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a6
	movea.l a2, a4
	move.w #branches.Record.Operand, State.OperandOffset(a4)
	clr.w State.LabelBytes(a4)
	clr.w State.LabelParent(a4)
	clr.w State.PublishBytes(a4)
	clr.w State.Inverse(a4)
	clr.w State.LocalBoundary(a4)
	tst.w State.OptionalTruth(a4)
	bne.w openOptional
	tst.w State.LayoutOptional(a4)
	bne.w deferredPolicy
	; An active loop retains expression conditionals for replay. Outer static
	; inactive regions still use normal preparation filtering.
	tst.w State.Active(a4)
	beq.w preparation
	tst.w State.Materializing(a4)
	bne.w sourceSelection
	tst.w layout.State.LoopDepth(a6)
	bne.w deferred
sourceSelection
	tst.w State.Deferred(a4)
	beq.w preparation
deferred
	; Preprocessor controls own branch operands while their preparation frame
	; is innermost; expression conditionals nested there are prepared normally.
	move.w State.Depth(a4), d2
	beq.w deferredPolicy
	subq.w #1, d2
	lsl.w #SLOT_SHIFT, d2
	cmpi.b #MATCH_KIND, SLOTS+Slot.Kind(a4, d2.w)
	beq.w deferredPolicy
	tst.b SLOTS+Slot.Kind(a4, d2.w)
	beq.w deferredPolicy
	move.w State.Deferred(a4), d2
	beq.w preprocessorHead
	subq.w #1, d2
	lsl.w #DEFERRED_SLOT_SHIFT, d2
	lea DEFERRED_SLOTS(a4), a2
	adda.w d2, a2
	move.w State.Depth(a4), d0
	cmp.w DeferredSlot.PreparationDepth(a2), d0
	beq.w deferredPolicy
preprocessorHead
	movea.l layout.State.Package(a6), a1
	move.l a1, d0
	beq.w preparation
	adda.l package.Header.BranchPlan(a1), a1
	moveq #0, d0
	move.b (a5), d0
	addq.w #1, d0
	movea.l a5, a0
	jsr branches.selectDetailed
	bne.w bad
	cmpi.w #branches.GUARD, d1
	beq.w deferredPolicy
	cmpi.w #branches.IF, d1
	bne.w preparation
deferredPolicy
	movea.l layout.State.Package(a6), a1
	move.l a1, d0
	beq.w legacyPreparation
	adda.l package.Header.BranchPlan(a1), a1
	moveq #0, d0
	move.b (a5), d0
	addq.w #1, d0
	movea.l a5, a0
	jsr branches.classifyDetailed
	bne.w bad
	; Static preprocessor controls retain the preparation stack. A closing
	; control belongs to it when that stack is deeper than the deferred opener.
	tst.w d1
	beq.w deferredOrdinary
	cmpi.w #branches.MATCH, d1
	bne.w deferredGuard
	tst.w State.InspectedOperand(a4)
	bne.w preparation
	bra.w deferIf
deferredGuard
	cmpi.w #branches.GUARD, d1
	beq.w deferIf
	cmpi.w #branches.IF, d1
	beq.w deferIf
	move.w State.Deferred(a4), d2
	beq.w preparation
	subq.w #1, d2
	lsl.w #DEFERRED_SLOT_SHIFT, d2
	lea DEFERRED_SLOTS(a4), a2
	adda.w d2, a2
	move.w State.Depth(a4), d0
	cmp.w DeferredSlot.PreparationDepth(a2), d0
	bne.w preparation
	move.b DeferredSlot.Kind(a2), d0
	cmpi.w #branches.ENDMATCH, d1
	beq.w deferredMatchEnd
	cmpi.w #branches.ENDIF, d1
	beq.w deferredIfEnd
	cmpi.b #branches.MATCH, d0
	beq.w deferredMatchArm
	cmpi.w #branches.ELSEIF, d1
	beq.w deferredArm
	cmpi.w #branches.ELSE, d1
	bne.w bad
	bra.w deferredArm
deferredMatchArm
	cmpi.w #branches.CASE, d1
	beq.w deferredArm
	cmpi.w #branches.DEFAULT, d1
	bne.w bad
deferredArm
	bsr.w recordLocalBoundary
	tst.b DeferredSlot.ElseSeen(a2)
	bne.w bad
	cmpi.w #branches.DEFAULT, d1
	beq.w deferredTerminal
	cmpi.w #branches.ELSE, d1
	bne.w deferredReady
deferredTerminal
	move.b #1, DeferredSlot.ElseSeen(a2)
	bra.w deferredReady
deferredMatchEnd
	cmpi.b #branches.MATCH, d0
	bne.w bad
	bra.w deferEndif
deferredIfEnd
	cmpi.b #branches.IF, d0
	bne.w bad
	bra.w deferEndif
deferIf
	moveq #0, d2
	move.w State.Deferred(a4), d2
	cmpi.w #LIMIT, d2
	bhs.w bad
	lsl.w #DEFERRED_SLOT_SHIFT, d2
	lea DEFERRED_SLOTS(a4), a2
	adda.w d2, a2
	clr.b DeferredSlot.ElseSeen(a2)
	move.b #branches.IF, DeferredSlot.Kind(a2)
	cmpi.w #branches.GUARD, d1
	beq.w deferredKindReady
	move.b d1, DeferredSlot.Kind(a2)
deferredKindReady
	move.w layout.State.LoopDepth(a6), DeferredSlot.LoopDepth(a2)
	move.w State.Depth(a4), DeferredSlot.PreparationDepth(a2)
	addq.w #1, State.Deferred(a4)
	bra.w deferredReady
deferEndif
	bsr.w recordLocalBoundary
	tst.w State.Deferred(a4)
	beq.w bad
	move.w layout.State.LoopDepth(a6), d0
	cmp.w DeferredSlot.LoopDepth(a2), d0
	bne.w bad
	subq.w #1, State.Deferred(a4)
	bra.w deferredReady
deferredOrdinary
	; A conditional may surround nested loops, but may not cross its own
	; containing loop's boundary.
	tst.w State.Deferred(a4)
	beq.w preparation
	movea.l layout.State.Package(a6), a1
	cmpi.b #branches.Record.Operand-1, (a5)
	blo.w deferredReady
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, branches.Record.Dot(a5)
	bne.w deferredReady
	move.w branches.Record.Head(a5), d0
	cmp.w package.Header.EndforDirective(a1), d0
	bne.w preparation
	move.w State.Deferred(a4), d2
	subq.w #1, d2
	lsl.w #DEFERRED_SLOT_SHIFT, d2
	lea DEFERRED_SLOTS(a4), a2
	adda.w d2, a2
	move.w layout.State.LoopDepth(a6), d0
	cmp.w DeferredSlot.LoopDepth(a2), d0
	beq.w bad
deferredReady
	moveq #1, d1
	moveq #0, d0
	bra.w done
preparation
	; Shared expression heads are package numeric identities in all regions.
	; Preprocessor name controls retain their existing preparation-only path.
	movea.l layout.State.Package(a6), a1
	move.l a1, d0
	beq.w legacyPreparation
	adda.l package.Header.BranchPlan(a1), a1
	moveq #0, d0
	move.b (a5), d0
	addq.w #1, d0
	movea.l a5, a0
	move.w State.Depth(a4), d2
	beq.w preparationExpression
	subq.w #1, d2
	lsl.w #SLOT_SHIFT, d2
	cmpi.b #MATCH_KIND, SLOTS+Slot.Kind(a4, d2.w)
	beq.w preparationExpression
	tst.b SLOTS+Slot.Kind(a4, d2.w)
	beq.w preparationExpression
	jsr branches.selectDetailed
	bra.w preparationSelected
preparationExpression
	jsr branches.classifyDetailed
preparationSelected
	bne.w bad
	move.w d2, State.OperandOffset(a4)
	move.w d3, State.LabelBytes(a4)
	tst.l d1
	bne.w preparationRole
	move.w #branches.Record.Operand, State.OperandOffset(a4)
preparationRole
	moveq #EXPRESSION, d7
	cmpi.w #branches.MATCH, d1
	beq.w matchLine
	cmpi.w #branches.CASE, d1
	beq.w caseLine
	cmpi.w #branches.DEFAULT, d1
	beq.w defaultLine
	cmpi.w #branches.ENDMATCH, d1
	beq.w endmatchLine
	cmpi.w #branches.GUARD, d1
	bne.w ordinaryIfRole
	move.w #1, State.Inverse(a4)
	bra.w ifLine
ordinaryIfRole
	cmpi.w #branches.IF, d1
	beq.w ifLine
	cmpi.w #branches.ELSEIF, d1
	beq.w elseifLine
	cmpi.w #branches.ELSE, d1
	beq.w elseLine
	cmpi.w #branches.ENDIF, d1
	beq.w endifLine
legacyPreparation
	moveq #0, d1
	move.b (a5), d1
	addq.w #1, d1
	cmpi.w #9, d1
	blo.w ordinary
	moveq #EXPRESSION, d7
	lea 4(a5), a3
	cmpi.b #7, (a3)
	bne.w ordinary
	cmpi.b #1, 1(a3)
	bhi.w ordinary
	tst.b 4(a3)
	bne.w ordinary
	moveq #0, d0
	move.w 2(a3), d0
	sub.w layout.State.Base(a6), d0
	bcs.w ordinary
	cmp.w layout.State.Count(a6), d0
	bhs.w ordinary
	movem.l a0-a1, -(sp)
	lea layout.LEXICAL_STATE(a6), a0
	lea LexicalEntry, a1
	jsr lexical.readEntry
	movem.l (sp)+, a0-a1
	bne.w bad
	lea LexicalEntry, a0
	moveq #0, d2
	move.w records.Entry.Length(a0), d2
	sub.w records.Entry.Leaf(a0), d2
	moveq #0, d0
	move.l records.Entry.Name(a0), d0
	movem.l d1-d2, -(sp)
	moveq #0, d1
	move.w records.Entry.Length(a0), d1
	lea layout.LEXICAL_STATE(a6), a0
	lea LexicalName, a1
	jsr lexical.copyName
	movem.l (sp)+, d1-d2
	bne.w bad
	moveq #0, d0
	move.w LexicalEntry+records.Entry.Leaf, d0
	adda.l d0, a1
	cmpi.w #2, d2
	bne.w checkElse
	move.w (a1), d0
	ori.w #$2020, d0
	cmpi.w #$6966, d0  ; if
	beq.w ifLine
checkElse
	cmpi.w #4, d2
	bne.w checkIfdef
	move.l (a1), d0
	ori.l #$20202020, d0
	cmpi.l #$656c7365, d0  ; else
	beq.w elseLine
checkIfdef
	cmpi.w #5, d2
	bne.w checkSix
	move.l (a1), d0
	ori.l #$20202020, d0
	cmpi.l #$69666465, d0  ; ifde
	bne.w checkEndif
	move.b 4(a1), d0
	ori.b #$20, d0
	cmpi.b #'f', d0
	bne.w checkEndif
	moveq #DEFINED, d7
	bra.w ifLine
checkSix
	cmpi.w #6, d2
	bne.w ordinary
	move.l (a1), d0
	ori.l #$20202020, d0
	cmpi.l #$69666e64, d0  ; ifnd
	bne.w checkElseif
	move.w 4(a1), d0
	ori.w #$2020, d0
	cmpi.w #$6566, d0  ; ef
	bne.w ordinary
	moveq #NOT_DEFINED, d7
	bra.w ifLine
checkElseif
	cmpi.l #$656c7365, d0  ; else
	bne.w ordinary
	move.w 4(a1), d0
	ori.w #$2020, d0
	cmpi.w #$6966, d0  ; if
	bne.w ordinary
	bra.w elseifLine
checkEndif
	cmpi.w #5, d2
	bne.w ordinary
	move.l (a1), d0
	ori.l #$20202020, d0
	cmpi.l #$656e6469, d0  ; endi
	bne.w ordinary
	moveq #0, d0
	move.b 4(a1), d0
	ori.b #$20, d0
	cmpi.b #'f', d0
	bne.w ordinary
	bra.w endifLine
matchLine
	moveq #0, d6
	tst.w State.Active(a4)
	beq.w preparedMatch
	tst.w State.Static(a4)
	bne.w preparedMatch
	tst.w State.InspectedOperand(a4)
	bne.w inspectedMatch
	tst.l State.SelectMatch(a4)
	beq.w retainMatch
	moveq #0, d3
	bsr.w liveMatchOperand
	beq.w liveMatch
	cmpi.l #2, d0  ; the selector can stay with runtime
	bne.w bad
retainMatch
	; Keep the complete envelope for ordinary runtime and ownership replay.
	moveq #branches.MATCH, d1
	bra.w deferIf
liveMatch
	moveq #MATCH_LIVE, d6
	bra.w preparedMatch
inspectedMatch
	moveq #MATCH_INSPECTED, d6
preparedMatch
	moveq #MATCH_KIND, d7
	bra.w ifLine
caseLine
	moveq #1, d7
	bra.w matchArm
defaultLine
	moveq #0, d7
matchArm
	moveq #0, d2
	move.w State.Depth(a4), d2
	beq.w bad
	subq.w #1, d2
	lsl.w #SLOT_SHIFT, d2
	lea SLOTS(a4), a2
	adda.w d2, a2
	cmpi.b #MATCH_KIND, Slot.Kind(a2)
	bne.w bad
	tst.b Slot.ElseSeen(a2)
	bne.w bad
	bsr.w recordLocalBoundary
	moveq #0, d0
	move.b Slot.Parent(a2), d0
	move.w d0, State.LabelParent(a4)
	clr.w State.Active(a4)
	tst.w d7
	beq.w takeElse
	tst.b Slot.Parent(a2)
	beq.w consumed
	tst.b Slot.Taken(a2)
	bne.w consumed
	tst.l Slot.Unavailable(a2)
	bne.w consumed
	moveq #0, d0
	move.w State.OperandOffset(a4), d0
	lea 0(a5, d0.w), a0
	moveq #0, d0
	move.b (a5), d0
	lea 1(a5, d0.w), a1
matchCandidate
	cmpi.b #MATCH_INSPECTED, Slot.MatchMode(a2)
	beq.w inspectedCase
	cmpi.b #MATCH_STATIC, Slot.MatchMode(a2)
	beq.w staticCase
	moveq #1, d3
	bsr.w selectCaseOperand
	bne.w bad
	bra.w compareCase
staticCase
	bsr.w scopedScalar
	bne.w staticCaseUnavailable  ; unavailable static guards select false
compareCase
	cmp.l Slot.ValueLow(a2), d1
	bne.w nextMatchCandidate
matchedCandidate
	move.b #1, Slot.Taken(a2)
	move.w #1, State.Active(a4)
	cmpi.b #MATCH_LIVE, Slot.MatchMode(a2)
	bne.w consumed
	tst.w State.Uncertain(a4)
	bne.w consumed
remainingCaseOperands
	; A winning comparison leaves the rest of this arm for availability only.
	cmpa.l a1, a0
	beq.w consumed
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a0)+
	bne.w bad
	moveq #2, d3
	bsr.w selectCaseOperand
	bne.w bad
	tst.l d1
	bne.w remainingCaseOperands
	bra.w markUncertain
inspectedCase
	bsr.w scopedValue
	bne.w bad
	cmpi.l #values.STRING, d3
	bne.w nextMatchCandidate
	bsr.w sameMnemonic
	beq.w matchedCandidate
nextMatchCandidate
	cmpa.l a1, a0
	beq.w consumed
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a0)+
	bne.w bad
	bra.w matchCandidate
staticCaseUnavailable
	tst.w State.Uncertain(a4)
	bne.w consumed
markUncertain
	move.w State.Depth(a4), State.Uncertain(a4)
	bra.w consumed
endmatchLine
	move.w State.Depth(a4), d2
	beq.w bad
	subq.w #1, d2
	lsl.w #SLOT_SHIFT, d2
	cmpi.b #MATCH_KIND, SLOTS+Slot.Kind(a4, d2.w)
	bne.w bad
	bra.w closeFrame
openOptional
	; Optional bindings already resolved presence during source preparation.
	moveq #EXPRESSION, d7
	bra.w ordinaryIf
ifLine
	tst.w State.Acquisition(a4)
	beq.w ordinaryIf
	tst.w d7
	bne.w ordinaryIf
	tst.w State.Active(a4)
	beq.w ordinaryIf
	moveq #branches.IF, d1
	tst.w State.Inverse(a4)
	beq.w deferIf
	moveq #branches.GUARD, d1
	bra.w deferIf
ordinaryIf
	move.w State.Active(a4), State.LabelParent(a4)
	cmpi.w #MATCH_KIND, d7
	beq.w ifExpression
	tst.w d7
	beq.w ifExpression
	bsr.w definedOperand
	bne.w bad
ifExpression
	moveq #0, d2
	move.w State.Depth(a4), d2
	cmpi.w #LIMIT, d2
	bhs.w bad
	lsl.w #SLOT_SHIFT, d2
	lea SLOTS(a4), a2
	adda.w d2, a2
	move.w State.Active(a4), d0
	move.b d0, Slot.Parent(a2)
	clr.w Slot.Taken(a2)
	move.b d7, Slot.Kind(a2)
	clr.b Slot.PreprocessorArm(a2)
	clr.b Slot.MatchMode(a2)
	clr.l Slot.Unavailable(a2)
	cmpi.w #MATCH_KIND, d7
	beq.w assemblyGuard
	tst.w d7
	beq.w assemblyGuard
	cmpi.w #NOT_DEFINED, d7
	bne.w preprocessorTruth
	eori.b #1, d1
preprocessorTruth
	tst.l d1
	sne Slot.PreprocessorArm(a2)
	bra.w ifValue
assemblyGuard
	tst.w State.Active(a4)
	beq.w ifStored
	cmpi.w #MATCH_KIND, d7
	beq.w staticMatch
	bra.w evaluateIf
staticMatch
	move.b d6, Slot.MatchMode(a2)
	cmpi.w #MATCH_LIVE, d6
	bne.w scopedMatch
	move.l d1, Slot.ValueLow(a2)
	bra.w ifStored
scopedMatch
	moveq #0, d0
	move.w State.OperandOffset(a4), d0
	lea 0(a5, d0.w), a0
	moveq #0, d0
	move.b (a5), d0
	lea 1(a5, d0.w), a1
	cmpi.w #MATCH_INSPECTED, d6
	beq.w scopedInspected
	bsr.w scopedScalar
	bne.w staticUnavailable
	bra.w saveSelector
scopedInspected
	bsr.w scopedValue
	bne.w bad
	cmpi.l #values.STRING, d3
	bne.w bad
saveSelector
	cmpa.l a1, a0
	bne.w bad
	move.l d1, Slot.ValueLow(a2)
	bra.w ifStored
staticUnavailable
	move.l #1, Slot.Unavailable(a2)
	tst.w State.Uncertain(a4)
	bne.w ifStored
	move.w State.Depth(a4), d2
	addq.w #1, d2
	move.w d2, State.Uncertain(a4)
	bra.w ifStored
evaluateIf
	moveq #0, d1
	move.w State.OptionalTruth(a4), d1
	beq.w evaluateScalar
	subq.l #1, d1
	bra.w ifValue
evaluateScalar
	bsr.w evaluateCondition
	beq.w ifValue
	; An unavailable opening guard cannot select preparation effects. Retain
	; its numeric envelope for the shared runtime expression/branch replay.
	; Static discovery keeps its separate uncertainty policy above.
	tst.w State.Static(a4)
	bne.w bad
	movea.l layout.State.Package(a6), a1
	move.l a1, d0
	beq.w bad
	moveq #branches.IF, d1
	tst.w State.Inverse(a4)
	beq.w deferIf
	moveq #branches.GUARD, d1
	bra.w deferIf
ifValue
	tst.l d1
	beq.w ifStored
	moveq #0, d2
	move.w State.Depth(a4), d2
	lsl.w #SLOT_SHIFT, d2
	lea SLOTS(a4), a2
	move.b #1, Slot.Taken(a2, d2.w)
ifStored
	moveq #0, d2
	move.w State.Depth(a4), d2
	lsl.w #SLOT_SHIFT, d2
	lea SLOTS(a4), a2
	adda.w d2, a2
	addq.w #1, State.Depth(a4)
	moveq #0, d0
	move.b Slot.Parent(a2), d0
	and.b Slot.Taken(a2), d0
	move.w d0, State.Active(a4)
	bra.w consumed
elseLine
	moveq #0, d7
	bra.w branchLine
elseifLine
	moveq #1, d7
branchLine
	moveq #0, d2
	move.w State.Depth(a4), d2
	beq.w bad
	subq.w #1, d2
	lsl.w #SLOT_SHIFT, d2
	lea SLOTS(a4), a2
	adda.w d2, a2
	tst.b Slot.ElseSeen(a2)
	bne.w bad
	moveq #0, d0
	move.b Slot.Parent(a2), d0
	move.w d0, State.LabelParent(a4)
	cmpi.b #MATCH_KIND, Slot.Kind(a2)
	beq.w bad
	bsr.w recordLocalBoundary
	move.b (a5), d0
	addq.w #1, d0
	cmp.w State.OperandOffset(a4), d0
	beq.w terminalBranch
	tst.b Slot.Kind(a2)
	beq.w expressionBranch
	bsr.w definedOperand
	bne.w bad
	clr.b Slot.PreprocessorArm(a2)
	clr.w State.Active(a4)
	tst.b Slot.Taken(a2)
	bne.w consumed
	tst.l d1
	beq.w consumed
	move.b #1, Slot.PreprocessorArm(a2)
	move.b #1, Slot.Taken(a2)
	moveq #0, d0
	move.b Slot.Parent(a2), d0
	move.w d0, State.Active(a4)
	bra.w consumed
terminalBranch
	tst.w d7
	beq.w takeElse
	tst.b Slot.Kind(a2)
	beq.w bad  ; expression .elseif requires an expression
	; Preprocessor .elseif with no name is the terminal .else form.
takeElse
	move.b #1, Slot.ElseSeen(a2)
	moveq #0, d0
	move.b Slot.Taken(a2), d0
	eori.b #1, d0
	move.b d0, Slot.PreprocessorArm(a2)
	and.b Slot.Parent(a2), d0
	move.w d0, State.Active(a4)
	move.b #1, Slot.Taken(a2)
	bra.w consumed
expressionBranch
	tst.w d7
	beq.w bad  ; expression .else has no operands
	clr.w State.Active(a4)
	tst.b Slot.Parent(a2)
	beq.w consumed
	tst.b Slot.Taken(a2)
	bne.w consumed
	bsr.w evaluateCondition
	bne.w deferElseif
	tst.l d1
	beq.w consumed
	move.b #1, Slot.Taken(a2)
	move.w #1, State.Active(a4)
	bra.w consumed
deferElseif
	; Earlier false arms have been consumed. The unavailable arm now opens
	; the remaining runtime envelope using the package-owned IF identity.
	movea.l layout.State.Package(a6), a1
	move.l a1, d0
	beq.w bad
	adda.l package.Header.BranchPlan(a1), a1
	lea branches.Program.Rows(a1), a1
	moveq #branches.HEAD_COUNT-1, d3
ifHead
	cmpi.b #branches.IF, branches.Row.Role(a1)
	beq.w promoteElseif
	adda.w #branches.ROW_BYTES, a1
	dbra d3, ifHead
	bra.w bad
promoteElseif
	moveq #0, d0
	move.w State.OperandOffset(a4), d0
	subq.w #branches.Record.Operand-branches.Record.Head, d0
	move.w branches.Row.Head(a1), 0(a5, d0.w)
	subq.w #1, State.Depth(a4)
	moveq #0, d0
	move.b Slot.Parent(a2), d0
	move.w d0, State.Active(a4)
	moveq #branches.IF, d1
	bra.w deferIf

endifLine
	move.w State.Depth(a4), d2
	beq.w bad
	subq.w #1, d2
	lsl.w #SLOT_SHIFT, d2
	cmpi.b #MATCH_KIND, SLOTS+Slot.Kind(a4, d2.w)
	beq.w bad
closeFrame
	moveq #0, d0
	move.b (a5), d0
	addq.w #1, d0
	cmp.w State.OperandOffset(a4), d0
	bne.w bad  ; no operands
	moveq #0, d2
	move.w State.Depth(a4), d2
	beq.w bad
	bsr.w recordLocalBoundary
	subq.w #1, State.Depth(a4)
	move.w State.Depth(a4), d0
	cmp.w State.Uncertain(a4), d0
	bhs.w uncertaintyRetained
	clr.w State.Uncertain(a4)
uncertaintyRetained
	subq.w #1, d2
	lsl.w #SLOT_SHIFT, d2
	lea SLOTS(a4), a2
	moveq #0, d0
	move.b Slot.Parent(a2, d2.w), d0
	move.w d0, State.Active(a4)
	move.w d0, State.LabelParent(a4)
	bra.w consumed
ordinary
	move.w State.Active(a4), d1
	moveq #0, d0
	bra.w done
consumed
	tst.w State.LabelParent(a4)
	beq.w consumedReady
	move.w State.LabelBytes(a4), State.PublishBytes(a4)
consumedReady
	moveq #0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; line
	.priv
; Select the complete opener, or one reached case operand, at its current PC.
; D0=0 selected, 1 failed, 2 retain the runtime envelope (opener only).
liveMatchOperand	.block
	moveq #0, d0
	move.b (a5), d0
	lea 1(a5, d0.w), a2
	moveq #0, d0
	move.w State.OperandOffset(a4), d0
	lea 0(a5, d0.w), a1
	bra.w selectMatchOperand
	.bend  ; liveMatchOperand

; A0/A1=raw range,A2=match slot,D3=1 compare or 2 check availability.
; D0/CCR=status,D1=scalar or availability flag,A0=raw end on success.
selectCaseOperand	.block
	movem.l a1-a2, -(sp)
	movea.l a1, a2
	movea.l a0, a1
	bsr.w selectMatchOperand
	movea.l a1, a0
	movem.l (sp)+, a1-a2
	rts
	.bend  ; selectCaseOperand

selectMatchOperand	.block
	movea.l State.GuardOwner(a4), a0
	movea.l State.SelectMatch(a4), a3
	moveq #0, d2
	move.w source.RecordHeader.Line(a5), d2
	jsr (a3)
	tst.l d0
	rts
	.bend  ; selectMatchOperand

; A0..A1=raw sequence,A6=scope. Compile to discover one expression extent.
; D0/CCR=status,D1/D2=value,A0=end of that expression.
scopedScalar	.block
	move.l d3, -(sp)
	moveq #0, d3
	bsr.w evaluateMatchOperand
	move.l (sp)+, d3
	tst.l d0
	rts
	.bend  ; scopedScalar

; As scopedScalar, with D3=known value kind on success.
scopedValue	.block
	moveq #1, d3
	bra.w evaluateMatchOperand
	.bend  ; scopedValue

evaluateMatchOperand	.block
	movem.l a2-a6, -(sp)
	lea -source.MAX_LINE(sp), sp
	movea.l a0, a5
	movea.l sp, a3
	lea source.MAX_LINE(sp), a4
	tst.l d3
	bne.w compileTyped
	jsr expression.compileUnfolded
	bra.w compiled
compileTyped
	jsr expression.compileValueUnfolded
compiled
	bne.w done
	movea.l a0, a4
	movem.l a0-a1, -(sp)
	movea.l a5, a0
	movea.l a4, a1
	movea.l a6, a2
	; D3 is caller-owned for scalar evaluation and the output for typed values.
	tst.l d3
	bne.w typed
	jsr imports.evaluateScoped
	bra.w evaluated
typed
	jsr imports.evaluateKnown
evaluated
	movem.l (sp)+, a0-a1
done
	lea source.MAX_LINE(sp), sp
	movem.l (sp)+, a2-a6
	tst.l d0
	rts
	.bend  ; evaluateMatchOperand

; A2=slot,A6=scope,D1=case string handle. CCR Z for exact string equality.
; Both handles are offsets in the current preparation value owner.
sameMnemonic	.block
	movem.l d1-d2/a0, -(sp)
	lea layout.VALUE_STATE(a6), a0
	jsr prep.knownOwner
	move.l Slot.ValueLow(a2), d2
	jsr values.equalValues
	movem.l (sp)+, d1-d2/a0
	rts
	.bend  ; sameMnemonic

recordLocalBoundary	.block
	move.w State.Depth(a4), State.LocalBoundary(a4)
	move.w d0, -(sp)
	move.w State.Deferred(a4), d0
	add.w d0, State.LocalBoundary(a4)
	move.w (sp)+, d0
	rts
	.bend  ; recordLocalBoundary

	.pub
; A0=conditional state,D0=current loop depth. Open a retained replay envelope.
; D0/CCR=status; other registers preserved. No expression effects run here.
enterStructuredReplay	.block
	movem.l d1/a1, -(sp)
	moveq #0, d1
	move.w State.Deferred(a0), d1
	cmpi.w #LIMIT, d1
	bhs.w bad
	lsl.w #DEFERRED_SLOT_SHIFT, d1
	lea DEFERRED_SLOTS(a0), a1
	adda.w d1, a1
	clr.b DeferredSlot.ElseSeen(a1)
	move.b #branches.IF, DeferredSlot.Kind(a1)
	move.w d0, DeferredSlot.LoopDepth(a1)
	move.w State.Depth(a0), DeferredSlot.PreparationDepth(a1)
	addq.w #1, State.Deferred(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; enterStructuredReplay

; A0=conditional state. Leave the generated replay envelope.
; D0/CCR=status; other registers preserved.
leaveStructuredReplay	.block
	tst.w State.Deferred(a0)
	beq.w bad
	subq.w #1, State.Deferred(a0)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; leaveStructuredReplay
	.priv

; A5=conditional writer record,A6=scope,A4=conditional state. Use the shared
; expression evaluator in both modes; only static discovery converts failure
; to a false condition. D0/CCR=status,D1=truth value,D2 scratch; others kept.
evaluateCondition	.block
	movem.l a0-a3, -(sp)
	movea.l a5, a0
	moveq #0, d0
	move.b (a0), d0
	lea 1(a0, d0.w), a1
	moveq #0, d0
	move.w State.OperandOffset(a4), d0
	adda.w d0, a0
	movea.l a6, a2
	jsr imports.evaluateScoped
	beq.w known
	tst.w State.Static(a4)
	beq.w tryLive
	tst.w State.Uncertain(a4)
	bne.w unavailable
	move.w State.Depth(a4), d2
	tst.w d7
	bne.w uncertaintyDepthReady
	addq.w #1, d2
uncertaintyDepthReady
	move.w d2, State.Uncertain(a4)
unavailable
	moveq #0, d1
	moveq #0, d0
	bra.w done
known
	or.l d2, d1
	bsr.w invertTruth
	moveq #0, d0
	bra.w done
tryLive
	move.l State.SelectGuard(a4), d0
	beq.w failed
	movea.l d0, a3
	moveq #0, d0
	move.b (a5), d0
	lea 1(a5, d0.w), a2
	moveq #0, d0
	move.w State.OperandOffset(a4), d0
	lea 0(a5, d0.w), a1
	movea.l State.GuardOwner(a4), a0
	moveq #0, d2
	move.w source.RecordHeader.Line(a5), d2
	jsr (a3)
	bne.w done
	bsr.w invertTruth
	bra.w done
failed
	moveq #1, d0
done
	movem.l (sp)+, a0-a3
	tst.l d0
	rts
	.bend  ; evaluateCondition

; Invert successful scalar guard truth only. Unavailable static conditions
; retain their existing uncertainty result. D1=truth; other registers kept.
invertTruth	.block
	tst.w State.Inverse(a4)
	beq.w done
	tst.l d1
	seq d1
	andi.l #1, d1
done
	rts
	.bend  ; invertTruth

; A5=control record,A6=scope. Validate one packed preprocessor name. Read its
; spelling without consulting assembler values. D0/CCR=status,D1=defined.
definedOperand	.block
	movem.l d2/a0-a2, -(sp)
	moveq #0, d1
	cmpi.b #12, (a5)  ; directive plus exactly one four-byte name token
	bne.w invalid
	cmpi.b #1, 9(a5)
	bhi.w invalid
	cmpi.b #1, 12(a5)
	bhi.w invalid
	move.w State.AuthoredDefine(a4), d1
	bmi.w invalid
	beq.w boundName
	subq.l #1, d1
	bra.w good
boundName
	jsr defines.enabled
	beq.w good
	moveq #0, d0
	move.w branches.Record.Operand+abi.PackedName.Id(a5), d0
	cmp.w layout.State.Base(a6), d0
	blo.w packageName
	sub.w layout.State.Base(a6), d0
	bcs.w invalid
	cmp.w layout.State.Count(a6), d0
	bhs.w invalid
	lea layout.LEXICAL_STATE(a6), a0
	lea LexicalEntry, a1
	jsr lexical.readEntry
	bne.w invalid
	move.l LexicalEntry+records.Entry.Name, d0
	moveq #0, d1
	move.w LexicalEntry+records.Entry.Length, d1
	lea LexicalName, a1
	jsr lexical.copyName
	bne.w invalid
	moveq #0, d0
	move.w LexicalEntry+records.Entry.Leaf, d0
	cmp.l d1, d0
	bhs.w invalid
	lea 0(a1, d0.l), a0
	sub.l d0, d1
	bra.w lookup
packageName
	movea.l layout.State.Package(a6), a0
	cmpa.w #0, a0
	beq.w invalid
	jsr names.spelling
	bne.w invalid
	movea.l a1, a0
lookup
	move.l d1, d0
	jsr defines.lookup
	move.l d0, d1
good
	moveq #0, d0
	bra.w done
invalid
	moveq #1, d0
done
	movem.l (sp)+, d2/a0-a2
	tst.l d0
	rts
	.bend  ; definedOperand

	.pub
; D0=bound identifier, A1=scope. Return D0/CCR=status, D1=0/1.
; Like a guard, this observes the lexical declaration bit, never its value.
declared	.block
	movem.l a0-a1, -(sp)
	moveq #0, d1
	sub.w layout.State.Base(a1), d0
	bcs.w good
	cmp.w layout.State.Count(a1), d0
	bhs.w invalid
	lea layout.LEXICAL_STATE(a1), a0
	lea LexicalEntry, a1
	jsr lexical.readEntry
	bne.w invalid
	moveq #0, d1
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a1)
	beq.w good
	moveq #1, d1
good
	moveq #0, d0
	bra.w done
invalid
	moveq #1, d0
done
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; declared

; A0=bound one-name guard, A1=scope, A3/D1=authored spelling/bytes.
; Return AuthoredDefine in D0/CCR: absent=1, declared=2, invalid=-1.
; Read lexical declaration state, never previous-pass values or CLI defines.
priorDeclaration	.block
	movem.l d1-d3/a0-a1/a3, -(sp)
	move.l d1, d3
	beq.w invalid
	moveq #0, d0
	move.w branches.Record.Operand+abi.PackedName.Id(a0), d0
	sub.w layout.State.Base(a1), d0
	bcs.w absent
	cmp.w layout.State.Count(a1), d0
	bhs.w invalid
	lea layout.LEXICAL_STATE(a1), a0
	lea LexicalEntry, a1
	jsr lexical.readEntry
	bne.w invalid
	btst #records.DECLARED_BIT, records.Entry.Flags+1(a1)
	beq.w absent
	; Respect the definition's spelling policy across mixed-profile includes.
	btst #records.EXACT_LEAF_BIT, records.Entry.Flags+1(a1)
	beq.w declared
	move.l records.Entry.Name(a1), d0
	moveq #0, d1
	move.w records.Entry.Length(a1), d1
	moveq #0, d2
	move.w records.Entry.Leaf(a1), d2
	lea LexicalName, a1
	jsr lexical.copyName
	bne.w invalid
	sub.l d2, d1
	cmp.l d3, d1
	bne.w invalid
	adda.l d2, a1
compare
	cmpm.b (a3)+, (a1)+
	bne.w invalid
	subq.l #1, d3
	bne.w compare
declared
	moveq #2, d0
	bra.w done
absent
	moveq #1, d0
	bra.w done
invalid
	moveq #-1, d0
done
	movem.l (sp)+, d1-d3/a0-a1/a3
	rts
	.bend  ; priorDeclaration
	.endsection
	.section bss, kind=bss
; Accessor scratch is consumed before any callback; no Entry view escapes.
LexicalEntry	.res byte, records.ENTRY_BYTES
LexicalName	.res byte, records.NAME_BYTES
	.endsection
	.endmodule
