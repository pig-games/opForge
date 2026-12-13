; Strict source selection before active acquisition and binding export.
; Package PRVMs classify records; EXVM evaluates preparation-known operands.
; @opforge-owner: opforge.assembler.source.control
	.module opforge.assembler.source.control
	.use opforge.assembler.symbols.preparation_values as prep
	.cpu 68020
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.packages.format as package
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.language.conditionals as conditionals
	.use opforge.assembler.language.declaration as declaration
	.use opforge.assembler.symbols.imports as imports
	.use opforge.assembler.values.values as values
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.listing_rows as listing
	.use opforge.assembler.symbols.materialized_scope as materialized
	.use opforge.vm.prvm.packed_loop as loops
	.use opforge.vm.prvm.abi as abi
	.use opforge.platform.memory as memory
	.pub
LIMIT = 16
MAX_ITERATIONS = 65536
EFFECT_FILE = 1
EFFECT_CALL = 2
EFFECT_DEFINITION = 4
EFFECT_NON_SOURCE_FILE = 8
EFFECT_CPU = 16
MATCH_SELECTOR_UNAVAILABLE = 3
Slot	.struct
Body	.long ?
Close	.long ?
After	.long ?
StreamEnd	.long ?
StreamKey	.long ?
Remaining	.long ?
Index	.long ?
Variable	.long ?
Descriptor	.long ?
Structured	.long ?  ; captured List<Instruction> handle, zero for scalar loops
Choices	.long ?  ; remaining immutable candidate cursor for a layout slot
Snapshot	.long ?  ; private execution identity, zero for a source-known loop
Envelope	.word ?  ; generated runtime selection currently surrounds the body
LocalMark	.long ?
Kind	.long ?
Label	.long ?
Scoped	.word ?
Actual	.word ?  ; use live sizing for every decision in this loop
PriorIteration	.word ?  ; lexical materialization depth before this stream opens
Header	.res source.MAX_LINE
.endstruct
SLOT_BYTES = Slot.Header+source.MAX_LINE
State	.struct
BatchActive	.word ?
BatchUsed	.long ?
SavedOutput	.long ?
Batch	.res source.MAX_LINE
Depth	.word ?
PendingKind	.long ?
PendingVariable	.long ?
PendingStructured	.long ?
PendingChoices	.long ?
PendingStreamEnd	.long ?
PendingStreamKey	.long ?
PendingHeader	.long ?
PendingBody	.long ?
PendingClose	.long ?
PendingAfter	.long ?
PendingListingLines	.long ?
PendingAuthoredTail	.word ?
Effects	.long ?
ScanKinds	.res LIMIT*4
Slots	.res memory.Block.Used+4
Opening	.res source.MAX_LINE
Record	.long ?
ActualWhile	.long ?  ; optional A0=Front,A1/A2=guard,D1=iteration,D2=line,D3/D4=tail span
FixedPlacement	.word ?  ; selected iterations preserve the captured placement tail
ListingLoop	.res listing.SKIP_BYTES
SkippedContextStart	.long ?
SkippedContextEnd	.long ?  ; exclusive, zero when no physical extent crossed
SkippedGeneratedStart	.long ?
SkippedGeneratedEnd	.long ?  ; exclusive, zero when no authored template extent crossed
AcquiredUse	.long ?  ; optional A0=Front,A1=normalized graph record,D0=key
ActualIf	.long ?  ; optional A0=Front,A1/A2=guard,D2=line
ActualMatch	.long ?  ; optional A0=Front,A1/A2=operand,D2=line,D3=selector/candidate/availability
	.endstruct
STATE_BYTES = State.ActualMatch+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif

; A0=session, SourceControlContext=zero-initialized State. Reset its traversal.
; D0/CCR=0 success,1 missing context;
; other registers preserved. Compound descriptors remain in the scope owner.
begin	.block
	movem.l a1-a2, -(sp)
	move.l frontend.Frame.SourceControlContext(a0), d0
	beq.w bad
	movea.l d0, a1
	clr.w State.Depth(a1)
	clr.w State.FixedPlacement(a1)
	clr.w State.ListingLoop+listing.Skip.Depth(a1)
	clr.w State.BatchActive(a1)
	clr.l State.Record(a1)
	clr.l State.SkippedContextEnd(a1)
	clr.l State.SkippedGeneratedEnd(a1)
	clr.w frontend.Frame.SourceIteration(a0)
	movea.l a1, a2
	jsr frontend.conditionalState
	move.l a0, conditionals.State.GuardOwner(a1)
	tst.l State.ActualIf(a2)
	beq.w setupMatch
	move.l #selectIf, conditionals.State.SelectGuard(a1)
setupMatch
	tst.l State.ActualMatch(a2)
	beq.w ready
	move.l #selectMatch, conditionals.State.SelectMatch(a1)
ready
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a1-a2
	tst.l d0
	rts
	.bend  ; begin

; A0=Frontend with borrowed SourceControlContext. Free only that state's lazy
; loop slots; preserve every register and original CCR/status on all paths.
finish	.block
	move.w ccr, -(sp)
	movem.l d0/a0, -(sp)
	move.l frontend.Frame.SourceControlContext(a0), d0
	beq.w done
	movea.l d0, a0
	clr.w State.Depth(a0)
	clr.w State.BatchActive(a0)
	clr.l State.Record(a0)
	lea State.Slots(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
done
	movem.l (sp)+, d0/a0
	move.w (sp)+, ccr
	rts
	.bend  ; finish

; A0=session,A1=normalized record. D0/CCR=status,D1=1 consumed / 0 ordinary.
; Other registers preserved. Owned physical or template loops with potential
; acquisition or CPU activation are selected before lexical identities are frozen.
line	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a4
	move.l frontend.Frame.SourceControlContext(a4), d0
	beq.w noContext
	movea.l d0, a5
	move.l a1, State.Record(a5)
	; Template invocation scope envelopes are private records, consumed by the
	; existing scope owner rather than the portable source-control grammar.
	movea.l State.Record(a5), a0
	btst #scopes.LEXICAL_BLOCK_BIT, 1(a0)
	bne.w ordinary
	movea.l a4, a0
	jsr frontend.conditionalState
	tst.w conditionals.State.Uncertain(a1)
	beq.w activityKnown
	move.l a1, -(sp)
	movea.l State.Record(a5), a1
	jsr frontend.authoredInclude
	movea.l (sp)+, a1
	bne.w bad
activityKnown
	tst.w conditionals.State.Active(a1)
	beq.w inactive
	tst.w conditionals.State.Deferred(a1)
	beq.w resolved
	bsr.w retainedStructuredLoop
	bne.w ordinary
	bra.w resolved
inactive
	tst.l frontend.Frame.PreserveSource(a4)
	beq.w ordinary
	movea.l State.Record(a5), a0
	bsr.w classifyLoop
	lea State.ListingLoop(a5), a0
	jsr listing.skipLoop
	move.l d0, d5
	movea.l a4, a0
	jsr frontend.expansionDepth
	cmp.w frontend.Frame.ExpansionFloor(a4), d0
	bls.w inactiveCount  ; physical includes have capture provenance
	movea.l State.Record(a5), a1
	jsr frontend.classifyFile
	bne.w inactiveCount  ; no inactive source action is validated or opened
	cmpi.l #abi.FILE_ACTION_SOURCE, d1
	bne.w inactiveCount
	move.w #1, frontend.Frame.ListingIncludeExtent(a4)
	moveq #1, d5
inactiveCount
	move.l d5, d0
	beq.w inactiveListingReady
	tst.w State.Depth(a5)
	beq.w inactiveListingReady
	moveq #-1, d0  ; enclosing materialization already counted this input
inactiveListingReady
	move.l d0, frontend.Frame.HiddenListingRow(a4)
	bra.w ordinary
resolved
	movea.l a4, a0
	jsr frontend.scopeState
	movea.l a1, a6
	tst.w frontend.Frame.SourceOwned(a4)
	bne.w acquiredGraph
	movea.l a4, a0
	jsr frontend.expansionDepth
	cmp.w frontend.Frame.ExpansionFloor(a4), d0
	bls.w physicalGeometry
acquiredGraph
	movea.l State.Record(a5), a0
	movea.l a6, a1
	jsr scopes.statementRole
	cmpi.l #scopes.KEY_MODULE, d0
	beq.w acquiredModule
	cmpi.l #scopes.KEY_ENDMODULE, d0
	beq.w bad
	cmpi.l #scopes.KEY_USE, d0
	bne.w acquiredGeometry
	bsr.w observeGraph
	bne.w bad
	moveq #scopes.KEY_USE, d0
	bra.w acquiredGeometry
acquiredModule
	bsr.w observeGraph
	bne.w bad
	clr.l frontend.Frame.Used(a4)
	move.w #1, frontend.Frame.OmitListingRow(a4)
	bra.w consumed
observeGraph
	move.l State.AcquiredUse(a5), d1
	bne.w graphCallback
	moveq #1, d0
	rts
graphCallback
	movea.l d1, a2
	movea.l a4, a0
	movea.l State.Record(a5), a1
	jsr (a2)
	rts
acquiredGeometry
	tst.w State.FixedPlacement(a5)
	beq.w selected
	tst.w State.Depth(a5)
	beq.w selected
	bra.w checkGeometry
physicalGeometry
	tst.w State.FixedPlacement(a5)
	beq.w selected
	tst.w State.Depth(a5)
	beq.w selected
	movea.l State.Record(a5), a0
	movea.l a6, a1
	jsr scopes.statementRole
checkGeometry
	; A selected body may not close, replace or place the section whose
	; original root-tail placement authorized acquisition.
	cmpi.l #scopes.KEY_PACK, d0
	beq.w bad
	cmpi.l #scopes.KEY_END, d0
	beq.w bad
	cmpi.l #scopes.KEY_SECTION, d0
	blo.w selected
	cmpi.l #scopes.KEY_PLACE, d0
	bls.w bad
selected
	movea.l State.Record(a5), a0
	bsr.w classifyLoop
	cmpi.l #abi.PRVM_LOOP_MALFORMED, d0
	beq.w bad
	cmpi.l #abi.PRVM_LOOP_ORDINARY, d0
	beq.w ordinaryRecord
	cmpi.l #abi.PRVM_LOOP_ENDFOR, d0
	beq.w closing
	cmpi.l #abi.PRVM_LOOP_ENDWHILE, d0
	beq.w closing
	move.l d0, State.PendingKind(a5)
	move.l d1, State.PendingVariable(a5)
	bsr.w structuredOperand
	bne.w bad
	move.l d1, State.PendingStructured(a5)
	move.l frontend.Frame.SourceCursor(a4), d0
	beq.w ordinary
	movea.l d0, a2
	movea.l a4, a0
	moveq #0, d0
	jsr (a2)
	bne.w bad
	cmp.l d1, d2
	bls.w ordinary  ; direct streaming root has no capture frontier
	move.l d3, State.PendingStreamKey(a5)
	move.l d2, State.PendingStreamEnd(a5)
	move.l d1, State.PendingHeader(a5)
	bsr.w scanBody
	bne.w bad
	tst.l State.PendingStructured(a5)
	bne.w structuredSelected
	move.l State.Effects(a5), d0
	andi.l #EFFECT_FILE+EFFECT_CALL+EFFECT_CPU, d0
	beq.w ordinary
structuredSelected
	tst.l frontend.Frame.PreserveSource(a4)
	beq.w materialize
	tst.w frontend.Frame.SourceOwned(a4)
	bne.w bad
	move.l State.Effects(a5), d0
	andi.l #EFFECT_DEFINITION+EFFECT_NON_SOURCE_FILE, d0
	bne.w bad
materialize
	moveq #0, d0
	move.w State.Depth(a5), d0
	cmpi.w #LIMIT, d0
	bhs.w bad
	addq.l #1, d0
	mulu.w #SLOT_BYTES, d0
	lea State.Slots(a5), a0
	jsr memory.reserveExact
	bne.w bad
	moveq #0, d0
	move.w State.Depth(a5), d0
	mulu.w #SLOT_BYTES, d0
	; Growth copies Used bytes: retain every suspended parent slot.
	move.l d0, d1
	addi.l #SLOT_BYTES, d1
	move.l d1, memory.Block.Used(a0)
	movea.l State.Slots+memory.Block.Pointer(a5), a3
	adda.l d0, a3
	move.l State.PendingBody(a5), Slot.Body(a3)
	move.l State.PendingClose(a5), Slot.Close(a3)
	move.l State.PendingAfter(a5), Slot.After(a3)
	move.l State.PendingStreamEnd(a5), Slot.StreamEnd(a3)
	move.l State.PendingStreamKey(a5), Slot.StreamKey(a3)
	move.l State.PendingKind(a5), Slot.Kind(a3)
	move.l State.PendingVariable(a5), Slot.Variable(a3)
	clr.l Slot.Descriptor(a3)
	move.l State.PendingStructured(a5), Slot.Structured(a3)
	move.l State.PendingChoices(a5), Slot.Choices(a3)
	clr.l Slot.Snapshot(a3)
	clr.w Slot.Envelope(a3)
	clr.l Slot.LocalMark(a3)
	clr.l Slot.Index(a3)
	clr.w Slot.Actual(a3)
	move.w frontend.Frame.SourceIteration(a4), Slot.PriorIteration(a3)
	moveq #0, d0
	movea.l State.Record(a5), a0
	move.b (a0), d0
	addq.l #1, d0
	movea.l State.Record(a5), a0
	lea Slot.Header(a3), a1
copyHeader
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copyHeader
	tst.l Slot.Structured(a3)
	bpl.w sourceHeader
	bsr.w snapshotStructuredLoop
	bne.w bad
	bsr.w selectStructuredCandidate
	bra.w headerEvaluated
sourceHeader
	bsr.w evaluateHeader
headerEvaluated
	bne.w unavailableHeader
	tst.l frontend.Frame.PreserveSource(a4)
	beq.w openSelected
	move.w State.PendingAuthoredTail(a5), frontend.Frame.ListingIncludeExtent(a4)
	moveq #-1, d0
	tst.w State.Depth(a5)
	bne.w listingExtentReady
	move.l State.PendingListingLines(a5), d0
listingExtentReady
	move.l d0, frontend.Frame.HiddenListingRow(a4)
openSelected
	move.l d1, -(sp)
	bsr.w openCollection
	move.l (sp)+, d1
	tst.l d0
	bne.w bad
	tst.l d1
	beq.w skipLoop
	move.l d1, Slot.Remaining(a3)
	tst.l Slot.Structured(a3)
	beq.w iterationMarked
	movea.l a4, a0
	jsr frontend.structuredLocalMark
	move.l d1, Slot.LocalMark(a3)
iterationMarked
	addq.w #1, State.Depth(a5)
	move.w Slot.PriorIteration(a3), d0
	addq.w #1, d0
	move.w d0, layout.State.MaterializedLoops(a6)
	move.w d0, frontend.Frame.SourceIteration(a4)
	bsr.w openIteration
	bne.w bad
	bsr.w selectIterator
	bne.w bad
	move.l Slot.Body(a3), d1
	bsr.w seek
	bne.w bad
	bra.w consumed
skipLoop
	moveq #materialized.COLLECTION_CLOSE, d0
	bsr.w boundary
	bne.w bad
	bsr.w closeStructuredCandidate
	bne.w bad
	move.l Slot.After(a3), d1
	bsr.w seek
	bne.w bad
	tst.l frontend.Frame.PreserveSource(a4)
	beq.w consumed
	tst.l Slot.StreamKey(a3)
	bne.w skippedGenerated
	move.l State.Effects(a5), d0
	andi.l #EFFECT_CALL, d0
	bne.w consumed  ; physical call rows may already be expanded in the authored input
	move.l Slot.Body(a3), State.SkippedContextStart(a5)
	move.l Slot.After(a3), State.SkippedContextEnd(a5)
	bra.w consumed
skippedGenerated
	; Before the first include, authored calls may expand into this extent.
	tst.w frontend.Frame.ListingAuthoredTail(a4)
	beq.w consumed
	tst.w frontend.Frame.SourceOwned(a4)
	bne.w consumed
	move.l State.PendingHeader(a5), State.SkippedGeneratedStart(a5)
	move.l Slot.After(a3), State.SkippedGeneratedEnd(a5)
	bra.w consumed
closing
	tst.w State.Depth(a5)
	beq.w ordinary
	moveq #0, d0
	move.w State.Depth(a5), d0
	subq.w #1, d0
	mulu.w #SLOT_BYTES, d0
	movea.l State.Slots+memory.Block.Pointer(a5), a3
	adda.l d0, a3
	move.l frontend.Frame.SourceCursor(a4), d0
	movea.l d0, a2
	movea.l a4, a0
	moveq #0, d0
	jsr (a2)
	bne.w bad
	cmp.l Slot.StreamKey(a3), d3
	bne.w ordinary
	cmp.l Slot.StreamEnd(a3), d2
	bne.w ordinary
	cmp.l Slot.Close(a3), d1
	bne.w ordinary
	tst.l Slot.Structured(a3)
	beq.w localsExpired
	movea.l a4, a0
	move.l Slot.LocalMark(a3), d1
	jsr frontend.structuredLocalRewind
	bne.w bad
localsExpired
	move.l #-1, frontend.Frame.HiddenListingRow(a4)
	moveq #materialized.ITERATION_CLOSE, d0
	bsr.w boundary
	bne.w bad
	movea.l State.Record(a5), a0
	movea.l a6, a1
	move.l #source.MAX_LINE, d0
	jsr scopes.line
	bne.w bad
	cmpi.l #abi.PRVM_LOOP_WHILE, Slot.Kind(a3)
	beq.w nextWhile
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a3)
	beq.w nextWhile
	subq.l #1, Slot.Remaining(a3)
	beq.w finished
	addq.l #1, Slot.Index(a3)
	bra.w repeat
nextWhile
	addq.l #1, Slot.Index(a3)
	cmpi.l #MAX_ITERATIONS, Slot.Index(a3)
	bhs.w bad
	bsr.w evaluateHeader
	bne.w bad
	tst.l d1
	beq.w finished
repeat
	bsr.w openIteration
	bne.w bad
	bsr.w selectIterator
	bne.w bad
	move.l Slot.Body(a3), d1
	bsr.w seek
	bne.w bad
	bra.w consumed
finished
	addq.l #1, Slot.Index(a3)
	; while already advanced its index before selecting the final guard.
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a3)
	bne.w finishMarker
	subq.l #1, Slot.Index(a3)
finishMarker
	moveq #materialized.COLLECTION_CLOSE, d0
	bsr.w boundary
	bne.w bad
	bsr.w closeStructuredCandidate
	bne.w bad
	tst.l Slot.Snapshot(a3)
	beq.w completedCandidates
	clr.l Slot.Index(a3)
	bsr.w selectStructuredCandidate
	bne.w bad
	tst.l d1
	beq.w completedCandidates
	move.l d1, Slot.Remaining(a3)
	bsr.w openCollection
	bne.w bad
	bsr.w openIteration
	bne.w bad
	bsr.w selectIterator
	bne.w bad
	move.l Slot.Body(a3), d1
	bsr.w seek
	bne.w bad
	bra.w consumed
completedCandidates
	subq.w #1, State.Depth(a5)
	move.w Slot.PriorIteration(a3), layout.State.MaterializedLoops(a6)
	move.w Slot.PriorIteration(a3), frontend.Frame.SourceIteration(a4)
	bra.w consumed
; Selected source loops disappear before runtime replay. Apply the same
; ordinary-record restriction while their innermost owner is still available.
ordinaryRecord
	moveq #0, d0
	move.w State.Depth(a5), d0
	beq.w ordinary
	; Retained nested loops apply their own active-body policy at runtime.
	move.w frontend.Frame.SourceIteration(a4), d0
	cmp.w layout.State.LoopDepth(a6), d0
	bne.w ordinary
	move.w State.Depth(a5), d0
	subq.w #1, d0
	mulu.w #SLOT_BYTES, d0
	movea.l State.Slots+memory.Block.Pointer(a5), a3
	adda.l d0, a3
	; A caller-scope splice can suspend this slot even when it restores
	; equal lexical and materialized depths in the callee.
	move.w frontend.Frame.SourceIteration(a4), d0
	cmp.w Slot.PriorIteration(a3), d0
	bls.w ordinary
	tst.w Slot.Scoped(a3)
	bne.w ordinary
	movea.l State.Record(a5), a0
	moveq #0, d0
	move.b source.RecordHeader.Length(a0), d0
	addq.l #1, d0
	jsr declaration.requireUnlabeled
	bne.w bad
	bra.w ordinary
unavailableHeader
	tst.w Slot.Actual(a3)
	bne.w bad
	move.l State.Effects(a5), d0
	andi.l #EFFECT_FILE, d0
	bne.w bad  ; direct file actions require strict known selection
	bra.w ordinary
ordinary
	moveq #0, d0
	moveq #0, d1
	bra.w done
consumed
	moveq #0, d0
	moveq #1, d1
	bra.w done
bad
	moveq #1, d0
	moveq #0, d1
done
	bsr.w finishBatch
	clr.l State.Record(a5)
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
noContext
	moveq #1, d0
	movem.l (sp)+, d2-d7/a0-a6
	rts
	.bend  ; line

	.priv
; A0=Front,A1/A2=guard,D2=line. D0/status,D1=truth.
selectIf	.block
	movem.l d4/a3, -(sp)
	moveq #0, d4
	bsr.w scanBranchEffects
	bne.w done
	tst.l d1
	beq.w unavailable
	movea.l frontend.Frame.SourceControlContext(a0), a3
	movea.l State.ActualIf(a3), a3
	jsr (a3)
	bra.w done
unavailable
	moveq #1, d0
done
	movem.l (sp)+, d4/a3
	tst.l d0
	rts
	.bend  ; selectIf

; Probe for file actions or CPU changes at the opener. Only a reached case compares
; operands, then checks remaining operands for availability after a match.
; A0=Front,A1/A2=operand,D2=line,D3=0 selector,1 candidate,2 availability.
; D0=0 evaluated,1 failed,2 retain the runtime envelope (opener only).
; D1=scalar or availability flag (1 ready),A1=raw end on success.
selectMatch	.block
	movem.l d4/a3, -(sp)
	moveq #0, d4
	tst.l d3
	bne.w evaluate
	moveq #1, d4
	bsr.w scanBranchEffects
	bne.w noEffects
	tst.l d1
	beq.w noEffects
	move.l d1, d4
evaluate
	movea.l frontend.Frame.SourceControlContext(a0), a3
	movea.l State.ActualMatch(a3), a3
	jsr (a3)
	beq.w done
	cmpi.l #MATCH_SELECTOR_UNAVAILABLE, d0
	bne.w failed
	cmpi.l #EFFECT_CPU, d4
	beq.w noEffects  ; a CPU-only envelope can use resolved runtime bindings
failed
	moveq #1, d0
	bra.w done
noEffects
	moveq #2, d0
done
	movem.l (sp)+, d4/a3
	tst.l d0
	rts
	.bend  ; selectMatch

; A0=Front,D4=0 for if, 1 for match. Inspect the current source extent without
; opening any files or activating packages. D0/status,D1=EFFECT_FILE,
; EFFECT_CPU (CPU-only), or zero. File effects take precedence over CPU changes.
scanBranchEffects	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a4
	move.l d4, d7
	suba.l a5, a5  ; CPU-only effect if the rest of the envelope has no files
	movea.l frontend.Frame.SourceCursor(a4), a2
	moveq #0, d0
	jsr (a2)
	bne.w done
	move.l d2, d5
	bsr.w peek
	bne.w done
	moveq #1, d4
	moveq #0, d6
next
	cmp.l d5, d1
	bhs.w absent
	move.l d1, d2
	bsr.w peek
	bne.w done
	movea.l d1, a3
	movea.l a1, a2
	movea.l a4, a0
	jsr frontend.scopeState
	movea.l a2, a0
	jsr scopes.statementRole
	cmpi.l #scopes.KEY_MACRO, d0
	beq.w definition
	cmpi.l #scopes.KEY_SEGMENT, d0
	beq.w definition
	cmpi.l #scopes.KEY_ENDMACRO, d0
	beq.w endDefinition
	cmpi.l #scopes.KEY_ENDSEGMENT, d0
	beq.w endDefinition
	tst.l d6
	bne.w advance
	tst.l d7
	bne.w matchControl
	cmpi.l #scopes.KEY_IF, d0
	beq.w opening
	cmpi.l #scopes.KEY_IFDEF, d0
	beq.w opening
	cmpi.l #scopes.KEY_IFNDEF, d0
	beq.w opening
	cmpi.l #scopes.KEY_ENDIF, d0
	beq.w closing
	bra.w checkFile
matchControl
	cmpi.l #scopes.KEY_MATCH, d0
	beq.w opening
	cmpi.l #scopes.KEY_ENDMATCH, d0
	beq.w closing
checkFile
	movea.l a2, a0
	bsr.w fileAction
	bne.w done
	tst.l d1
	bne.w fileEffect
	movea.l a4, a0
	movea.l a2, a1
	jsr frontend.classifyCpuTransition
	bne.w cpuEffect
	tst.l d7
	beq.w advance
	jsr frontend.templateRole
	cmpi.l #1, d0
	bne.w advance
	; Borrow the current cursor's expansion preview without acquiring a file.
	; Deferred or otherwise unpreviewable calls leave normal replay in charge.
	moveq #frontend.PEEK_AUTHORED_CALL, d0
	move.l d2, d1
	bsr.w peekMode
	bne.w advance
	move.l d3, d1
	beq.w advance
fileEffect
	moveq #EFFECT_FILE, d1
	moveq #0, d0
	bra.w done
cpuEffect
	movea.w #EFFECT_CPU, a5
	bra.w advance
definition
	addq.l #1, d6
	bra.w advance
endDefinition
	subq.l #1, d6
	bmi.w absent
	bra.w advance
opening
	addq.l #1, d4
	bra.w advance
closing
	subq.l #1, d4
	beq.w absent
advance
	move.l a3, d1
	bra.w next
absent
	move.l a5, d1
	moveq #0, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; scanBranchEffects

	.include "control_structured.i"

; A0=writer record. Return the shared package loop classifier result.
; A4=session,A5=State. D0=role,D1=variable,D2=operand offset; preserves other registers.
classifyLoop	.block
	movem.l a1, -(sp)
	moveq #0, d0
	move.b (a0), d0
	addq.l #1, d0
	movea.l frontend.Frame.Package(a4), a1
	move.l package.Header.LoopPlanBytes(a1), d1
	adda.l package.Header.LoopPlan(a1), a1
	jsr loops.classify
	movea.l (sp)+, a1
	rts
	.bend  ; classifyLoop

; Scan owned numeric previews for matching controls and potential acquisition.
; Definitions are skipped by the normal shared scope directive role resolver.
scanBody	.block
	movem.l d3-d7/a0-a3, -(sp)
	clr.l State.Effects(a5)
	move.w frontend.Frame.ListingAuthoredTail(a4), State.PendingAuthoredTail(a5)
	move.l #1, State.PendingListingLines(a5)  ; include the opener
	move.l State.PendingHeader(a5), d1
	bsr.w peek
	bne.w bad
	move.l d1, State.PendingBody(a5)
	moveq #1, d7
	move.l State.PendingKind(a5), State.ScanKinds(a5)
	moveq #0, d6
next
	cmp.l State.PendingStreamEnd(a5), d1
	bhs.w bad
	move.l d1, d5
	bsr.w peek
	bne.w bad
	move.l d1, d4
	addq.l #1, State.PendingListingLines(a5)
	bmi.w bad
	movea.l a1, a0
	movea.l a6, a1
	jsr scopes.statementRole
	cmpi.l #scopes.KEY_MACRO, d0
	beq.w definition
	cmpi.l #scopes.KEY_SEGMENT, d0
	beq.w definition
	cmpi.l #scopes.KEY_ENDMACRO, d0
	beq.w endDefinition
	cmpi.l #scopes.KEY_ENDSEGMENT, d0
	beq.w endDefinition
	tst.l d6
	bne.w advance
	move.l d5, d1
	bsr.w peek
	bne.w bad
	movea.l a1, a0
	bsr.w classifyLoop
	cmpi.l #abi.PRVM_LOOP_MALFORMED, d0
	beq.w bad
	cmpi.l #abi.PRVM_LOOP_ORDINARY, d0
	beq.w file
	cmpi.l #abi.PRVM_LOOP_ENDFOR, d0
	beq.w close
	cmpi.l #abi.PRVM_LOOP_ENDWHILE, d0
	beq.w close
	cmpi.l #LIMIT, d7
	bhs.w bad
	move.l d7, d3
	lsl.l #2, d3
	lea State.ScanKinds(a5), a0
	move.l d0, 0(a0, d3.l)
	addq.l #1, d7
	bra.w advance
close
	move.l d0, d3
	move.l d7, d0
	subq.l #1, d0
	lsl.l #2, d0
	lea State.ScanKinds(a5), a0
	move.l 0(a0, d0.l), d0
	cmpi.l #abi.PRVM_LOOP_WHILE, d0
	beq.w whileClose
	cmpi.l #abi.PRVM_LOOP_BWHILE, d0
	beq.w whileClose
	cmpi.l #abi.PRVM_LOOP_ENDFOR, d3
	bne.w bad
	bra.w matchedClose
whileClose
	cmpi.l #abi.PRVM_LOOP_ENDWHILE, d3
	bne.w bad
matchedClose
	subq.l #1, d7
	bne.w advance
	move.l d5, State.PendingClose(a5)
	move.l d4, State.PendingAfter(a5)
	moveq #0, d0
	bra.w done
file
	move.l d5, d1
	bsr.w peek
	bne.w bad
	move.l a1, -(sp)
	movea.l a4, a0
	jsr frontend.templateRole
	cmpi.l #1, d0
	movea.l (sp)+, a0
	beq.w potentialCall
	bsr.w fileAction
	bne.w bad
	tst.l d1
	beq.w checkCpu
	ori.l #EFFECT_FILE, State.Effects(a5)
	cmpi.l #abi.FILE_ACTION_SOURCE, d1
	beq.w sourceFile
	ori.l #EFFECT_NON_SOURCE_FILE, State.Effects(a5)
	bra.w advance
sourceFile
	move.w #1, State.PendingAuthoredTail(a5)
	bra.w advance
checkCpu
	movea.l a0, a1
	movea.l a4, a0
	jsr frontend.classifyCpuTransition
	beq.w advance
	ori.l #EFFECT_CPU, State.Effects(a5)
	bra.w advance
potentialCall
	ori.l #EFFECT_CALL, State.Effects(a5)
	tst.l frontend.Frame.PreserveSource(a4)
	beq.w advance
	tst.w frontend.Frame.SourceOwned(a4)
	bne.w advance
	tst.w State.PendingAuthoredTail(a5)
	bne.w advance
	moveq #frontend.PEEK_AUTHORED_CALL, d0
	move.l d5, d1
	bsr.w peekMode
	bne.w bad
	add.l d2, State.PendingListingLines(a5)
	bvs.w bad
	move.w d3, State.PendingAuthoredTail(a5)
	bra.w advance
definition
	ori.l #EFFECT_DEFINITION, State.Effects(a5)
	addq.l #1, d6
	bra.w advance
endDefinition
	tst.l d6
	beq.w bad
	subq.l #1, d6
advance
	move.l d4, d1
	bra.w next
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d7/a0-a3
	tst.l d0
	rts
	.bend  ; scanBody

; A3=slot,A6=scope. D0/status,D1=count or while activity. Strict EXVM.
evaluateHeader	.block
	movem.l d4-d7/a0-a2, -(sp)
	tst.l Slot.Structured(a3)
	beq.w ordinaryHeader
	movea.l a4, a0
	movea.l frontend.Frame.QueryBody(a4), a2
	moveq #0, d0
	move.l Slot.Structured(a3), d1
	jsr (a2)
	bne.w bad
	moveq #0, d2
	bra.w countBounds
ordinaryHeader
	lea Slot.Header(a3), a0
	bsr.w classifyLoop
	cmpi.l #abi.PRVM_LOOP_MALFORMED, d0
	beq.w bad
	move.l d0, d7
	movea.l a0, a1
	moveq #0, d0
	move.b (a0), d0
	addq.l #1, d0
	adda.l d0, a1
	adda.l d2, a0
	tst.w Slot.Actual(a3)
	bne.w actualWhile
	movea.l a6, a2
	jsr imports.evaluateKnown
	bne.w maybeActual
	cmpi.l #abi.PRVM_LOOP_WHILE, d7
	beq.w whileValue
	cmpi.l #abi.PRVM_LOOP_BWHILE, d7
	beq.w whileValue
	tst.l Slot.Variable(a3)
	bmi.w countValue
	cmpi.l #values.LIST, d3
	blo.w bad
	cmpi.l #values.TYPED_LIST, d3
	bhi.w bad
	move.l d1, Slot.Descriptor(a3)
	lea layout.VALUE_STATE(a6), a0
	jsr prep.knownOwner
	jsr values.compoundLength
	bne.w bad
	bra.w countBounds
maybeActual
	cmpi.l #abi.PRVM_LOOP_WHILE, d7
	bne.w bad
	move.l State.Effects(a5), d0
	andi.l #EFFECT_FILE+EFFECT_CPU, d0
	beq.w bad
actualWhile
	movea.l State.ActualWhile(a5), a2
	cmpa.w #0, a2
	beq.w bad
	move.l a3, -(sp)
	movea.l a1, a2
	movea.l a0, a1
	movea.l a4, a0
	move.l Slot.Index(a3), d1
	moveq #0, d2
	move.w Slot.Header+source.RecordHeader.Line(a3), d2
	movem.l d3-d4, -(sp)
	move.l Slot.After(a3), d3
	move.l Slot.StreamEnd(a3), d4
	movea.l State.ActualWhile(a5), a3
	jsr (a3)
	movem.l (sp)+, d3-d4
	movea.l (sp)+, a3
	tst.l d0
	bne.w bad
	move.w #1, Slot.Actual(a3)
	tst.l d1
	beq.w good
	moveq #1, d1
	bra.w good
whileValue
	tst.l d3
	bne.w bad
	or.l d2, d1
	beq.w good
	moveq #1, d1
	bra.w good
countValue
	tst.l d3
	bne.w bad
countBounds
	tst.l d2
	bne.w bad
	cmpi.l #MAX_ITERATIONS, d1
	bhi.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d4-d7/a0-a2
	tst.l d0
	rts
	.bend  ; evaluateHeader

; A3=slot,A6=scope. Seed the fresh iterator scalar for normal preparation.
selectIterator	.block
	movem.l d1-d3/a0, -(sp)
	tst.l Slot.Structured(a3)
	beq.w ordinaryIterator
	move.l a2, -(sp)
	movea.l a4, a0
	movea.l frontend.Frame.QueryBody(a4), a2
	moveq #1, d0
	move.l Slot.Structured(a3), d1
	move.l Slot.Index(a3), d2
	jsr (a2)
	movea.l (sp)+, a2
	bne.w done
	move.l Slot.Variable(a3), d0
	jsr frontend.structuredBindIterator
	bra.w done
ordinaryIterator
	tst.l Slot.Variable(a3)
	bmi.w good
	lea layout.VALUE_STATE(a6), a0
	jsr prep.knownOwner
	move.l Slot.Descriptor(a3), d1
	move.l Slot.Index(a3), d2
	moveq #0, d3
	jsr values.compoundGet
	bne.w done
	movem.l d1-d5/d7, -(sp)
	move.l Slot.Variable(a3), d7
	move.l d2, d3
	move.l d1, d2
	moveq #0, d4
	moveq #1, d5
	moveq #0, d0
	move.w layout.State.Base(a6), d0
	moveq #0, d1
	move.w layout.State.Count(a6), d1
	lea layout.VALUE_STATE(a6), a0
	jsr prep.setKnown
	movem.l (sp)+, d1-d5/d7
	bne.w done
	bsr.w scalarDestination
	movea.l a4, a0
	move.l Slot.Variable(a3), d0
	jsr frontend.sourceScalar
	bne.w done
	bsr.w appendScalar
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0
	tst.l d0
	rts
	.bend  ; selectIterator

; A4=session,A5=State,D1=owned source offset. Numeric callbacks preserve our state.
peek	.block
	moveq #frontend.PEEK_NUMERIC, d0
	bra.w peekMode
	.bend  ; peek

peekMode	.block
	move.l a2, -(sp)
	movea.l frontend.Frame.SourcePeek(a4), a2
	cmpa.w #0, a2
	beq.w bad
	movea.l a4, a0
	jsr (a2)
	bra.w done
bad
	moveq #1, d0
done
	movea.l (sp)+, a2
	tst.l d0
	rts
	.bend  ; peekMode

seek	.block
	move.l a2, -(sp)
	movea.l frontend.Frame.SourceCursor(a4), a2
	movea.l a4, a0
	moveq #1, d0
	jsr (a2)
	movea.l (sp)+, a2
	tst.l d0
	rts
	.bend  ; seek

; A0=raw record,A4=session,A5=State. D0/status,D1=selected file action (0 absent).
fileAction	.block
	movem.l a0-a1, -(sp)
	movea.l a0, a1
	movea.l a4, a0
	jsr frontend.classifyFile
	cmpi.l #abi.PRVM_STATUS_INVALID_TOKEN, d0
	bne.w done
	moveq #1, d1  ; potentially selected file; validate only when active
	moveq #0, d0
done
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; fileAction

; Bind a fresh iterator identity for this selected iteration through scopes.
openIteration	.block
	movem.l d1-d3/a0-a2, -(sp)
	lea Slot.Header(a3), a0
	lea State.Opening(a5), a1
	moveq #0, d0
	move.b (a0), d0
copy
	move.b (a0)+, (a1)+
	dbf d0, copy
	tst.w Slot.Scoped(a3)
	beq.w headerReady
	cmpi.l #materialized.ANONYMOUS, Slot.Label(a3)
	beq.w headerReady
	lea State.Opening+source.RECORD_HEADER_BYTES+source.NAME_TOKEN_BYTES+1(a5), a0
	lea State.Opening+source.RECORD_HEADER_BYTES(a5), a1
	moveq #0, d0
	move.b State.Opening+source.RecordHeader.Length(a5), d0
	subi.l #source.RECORD_HEADER_BYTES+source.NAME_TOKEN_BYTES, d0
stripLabel
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w stripLabel
	subi.b #source.NAME_TOKEN_BYTES+1, State.Opening+source.RecordHeader.Length(a5)
headerReady
	lea State.Opening(a5), a0
	movea.l a6, a1
	move.l #source.MAX_LINE, d0
	jsr scopes.line
	bne.w done
	lea State.Opening(a5), a0
	bsr.w classifyLoop
	move.l d1, Slot.Variable(a3)
	moveq #materialized.ITERATION_OPEN, d0
	bsr.w boundary
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; openIteration

; A3=selected slot. Declare one scoped collection, then publish its open marker.
openCollection	.block
	clr.w Slot.Scoped(a3)
	move.l #materialized.ANONYMOUS, Slot.Label(a3)
	cmpi.l #abi.PRVM_LOOP_BFOR, Slot.Kind(a3)
	beq.w scoped
	cmpi.l #abi.PRVM_LOOP_BWHILE, Slot.Kind(a3)
	bne.w good
scoped
	move.w #1, Slot.Scoped(a3)
	lea Slot.Header(a3), a0
	movea.l a6, a1
	jsr scopes.materializedCollection
	bne.w done
	move.l d1, Slot.Label(a3)
	moveq #materialized.COLLECTION_OPEN, d0
	bsr.w boundary
	bra.w done
good
	moveq #0, d0
done
	tst.l d0
	rts
	.bend  ; openCollection

; Append a private boundary to one bounded publication batch.
boundary	.block
	movem.l d1-d3/a0, -(sp)
	tst.w Slot.Scoped(a3)
	beq.w good
	bsr.w beginBatch
	move.l State.BatchUsed(a5), d1
	cmpi.l #source.MAX_LINE-materialized.RECORD_BYTES, d1
	bhi.w bad
	lea State.Batch(a5), a0
	adda.l d1, a0
	move.l Slot.Label(a3), d1
	move.l Slot.Index(a3), d2
	moveq #0, d3
	move.w Slot.Header+source.RecordHeader.Line(a3), d3
	jsr materialized.emit
	bne.w done
	addi.l #materialized.RECORD_BYTES, State.BatchUsed(a5)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0
	tst.l d0
	rts
	.bend  ; boundary

beginBatch	.block
	tst.w State.BatchActive(a5)
	bne.w done
	move.w #1, State.BatchActive(a5)
	clr.l State.BatchUsed(a5)
	move.l frontend.Frame.Output(a4), State.SavedOutput(a5)
done
	rts
	.bend  ; beginBatch
scalarDestination	.block
	tst.w State.BatchActive(a5)
	beq.w done
	; Compile into the complete existing scratch record, never a batch tail.
	lea State.Opening(a5), a0
	move.l a0, frontend.Frame.Output(a4)
done
	rts
	.bend  ; scalarDestination
; Copy the already bounded compiled initializer only after checking batch space.
appendScalar	.block
	movem.l d1-d2/a0-a1, -(sp)
	tst.w State.BatchActive(a5)
	beq.w good
	move.l frontend.Frame.Used(a4), d1
	cmpi.l #source.RECORD_HEADER_BYTES, d1
	blo.w bad
	move.l State.BatchUsed(a5), d2
	add.l d1, d2
	bcs.w bad
	cmpi.l #source.MAX_LINE, d2
	bhi.w bad
	lea State.Batch(a5), a1
	adda.l State.BatchUsed(a5), a1
	lea State.Opening(a5), a0
copy
	move.b (a0)+, (a1)+
	subq.l #1, d1
	bne.w copy
	move.l d2, State.BatchUsed(a5)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; appendScalar

; D0=status,D1=consumed. Restore borrowed frontend views on every exit,
; then publish the complete numeric batch through the frontend.
finishBatch	.block
	movem.l d1/a0-a1, -(sp)
	tst.w State.BatchActive(a5)
	beq.w done
	clr.w State.BatchActive(a5)
	move.l State.SavedOutput(a5), frontend.Frame.Output(a4)
	tst.l d0
	bne.w done
	move.l State.BatchUsed(a5), d0
	cmpi.l #source.MAX_LINE, d0
	bhi.w bad
	movea.l a4, a0
	lea State.Batch(a5), a1
	jsr frontend.data
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; finishBatch

	.endsection
	.endmodule
