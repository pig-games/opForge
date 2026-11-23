; Callable lifecycle qualification harness. The caller supplies the same valid,
; nonempty frozen Frame used by the normal CLI; output follows normal emission.
; @opforge-owner: opforge.tests.assembler.assembly_session_probe
	.module opforge.tests.assembler.assembly_session_probe
	.cpu 68020
	.use opforge.assembler.layout.assembly as assembly
	.use opforge.assembler.source.acquisition_decisions as decisions
	.use opforge.assembler.layout.session as session
	.use opforge.assembler.layout.sections as sections
	.use opforge.assembler.layout.hunk_placement as placement
	.use opforge.assembler.output.plan as outputPlan
	.use opforge.assembler.output.control as outputControl
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.packages.format as package
	.use opforge.platform.memory as memory
	.use opforge.vm.exprvm.runtime as expressionVm
	.use opforge.vm.prvm.abi as sourceAbi
	.pub
MAX_STEPS = 1048576
GUARD = $c0decafe
Saved	.struct
Count	.long ?
Base	.long ?
Steps	.long ?
.endstruct
SAVED_BYTES = Saved.Steps+4
	.section code, kind=code
; A0=Frame. D0/CCR=status; other registers preserved. Expected API rejections
; must preserve the active owner, and strict emission must use that same owner.
run	.block
	movem.l d1-d4/a0-a2/a5-a6, -(sp)
	suba.w #SAVED_BYTES, sp
	movea.l a0, a5
	movea.l assembly.Frame.Context(a5), a1
	move.l package.Context.Count(a1), Saved.Count(sp)
	move.l assembly.Frame.Records(a5), Saved.Base(sp)
	clr.l Saved.Steps(sp)
	tst.l assembly.Frame.RecordBytes(a5)
	beq.w bad
	bsr.w checkMapPlan
	bne.w bad
	bsr.w checkSectionEligibility
	bne.w bad
	bsr.w checkSizingFacet
	bne.w bad
	bsr.w checkGrowingSizing
	bne.w bad
	; A semantic initialization failure must release its partially built owner.
	clr.l package.Context.Count(a1)
	jsr assembly.beginSizing
	movea.l assembly.Frame.Context(a5), a1
	move.l Saved.Count(sp), package.Context.Count(a1)
	tst.l d0
	beq.w bad
	jsr assembly.release
	bne.w bad
	jsr assembly.beginSizing
	bne.w bad
	; Release an actual suspended traversal with an unrelated A6. It must clear
	; the captured Context's text borrow, preserving this caller-owned sentinel.
	move.l assembly.Frame.RecordBytes(a5), d0
	moveq #1, d1
	jsr assembly.advance
	bne.w bad
	move.l #GUARD, GuardContext+package.Context.TextState
	lea GuardContext, a6
	jsr assembly.release
	bne.w bad
	cmpi.l #GUARD, GuardContext+package.Context.TextState
	bne.w bad
	movea.l assembly.Frame.Context(a5), a1
	tst.l package.Context.TextState(a1)
	bne.w bad
	jsr assembly.beginSizing
	bne.w bad
	; A rejected full driver must not release this already active owner.
	jsr assembly.assemble
	tst.l d0
	beq.w bad
	; Sealing before any traversal must reject without destroying the owner.
	jsr assembly.finishSizing
	tst.l d0
	beq.w bad
	move.l assembly.Frame.RecordBytes(a5), d0
	subq.l #1, d0
	moveq #1, d1
	jsr assembly.advance
	tst.l d0
	beq.w bad
	; A relocated base must reject before owners dereference their pinned views.
	addq.l #1, assembly.Frame.Records(a5)
	move.l assembly.Frame.RecordBytes(a5), d0
	moveq #1, d1
	jsr assembly.advance
	move.l Saved.Base(sp), assembly.Frame.Records(a5)
	tst.l d0
	beq.w bad
resume
	addq.l #1, Saved.Steps(sp)
	cmpi.l #MAX_STEPS, Saved.Steps(sp)
	bhi.w bad
	move.l assembly.Frame.RecordBytes(a5), d0
	moveq #1, d1
	jsr assembly.advance
	bne.w bad
	cmpi.l #session.ADVANCED, d1
	beq.w resume
	cmpi.l #session.FRONTIER, d1
	beq.w seal
	cmpi.l #session.TERMINATED, d1
	bne.w bad
seal
	jsr assembly.finishSizing
	bne.w bad
	jsr assembly.emit
	bne.w bad
	jsr assembly.release
	bne.w bad
	; Releasing again is idempotent and must preserve final Frame.Used.
	jsr assembly.release
	bra.w done
bad
	move.l Saved.Base(sp), assembly.Frame.Records(a5)
	movea.l assembly.Frame.Context(a5), a1
	move.l Saved.Count(sp), package.Context.Count(a1)
	jsr assembly.release
	moveq #1, d0
done
	adda.w #SAVED_BYTES, sp
	movem.l (sp)+, d1-d4/a0-a2/a5-a6
	tst.l d0
	rts
	.bend  ; run

; Canonical map requests use the shared plan validator and static observer.
; Every valid mode can be observed and published.
checkMapPlan	.block
	movem.l d1-d7/a0-a6, -(sp)
	moveq #source.MAP_SYMBOLS_NONE, d7
mode
	move.b d7, MapFixture+source.MapOutput.Symbols
	lea MapCursor, a0
	move.l #MapFixture, outputPlan.Cursor.Records(a0)
	move.l #MapFixtureEnd-MapFixture, outputPlan.Cursor.Bytes(a0)
	clr.l outputPlan.Cursor.Offset(a0)
	move.l #GUARD, d4
	jsr outputPlan.next
	bne.w bad
	cmpi.l #outputPlan.MAP, d1
	bne.w bad
	tst.l d2
	bne.w bad
	cmpa.l #0, a1
	bne.w bad
	cmpi.l #1, d3
	bne.w bad
	cmpi.l #GUARD, d4
	bne.w bad
	cmpa.l #MapFixture+source.MapOutput.Path, a2
	bne.w bad
	movea.l outputPlan.Cursor.Options(a0), a3
	cmpa.l #MapFixture+source.MapOutput.Symbols, a3
	bne.w bad
	jsr outputPlan.next
	cmpi.l #outputPlan.END, d0
	bne.w bad
	lea MapFixture, a0
	lea MapFixtureEnd, a1
	suba.l a2, a2
	suba.l a3, a3
	jsr outputControl.observe
	bne.w bad
	addq.l #1, d7
	cmpi.l #source.MAP_SYMBOLS_PUBLIC, d7
	bls.w mode
	; Bad mode, extent and path bytes reject in the shared owner.
	move.b #source.MAP_SYMBOLS_PUBLIC+1, MapFixture+source.MapOutput.Symbols
	bsr.w rejected
	beq.w bad
	clr.b MapFixture+source.MapOutput.Symbols
	move.b #2, MapFixture+source.MapOutput.PathBytes
	bsr.w rejected
	beq.w bad
	move.b #1, MapFixture+source.MapOutput.PathBytes
	clr.b MapFixture+source.MapOutput.Path
	bsr.w rejected
	beq.w bad
	moveq #0, d0
	bra.w done
rejected
	lea MapCursor, a0
	clr.l outputPlan.Cursor.Offset(a0)
	jsr outputPlan.next
	cmpi.l #outputPlan.INVALID, d0
	seq d0
	andi.l #1, d0
	rts
bad
	moveq #1, d0
done
	clr.b MapFixture+source.MapOutput.Symbols
	move.b #1, MapFixture+source.MapOutput.PathBytes
	move.b #'x', MapFixture+source.MapOutput.Path
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; checkMapPlan

; Final Hunk eligibility belongs to its selected slots; discovery may size
; an unmapped aligned source, while malformed alignment still rejects.
checkSectionEligibility	.block
	movem.l d1-d4/a0-a6, -(sp)
	lea EligibilityRecords, a0
	lea EligibilityState, a1
	moveq #-1, d1
	moveq #0, d3
	suba.l a3, a3
	move.l #EligibilityEnd-EligibilityRecords, d0
	jsr sections.scan
	bne.w bad
	move.w #1, EligibilityOutput+6
	move.l #EligibilityEnd-EligibilityRecords, d0
	jsr sections.scan
	tst.l d0
	beq.w bad
	move.l #EligibilityEnd-EligibilityRecords, d0
	jsr sections.scanPending
	bne.w bad
	move.l #4, EligibilityLogical+source.LogicalSection.Alignment
	move.l #EligibilityEnd-EligibilityRecords, d0
	jsr sections.scanPending
	bne.w bad
	move.l #EligibilityEnd-EligibilityRecords, d0
	jsr sections.scan
	tst.l d0
	beq.w bad
	move.l #3, EligibilityLogical+source.LogicalSection.Alignment
	move.l #EligibilityEnd-EligibilityRecords, d0
	jsr sections.scanPending
	tst.l d0
	beq.w bad
	move.b #source.FLAG_LAYOUT, SameSlotConcrete+source.RecordHeader.Flags
	move.l #1, EligibilityLogical+source.LogicalSection.Alignment
	clr.w EligibilityOutput+6
	; Same-slot logical compatibility is ordinary reopening, with proof of
	; a concrete declaration and no self-mapping accounting.
	lea SameSlotRecords, a0
	move.l #SameSlotEnd-SameSlotRecords, d0
	jsr sections.scan
	bne.w bad
	tst.w EligibilityState+sections.SLOTS+sections.SectionSlot.Target
	bne.w bad
	tst.w EligibilityState+sections.State.MapCount
	bne.w bad
	cmpi.w #1, EligibilityState+sections.State.OrderCount
	bne.w bad
	tst.w EligibilityState+sections.State.ScalarFlat
	beq.w bad
	move.b #source.FLAG_LAYOUT|source.FLAG_OMIT, SameSlotConcrete+source.RecordHeader.Flags
	move.l #SameSlotEnd-SameSlotRecords, d0
	jsr sections.scan
	tst.l d0
	beq.w bad
	move.b #source.FLAG_LAYOUT, SameSlotConcrete+source.RecordHeader.Flags
	; An omitted malformed layout payload is never interpreted by either scan.
	lea OmittedGeometry, a0
	move.l #OmittedEnd-OmittedGeometry, d0
	jsr sections.scan
	bne.w bad
	move.l #OmittedEnd-OmittedGeometry, d0
	jsr placement.scan
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	move.l #1, EligibilityLogical+source.LogicalSection.Alignment
	clr.w EligibilityOutput+6
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a6
	tst.l d0
	rts
	.bend  ; checkSectionEligibility

; Discovery is explicit frozen state, never inferred from a missing allocator.
FacetSaved	.struct
Allocate	.long ?
Capacity	.long ?
Pending	.long ?
Observer	.long ?
.endstruct
FACET_SAVED_BYTES = FacetSaved.Observer+4
checkSizingFacet	.block
	movem.l d1-d4/a0-a2/a5-a6, -(sp)
	suba.w #FACET_SAVED_BYTES, sp
	movea.l a0, a5
	move.l assembly.Frame.Allocate(a5), FacetSaved.Allocate(sp)
	move.l assembly.Frame.Capacity(a5), FacetSaved.Capacity(sp)
	move.l assembly.Frame.PendingSourceSelection(a5), FacetSaved.Pending(sp)
	move.l assembly.Frame.DeclarationObserver(a5), FacetSaved.Observer(sp)
	tst.l FacetSaved.Pending(sp)
	bne.w bad
	move.l a5, ObserverFrame
	clr.l ObserverBegins
	clr.l ObserverLabels
	move.l #observeFacts, assembly.Frame.DeclarationObserver(a5)
	move.w #1, ObserverFailBegin
	jsr assembly.beginSizing
	tst.l d0
	beq.w bad
	clr.w ObserverFailBegin
	jsr assembly.release
	bne.w bad
	movea.l assembly.Frame.Context(a5), a1
	tst.l package.Context.TextState(a1)
	bne.w bad
	move.l #2, assembly.Frame.PendingSourceSelection(a5)
	jsr assembly.beginSizing
	tst.l d0
	beq.w bad
	move.l #1, assembly.Frame.PendingSourceSelection(a5)
	clr.l assembly.Frame.Allocate(a5)
	jsr assembly.beginSizing
	bne.w bad
	; The callback pointer is also frozen while a sizing owner is active.
	clr.l assembly.Frame.DeclarationObserver(a5)
	move.l assembly.Frame.RecordBytes(a5), d0
	moveq #0, d1
	jsr assembly.advance
	tst.l d0
	beq.w bad
	move.l #observeFacts, assembly.Frame.DeclarationObserver(a5)
	; Changing the frozen facet must reject without destroying its owner.
	clr.l assembly.Frame.PendingSourceSelection(a5)
	move.l assembly.Frame.RecordBytes(a5), d0
	moveq #0, d1
	jsr assembly.advance
	tst.l d0
	beq.w bad
	move.l #1, assembly.Frame.PendingSourceSelection(a5)
	move.l assembly.Frame.RecordBytes(a5), d0
	moveq #0, d1
	jsr assembly.advance
	bne.w bad
	jsr assembly.finishSizing
	bne.w bad
	tst.l ObserverLabels
	beq.w bad
	cmpi.l #2, ObserverBegins
	blo.w bad
	jsr assembly.emit
	tst.l d0
	beq.w bad
	move.l FacetSaved.Allocate(sp), assembly.Frame.Allocate(a5)
	jsr assembly.emit
	tst.l d0
	beq.w bad
	clr.l assembly.Frame.Allocate(a5)
	; Clearing the Frame after sizing cannot evade the captured pending state.
	clr.l assembly.Frame.PendingSourceSelection(a5)
	jsr assembly.emit
	tst.l d0
	beq.w bad
	move.l #1, assembly.Frame.PendingSourceSelection(a5)
	jsr assembly.release
	bne.w bad
	; Final null-allocator sizing also measures; no allocation is an emit bypass.
	clr.l assembly.Frame.PendingSourceSelection(a5)
	jsr assembly.beginSizing
	bne.w bad
	move.l assembly.Frame.RecordBytes(a5), d0
	moveq #0, d1
	jsr assembly.advance
	bne.w bad
	jsr assembly.finishSizing
	bne.w bad
	tst.l assembly.Frame.Used(a5)
	beq.w bad  ; this probe's source controls all emit initialized bytes
	clr.l assembly.Frame.Capacity(a5)
	jsr assembly.emit
	tst.l d0
	beq.w bad
	moveq #0, d4
	bra.w cleanup
bad
	moveq #1, d4
cleanup
	jsr assembly.release
	move.l FacetSaved.Allocate(sp), assembly.Frame.Allocate(a5)
	move.l FacetSaved.Capacity(sp), assembly.Frame.Capacity(a5)
	move.l FacetSaved.Pending(sp), assembly.Frame.PendingSourceSelection(a5)
	move.l FacetSaved.Observer(sp), assembly.Frame.DeclarationObserver(a5)
	clr.w ObserverFailBegin
	move.l d4, d0
	adda.w #FACET_SAVED_BYTES, sp
	movem.l (sp)+, d1-d4/a0-a2/a5-a6
	tst.l d0
	rts
	.bend  ; checkSizingFacet

; Use the real target package to evaluate two successive .byte records.
; The same prefix is published from distinct bases; PC is never restarted.
checkGrowingSizing	.block
	movem.l d1-d5/a0-a3, -(sp)
	moveq #decisions.WHILE_GUARD, d5
	lea GrowingFrame, a0
	movea.l assembly.Frame.Context(a5), a3
	move.l a3, assembly.Frame.Context(a0)
	move.l assembly.Frame.MemberKeys(a5), assembly.Frame.MemberKeys(a0)
	move.w assembly.Frame.AsciiName(a5), assembly.Frame.AsciiName(a0)
	move.w assembly.Frame.PetsciiName(a5), assembly.Frame.PetsciiName(a0)
	move.l #GrowingOutput, assembly.Frame.Output(a0)
	move.l #GrowingDecisions, assembly.Frame.Acquisition(a0)
	move.l #2, assembly.Frame.Capacity(a0)
	clr.l assembly.Frame.Records(a0)
	clr.l assembly.Frame.RecordBytes(a0)
	movea.l package.Context.Package(a3), a1
	move.w package.Header.ByteDirective(a1), d3
	move.w d3, GrowingFirst+sourceAbi.LoopRecord.HeadHigh
	move.w d3, GrowingBoth+sourceAbi.LoopRecord.HeadHigh
	move.w d3, GrowingSecond+sourceAbi.LoopRecord.HeadHigh
	jsr assembly.beginGrowingSizing
	bne.w bad
	move.l #GrowingFirst, assembly.Frame.Records(a0)
	move.l #GROWING_FIRST_BYTES, assembly.Frame.RecordBytes(a0)
	jsr assembly.publish
	bne.w bad
	; The acquired span must be drained before another publish or a guard.
	move.l #GrowingBoth, assembly.Frame.Records(a0)
	move.l #GROWING_BOTH_BYTES, assembly.Frame.RecordBytes(a0)
	jsr assembly.publish
	tst.l d0
	beq.w bad
	move.l #GrowingFirst, assembly.Frame.Records(a0)
	move.l #GROWING_FIRST_BYTES, assembly.Frame.RecordBytes(a0)
	lea GrowingGuard, a1
	lea GrowingGuardEnd, a2
	jsr assembly.testGuardAtFrontier
	tst.l d0
	beq.w bad
	moveq #GROWING_FIRST_BYTES, d0
	moveq #0, d1
	jsr assembly.advance
	bne.w bad
	cmpi.l #session.FRONTIER, d1
	bne.w bad
	jsr assembly.testGuardAtFrontier
	bne.w bad
	tst.l d1
	bne.w bad  ; the previous statement started at zero
	cmpi.l #1, package.Context.Pc(a3)
	bne.w bad  ; the guard must restore emission PC
	moveq #17, d2
	moveq #0, d3
	moveq #2, d4
	jsr assembly.selectGuardAtFrontier
	bne.w bad
	; Empty bodies leave consecutive decisions at the same frontier.
	addq.l #1, d3
	jsr assembly.selectGuardAtFrontier
	bne.w bad
	move.l #GrowingBoth, assembly.Frame.Records(a0)
	move.l #GROWING_BOTH_BYTES, assembly.Frame.RecordBytes(a0)
	jsr assembly.publish
	bne.w bad
	moveq #GROWING_BOTH_BYTES, d0
	moveq #0, d1
	jsr assembly.advance
	bne.w bad
	cmpi.l #session.FRONTIER, d1
	bne.w bad
	jsr assembly.testGuardAtFrontier
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	cmpi.l #2, package.Context.Pc(a3)
	bne.w bad
	moveq #23, d2
	moveq #3, d3
	moveq #4, d4
	jsr assembly.selectGuardAtFrontier
	bne.w bad
	jsr assembly.finishSizing
	bne.w bad
	jsr assembly.emit
	bne.w bad
	cmpi.l #2, assembly.Frame.Used(a0)
	bne.w bad
	cmpi.b #7, GrowingOutput
	bne.w bad
	cmpi.b #9, GrowingOutput+1
	bne.w bad
	jsr assembly.release
	bne.w bad
	; Frozen sizing and emission both visit the final byte frontier.
	jsr assembly.assemble
	bne.w bad
	; Skipping the first statement moves the second statement's start
	; PC to zero. The final decision must fail with its original source.
	move.b #source.FLAG_OMIT, GrowingBoth+source.RecordHeader.Flags
	jsr assembly.assemble
	clr.b GrowingBoth+source.RecordHeader.Flags
	tst.l d0
	beq.w bad
	cmpi.w #assembly.FAILURE_ACQUISITION, assembly.Frame.Failure(a0)
	bne.w bad
	cmpi.w #23, assembly.Frame.Line(a0)
	bne.w bad
	cmpi.l #3, assembly.Frame.DecisionIteration(a0)
	bne.w bad
	cmpi.l #4, assembly.Frame.DecisionOrigin(a0)
	bne.w bad
	; Inject a different preceding statement only after sizing has passed.
	; Strict emission independently checks the original acquisition decision.
	jsr assembly.beginSizing
	bne.w bad
	moveq #GROWING_BOTH_BYTES, d0
	moveq #0, d1
	jsr assembly.advance
	bne.w bad
	jsr assembly.finishSizing
	bne.w bad
	move.b #source.FLAG_OMIT, GrowingBoth+source.RecordHeader.Flags
	jsr assembly.emit
	clr.b GrowingBoth+source.RecordHeader.Flags
	tst.l d0
	beq.w bad
	cmpi.w #assembly.FAILURE_ACQUISITION, assembly.Frame.Failure(a0)
	bne.w bad
	cmpi.w #23, assembly.Frame.Line(a0)
	bne.w bad
	; A shorter frozen stream must detect the unvisited decision as well.
	move.l #GROWING_FIRST_BYTES, assembly.Frame.RecordBytes(a0)
	jsr assembly.assemble
	move.l #GROWING_BOTH_BYTES, assembly.Frame.RecordBytes(a0)
	tst.l d0
	beq.w bad
	cmpi.w #assembly.FAILURE_ACQUISITION, assembly.Frame.Failure(a0)
	bne.w bad
	cmpi.w #23, assembly.Frame.Line(a0)
	bne.w bad
	moveq #0, d4
	bra.w cleanup
bad
	moveq #1, d4
cleanup
	jsr assembly.release
	lea GrowingDecisions, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	move.l d4, d0
	movem.l (sp)+, d1-d5/a0-a3
	tst.l d0
	rts
	.bend  ; checkGrowingSizing

; Validate actual numeric callback facts against the current bounded record.
observeFacts	.block
	movem.l d1-d4/a0-a3, -(sp)
	cmpa.l ObserverFrame, a0
	bne.w bad
	cmpi.l #assembly.DECLARATION_BEGIN_SWEEP, d0
	beq.w begin
	cmpi.l #assembly.DECLARATION_LABEL, d0
	bne.w bad
	cmpi.l #sections.SLOT_COUNT, d3
	bhi.w bad
	movea.l assembly.Frame.Context(a0), a1
	cmp.l package.Context.Count(a1), d1
	bhs.w bad
	movea.l package.Context.Defined(a1), a1
	tst.b 0(a1, d1.l)
	beq.w bad
	move.l assembly.Frame.RecordBytes(a0), d4
	sub.l d2, d4
	bcs.w bad
	cmpi.l #source.RECORD_HEADER_BYTES+5, d4
	blo.w bad
	movea.l assembly.Frame.Records(a0), a1
	adda.l d2, a1
	moveq #0, d0
	move.b source.RecordHeader.Length(a1), d0
	addq.l #1, d0
	cmp.l d4, d0
	bhi.w bad
	cmpi.l #source.RECORD_HEADER_BYTES+5, d0
	blo.w bad
	movea.l a1, a0
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a0)
	beq.w ordinary
	cmpi.b #source.LAYOUT_LABELED_OUTPUT, source.LayoutRecord.Opcode(a0)
	bne.w bad
	adda.l d0, a1
	jsr payloads.outputLabel
	bne.w bad
	bra.w name
ordinary
	adda.w #source.RECORD_HEADER_BYTES, a0
name
	cmpi.b #1, source.NameToken.Kind(a0)
	bhi.w bad
	cmp.w source.NameToken.Id(a0), d1
	bne.w bad
	cmpi.b #source.TOKEN_LABEL_DECLARATION, source.NAME_TOKEN_BYTES(a0)
	bne.w bad
	move.l d1, ObserverLastId
	move.l d2, ObserverLastSite
	move.l d3, ObserverLastSection
	addq.l #1, ObserverLabels
	moveq #0, d0
	bra.w done
begin
	move.l d1, d4
	or.l d2, d4
	or.l d3, d4
	bne.w bad
	addq.l #1, ObserverBegins
	clr.l ObserverLabels
	move.l #-1, ObserverLastId
	move.l #-1, ObserverLastSite
	clr.l ObserverLastSection
	tst.w ObserverFailBegin
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a3
	tst.l d0
	rts
	.bend  ; observeFacts
	.endsection
	.section data, kind=data
EligibilityRecords
EligibilityLogical
	.byte source.LOGICAL_SECTION_BYTES-1, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_LOGICAL_SECTION, 1, 1
	.word 0
	.byte source.LAYOUT_UNMAPPED_DESTINATION
	.long 1
	.byte 4, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_SECTION_END
	.byte source.CONCRETE_SECTION_BYTES-1, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_CONCRETE_SECTION, 1, 0
	.word 0
	.long 1
	.byte 4, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_SECTION_END
EligibilityOutput
	.byte 10, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_HUNK_OUTPUT, 1
	.word 0
	.byte 2, 1, "x"
EligibilityEnd
SameSlotRecords
	.byte source.LOGICAL_SECTION_BYTES-1, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_LOGICAL_SECTION, 1, 0
	.word 0
	.byte 0
	.long 1
	.byte 4, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_SECTION_END
SameSlotConcrete
	.byte source.CONCRETE_SECTION_BYTES-1, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_CONCRETE_SECTION, 1, 0
	.word 0
	.long 1
	.byte 4, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_SECTION_END
SameSlotEnd
OmittedGeometry
	.byte 4, source.FLAG_LAYOUT|source.FLAG_OMIT
	.word 0
	.byte source.LAYOUT_REGION
	.byte source.CONCRETE_SECTION_BYTES-1, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_CONCRETE_SECTION, 1, 0
	.word 0
	.long 1
	.byte 4, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_SECTION_END
	.byte 10, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_HUNK_OUTPUT, 1
	.word 0
	.byte 2, 1, "x"
OmittedEnd
MapFixture
	.byte 7, source.FLAG_LAYOUT
	.word 0
	.byte source.LAYOUT_MAP_OUTPUT, source.MAP_SYMBOLS_NONE, 1, "x"
MapFixtureEnd
	.macro growingByte value
	.byte 13, 0
	.word 0
	.byte sourceAbi.PRVM_TOKEN_KIND_DOT, 0, 0, 0, 0
	.byte sourceAbi.PRVM_TOKEN_KIND_COMPILED_EXPRESSION, 3
	.byte expressionVm.COMPACT_I8, .value, expressionVm.EXPRVM_OPCODE_END
	.endmacro
GrowingFirst
	.growingByte 7
GrowingFirstEnd
GROWING_FIRST_BYTES = GrowingFirstEnd-GrowingFirst
GrowingBoth
	.growingByte 7
GrowingSecond
	.growingByte 9
GrowingBothEnd
GROWING_BOTH_BYTES = GrowingBothEnd-GrowingBoth
GrowingGuard
	.byte sourceAbi.PRVM_TOKEN_KIND_COMPILED_EXPRESSION, 2
	.byte expressionVm.EXPRVM_OPCODE_PUSH_CURRENT_ADDR, expressionVm.EXPRVM_OPCODE_END
GrowingGuardEnd
	.endsection
	.section bss, kind=bss
MapCursor	.res byte, outputPlan.CURSOR_BYTES
ObserverFrame	.res long, 1
ObserverBegins	.res long, 1
ObserverLabels	.res long, 1
ObserverLastId	.res long, 1
ObserverLastSite	.res long, 1
ObserverLastSection	.res long, 1
ObserverFailBegin	.res word, 1
EligibilityState	.res byte, sections.SCRATCH_BYTES
GuardContext	.res byte, package.CONTEXT_BYTES
GrowingFrame	.res byte, assembly.FRAME_BYTES
GrowingDecisions	.res byte, memory.Block.Used+4
GrowingOutput	.res byte, 2
	.endsection
	.endmodule
