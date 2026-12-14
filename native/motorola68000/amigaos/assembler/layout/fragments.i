; Optional artifact consumers observe semantic reservations/alignment. The shared
; assembler still owns validation, sizing and original section progression.

; D0=validated BSS extent,A2=Context. D0/CCR=status; others preserved.
; Observe only selected final-pass extents, before changing their original PC.
reserveSectionBytes	.block
	movem.l d1-d3/a0-a1, -(sp)
	move.l d0, d3
	cmpi.w #2, pkg.Context.Pass(a2)
	bne.w reserve
	tst.w SectionState+sections.State.HunkSelected
	beq.w reserve
	movea.l Session+session.State.Frame, a0
	movea.l Frame.CaptureReserved(a0), a1
	cmpa.w #0, a1
	beq.w reserve
	move.l pkg.Context.Pc(a2), d1
	move.l Frame.Used(a0), d2
	jsr (a1)
	bne.w done
reserve
	move.l d3, d0
	lea SectionState, a0
	movea.l a2, a1
	jsr sections.reserve
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; reserveSectionBytes

; A0/A1=bounded scalar,A2=Context. Advance A0, D1=unsigned value.
; D0/CCR=status. Clobbers D2/D4. Growing sections need stable geometry.
alignmentScalar	.block
	; Captured constraints must stay valid if the whole fragment moves.
	btst #pkg.POSITION_OBSERVATION_POLICY_BIT, pkg.Context.ExpressionPolicy+1(a2)
	bne.w stable
	cmpi.w #session.GROWING_SECTION, Session+session.State.Growing
	bne.w ordinary
stable
	move.l a0, -(sp)
	jsr hunkrefs.geometryExpression
	movea.l (sp)+, a0
	bne.w bad
	jsr expr.evaluateWithObservations
	bne.w bad
	tst.l d4
	bne.w bad
	bra.w check
ordinary
	bsr.w layoutScalar
	bne.w bad
check
	tst.l d2
	bne.w bad
	tst.l pkg.Context.High(a2)
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; alignmentScalar

; A0/A1=fill and optional offset,A2=Context,D6=boundary mask,D7=qualifier.
; D0/CCR=status. Statement owns D1-D7/A0-A6. Explicit bytes include tail padding.
filledAlignment	.block
	cmpi.w #sections.KIND_BSS, SectionState+sections.State.ActiveKind
	beq.w bad
	tst.w pkg.Context.Relocatable(a2)
	beq.w fill
	tst.w SectionState+sections.State.HunkSelected
	beq.w fill
	cmpi.w #source.FILL_LITERAL_QUALIFIER, d7
	bne.w bad
fill
	bsr.w operand
	bne.w bad
	cmpi.l #255, d1
	bhi.w bad
	move.l d1, d5
	moveq #0, d1
	cmpa.l a1, a0
	beq.w pad
	bsr.w operand
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	cmp.l d6, d1
	bhi.w bad
pad
	move.l d1, d4
	ori.w #moduleImage.FILL_PRESENT, d5
	move.l d6, d1
	addq.l #1, d1
	moveq #0, d0
	bra.w emitAlignment
operand
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #dataabi.PRVM_TOKEN_KIND_COMMA, (a0)+
	beq.w alignmentScalar
bad
	moveq #1, d0
	rts
	.bend  ; filledAlignment

; D0=count,D5.B=fill,A2=Context. D0/CCR=status. Clobbers D1/D6/A0.
emitPaddingBytes	.block
	tst.l d0
	beq.w good
	suba.l a0, a0
	tst.b d5
	beq.w emitBytes
	cmpi.w #1, pkg.Context.Pass(a2)
	beq.w emitBytes
	move.l d0, d6
	; Bound temporary storage even for large page boundaries.
	suba.w #64, sp
	movea.l sp, a0
	moveq #63, d1
initialize
	move.b d5, (a0)+
	dbra d1, initialize
next
	movea.l sp, a0
	moveq #64, d0
	cmp.l d0, d6
	bhs.w emit
	move.l d6, d0
emit
	sub.l d0, d6
	bsr.w emitBytes
	bne.w restore
	tst.l d6
	bne.w next
restore
	adda.w #64, sp
	rts
good
	moveq #0, d0
	rts
	.bend  ; emitPaddingBytes

; D0=list reservation,D1=boundary,D4=offset,D5.W=tagged fill,A2=Context.
; D0/CCR=status; others preserved. Recompute at the current section PC.
; Alignment consumers receive the constraint even when the original PC already
; satisfies it. Its original padding advances assembly but is not payload/extent
; reported a second time to that consumer. Normal output remains unchanged.
emitAlignment	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d0, d7
	move.l d1, d6
	move.l d1, d2
	move.l pkg.Context.Pc(a2), d1
	moveq #0, d3
	jsr moduleGeometry.place
	bne.w done
	sub.l pkg.Context.Pc(a2), d1
	tst.l d7
	beq.w capture
	moveq #listing.RESERVE, d0
	bsr.w listNumeric
	bne.w done
capture
	move.l d1, d7
	movea.l Session+session.State.Frame, a5
	movea.l Frame.Emitted(a5), a3
	movea.l Frame.CaptureReserved(a5), a4
	movea.l Frame.Aligned(a5), a1
	cmpa.w #0, a1
	beq.w padding
	cmpi.w #2, pkg.Context.Pass(a2)
	bne.w suppress
	tst.w SectionState+sections.State.HunkSelected
	beq.w suppress
	movea.l a5, a0
	move.l pkg.Context.Pc(a2), d1
	move.l d6, d2
	move.l d7, d3
	jsr (a1)
	bne.w done
suppress
	clr.l Frame.Emitted(a5)
	clr.l Frame.CaptureReserved(a5)
padding
	move.l d7, d0
	tst.w d5
	beq.w gap
	bsr.w emitPaddingBytes
	bra.w restore
gap
	lea SectionState, a0
	cmpi.w #sections.KIND_BSS, sections.State.ActiveKind(a0)
	bne.w initialized
	movea.l a2, a1
	jsr sections.reserve
	bra.w restore
initialized
	bsr.w emitGap
restore
	move.l a3, Frame.Emitted(a5)
	move.l a4, Frame.CaptureReserved(a5)
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; emitAlignment

; A0=one bounded compiled occurrence,D0=bytes,A2=Context.
; D0/CCR=status; other registers preserved. The original owner-run section
; boundary remains outside omission; only live owners execute inner changes.
emitCompiledObject	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.l #OBJECT_CONTROL_BYTES, sp
	jsr moduleRecords.objectView
	bne.w bad
	move.l d1, d7
	movea.l a2, a6
	movea.l Session+session.State.Frame, a5
	movea.l a5, a0
	movea.l Frame.Registry(a0), a0
	jsr moduleRegistry.directory
	bne.w bad
	tst.l moduleImage.Header.Reset(a1)
	beq.w resetReady
	movea.l pkg.Context.Package(a6), a2
	jsr state.reset
	bne.w bad
resetReady
	; Append declarations where their owning module occurs, before any of its
	; fragments emit. The prepared lexical IDs remain local to that object.
	movea.l Frame.LinkLibraries(a5), a3
	clr.l ObjectState+ObjectLink.LibraryBase
	movea.l a1, a4
	movea.l a1, a0
	jsr moduleImage.libraryView
	bne.w bad
	tst.l d2
	beq.w declarationsReady
	cmpa.w #0, a3
	beq.w bad
	move.l linklib.State.Count(a3), ObjectState+ObjectLink.LibraryBase
	movea.l a1, a0
	move.l d2, d0
	jsr linklib.append
	bne.w bad
declarationsReady
	movea.l a4, a1
	move.l moduleImage.Header.BlockCount(a1), d6
	movea.l a1, a4
	adda.l moduleImage.Header.Blocks(a1), a4
	moveq #-1, d5
	moveq #-1, d4
next
	tst.l d6
	beq.w close
	move.l moduleImage.Block.Owner(a4), d3
	cmp.l d5, d3
	bne.w section
	; Within an omitted whole owner, the old wrapper omitted section changes.
	movea.l Frame.Registry(a5), a0
	move.l d7, d1
	move.l moduleImage.Block.Id(a4), d2
	jsr moduleRegistry.locate
	bne.w bad
	tst.l moduleRegistry.Placement.Live(a3)
	beq.w advance
section
	movea.l Frame.Registry(a5), a0
	move.l d7, d1
	move.l moduleImage.Block.Id(a4), d2
	jsr moduleRegistry.section
	bne.w bad
	cmp.l d4, d1
	beq.w selected
	bsr.w closeObjectSection
	bne.w bad
	move.l d1, d4
	movea.l sp, a2
	move.b #source.CONCRETE_SECTION_BYTES-1, source.RecordHeader.Length(a2)
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a2)
	move.b #sections.CONTROL_SECTION, source.LayoutRecord.Opcode(a2)
	move.b d2, source.ConcreteSection.Kind(a2)
	move.b d1, source.ConcreteSection.Slot(a2)
	clr.w source.ConcreteSection.Owner(a2)  ; runtime scratch, never classified
	move.l d3, source.ConcreteSection.Alignment(a2)
	lea SectionState, a0
	movea.l a6, a1
	jsr sections.control
	bne.w bad
selected
	move.l moduleImage.Block.Owner(a4), d5
	movea.l Frame.Registry(a5), a0
	move.l d7, d1
	move.l moduleImage.Block.Id(a4), d2
	jsr moduleRegistry.locate
	bne.w bad
	tst.l moduleRegistry.Placement.Live(a3)
	beq.w advance
	tst.w SectionState+sections.State.HunkSelected
	bne.w retained
	tst.w SectionState+sections.State.FlatRequested
	beq.w advance
retained
	; D4/D5 retain section and owner across this boundary.
	movem.l d4-d5, -(sp)
	move.l moduleImage.Block.Alignment(a4), d1
	move.l moduleImage.Block.AlignmentOffset(a4), d4
	move.w moduleImage.Block.Fill(a4), d5
	movea.l a6, a2
	moveq #0, d0
	bsr.w emitAlignment
	movem.l (sp)+, d4-d5
	bne.w bad
	movea.l a5, a0
	move.l d7, d1
	move.l moduleImage.Block.Id(a4), d2
	moveq #OBJECT_PLACE, d0
	cmpi.w #2, pkg.Context.Pass(a6)
	bne.w execute
	moveq #OBJECT_EMIT, d0
execute
	bsr.w objectFragment
	bne.w bad
	movea.l a6, a2
	cmpi.w #sections.KIND_BSS, SectionState+sections.State.ActiveKind
	beq.w bss
	move.l d2, d0
	movea.l a1, a0
	bsr.w emitBytes
	bne.w bad
	bra.w advance
bss
	move.l d3, d0
	bsr.w reserveSectionBytes
	bne.w bad
advance
	move.l moduleImage.Block.Owner(a4), d5
	adda.w #moduleImage.BLOCK_BYTES, a4
	subq.l #1, d6
	bra.w next
close
	bsr.w closeObjectSection
	bra.w done
bad
	moveq #1, d0
done
	adda.l #OBJECT_CONTROL_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; emitCompiledObject

; A5=object facet,A6=Context,D4=current slot or -1. Others kept.
closeObjectSection	.block
	movem.l a0-a2, -(sp)
	cmpi.l #-1, d4
	beq.w good
	lea 16(sp), a2
	move.b #source.LayoutRecord.Opcode, source.RecordHeader.Length(a2)
	move.b #sections.CONTROL_END_SECTION, source.LayoutRecord.Opcode(a2)
	lea SectionState, a0
	movea.l a6, a1
	jsr sections.control
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; closeObjectSection
