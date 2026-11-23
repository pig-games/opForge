; Map rows over completed runtime geometry and a separately owned exact-name bank.
; @opforge-owner: opforge.assembler.output.map_geometry
.module opforge.assembler.output.map_geometry
.cpu 68020
.use opforge.assembler.output.map_text as text
.use opforge.assembler.prepare.geometry_names as names
.use opforge.assembler.layout.sections as sections
.use opforge.assembler.source.records as source
.use opforge.assembler.layout.hunk_placement as placement
.pub
Frame	.struct
Names	.long ?
Sections	.long ?
RegionCount	.long ?
SectionCount	.long ?
Regions	.res source.REGION_CAPACITY
Slots	.res sections.SLOT_COUNT
Valid	.long ?
.endstruct
FRAME_BYTES = Frame.Valid+4
MAGIC = $4d474531
.section code, kind=code
; A0=Frame,A1=completed merged section state,A2=owned names.Snapshot.
; Bind fixed geometry borrows through formatter END; no leases or allocation.
; Counts include every declared row, including empty/unmapped logical sections.
; D0/CCR=status (0 valid,2 invalid); other registers preserved.
begin	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a6
	clr.l Frame.Valid(a5)
	clr.l Frame.RegionCount(a5)
	clr.l Frame.SectionCount(a5)
	cmpi.w #sections.SLOT_COUNT, names.Snapshot.SlotCount(a2)
	bhi.w bad
	cmpi.w #source.REGION_CAPACITY, names.Snapshot.RegionCount(a2)
	bhi.w bad
	tst.w sections.State.Active(a6)
	bne.w bad
	tst.w sections.State.PendingSourceSelection(a6)
	bne.w bad
	move.l a2, Frame.Names(a5)
	move.l a6, Frame.Sections(a5)
	moveq #0, d7
	lea placement.REGIONS(a6), a3
region
	tst.l placement.RegionSlot.Seen(a3)
	beq.w nextRegion
	cmp.w names.Snapshot.RegionCount(a2), d7
	bhs.w bad
	move.l Frame.RegionCount(a5), d0
	move.b d7, Frame.Regions(a5, d0.l)
	addq.l #1, Frame.RegionCount(a5)
nextRegion
	adda.w #placement.REGION_BYTES, a3
	addq.l #1, d7
	cmpi.w #source.REGION_CAPACITY, d7
	blo.w region
	moveq #0, d7
	lea sections.SLOTS(a6), a3
slot
	tst.w sections.SectionSlot.Seen(a3)
	beq.w nextSlot
	cmp.w names.Snapshot.SlotCount(a2), d7
	bhs.w bad
	cmpi.w #1, sections.SectionSlot.Kind(a3)
	blo.w bad
	cmpi.w #3, sections.SectionSlot.Kind(a3)
	bhi.w bad
	move.l Frame.SectionCount(a5), d0
	move.b d7, Frame.Slots(a5, d0.l)
	addq.l #1, Frame.SectionCount(a5)
nextSlot
	adda.w #sections.SLOT_BYTES, a3
	addq.l #1, d7
	cmpi.w #sections.SLOT_COUNT, d7
	blo.w slot
	move.l #MAGIC, Frame.Valid(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #text.INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
.bend  ; begin

; map_text read callback. A0=Frame,D0=REGION/SECTION,D1=ordinal,
; A1=map_text.Row,A2=name destination,D2=name capacity. Copies exact bytes.
; Region ordinals refer to this same immutable Frame. Symbols are not supplied.
; D0/CCR=status (0 row,2 invalid); other registers preserved.
read	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	movea.l a2, a3
	move.l d0, d5
	move.l d1, d4
	move.l d2, d7
	cmpi.l #MAGIC, Frame.Valid(a5)
	bne.w bad
	cmpi.l #text.SECTION, d5
	bhi.w bad
	move.l d5, d0
	lsl.l #2, d0
	cmp.l Frame.RegionCount(a5, d0.l), d4
	bhs.w bad
	movea.l Frame.Sections(a5), a6
	moveq #text.ROW_BYTES/4-1, d0
	movea.l a4, a0
clearRow
	clr.l (a0)+
	dbra d0, clearRow
	moveq #0, d6
	tst.l d5
	bne.w section
	move.b Frame.Regions(a5, d4.l), d6
	move.l d6, d0
	mulu.w #placement.REGION_BYTES, d0
	lea placement.REGIONS(a6), a2
	adda.l d0, a2
	move.l placement.RegionSlot.Base(a2), text.Row.Value(a4)
	move.l placement.RegionSlot.End(a2), text.Row.End(a4)
	move.l placement.RegionSlot.Align(a2), text.Row.Align(a4)
	; Inclusive capacity can be exactly 2^32; Cursor itself remains u32.
	moveq #0, d3
	move.l placement.RegionSlot.End(a2), d1
	sub.l placement.RegionSlot.Base(a2), d1
	bcs.w bad
	addq.l #1, d1
	bcc.w capacityReady
	moveq #1, d3
capacityReady
	move.l placement.RegionSlot.Cursor(a2), d2
	sub.l placement.RegionSlot.Base(a2), d2
	bcc.w usageReady
	moveq #0, d2
usageReady
	tst.l d3
	bne.w usageClamped
	cmp.l d1, d2
	bls.w usageClamped
	move.l d1, d2
usageClamped
	move.l d2, text.Row.UsedLow(a4)
	sub.l d2, d1
	bcc.w freeReady
	subq.l #1, d3
freeReady
	move.l d1, text.Row.FreeLow(a4)
	move.l d3, text.Row.FreeHigh(a4)
	bra.w copyName
section
	move.b Frame.Slots(a5, d4.l), d6
	move.l d6, d0
	mulu.w #sections.SLOT_BYTES, d0
	lea sections.SLOTS(a6, d0.l), a2
	; mapping.merge owns the final target extent; source extents remain separate.
	move.l sections.SectionSlot.Size(a2), text.Row.Size(a4)
	moveq #0, d0
	move.w sections.SectionSlot.Kind(a2), d0
	move.l d0, text.Row.Kind(a4)
	move.l #text.NO_REGION, text.Row.Region(a4)
	move.l d6, d0
	movea.l a6, a0
	jsr placement.readPlace
	cmpi.l #placement.PLACE_INVALID, d0
	beq.w bad
	cmpi.l #placement.PLACE_ABSENT, d0
	beq.w copyName
	move.l d1, d2
	move.l #1, text.Row.BaseSet(a4)
	move.l sections.SectionSlot.Origin(a2), text.Row.Value(a4)
	; A logical source inherits Origin for execution but has no placement of
	; its own. The placement owner supplies exact numeric membership once.
	moveq #0, d0
findRegion
	cmp.l Frame.RegionCount(a5), d0
	bhs.w bad
	moveq #0, d1
	move.b Frame.Regions(a5, d0.l), d1
	cmp.w d1, d2
	beq.w regionOrdinal
	addq.l #1, d0
	bra.w findRegion
regionOrdinal
	move.l d0, text.Row.Region(a4)
copyName
	move.l d6, d0
	mulu.w #names.ROW_BYTES, d0
	tst.l d5
	bne.w nameSlot
	addi.l #names.REGION_ROWS, d0
nameSlot
	movea.l Frame.Names(a5), a0
	lea names.Snapshot.Rows(a0, d0.l), a1
	lea names.Snapshot.Bank(a0), a0
	movea.l a3, a2
	move.l d7, d0
	jsr names.copy
	bne.w bad
	move.l d1, text.Row.NameBytes(a4)
	moveq #0, d0
	bra.w done
bad
	moveq #text.INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
.bend  ; read
.endsection
.endmodule
