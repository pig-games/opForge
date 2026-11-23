; Bounded numeric placement, independent of Hunk serialization order.
; @opforge-owner: opforge.assembler.layout.hunk_placement
	.module opforge.assembler.layout.hunk_placement
	.cpu 68020
	.include "../../debug/telemetry_macros.i"
	.use opforge.assembler.layout.sections as sections
	.use opforge.assembler.source.records as source
	.use opforge.packages.format as pkg
	.pub
RegionSlot	.struct
Seen	.long ?
Base	.long ?
End	.long ?
Align	.long ?
Cursor	.long ?
	.endstruct
REGION_BYTES = RegionSlot.Cursor+4
PlaceEntry	.struct
Section	.word ?
Region	.word ?
Align	.long ?
	.endstruct
PLACE_BYTES = PlaceEntry.Align+4
REGIONS = sections.PLACEMENT_SCRATCH
PLACES = REGIONS+source.REGION_CAPACITY*REGION_BYTES
BASES = PLACES+source.PLACEMENT_CAPACITY*PLACE_BYTES
PLACE_PRESENT = 0
PLACE_ABSENT = 1
PLACE_INVALID = 2
; Per-record staging keeps a failed pack from publishing a partial group.
Group	.struct
Count	.long ?
Mask	.long ?
Entries	.res source.PLACEMENT_CAPACITY*PLACE_BYTES
Hint	.long ?
	.endstruct
GROUP_BYTES = Group.Hint+4
	.section code, kind=code
	.pub
; A0=records,D0=bytes,A1=section state.
; D0/CCR=status; all other registers preserved. Metadata is retained in state.
scan	.block
	move.l a2, -(sp)
	suba.l a2, a2
	bsr.w scanWithHint
	movea.l (sp)+, a2
	tst.l d0
	rts
	.bend  ; scan

; Same ABI as scan, with an optional borrowed exact PlaceRecord in A2.
; The hint is visited after the real records without entering their stream.
scanWithHint	.block
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_STATE
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #GROUP_BYTES, sp
	movea.l sp, a3
	move.l a2, Group.Hint(a3)
	movea.l a1, a6
	move.l a0, d7
	add.l d0, d7
	bcs.w bad
	clr.w sections.State.PlaceCount(a6)
	clr.w sections.State.PlaceReady(a6)
	lea REGIONS(a6), a5
	move.w #sections.PLACEMENT_BYTES/2-1, d0
clear
	clr.w (a5)+
	dbra d0, clear
	moveq #0, d5
record
	cmp.l a0, d7
	beq.w finish
	blo.w bad
	moveq #0, d4
	move.b (a0), d4
	addq.w #1, d4
	cmpi.w #4, d4
	blo.w bad
	move.l d7, d0
	sub.l a0, d0
	cmp.l d0, d4
	bhi.w bad
	btst #source.FLAG_OMIT_BIT, source.RecordHeader.Flags(a0)
	bne.w next
	btst #4, 1(a0)
	beq.w next
	cmpi.w #5, d4
	blo.w bad
	moveq #0, d0
	move.b 4(a0), d0
	cmpi.w #sections.CONTROL_REGION, d0
	beq.w region
	cmpi.w #sections.CONTROL_PACK, d0
	beq.w pack
	cmpi.w #sections.CONTROL_PLACE, d0
	bne.w next
place
	cmpi.w #source.PLACE_RECORD_BYTES, d4
	bne.w bad
	clr.l Group.Count(a3)
	move.l d5, Group.Mask(a3)
	moveq #0, d2
	move.b source.PlaceRecord.Section(a0), d2
	moveq #0, d3
	move.b source.PlaceRecord.Region(a0), d3
	move.l source.PlaceRecord.Alignment(a0), d0
	bsr.w stagePlace
	bne.w bad
	bra.w publishGroup
pack
	cmpi.w #source.PACK_PREFIX_BYTES+1, d4
	blo.w bad
	moveq #0, d1
	move.b source.PackRecord.Count(a0), d1
	beq.w bad
	cmpi.w #source.PLACEMENT_CAPACITY, d1
	bhi.w bad
	move.l d1, d0
	addq.l #source.PACK_PREFIX_BYTES, d0
	cmp.l d4, d0
	bne.w bad
	add.w sections.State.PlaceCount(a6), d1
	cmpi.w #source.PLACEMENT_CAPACITY, d1
	bhi.w bad
	clr.l Group.Count(a3)
	move.l d5, Group.Mask(a3)
	moveq #0, d3
	move.b source.PackRecord.Region(a0), d3
	lea source.PackRecord.Sections(a0), a2
	movea.l a0, a4
	adda.l d4, a4
packSection
	moveq #0, d2
	move.b (a2)+, d2
	moveq #1, d0
	bsr.w stagePlace
	bne.w bad
	cmpa.l a4, a2
	blo.w packSection
publishGroup
	moveq #0, d1
	move.w sections.State.PlaceCount(a6), d1
	mulu.w #PLACE_BYTES, d1
	lea PLACES(a6), a5
	adda.l d1, a5
	lea Group.Entries(a3), a2
	move.l Group.Count(a3), d0
	lsl.l #2, d0  ; PLACE_BYTES/2 words per entry
	subq.w #1, d0
copyGroup
	move.w (a2)+, (a5)+
	dbra d0, copyGroup
	move.l Group.Count(a3), d0
	add.w d0, sections.State.PlaceCount(a6)
	move.l Group.Mask(a3), d5
	bra.w next
region
	cmpi.w #18, d4
	bne.w bad
	moveq #0, d0
	move.b 13(a0), d0
	cmpi.w #source.REGION_CAPACITY, d0
	bhs.w bad
	bsr.w regionAddress
	tst.l RegionSlot.Seen(a5)
	bne.w bad
	move.l 5(a0), d2
	move.l 9(a0), d3
	cmp.l d2, d3
	blo.w bad
	move.l 14(a0), d0
	bsr.w alignment
	bne.w bad
	move.l d0, RegionSlot.Align(a5)
	move.l d2, RegionSlot.Base(a5)
	move.l d3, RegionSlot.End(a5)
	move.l #1, RegionSlot.Seen(a5)
	lea REGIONS(a6), a4
	moveq #source.REGION_CAPACITY-1, d1
regionOverlap
	cmpa.l a4, a5
	beq.w nextRegion
	tst.l RegionSlot.Seen(a4)
	beq.w nextRegion
	cmp.l RegionSlot.End(a4), d2
	bhi.w nextRegion
	cmp.l RegionSlot.Base(a4), d3
	bhs.w bad
nextRegion
	adda.w #REGION_BYTES, a4
	dbra d1, regionOverlap
next
	adda.l d4, a0
	bra.w record
finish
	move.l Group.Hint(a3), d0
	beq.w checkGeometry
	clr.l Group.Hint(a3)
	movea.l d0, a0
	bsr.w hintHeader
	bne.w bad
	move.l a0, d7
	addi.l #source.PLACE_RECORD_BYTES, d7
	bcs.w bad
	moveq #source.PLACE_RECORD_BYTES, d4
	bra.w place
checkGeometry
	; Validate supplied geometry here; requested artifacts own coverage.
	lea PLACES(a6), a4
	move.w sections.State.PlaceCount(a6), d4
	beq.w good
checkRegion
	moveq #0, d0
	move.w PlaceEntry.Region(a4), d0
	bsr.w regionAddress
	tst.l RegionSlot.Seen(a5)
	beq.w bad
	adda.w #PLACE_BYTES, a4
	subq.w #1, d4
	bne.w checkRegion
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #GROUP_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	.TELEMETRY_SERVICE_LEAVE
	tst.l d0
	rts
	.bend  ; scanWithHint

; A0=successfully scanned section state,A1=borrowed exact PlaceRecord.
; D0/CCR=status; other registers preserved. Require the same single concrete
; placement in growing and frozen scans before trusting the hint's geometry.
validateHint	.block
	movem.l d2/a0/a5-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a0
	bsr.w hintHeader
	bne.w bad
	cmpi.w #sections.SECTION_MODE, sections.State.Mode(a6)
	bne.w bad
	cmpi.w #1, sections.State.PlaceCount(a6)
	bne.w bad
	tst.w sections.State.OutputSeen(a6)
	bne.w bad
	tst.w sections.State.MapCount(a6)
	bne.w bad
	tst.l sections.State.SameSlotLogicalMask(a6)
	bne.w bad
	tst.l sections.State.UnmappedLogicalMask(a6)
	bne.w bad
	moveq #0, d0
	move.b source.PlaceRecord.Section(a1), d0
	cmpi.w #sections.SLOT_COUNT, d0
	bhs.w bad
	cmp.w PLACES+PlaceEntry.Section(a6), d0
	bne.w bad
	moveq #1, d2
	lsl.l d0, d2
	cmp.l sections.State.ConcreteDeclaredMask(a6), d2
	bne.w bad
	bsr.w sectionAddress
	tst.w sections.SectionSlot.Seen(a5)
	beq.w bad
	cmpi.w #sections.KIND_BSS, sections.SectionSlot.Kind(a5)
	beq.w bad
	tst.w sections.SectionSlot.Target(a5)
	bne.w bad
	moveq #0, d0
	move.b source.PlaceRecord.Region(a1), d0
	cmpi.w #source.REGION_CAPACITY, d0
	bhs.w bad
	cmp.w PLACES+PlaceEntry.Region(a6), d0
	bne.w bad
	bsr.w regionAddress
	tst.l RegionSlot.Seen(a5)
	beq.w bad
	move.l source.PlaceRecord.Alignment(a1), d0
	cmp.l PLACES+PlaceEntry.Align(a6), d0
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/a0/a5-a6
	tst.l d0
	rts
	.bend  ; validateHint

; A0=completed section state,D0=slot. D0/CCR=PLACE_PRESENT/ABSENT/INVALID.
; Other registers preserved. Validate the bounded numeric directory before
; returning membership; no artifact policy or borrowed pointers escape.
hasPlace	.block
	move.l d1, -(sp)
	bsr.w readPlace
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; hasPlace

; A0=scanned section state,D0=slot. Test declared membership while layout
; can still change placement bases. Return the same status as hasPlace.
hasPlacementRule	.block
	move.l d1, -(sp)
	bsr.w scanPlace
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; hasPlacementRule

; A0=completed section state,D0=slot. D0/CCR=PLACE_PRESENT/ABSENT/INVALID;
; D1=region slot when PRESENT, otherwise -1. Other registers preserved.
; Validate the complete bounded directory; callers translate region identities.
readPlace	.block
	tst.w sections.State.PlaceCount(a0)
	beq.w ready
	tst.w sections.State.PlaceReady(a0)
	bne.w ready
	moveq #-1, d1
	moveq #PLACE_INVALID, d0
	rts
ready
	bra.w scanPlace
	.bend  ; readPlace
	.priv
scanPlace	.block
	movem.l d2-d4/a1, -(sp)
	cmpi.l #sections.SLOT_COUNT, d0
	bhs.w invalid
	move.l d0, d3
	moveq #-1, d4
	moveq #0, d1
	move.w sections.State.PlaceCount(a0), d1
	cmpi.w #source.PLACEMENT_CAPACITY, d1
	bhi.w invalid
	moveq #PLACE_ABSENT, d2
	tst.w d1
	beq.w complete
	lea PLACES(a0), a1
next
	tst.w d1
	beq.w complete
	cmpi.w #sections.SLOT_COUNT, PlaceEntry.Section(a1)
	bhs.w invalid
	cmpi.w #source.REGION_CAPACITY, PlaceEntry.Region(a1)
	bhs.w invalid
	cmp.w PlaceEntry.Section(a1), d3
	bne.w advance
	moveq #PLACE_PRESENT, d2
	moveq #0, d4
	move.w PlaceEntry.Region(a1), d4
advance
	adda.w #PLACE_BYTES, a1
	subq.w #1, d1
	bra.w next
complete
	move.l d2, d0
	move.l d4, d1
	bra.w done
invalid
	moveq #-1, d1
	moveq #PLACE_INVALID, d0
done
	movem.l (sp)+, d2-d4/a1
	tst.l d0
	rts
	.bend  ; scanPlace
	.pub

; A0=state,A1=Context,D0=inclusive address limit.
; D0/CCR=status,D1=origins changed (boolean).
; Uses current sizing extents plus mapped extents. Others preserved; publishes bases.
freeze	.block
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_STATE
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d0, d1
	moveq #0, d7
	lea REGIONS(a6), a5
	moveq #source.REGION_CAPACITY-1, d4
resetRegions
	move.l RegionSlot.Base(a5), RegionSlot.Cursor(a5)
	adda.w #REGION_BYTES, a5
	dbra d4, resetRegions
	lea PLACES(a6), a4
	move.w sections.State.PlaceCount(a6), d4
	beq.w publish
placement
	moveq #0, d0
	move.w PlaceEntry.Region(a4), d0
	bsr.w regionAddress
	movea.l a5, a3
	moveq #0, d0
	move.w PlaceEntry.Section(a4), d0
	bsr.w sectionAddress
	movea.l a5, a2
	move.l RegionSlot.Align(a3), d2
	cmp.l sections.SectionSlot.Align(a2), d2
	bhs.w sectionAligned
	move.l sections.SectionSlot.Align(a2), d2
sectionAligned
	cmp.l PlaceEntry.Align(a4), d2
	bhs.w placeAligned
	move.l PlaceEntry.Align(a4), d2
placeAligned
	subq.l #1, d2
	move.l RegionSlot.Cursor(a3), d3
	add.l d2, d3
	bcs.w bad
	not.l d2
	and.l d2, d3
	cmp.l d1, d3
	bhi.w bad
	cmp.l sections.SectionSlot.Origin(a2), d3
	beq.w sameOrigin
	moveq #1, d7
sameOrigin
	move.l d3, sections.SectionSlot.Origin(a2)
	move.l sections.SectionSlot.Allocation(a2), d2
	moveq #0, d6
	move.w PlaceEntry.Section(a4), d6
	addq.w #1, d6
	lea sections.SLOTS(a6), a5
	moveq #sections.SLOT_COUNT-1, d5
mappedSizes
	cmp.w sections.SectionSlot.Target(a5), d6
	bne.w nextMapped
	add.l sections.SectionSlot.Allocation(a5), d2
	bcs.w bad
nextMapped
	adda.w #sections.SLOT_BYTES, a5
	dbra d5, mappedSizes
	add.l d3, d2
	bcs.w bad
	move.l d2, RegionSlot.Cursor(a3)
	tst.l d2
	beq.w checkEmpty
	subq.l #1, d2
checkEmpty
	cmp.l d1, d2
	bhi.w bad
	cmp.l RegionSlot.End(a3), d2
	bhi.w bad
	adda.w #PLACE_BYTES, a4
	subq.w #1, d4
	bne.w placement
publish
	; Placement owns addresses and bounds. The existing emission-span owner
	; orders flat bytes by address independently of section payload order.
	lea sections.SLOTS(a6), a3
	movea.l pkg.Context.SectionBases(a1), a4
	moveq #sections.SLOT_COUNT-1, d4
publishSlot
	moveq #0, d0
	move.w sections.SectionSlot.Target(a3), d0
	beq.w concrete
	subq.w #1, d0
	bsr.w sectionAddress
	move.l sections.SectionSlot.Origin(a5), d2
	cmp.l sections.SectionSlot.Origin(a3), d2
	beq.w mapSame
	moveq #1, d7
mapSame
	move.l d2, sections.SectionSlot.Origin(a3)
concrete
	move.l sections.SectionSlot.Origin(a3), (a4)+
	adda.w #sections.SLOT_BYTES, a3
	dbra d4, publishSlot
	move.w #1, sections.State.PlaceReady(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l d7, d1
	movem.l (sp)+, d2-d7/a0-a6
	.TELEMETRY_SERVICE_LEAVE
	tst.l d0
	rts
	.bend  ; freeze
	.priv
; A0=borrowed exact PlaceRecord. D0/CCR=status; all others preserved.
hintHeader	.block
	move.l a0, d0
	beq.w bad
	cmpi.b #source.PLACE_RECORD_BYTES-1, source.RecordHeader.Length(a0)
	bne.w bad
	cmpi.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a0)
	bne.w bad
	cmpi.b #sections.CONTROL_PLACE, source.LayoutRecord.Opcode(a0)
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; hintHeader
; D0=alignment. D1 scratch; CCR=zero iff nonzero power of two.
alignment	.block
	tst.l d0
	beq.w invalid
	move.l d0, d1
	subq.l #1, d1
	and.l d0, d1
	rts
invalid
	moveq #1, d1
	rts
	.bend  ; alignment
; Validate and stage one existing placement action, for both place and pack.
; D2=section,D3=region,D0=alignment,A3=Group,A6=section state. D0/CCR=status;
; D1/A5 scratch. No PLACES/PlaceCount mutation until the whole group is valid.
stagePlace	.block
	cmpi.l #sections.SLOT_COUNT, d2
	bhs.w bad
	cmpi.l #source.REGION_CAPACITY, d3
	bhs.w bad
	move.l Group.Mask(a3), d1
	btst d2, d1
	bne.w bad
	move.l Group.Count(a3), d1
	add.w sections.State.PlaceCount(a6), d1
	cmpi.w #source.PLACEMENT_CAPACITY, d1
	bhs.w bad
	move.l d0, -(sp)
	move.l d2, d0
	bsr.w sectionAddress
	move.l (sp)+, d0
	tst.w sections.SectionSlot.Seen(a5)
	beq.w bad
	tst.w sections.SectionSlot.Target(a5)
	bne.w bad
	bsr.w alignment
	bne.w bad
	move.l Group.Count(a3), d1
	mulu.w #PLACE_BYTES, d1
	lea Group.Entries(a3), a5
	adda.l d1, a5
	move.w d2, PlaceEntry.Section(a5)
	move.w d3, PlaceEntry.Region(a5)
	move.l d0, PlaceEntry.Align(a5)
	addq.l #1, Group.Count(a3)
	move.l Group.Mask(a3), d1
	bset d2, d1
	move.l d1, Group.Mask(a3)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; stagePlace
; D0=index,A6=state. A5=region; D0 consumed.
regionAddress	.block
	mulu.w #REGION_BYTES, d0
	lea REGIONS(a6), a5
	adda.l d0, a5
	rts
	.bend  ; regionAddress
; D0=index,A6=state. A5=section; D0 consumed.
sectionAddress	.block
	mulu.w #sections.SLOT_BYTES, d0
	lea sections.SLOTS(a6), a5
	adda.l d0, a5
	rts
	.bend  ; sectionAddress
	.endsection
	.endmodule
