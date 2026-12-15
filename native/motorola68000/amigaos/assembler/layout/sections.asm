; Bounded placed and source-order Hunk layouts over numeric records.
; This bounded runtime consumes numeric controls only; no source names or paths.
; @opforge-owner: opforge.assembler.layout.sections
	.module opforge.assembler.layout.sections
	.cpu 68020
	.use opforge.packages.format as pkg
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.modules.records as compiled
	.use opforge.assembler.modules.registry as registry
	.use opforge.assembler.modules.image as image
	.pub
KIND_BSS = 3
CONTROL_LOGICAL_SECTION = source.LAYOUT_LOGICAL_SECTION
CONTROL_SECTION = source.LAYOUT_CONCRETE_SECTION
CONTROL_END_SECTION = source.LAYOUT_SECTION_END
CONTROL_REGION = source.LAYOUT_REGION
CONTROL_PLACE = source.LAYOUT_PLACE
CONTROL_PACK = source.LAYOUT_PACK
CONTROL_OUTPUT = source.LAYOUT_HUNK_OUTPUT
OBJECT_CONTROL_BYTES = (source.CONCRETE_SECTION_BYTES+3)&$fffffffc
ControlRecord	.struct
Length	.byte ?
Flags	.byte ?
SourceLine	.word ?
Opcode	.byte ?
Kind	.byte ?
	.endstruct
State	.struct
Mode	.word ?
Active	.word ?
ActiveKind	.word ?
OrderCount	.word ?
OutputSeen	.word ?
OpeningCode	.word ?  ; opening CODE remains active outside a named section
UnmappedLogicalMask	.long ?  ; indexed slots, checked only against final Hunk selection
HunkCurrent	.word ?
HunkSelected	.word ?
OutsidePc	.long ?
HunkFragment	.word ?
MapCount	.word ?
MapReady	.word ?
PlaceCount	.word ?
PlaceReady	.word ?
ScalarFlat	.word ?  ; ordinary flat: scalar labels, addressed initialized emissions
PendingSourceSelection	.word ?  ; discovery defers claim-dependent Hunk eligibility
SameSlotLogicalMask	.long ?  ; same-slot reopening requires a concrete declaration
ConcreteDeclaredMask	.long ?
FlatRequested	.word ?  ; a selected flat output or a section export
RetainPayload	.word ?  ; retain omitted payload for listing or flat output
PayloadCount	.word ?
	.endstruct
SectionSlot	.struct
Kind	.word ?
Seen	.word ?
Start	.long ?
Used	.long ?
Size	.long ?
Limit	.long ?
PcLimit	.long ?
Target	.word ?  ; one-based concrete slot, zero for an ordinary section
Bias	.long ?  ; frozen concrete PC before mapped logical content
PayloadBias	.long ?  ; frozen initialized-byte prefix
Align	.long ?
Origin	.long ?
Allocation	.long ?  ; local extent of the current sizing traversal
	.endstruct
SLOT_BYTES = SectionSlot.Allocation+4
SLOT_COUNT = source.SECTION_CAPACITY
SLOTS = State.PayloadCount+2
ORDER = SLOTS+SLOT_COUNT*SLOT_BYTES
PAYLOAD_ORDER = ORDER+SLOT_COUNT
PLACEMENT_SCRATCH = PAYLOAD_ORDER+SLOT_COUNT
; Region, placement and section-base rows are owned by hunk_placement.
PLACEMENT_BYTES = source.REGION_CAPACITY*20+source.PLACEMENT_CAPACITY*8+SLOT_COUNT*4
SCRATCH_BYTES = PLACEMENT_SCRATCH+PLACEMENT_BYTES
SECTION_MODE = 1
RETAIN_LISTING = 1
RETAIN_FLAT = 2
OPENING_CODE = 4
OPENING_SLOT = SLOT_COUNT-1; source slots grow from zero
; Every sectioned source uses indexed fragment geometry; mode zero is raw PC.
	.section code, kind=code
	.pub

; A0=packed records,D0=byte count,A1=State,D1=package maximum address.
; D3.w contains RETAIN_LISTING/RETAIN_FLAT and OPENING_CODE selection flags.
; Discover indexed declarations and output order before either assembly pass.
; Numeric source controls were validated during preparation. D0/CCR=status; others preserved.
scan	.block
	move.l d2, -(sp)
	moveq #0, d2
	bsr.w scanWithSelection
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; scan

; Same bounded numeric declarations/descriptors; source claims remain pending.
; Only final Hunk eligibility and unmapped discovery alignment are deferred.
scanPending	.block
	move.l d2, -(sp)
	moveq #1, d2
	bsr.w scanWithSelection
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; scanPending

; A0=first records,A1=State,D0=bytes. Admit at most one concrete section.
; Region records preceding it carry no live origin. The complete scan owns
; their geometry and placement. D0/CCR=status; other registers preserved.
admitGrowing	.block
	movem.l d1-d4/a0/a2/a6, -(sp)
	movea.l a1, a6
	move.l a0, d2
	tst.l d0
	beq.w good
	tst.l d2
	beq.w bad
	add.l d0, d2
	bcs.w bad
	moveq #0, d4
	suba.l a2, a2
record
	cmpa.l d2, a0
	beq.w complete
	moveq #0, d3
	move.b source.RecordHeader.Length(a0), d3
	addq.l #1, d3
	cmpi.l #source.RECORD_HEADER_BYTES, d3
	blo.w bad
	move.l d2, d0
	sub.l a0, d0
	cmp.l d0, d3
	bhi.w bad
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a0)
	beq.w next
	cmpi.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a0)
	bne.w bad
	cmpi.l #source.LayoutRecord.Opcode+1, d3
	blo.w bad
	cmpa.l #0, a2
	bne.w bad
	cmpi.b #CONTROL_SECTION, source.LayoutRecord.Opcode(a0)
	beq.w declaration
	cmpi.b #CONTROL_REGION, source.LayoutRecord.Opcode(a0)
	bne.w bad
	moveq #1, d4
	bra.w next
declaration
	cmpi.l #source.CONCRETE_SECTION_BYTES, d3
	bne.w bad
	cmpi.b #KIND_BSS, source.ConcreteSection.Kind(a0)
	beq.w bad
	movea.l a0, a2
next
	adda.l d3, a0
	bra.w record
complete
	cmpa.l #0, a2
	bne.w publish
	tst.l d4
	bne.w bad
	bra.w good
publish
	movea.l a2, a0
	moveq #source.CONCRETE_SECTION_BYTES, d0
	bsr.w scanHunkControl
	bne.w done
	; Live guards need the label's section identity to prove base cancellation.
	clr.w State.ScalarFlat(a6)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0/a2/a6
	tst.l d0
	rts
	.bend  ; admitGrowing
	.priv
scanWithSelection	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a6
	move.w d2, State.PendingSourceSelection(a6)
	move.w d3, d4
	andi.w #OPENING_CODE, d4
	move.w d4, State.OpeningCode(a6)
	andi.w #RETAIN_LISTING+RETAIN_FLAT, d3
	move.w d3, State.RetainPayload(a6)
	move.l d0, d5
	clr.w State.Mode(a6)
	clr.w State.Active(a6)
	clr.w State.ActiveKind(a6)
	clr.w State.OrderCount(a6)
	clr.w State.OutputSeen(a6)
	move.w d3, d0
	andi.w #RETAIN_FLAT, d0
	move.w d0, State.FlatRequested(a6)
	clr.w State.PayloadCount(a6)
	clr.l State.UnmappedLogicalMask(a6)
	clr.l State.SameSlotLogicalMask(a6)
	clr.l State.ConcreteDeclaredMask(a6)
	clr.w State.HunkCurrent(a6)
	clr.w State.HunkFragment(a6)
	clr.w State.MapCount(a6)
	clr.w State.MapReady(a6)
	move.w #1, State.ScalarFlat(a6)
	lea SLOTS(a6), a5
	move.w #(SCRATCH_BYTES-SLOTS)/2-1, d0
clearSlots
	clr.w (a5)+
	dbra d0, clearSlots
	; The reserved slot is first in file order. Let the usual first-open
	; scan append named sections, regardless of the output directive's line.
	tst.w State.OpeningCode(a6)
	beq.w records
	move.w #SECTION_MODE, State.Mode(a6)
	clr.w State.ScalarFlat(a6)
	move.w #1, State.OrderCount(a6)
	move.b #OPENING_SLOT, ORDER(a6)
	lea SLOTS+OPENING_SLOT*SLOT_BYTES(a6), a5
	move.w #1, SectionSlot.Seen(a5)
	move.w #1, SectionSlot.Kind(a5)
	move.l #1, SectionSlot.Align(a5)
records
	move.l a0, d7
	add.l d5, d7
	bcs.w bad
record
	move.l a0, d1
	cmp.l d7, d1
	beq.w complete
	bhi.w bad
	moveq #0, d0
	move.b (a0), d0
	addq.w #1, d0
	cmpi.w #4, d0
	blo.w bad
	move.l d7, d1
	sub.l a0, d1
	cmp.l d1, d0
	bhi.w bad
	btst #source.FLAG_OMIT_BIT, source.RecordHeader.Flags(a0)
	bne.w next
	btst #4, 1(a0)
	beq.w next
	cmpi.w #5, d0
	blo.w bad
	cmpi.b #compiled.OP_OBJECT, ControlRecord.Opcode(a0)
	beq.w objectControl
	cmpi.b #source.LAYOUT_LABELED_OUTPUT, 4(a0)
	beq.w labeledOutput
	cmpi.b #source.LAYOUT_EXPORT_SECTIONS, 4(a0)
	beq.w flatOutput
	cmpi.b #source.LAYOUT_MAP_OUTPUT, 4(a0)
	beq.w next
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, 4(a0)
	beq.w flatOutput
	cmpi.b #source.LAYOUT_FLAT_OUTPUT, 4(a0)
	beq.w flatOutput
	move.w d0, -(sp)
	bsr.w scanHunkControl
	bne.w hunkScanBad
	move.w (sp)+, d0
	bra.w next
labeledOutput
	move.l a0, -(sp)
	move.l a1, -(sp)
	move.l a2, -(sp)
	movea.l a0, a1
	adda.l d0, a1
	jsr payloads.outputLabel
	bne.w labeledBad
	movea.l a2, a0
	move.l a1, d0
	sub.l a0, d0
	cmpi.b #source.LAYOUT_HUNK_OUTPUT, source.LayoutRecord.Opcode(a0)
	bne.w labeledFlat
	bsr.w scanHunkControl
	bra.w labeledBad
labeledFlat
	cmpi.b #source.LAYOUT_EXPORT_SECTIONS, source.LayoutRecord.Opcode(a0)
	beq.w labeledPayload
	cmpi.b #source.LAYOUT_FLAT_OUTPUT, source.LayoutRecord.Opcode(a0)
	beq.w labeledPayload
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.LayoutRecord.Opcode(a0)
	bne.w labeledOrdinary
labeledPayload
	move.w #1, State.FlatRequested(a6)
labeledOrdinary
	moveq #0, d0
labeledBad
	move.l d0, d1
	movea.l (sp)+, a2
	movea.l (sp)+, a1
	movea.l (sp)+, a0
	tst.l d1
	bne.w bad
	moveq #0, d0
	move.b (a0), d0
	addq.l #1, d0
	bra.w next

flatOutput
	move.w #1, State.FlatRequested(a6)
next
	adda.l d0, a0
	bra.w record
objectControl
	movem.l d0, -(sp)
	bsr.w scanObject
	move.l (sp)+, d1
	tst.l d0
	bne.w bad
	move.l d1, d0
	bra.w next
hunkScanBad
	addq.l #2, sp
	bra.w bad
complete
	; A shared slot must have an actual concrete declaration, even
	; when its logical open preceded that declaration in source order.
	move.l State.SameSlotLogicalMask(a6), d0
	and.l State.ConcreteDeclaredMask(a6), d0
	cmp.l State.SameSlotLogicalMask(a6), d0
	bne.w bad
	tst.w State.Mode(a6)
	beq.w ok
selectedOrder
	tst.w State.OpeningCode(a6)
	beq.w validateOrder
	move.w #1, State.OutputSeen(a6)
validateOrder
	move.w State.OrderCount(a6), d3
	beq.w bad
	lea ORDER(a6), a4
checkSlot
	moveq #0, d0
	move.b (a4)+, d0
	tst.w State.OutputSeen(a6)
	beq.w declaredSlot
	tst.w State.PendingSourceSelection(a6)
	bne.w declaredSlot
	move.l State.UnmappedLogicalMask(a6), d1
	btst d0, d1
	bne.w bad
declaredSlot
	bsr.w slotAddress
	tst.w SectionSlot.Seen(a5)
	beq.w bad
	subq.w #1, d3
	bne.w checkSlot
	move.w State.FlatRequested(a6), d0
	or.w d0, State.RetainPayload(a6)
	beq.w ok
	tst.w State.OutputSeen(a6)
	beq.w ok
	bsr.w retainPayloadOrder
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; scanWithSelection
; A6=section state after validation. Build a storage-only order with the
; original Hunk order first, then other canonical slots. Clobbers scratch.
retainPayloadOrder	.block
	lea ORDER(a6), a4
	lea PAYLOAD_ORDER(a6), a2
	move.w State.OrderCount(a6), d3
	move.w d3, State.PayloadCount(a6)
	moveq #0, d1
selected
	moveq #0, d0
	move.b (a4)+, d0
	move.b d0, (a2)+
	bset d0, d1
	subq.w #1, d3
	bne.w selected
	lea SLOTS(a6), a5
	moveq #0, d0
candidate
	btst d0, d1
	bne.w advance
	tst.w SectionSlot.Seen(a5)
	beq.w advance
	tst.w SectionSlot.Target(a5)
	bne.w advance
	move.b d0, (a2)+
	addq.w #1, State.PayloadCount(a6)
advance
	adda.w #SLOT_BYTES, a5
	addq.w #1, d0
	cmpi.w #SLOT_COUNT, d0
	blo.w candidate
	rts
	.bend  ; retainPayloadOrder

	.pub

; A0=occurrence,D0=bytes,A3=registry,A6=section state. D0/CCR=status;
; other registers preserved. Scan descriptor sections in their original order.
scanObject	.block
	movem.l d1-d7/a0-a5, -(sp)
	suba.l #OBJECT_CONTROL_BYTES, sp
	movea.l a3, a4
	jsr compiled.objectView
	bne.w bad
	move.l d1, d6
	movea.l a4, a0
	jsr registry.directory
	bne.w bad
	move.l image.Header.BlockCount(a1), d5
	beq.w good
	clr.w State.ScalarFlat(a6)
	movea.l a1, a5
	adda.l image.Header.Blocks(a1), a5
next
	tst.l d5
	beq.w good
	movea.l a4, a0
	move.l d6, d1
	move.l image.Block.Id(a5), d2
	jsr registry.section
	bne.w bad
	movea.l sp, a0
	move.b #source.CONCRETE_SECTION_BYTES-1, source.RecordHeader.Length(a0)
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a0)
	move.b #CONTROL_SECTION, source.LayoutRecord.Opcode(a0)
	move.b d2, source.ConcreteSection.Kind(a0)
	move.b d1, source.ConcreteSection.Slot(a0)
	clr.w source.ConcreteSection.Owner(a0)  ; runtime scratch, never classified
	move.l d3, source.ConcreteSection.Alignment(a0)
	moveq #source.CONCRETE_SECTION_BYTES, d0
	bsr.w scanHunkControl
	bne.w bad
	adda.w #image.BLOCK_BYTES, a5
	subq.l #1, d5
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.l #OBJECT_CONTROL_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; scanObject

; Inspect canonical indexed section/output controls.
; A0=record,D0=record bytes,A6=State. All but D0/CCR preserved.
scanHunkControl	.block
	movem.l d1-d4/a0-a5, -(sp)
	moveq #0, d1
	move.b 4(a0), d1
	cmpi.w #20, d1
	beq.w output
	cmpi.w #CONTROL_SECTION, d1
	beq.w concrete
	cmpi.w #CONTROL_LOGICAL_SECTION, d1
	beq.w mapped
	cmpi.w #CONTROL_REGION, d1
	beq.w geometry
	cmpi.w #CONTROL_PLACE, d1
	beq.w geometry
	cmpi.w #CONTROL_PACK, d1
	bne.w ok
geometry
	move.w #SECTION_MODE, State.Mode(a6)
	bra.w ok
mapped
	cmpi.w #source.LOGICAL_SECTION_BYTES, d0
	bne.w bad
	cmpi.b #source.LAYOUT_UNMAPPED_DESTINATION, source.LogicalSection.Destination(a0)
	bne.w mappedDestination
	cmpi.b #SLOT_COUNT, source.ConcreteSection.Slot(a0)
	bhs.w bad
	tst.w State.PendingSourceSelection(a6)
	bne.w discoveryAlignment
	cmpi.l #1, source.LogicalSection.Alignment(a0)
	bne.w bad
discoveryAlignment
	moveq #0, d2
	move.b source.ConcreteSection.Slot(a0), d2
	move.l State.UnmappedLogicalMask(a6), d1
	bset d2, d1
	move.l d1, State.UnmappedLogicalMask(a6)
	moveq #source.LogicalSection.Alignment, d4
	bra.w section
mappedDestination
	moveq #0, d2
	move.b source.ConcreteSection.Slot(a0), d2
	cmpi.w #SLOT_COUNT, d2
	bhs.w bad
	move.l d2, d0
	bsr.w slotAddress
	moveq #0, d4
	move.b source.LogicalSection.Destination(a0), d4
	cmpi.w #SLOT_COUNT, d4
	bhs.w bad
	cmp.w d2, d4
	beq.w sameSlot
	move.l State.SameSlotLogicalMask(a6), d1
	btst d2, d1
	bne.w bad
	clr.w State.ScalarFlat(a6)
	addq.w #1, d4
	tst.w SectionSlot.Target(a5)
	beq.w newMap
	cmp.w SectionSlot.Target(a5), d4
	bne.w bad
	bra.w mappedKind
newMap
	move.w d4, SectionSlot.Target(a5)
	addq.w #1, State.MapCount(a6)
	bra.w mappedKind
sameSlot
	; Implicit same-name compatibility reopens the concrete slot directly.
	; No self Target or mapped-prefix accounting is introduced.
	tst.w SectionSlot.Target(a5)
	bne.w bad
	move.l State.SameSlotLogicalMask(a6), d1
	bset d2, d1
	move.l d1, State.SameSlotLogicalMask(a6)
mappedKind
	moveq #source.LogicalSection.Alignment, d4
	bra.w section
concrete
	cmpi.w #source.CONCRETE_SECTION_BYTES, d0
	bne.w bad
	moveq #0, d2
	move.b source.ConcreteSection.Slot(a0), d2
	cmpi.w #SLOT_COUNT, d2
	bhs.w bad
	move.l State.ConcreteDeclaredMask(a6), d1
	bset d2, d1
	move.l d1, State.ConcreteDeclaredMask(a6)
	moveq #source.ConcreteSection.Alignment, d4
	bra.w section
section
	cmpi.w #SLOT_COUNT, d2
	bhs.w bad
	tst.w State.OpeningCode(a6)
	beq.w kind
	cmpi.w #OPENING_SLOT, d2
	beq.w bad
kind
	moveq #0, d3
	move.b source.ConcreteSection.Kind(a0), d3
	cmpi.w #1, d3
	blo.w bad
	cmpi.w #3, d3
	bhi.w bad
	move.l d2, d0
	bsr.w slotAddress
alignOffset
	move.l 0(a0, d4.w), d4
	beq.w bad
	move.l d4, d1
	subq.l #1, d1
	and.l d4, d1
	bne.w bad
	tst.w SectionSlot.Seen(a5)
	beq.w storeAlign
	cmp.l SectionSlot.Align(a5), d4
	bne.w bad
storeAlign
	move.w #SECTION_MODE, State.Mode(a6)
	cmpi.w #KIND_BSS, d3
	bne.w kindPolicyReady
	clr.w State.ScalarFlat(a6)
kindPolicyReady
	move.l d4, SectionSlot.Align(a5)
	tst.w SectionSlot.Seen(a5)
	beq.w firstKind
	cmp.w SectionSlot.Kind(a5), d3
	bne.w bad
	bra.w ok
firstKind
	move.w d3, SectionSlot.Kind(a5)
	move.w #1, SectionSlot.Seen(a5)
	tst.w State.OutputSeen(a6)
	bne.w ok
	tst.w SectionSlot.Target(a5)
	bne.w ok
	moveq #0, d0
	move.w State.OrderCount(a6), d0
	cmpi.w #SLOT_COUNT, d0
	bhs.w bad
	lea ORDER(a6), a4
	move.b d2, 0(a4, d0.w)
	addq.w #1, State.OrderCount(a6)
	bra.w ok
output
	clr.w State.ScalarFlat(a6)
	cmpi.w #8, d0
	blo.w bad
	moveq #0, d2
	move.b source.OutputPrefix.Count(a0), d2
	tst.w State.OpeningCode(a6)
	beq.w explicit
	tst.w d2
	beq.w ok
	bra.w bad
explicit
	tst.w d2
	beq.w bad
	cmpi.w #SLOT_COUNT, d2
	bhi.w bad
	move.l d2, d3
	add.l d3, d3
	addq.l #8, d3
	cmp.l d0, d3
	bhi.w bad
	tst.w State.OutputSeen(a6)
	beq.w firstOrder
	cmp.w State.OrderCount(a6), d2
	bne.w bad
	lea ORDER(a6), a4
	lea 6(a0), a1
repeatOrder
	move.w (a1)+, d3
	cmp.b (a4)+, d3
	bne.w bad
	subq.w #1, d2
	bne.w repeatOrder
	bra.w ok
firstOrder
	move.w d2, State.OrderCount(a6)
	move.w #1, State.OutputSeen(a6)
	lea ORDER(a6), a4
	lea 6(a0), a1
	moveq #0, d4
copyOrder
	moveq #0, d3
	move.w (a1)+, d3
	cmpi.w #SLOT_COUNT, d3
	bhs.w bad
	btst d3, d4
	bne.w bad
	bset d3, d4
	move.b d3, (a4)+
	subq.w #1, d2
	bne.w copyOrder
	bra.w ok
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a5
	tst.l d0
	rts
	.bend  ; scanHunkControl

; D0=validated zero-based slot,A6=State. A5=slot.
slotAddress	.block
	mulu.w #SLOT_BYTES, d0
	lea SLOTS(a6), a5
	adda.l d0, a5
	rts
	.bend  ; slotAddress

; A0=State,A1=Context. Reset traversal cursors; pass-two measured bounds persist.
; D0/CCR=0; other registers preserved.
beginPass	.block
	movem.l d1-d2/a1, -(sp)
	move.w pkg.Context.Pass(a1), d2
	clr.w pkg.Context.CurrentSection(a1)
	clr.w State.Active(a0)
	clr.w State.ActiveKind(a0)
	clr.w State.HunkSelected(a0)
	clr.l State.OutsidePc(a0)
	moveq #0, d0
	lea SLOTS(a0), a1
	moveq #SLOT_COUNT-1, d1
clearHunkPass
	; Keep the section kind and declaration bit discovered by scan.
	clr.l SectionSlot.Used(a1)
	clr.l SectionSlot.Size(a1)
	cmpi.w #1, d2
	bne.w nextHunkPass
	clr.l SectionSlot.Start(a1)
	clr.l SectionSlot.Limit(a1)
	clr.l SectionSlot.PcLimit(a1)
	; A sizing replay owns fresh extents; provisional branches may shrink.
	clr.l SectionSlot.Allocation(a1)
nextHunkPass
	adda.w #SLOT_BYTES, a1
	dbra d1, clearHunkPass
	movem.l (sp)+, d1-d2/a1
	bsr.w restoreOpening
	moveq #0, d0
	rts
	.bend  ; beginPass

; A0=State,A1=Context,A2=packed control record. D0/CCR=status.
; Controls switch independent fragment cursors during source-order traversal;
; mapped fragments expose their destination identity and frozen PC prefix.
control	.block
	movem.l d1-d3/a0-a2/a5-a6, -(sp)
	cmpi.b #source.LAYOUT_LABELED_OUTPUT, 4(a2)
	beq.w ok
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, 4(a2)
	beq.w ok
	cmpi.b #21, 4(a2)
	beq.w ok
	moveq #0, d2
	move.b 4(a2), d2
	cmpi.w #CONTROL_OUTPUT, d2
	beq.w ok
	cmpi.w #CONTROL_REGION, d2
	beq.w ok
	cmpi.w #CONTROL_PLACE, d2
	beq.w ok
	cmpi.w #CONTROL_PACK, d2
	beq.w ok
	cmpi.w #CONTROL_END_SECTION, d2
	beq.w hunkClose
	cmpi.w #CONTROL_SECTION, d2
	beq.w fragmentSlot
	cmpi.w #CONTROL_LOGICAL_SECTION, d2
	bne.w bad
fragmentSlot
	moveq #0, d3
	move.b source.ConcreteSection.Slot(a2), d3
hunkOpen
	tst.w State.Active(a0)
	beq.w open
	tst.w State.OpeningCode(a0)
	beq.w bad
	cmpi.w #OPENING_SLOT, State.HunkFragment(a0)
	bne.w bad
open
	move.w d3, State.HunkFragment(a0)
	move.w d3, State.HunkCurrent(a0)
	move.l pkg.Context.Pc(a1), State.OutsidePc(a0)
	movea.l a0, a6
	move.l d3, d0
	bsr.w slotAddress
	moveq #0, d1
	move.b source.ConcreteSection.Kind(a2), d1
	cmp.w SectionSlot.Kind(a5), d1
	bne.w bad
	move.w d1, State.ActiveKind(a0)
	move.l SectionSlot.Size(a5), d1
	add.l SectionSlot.Bias(a5), d1
	bcs.w bad
	add.l SectionSlot.Origin(a5), d1
	bcs.w bad
	move.l d1, pkg.Context.Pc(a1)
	tst.w SectionSlot.Target(a5)
	beq.w canonicalReady
	move.w SectionSlot.Target(a5), d3
	subq.w #1, d3
	move.w d3, State.HunkCurrent(a0)
canonicalReady
	clr.w State.HunkSelected(a0)
	moveq #0, d1
	move.w State.OrderCount(a0), d2
	lea ORDER(a0), a2
hunkSelection
	cmp.b (a2)+, d3
	bne.w nextSelection
	move.w #1, State.HunkSelected(a0)
nextSelection
	subq.w #1, d2
	bne.w hunkSelection
	move.w #1, State.Active(a0)
	move.w d3, pkg.Context.CurrentSection(a1)
	addq.w #1, pkg.Context.CurrentSection(a1)
	bra.w ok
hunkClose
	tst.w State.Active(a0)
	beq.w bad
	movea.l a0, a6
	moveq #0, d0
	move.w State.HunkFragment(a0), d0
	bsr.w slotAddress
	move.l pkg.Context.Pc(a1), d1
	sub.l SectionSlot.Origin(a5), d1
	bcs.w bad
	sub.l SectionSlot.Bias(a5), d1
	bcs.w bad
	move.l d1, SectionSlot.Size(a5)
	move.l State.OutsidePc(a0), pkg.Context.Pc(a1)
	clr.w pkg.Context.CurrentSection(a1)
	clr.w State.Active(a0)
	clr.w State.ActiveKind(a0)
	bsr.w restoreOpening
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a2/a5-a6
	tst.l d0
	rts
	.bend  ; control

	.priv
; A0=State,A1=Context. Named opens save the opening PC in OutsidePc.
; Restore its ordinary source/target identities after each close.
restoreOpening	.block
	tst.w State.OpeningCode(a0)
	beq.w done
	move.w #1, State.Active(a0)
	move.w #1, State.ActiveKind(a0)
	move.w #1, State.HunkSelected(a0)
	move.w #OPENING_SLOT, State.HunkFragment(a0)
	move.w #OPENING_SLOT, State.HunkCurrent(a0)
	move.w #OPENING_SLOT+1, pkg.Context.CurrentSection(a1)
done
	rts
	.bend  ; restoreOpening

; Seal pass-one extents and output-order payload offsets; pass two must match.
; A0=State,A1=Context. D0/CCR=status,D1=selected initialized bytes.
; Other registers preserved. No symbols or source records are visited.
finishHunk	.block
	movem.l d2-d5/a2-a6, -(sp)
	movea.l a0, a6
	lea SLOTS(a6), a5
	moveq #SLOT_COUNT-1, d5
bounds
	move.l SectionSlot.Size(a5), d2
	cmp.l SectionSlot.Allocation(a5), d2
	bls.w allocationReady
	move.l d2, SectionSlot.Allocation(a5)
allocationReady
	cmpi.w #1, pkg.Context.Pass(a1)
	bne.w compareBounds
	move.l SectionSlot.Used(a5), SectionSlot.Limit(a5)
	move.l SectionSlot.Size(a5), SectionSlot.PcLimit(a5)
	bra.w nextBound
compareBounds
	move.l SectionSlot.Used(a5), d2
	cmp.l SectionSlot.Limit(a5), d2
	bne.w bad
	move.l SectionSlot.Size(a5), d2
	cmp.l SectionSlot.PcLimit(a5), d2
	bne.w bad
nextBound
	adda.w #SLOT_BYTES, a5
	dbra d5, bounds
	moveq #0, d1
	moveq #0, d4
	move.w State.PayloadCount(a6), d4
	lea PAYLOAD_ORDER(a6), a4
	tst.w d4
	bne.w ordered
	move.w State.OrderCount(a6), d4
	lea ORDER(a6), a4
ordered
	moveq #0, d0
	move.b (a4)+, d0
	bsr.w slotAddress
	cmpi.w #1, pkg.Context.Pass(a1)
	bne.w offsetReady
	move.l d1, SectionSlot.Start(a5)
offsetReady
	add.l SectionSlot.Limit(a5), d1
	bcs.w bad
	tst.w State.MapCount(a6)
	beq.w nextOrder
	; slotAddress consumed D0; recover the selected source ID from ORDER.
	moveq #0, d2
	move.b -1(a4), d2
	addq.w #1, d2
	lea SLOTS(a6), a3
	moveq #SLOT_COUNT-1, d3
appendLimits
	cmp.w SectionSlot.Target(a3), d2
	bne.w nextLimit
	move.l SectionSlot.Start(a5), d5
	add.l SectionSlot.PayloadBias(a3), d5
	bcs.w bad
	cmp.l d1, d5
	bls.w prefixReady
	move.l d5, d1
prefixReady
	add.l SectionSlot.Limit(a3), d1
	bcs.w bad
nextLimit
	adda.w #SLOT_BYTES, a3
	dbra d3, appendLimits
nextOrder
	subq.w #1, d4
	bne.w ordered
	tst.w State.MapReady(a6)
	beq.w good
	lea SLOTS(a6), a3
	moveq #SLOT_COUNT-1, d3
mapStarts
	moveq #0, d0
	move.w SectionSlot.Target(a3), d0
	beq.w nextStart
	subq.w #1, d0
	bsr.w slotAddress
	move.l SectionSlot.Start(a5), d2
	add.l SectionSlot.PayloadBias(a3), d2
	bcs.w bad
	move.l d2, SectionSlot.Start(a3)
nextStart
	adda.w #SLOT_BYTES, a3
	dbra d3, mapStarts
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d5/a2-a6
	tst.l d0
	rts
	.bend  ; finishHunk
; A0=State,A1=Context,D1=next PC. D0/CCR=status; others preserved.
; Pass two cannot exceed the measured local extent, including BSS.
checkHunkPc	.block
	movem.l d1/a5-a6, -(sp)
	cmpi.w #1, pkg.Context.Pass(a1)
	beq.w good
	movea.l a0, a6
	moveq #0, d0
	move.w State.HunkFragment(a6), d0
	bsr.w slotAddress
	sub.l SectionSlot.Origin(a5), d1
	bcs.w bad
	sub.l SectionSlot.Bias(a5), d1
	bcs.w bad
	cmp.l SectionSlot.PcLimit(a5), d1
	bhi.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a5-a6
	tst.l d0
	rts
	.bend  ; checkHunkPc
	.pub

; Route one Hunk emission. A0=State,A1=Context,D0=count.
; D0/CCR=status,D1=payload offset,D2=retained. Others preserved.
; Advances only the slot's initialized cursor; PC remains emission-owned.
routeHunk	.block
	movem.l d3/a5-a6, -(sp)
	movea.l a0, a6
	move.l d0, d3
	moveq #0, d0
	move.w State.HunkFragment(a6), d0
	bsr.w slotAddress
	move.l SectionSlot.Used(a5), d1
	add.l d1, d3
	bcs.w bad
	cmpi.w #1, pkg.Context.Pass(a1)
	beq.w bounded
	cmp.l SectionSlot.Limit(a5), d3
	bhi.w bad
bounded
	move.l d3, SectionSlot.Used(a5)
	add.l SectionSlot.Start(a5), d1
	bcs.w bad
	moveq #0, d2
	move.w State.HunkSelected(a6), d2
	or.w State.RetainPayload(a6), d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3/a5-a6
	tst.l d0
	rts
	.bend  ; routeHunk

; A0=State,A1=Context,D0=reservation bytes. BSS has no initialized payload.
reserve	.block
	movem.l d1-d2/a0-a2, -(sp)
	cmpi.w #SECTION_MODE, State.Mode(a0)
	bne.w bad
	tst.w State.Active(a0)
	beq.w bad
	cmpi.w #3, State.ActiveKind(a0)
	bne.w bad
	move.l pkg.Context.Pc(a1), d1
	add.l d0, d1
	bcs.w bad
	movea.l pkg.Context.Package(a1), a2
	tst.l d0
	beq.w checked
	bsr.w checkHunkPc
	bne.w bad
	move.l d1, d2
	subq.l #1, d2
	cmp.l pkg.Header.MaxAddress(a2), d2
	bhi.w bad
checked
	move.l d1, pkg.Context.Pc(a1)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	rts
	.bend  ; reserve

; A0=State. Validate an initialized-data statement independently of its byte
; count: even an empty .text is invalid in BSS. D0/CCR=status; others preserved.
checkInitialized	.block
	tst.w State.Mode(a0)
	beq.w good
	tst.w State.Active(a0)
	beq.w bad
	cmpi.w #3, State.ActiveKind(a0)
	beq.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; checkInitialized

; A0=State,A1=Context,D0=emitted byte count. Reject output outside the
; active section or beyond its placed region. D0/CCR=status; others preserved.
checkEmit	.block
	movem.l d1/a0-a2, -(sp)
	tst.w State.Mode(a0)
	beq.w ok
	tst.w State.Active(a0)
	beq.w bad
	cmpi.w #3, State.ActiveKind(a0)
	beq.w bad
	move.l pkg.Context.Pc(a1), d1
	add.l d0, d1
	bcs.w bad
	movem.l d0, -(sp)
	bsr.w checkHunkPc
	movem.l (sp)+, d0
	bne.w bad
	tst.l d0
	beq.w ok
	subq.l #1, d1
	movea.l pkg.Context.Package(a1), a2
	cmp.l pkg.Header.MaxAddress(a2), d1
	bhi.w bad
	bra.w ok
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; checkEmit

; A0=State,A1=Context. D0/CCR=status; D1=Hunk payload total when applicable.
; Indexed section geometry seals measured bounds after every traversal.
finishPass	.block
	tst.w State.Mode(a0)
	beq.w ok
	tst.w State.Active(a0)
	beq.w seal
	tst.w State.OpeningCode(a0)
	beq.w bad
	cmpi.w #OPENING_SLOT, State.HunkFragment(a0)
	bne.w bad
	move.l pkg.Context.Pc(a1), SLOTS+OPENING_SLOT*SLOT_BYTES+SectionSlot.Size(a0)
	clr.w State.Active(a0)
	clr.w State.ActiveKind(a0)
	clr.w pkg.Context.CurrentSection(a1)
seal
	bra.w finishHunk
ok
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; finishPass

	.endsection
	.endmodule
