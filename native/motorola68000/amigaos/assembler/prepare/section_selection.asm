; Capture completed preparation metadata for numeric reached-section claims.
; @opforge-owner: opforge.assembler.prepare.section_selection
	.module opforge.assembler.prepare.section_selection
	.cpu 68020
	.use opforge.assembler.prepare.sections as sections
	.use opforge.assembler.layout.section_claims as claims
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.imports as imports
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.record_view as views
	.use opforge.platform.memory as memory
	.pub
	.priv
Work	.struct
Sections	.long ?
Scope	.long ?
Claims	.long ?
View	.long ?
Imported	.res memory.Block.Used+4
Names	.long ?
Imports	.long ?
Copied	.long ?
Cursor	.long ?
Rows	.word ?
Reserved	.word ?
Sources	.res claims.MAP_CAPACITY*4
	.endstruct
WORK_BYTES = (Work.Sources+claims.MAP_CAPACITY*4+3)&$fffffffc
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub

; A0=completed sections.State,A1=scope,A2=zero/live claims.State,A3=record view.
; D0/CCR=status; other registers preserved. Copies numeric facts only, borrowing
; names through sections.matchingSlots before lexical retirement. Imports remain
; caller-owned through claims.release; temporary imported-module bits never escape.
; A failed capture clears import publication; its allocation remains owned.
capture	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #WORK_BYTES, sp
	movea.l sp, a6
	move.l a0, Work.Sections(a6)
	move.l a1, Work.Scope(a6)
	move.l a2, Work.Claims(a6)
	move.l a3, Work.View(a6)
	clr.l Work.Imported+memory.Block.Pointer(a6)
	clr.l Work.Imported+memory.Block.Capacity(a6)
	clr.l Work.Imported+memory.Block.Used(a6)
	clr.l claims.State.ImportCount(a2)
	clr.l claims.State.Imports+memory.Block.Used(a2)
	moveq #0, d7
	move.w sections.State.SlotCount(a0), d7
	cmpi.w #claims.SLOTS, d7
	bhi.w bad
	move.w d7, claims.State.SlotCount(a2)
	move.l sections.State.LogicalDeclared(a0), d1
	move.l d1, claims.State.Logical(a2)
	move.l sections.State.ConcreteDeclared(a0), d2
	move.l d2, claims.State.Concrete(a2)
	move.l d1, d3
	or.l d2, d3
	moveq #1, d4
	lsl.l d7, d4
	subq.l #1, d4
	not.l d4
	and.l d4, d3
	bne.w bad
	moveq #0, d0
	move.w sections.State.MapCount(a0), d0
	cmpi.w #claims.MAP_CAPACITY, d0
	bhi.w bad
	move.w d0, claims.State.MapCount(a2)
	moveq #1, d1
	lsl.w d0, d1
	subq.w #1, d1
	move.w d1, Work.Rows(a6)
	lea Work.Sources(a6), a1
	moveq #claims.MAP_CAPACITY-1, d0
clearSources
	clr.l (a1)+
	dbra d0, clearSources
	lea claims.State.Kinds(a2), a0
	moveq #claims.SLOTS-1, d0
clearKinds
	clr.b (a0)+
	dbra d0, clearKinds
	lea claims.State.Destinations(a2), a0
	moveq #claims.SLOTS-1, d0
clearDestinations
	move.b #claims.UNMAPPED, (a0)+
	dbra d0, clearDestinations
	movea.l Work.Scope(a6), a0
	moveq #0, d0
	move.w layout.State.Count(a0), d0
	move.l d0, Work.Names(a6)
	addq.l #7, d0
	lsr.l #3, d0
	move.l d0, d7
	lea Work.Imported(a6), a0
	jsr memory.reserveExact
	bne.w bad
	move.l d7, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
clearImported
	tst.l d7
	beq.w importFacts
	clr.b (a1)+
	subq.l #1, d7
	bra.w clearImported
importFacts
	bsr.w copyImports
	bne.w bad
	bsr.w copyMaps
	bne.w bad
	bsr.w scanControls
	bne.w bad
	bsr.w validateMaps
	bne.w bad
	movea.l Work.Claims(a6), a4
	moveq #0, d7
folded
	cmp.w claims.State.SlotCount(a4), d7
	bhs.w good
	movea.l Work.Sections(a6), a0
	movea.l Work.Scope(a6), a1
	moveq #0, d0
	move.l d7, d0
	add.l d0, d0
	lea sections.SLOT_NAMES(a0), a2
	move.w 0(a2, d0.l), d0
	jsr sections.matchingSlots
	bne.w bad
	tst.l d1
	beq.w bad
	moveq #0, d2
representative
	btst d2, d1
	bne.w storeFolded
	addq.w #1, d2
	bra.w representative
storeFolded
	move.b d2, claims.State.Folded(a4, d7.l)
	addq.w #1, d7
	bra.w folded
good
	moveq #0, d7
	bra.w cleanup
bad
	movea.l Work.Claims(a6), a0
	clr.l claims.State.ImportCount(a0)
	clr.l claims.State.Imports+memory.Block.Used(a0)
	moveq #1, d7
cleanup
	lea Work.Imported(a6), a0
	jsr memory.release
	move.l d7, d0
	adda.w #WORK_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; capture
	.priv

; Keep import registration order: fill output at the original Item ordinal,
; deriving its owner from the existing HEADS chain. Zero Owner detects aliases
; or missing rows without another row index. Explicit empty maps retain a row.
copyImports	.block
	movea.l Work.Scope(a6), a5
	adda.l #layout.IMPORT_STATE, a5
	moveq #0, d7
	move.w imports.COUNT(a5), d7
	move.l d7, Work.Imports(a6)
	move.l d7, d0
	mulu.w #imports.ITEM_BYTES, d0
	cmp.l imports.ITEMS+memory.Block.Used(a5), d0
	bne.w bad
	cmp.l imports.ITEMS+memory.Block.Capacity(a5), d0
	bhi.w bad
	tst.l d0
	beq.w itemsReady
	move.l imports.ITEMS_POINTER(a5), d1
	beq.w bad
	add.l d0, d1
	bcs.w bad
itemsReady
	move.l d7, d0
	mulu.w #claims.IMPORT_BYTES, d0
	move.l d0, d7
	movea.l Work.Claims(a6), a0
	lea claims.State.Imports(a0), a0
	jsr memory.reserveExact
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	move.l d7, memory.Block.Used(a0)
clearRows
	tst.l d7
	beq.w heads
	clr.l (a1)+
	subq.l #4, d7
	bra.w clearRows
heads
	clr.l Work.Copied(a6)
	move.l Work.Names(a6), d0
	add.l d0, d0
	cmp.l imports.HEADS+memory.Block.Used(a5), d0
	bhi.w bad
	cmp.l imports.HEADS+memory.Block.Capacity(a5), d0
	bhi.w bad
	tst.l d0
	beq.w headsReady
	move.l imports.HEADS_POINTER(a5), d1
	beq.w bad
	add.l d0, d1
	bcs.w bad
headsReady
	moveq #0, d7
owner
	cmp.l Work.Names(a6), d7
	bhs.w complete
	movea.l imports.HEADS_POINTER(a5), a0
	moveq #0, d6
	move.l d7, d0
	add.l d0, d0
	move.w 0(a0, d0.l), d6
item
	tst.w d6
	beq.w nextOwner
	subq.l #1, d6
	cmp.l Work.Imports(a6), d6
	bhs.w bad
	move.l d6, d0
	mulu.w #imports.ITEM_BYTES, d0
	movea.l imports.ITEMS_POINTER(a5), a3
	adda.l d0, a3
	move.l d6, d0
	mulu.w #claims.IMPORT_BYTES, d0
	movea.l Work.Claims(a6), a4
	movea.l claims.State.Imports+memory.Block.Pointer(a4), a2
	adda.l d0, a2
	tst.w claims.Import.Owner(a2)
	bne.w bad
	move.l d7, d0
	addq.l #1, d0
	move.w d0, claims.Import.Owner(a2)
	moveq #0, d1
	move.w imports.Item.Target(a3), d1
	cmp.l Work.Names(a6), d1
	bhs.w bad
	move.l d1, d0
	lsr.l #3, d0
	movea.l Work.Imported+memory.Block.Pointer(a6), a0
	adda.l d0, a0
	bset d1, (a0)
	addq.l #1, d1
	move.w d1, claims.Import.Provider(a2)
	move.w imports.Item.MapRows(a3), d0
	move.w d0, claims.Import.Rows(a2)
	move.w Work.Rows(a6), d1
	not.w d1
	and.w d1, d0
	bne.w bad
	addq.l #1, Work.Copied(a6)
	moveq #0, d6
	move.w imports.Item.Next(a3), d6
	bra.w item
nextOwner
	addq.l #1, d7
	bra.w owner
complete
	move.l Work.Imports(a6), d0
	cmp.l Work.Copied(a6), d0
	bne.w bad
	movea.l Work.Claims(a6), a0
	move.l d0, claims.State.ImportCount(a0)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; copyImports

; Each seek invalidates its borrowed record pointer. Consume all scalar fields
; before advancing; no row or source pointer is retained in completed claims.
scanControls	.block
	clr.l Work.Cursor(a6)
next
	movea.l Work.View(a6), a0
	move.l Work.Cursor(a6), d1
	cmp.l views.Frame.Bytes(a0), d1
	beq.w good
	jsr views.seek
	bne.w bad
	cmpi.l #source.RECORD_HEADER_BYTES, d2
	blo.w bad
	moveq #0, d7
	move.b source.RecordHeader.Length(a1), d7
	addq.l #1, d7
	cmpi.l #source.RECORD_HEADER_BYTES, d7
	blo.w bad
	cmp.l d2, d7
	bhi.w bad
	add.l d7, Work.Cursor(a6)
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a1)
	beq.w next
	cmpi.l #source.LayoutRecord.Opcode+1, d7
	blo.w bad
	moveq #0, d6
	move.b source.LayoutRecord.Opcode(a1), d6
	cmpi.b #source.LAYOUT_LOGICAL_SECTION, d6
	beq.w logical
	cmpi.b #source.LAYOUT_PENDING_LOGICAL, d6
	beq.w logical
	cmpi.b #source.LAYOUT_CONCRETE_SECTION, d6
	beq.w concrete
	cmpi.b #source.LAYOUT_PENDING_CONCRETE, d6
	bne.w next
concrete
	cmpi.l #source.CONCRETE_SECTION_BYTES, d7
	bne.w bad
	moveq #0, d6
	bra.w section
logical
	cmpi.l #source.LOGICAL_SECTION_BYTES, d7
	bne.w bad
	moveq #1, d6
section
	moveq #0, d5
	move.b source.ConcreteSection.Slot(a1), d5
	movea.l Work.Claims(a6), a4
	cmp.w claims.State.SlotCount(a4), d5
	bhs.w bad
	moveq #0, d4
	move.b source.ConcreteSection.Kind(a1), d4
	cmpi.w #1, d4
	blo.w bad
	cmpi.w #3, d4
	bhi.w bad
	lea claims.State.Kinds(a4), a0
	tst.b 0(a0, d5.l)
	beq.w firstKind
	cmp.b 0(a0, d5.l), d4
	bne.w bad
firstKind
	move.b d4, 0(a0, d5.l)
	tst.w d6
	bne.w logicalSources
	moveq #0, d6
	move.w source.ConcreteSection.Owner(a1), d6
	beq.w next
	subq.l #1, d6
	cmp.l Work.Names(a6), d6
	bhs.w bad
	move.l d6, d0
	lsr.l #3, d0
	movea.l Work.Imported+memory.Block.Pointer(a6), a0
	adda.l d0, a0
	btst d6, (a0)
	bne.w next
	addq.l #1, d6
	movea.l Work.Sections(a6), a0
	movea.l Work.Scope(a6), a1
	moveq #0, d0
	move.l d5, d0
	add.l d0, d0
	lea sections.SLOT_NAMES(a0), a2
	move.w 0(a2, d0.l), d0
	jsr sections.matchingSlots
	bne.w bad
	and.l claims.State.Logical(a4), d1
	and.l claims.State.Concrete(a4), d1
	move.l Work.Imports(a6), d7
	movea.l claims.State.Imports+memory.Block.Pointer(a4), a0
importDefault
	tst.l d7
	beq.w next
	cmp.w claims.Import.Owner(a0), d6
	bne.w advanceImport
	or.l d1, claims.Import.Defaults(a0)
advanceImport
	adda.w #claims.IMPORT_BYTES, a0
	subq.l #1, d7
	bra.w importDefault
logicalSources
	moveq #0, d6
	move.w source.ConcreteSection.Owner(a1), d6
	moveq #0, d7
	lea claims.State.Maps(a4), a0
	lea Work.Sources(a6), a1
sourceMap
	cmp.w claims.State.MapCount(a4), d7
	bhs.w next
	cmp.w claims.Map.Provider(a0), d6
	bne.w advanceMap
	move.l claims.Map.Sources(a0), d0
	btst d5, d0
	beq.w advanceMap
	move.l (a1), d0
	bset d5, d0
	move.l d0, (a1)
advanceMap
	adda.w #claims.MAP_BYTES, a0
	addq.l #4, a1
	addq.w #1, d7
	bra.w sourceMap

good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; scanControls

copyMaps	.block
	movea.l Work.Sections(a6), a5
	movea.l Work.Claims(a6), a4
	moveq #0, d7
next
	cmp.w claims.State.MapCount(a4), d7
	bhs.w good
	move.l d7, d0
	mulu.w #sections.MAP_BYTES, d0
	lea sections.MAPS(a5), a3
	adda.l d0, a3
	move.l d7, d0
	mulu.w #claims.MAP_BYTES, d0
	lea claims.State.Maps(a4), a2
	adda.l d0, a2
	move.w sections.Map.Owner(a3), claims.Map.Owner(a2)
	move.w sections.Map.Module(a3), claims.Map.Provider(a2)
	tst.w claims.Map.Owner(a2)
	beq.w bad
	moveq #0, d0
	move.w claims.Map.Owner(a2), d0
	cmp.l Work.Names(a6), d0
	bhi.w bad
	move.w claims.Map.Provider(a2), d0
	beq.w bad
	cmp.l Work.Names(a6), d0
	bhi.w bad
	moveq #0, d6
	move.w sections.Map.Concrete(a3), d6
	cmp.w claims.State.SlotCount(a4), d6
	bhs.w bad
	move.w d6, claims.Map.Target(a2)
	move.l claims.State.Concrete(a4), d0
	btst d6, d0
	beq.w bad
	; Rust keeps SectionState.logical once this exact name opens logically.
	; Explicit maps require a nonlogical target; implicit defaults are separate.
	move.l claims.State.Logical(a4), d0
	btst d6, d0
	bne.w bad
	movea.l a5, a0
	movea.l Work.Scope(a6), a1
	moveq #0, d0
	move.w sections.Map.Logical(a3), d0
	jsr sections.matchingSlots
	bne.w bad
	and.l claims.State.Logical(a4), d1
	beq.w bad  ; preparation still requires each map source declaration
	move.l d1, claims.Map.Sources(a2)

nextMap
	addq.l #1, d7
	bra.w next
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; copyMaps

; Only declarations in this map's provider contribute source slots. Folded
; spelling itself remains owned by matchingSlots; kinds stay exact-slot facts.
validateMaps	.block
	movea.l Work.Claims(a6), a4
	moveq #0, d7
next
	cmp.w claims.State.MapCount(a4), d7
	bhs.w validateImports
	move.l d7, d0
	mulu.w #claims.MAP_BYTES, d0
	lea claims.State.Maps(a4), a2
	adda.l d0, a2
	moveq #0, d6
	move.w claims.Map.Target(a2), d6
	move.l d7, d0
	lsl.l #2, d0
	lea Work.Sources(a6), a0
	move.l 0(a0, d0.l), d1
	beq.w bad
	move.l d1, claims.Map.Sources(a2)
	lea claims.State.Kinds(a4), a0
	moveq #0, d5
	move.b 0(a0, d6.l), d5
	beq.w bad
	moveq #0, d4
sourceKind
	cmp.w claims.State.SlotCount(a4), d4
	bhs.w nextMap
	btst d4, d1
	beq.w advanceSource
	cmp.b 0(a0, d4.l), d5
	bne.w bad
advanceSource
	addq.l #1, d4
	bra.w sourceKind
nextMap
	addq.w #1, d7
	bra.w next
; Each import's exact row mask must retain the parser's owner/provider grouping,
; even when its symbols will never become reachable.
validateImports
	movea.l claims.State.Imports+memory.Block.Pointer(a4), a1
	move.l claims.State.ImportCount(a4), d7
nextImport
	tst.l d7
	beq.w done
	moveq #0, d6
	move.w claims.Import.Rows(a1), d6
	moveq #0, d5
	lea claims.State.Maps(a4), a0
nextRow
	cmp.w claims.State.MapCount(a4), d5
	bhs.w advanceImport
	btst d5, d6
	beq.w advanceRow
	move.w claims.Map.Owner(a0), d0
	cmp.w claims.Import.Owner(a1), d0
	bne.w bad
	move.w claims.Map.Provider(a0), d0
	cmp.w claims.Import.Provider(a1), d0
	bne.w bad
advanceRow
	addq.w #1, d5
	adda.w #claims.MAP_BYTES, a0
	bra.w nextRow
advanceImport
	adda.w #claims.IMPORT_BYTES, a1
	subq.l #1, d7
	bra.w nextImport
done
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; validateMaps
	.endsection
	.endmodule
