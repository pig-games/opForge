; Reached source-section claims over retained numeric import facts.
; @opforge-owner: opforge.assembler.layout.section_claims
	.module opforge.assembler.layout.section_claims
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.source.records as source
	.pub
SLOTS = source.SECTION_CAPACITY
MAP_CAPACITY = source.MAP_CAPACITY
UNMAPPED = $ff
Map	.struct
Owner	.word ?
Provider	.word ?
Sources	.long ?
Target	.word ?
	.endstruct
MAP_BYTES = Map.Target+2
Import	.struct
Owner	.word ?
Provider	.word ?
Rows	.word ?
Reserved	.word ?
Defaults	.long ?  ; compatible same-name concrete slots in a root importer
	.endstruct
IMPORT_BYTES = Import.Defaults+4
State	.struct
SlotCount	.word ?
Logical	.long ?
Concrete	.long ?
MapCount	.word ?
Folded	.res SLOTS
Kinds	.res SLOTS
Destinations	.res SLOTS
Maps	.res MAP_CAPACITY*MAP_BYTES
Imports	.res memory.Block.Used+4
ImportCount	.long ?
	.endstruct
STATE_BYTES = State.ImportCount+4
	.section code, kind=code
	.pub

; A0=State,D1=importer,D2=provider,D3=exact source slot.
; Claim only a reached logical address. Every matching import must cover it.
; D0/CCR=status; others preserved. Destinations publish after all checks.
claim	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l a0, a4
	cmpi.w #SLOTS, State.SlotCount(a4)
	bhi.w bad
	cmpi.l #SLOTS, d3
	bhs.w bad
	cmp.w State.SlotCount(a4), d3
	bhs.w bad
	move.l State.Logical(a4), d0
	btst d3, d0
	beq.w good
	cmpi.w #MAP_CAPACITY, State.MapCount(a4)
	bhi.w bad
	move.l State.ImportCount(a4), d7
	cmpi.l #65535, d7
	bhi.w bad
	move.l d7, d0
	mulu.w #IMPORT_BYTES, d0
	cmp.l State.Imports+memory.Block.Used(a4), d0
	bne.w bad
	cmp.l State.Imports+memory.Block.Capacity(a4), d0
	bhi.w bad
	movea.l State.Imports+memory.Block.Pointer(a4), a1
	tst.l d7
	beq.w good
	move.l a1, d0
	beq.w bad
	add.l State.Imports+memory.Block.Used(a4), d0
	bcs.w bad
	moveq #0, d6
	move.b #UNMAPPED, d6
nextImport
	cmp.w Import.Owner(a1), d1
	bne.w advanceImport
	cmp.w Import.Provider(a1), d2
	bne.w advanceImport
	moveq #0, d5
	lea State.Maps(a4), a2
nextMap
	cmp.w State.MapCount(a4), d5
	bhs.w defaultTarget
	move.w Import.Rows(a1), d0
	btst d5, d0
	beq.w advanceMap
	cmp.w Map.Owner(a2), d1
	bne.w bad
	cmp.w Map.Provider(a2), d2
	bne.w bad
	move.l Map.Sources(a2), d0
	btst d3, d0
	beq.w advanceMap
	moveq #0, d4
	move.w Map.Target(a2), d4
	bra.w target
advanceMap
	adda.w #MAP_BYTES, a2
	addq.w #1, d5
	bra.w nextMap
defaultTarget
	move.l Import.Defaults(a1), d0
	btst d3, d0
	beq.w bad
	move.l d3, d4
target
	cmp.w State.SlotCount(a4), d4
	bhs.w bad
	move.l State.Concrete(a4), d0
	btst d4, d0
	beq.w bad
	lea State.Folded(a4), a3
	cmpi.w #UNMAPPED, d6
	beq.w remember
	move.b 0(a3, d4.l), d0
	cmp.b 0(a3, d6.l), d0
	bne.w bad
remember
	move.l d4, d6
advanceImport
	adda.w #IMPORT_BYTES, a1
	subq.l #1, d7
	bne.w nextImport
	cmpi.w #UNMAPPED, d6
	beq.w good  ; a root's own address has no importing edge
	lea State.Destinations(a4), a1
	lea State.Folded(a4), a2
	moveq #0, d4
	move.b 0(a1, d3.l), d4
	cmpi.w #UNMAPPED, d4
	beq.w collisions
	cmp.w State.SlotCount(a4), d4
	bhs.w bad
	move.b 0(a2, d6.l), d0
	cmp.b 0(a2, d4.l), d0
	bne.w bad
collisions
	move.b 0(a2, d3.l), d0
	cmp.b 0(a2, d6.l), d0
	beq.w publish  ; same-name mappings do not reserve a distinct target
	moveq #0, d5
otherSource
	cmp.w State.SlotCount(a4), d5
	bhs.w publish
	cmp.l d3, d5
	beq.w advanceSource
	moveq #0, d4
	move.b 0(a1, d5.l), d4
	cmpi.w #UNMAPPED, d4
	beq.w advanceSource
	cmp.w State.SlotCount(a4), d4
	bhs.w bad
	move.b 0(a2, d5.l), d0
	cmp.b 0(a2, d4.l), d0
	beq.w advanceSource
	move.b 0(a2, d6.l), d0
	cmp.b 0(a2, d4.l), d0
	beq.w bad
advanceSource
	addq.l #1, d5
	bra.w otherSource
publish
	move.b d6, 0(a1, d3.l)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; claim

; A0=completed claims,A1=SLOTS destination bytes. After all conflict checks,
; project exact-slot routing for layout. Case-only renames retain independent
; storage, while exact same-slot reopening resumes that slot's existing extent.
; D0/CCR=status. Other registers preserved.
project	.block
	movem.l d1-d3/a0-a3, -(sp)
	cmpi.w #SLOTS, State.SlotCount(a0)
	bhi.w bad
	lea State.Folded(a0), a2
	lea State.Destinations(a0), a3
	moveq #0, d1
next
	moveq #0, d2
	move.b (a3)+, d2
	cmpi.w #UNMAPPED, d2
	beq.w store
	cmp.w State.SlotCount(a0), d2
	bhs.w bad
	cmp.w d1, d2
	beq.w store
	move.b 0(a2, d1.l), d3
	cmp.b 0(a2, d2.l), d3
	bne.w store
	move.b #UNMAPPED, d2
store
	move.b d2, (a1)+
	addq.w #1, d1
	cmpi.w #SLOTS, d1
	blo.w next
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; project

; A0=zero/live State. Release only its import facts, preserving CCR/registers.
release	.block
	move.w ccr, -(sp)
	movem.l d0/a0, -(sp)
	clr.l State.ImportCount(a0)
	lea State.Imports(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movem.l (sp)+, d0/a0
	move.w (sp)+, ccr
	rts
	.bend  ; release
	.endsection
	.endmodule
