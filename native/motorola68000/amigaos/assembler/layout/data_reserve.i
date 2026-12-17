; @opforge-owner: opforge.assembler.layout.assembly
; Shared byte reservations. Included inside the assembly output owner so flat
; gaps, initialized section padding and BSS extents use its existing lifecycle.
; D0=validated u32 byte count,A2=Context. D0/CCR=status; others preserved.
reserveDataBytes	.block
	movem.l d1-d2/a0-a1, -(sp)
	move.l pkg.Context.Pc(a2), d1
	add.l d0, d1
	bcs.w bad
	movea.l pkg.Context.Package(a2), a0
	cmp.l pkg.Header.MaxAddress(a0), d1
	bhi.w bad  ; the resulting next PC must remain in the address domain
	lea SectionState, a0
	tst.w sections.State.Mode(a0)
	beq.w flat
	cmpi.w #sections.KIND_BSS, sections.State.ActiveKind(a0)
	bne.w initialized
	bsr.w reserveSectionBytes
	bra.w done
initialized
	bsr.w emitGap
	bra.w done
flat
	; Materialize internal holes only when a subsequent initialized emission
	; arrives. Leading and trailing reservations remain outside the artifact.
	movea.l Session+session.State.Frame, a0
	tst.l Frame.Used(a0)
	beq.w flatPc
	add.l d0, PendingFlatGap
	bcs.w bad
flatPc
	move.l d1, pkg.Context.Pc(a2)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; reserveDataBytes

ASSET_CHUNK = 16384
ASSET_BLOCK = memory.Block.Used+4
; A0=validated extent, D1=logical byte count, A2=Context. D0/CCR=status.
; The sizing pass needs only geometry. Consume the returned read-only A1
; before the next request. Disk and split reads use the bounded scratch.
emitExtent	.block
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w transfer
	suba.l a0, a0
	move.l d1, d0
	bra.w emitBytes
transfer
	movem.l d1-d5/a0-a4, -(sp)
	suba.w #ASSET_BLOCK, sp
	move.l source.BinaryExtent.Offset(a0), d4
	move.l d1, d5
	movea.l sp, a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	movea.l Session+session.State.Frame, a3
	movea.l Frame.AssetRead(a3), a4
	cmpa.l #0, a4
	beq.w fail
	move.l #ASSET_CHUNK, d0
	jsr memory.reserveExact
	bne.w fail
next
	move.l #ASSET_CHUNK, d2
	cmp.l d2, d5
	bhs.w ready
	move.l d5, d2
ready
	movea.l Frame.AssetContext(a3), a0
	movea.l memory.Block.Pointer(sp), a1
	move.l d4, d1
	jsr (a4)
	bne.w fail
	movea.l a1, a0
	move.l d2, d0
	bsr.w emitBytes
	bne.w fail
	add.l d2, d4
	sub.l d2, d5
	bne.w next
	moveq #0, d0
	bra.w done
fail
	moveq #1, d0
done
	movea.l sp, a0
	jsr memory.release
	adda.w #ASSET_BLOCK, sp
	movem.l (sp)+, d1-d5/a0-a4
	tst.l d0
	rts
	.bend  ; emitExtent
