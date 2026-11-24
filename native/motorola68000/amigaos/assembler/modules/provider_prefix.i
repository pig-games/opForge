; Hash registered path IDs to append-only Module rows.
PREFIX_LINK_BYTES = 4
PREFIX_ROW_TO_LINK_SHIFT = 2  ; 16-byte Module rows and 4-byte links
PREFIX_BUCKET_BYTES = 256*PREFIX_LINK_BYTES
PREFIX_MAX_BYTES = PREFIX_BUCKET_BYTES+MODULE_LIMIT*PREFIX_LINK_BYTES

; D0=path ID. Return bucket byte offset. D1 scratch.
prefixBucket	.block
	move.l d0, d1
	lsr.l #8, d1
	eor.l d1, d0
	andi.l #255, d0
	lsl.l #2, d0
	rts
	.bend  ; prefixBucket

; A6=State. Rebuild for a new registration generation. A failed allocation
; leaves the caller's ordered numeric scan available.
prefixPrepare	.block
	movem.l d1/d6-d7/a0-a3, -(sp)
	move.l State.Modules+memory.Block.Used(a6), d7
	cmp.l State.PrefixGeneration(a6), d7
	beq.w good
	cmp.l State.PrefixAttempt(a6), d7
	beq.w done
	move.l d7, State.PrefixAttempt(a6)
	clr.l State.PrefixGeneration(a6)
	move.l d7, d0
	lsr.l #PREFIX_ROW_TO_LINK_SHIFT, d0
	addi.l #PREFIX_BUCKET_BYTES, d0
	move.l #PREFIX_MAX_BYTES, d1
	lea State.PrefixIndex(a6), a0
	jsr memory.reserveBounded
	bne.w done
	movea.l State.PrefixIndex+memory.Block.Pointer(a6), a3
	movea.l a3, a0
	move.w #PREFIX_BUCKET_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	; Reverse insertion keeps the first registration on equal paths.
	move.l d7, d6
	movea.l State.Modules+memory.Block.Pointer(a6), a2
	adda.l d6, a2
row
	subi.l #MODULE_BYTES, d6
	suba.w #MODULE_BYTES, a2
	.HOTSPOT_COUNT HOTSPOT_PROVIDER_PREFIX_ROWS, #1
	move.l Module.Path(a2), d0
	bsr.w prefixBucket
	move.l d6, d1
	lsr.l #PREFIX_ROW_TO_LINK_SHIFT, d1
	lea PREFIX_BUCKET_BYTES(a3), a0
	adda.l d1, a0
	move.l 0(a3, d0.l), (a0)
	move.l d6, d1
	addq.l #1, d1
	move.l d1, 0(a3, d0.l)
	tst.l d6
	bne.w row
	move.l d7, State.PrefixGeneration(a6)
good
done
	movem.l (sp)+, d1/d6-d7/a0-a3
	rts
	.bend  ; prefixPrepare

; D0=query path,A4=scope,A6=State. D0/CCR=status,D3=provider and D4=prefix
; bytes (both zero on miss). Only strict component ancestors can provide it.
prefixFind	.block
	movem.l d1-d2/d5-d7/a0-a3, -(sp)
	moveq #0, d3
	moveq #0, d4
	move.l State.Modules+memory.Block.Used(a6), d7
	beq.w good
	move.l d0, d5
	bsr.w prefixPrepare
	lea layout.LEXICAL_STATE(a4), a0
	move.l d5, d0
	jsr lexical.parent
	bne.w done
boundary
	move.l d1, d5
	beq.w good
	move.l d5, d0
	jsr lexical.parent
	bne.w done
	tst.l d2
	beq.w good
	movea.l d1, a1
	cmp.l State.PrefixGeneration(a6), d7
	bne.w scan
	move.l d5, d0
	bsr.w prefixBucket
	movea.l State.PrefixIndex+memory.Block.Pointer(a6), a3
	move.l 0(a3, d0.l), d6
candidate
	tst.l d6
	beq.w nextBoundary
	subq.l #1, d6
	movea.l State.Modules+memory.Block.Pointer(a6), a2
	adda.l d6, a2
	.HOTSPOT_COUNT HOTSPOT_PROVIDER_PREFIX_ROWS, #1
	cmp.l Module.Path(a2), d5
	beq.w selected
	lsr.l #PREFIX_ROW_TO_LINK_SHIFT, d6
	addi.l #PREFIX_BUCKET_BYTES, d6
	move.l 0(a3, d6.l), d6
	bra.w candidate
scan
	movea.l State.Modules+memory.Block.Pointer(a6), a2
	move.l d7, d6
next
	.HOTSPOT_COUNT HOTSPOT_PROVIDER_PREFIX_ROWS, #1
	cmp.l Module.Path(a2), d5
	beq.w selected
	adda.w #MODULE_BYTES, a2
	subi.l #MODULE_BYTES, d6
	bne.w next
nextBoundary
	move.l a1, d1
	bra.w boundary
selected
	move.l Module.Stored(a2), d3
	move.l Module.Length(a2), d4
	move.l Module.Local(a2), State.Demand+scope.DemandFrame.Module(a6)
	move.l Module.Local(a2), State.ResolveModule(a6)
	move.l Module.Local(a2), State.FallbackModule(a6)
good
	moveq #OK, d0
done
	movem.l (sp)+, d1-d2/d5-d7/a0-a3
	tst.l d0
	rts
	.bend  ; prefixFind
