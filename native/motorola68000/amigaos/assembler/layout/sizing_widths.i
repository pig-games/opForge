; Width memo for a frozen stream in one package lease. The complete opcode
; and operand subview is identified by its offset and length in that stream.
; No page pointers, scalar values, selected rows or output bytes are retained.
WidthSlot	.struct
Offset	.long ?
Bytes	.word ?
Width	.word ?  ; zero is empty
.endstruct
WIDTH_SLOT_BYTES = WidthSlot.Width+2
WIDTH_SLOTS = 32768

; A5=frame, A6=context, after scalar restore. Keep all registers. Only
; provision on the first replay. Allocation failure or a package switch
; disables reuse for the remaining rounds.
beginSizingWidths	.block
	cmpi.w #1, SizingRounds
	bne.w done
	tst.w Session+session.State.Growing
	bne.w done
	tst.l Frame.Acquisition(a5)
	bne.w done
	movem.l d0-d1/a0, -(sp)
	movea.l pkg.Context.Package(a6), a0
	move.l pkg.Header.StatePlan(a0), d0
	beq.w admit
	tst.w state.Header.Actions(a0, d0.l)
	bne.w skip
admit
	lea SizingWidths, a0
	move.l #WIDTH_SLOTS*WIDTH_SLOT_BYTES, d0
	moveq #0, d1
	jsr memory.tryOptionalFast
skip
	movem.l (sp)+, d0-d1/a0
done
	rts
	.bend  ; beginSizingWidths

; Keep all registers. Drop the table before emission or changing packages.
releaseSizingWidths	.block
	move.l a0, -(sp)
	lea SizingWidths, a0
	jsr memory.release
	movea.l (sp)+, a0
	rts
	.bend  ; releaseSizingWidths

; As encoding.encode, but D0=-1 with D1=proven extent on a sizing hit.
; No borrowed result exists on a hit. Misses retain the normal return ABI.
sizingInstruction	.block
	.MEMORY_COUNTER_INC WidthQueries
	movem.l d3-d5/a3, -(sp)
	move.l a0, d3
	sub.l Session+session.State.Base, d3
	move.l a1, d4
	sub.l a0, d4
	; One slot per 8 stream bytes. Form the aligned byte offset directly.
	move.l d3, d5
	andi.l #(WIDTH_SLOTS-1)*WIDTH_SLOT_BYTES, d5
	movea.l SizingWidths+memory.Block.Pointer, a3
	adda.l d5, a3
	cmp.l WidthSlot.Offset(a3), d3
	bne.w miss
	; Prepared operand size is byte bounded. Compare the entire subview.
	cmp.w WidthSlot.Bytes(a3), d4
	bne.w miss
	tst.w WidthSlot.Width(a3)
	beq.w miss
	.MEMORY_COUNTER_INC WidthHits
	moveq #0, d1
	move.w WidthSlot.Width(a3), d1
	moveq #-1, d0
	bra.w done
miss
	st encoding.SizingIndependent
	jsr encoding.encode
	tst.b encoding.SizingIndependent
	sf encoding.SizingIndependent
	beq.w done
	tst.l d0
	bne.w done
	tst.w encoding.Result.Unresolved(a0)
	bne.w done
	tst.w encoding.Result.Vm+execution.Result.PositionDependent(a0)
	bne.w done
	tst.w encoding.Result.Vm+execution.Result.PositionProofCount(a0)
	bne.w done
	tst.w encoding.Result.Vm+execution.Result.FixupCount(a0)
	bne.w done
	.MEMORY_COUNTER_INC WidthStores
	move.l d3, WidthSlot.Offset(a3)
	move.w d4, WidthSlot.Bytes(a3)
	move.w d1, WidthSlot.Width(a3)
done
	movem.l (sp)+, d3-d5/a3
	tst.l d0
	rts
	.bend  ; sizingInstruction
