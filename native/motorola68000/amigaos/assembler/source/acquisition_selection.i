; @opforge-owner: opforge.assembler.source.acquisition
; Preparation-only selection of one requested module in a discovered file.
; Sibling source is scanned only for literal module boundaries. No source text
; survives preparation, and selected lines still use the normal binary frontend.

; D0=1 lower this line, 0 skip it, -1 invalid duplicate selection. Other
; registers preserved. SelectionBytes=0 leaves entry/explicit-order files alone.
selectLine	.block
	tst.l State.SelectionDerived(a6)
	bne.w lower
	tst.l State.SelectionBytes(a6)
	beq.w lower
	movem.l d1-d5/a0-a3, -(sp)
	movea.l State.Line(a6), a0
	move.l State.LineUsed(a6), d0
	jsr declarations.scan
	tst.l d0
	beq.w skip  ; active whitespace-only lines remain absent from capture
	cmpi.l #1, State.SelectionState(a6)
	beq.w active
	cmpi.l #declarations.OPEN, d0
	bne.w skip
	movea.l a1, a3
	move.l d1, d5
	cmp.l State.SelectionBytes(a6), d5
	bne.w skip
	movea.l State.SelectionName(a6), a2
compare
	moveq #0, d1
	move.b (a3)+, d1
	bsr.w foldSelectionByte
	move.b d1, d2
	moveq #0, d1
	move.b (a2)+, d1
	bsr.w foldSelectionByte
	cmp.b d1, d2
	bne.w skip
	subq.l #1, d5
	bne.w compare
	tst.l State.SelectionState(a6)
	bne.w invalid
	move.l #1, State.SelectionState(a6)
	bra.w ordinary
active
	cmpi.l #declarations.CLOSE, d0
	bne.w ordinary
	move.l #2, State.SelectionState(a6)
ordinary
	moveq #1, d0
	bra.w done
skip
	moveq #0, d0
	bra.w done
invalid
	moveq #-1, d0
done
	movem.l (sp)+, d1-d5/a0-a3
	rts
lower
	moveq #1, d0
	rts
	.bend  ; selectLine

; D1=ASCII byte; fold spelling only. Other registers preserved.
foldSelectionByte	.block
	cmpi.b #'A', d1
	blo.w done
	cmpi.b #'Z', d1
	bhi.w done
	addi.b #32, d1
done
	rts
	.bend  ; foldSelectionByte
