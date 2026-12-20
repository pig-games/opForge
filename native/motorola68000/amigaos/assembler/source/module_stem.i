; File-derived module name. A0 points to the path, bounded by PATH_BYTES.
; D0 returns the stem length (zero on failure). A1 borrows the pathname
; or, for a digit-leading stem, the caller's STEM_SCRATCH buffer at A6.
	movea.l a0, a2
	suba.l a3, a3
	moveq #0, d1
scanStem
	cmpi.w #PATH_BYTES, d1
	bhs.w stemBad
	moveq #0, d2
	move.b (a0)+, d2
	beq.w stemEnd
	cmpi.b #'/', d2
	beq.w separator
	cmpi.b #':', d2
	beq.w separator
	cmpi.b #'.', d2
	bne.w stemNext
	movea.l a0, a3
	subq.l #1, a3
	bra.w stemNext
separator
	movea.l a0, a2
	suba.l a3, a3
stemNext
	addq.w #1, d1
	bra.w scanStem
stemEnd
	move.l a3, d0
	beq.w stemBad
	move.l a2, d2
	sub.l d2, d0
	ble.w stemBad
	movea.l a2, a1
	cmpi.b #'0', (a1)
	blo.w stemDone
	cmpi.b #'9', (a1)
	bhi.w stemDone
	lea STEM_SCRATCH(a6), a0
	movea.l a0, a1
	move.b #'_', (a0)+
	move.l d0, d1
copyStem
	move.b (a2)+, (a0)+
	subq.l #1, d1
	bne.w copyStem
	clr.b (a0)
	addq.l #1, d0
	bra.w stemDone
stemBad
	moveq #0, d0
stemDone
