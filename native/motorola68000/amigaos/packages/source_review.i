; @opforge-owner: opforge.packages.source_import
; A0/D0=physical line/bytes (or null at EOF), A1=reader-local fingerprint.
; Check the whole module from its declaration through EOF before replay.
; A renamed file is fine. Never infer provider status from its path.
review	.block
	movem.l d1-d2/a0-a2, -(sp)
	cmpa.l #0, a0
	beq.w eof
	tst.l d0
	beq.w trimmed
	cmpi.b #13, -1(a0,d0.l)
	bne.w trimmed
	subq.l #1, d0
trimmed
	cmpi.l #1, (a1)
	bne.w more
	clr.l (a1)
	cmpi.l #8+MODULE_BYTES, d0
	bne.w good
	lea Declaration(pc), a2
	moveq #8+MODULE_BYTES-1, d1
compare
	cmpm.b (a2)+, (a0)+
	bne.w good
	dbra d1, compare
	move.l #2, (a1)
	lea Declaration(pc), a0
	jsr digest.bytes
	bra.w newline
more
	movem.l 4(a1), d1-d2
	jsr digest.update
newline
	lea LineFeed(pc), a0
	moveq #1, d0
	jsr digest.update
	movem.l d1-d2, 4(a1)
	bra.w good
eof
	cmpi.l #2, (a1)
	bne.w good
	; Synced with support/compat/mot.i by the source profile test.
	cmpi.l #$12fade13, 4(a1)
	bne.w bad
	cmpi.l #$07645f1f, 8(a1)
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	rts
	.bend  ; review
Declaration	.byte ".module compat.mot"
LineFeed	.byte 10
Unverified	.byte "Changed source profile provider", 0
	.align 2
