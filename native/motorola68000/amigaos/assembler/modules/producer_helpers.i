; D1=retained module index+1 matching Attempt.DependencyName, no insertion.
findGlobalModule	.block
	movem.l d2-d7/a0-a6, -(sp)
	movem.l a0, -(sp)
	movea.l Attempt.Session(a5), a0
	movea.l Session.RootScope(a0), a6
	movea.l (sp)+, a0
	moveq #0, d7
	move.w layout.State.Count(a6), d7
	moveq #0, d6
next
	cmp.l d7, d6
	bhs.w bad
	move.l d6, d0
	add.l d0, d0
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a0
	move.w 0(a0, d0.l), d0
	andi.w #modules.MODULE_ID, d0
	beq.w advance
	lea layout.LEXICAL_STATE(a6), a0
	lea Attempt.Entry(a5), a1
	move.l d6, d0
	jsr lexical.readEntry
	bne.w bad
	moveq #0, d1
	move.w records.Entry.Length(a1), d1
	cmp.l Attempt.DependencyBytes(a5), d1
	bne.w advance
	move.l records.Entry.Name(a1), d0
	lea Attempt.CompareName(a5), a1
	jsr lexical.copyName
	bne.w bad
	lea Attempt.DependencyName(a5), a0
	lea Attempt.CompareName(a5), a1
	move.l Attempt.DependencyBytes(a5), d2
compare
	move.b (a0)+, d0
	bsr.w fold
	move.b d0, d3
	move.b (a1)+, d0
	bsr.w fold
	cmp.b d3, d0
	bne.w advance
	subq.l #1, d2
	bne.w compare
	move.l d6, d1
	addq.l #1, d1
	moveq #0, d0
	bra.w done
advance
	addq.l #1, d6
	bra.w next
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; findGlobalModule
fold	.block
	cmpi.b #'A', d0
	blo.w done
	cmpi.b #'Z', d0
	bhi.w done
	addi.b #32, d0
done
	rts
	.bend  ; fold
