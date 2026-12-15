; @opforge-owner: opforge.packages.source_translation
	.pub
; A0/D0=physical spelling/bytes, A1=active package, D1.w=active.
; Return D0/CCR=0 for ordinary lines, 1 for an active directory
; declaration, 2 for a skipped one, -1 for malformed syntax. Preserve
; other registers. The assign is syntax only and never becomes a path.
searchDirective	.block
	movem.l d1-d5/a0-a4, -(sp)
	move.w d1, d5
	movea.l a1, a4
	movea.l a0, a2
	lea 0(a0, d0.l), a3
	bsr.w nextWord
	cmpi.l #6, d0
	bne.w ordinary
	lea Keyword(pc), a1
	bsr.w findByTable
	beq.w ordinary
	movea.l a4, a0
	jsr profileImport.family
	bne.w ordinary
	tst.w d5
	beq.w skipped
	bsr.w skip
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #34, (a2)+
	bne.w bad
	moveq #':', d4
component
	movea.l a2, a0
scan
	cmpa.l a3, a2
	bhs.w bad
	cmp.b (a2)+, d4
	bne.w scan
	move.l a2, d0
	sub.l a0, d0
	subq.l #1, d0
	bsr.w insnIdent
	bne.w bad
	moveq #'/', d4
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #34, (a2)
	bne.w component
	addq.l #1, a2
	bsr.w skip
	cmpa.l a3, a2
	bhs.w accepted
	cmpi.b #';', (a2)
	bne.w bad
accepted
	moveq #1, d0
	bra.w done
skipped
	moveq #2, d0
	bra.w done
bad
	moveq #-1, d0
	bra.w done
ordinary
	moveq #0, d0
done
	movem.l (sp)+, d1-d5/a0-a4
	rts
Keyword	.byte 1, 6, "incdir", 0
	.align 2
	.bend  ; searchDirective
