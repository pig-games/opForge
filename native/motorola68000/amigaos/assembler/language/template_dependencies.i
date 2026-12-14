; @opforge-owner: opforge.assembler.language.templates
	.pub
; A0=template session, A1=caller scope. Copy the enclosing declaration's
; module for one generated row. Leave value lookup and module activity alone.
; D0/CCR=status, other registers preserved. No descriptor borrow survives.
bodyOwner	.block
	movem.l d1-d3/a0-a4, -(sp)
	movea.l a1, a4
	clr.w layout.State.TemplateOwner(a4)
	moveq #0, d0
	move.w State.Depth(a0), d0
	cmp.w State.Floor(a0), d0
	bls.w good
	subq.w #1, d0
	mulu.w #FRAME_BYTES, d0
	lea FRAMES(a0), a1
	adda.l d0, a1
	bsr.w frameDefinition
	move.w Def.Kind(a2), d3
	moveq #0, d0
	move.w Def.Name(a2), d0
	sub.w layout.State.Base(a4), d0
	bcs.w good
	cmp.w layout.State.Count(a4), d0
	bhs.w bad
	suba.w #records.ENTRY_BYTES, sp
	lea layout.LEXICAL_STATE(a4), a0
	movea.l sp, a1
	jsr lexical.readEntry
	bne.w release
	move.w records.Entry.TemplateModule(sp), d1
	cmpi.w #KIND_EXTERNAL, d3
	bne.w copy
	move.w records.Entry.StatementModule(sp), d1
copy
	move.w d1, layout.State.TemplateOwner(a4)
release
	adda.w #records.ENTRY_BYTES, sp
	tst.l d0
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a4
	tst.l d0
	rts
	.bend  ; bodyOwner

	.priv
; A4=scope, A6=session, D5=unqualified call. Match the defining module's
; private macro or segment before trying caller-local names and imports.
; D0/CCR=0 and D4=definition index on success. Other registers preserved.
privateHelper	.block
	movem.l d1-d3/d6-d7/a0-a3, -(sp)
	suba.w #records.ENTRY_BYTES, sp
	moveq #0, d0
	move.w d5, d0
	movea.l a4, a0
	jsr scopes.templateKey
	bne.w missing
	move.l d1, d0
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	jsr index.first
candidate
	move.w d1, d7
	beq.w missing
	moveq #0, d4
	move.w d7, d4
	subq.w #1, d4
	move.l d4, d0
	mulu.w #DEF_BYTES, d0
	movea.l DEFS+memory.Block.Pointer(a6), a2
	adda.l d0, a2
	moveq #0, d0
	move.w Def.Name(a2), d0
	sub.w layout.State.Base(a4), d0
	bcs.w next
	cmp.w layout.State.Count(a4), d0
	bhs.w next
	lea layout.LEXICAL_STATE(a4), a0
	movea.l sp, a1
	jsr lexical.readEntry
	bne.w missing
	move.w layout.State.TemplateOwner(a4), d0
	cmp.w records.Entry.TemplateModule(sp), d0
	bne.w next
	btst #records.TEMPLATE_PUBLIC_BIT, records.Entry.TemplateFlags+1(sp)
	bne.w next
	moveq #0, d0
	move.w d5, d0
	moveq #0, d1
	move.w Def.Name(a2), d1
	movea.l a4, a0
	jsr scopes.templateLeafEqual
	beq.w done
next
	move.w d7, d1
	movea.l a6, a0
	adda.l #CANDIDATES, a0
	jsr index.next
	bra.w candidate
missing
	moveq #1, d0
done
	adda.w #records.ENTRY_BYTES, sp
	movem.l (sp)+, d1-d3/d6-d7/a0-a3
	tst.l d0
	rts
	.bend  ; privateHelper
	.pub
