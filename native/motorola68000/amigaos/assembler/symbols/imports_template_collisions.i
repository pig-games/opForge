; @opforge-owner: opforge.assembler.symbols.imports
; Completed local template claims checked against ordinary import routes.
	.priv
; A1=import item. CCR Z for a whole qualified import. Preserve registers.
checkWholeQualifiedImport	.block
	tst.w Item.Unqualified(a1)
	bne.w done
	tst.w Item.Selected(a1)
done
	rts
	.bend  ; checkWholeQualifiedImport

; A1=matched alias item,A2/D6=relative spelling,D5=alias length.
; Whole aliases admit the complete tail. Selected aliases admit only one of
; their declared leaves. Canonical full paths are checked separately.
checkTemplateAliasSelection	.block
	movem.l d1-d3/d7/a0-a2, -(sp)
	moveq #0, d7
	move.w Item.Selected(a1), d7
	beq.w whole
	move.l d6, d3
	sub.l d5, d3
	subq.l #1, d3
	bls.w absent
	lea 1(a2, d5.l), a2
	suba.w #layout.NAME_BYTES, sp
selected
	tst.w d7
	beq.w missing
	move.l d7, d0
	subq.l #1, d0
	mulu.w #SELECTION_BYTES, d0
	movea.l SELECTIONS_POINTER(a4), a1
	adda.l d0, a1
	move.w Selection.Next(a1), d7
	tst.w Selection.StatementOnly(a1)
	bne.w selected
	moveq #0, d0
	move.w Selection.Name(a1), d0
	subq.l #1, d0
	movea.l sp, a1
	bsr.w entryLeaf
	bne.w missing
	cmp.l d3, d0
	bne.w selected
	bsr.w prefixEqual
	bne.w selected
	bra.w release
missing
	moveq #1, d0
release
	adda.w #layout.NAME_BYTES, sp
	bra.w done
whole
	tst.w Item.Unqualified(a1)
	beq.w matched
absent
	moveq #1, d0
	bra.w done
matched
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/d7/a0-a2
	tst.l d0
	rts
	.bend  ; checkTemplateAliasSelection

; A3=resident template declaration,D7=its index,A6=scope,A0=canonical lookup.
; D0/CCR=0 collision, 1 unavailable, 2 no collision; others preserved.
; The synthetic entry borrows the completed import table, not scope Current.
checkTemplateClaim	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l a0, a5
	tst.w COUNT(a4)
	beq.w absent
	moveq #0, d0
	move.w records.Entry.TemplateModule(a3), d0
	beq.w absent
	subq.w #1, d0
	add.w d0, d0
	tst.w layout.MODULE_STATE+modules.State.Selection(a6)
	beq.w selected
	movea.l layout.MODULE_STATE+modules.FLAGS_POINTER(a6), a0
	adda.l d0, a0
	btst #4, 1(a0)
	beq.w absent
selected
	cmp.l HEADS+memory.Block.Used(a4), d0
	bhs.w absent
	movea.l HEADS_POINTER(a4), a0
	tst.w 0(a0, d0.l)
	beq.w absent
	suba.w #layout.NAME_BYTES*2+records.ENTRY_BYTES, sp
	movea.l sp, a1
	movea.l a3, a0
	moveq #records.ENTRY_BYTES/4-1, d1
copyEntry
	move.l (a0)+, (a1)+
	dbra d1, copyEntry
	movea.l sp, a3
	move.w records.Entry.TemplateModule(a3), records.Entry.Owner(a3)
	move.w #records.TEMPLATE_PROXY, records.Entry.Flags(a3)
	clr.w records.Entry.Leaf(a3)
	moveq #0, d6
	move.w records.Entry.Length(a3), d6
	move.l records.Entry.Name(a3), d0
	move.l d6, d1
	lea layout.LEXICAL_STATE(a6), a0
	lea records.ENTRY_BYTES(sp), a1
	jsr lexical.copyName
	bne.w release
	moveq #0, d0
	move.w records.Entry.Owner(a3), d0
	subq.w #1, d0
	lea records.ENTRY_BYTES+layout.NAME_BYTES(sp), a1
	bsr.w entryName
	bne.w release
	move.l d0, d5
	addq.l #1, d5
	cmp.l d6, d5
	bhs.w unrelated
	lea records.ENTRY_BYTES(sp), a2
	cmpi.b #'.', -1(a2, d5.l)
	bne.w unrelated
	bsr.w prefixEqual
	bne.w unrelated
	adda.l d5, a2
	sub.l d5, d6
	movea.l a2, a0
	move.l d6, d1
findQualifier
	cmpi.b #'.', (a0)+
	beq.w qualified
	subq.l #1, d1
	bne.w findQualifier
	bsr.w checkUnqualifiedTemplateClaim
	bra.w release
qualified
	moveq #1<<RESOLVE_TEMPLATE_CHECK_BIT, d0
	bsr.w resolveMode
	bra.w release
unrelated
	moveq #TEMPLATE_EXPORT_ABSENT, d0
release
	adda.w #layout.NAME_BYTES*2+records.ENTRY_BYTES, sp
	bra.w done
absent
	moveq #TEMPLATE_EXPORT_ABSENT, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; checkTemplateClaim

; A2/D6=a bare module-level leaf,A3=synthetic origin,D7=resident index.
; The existing selection resolver prefers direct selected names over wildcard.
; Only the canonical template namespace can establish a declaration conflict.
checkUnqualifiedTemplateClaim	.block
	move.l a5, -(sp)
	subq.l #4, sp
	clr.b (sp)
	move.l d7, d0
	add.w layout.State.Base(a6), d0
	move.w d0, 1(sp)
	clr.b 3(sp)
	movea.l sp, a5
	moveq #0, d7
	move.w records.Entry.Owner(a3), d7
	moveq #0, d4
	bsr.w selectedWithProvider
	addq.l #4, sp
	movea.l (sp)+, a5
	tst.l d0
	bne.w done
	tst.w d4
	beq.w absent
	cmpi.w #$ffff, d4
	beq.w wildcard
	moveq #0, d0
	move.w d4, d0
	subq.l #1, d0
	move.l d1, d4
	suba.w #layout.NAME_BYTES, sp
	movea.l sp, a1
	bsr.w entryName
	bne.w selectedDone
	bsr.w probeQualifiedTemplateExport
selectedDone
	adda.w #layout.NAME_BYTES, sp
	cmpi.l #TEMPLATE_EXPORT_ABSENT, d0
	bne.w done
wildcard
	bsr.w wildcardTemplateTarget
	bra.w done
absent
	moveq #TEMPLATE_EXPORT_ABSENT, d0
done
	tst.l d0
	rts
	.bend  ; checkUnqualifiedTemplateClaim

; A0/D0=canonical key,D4=authorized provider index+1,A5=resident lookup,
; A6=scope. D0/status as checkTemplateClaim; other registers kept.
probeQualifiedTemplateExport	.block
	movem.l d1-d3/a0-a3, -(sp)
	move.l d0, d3
	movea.l a0, a3
	movea.l a6, a1
	jsr (a5)
	tst.w d1
	beq.w stored
	moveq #0, d0
	move.w d1, d0
	sub.w layout.State.Base(a6), d0
	bcs.w stored
	suba.w #records.ENTRY_BYTES, sp
	movea.l sp, a1
	lea layout.LEXICAL_STATE(a6), a0
	jsr lexical.readEntry
	bne.w release
	cmp.w records.Entry.TemplateModule(a1), d4
	bne.w releaseForStored
	btst #records.TEMPLATE_DECLARED_BIT, records.Entry.TemplateFlags+1(a1)
	beq.w releaseForStored
	moveq #TEMPLATE_EXPORT_ABSENT, d0
	btst #records.TEMPLATE_PUBLIC_BIT, records.Entry.TemplateFlags+1(a1)
	beq.w release
	moveq #0, d0
release
	adda.w #records.ENTRY_BYTES, sp
	bra.w done
releaseForStored
	adda.w #records.ENTRY_BYTES, sp
stored
	movea.l layout.State.DependencyTemplateProbe(a6), a2
	cmpa.w #0, a2
	beq.w absent
	movea.l a2, a1
	movea.l a3, a0
	move.l d3, d0
	move.l d4, d1
	moveq #0, d2  ; ordinary templates only
	movea.l layout.State.DependencyContext(a6), a2
	jsr (a1)
	bra.w done
absent
	moveq #TEMPLATE_EXPORT_ABSENT, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; probeQualifiedTemplateExport
