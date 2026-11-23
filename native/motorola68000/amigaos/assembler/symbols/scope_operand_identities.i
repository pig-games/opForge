; Part of opforge.assembler.symbols.scopes; not an independent module.
; Package register candidates and temporary iterator identities.
; Register meaning is package-owned; this facet only attaches numeric identities.

	.pub

CANDIDATE_MATCHED = 0
CANDIDATE_ABSENT = 1
CANDIDATE_INVALID = 2

; A0=scope,D0=origin source ID,D1=package register ID,D2=qualifier.
; D0/CCR=matched or invalid; other registers preserved. Attach atomically;
; repeated identical candidates succeed, while conflicting candidates reject.
attachRegister	.block
	movem.l d1-d4/a1/a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	cmpi.l #$ffff, d0
	bhi.w bad
	sub.w layout.State.Base(a0), d0
	bcs.w bad
	cmp.w layout.State.Count(a0), d0
	bhs.w bad
	cmpi.l #$ffff, d1
	bhi.w bad
	cmp.w layout.State.Base(a0), d1
	bhs.w bad
	cmpi.l #$ff, d2
	bhi.w bad
	.VIEW_READ a0, d0, a1, ViewFrame.Entry1, a6, bad
	addq.w #1, d1
	swap d1
	lsl.w #8, d2
	or.l d2, d1
	move.l records.Entry.RegisterName(a1), d3
	beq.w attach
	cmp.l d1, d3
	bne.w bad
	bra.w good
attach
	tst.w layout.State.PreviewBinding(a0)
	bne.w good
	move.l d1, records.Entry.RegisterName(a1)
	.VIEW_WRITE a6, a1, bad
good
	moveq #CANDIDATE_MATCHED, d0
	bra.w done
bad
	moveq #CANDIDATE_INVALID, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d1-d4/a1/a6
	tst.l d0
	rts
	.bend  ; attachRegister

; A0=scope,D0=origin ID. D0/CCR=matched,absent or invalid;
; D1/D2=package register ID/qualifier on match. Other registers preserved.
; Package IDs are absent. Source candidates are read without following Target.
registerCandidate	.block
	movem.l d3/a1/a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	cmpi.l #$ffff, d0
	bhi.w bad
	sub.w layout.State.Base(a0), d0
	bcs.w absent
	cmp.w layout.State.Count(a0), d0
	bhs.w bad
	.VIEW_READ a0, d0, a1, ViewFrame.Entry1, a6, bad
	moveq #0, d1
	move.w records.Entry.RegisterName(a1), d1
	beq.w absent
	tst.b records.Entry.RegisterReserved(a1)
	bne.w bad
	subq.w #1, d1
	cmp.w layout.State.Base(a0), d1
	bhs.w bad
	moveq #0, d2
	move.b records.Entry.RegisterQualifier(a1), d2
	moveq #CANDIDATE_MATCHED, d0
	bra.w done
absent
	moveq #CANDIDATE_ABSENT, d0
	bra.w done
bad
	moveq #CANDIDATE_INVALID, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d3/a1/a6
	tst.l d0
	rts
	.bend  ; registerCandidate

; A0/D0=lexical name/bytes,A1=scope state. Probe only active bare values.
; D0/CCR=0 matched,1 absent; D1/D2=temporary ID/zero qualifier on match.
; Other registers preserved. Ordinary source-name binding is unchanged.
probeIterator	.block
	tst.w layout.State.LoopDepth(a1)
	beq.w absent
	movem.l a0-a3, -(sp)
	lea layout.LEXICAL_STATE(a1), a2
	suba.l a3, a3
	moveq #0, d1
	move.w layout.State.Base(a1), d1
	moveq #0, d2
	move.w layout.State.Current(a1), d2
	adda.l #layout.ITERATOR_STATE, a1
	jsr iterators.probe
	movem.l (sp)+, a0-a3
	tst.l d0
	rts
absent
	moveq #1, d0
	rts
	.bend  ; probeIterator
	.priv
; A0=scope state,D0=provisional variable ID. Allocate an unindexed identity
; sharing only immutable spelling bytes. D0/CCR=status,D1=new ID; others kept.
; This identity is never an import proxy, declaration or parent-fallback name.
createIterator	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a6
	.VIEW_ENTER a6
	sub.w layout.State.Base(a6), d0
	bcs.w bad
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	move.l d0, d6
	moveq #0, d7
	move.w layout.State.Count(a6), d7
	moveq #0, d1
	move.w layout.State.Base(a6), d1
	add.l d7, d1
	cmpi.l #iterators.COUNTED, d1
	bhs.w bad
	move.l d7, d0
	addq.l #1, d0
	bsr.w reserveIdentities
	bne.w bad
	move.l d6, d0
	.VIEW_READ a6, d0, a2, ViewFrame.Entry2, a6, bad
	move.l d7, d0
	movea.l VIEWS(a6), a3
	lea ViewFrame.Entry3+View.Entry(a3), a3
	move.l d0, View.Index-View.Entry(a3)
	move.l records.Entry.Name(a2), records.Entry.Name(a3)
	move.w records.Entry.Length(a2), records.Entry.Length(a3)
	move.w records.Entry.Leaf(a2), records.Entry.Leaf(a3)
	move.w layout.State.Current(a6), records.Entry.Owner(a3)
	move.w #records.ITERATOR, records.Entry.Flags(a3)
	clr.w records.Entry.Next(a3)
	clr.w records.Entry.ScopeKind(a3)
	clr.w records.Entry.ProxyOriginScope(a3)
	clr.w records.Entry.MemberBase(a3)
	clr.w records.Entry.TemplateModule(a3)
	clr.w records.Entry.TemplateFlags(a3)
	clr.w records.Entry.StatementModule(a3)
	move.l records.Entry.RegisterName(a2), records.Entry.RegisterName(a3)
	move.w records.Entry.MemberId(a2), records.Entry.MemberId(a3)
	clr.w records.Entry.OriginalId(a3)
	moveq #0, d1
	move.w layout.State.Base(a6), d1
	add.w d7, d1
	move.w d1, records.Entry.Target(a3)
	movem.l d0-d1/a0-a1, -(sp)
	lea layout.LEXICAL_STATE(a6), a0
	movea.l a3, a1
	move.l View.Index-View.Entry(a3), d0
	jsr lexical.appendEntry
	movem.l (sp)+, d0-d1/a0-a1
	bne.w bad
	addq.w #1, layout.State.Count(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	.VIEW_LEAVE a6
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; createIterator
