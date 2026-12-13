; @opforge-owner: opforge.assembler.symbols.imports
	.pub
; A0/D0=provider spelling/length,A1=active scope,A2/D2=nonempty comma-
; separated keys in source order without whitespace. D0/CCR=status,D1=one
; for an existing wildcard or identical direct selection. Other registers
; preserved. No binding or allocation while probing an acquired child.
hasSelection	.block
	movem.l d2-d7/a0-a4/a6, -(sp)
	suba.w #layout.NAME_BYTES, sp
	movea.l a1, a6
	movea.l a2, a3
	move.l d2, d4
	movea.l a0, a2
	move.l d0, d6
	moveq #0, d3
next
	movea.l sp, a1
	bsr.w nextDirect
	bne.w done
	moveq #0, d1
	tst.l d5
	beq.w good
	cmp.l d6, d0
	bne.w next
	bsr.w prefixEqual
	bne.w next
	tst.l d2
	beq.w found
	movea.l sp, a1
	bsr.w matchSelection
	bne.w done
	tst.l d1
	beq.w next
found
	moveq #1, d1
good
	moveq #0, d0
done
	adda.w #layout.NAME_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a4/a6
	tst.l d0
	rts
	.bend  ; hasSelection

; A0=scope,A1/D0=writer-selected head/bytes,D1=1 for bare statements,
; 0 for unqualified dot templates. D0/CCR=status; others kept. Dots in a
; statement keyword can be literal. Conversely a dot directive must never
; demand an unrelated statement with the same leaf from a wildcard import.
admitWildcardHead	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #layout.NAME_BYTES, sp
	movea.l a0, a6
	movea.l a1, a3
	move.l d0, d6
	beq.w good
	cmpi.l #layout.NAME_BYTES-1, d6
	bhi.w good
	tst.l layout.State.DependencyTemplateProbe(a6)
	beq.w good
	movea.l layout.State.DependencyBinder(a6), a5
	cmpa.w #0, a5
	beq.w good
	tst.l d1
	beq.w wildcard
dot
	cmpi.b #'.', (a1)+
	beq.w wildcard
	subq.l #1, d0
	bne.w dot
	bra.w good
wildcard
	moveq #0, d3
next
	movea.l sp, a1
	bsr.w nextDirect
	bne.w bad
	tst.l d5
	beq.w good
	tst.l d2
	bne.w next  ; explicit selections already demanded their complete keys
	move.l d0, d4
	addq.l #1, d4
	add.l d6, d4
	cmpi.l #layout.NAME_BYTES-1, d4
	bhi.w next
	lea 0(a0, d0.l), a1
	move.b #'.', (a1)+
	movea.l a3, a2
	move.l d6, d0
copy
	move.b (a2)+, (a1)+
	subq.l #1, d0
	bne.w copy
	move.l d4, d0
	move.l d5, d1
	move.l layout.NAME_BYTES(sp), d2  ; saved D1 selects the public facet
	movea.l layout.State.DependencyTemplateProbe(a6), a1
	movea.l layout.State.DependencyContext(a6), a2
	jsr (a1)
	cmpi.l #TEMPLATE_EXPORT_ABSENT, d0
	beq.w next
	tst.l d0
	bne.w bad
	movea.l sp, a0
	move.l d4, d0
	bsr.w globalBind
	bne.w bad
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #layout.NAME_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; admitWildcardHead
	.priv

; A6=active scope,A1=NAME_BYTES buffer. D3=0 starts a walk; retain D3/D7
; across calls. Z=success,D5=target+1 or zero when exhausted,A0/D0=name
; spelling/length,D2=selection head (zero for wildcard) for a hit.
; Clobbers D1/A1/A4. Follow indices, never keep
; borrowed rows across potential provider admission.
nextDirect	.block
	lea layout.IMPORT_STATE(a6), a4
	tst.w d3
	bne.w next
	moveq #0, d1
	move.w layout.MODULE_STATE+modules.State.Active(a6), d1
	beq.w absent
	tst.w COUNT(a4)
	beq.w absent
	movea.l HEADS_POINTER(a4), a0
	cmpa.w #0, a0
	beq.w bad
	cmp.w layout.State.Count(a6), d1
	bhi.w bad
	subq.l #1, d1
	add.l d1, d1
	moveq #0, d7
	move.w 0(a0, d1.l), d7
next
	tst.w d7
	beq.w absent
	cmp.w COUNT(a4), d7
	bhi.w bad
	addq.w #1, d3
	bcs.w bad
	cmp.w COUNT(a4), d3
	bhi.w bad
	move.l d7, d0
	subq.l #1, d0
	mulu.w #ITEM_BYTES, d0
	movea.l ITEMS_POINTER(a4), a0
	cmpa.w #0, a0
	beq.w bad
	adda.l d0, a0
	move.w Item.Next(a0), d7
	tst.w Item.Unqualified(a0)
	beq.w next
	moveq #0, d2
	move.w Item.Selected(a0), d2
	bne.w target
	cmpi.w #2, Item.Unqualified(a0)
	bne.w bad
target
	moveq #0, d0
	move.w Item.Target(a0), d0
	cmp.w layout.State.Count(a6), d0
	bhs.w bad
	move.l d0, d5
	addq.l #1, d5
	bra.w entryName
absent
	moveq #0, d5
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; nextDirect

; A1=NAME_BYTES buffer,A2/D6=matched provider,A3/D4=requested keys,
; A4=import state,A6=scope,D2=selected head. D0/CCR=status,D1=exact match.
; Other registers preserved. Selection links run in reverse source order.
matchSelection	.block
	movem.l d2-d7/a0-a5, -(sp)
	movea.l a1, a5
next
	tst.l d2
	beq.w end
	cmp.w SELECTED_COUNT(a4), d2
	bhi.w bad
	subq.l #1, d2
	mulu.w #SELECTION_BYTES, d2
	movea.l SELECTIONS_POINTER(a4), a0
	cmpa.w #0, a0
	beq.w bad
	adda.l d2, a0
	tst.w Selection.Alias(a0)
	bne.w absent
	moveq #0, d2
	move.w Selection.Next(a0), d2
	moveq #0, d0
	move.w Selection.Name(a0), d0
	subq.l #1, d0
	bcs.w bad
	movea.l a5, a1
	bsr.w entryName
	bne.w bad
	; Canonical names begin with the already matched provider plus a dot.
	sub.l d6, d0
	bls.w bad
	adda.l d6, a0
	cmpi.b #'.', (a0)+
	bne.w bad
	subq.l #1, d0
	beq.w bad
	sub.l d0, d4
	bcs.w absent
	lea 0(a3, d4.l), a2
	bsr.w prefixEqual
	bne.w absent
	tst.l d4
	beq.w next
	subq.l #1, d4
	beq.w absent
	cmpi.b #',', 0(a3, d4.l)
	beq.w next
absent
	moveq #0, d1
	bra.w good
end
	tst.l d4
	bne.w absent
	moveq #1, d1
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; matchSelection
