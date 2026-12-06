; @opforge-owner: opforge.assembler.language.templates
; Preparation keeps candidate handles for layout-dependent locals. A candidate
; list is persistent, so an alias snapshots both its value and its choices.
	.priv
LocalChoice	.struct
Handle	.long ?
Next	.long ?
	.endstruct
LOCAL_CHOICE_BYTES = LocalChoice.Next+4

; D4=name,D5=directive,D6=depth,A4=scope,A6=session. D3=new local address.
; D0/CCR=status. Other registers preserved.
appendLocal	.block
	movem.l d1-d2/a0-a1, -(sp)
	lea State.Locals(a6), a0
	move.l memory.Block.Used(a0), d3
	move.l d3, d0
	addi.l #LOCAL_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d3, a1
	move.w d4, Local.Name(a1)
	move.w d6, Local.Depth(a1)
	clr.l Local.Handle(a1)
	clr.w Local.Writable(a1)
	cmpi.l #scopes.KEY_LOCAL_VAR, d5
	seq Local.Writable+1(a1)
	move.w layout.State.LoopDepth(a4), Local.LoopDepth(a1)
	clr.l Local.Slot(a1)
	clr.l Local.Choices(a1)
	addi.l #LOCAL_BYTES, memory.Block.Used(a0)
	move.l a1, d3
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; appendLocal

; A3=new immutable alias,D5=directive. A guard alias is hidden in its body.
markGuardBinding	.block
	cmpi.l #scopes.KEY_GUARDLET, d5
	bne.w done
	addq.w #1, Local.Depth(a3)
	bset #LOCAL_PENDING_BIT-8, Local.Writable(a3)
done
	rts
	.bend  ; markGuardBinding

; A3=local,A6=session. Preserve any previous source-known value as a choice.
; D0/CCR=status; D1-D2 preserved.
promoteLocal	.block
	move.l d1, -(sp)
	move.w #1, Local.Dynamic(a3)
	move.l Local.Handle(a3), d1
	bsr.w addChoice
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; promoteLocal

; A3=destination,A6=session,D1=encoded value,D2=source choices.
; D0/CCR=status; all other registers preserved.
rememberValue	.block
	tst.l d1
	bpl.w addChoice
	movem.l d1-d3/a0, -(sp)
	move.l d2, d3
next
	tst.l d3
	beq.w good
	movea.l a6, a0
	move.l d3, d0
	bsr.w nextChoice
	bne.w done
	move.l d2, d3
	bsr.w addChoice
	bne.w done
	bra.w next
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0
	tst.l d0
	rts
	.bend  ; rememberValue

; A3=local,A6=session,D1=static handle. Zero is unset and needs no candidate.
; D0/CCR=status; other registers preserved.
addChoice	.block
	movem.l d1-d4/a0-a2, -(sp)
	move.l d1, d4
	beq.w good
	move.l Local.Choices(a3), d0
find
	tst.l d0
	beq.w append
	movea.l a6, a0
	bsr.w nextChoice
	bne.w done
	cmp.l d4, d1
	beq.w good
	move.l d2, d0
	bra.w find
append
	lea State.LocalChoices(a6), a0
	move.l memory.Block.Used(a0), d3
	move.l d3, d0
	addi.l #LOCAL_CHOICE_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a1
	adda.l d3, a1
	move.l d4, LocalChoice.Handle(a1)
	move.l Local.Choices(a3), LocalChoice.Next(a1)
	addq.l #1, d3
	move.l d3, Local.Choices(a3)
	addi.l #LOCAL_CHOICE_BYTES, memory.Block.Used(a0)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a2
	tst.l d0
	rts
	.bend  ; addChoice

; A3=local,A4=scope,A6=session,D1=encoded value; preserve inputs.
; Allocate an unspellable identity, then queue one layout write.
publishLocal	.block
	movem.l d1-d3/a0-a2, -(sp)
	move.l d1, d3
	moveq #0, d1
	move.w Local.Slot(a3), d1
	bne.w publish
	movea.l a4, a0
	bsr.w newLayoutSlot
	bne.w done
	move.w d1, Local.Slot(a3)
publish
	move.l d1, State.LayoutSlot(a6)
	move.l d3, State.LayoutValue(a6)
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; publishLocal

	.pub
; A0=scope. Allocate adjacent private handle, list count and node text cells.
; D0/CCR=status,D1=handle slot; other registers preserved.
newLayoutSlot	.block
	movem.l d2/a0-a1, -(sp)
	movea.l a0, a1
	bsr.w newLayoutCell
	bne.w done
	move.l d1, d2
	bsr.w newLayoutCell
	bne.w done
	subq.l #1, d1
	cmp.l d2, d1
	bne.w bad
	bsr.w newLayoutCell
	bne.w done
	subq.l #2, d1
	cmp.l d2, d1
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/a0-a1
	tst.l d0
	rts
	.bend  ; newLayoutSlot

	.priv
; A1=scope. D0/status,D1=fresh private cell. Preserve the scope and D2.
newLayoutCell	.block
	movem.l d2/a1, -(sp)
	subq.l #6, sp
	movea.l sp, a0
	move.b #'#', (a0)+
	move.b #'L', (a0)+
	move.w layout.State.Count(a1), d1
	moveq #3, d2
digit
	rol.w #4, d1
	move.w d1, d0
	andi.w #15, d0
	addi.b #'0', d0
	cmpi.b #'9', d0
	bls.w storeDigit
	addq.b #7, d0
storeDigit
	move.b d0, (a0)+
	dbra d2, digit
	movea.l sp, a0
	moveq #6, d0
	jsr scopes.bindCanonicalOrigin
	addq.l #6, sp
	tst.l d0
	bne.w done
	movea.l 4(sp), a1
	tst.l d1
	beq.w bad
	movea.l a1, a0
	jsr scopes.declareLocalSlot
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/a1
	tst.l d0
	rts
	.bend  ; newLayoutCell

	.pub
; A0=session,D0=one-based candidate cursor. D0/status,D1=handle,D2=next.
; Other registers preserved. Arena relocation cannot invalidate a cursor.
nextChoice	.block
	movem.l d3/a1, -(sp)
	subq.l #1, d0
	bcs.w bad
	move.l State.LocalChoices+memory.Block.Used(a0), d3
	sub.l d0, d3
	bcs.w bad
	cmpi.l #LOCAL_CHOICE_BYTES, d3
	blo.w bad
	movea.l State.LocalChoices+memory.Block.Pointer(a0), a1
	adda.l d0, a1
	move.l LocalChoice.Handle(a1), d1
	move.l LocalChoice.Next(a1), d2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3/a1
	tst.l d0
	rts
	.bend  ; nextChoice
