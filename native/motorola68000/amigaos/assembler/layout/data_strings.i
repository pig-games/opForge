; @opforge-owner: opforge.assembler.layout.assembly
; String cells keep decoded bytes until the ordinary data encoder runs.
	.priv
; Private captured text is spliced as a direct quoted operand by preparation.
; This bit belongs only to its unavailable-to-source capture text cell; keep
; ordinary typed strings on the scalar path, including mutable declarations.
CAPTURE_TEXT_BIT = 6
; A0/A1=prepared data operand/end,A2=context.
; D0/CCR=0 captured string,1 ordinary,2 invalid. On a string A0=after its capsule,
; A1/D1=borrowed decoded bytes/length. Other registers preserved.
dataStringSymbol	.block
	movem.l d2-d4/a2-a4, -(sp)
	movea.l a0, a4
	jsr expr.capsuleSpan
	tst.l d0
	bne.w ordinary
	cmpi.l #expr.CAPSULE_HEADER_BYTES+4, d1
	bne.w ordinary
	cmpi.b #exprvm.EXPRVM_OPCODE_PUSH_SYMBOL, expr.Capsule.Payload(a4)
	bne.w ordinary
	cmpi.b #exprvm.EXPRVM_OPCODE_END, expr.Capsule.Payload+3(a4)
	bne.w ordinary
	adda.l d1, a4
	cmpa.l a1, a4
	beq.w symbol
	cmpi.b #dataabi.PRVM_TOKEN_KIND_COMMA, (a4)
	bne.w ordinary
symbol
	moveq #0, d1
	move.b expr.Capsule.Payload+2(a0), d1
	lsl.w #8, d1
	move.b expr.Capsule.Payload+1(a0), d1
	cmp.l pkg.Context.Count(a2), d1
	bhs.w invalid
	movea.l pkg.Context.Defined(a2), a0
	move.b 0(a0, d1.l), d4
	btst #CAPTURE_TEXT_BIT, d4
	beq.w ordinary
	movea.l pkg.Context.Owner(a2), a0
	cmpa.w #0, a0
	beq.w ordinary
	jsr values.getKind
	bne.w invalid
	cmpi.l #values.STRING, d2
	bne.w ordinary
	lsl.l #3, d1
	movea.l pkg.Context.Values(a2), a0
	tst.l exprvm.Value.High(a0, d1.l)
	bne.w invalid
	move.l exprvm.Value.Low(a0, d1.l), d1
	movea.l pkg.Context.Owner(a2), a0
	jsr values.resolveString
	bne.w invalid
	movea.l a4, a0
	moveq #0, d0
	bra.w done
ordinary
	moveq #1, d0
	bra.w done
invalid
	moveq #2, d0
done
	movem.l (sp)+, d2-d4/a2-a4
	tst.l d0
	rts
	.bend  ; dataStringSymbol
