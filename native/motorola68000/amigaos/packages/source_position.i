; @opforge-owner: opforge.packages.source_translation
; Select an address candidate only for a complete symbolic first operand.
; A2/A3=operands, A6=Insn. D0=-1 fall through, 0 translated, 1 invalid.
; Preserve D5-D6 and A2 on a miss. The package checks destination and
; displacement, and chooses the absolute encoding for another section.
positionOperand	.block
	cmpi.b #'#', (a2)
	beq.w noChoice
	movea.l Insn.Op(a6), a0
	move.l Insn.OpBytes(a6), d0
	tst.b d6
	beq.w base
	subq.l #2, d0
base
	lea PositionNames(pc), a1
	bsr.w findByTable
	tst.l d0
	beq.w noChoice
	move.l d0, d7
	moveq #0, d3  ; optional end of folded offset
	movea.l a2, a1
scan
	cmpa.l a3, a1
	bhs.w name
	cmpi.b #',', (a1)
	beq.w name
	cmpi.b #'+', (a1)
	beq.w addend
	addq.l #1, a1
	bra.w scan
addend
	; Accept only a complete nonnegative constant suffix. In particular
	; foo+2(a0) belongs to the ordinary effective address parser.
	movem.l d5-d7/a1-a2, -(sp)
	lea 1(a1), a2
	moveq #16, d2
	bsr.w speedSum
	movem.l (sp)+, d5-d7/a1
	movea.l a2, a0
	movea.l (sp)+, a2
	bne.w noChoice
	tst.l d4
	bmi.w noChoice
	move.l a0, d3
	cmpa.l a3, a0
	bhs.w name
	cmpi.b #',', (a0)
	bne.w noChoice
name
	move.l a1, d0
	sub.l a2, d0
	movea.l a2, a0
	bsr.w insnIdent
	bne.w noChoice
	cmpi.l #2, d0
	bne.w checkFp
	bsr.w registerKind
	tst.l d0
	bne.w noChoice
	bra.w choose
checkFp
	cmpi.l #3, d0
	bne.w choose
	move.b (a0), d1
	ori.b #32, d1
	cmpi.b #'f', d1
	bne.w choose
	move.b 1(a0), d1
	ori.b #32, d1
	cmpi.b #'p', d1
	beq.w noChoice
choose
	movea.l Insn.Op(a6), a0
	adda.l Insn.OpBytes(a6), a0
	tst.b d6
	beq.w copy
	subq.l #2, a0
copy
	bsr.w copyUntil
	bne.w done
	tst.b d6
	beq.w suffix
	addq.l #2, Insn.Pending(a6)
suffix
	lea PositionQualifier(pc), a0
	moveq #4, d0
	bsr.w insnCopy
	bne.w done
	cmpi.l #2, d7
	beq.w fields
	cmpa.l a4, a5
	bhs.w reject
	tst.b d6
	bne.w size
	moveq #'w', d6
size
	move.b d6, (a5)+
fields
	tst.l d3
	beq.w classicFields
	; Retain the symbolic base and emit only the checked numeric offset.
	; This gives the fixup evaluator a single base plus constant.
	lea 1(a1), a0
	bsr.w copyUntil
	bne.w done
	move.l d4, d2
	bsr.w writeLong
	bne.w done
	move.l d3, Insn.Pending(a6)
	cmpa.l d3, a3
	beq.w done
	addq.l #1, d3
	move.l d3, Insn.Args(a6)
	bra.w classicFields
done
	rts
	.bend  ; positionOperand

; After literal speed selection, let the package decide whether an
; immediate is a signed byte or requires a longword and relocation.
; The expression remains intact until section identities are known.
resolvedImmediate	.block
	movea.l Insn.Args(a6), a2
	cmpi.b #'#', (a2)
	bne.w noChoice
	cmpi.l #C_MOVE, d5
	bne.w noChoice
	cmpi.b #'l', d6
	bne.w noChoice
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #5, d0
	blo.w noChoice
	cmpi.b #',', -3(a3)
	bne.w noChoice
	lea -2(a3), a0
	bsr.w registerKind
	cmpi.l #REG_DATA, d0
	bne.w noChoice
	; Quoted bytes require the ordinary source field conversion.
	lea 1(a2), a0
	lea -3(a3), a1
scan
	move.b (a0)+, d0
	cmpi.b #34, d0
	beq.w noChoice
	cmpi.b #39, d0
	beq.w noChoice
	cmpa.l a1, a0
	blo.w scan
	movea.l Insn.Op(a6), a0
	addq.l #4, a0
	bsr.w copyUntil
	bne.w done
	addq.l #2, Insn.Pending(a6)
	lea ImmediateQualifier(pc), a0
	moveq #5, d0
	bra.w insnCopy
done
	rts
ImmediateQualifier	.byte ".mimm"
	.align 2
	.bend  ; resolvedImmediate
PositionQualifier	.byte ".mpc"
PositionNames	.byte 2, 3, "lea", 1, 4, "move", 1, 5, "movea"
	.byte 1, 3, "add", 1, 3, "sub", 1, 3, "cmp", 1, 3, "and"
	.byte 1, 3, "tst", 1, 3, "clr", 1, 3, "not", 1, 4, "muls", 0
	.align 2
