; Packed structural wrappers; spelling and target modes never enter this helper.
; @opforge-owner: opforge.assembler.prepare.operand_wrappers
	.module opforge.assembler.prepare.operand_wrappers
	.cpu 68020
	.use opforge.assembler.prepare.expression as expression
	.pub
BRACKET_OPEN = 10
OPEN = 14
CLOSE = 15
COMMA = 4
NAME_MAX = 1
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0/A1=raw operand, A3/A4=bounded output. Preserve A1-A2/A4-A6,D1-D7.
; A0/A3 advance; D0/CCR=status. Preserve the outer scalar/tuple syntax while
; compiling its first scalar once; output is uncommitted caller scratch.
prepare	.block
	moveq #OPEN, d0
	bra.w compile
	.bend
prepareBracket	.block
	moveq #BRACKET_OPEN, d0
	bra.w compile
	.bend
	.priv
compile	.block
	movem.l d1-d7/a1-a2/a4-a6, -(sp)
	cmpa.l a1, a0
	bhs.w bad
	cmp.b (a0)+, d0
	bne.w bad
	cmpa.l a4, a3
	bhs.w bad
	move.b d0, (a3)+
	move.l d0, d2
	addq.b #1, d2
	jsr expression.compile
	bne.w bad
	cmpa.l a1, a0
	bhs.w bad
	cmp.b (a0), d2
	beq.w single
	cmpi.b #CLOSE, d2
	bne.w bad
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #6, d0
	blo.w bad
	cmpi.b #COMMA, (a0)
	bne.w bad
	cmpi.b #NAME_MAX, 1(a0)
	bhi.w bad
	tst.b 4(a0)
	bne.w bad
	cmpi.b #CLOSE, 5(a0)
	bne.w bad
	moveq #6, d1
	bra.w tail
single
	moveq #1, d1
tail
	move.l a4, d0
	sub.l a3, d0
	cmp.l d1, d0
	blo.w bad
	subq.l #1, d1
copy
	move.b (a0)+, (a3)+
	dbra d1, copy
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a1-a2/a4-a6
	tst.l d0
	rts
	.bend

	.pub
; A0/A1=prepared complete wrapper. Return exact scalar bounds in A0/A1,
; A6=tuple numeric-name cursor (tuple only). Other registers preserved.
; Structural validation only: ordinary ExprVM owns scalar validity and values.
scalar	.block
	moveq #1, d0
	bra.w bounds
	.bend
bracket	.block
	moveq #-1, d0
	bra.w bounds
	.bend
tuple	.block
	moveq #6, d0
	bra.w bounds
	.bend
	.priv
bounds	.block
	movem.l d1-d4, -(sp)
	move.l d0, d3
	moveq #OPEN, d4
	tst.l d3
	bpl.w framed
	neg.l d3
	moveq #BRACKET_OPEN, d4
framed
	move.l a1, d1
	sub.l a0, d1
	cmpi.l #5, d1
	blo.w bad
	cmp.b (a0)+, d4
	bne.w bad
	move.l d1, -(sp)
	jsr expression.capsuleSpan
	move.l d1, d2
	move.l (sp)+, d1
	tst.l d0
	bne.w bad
	move.l d2, d0
	add.l d3, d0
	addq.l #1, d0
	cmp.l d1, d0
	bne.w bad
	lea 0(a0, d2.l), a6
	cmpi.l #1, d3
	beq.w single
	cmpi.b #COMMA, (a6)+
	bne.w bad
	cmpi.b #NAME_MAX, (a6)
	bhi.w bad
	tst.b 3(a6)
	bne.w bad
	cmpi.b #CLOSE, 4(a6)
	bne.w bad
	lea -1(a6), a1
	bra.w ok
single
	addq.b #1, d4
	cmp.b (a6), d4
	bne.w bad
	movea.l a6, a1
ok
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4
	tst.l d0
	rts
	.bend
	.endsection
	.endmodule
