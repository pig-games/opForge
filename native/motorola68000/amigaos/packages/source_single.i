; @opforge-owner: opforge.packages.source_translation
; A2/A3=bounded operands, A6=Insn. Only a decimal point between
; decimal digits selects the Motorola single-precision literal rule.
; D0/CCR=status. A4/A5=usual bounded output. D1-D7/A0-A2 scratch.
singleOperand	.block
	cmpi.b #'#', (a2)+
	bne.w localOperand
	cmpa.l a3, a2
	bhs.w localOperand
	moveq #0, d2
	cmpi.b #'-', (a2)
	bne.w whole
	bset #31, d2
	addq.l #1, a2
whole
	movea.l a2, a0
	bsr.w literal
	bne.w localOperand
	cmpa.l a3, a2
	bhs.w localOperand
	cmpi.l #10, d3
	bne.w localOperand
	cmpi.b #'.', (a2)+
	bne.w localOperand
	cmpa.l a3, a2
	bhs.w localOperand
	move.b (a2), d0
	subi.b #'0', d0
	cmpi.b #9, d0
	bhi.w localOperand
	move.l d4, d5
	bsr.w literal
	bne.w reject
	move.l a2, d0
	sub.l a0, d0
	cmpi.l #10, d0  ; nine digits plus point
	bhi.w reject
	moveq #1, d7
power
	mulu.l #10, d7
	addq.l #1, a1
	cmpa.l a2, a1
	blo.w power
	mulu.l d7, d5
	add.l d4, d5
	cmpa.l a3, a2
	bhs.w reject
	cmpi.b #'*', (a2)
	bne.w destination
	addq.l #1, a2
	movea.l a2, a0
	bsr.w literal
	bne.w reject
	cmpi.l #10, d3
	bne.w reject
	move.l a2, d0
	sub.l a0, d0
	cmpi.l #9, d0
	bhi.w reject
	mulu.l d4, d5
	bvs.w reject
	cmpi.l #999999999, d5
	bhi.w reject
destination
	cmpa.l a3, a2
	bhs.w reject
	cmpi.b #',', (a2)
	bne.w reject
	bsr.w roundSingle
	movea.l Insn.Args(a6), a0
	addq.l #1, a0
	bsr.w copyUntil
	bne.w done
	move.l a2, Insn.Pending(a6)
	bsr.w writeLong
	bne.w done
	lea BitsField(pc), a0
	moveq #5, d0
	bra.w insnCopy
done
	rts
	.bend  ; singleOperand
BitsField	.byte ".bits"
	.align 2

; D2=32-bit value. Emit the full unsigned spelling. D0/CCR=status,
; D1/A0 scratch. Shared with the checked speed statement captures.
writeLong	.block
	move.l a4, d1
	sub.l a5, d1
	cmpi.l #9, d1
	blo.w reject
	move.b #'$', (a5)+
	lea HexDigits(pc), a0
	moveq #28, d1
emit
	move.l d2, d0
	lsr.l d1, d0
	andi.l #15, d0
	move.b 0(a0, d0.l), (a5)+
	subq.l #4, d1
	bpl.w emit
	moveq #0, d0
	rts
	.bend  ; writeLong

; Exact D5/D7 (unsigned, at most nine digits) and sign bit D2.
; Return normal binary32 or signed zero in D2. D0/D3-D7 scratch.
roundSingle	.block
	tst.l d5
	beq.w done
	moveq #126, d6  ; biased exponent minus implicit leading one
up
	cmp.l d7, d5
	bhs.w down
	add.l d5, d5
	subq.l #1, d6
	bra.w up
down
	move.l d7, d0
	add.l d0, d0
	cmp.l d0, d5
	blo.w fraction
	move.l d0, d7
	addq.l #1, d6
	bra.w down
fraction
	moveq #0, d4
	moveq #24, d3
digit
	add.l d4, d4
	cmp.l d7, d5
	blo.w zero
	sub.l d7, d5
	addq.l #1, d4
zero
	add.l d5, d5
	subq.l #1, d3
	bne.w digit
	; D5 is twice the remainder. Round halfway cases to even.
	cmp.l d7, d5
	blo.w pack
	bhi.w increment
	btst #0, d4
	beq.w pack
increment
	addq.l #1, d4
pack
	moveq #23, d0
	lsl.l d0, d6
	add.l d4, d6
	or.l d6, d2
done
	rts
	.bend  ; roundSingle
