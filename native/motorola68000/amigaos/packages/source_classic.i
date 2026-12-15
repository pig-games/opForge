; @opforge-owner: opforge.packages.source_translation
	.include "source_position.i"
C_MOVE = 1
C_ADD = 2
C_SUB = 3
C_CMP = 4
C_ADDA = 5
C_SUBA = 6
C_LEA = 7
C_CLR = 8
C_MOVEQ = 9
C_EOR = 10
C_AND = 11
C_OR = 12
C_WORD = 13
C_UNSIZED = 14
ClassicNames	.byte C_MOVE, 4, "move", C_ADD, 3, "add", C_SUB, 3, "sub"
	.byte C_CMP, 3, "cmp", C_ADDA, 4, "adda", C_SUBA, 4, "suba"
	.byte C_LEA, 3, "lea", C_CLR, 3, "clr", C_MOVEQ, 5, "moveq"
	.byte C_EOR, 3, "eor", C_AND, 3, "and", C_OR, 2, "or"
	.byte C_WORD, 5, "movea", C_WORD, 4, "cmpa", C_WORD, 3, "tst", C_WORD, 3, "not", C_WORD, 4, "muls"
	.byte C_WORD, 4, "addi", C_WORD, 4, "subi", C_WORD, 4, "cmpi"
	.byte C_WORD, 4, "addq", C_WORD, 4, "subq", C_WORD, 4, "andi"
	.byte C_WORD, 3, "ori", C_WORD, 4, "eori", C_WORD, 3, "lsr"
	.byte C_WORD, 3, "lsl", C_WORD, 3, "asr", C_WORD, 3, "asl"
	.byte C_UNSIZED, 4, "btst", C_UNSIZED, 4, "bset", C_UNSIZED, 4, "bclr", 0
	.align 2

; A2/A3=operands, A6=Insn. D0=-1 ordinary continuation, 0 translated,
; 1 output exhausted. Clobbers D1-D7/A0-A2. Only commit on a match.
classicOperand	.block
	movea.l Insn.Op(a6), a0
	move.l Insn.OpBytes(a6), d0
	bsr.w classicName
	move.l d0, d5
	beq.w noChoice
	movea.l Insn.State(a6), a0
	move.l InstructionState.Aliases(a0), d0
	andi.l #profiles.LITERAL_SPEED, d0
	beq.w classicHead
	bsr.w activeSpeedCpu
	bne.w classicHead
	bsr.w positionOperand
	tst.l d0
	bpl.w done
	movem.l d5-d6, -(sp)
	bsr.w speedOperand
	movem.l (sp)+, d5-d6
	tst.l d0
	bpl.w done
	bsr.w resolvedImmediate
	tst.l d0
	bmi.w classicHead
done
	rts
	.bend  ; classicOperand

; A0/D0=operation spelling. D0=root or zero. D6=explicit size or zero.
classicName	.block
	moveq #0, d6
	cmpi.l #4, d0
	blo.w root
	cmpi.b #'.', -2(a0, d0.l)
	bne.w root
	move.b -1(a0, d0.l), d6
	ori.b #32, d6
	cmpi.b #'b', d6
	beq.w sized
	cmpi.b #'w', d6
	beq.w sized
	cmpi.b #'l', d6
	bne.w unknown
sized
	subq.l #2, d0
root
	lea ClassicNames(pc), a1
	bra.w findByTable
unknown
	moveq #0, d0
	rts
	.bend  ; classicName

; Normalize the default word width and address/immediate mnemonic.
classicHead	.block
	movea.l Insn.Args(a6), a2
	cmpi.l #C_LEA, d5
	beq.w classicFields
	cmpi.l #C_UNSIZED, d5
	beq.w classicFields
	cmpi.l #C_MOVEQ, d5
	bne.w operands
	cmpi.b #'l', d6
	bne.w classicFields
	movea.l Insn.Op(a6), a0
	addq.l #5, a0
	bsr.w copyUntil
	bne.w done
	addq.l #2, Insn.Pending(a6)
	bra.w classicFields
operands
	moveq #0, d2
	cmpi.l #C_WORD, d5
	beq.w width
	cmpi.l #C_CLR, d5
	beq.w width
	bsr.w lastOperand
	cmpa.l Insn.Args(a6), a2
	beq.w width
	bsr.w destClass
	movea.l Insn.Args(a6), a0
	cmpi.l #REG_ADDRESS, d7
	blo.w immediate
	cmpi.l #C_CMP, d5
	bhi.w width
	cmpi.l #C_MOVE, d5
	bne.w address
	; An explicit Dn,An move belongs to the reviewed MOVE statements.
	move.l a2, d0
	sub.l a0, d0
	cmpi.l #3, d0
	bne.w address
	bsr.w registerKind
	cmpi.l #REG_DATA, d0
	beq.w width
address
	moveq #'a', d2
	bra.w width
immediate
	cmpi.b #'#', (a0)
	bne.w width
	cmpi.l #C_EOR, d5
	beq.w immediateName
	cmpi.l #REG_DATA, d7
	beq.w width
	cmpi.l #C_MOVE, d5
	beq.w width
	cmpi.l #C_CMP, d5
	bls.w immediateName
	cmpi.l #C_AND, d5
	blo.w width
immediateName
	moveq #'i', d2
width
	movea.l Insn.Op(a6), a0
	adda.l Insn.OpBytes(a6), a0
	tst.b d6
	beq.w append
	tst.b d2
	beq.w classicFields
	subq.l #2, a0
append
	bsr.w copyUntil
	bne.w done
	tst.b d2
	beq.w word
	cmpa.l a4, a5
	bhs.w reject
	move.b d2, (a5)+
word
	tst.b d6
	bne.w classicFields
	lea SizeWord(pc), a0
	moveq #2, d0
	bsr.w insnCopy
	bne.w done
	bra.w classicFields
done
	rts
	.bend  ; classicHead

; A2/A3=bounded row. Split at top-level commas only, retaining the
; original spans for labels, nonnumeric groups and explicit sizes.
classicFields	.block
	movea.l Insn.Args(a6), a2
next
	bsr.w skip
	cmpa.l a3, a2
	bhs.w finish
	movea.l a2, a1
	moveq #0, d0
	moveq #0, d1
scan
	cmpa.l a3, a1
	bhs.w field
	move.b (a1)+, d2
	tst.b d1
	beq.w outside
	cmp.b d1, d2
	bne.w scan
	moveq #0, d1
	bra.w scan
outside
	cmpi.b #34, d2
	beq.w quoted
	cmpi.b #39, d2
	beq.w quoted
	cmpi.b #'(', d2
	beq.w open
	cmpi.b #')', d2
	beq.w close
	tst.l d0
	bne.w scan
	cmpi.b #',', d2
	bne.w scan
	subq.l #1, a1
	bra.w field
quoted
	move.b d2, d1
	bra.w scan
open
	addq.l #1, d0
	bra.w scan
close
	subq.l #1, d0
	bra.w scan
field
	move.l a3, -(sp)
	movea.l a1, a3
	bsr.w classicField
	movea.l a3, a2
	movea.l (sp)+, a3
	bne.w done
	addq.l #1, a2
	bra.w next
finish
	movea.l Insn.Pending(a6), a0
	cmpa.l Insn.Args(a6), a0
	bhi.w good
	cmpa.l Insn.Op(a6), a0
	bls.w noChoice
	bra.w localOperand
good
	moveq #0, d0
done
	rts
	.bend  ; classicFields

; A2/A3=one operand. Numeric absolute addresses are independent of
; immediate spelling. A short absolute sign-extends the low word.
classicField	.block
	cmpa.l a3, a2
	bhs.w keep
	cmpi.b #'#', (a2)
	beq.w classicImmediate
	move.l a2, d7
	moveq #16, d2
	bsr.w speedSum
	beq.w checked
	movea.l d7, a2
	cmpi.b #'$', (a2)
	bne.w index
	bsr.w literal
	bne.w reject
checked
	cmpa.l a3, a2
	bne.w index
	movea.l d7, a0
	bsr.w copyUntil
	bne.w done
	move.l a3, Insn.Pending(a6)
	move.l d4, d2
	bsr.w writeLong
	bne.w done
	move.l d4, d0
	ext.l d0
	lea SizeLong(pc), a0
	cmp.l d4, d0
	bne.w append
	lea SizeWord(pc), a0
append
	moveq #2, d0
	bra.w insnCopy
index
	movea.l d7, a2
	bra.w classicIndex
keep
	moveq #0, d0
done
	rts
	.bend  ; classicField

; A2/A3=immediate span. Pack one to four quoted ASCII characters or a
; binary pattern. Fold parenthesized arithmetic only on a complete match.
classicImmediate	.block
	addq.l #1, a2
	cmpa.l a3, a2
	bhs.w keep
	move.l a2, d7
	moveq #0, d2
	move.b (a2), d1
	cmpi.b #34, d1
	beq.w text
	cmpi.b #39, d1
	beq.w text
	cmpi.b #'%', d1
	beq.w bits
	cmpi.b #'(', d1
	bne.w keep
	moveq #16, d2
	bsr.w speedSum
	bne.w keep
	cmpa.l a3, a2
	bne.w keep
	move.l d4, d2
	bpl.w emit
	; Keep signed arithmetic signed through the eventual width check.
	neg.l d2
	movea.l d7, a0
	bsr.w copyUntil
	bne.w done
	cmpa.l a4, a5
	bhs.w reject
	move.b #'-', (a5)+
	bra.w value
bits
	addq.l #1, a2
	move.l a3, d0
	sub.l a2, d0
	beq.w keep
	cmpi.l #32, d0
	bhi.w keep
digit
	move.b (a2)+, d1
	subi.b #'0', d1
	cmpi.b #1, d1
	bhi.w keep
	add.l d2, d2
	or.b d1, d2
	cmpa.l a3, a2
	blo.w digit
	bra.w emit
text
	addq.l #1, a2
	move.l a3, d0
	sub.l a2, d0
	subq.l #1, d0
	ble.w keep
	cmpi.l #4, d0
	bhi.w keep
	cmp.b -1(a3), d1
	bne.w keep
character
	lsl.l #8, d2
	move.b (a2)+, d2
	bmi.w keep
	cmp.b d1, d2
	beq.w keep
	subq.l #1, d0
	bne.w character
emit
	movea.l d7, a0
	bsr.w copyUntil
	bne.w done
value
	move.l a3, Insn.Pending(a6)
	bra.w writeLong
keep
	moveq #0, d0
done
	rts
	.bend  ; classicImmediate

; Normalize [disp](An,Dn[.size][*scale]) to the package tuple. Preserve
; the entire displacement and explicit index size. Encoding checks scale
; availability, range and register classes for the selected CPU.
classicIndex	.block
	movea.l a2, a1
scan
	move.l a3, d0
	sub.l a1, d0
	cmpi.l #7, d0
	blo.w keep
	cmpi.b #'(', (a1)+
	bne.w scan
	cmpi.b #')', -1(a3)
	bne.w keep
	cmpi.b #',', 2(a1)
	bne.w keep
	movea.l a1, a0
	bsr.w registerKind
	cmpi.l #REG_ADDRESS, d0
	bhs.w index
	move.w (a1), d0
	ori.w #$2020, d0
	cmpi.w #$7063, d0  ; pc
	bne.w keep
index
	lea 3(a1), a0
	bsr.w registerKind
	tst.l d0
	beq.w keep
	lea 5(a1), a0
	moveq #0, d6
	cmpi.b #'.', (a0)
	bne.w scale
	move.l a3, d0
	sub.l a0, d0
	cmpi.l #3, d0
	blo.w keep
	move.b 1(a0), d6
	ori.b #32, d6
	cmpi.b #'w', d6
	beq.w explicit
	cmpi.b #'l', d6
	bne.w keep
explicit
	addq.l #2, a0
scale
	move.l a3, d0
	sub.l a0, d0
	cmpi.l #1, d0
	beq.w rewrite
	cmpi.l #3, d0
	bne.w keep
	cmpi.b #'*', (a0)
	bne.w keep
rewrite
	lea -1(a1), a0
	cmpa.l a2, a0
	bne.w displacement
	; The 68080 package projects displacement, base and index from
	; a three-item tuple. Earlier CPUs retain their two-item form.
	move.l a1, -(sp)
	bsr.w activeSpeedCpu
	movea.l (sp)+, a1
	bne.w qualifier
	movea.l a1, a0
	bsr.w copyUntil
	bne.w done
	lea Zero(pc), a0
	moveq #2, d0
	bsr.w insnCopy
	bne.w done
	bra.w qualifier
displacement
	movea.l a2, a0
	bsr.w copyUntil
	bne.w done
	cmpa.l a4, a5
	bhs.w reject
	move.b #'(', (a5)+
	lea -1(a1), a0
	bsr.w copyUntil
	bne.w done
	cmpa.l a4, a5
	bhs.w reject
	move.b #',', (a5)+
	move.l a1, Insn.Pending(a6)
qualifier
	tst.b d6
	bne.w keep
	lea 5(a1), a0
	bsr.w copyUntil
	bne.w done
	lea SizeWord(pc), a0
	moveq #2, d0
	bra.w insnCopy
keep
	moveq #0, d0
done
	rts
Zero	.byte "0,"
	.bend  ; classicIndex
