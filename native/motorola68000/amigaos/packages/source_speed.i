; @opforge-owner: opforge.packages.source_translation
; Source-local choices only. Never infer section addresses or equate
; values here. Keep symbols and unsupported expressions on the CPU path.
noChoice	.block
	moveq #-1, d0
	rts
	.bend  ; noChoice

; D5=root, D6=explicit size letter or zero. D4 holds the checked value,
; D7=destination register class (zero for a possible memory operand).
speedOperand	.block
	cmpi.l #C_LEA, d5
	beq.w quickLea
	cmpi.l #C_CLR, d5
	bhi.w noChoice
	bne.w immediate
	cmpi.b #'l', d6
	bne.w noChoice
	moveq #0, d4
	bra.w moveQuick
immediate
	cmpi.b #'#', (a2)+
	bne.w noChoice
	moveq #16, d2
	bsr.w speedSum
	bne.w unsigned
	moveq #0, d3
	bra.w comma
unsigned
	; Large positive long literals wrap for MOVE and long address
	; arithmetic only. Do not truncate a word spelling or data ALU input.
	cmpi.b #'l', d6
	bne.w noChoice
	movea.l Insn.Args(a6), a2
	addq.l #1, a2
	bsr.w literal
	bne.w noChoice
	tst.l d4
	bpl.w noChoice
	moveq #1, d3
comma
	bsr.w skip
	cmpa.l a3, a2
	bhs.w noChoice
	cmpi.b #',', (a2)+
	bne.w noChoice
	bsr.w skip
	cmpa.l a3, a2
	bhs.w noChoice
	cmpi.l #C_MOVE, d5
	beq.w moveQuick
	bsr.w destClass
	cmpi.l #C_CMP, d5
	beq.w compare
	cmpi.l #REG_ADDRESS, d7
	bhs.w address
	cmpi.l #C_ADDA, d5
	bhs.w noChoice
	tst.l d3
	bne.w noChoice
	cmpi.l #1, d4
	blo.w addWord
	cmpi.l #8, d4
	bls.w quickArithmetic
addWord
	cmpi.l #C_ADD, d5
	bne.w noChoice
	cmpi.l #REG_DATA, d7
	bne.w noChoice
	moveq #profileImport.SPEED_WORD_PLUS, d5
	bra.w pattern
moveQuick
	cmpi.b #'l', d6
	bne.w noChoice
	bsr.w destClass
	cmpi.l #REG_DATA, d7
	bne.w noChoice
	cmpi.l #-128, d4
	blt.w noChoice
	cmpi.l #127, d4
	bgt.w noChoice
	moveq #profileImport.SPEED_SMALL_VALUE, d5
	bra.w emitSpeed
compare
	tst.l d3
	bne.w noChoice
	tst.l d4
	bne.w compareWord
	cmpi.b #'w', d6
	bne.w noChoice
	cmpi.l #REG_DATA, d7
	bne.w noChoice
	moveq #profileImport.SPEED_ZERO_CHECK, d5
	bra.w emitSpeed
compareWord
	moveq #profileImport.SPEED_WORD_COMPARE, d5
pattern
	cmpi.b #'l', d6
	bne.w noChoice
	move.l d4, d0
	ext.l d0
	cmp.l d4, d0
	bne.w noChoice
	andi.l #65535, d4
	cmpi.l #REG_DATA, d7
	beq.w emitSpeed
	move.l d4, d7
	bsr.w literal
	bne.w noChoice
	cmpi.l #32767, d4
	bhi.w noChoice
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #4, d0
	bne.w noChoice
	cmpi.b #'(', (a2)+
	bne.w noChoice
	cmpi.b #')', -1(a3)
	bne.w noChoice
	movea.l a2, a0
	bsr.w registerKind
	cmpi.l #REG_ADDRESS, d0
	blo.w noChoice
	subq.l #1, a3
	move.l d4, d6
	move.l d7, d4
	moveq #-1, d7
	bra.w emitSpeed
address
	cmpi.b #'b', d6
	beq.w noChoice
	tst.b d6
	bne.w sized
	; Unsized ADD/SUB accept the ordinary positive quick form only.
	cmpi.l #C_ADDA, d5
	bhs.w noChoice
	cmpi.l #1, d4
	blo.w noChoice
	cmpi.l #8, d4
	bhi.w noChoice
	bra.w quickArithmetic
sized
	cmpi.b #'w', d6
	bne.w long
	move.l d4, d0
	ext.l d0
	cmp.l d4, d0
	bne.w noChoice
long
	cmpi.l #C_ADDA, d5
	blo.w arithmetic
	subi.l #C_ADDA-C_ADD, d5
arithmetic
	cmpi.l #1, d4
	blt.w nonpositive
	cmpi.l #8, d4
	ble.w quickArithmetic
	bra.w displacement
nonpositive
	tst.l d4
	beq.w noChoice
	cmpi.l #C_ADD, d5
	bne.w displacement
	cmpi.l #-8, d4
	blt.w displacement
	moveq #C_SUB, d5
	neg.l d4
	bra.w quickArithmetic
displacement
	cmpi.l #C_SUB, d5
	bne.w range
	neg.l d4
	bvs.w noChoice
range
	move.l d4, d0
	ext.l d0
	cmp.l d4, d0
	bne.w noChoice
	bra.w emitLea
	.bend  ; speedOperand

; A2/A3=whole destination. D7=register class or zero. D0/D1/A0 scratch.
destClass	.block
	moveq #0, d7
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #2, d0
	bne.w done
	movea.l a2, a0
	bsr.w registerKind
	move.l d0, d7
done
	rts
	.bend  ; destClass

; Only LEA +/-n(An),An permits replacing the source base with the destination.
quickLea	.block
	tst.b d6
	bne.w noChoice
	moveq #C_ADD, d5
	cmpi.b #'-', (a2)
	bne.w amount
	addq.l #1, a2
	moveq #C_SUB, d5
amount
	bsr.w literal
	bne.w noChoice
	tst.l d4
	beq.w noChoice
	cmpi.l #8, d4
	bhi.w noChoice
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #7, d0
	blo.w noChoice
	cmpi.b #'(', (a2)+
	bne.w noChoice
	movea.l a2, a1
	addq.l #2, a2
	cmpi.b #')', (a2)+
	bne.w noChoice
	bsr.w skip
	cmpa.l a3, a2
	bhs.w noChoice
	cmpi.b #',', (a2)+
	bne.w noChoice
	bsr.w skip
	bsr.w destClass
	cmpi.l #REG_ADDRESS, d7
	blo.w noChoice
	move.w (a1), d0
	move.w (a2), d1
	ori.w #$2020, d0
	ori.w #$2020, d1
	cmp.w d1, d0
	bne.w noChoice
	moveq #'l', d6
	bra.w quickArithmetic
	.bend  ; quickLea

quickArithmetic	.block
	moveq #profileImport.SPEED_PLUS_WORD, d0
	cmpi.l #C_ADD, d5
	beq.w size
	moveq #profileImport.SPEED_MINUS_WORD, d0
size
	move.l d0, d5
	cmpi.b #'b', d6
	bne.w long
	subq.l #1, d5
	bra.w checked
long
	cmpi.b #'l', d6
	bne.w checked
	addq.l #1, d5
checked
	movem.l d4/a2, -(sp)
	jsr profileImport.quickDestination
	movem.l (sp)+, d4/a2
	bne.w quickDisplacement
	bra.w emitSpeed
	.bend  ; quickArithmetic

; d16(An) cannot be an expr capture. Preserve its complete spelling for
; the same EA checks on a direct ADDQ/SUBQ as on a statement expansion.
quickDisplacement	.block
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #5, d0
	blo.w noChoice
	cmpi.b #'(', -4(a3)
	bne.w noChoice
	cmpi.b #')', -1(a3)
	bne.w noChoice
	lea -3(a3), a0
	bsr.w registerKind
	cmpi.l #REG_ADDRESS, d0
	blo.w noChoice
	bsr.w speedPrefix
	bne.w done
	lea AddQuick(pc), a0
	cmpi.l #profileImport.SPEED_MINUS_BYTE, d5
	blo.w copy
	lea SubQuick(pc), a0
copy
	moveq #5, d0
	bsr.w insnCopy
	bne.w done
	move.l a4, d0
	sub.l a5, d0
	cmpi.l #5, d0
	blo.w reject
	tst.b d6
	bne.w sized
	moveq #'w', d6
sized
	move.b d6, (a5)+
	move.b #' ', (a5)+
	move.b #'#', (a5)+
	addi.b #'0', d4
	move.b d4, (a5)+
	move.b #',', (a5)+
	moveq #0, d0
done
	rts
AddQuick	.byte "addq."
SubQuick	.byte "subq."
	.bend  ; quickDisplacement

; A2=destination start. Copy labels, replace everything through the comma.
speedPrefix	.block
	movea.l Insn.Op(a6), a0
	bsr.w copyUntil
	bne.w done
	move.l a2, Insn.Pending(a6)
	moveq #0, d0
done
	rts
	.bend  ; speedPrefix

; D5=reviewed statement, D4=value. D7=-1 includes D6=address displacement.
emitSpeed	.block
	bsr.w speedPrefix
	bne.w done
	movea.l Insn.State(a6), a0
	move.l #profileImport.SPEED_GROUP, InstructionState.Selection(a0)
	jsr profileImport.speedName
	beq.w reject
	bsr.w insnCopy
	bne.w done
	cmpa.l a4, a5
	bhs.w reject
	move.b #' ', (a5)+
	cmpi.l #profileImport.SPEED_ZERO_CHECK, d5
	beq.w good
	move.l d4, d2
	bsr.w number
	bne.w done
	tst.l d7
	bpl.w good
	move.l d6, d2
number
	bsr.w writeLong
	bne.w done
	cmpa.l a4, a5
	bhs.w reject
	move.b #',', (a5)+
good
	moveq #0, d0
done
	rts
	.bend  ; emitSpeed

emitLea	.block
	bsr.w speedPrefix
	bne.w done
	move.l a4, d0
	sub.l a5, d0
	cmpi.l #19, d0
	blo.w reject
	move.l #$6c656120, (a5)+  ; lea
	move.l d4, d2
	bpl.w value
	move.b #'-', (a5)+
	neg.l d2
value
	bsr.w writeLong
	bne.w done
	move.b #'(', (a5)+
	move.w (a2), (a5)+
	move.b #')', (a5)+
	move.b #',', (a5)+
	moveq #0, d0
done
	rts
	.bend  ; emitLea

; A2/A3=bounded input, D2=remaining nesting. Return D4=signed result or
; D0/CCR=1 on a symbol, overflow, zero divisor or unsupported expression.
; A2 advances to the first non-expression byte. Scratch D1/D3/A1.
speedSum	.block
	bsr.w speedProduct
	bne.w done
next
	cmpa.l a3, a2
	bhs.w good
	move.b (a2), d0
	cmpi.b #'+', d0
	beq.w more
	cmpi.b #'-', d0
	bne.w good
more
	addq.l #1, a2
	movem.l d0/d4, -(sp)
	bsr.w speedProduct
	movem.l (sp)+, d1/d3
	bne.w done
	cmpi.b #'-', d1
	beq.w subtract
	add.l d3, d4
	bvs.w reject
	bra.w next
subtract
	sub.l d4, d3
	bvs.w reject
	move.l d3, d4
	bra.w next
good
	moveq #0, d0
done
	rts
	.bend  ; speedSum

speedProduct	.block
	bsr.w speedAtom
	bne.w done
next
	cmpa.l a3, a2
	bhs.w good
	move.b (a2), d0
	cmpi.b #'*', d0
	beq.w more
	cmpi.b #'/', d0
	bne.w good
more
	addq.l #1, a2
	movem.l d0/d4, -(sp)
	bsr.w speedAtom
	movem.l (sp)+, d1/d3
	bne.w done
	cmpi.b #'/', d1
	beq.w divide
	muls.l d3, d4
	bvs.w reject
	bra.w next
divide
	tst.l d4
	beq.w reject
	divs.l d4, d3
	bvs.w reject
	move.l d3, d4
	bra.w next
good
	moveq #0, d0
done
	rts
	.bend  ; speedProduct

speedAtom	.block
	cmpa.l a3, a2
	bhs.w reject
	tst.l d2
	beq.w reject
	cmpi.b #'(', (a2)
	beq.w group
	cmpi.b #'-', (a2)
	beq.w negative
	cmpi.b #'+', (a2)
	bne.w number
	addq.l #1, a2
number
	bsr.w literal
	bne.w done
	tst.l d4
	bmi.w reject
	moveq #0, d0
	rts
negative
	addq.l #1, a2
	subq.l #1, d2
	bsr.w speedAtom
	addq.l #1, d2
	tst.l d0
	bne.w done
	neg.l d4
	bvs.w reject
	moveq #0, d0
	rts
group
	addq.l #1, a2
	subq.l #1, d2
	bsr.w speedSum
	addq.l #1, d2
	tst.l d0
	bne.w done
	cmpa.l a3, a2
	bhs.w reject
	cmpi.b #')', (a2)+
	bne.w reject
	moveq #0, d0
done
	rts
	.bend  ; speedAtom
