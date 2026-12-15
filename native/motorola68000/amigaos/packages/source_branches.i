; @opforge-owner: opforge.packages.source_translation
; Select a package branch class. All addresses, widths and the Apollo
; displacement encoding remain in the CPU package's branch program.
speedBranch	.block
	move.l d7, d0
	andi.l #profiles.LITERAL_SPEED, d0
	beq.w noChoice
	bsr.w branchKind
	beq.w noChoice
	move.l d0, d4
	cmpi.l #3, d4
	bne.w checked
	; Jumps require a single plain name. Leave literals, qualified
	; addresses, registers and addressing expressions on the CPU path.
	movea.l a2, a0
	move.l a3, d0
	sub.l a2, d0
	bsr.w insnIdent
	bne.w noChoice
	cmpi.l #2, d0
	bne.w checked
	bsr.w registerKind
	tst.l d0
	bne.w noChoice
checked
	bsr.w activeSpeedCpu
	bne.w noChoice
	movea.l Insn.Op(a6), a0
	addq.l #3, a0
	bsr.w copyUntil
	bne.w done
	move.l Insn.OpBytes(a6), d0
	subq.l #3, d0
	add.l d0, Insn.Pending(a6)
	lea Automatic(pc), a0
	cmpi.l #1, d4
	beq.w emit
	lea ShortOnly(pc), a0
	cmpi.l #2, d4
	beq.w emit
	lea Jump(pc), a0
emit
	moveq #5, d0
	bsr.w insnCopy
	bne.w done
	bra.w localOperand
done
	rts
Automatic	.byte ".mota"
ShortOnly	.byte ".mots"
Jump	.byte ".motj"
	.align 2
	.bend  ; speedBranch

; D0=1 automatic, 2 short-only, 3 jump, zero for all other spellings.
branchKind	.block
	movea.l Insn.Op(a6), a0
	move.l Insn.OpBytes(a6), d0
	cmpi.l #3, d0
	blo.w miss
	move.b (a0), d1
	ori.b #32, d1
	cmpi.b #'j', d1
	beq.w jump
	cmpi.b #'b', d1
	bne.w miss
	moveq #3, d0
	lea Names(pc), a1
	bsr.w findByTable
	beq.w done
	move.l Insn.OpBytes(a6), d0
	subq.l #3, d0
	beq.w bare
	addq.l #3, a0
	lea Widths(pc), a1
	bra.w findByTable
bare
	moveq #1, d0
done
	rts
jump
	lea Jumps(pc), a1
	bra.w findByTable
miss
	moveq #0, d0
	rts
Jumps
	.byte 3, 3, "jsr", 3, 3, "jmp", 0
Names
	.byte 1, 3, "bra", 1, 3, "bsr", 1, 3, "bhi", 1, 3, "bls"
	.byte 1, 3, "bcc", 1, 3, "bhs", 1, 3, "bcs", 1, 3, "blo"
	.byte 1, 3, "bne", 1, 3, "beq", 1, 3, "bvc", 1, 3, "bvs"
	.byte 1, 3, "bpl", 1, 3, "bmi", 1, 3, "bge", 1, 3, "blt"
	.byte 1, 3, "bgt", 1, 3, "ble", 0
Widths
	.byte 1, 5, ".auto", 2, 10, ".autoshort"
	.byte 2, 2, ".s", 2, 2, ".b", 0
	.align 2
	.bend  ; branchKind
