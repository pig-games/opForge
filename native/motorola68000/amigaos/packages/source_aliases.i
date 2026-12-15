; @opforge-owner: opforge.packages.source_profiles
SHORT_EQUAL = 1
SHORT_CARRY = 2
RESTORE_ADDRESS = 4
WORD_MULTIPLY = 8

; A0/D0=bounded CLI alias. D0/CCR=0 for one supported size policy,
; D1=bit to merge into InstructionState.Aliases. Other registers kept.
aliasMask	.block
	movem.l d2-d4/a1, -(sp)
	lea AliasNames(pc), a1
	bsr.w findByTable
	move.l d0, d1
	seq d0
	andi.l #1, d0
	movem.l (sp)+, d2-d4/a1
	rts
	.bend  ; aliasMask
AliasNames	.byte SHORT_EQUAL, 13, "short_beq=beq"
	.byte SHORT_CARRY, 13, "short_bcs=bcs"
	.byte RESTORE_ADDRESS, 17, "restore_a=movem.l"
	.byte WORD_MULTIPLY, 16, "word_fmul=fmul.s", 0
	.align 2
