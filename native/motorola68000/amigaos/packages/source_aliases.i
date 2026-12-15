; @opforge-owner: opforge.packages.source_profiles
SHORT_EQUAL = 1
SHORT_CARRY = 2
RESTORE_ADDRESS = 4
WORD_MULTIPLY = 8
LITERAL_SPEED = 16

; A0/D0=bounded CLI spelling. D0/CCR=0 for a supported alias or preset,
; D1=effective alias mask. Preserve all remaining registers.
aliasMask	.block
	movem.l d2-d4/a1, -(sp)
	lea AliasNames(pc), a1
	bra.w resolveMask
	.bend  ; aliasMask

optimizationMask	.block
	movem.l d2-d4/a1, -(sp)
	lea OptimizationNames(pc), a1
	bra.w resolveMask
	.bend  ; optimizationMask

	.priv
resolveMask	.block
	bsr.w findByTable
	move.l d0, d1
	seq d0
	andi.l #1, d0
	movem.l (sp)+, d2-d4/a1
	rts
	.bend  ; resolveMask
VASM_SPEED = SHORT_EQUAL|SHORT_CARRY|RESTORE_ADDRESS|WORD_MULTIPLY|LITERAL_SPEED
OptimizationNames	.byte VASM_SPEED, 10, "vasm-speed", 0
AliasNames	.byte SHORT_EQUAL, 13, "short_beq=beq"
	.byte SHORT_CARRY, 13, "short_bcs=bcs"
	.byte RESTORE_ADDRESS, 17, "restore_a=movem.l"
	.byte WORD_MULTIPLY, 16, "word_fmul=fmul.s", 0
	.align 2
	.pub
