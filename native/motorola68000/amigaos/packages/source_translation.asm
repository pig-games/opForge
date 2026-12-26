; Opt-in source normalization for the active package family.
; @opforge-owner: opforge.packages.source_translation
	.module opforge.packages.source_translation
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.packages.source_import as profileImport
	.use opforge.packages.source_profiles as profiles
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.priv
nextWord	jmp profileImport.nextWord
findByTable	jmp profiles.findByTable
skip	jmp profileImport.skip
nameChar	jmp profileImport.nameChar
reject	jmp profileImport.reject
literal	jmp profileImport.literal

	.pub
; Borrow one configured dictionary for this call. Instruction is a predicate
; over A0/D0=spelling/bytes, A1=Context. D0/CCR=1 on match, others kept.
Dictionary	.struct
Package	.long ?
Context	.long ?
Instruction	.long ?
.endstruct
DICTIONARY_BYTES = Dictionary.Instruction+4
	.priv
	.include "source_instructions.i"
	.include "source_conditions.i"
	.include "source_macros.i"
	.include "source_assets.i"
	.include "source_equates.i"
	.pub
SELECTION = CONDITION_BYTES+InstructionState.Selection
OPEN_GROUPS = Condition.Depth
PRIOR = Condition.Prior
UNIQUE = CONDITION_BYTES+INSTRUCTION_STATE_BYTES
STATE_BYTES = UNIQUE+4

; A0/D0=physical line/bytes, A1/D1=disjoint destination/capacity,
; A2=reader-local state, A3=borrowed Dictionary, D2=explicit aliases.
; D0/CCR=status, D1=result bytes. Preserve all remaining registers.
translate	.block
	movem.l d2-d7/a0-a6, -(sp)
	clr.l UNIQUE(a2)
	clr.l SELECTION(a2)
	move.l d0, d6
	move.l d1, d7
	movea.l a0, a4
	movea.l a1, a5
	movea.l Dictionary.Package(a3), a0
	jsr profileImport.family
	bne.w ready
	movea.l a4, a0
	move.l d6, d0
	jsr profileImport.fieldEnd
	move.l d0, d6
	movea.l a5, a1
	move.l d7, d1
	lea CONDITION_BYTES(a2), a2
	move.l d2, InstructionState.Aliases(a2)
	bsr.w instructionLine
	bne.w done
	bsr.w accept
	bne.w done
	lea -CONDITION_BYTES(a2), a2
	bsr.w macroLine
	bne.w done
	bsr.w accept
	bne.w done
	bsr.w conditionLine
	bne.w done
	bsr.w accept
	bne.w done
	jsr profileImport.normalizePath
	bne.w done
	move.l d1, UNIQUE(a2)
ready
	move.l d6, d1
	moveq #0, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
accept
	tst.l d1
	beq.w retain
	cmp.l d7, d1
	bhi.w bad
	move.l d1, d6
copy
	move.b (a1)+, (a0)+
	subq.l #1, d1
	bne.w copy
retain
	movea.l a4, a0
	movea.l a5, a1
	move.l d6, d0
	move.l d7, d1
	cmp.l d0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; translate
	.endsection
	.endmodule
