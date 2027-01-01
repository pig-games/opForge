; Source profile policy. The generic reader requests an optional import.
; @opforge-owner: opforge.packages.source_import
	.module opforge.packages.source_import
	.cpu 68020
	.use opforge.packages.source_profiles as profiles
	.use opforge.packages.format as package
	.use opforge.packages.names as names
	.use opforge.platform.digest as digest
	.pub
MODULE_BYTES = 10
STANDARD_GROUP = 1
MOVE_GROUP = 2
EQUAL_GROUP = 4
CARRY_GROUP = 8
RESTORE_GROUP = 16
LINKAGE_GROUP = 32
MASK_GROUP = 64
MULTIPLY_GROUP = 128
SPEED_GROUP = 256
SECTION_OP = 25
EQU_OP = 26
SET_OP = 27
SPEED_SMALL_VALUE = 28
SPEED_ZERO_CHECK = 29
SPEED_WORD_PLUS = 30
SPEED_WORD_COMPARE = 31
SPEED_PLUS_BYTE = 32
SPEED_PLUS_WORD = 33
SPEED_PLUS_LONG = 34
SPEED_MINUS_BYTE = 35
SPEED_MINUS_WORD = 36
SPEED_MINUS_LONG = 37
	.priv
RESERVED_OP = 12
SDK_FIELD = 13
SDK_STRUCTURE = 14
SDK_ENUM = 15
SDK_BITDEF = 16
WORD_MULTIPLY = 21
RAW_MASK = 22
SDK_EXPORT = 23
SDK_IMPORT = 24
ADDRESS_MOVE = 17
SHORT_EQ = 18
SHORT_CS = 19
RESTORE = 20
	.pub
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0/D0=physical source/bytes,D1=profile,A1=package,D2=adapter selection.
; A0/D1=optional import and length, D2=group bit. D0/CCR=status.
; Preserve all other registers. All selections are direct, without aliases.
required	.block
	movem.l d3-d6/a1-a5, -(sp)
	cmpi.w #profiles.MOT, d1
	bne.w none
	movea.l a0, a2
	lea 0(a0, d0.l), a3
	movea.l a1, a0
	bsr.w family
	bne.w none
	tst.l d2
	bne.w instruction
	bsr.w nextWord
	beq.w none
	movea.l a0, a5
	bsr.w find
	tst.l d0
	bne.w found
	cmpi.b #'.', (a5)
	beq.w none
	bsr.w nextWord
	beq.w none
	bsr.w find
	tst.l d0
	beq.w none
found
	cmpi.l #SPEED_SMALL_VALUE, d0
	bhs.w none
	cmpi.l #RESERVED_OP, d0
	beq.w none
	cmpi.l #SDK_EXPORT, d0
	bhs.w admitted
	cmpi.l #ADDRESS_MOVE, d0
	bhs.w none
admitted
	moveq #STANDARD_GROUP, d2
	lea ImportText(pc), a0
	move.l #ImportEnd-ImportText, d1
	bra.w done
instruction
	lea SpeedImport(pc), a0
	move.l #SpeedEnd-SpeedImport, d1
	cmpi.l #SPEED_GROUP, d2
	beq.w done
	lea LinkageImport(pc), a0
	moveq #LinkageEnd-LinkageImport, d1
	cmpi.l #LINKAGE_GROUP, d2
	beq.w done
	lea MaskImport(pc), a0
	moveq #MaskEnd-MaskImport, d1
	cmpi.l #MASK_GROUP, d2
	beq.w done
	lea MoveImport(pc), a0
	moveq #MoveEnd-MoveImport, d1
	cmpi.l #MOVE_GROUP, d2
	beq.w done
	lea EqualImport(pc), a0
	moveq #EqualEnd-EqualImport, d1
	cmpi.l #EQUAL_GROUP, d2
	beq.w done
	lea CarryImport(pc), a0
	moveq #CarryEnd-CarryImport, d1
	cmpi.l #CARRY_GROUP, d2
	beq.w done
	lea MultiplyImport(pc), a0
	moveq #MultiplyEnd-MultiplyImport, d1
	cmpi.l #MULTIPLY_GROUP, d2
	beq.w done
	lea RestoreImport(pc), a0
	moveq #RestoreEnd-RestoreImport, d1
	cmpi.l #RESTORE_GROUP, d2
	beq.w done
none
	suba.l a0, a0
	moveq #0, d1
done
	movem.l (sp)+, d3-d6/a1-a5
	moveq #0, d0
	rts
	.bend  ; required
ModuleName	.byte "compat.mot", 0
; The adapter requests each instruction group only on a checked match.
SpeedImport	.byte ".use compat.mot (SPEED_MOVEQ,SPEED_TSTW,SPEED_ADDIW,SPEED_CMPIW"
	.byte ",SPEED_ADDB,SPEED_ADDW,SPEED_ADDL,SPEED_SUBB,SPEED_SUBW,SPEED_SUBL)"
SpeedEnd
LinkageImport	.byte ".use compat.mot (XDEF,XREF)"
LinkageEnd
MaskImport	.byte ".use compat.mot (MOT_MASK3)"
MaskEnd
MoveImport	.byte ".use compat.mot (MOVE.L,MOVE.W)"
MoveEnd
EqualImport	.byte ".use compat.mot (SHORT_BEQ)"
EqualEnd
CarryImport	.byte ".use compat.mot (SHORT_BCS)"
CarryEnd
MultiplyImport	.byte ".use compat.mot (WORD_FMUL)"
MultiplyEnd
RestoreImport	.byte ".use compat.mot (RESTORE_A)"
RestoreEnd
ImportText	.byte ".use compat.mot ("
ImportNames	.byte "INCLUDE,INCBIN,EVEN,CNOP,DC.B,DC.W,DC.L,DCB.B,DCB.W,DCB.L,DS.B,DS.W,DS.L"
	.byte ",STRUCTURE,APTR,BYTE,UBYTE,WORD,UWORD,LONG,ULONG,ENUM,EITEM,STRUCT,LABEL,BITDEF,EQU,SET,SECTION"
PREFIX_BYTES = ImportNames-ImportText
	.byte ")"
ImportEnd
	.byte 0
	.align 2
	.include "source_review.i"
	.include "source_validation.i"
	.priv
	.include "source_operands.i"
	.include "source_helpers.i"
	.pub
; A2/A3=cursor/end. A0/D0=bounded word/bytes, A2 advanced. CCR reflects D0.
nextWord	.block
skip
	cmpa.l a3, a2
	bhs.w begin
	cmpi.b #' ', (a2)
	bhi.w begin
	addq.l #1, a2
	bra.w skip
begin
	movea.l a2, a0
scan
	cmpa.l a3, a2
	bhs.w done
	cmpi.b #' ', (a2)
	bls.w done
	cmpi.b #';', (a2)
	beq.w done
	addq.l #1, a2
	bra.w scan
done
	move.l a2, d0
	sub.l a0, d0
	rts
	.bend  ; nextWord

	.pub
; A0/D0=keyword/length. Return rule ID or zero. Preserve A2/A3.
find	.block
	lea Rules(pc), a1
	bra.w findByTable
	.bend  ; find

	.pub
; A0/D0=keyword/length. Return a nonzero operation identity for each
; reserved spelling, even when two operations share an operand rule.
; D0/CCR=identity or zero, A1/D1-D4 scratch. Other registers preserved.
operationIdentity	.block
	bsr.w find
	beq.w done
	move.l a1, d0
	lea Rules(pc), a1
	sub.l a1, d0
done
	rts
	.bend  ; operationIdentity

; A0/D0=keyword/length. Z on an equate. D0-D2/A1 scratch.
isEquate	.block
	movem.l d3-d4, -(sp)
	lea EquateRule(pc), a1
	bsr.w findByTable
	movem.l (sp)+, d3-d4
	cmpi.l #EQU_OP, d0
	rts
	.bend  ; isEquate

; A0/D0=statement head. Return one for a field declaration.
definesOperand	.block
	move.l d3, -(sp)
	lea FieldRules(pc), a1
	bsr.w findByTable
	move.l (sp)+, d3
	cmpi.l #SDK_FIELD, d0
	seq d0
	andi.l #1, d0
	rts
	.bend  ; definesOperand
; A0/D0=translated prior-name directive (without dot). Only the
; negative guard can introduce an SDK alias. D0=-1 for it, zero otherwise.
priorOperand	.block
	move.l d3, -(sp)
	lea AliasGuard(pc), a1
	bsr.w findByTable
	move.l (sp)+, d3
	neg.l d0
	rts
AliasGuard	.byte 1, 6, "ifndef", 0
	.align 2
	.bend  ; priorOperand
findByTable	jmp profiles.findByTable
	.priv
Rules
	.byte 1, 4, "even"
	.byte 2, 4, "cnop"
	.byte 3, 7, "include"
	.byte 3, 6
BinaryKeyword	.byte "incbin"
	.byte 4, 4, "dc.b"
	.byte 5, 4, "dc.w"
	.byte 6, 4, "dc.l"
	.byte 7, 5, "dcb.b"
	.byte 8, 5, "dcb.w"
	.byte 9, 5, "dcb.l"
	.byte 10, 4, "ds.b"
	.byte 10, 4, "ds.w"
	.byte 10, 4, "ds.l"
	.byte 11, 10, ".statement"
	.byte 11, 6, ".macro"
	.byte 11, 8, ".segment"
	.byte 11, 4, ".for"
	.byte 11, 3, ".if"
	.byte 11, 6, ".ifdef"
	.byte 11, 7, ".ifndef"
	.byte SDK_STRUCTURE, 9, "structure"
	.byte SDK_STRUCTURE, 6, "struct"
	.byte SDK_ENUM, 4, "enum"
	.byte SDK_BITDEF, 6, "bitdef"
; These instruction helpers require explicit selection.
	.byte ADDRESS_MOVE, 6, "move.l"
	.byte ADDRESS_MOVE, 6, "move.w"
	.byte SHORT_EQ, 9, "short_beq"
	.byte SHORT_CS, 9, "short_bcs"
	.byte RESTORE, 9, "restore_a"
	.byte WORD_MULTIPLY, 9, "word_fmul"
	.byte RAW_MASK, 9, "mot_mask3"
SpeedRules
	.byte SPEED_SMALL_VALUE, 11, "speed_moveq"
	.byte SPEED_ZERO_CHECK, 10, "speed_tstw"
	.byte SPEED_WORD_PLUS, 11, "speed_addiw"
	.byte SPEED_WORD_COMPARE, 11, "speed_cmpiw"
	.byte SPEED_PLUS_BYTE, 10, "speed_addb"
	.byte SPEED_PLUS_WORD, 10, "speed_addw"
	.byte SPEED_PLUS_LONG, 10, "speed_addl"
	.byte SPEED_MINUS_BYTE, 10, "speed_subb"
	.byte SPEED_MINUS_WORD, 10, "speed_subw"
	.byte SPEED_MINUS_LONG, 10, "speed_subl"
; Reserved spellings cannot serve as aliases for different operations.
	.byte RESERVED_OP, 2, "ds"
	.byte RESERVED_OP, 3, "dcb"
	.byte SECTION_OP, 7, "section"
	.byte SET_OP, 3, "set"
	.byte RESERVED_OP, 4, "chip"
	.byte RESERVED_OP, 3, "bss"
	.byte SDK_EXPORT, 4, "xdef"
	.byte SDK_IMPORT, 4, "xref"
	.byte RESERVED_OP, 5, "macro"
	.byte RESERVED_OP, 6, "incdir"
	.byte RESERVED_OP, 4, "endm"
	.byte RESERVED_OP, 2, "if"
	.byte RESERVED_OP, 3, "ifd"
	.byte RESERVED_OP, 4, "ifnd"
	.byte RESERVED_OP, 4, "ifeq"
	.byte RESERVED_OP, 4, "ifne"
	.byte RESERVED_OP, 4, "else"
	.byte RESERVED_OP, 4, "endc"
	.byte RESERVED_OP, 5, "endif"
; Subsets for the two spelling checks on each source line. Keep each
; spelling in Rules exactly once, with the same case folding as find.
FieldRules
	.byte SDK_FIELD, 4, "aptr"
	.byte SDK_FIELD, 5, "label"
	.byte SDK_FIELD, 4, "byte"
	.byte SDK_FIELD, 5, "ubyte"
	.byte SDK_FIELD, 4, "word"
	.byte SDK_FIELD, 5, "uword"
	.byte SDK_FIELD, 4, "long"
	.byte SDK_FIELD, 5, "ulong"
	.byte SDK_FIELD, 5, "eitem"
EquateRule
	.byte EQU_OP, 3, "equ"
	.byte 0
	.align 2
	.endsection
	.endmodule
