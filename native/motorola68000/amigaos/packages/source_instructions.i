; @opforge-owner: opforge.packages.source_translation
	.pub
InstructionState	.struct
Aliases	.long ?
Selection	.long ?  ; optional reviewed import for this line
OwnerBytes	.long ?
Owner	.byte ?
.endstruct
OWNER_CAPACITY = 256
INSTRUCTION_STATE_BYTES = InstructionState.Owner+OWNER_CAPACITY
	.priv
Insn	.struct
State	.long ?
Package	.long ?
Input	.long ?
Output	.long ?
Pending	.long ?
Op	.long ?
OpBytes	.long ?
Args	.long ?
Star	.long ?
.endstruct
INSN_BYTES = Insn.Star+4
OP_DATA = 1
OP_IMPLIED = 2
OP_MOVE_W = 3
OP_MOVE_L = 4
OP_ABSOLUTE = 5
OP_PERM = 6
OP_BEQ = 7
OP_BCS = 8
OP_MOVEM = 9
OP_OTHER = 10
OP_USE = 11
OP_DECLARATION = 12
OP_STATEMENT = 13
OP_LINKAGE = 14
OP_STOREM3 = 15
OP_SINGLE = 16
OP_MOVEA_L = 17
OP_FMUL = 18

	.pub
; Translate a single active physical line. A0/D0=input/bytes, A1/D1=separate
; output/capacity, A2=reader-local state, A3=validated active package.
; D0/CCR=status, D1=written bytes (zero retains the input). Others preserved.
instructionLine	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #INSN_BYTES, sp
	movea.l sp, a6
	move.l a2, Insn.State(a6)
	move.l a3, Insn.Package(a6)
	move.l a0, Insn.Input(a6)
	move.l a0, Insn.Pending(a6)
	move.l a1, Insn.Output(a6)
	movea.l a1, a5
	lea 0(a1, d1.l), a4
	movea.l a0, a2
	lea 0(a0, d0.l), a3
	bsr.w codeBounds
	bsr.w nextWord
	beq.w unchanged
	cmpi.b #':', -1(a2)
	beq.w colon
	cmpa.l Insn.Input(a6), a0
	bne.w operation
	; Column-one plain labels can omit the colon. Do not steal an
	; assignment, directive or known instruction as a new local owner.
	bsr.w insnIdent
	bne.w operation
	bsr.w mnemonic
	beq.w operation
	move.l d0, d6
	bsr.w nextWord
	beq.w remember
	bsr.w operationKind
	tst.l d5
	beq.w unchanged
remember
	movea.l Insn.Input(a6), a0
	move.l d6, d0
	bsr.w setOwner
	bne.w failed
	move.l Insn.Op(a6), d1
	beq.w unchanged
	cmpi.l #OP_DATA, d5
	bne.w operands
	; The statement binder only admits an explicit label. This position
	; is unambiguous after a column-one identifier and a known data head.
	movea.l Insn.Input(a6), a0
	move.l d6, d0
	jsr profileImport.operationIdentity
	bne.w failedLabel
	adda.l d6, a0
	bsr.w copyUntil
	bne.w failed
	cmpa.l a4, a5
	bhs.w failedLabel
	move.b #':', (a5)+
	bra.w operands
failedLabel
	moveq #1, d0
	bra.w failed
colon
	subq.l #1, d0
	beq.w unchanged
	cmpi.b #'.', (a0)
	bne.w global
	addq.l #1, a0
	subq.l #1, d0
	bsr.w insnIdent
	bne.w unchanged
	subq.l #1, a0
	bsr.w insertOwner
	bne.w failed
	bra.w afterLabel
global
	bsr.w insnIdent
	bne.w afterLabel
	bsr.w mnemonic
	beq.w afterLabel
	bsr.w setOwner
	bne.w failed
afterLabel
	bsr.w nextWord
	beq.w finish
operation
	bsr.w operationKind
	tst.l d5
	beq.w finish
operands
	cmpi.l #OP_LINKAGE, d5
	bne.w statement
	; Keep the automatic selection within the bounded token record.
	movea.l Insn.State(a6), a0
	move.l #profileImport.LINKAGE_GROUP, InstructionState.Selection(a0)
	bra.w finish
statement
	cmpi.l #OP_STATEMENT, d5
	bne.w import
	; An exact provider literal could otherwise hide a conflicting local
	; overload before the selected definition reaches validation.
	bsr.w nextWord
	beq.w finish
	jsr profileImport.find
	cmpi.l #profileImport.SECTION_OP, d0
	bhs.w failedLabel
	bra.w finish
import
	cmpi.l #OP_USE, d5
	bne.w ordinary
	bsr.w checkInsnAliases
	bne.w failed
	bra.w finish
ordinary
	bsr.w skip
	move.l a2, Insn.Args(a6)
	tst.l Insn.Star(a6)
	beq.w adapt
	bsr.w commentEnd
adapt
	cmpi.l #OP_DATA, d5
	beq.w finish
	movea.l Insn.Args(a6), a2
	cmpa.l a3, a2
	bhs.w finish
	bsr.w adaptOperand
	bne.w failed
finish
	cmpa.l Insn.Output(a6), a5
	bne.w flush
	tst.l Insn.Star(a6)
	beq.w unchanged
flush
	movea.l a3, a0
	bsr.w copyUntil
	bne.w failed
	move.l a5, d1
	sub.l Insn.Output(a6), d1
	bra.w success
unchanged
	moveq #0, d1
success
	moveq #0, d0
failed
	adda.w #INSN_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; instructionLine

	.priv
; A2/A3=input/end. End at the first semicolon. Quoted rows do not
; participate in trailing-star recognition. D0-D1/A0 scratch.
codeBounds	.block
	clr.l Insn.Star(a6)
	clr.l Insn.Op(a6)
	movea.l a2, a0
scan
	cmpa.l a3, a0
	bhs.w trim
	move.b (a0)+, d0
	cmpi.b #';', d0
	beq.w comment
	cmpi.b #34, d0
	beq.w quoted
	cmpi.b #39, d0
	beq.w quoted
	cmpi.b #'*', d0
	bne.w scan
	tst.l Insn.Star(a6)
	bne.w scan
	move.l a0, Insn.Star(a6)
	bra.w scan
quoted
	clr.l Insn.Star(a6)
	rts
comment
	lea -1(a0), a3
trim
	cmpa.l a2, a3
	bls.w done
	cmpi.b #' ', -1(a3)
	bhi.w done
	subq.l #1, a3
	bra.w trim
done
	rts
	.bend  ; codeBounds

; A0/D0=word. D5=adapter case or zero. Other instructions remain package
; owned. Preserve A2-A6/D6-D7 and the original keyword view in the frame.
operationKind	.block
	move.l a0, Insn.Op(a6)
	move.l d0, Insn.OpBytes(a6)
	lea Operations(pc), a1
	bsr.w findByTable
	move.l d0, d5
	beq.w lookup
	cmpi.l #OP_DECLARATION, d5
	bne.w done
	moveq #0, d5
	rts
lookup
	cmpi.b #'.', (a0)
	beq.w done
	move.l Insn.OpBytes(a6), d0
	bsr.w mnemonic
	bne.w done
	moveq #OP_OTHER, d5
done
	rts
	.bend  ; operationKind
Operations	.byte OP_USE, 4, ".use"
	.byte OP_LINKAGE, 4, "xdef", OP_LINKAGE, 4, "xref"
	.byte OP_STATEMENT, 10, ".statement"
	.byte OP_DECLARATION, 3, "equ", OP_DECLARATION, 3, "set"
	.byte OP_DECLARATION, 5, "macro"
	.byte OP_DATA, 4, "dc.b", OP_DATA, 4, "dc.w", OP_DATA, 4, "dc.l"
	.byte OP_IMPLIED, 3, "nop", OP_IMPLIED, 3, "rts", OP_IMPLIED, 3, "rte"
	.byte OP_IMPLIED, 3, "rtr", OP_IMPLIED, 5, "reset", OP_IMPLIED, 7, "illegal"
	.byte OP_IMPLIED, 5, "trapv"
	.byte OP_MOVE_W, 6, "move.w", OP_MOVE_L, 6, "move.l"
	.byte OP_ABSOLUTE, 6, "move.b", OP_ABSOLUTE, 4, "btst"
	.byte OP_PERM, 4, "perm", OP_BEQ, 3, "beq", OP_BCS, 3, "bcs"
	.byte OP_STOREM3, 7, "storem3"
	.byte OP_SINGLE, 7, "fmove.s", OP_FMUL, 6, "fmul.s", OP_SINGLE, 6, "fsub.s"
	.byte OP_MOVEA_L, 7, "movea.l"
	.byte OP_MOVEM, 7, "movem.l", 0
	.align 2

; A0/D0=word. Z iff a package operation. Preserve all registers.
mnemonic	.block
	movem.l d0/a3, -(sp)
	movea.l Insn.Package(a6), a3
	bsr.w reservedMnemonic
	eori.l #1, d0
	movem.l (sp)+, d0/a3
	rts
	.bend  ; mnemonic

	.pub
; A0/D0=nonempty candidate name/bytes, A3=validated active package.
; D0/CCR=nonzero if reserved by this package. Other registers preserved.
reservedMnemonic	.block
	move.l d1, -(sp)
	moveq #2, d1
	jsr profileImport.dictionaryMatch
	movem.l (sp)+, d1
	rts
	.bend  ; reservedMnemonic

	.priv

; A0/D0=nonempty identifier. Keep an owned spelling across source refills.
setOwner	.block
	cmpi.l #OWNER_CAPACITY, d0
	bhi.w reject
	movea.l Insn.State(a6), a1
	move.l d0, InstructionState.OwnerBytes(a1)
	lea InstructionState.Owner(a1), a1
copy
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copy
	rts
	.bend  ; setOwner

; A0=period. Replace only this period, using a decimal owner length so
; a_b + c and a + b_c remain distinct. A2/A3 and D5-D7 preserved.
insertOwner	.block
	bsr.w copyUntil
	bne.w done
	addq.l #1, Insn.Pending(a6)
	lea LocalPrefix(pc), a0
	moveq #LocalEnd-LocalPrefix, d0
	bsr.w insnCopy
	bne.w done
	movea.l Insn.State(a6), a1
	move.l InstructionState.OwnerBytes(a1), d0
	beq.w reject
	move.l a4, d1
	sub.l a5, d1
	cmpi.l #5, d1
	blo.w reject
	cmpi.w #100, d0
	blo.w tens
	divu.w #100, d0
	addi.b #'0', d0
	move.b d0, (a5)+
	swap d0
	bra.w pair
tens
	cmpi.w #10, d0
	blo.w ones
pair
	andi.l #$ffff, d0
	divu.w #10, d0
	addi.b #'0', d0
	move.b d0, (a5)+
	swap d0
ones
	addi.b #'0', d0
	move.b d0, (a5)+
	move.b #'_', (a5)+
	move.l InstructionState.OwnerBytes(a1), d0
	lea InstructionState.Owner(a1), a0
	bsr.w insnCopy
	bne.w done
	cmpa.l a4, a5
	bhs.w reject
	move.b #'_', (a5)+
	moveq #0, d0
done
	rts
	.bend  ; insertOwner
LocalPrefix	.byte "__mot_local_"
LocalEnd
	.align 2

; A0=end. Append the pending source prefix. D0/D1/A0 scratch.
copyUntil	.block
	move.l a0, d0
	movea.l Insn.Pending(a6), a0
	sub.l a0, d0
	bcs.w reject
	add.l d0, Insn.Pending(a6)
	bra.w insnCopy
	.bend  ; copyUntil

; A0/D0=bounded bytes, A5/A4=output cursor/limit. D1 scratch.
insnCopy	.block
	move.l a4, d1
	sub.l a5, d1
	cmp.l d1, d0
	bhi.w reject
	tst.l d0
	beq.w done
loop
	move.b (a0)+, (a5)+
	subq.l #1, d0
	bne.w loop
done
	rts
	.bend  ; insnCopy

; A0/D0=bounded identifier. Return Z iff ASCII [A-Za-z_][A-Za-z0-9_]*.
insnIdent	.block
	movem.l d0-d2/a0, -(sp)
	move.l d0, d2
	beq.w no
	move.b (a0), d0
	subi.b #'0', d0
	cmpi.b #9, d0
	bls.w no
next
	move.b (a0)+, d0
	bsr.w nameChar
	bne.w no
	subq.l #1, d2
	bne.w next
	bra.w done
no
	moveq #1, d0
done
	movem.l (sp)+, d0-d2/a0
	rts
	.bend  ; insnIdent

; A2/A3=operand span. Return A2 at the final comma operand, excluding
; initial whitespace. Does not split or edit the original operand string.
lastOperand	.block
	movea.l a3, a0
scan
	cmpa.l a2, a0
	bls.w done
	cmpi.b #',', -(a0)
	bne.w scan
	lea 1(a0), a2
	bra.w skip
done
	rts
	.bend  ; lastOperand

; A2/A3=operand and comment tail, D5=adapter case. Remove only prose
; after complete operands. Keep arithmetic-looking tails for validation.
commentEnd	.block
	move.l a3, -(sp)
	movea.l Insn.Star(a6), a2
	moveq #0, d6
word
	bsr.w nextWord
	beq.w prose
	move.b (a0), d0
	ori.b #32, d0
	subi.b #'a', d0
	cmpi.b #'z'-'a', d0
	bhi.w prose
	addq.l #1, d6
	cmpi.l #2, d6
	blo.w word
prose
	tst.l d6
	beq.w retain
	movea.l Insn.Args(a6), a2
	movea.l Insn.Star(a6), a3
	subq.l #1, a3
	cmpa.l a2, a3
	blo.w retain
	bne.w separated
	cmpi.l #OP_IMPLIED, d5
	beq.w accepted
	bra.w retain
separated
	cmpi.b #' ', -1(a3)
	bhi.w retain
trim
	subq.l #1, a3
	cmpa.l a2, a3
	bls.w retain
	cmpi.b #' ', -1(a3)
	bls.w trim
	cmpi.l #OP_DATA, d5
	beq.w data
	bsr.w lastOperand
	move.l a3, d0
	sub.l a2, d0
	beq.w retain
	cmpi.b #'.', (a2)
	bne.w reg
	cmpi.l #2, d6
	bne.w retain
	lea 1(a2), a0
	subq.l #1, d0
	bsr.w insnIdent
	beq.w accepted
	bra.w retain
reg
	cmpi.l #2, d0
	bne.w memory
	movea.l a2, a0
	bsr.w registerKind
	tst.l d0
	bne.w accepted
	bra.w retain
memory
	movea.l a3, a1
	cmpi.b #'+', -1(a1)
	bne.w base
	subq.l #1, a1
base
	move.l a1, d0
	sub.l a2, d0
	cmpi.l #4, d0
	blo.w retain
	cmpi.b #')', -1(a1)
	bne.w retain
	cmpi.b #'(', -4(a1)
	bne.w retain
	lea -3(a1), a0
	bsr.w registerKind
	cmpi.l #REG_ADDRESS, d0
	blo.w retain
	move.l a1, d0
	sub.l a2, d0
	subq.l #4, d0
	beq.w accepted
	cmpi.l #1, d0
	bne.w named
	cmpi.b #'-', (a2)
	beq.w accepted
named
	movea.l a2, a0
	bsr.w insnIdent
	beq.w accepted
	bra.w retain
data
	cmpi.l #2, d6
	bne.w retain
constant
	bsr.w skip
	bsr.w literal
	bne.w retain
	cmpa.l a3, a2
	beq.w accepted
	cmpi.b #',', (a2)+
	beq.w constant
retain
	movea.l (sp), a3
	clr.l Insn.Star(a6)
accepted
	addq.l #4, sp
	rts
	.bend  ; commentEnd

REG_DATA = 1
REG_ADDRESS = 2
REG_STACK = 3
; A0 points to two bytes. D0=register class or 0, D1 scratch.
registerKind	.block
	move.b (a0), d1
	ori.b #32, d1
	moveq #REG_DATA, d0
	cmpi.b #'d', d1
	beq.w number
	moveq #REG_ADDRESS, d0
	cmpi.b #'a', d1
	beq.w number
	cmpi.b #'s', d1
	bne.w no
	move.b 1(a0), d1
	ori.b #32, d1
	cmpi.b #'p', d1
	bne.w no
	moveq #REG_STACK, d0
	rts
number
	move.b 1(a0), d1
	subi.b #'0', d1
	cmpi.b #7, d1
	bls.w done
no
	moveq #0, d0
done
	rts
	.bend  ; registerKind

; A2/A3=complete operand span. Only final plain dot-name references
; acquire a local prefix. Leave widths, field access and .1 intact.
adaptOperand	.block
	movea.l Insn.State(a6), a0
	move.l InstructionState.Aliases(a0), d7
	cmpi.l #OP_FMUL, d5
	bne.w otherSingle
	andi.l #profiles.WORD_MULTIPLY, d7
	beq.w singleOperand
	jsr profileImport.wordMultiply
	bne.w singleOperand
	lea MultiplyName(pc), a1
	move.l #profileImport.MULTIPLY_GROUP, d7
	bra.w selectHelper
otherSingle
	cmpi.l #OP_SINGLE, d5
	beq.w singleOperand
	cmpi.l #OP_MOVEA_L, d5
	beq.w scaledMove
	cmpi.l #OP_MOVE_W, d5
	beq.w moveOp
	cmpi.l #OP_MOVE_L, d5
	beq.w moveOp
	cmpi.l #OP_ABSOLUTE, d5
	beq.w absoluteWidth
	cmpi.l #OP_PERM, d5
	beq.w octal
	cmpi.l #OP_BEQ, d5
	beq.w shortEq
	cmpi.l #OP_BCS, d5
	beq.w shortCs
	cmpi.l #OP_STOREM3, d5
	bne.w movemOp
	jsr profileImport.rawMask
	bne.w local
	lea MaskName(pc), a1
	moveq #profileImport.MASK_GROUP, d7
	bra.w selectHelper
movemOp
	cmpi.l #OP_MOVEM, d5
	bne.w local
	andi.l #profiles.RESTORE_ADDRESS, d7
	beq.w local
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #8, d0
	bne.w local
	cmpi.l #$28737029, (a2)  ; (sp)
	bne.w local
	cmpi.w #$2b2c, 4(a2)  ; +,
	bne.w local
	cmpi.b #'a', 6(a2)
	bne.w local
	move.b 7(a2), d0
	subi.b #'0', d0
	cmpi.b #6, d0
	bhi.w reject
	lea RestoreName(pc), a1
	moveq #profileImport.RESTORE_GROUP, d7
	bra.w selectHelper
moveOp
	cmpi.l #OP_MOVE_L, d5
	bne.w width
	cmpi.b #'(', (a2)
	beq.w scaledMove
width
	cmpi.b #'#', (a2)
	beq.w absoluteWidth
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #5, d0
	bne.w local
	cmpi.b #',', 2(a2)
	bne.w local
	movea.l a2, a0
	bsr.w registerKind
	cmpi.l #REG_DATA, d0
	bne.w local
	lea 3(a2), a0
	bsr.w registerKind
	cmpi.l #REG_ADDRESS, d0
	bne.w local
	; Register spelling and width belong to the checked statement.
	movea.l Insn.State(a6), a0
	move.l #profileImport.MOVE_GROUP, InstructionState.Selection(a0)
	moveq #0, d0
	rts
shortEq
	andi.l #profiles.SHORT_EQUAL, d7
	bra.w branch
shortCs
	andi.l #profiles.SHORT_CARRY, d7
branch
	tst.l d7
	beq.w local
	movea.l a2, a0
	move.l a3, d0
	sub.l a2, d0
	cmpi.b #'.', (a0)
	bne.w target
	addq.l #1, a0
	subq.l #1, d0
target
	bsr.w insnIdent
	bne.w local  ; the checked short helper has a plain-name signature
	lea EqualName(pc), a1
	moveq #profileImport.EQUAL_GROUP, d7
	cmpi.l #OP_BEQ, d5
	beq.w selectHelper
	lea CarryName(pc), a1
	moveq #profileImport.CARRY_GROUP, d7
selectHelper
	; The CLI selected this alias. Route only matching calls to the
	; original statement key and leave every other operand on the CPU path.
	movea.l Insn.State(a6), a0
	move.l d7, InstructionState.Selection(a0)
	movea.l Insn.Op(a6), a0
	bsr.w copyUntil
	bne.w done
	move.l Insn.OpBytes(a6), d0
	add.l d0, Insn.Pending(a6)
	movea.l a1, a0
	moveq #9, d0
	bsr.w insnCopy
	bne.w done
local
	bra.w localOperand
done
	rts
	.bend  ; adaptOperand

; A3=end. Reload the original arguments if a compact width rule missed.
localOperand	.block
	movea.l Insn.Args(a6), a2
	bsr.w lastOperand
	cmpa.l a3, a2
	bhs.w keep
	cmpi.b #'.', (a2)
	bne.w keep
	lea 1(a2), a0
	move.l a3, d0
	sub.l a0, d0
	bsr.w insnIdent
	bne.w keep
	movea.l a2, a0
	bra.w insertOwner
keep
	moveq #0, d0
	rts
	.bend  ; localOperand
EqualName	.byte "SHORT_BEQ"
CarryName	.byte "SHORT_BCS"
MultiplyName	.byte "WORD_FMUL"
MaskName	.byte "MOT_MASK3"
RestoreName	.byte "RESTORE_A"
SizeWord	.byte ".w"
SizeLong	.byte ".l"
	.align 2

	.include "source_single.i"

; A2/A3=operands. Supply the implicit .W only for (An,Dn*scale),An.
; Leave the checked scale and extension encoding to the CPU package.
scaledMove	.block
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #12, d0
	blo.w localOperand
	cmpi.b #'(', (a2)
	bne.w localOperand
	cmpi.b #',', 3(a2)
	bne.w localOperand
	cmpi.b #'*', 6(a2)
	bne.w localOperand
	cmpi.b #')', 8(a2)
	bne.w localOperand
	cmpi.b #',', 9(a2)
	bne.w localOperand
	lea 1(a2), a0
	bsr.w registerKind
	cmpi.l #REG_ADDRESS, d0
	bne.w localOperand
	lea 4(a2), a0
	bsr.w registerKind
	cmpi.l #REG_DATA, d0
	bne.w localOperand
	lea 10(a2), a0
	bsr.w registerKind
	cmpi.l #REG_ADDRESS, d0
	bne.w localOperand
	lea 12(a2), a0
	cmpa.l a3, a0
	beq.w insert
	cmpi.b #' ', (a0)
	bhi.w localOperand
tail
	addq.l #1, a0
	cmpa.l a3, a0
	bhs.w localOperand
	cmpi.b #' ', (a0)
	bls.w tail
	cmpi.b #'*', (a0)+
	bne.w localOperand
	cmpa.l a3, a0
	bne.w localOperand
	lea 12(a2), a3
insert
	lea 6(a2), a0
	bsr.w copyUntil
	bne.w done
	lea SizeWord(pc), a0
	moveq #2, d0
	bra.w insnCopy
done
	rts
	.bend  ; scaledMove

; Compact #literal,$hex only. Short absolute addresses sign-extend their
; low word. In particular $8000 and $ffff8000 select different widths.
absoluteWidth	.block
	cmpi.b #'#', (a2)+
	bne.w keep
	bsr.w literal
	bne.w keep
	cmpa.l a3, a2
	bhs.w keep
	cmpi.b #',', (a2)+
	bne.w keep
	cmpa.l a3, a2
	bhs.w keep
	cmpi.b #'$', (a2)
	bne.w keep
	bsr.w literal
	bne.w reject
	cmpa.l a3, a2
	bne.w keep
	movea.l a3, a0
	bsr.w copyUntil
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
keep
	bra.w localOperand
done
	rts
	.bend  ; absoluteWidth

; PERM #@octal,... accepts a 12-bit immediate. Convert the checked value
; to hexadecimal and retain the original comma and register operands.
octal	.block
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #2, d0
	blo.w keep
	cmpi.w #$2340, (a2)  ; #@
	bne.w keep
	addq.l #2, a2
	movea.l a2, a1
	moveq #0, d4
digit
	cmpa.l a3, a2
	bhs.w reject
	cmpi.b #',', (a2)
	beq.w registers
	moveq #0, d0
	move.b (a2)+, d0
	subi.b #'0', d0
	cmpi.b #7, d0
	bhi.w reject
	lsl.l #3, d4
	or.l d0, d4
	cmpi.l #$fff, d4
	bhi.w reject
	bra.w digit
registers
	cmpa.l a1, a2
	beq.w reject
	movea.l a2, a0
compact
	cmpi.b #' ', (a0)+
	bls.w reject
	cmpa.l a3, a0
	blo.w compact
	lea -1(a1), a0
	bsr.w copyUntil
	bne.w done
	move.l a2, Insn.Pending(a6)
	move.l a4, d1
	sub.l a5, d1
	cmpi.l #4, d1
	blo.w reject
	move.b #'$', (a5)+
	lea HexDigits(pc), a0
	moveq #8, d1
emit
	move.l d4, d0
	lsr.l d1, d0
	andi.l #15, d0
	move.b 0(a0, d0.l), (a5)+
	subq.l #4, d1
	bpl.w emit
keep
	moveq #0, d0
done
	rts
	.bend  ; octal
HexDigits	.byte "0123456789abcdef"
	.align 2

; A direct alias must not turn a different helper into one of the checked
; instruction forms before ordinary statement invocation sees the call.
; Walk selection tokens only. Normal .use still validates the full grammar.
checkInsnAliases	.block
	bsr.w aliasToken
	move.l d0, d7
next
	bsr.w aliasToken
scan
	tst.l d0
	beq.w good
	move.l d0, d6
	bsr.w aliasToken
	cmpi.l #ALIAS_AS, d0
	bne.w scan
	bsr.w aliasToken
	; An implicit selection could otherwise conceal a conflicting explicit
	; alias. Compare provider operation identities before resolution.
	cmpi.l #ALIAS_COMPAT, d7
	bne.w instruction
	cmpi.l #ALIAS_OPERATION, d0
	bhs.w checked
instruction
	cmpi.l #OP_MOVE_W, d0
	beq.w checked
	cmpi.l #OP_MOVE_L, d0
	beq.w checked
	cmpi.l #OP_FMUL, d0
	beq.w sizeAlias
	cmpi.l #OP_BEQ, d0
	blo.w next
	cmpi.l #OP_MOVEM, d0
	bhi.w next
sizeAlias
	addi.l #ALIAS_SOURCE, d0
checked
	cmpi.l #ALIAS_COMPAT, d7
	bne.w reject
	cmp.l d6, d0
	bne.w reject
	bra.w next
good
	moveq #0, d0
	rts
	.bend  ; checkInsnAliases

ALIAS_COMPAT = 20
ALIAS_AS = 21
ALIAS_OTHER = 22
ALIAS_SOURCE = 32
ALIAS_OPERATION = 64
aliasToken	.block
separator
	bsr.w skip
	cmpa.l a3, a2
	bhs.w end
	cmpi.b #',', (a2)
	beq.w advance
	cmpi.b #'(', (a2)
	bne.w start
advance
	addq.l #1, a2
	bra.w separator
start
	movea.l a2, a0
scan
	cmpa.l a3, a2
	bhs.w token
	cmpi.b #' ', (a2)
	bls.w token
	cmpi.b #',', (a2)
	beq.w token
	cmpi.b #'(', (a2)
	beq.w token
	cmpi.b #')', (a2)
	beq.w token
	addq.l #1, a2
	bra.w scan
token
	move.l a2, d0
	sub.l a0, d0
	beq.w end
	lea AliasKeywords(pc), a1
	bsr.w findByTable
	tst.l d0
	bne.w done
	move.l a2, d0
	sub.l a0, d0
	jsr profileImport.operationIdentity
	beq.w other
	addi.l #ALIAS_OPERATION, d0
	rts
other
	moveq #ALIAS_OTHER, d0
	rts
end
	moveq #0, d0
done
	rts
	.bend  ; aliasToken
AliasKeywords	.byte ALIAS_COMPAT, 10, "compat.mot", ALIAS_AS, 2, "as"
	.byte OP_MOVE_W, 6, "move.w", OP_MOVE_L, 6, "move.l"
	.byte OP_BEQ, 3, "beq", OP_BCS, 3, "bcs", OP_MOVEM, 7, "movem.l"
	.byte ALIAS_SOURCE+OP_BEQ, 9, "short_beq", ALIAS_SOURCE+OP_BCS, 9, "short_bcs"
	.byte OP_FMUL, 6, "fmul.s", ALIAS_SOURCE+OP_FMUL, 9, "word_fmul"
	.byte ALIAS_SOURCE+OP_MOVEM, 9, "restore_a", 0
	.align 2
