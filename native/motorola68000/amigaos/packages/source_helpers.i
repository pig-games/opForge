; @opforge-owner: opforge.packages.source_import
; A0/D7=unrecognized visible spelling, A4=active capsule, D5=declared
; operation. The only approved instruction aliases are matching short
; branches, WORD_FMUL and RESTORE_A. Keep A2/A3 and D5 for the operand pass.
helperAlias	.block
	move.l d7, d0
	lea InstructionAliases(pc), a1
	bsr.w findByTable
	tst.l d0
	beq.w dictionary
	cmp.l d5, d0
	bne.w reject
	moveq #0, d0
	rts
dictionary
	move.l a3, -(sp)
	movea.l a4, a3
	move.l d7, d0
	moveq #1, d1
	bsr.w dictionaryMatch
	movea.l (sp)+, a3
	rts
	.bend  ; helperAlias

	.pub
; A0/D0=bounded spelling,A3=package. D1=0 any dictionary entry, 1 plain
; entry, 2 instruction. D0/CCR=1 on match, zero absent, others preserved.
dictionaryMatch	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l d0, d7
	beq.w absent
	move.l d1, d5
	movea.l a0, a4
	movea.l a3, a0
	jsr names.begin
	move.l package.Header.DictionaryCount(a0), d6
entry
	tst.l d6
	beq.w absent
	subq.l #1, d6
	jsr names.next
	cmp.w package.DictionaryEntry.Length(a2), d7
	bne.w entry
	tst.l d5
	beq.w check
	tst.b package.DictionaryEntry.Roles(a2)
	bne.w entry
check
	move.w package.DictionaryEntry.Name(a2), d3
	adda.w #package.DICTIONARY_ENTRY_BYTES, a2
	moveq #0, d0
letter
	move.b 0(a4, d0.l), d1
	move.b (a2)+, d2
	cmp.b d1, d2
	beq.w equal
	ori.b #32, d1
	ori.b #32, d2
	cmp.b d1, d2
	bne.w entry
	cmpi.b #'a', d1
	blo.w entry
	cmpi.b #'z', d1
	bhi.w entry
equal
	addq.l #1, d0
	cmp.l d7, d0
	blo.w letter
	cmpi.l #2, d5
	bne.w found
	; A package also records shared directives such as .emit. Only a
	; mnemonic has instruction rows, independent of the width qualifier.
	movea.l a0, a3
	adda.l package.Header.Rows(a0), a3
	move.l package.Header.RowCount(a0), d2
instruction
	tst.l d2
	beq.w entry
	cmp.w package.Row.Name(a3), d3
	beq.w found
	adda.w #package.ROW_BYTES, a3
	subq.l #1, d2
	bra.w instruction
found
	moveq #1, d0
	bra.w done
absent
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	rts
	.bend  ; dictionaryMatch
	.priv
InstructionAliases
	.byte SHORT_EQ, 3, "beq"
	.byte SHORT_CS, 3, "bcs"
	.byte RESTORE, 7, "movem.l"
	.byte WORD_MULTIPLY, 6, "fmul.s"
	.byte 0
	.align 2

	.pub
; A0/D0=physical line. Return D0=code length. A single field name
; cannot be multiplied. For STRUCT accept only a complete literal size
; followed by a tab or a double space. Never scan inside arbitrary text.
fieldEnd	.block
	movem.l d1-d7/a0-a4, -(sp)
	move.l d0, d7
	movea.l a0, a4
	movea.l a0, a2
	lea 0(a0, d0.l), a3
	bsr.w nextWord
	beq.w retain
	; An initial star also starts a compact comment, including opaque
	; legacy title bytes. Do not consume a location assignment.
	cmpi.b #'*', (a0)
	bne.w operation
	lea 1(a0), a2
	bsr.w skip
	cmpa.l a3, a2
	bhs.w empty
	cmpi.b #'=', (a2)
	beq.w retain
empty
	moveq #0, d7
	bra.w retain
operation
	cmpa.l a4, a0
	beq.w retain
	move.l d0, d6
	bsr.w find
	cmpi.l #SDK_FIELD, d0
	beq.w field
	move.l d6, d0
	lea Extra(pc), a1
	bsr.w findByTable
	beq.w retain
	cmpi.l #1, d0
	beq.w comment
	cmpi.l #2, d0
	beq.w field
	bsr.w skip
	bsr.w identifier
	bne.w retain
	bsr.w comma
	bne.w retain
	bsr.w literal
	bne.w retain
	lea 2(a2), a1
	cmpa.l a3, a1
	bhs.w retain
	cmpi.b #9, (a2)
	beq.w comment
	cmpi.w #$2020, (a2)
	bne.w retain
	bra.w comment
field
	bsr.w skip
	bsr.w identifier
	bne.w retain
comment
	movea.l a2, a1
	bsr.w skip
	cmpa.l a1, a2
	beq.w retain
	cmpa.l a3, a2
	bhs.w retain
	cmpi.b #'*', (a2)
	bne.w retain
	move.l a1, d7
	sub.l a4, d7
retain
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a4
	rts
Extra	.byte 1, 4, "even", 1, 4, "endc", 2, 4, "bptr", 3, 6, "struct", 0
	.align 2
	.bend  ; fieldEnd
	.priv
	.pub
; A2/A3=bounded arguments. D0/CCR=0 for Dn,D4..D7,(An)+. Others preserved.
; Shared by automatic selection and validation of the reviewed statement.
rawMask	.block
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #11, d0
	bne.w bad
	.for digit in {1,4,8}
	move.b digit(a2), d0
	subi.b #'0', d0
	cmpi.b #7, d0
	bhi.w bad
	.endfor
	.for dataReg in {0,3}
	move.b dataReg(a2), d0
	ori.b #32, d0
	cmpi.b #'d', d0
	bne.w bad
	.endfor
	move.b 7(a2), d0
	ori.b #32, d0
	cmpi.b #'a', d0
	bne.w bad
	cmpi.b #'4', 4(a2)
	blo.w bad
	cmpi.b #',', 2(a2)
	bne.w bad
	cmpi.b #',', 5(a2)
	bne.w bad
	cmpi.b #'(', 6(a2)
	bne.w bad
	cmpi.b #')', 9(a2)
	bne.w bad
	cmpi.b #'+', 10(a2)
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; rawMask
	.pub
; A2/A3=operands. D0/CCR=0 for a nonnegative decimal signed-word
; immediate and FP0..FP7. Preserve A2/A3/D5-D7, scratch D1/D3-D4/A1.
wordMultiply	.block
	move.l a2, -(sp)
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #'#', (a2)+
	bne.w bad
	bsr.w literal
	bne.w bad
	cmpi.l #10, d3
	bne.w bad
	cmpi.l #32767, d4
	bhi.w bad
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #4, d0
	blo.w bad
	cmpi.b #',', (a2)+
	bne.w bad
	move.b (a2)+, d0
	ori.b #32, d0
	cmpi.b #'f', d0
	bne.w bad
	move.b (a2)+, d0
	ori.b #32, d0
	cmpi.b #'p', d0
	bne.w bad
	move.b (a2)+, d0
	subi.b #'0', d0
	cmpi.b #7, d0
	bhi.w bad
	bsr.w endOfCall
	movea.l (sp)+, a2
	rts
bad
	movea.l (sp)+, a2
	bra.w reject
	.bend  ; wordMultiply

	.priv
; A2/A3=bounded arguments,D5=declared rule. D0/CCR=status. Arithmetic,
; spelling construction and alignment remain in the reviewed statements.
helperOperands	.block
	cmpi.l #SECTION_OP, d5
	beq.w sectionOperands
	cmpi.l #SDK_EXPORT, d5
	blo.w standard
exportName
	bsr.w identifier
	bne.w reject
	movea.l a1, a0
	cmpi.l #10, d0
	blo.w spelling
	move.l d0, -(sp)
	moveq #10, d0
	lea PrivatePrefix(pc), a1
	bsr.w findByTable
	movem.l (sp)+, d0
	bne.w reject
spelling
	lea Cursors(pc), a1
	bsr.w findByTable
	bne.w reject
	bsr.w endOfCall
	beq.w done
	bsr.w comma
	bne.w reject
	bra.w exportName
standard
	cmpi.l #SDK_FIELD, d5
	beq.w field
	cmpi.l #SDK_STRUCTURE, d5
	beq.w structure
	cmpi.l #SDK_ENUM, d5
	beq.w enumeration
	cmpi.l #SDK_BITDEF, d5
	beq.w bitDefinition
	cmpi.l #ADDRESS_MOVE, d5
	beq.w addressMove
	cmpi.l #SHORT_EQ, d5
	beq.w branch
	cmpi.l #SHORT_CS, d5
	beq.w branch
	cmpi.l #RAW_MASK, d5
	beq.w rawMask
	cmpi.l #WORD_MULTIPLY, d5
	beq.w wordMultiply
	cmpi.l #RESTORE, d5
	beq.w restoreAddress
	bra.w reject
structure
	bsr.w fieldName
	bne.w reject
	bsr.w comma
	bne.w reject
	movea.l a2, a4
	bsr.w literal
	beq.w endOfCall
	movea.l a4, a2
field
	bsr.w fieldName
	bne.w reject
	bra.w endOfCall
enumeration
	bsr.w endOfCall
	beq.w done
	bsr.w literal
	bne.w reject
	bra.w endOfCall
bitDefinition
	bsr.w identifier
	bne.w reject
	bsr.w comma
	bne.w reject
	bsr.w identifier
	bne.w reject
	bsr.w comma
	bne.w reject
	bsr.w literal
	bne.w reject
	cmpi.l #31, d4
	bhi.w reject
	bra.w endOfCall
branch
	bsr.w identifier
	bne.w reject
	bra.w endOfCall
done
	rts
	.bend  ; helperOperands

; Reject whitespace around the comma and extra fields even under aliases.
; The reviewed statement literals select the section kind and memory class.
sectionOperands	.block
	bsr.w identifier
	bne.w reject
	cmpa.l a3, a2
	bhs.w reject
	cmpi.b #',', (a2)+
	bne.w reject
	bsr.w identifier
	bne.w reject
	movea.l a1, a0
	cmpi.l #5, d0
	blo.w kind
	cmpi.b #'_', -2(a2)
	bne.w reject
	move.b -1(a2), d1
	ori.b #32, d1
	cmpi.b #'c', d1
	beq.w suffix
	cmpi.b #'f', d1
	bne.w reject
suffix
	subq.l #2, d0
kind
	lea Kinds(pc), a1
	bsr.w findByTable
	beq.w reject
	bra.w endOfCall
Kinds	.byte 1, 4, "code", 1, 4, "data", 1, 3, "bss", 0
	.align 2
	.bend  ; sectionOperands

; A2/A3=operand cursor/end. Consume one identifier, return A1/D0=span;
; CCR Z for success. D1 scratch.
identifier	.block
	cmpa.l a3, a2
	bhs.w reject
	movea.l a2, a1
	move.b (a2), d0
	cmpi.b #'9', d0
	bls.w reject
next
	move.b (a2), d0
	bsr.w nameChar
	bne.w end
	addq.l #1, a2
	cmpa.l a3, a2
	blo.w next
end
	move.l a2, d0
	sub.l a1, d0
	beq.w reject
	cmp.l d0, d0
	rts
	.bend  ; identifier

fieldName	.block
	bsr.w identifier
	bne.w reject
	movea.l a1, a0
	lea Cursors(pc), a1
	bsr.w findByTable
	tst.l d0
	rts
	.bend  ; fieldName
PrivatePrefix	.byte 1, 10, "__mot_equ_", 0
Cursors	.byte 1, 7, "soffset", 1, 7, "eoffset", 0
	.align 2

comma	.block
	cmpa.l a3, a2
	bhs.w reject
	cmpi.b #',', (a2)+
	rts
	.bend  ; comma

addressMove	.block
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #5, d0
	blo.w reject
	move.b (a2)+, d0
	ori.b #32, d0
	cmpi.b #'d', d0
	bne.w reject
	bsr.w registerNumber
	bne.w reject
	cmpi.b #',', (a2)+
	bne.w reject
	move.b (a2)+, d0
	ori.b #32, d0
	cmpi.b #'a', d0
	bne.w reject
	bsr.w registerNumber
	bne.w reject
	bra.w endOfCall
	.bend  ; addressMove

registerNumber	.block
	move.b (a2)+, d0
	subi.b #'0', d0
	cmpi.b #7, d0
	bhi.w reject
	moveq #0, d0
	rts
	.bend  ; registerNumber

restoreAddress	.block
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #8, d0
	blo.w reject
	lea RestorePrefix(pc), a1
	moveq #6, d1
next
	cmpm.b (a1)+, (a2)+
	bne.w reject
	dbra d1, next
	move.b (a2)+, d0
	subi.b #'0', d0
	cmpi.b #6, d0
	bhi.w reject
	bra.w endOfCall
	.bend  ; restoreAddress
RestorePrefix	.byte "(sp)+,a"
	.align 2
