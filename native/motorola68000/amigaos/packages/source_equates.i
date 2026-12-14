; @opforge-owner: opforge.packages.source_translation
; Session-local, module-keyed folded buckets. Store offsets, never pointers
; into a movable block. Only secondary EQU spellings need private identities.
	.priv
CASE_BUCKETS = 512
CASE_PENDING = CASE_BUCKETS*4
CASE_HEADER = CASE_PENDING+4
CaseRow	.struct
Next	.long ?
Owner	.word ?
Length	.word ?
Mode	.word ?
Text	.byte ?
	.endstruct
USE_ONLY = 0
PRIMARY = 1
SECONDARY = 2
CasePrefix	.byte "__mot_equ_"
CASE_PREFIX_BYTES = $-CasePrefix
CaseDigits	.byte "0123456789abcdef"
	.align 2
	.pub
CASE_NAME_BYTES = CASE_PREFIX_BYTES+6
; A0/D0=authored word, A1=owned block, A2=output (CASE_NAME_BYTES),
; D1=module, D2=definition. D0/CCR=status, D1=output length or zero.
; A mismatched use is allowed only while the folded key remains unique.
equate	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a4
	movea.l a1, a6
	move.l d0, d7
	beq.w bad
	cmpi.l #$ffff, d7
	bhi.w bad
	move.l d1, d6
	move.l d2, d5
	moveq #0, d4
	move.w d6, d4
hash
	rol.l #5, d4
	move.b (a0)+, d1
	ori.b #32, d1
	eor.b d1, d4
	subq.l #1, d0
	bne.w hash
	move.l d4, d0
	swap d0
	eor.w d0, d4
	andi.l #CASE_BUCKETS-1, d4
	lsl.l #2, d4
	tst.l memory.Block.Used(a6)
	bne.w ready
	movea.l a6, a0
	move.l #CASE_HEADER, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a6), a0
	move.w #CASE_BUCKETS-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	clr.l (a0)
	move.l #CASE_HEADER, memory.Block.Used(a6)
ready
	movea.l memory.Block.Pointer(a6), a5
	move.l 0(a5, d4.l), d0
	suba.l a3, a3
	moveq #0, d3
scan
	tst.l d0
	beq.w resolve
	lea 0(a5, d0.l), a0
	cmp.w CaseRow.Owner(a0), d6
	bne.w advance
	cmp.w CaseRow.Length(a0), d7
	bne.w advance
	movea.l a4, a1
	move.l d7, d2
	moveq #0, d1
compare
	move.b -1(a1, d2.l), d0
	cmp.b CaseRow.Text-1(a0, d2.l), d0
	beq.w equal
	ori.b #32, d0
	move.b CaseRow.Text-1(a0, d2.l), d1
	ori.b #32, d1
	cmp.b d0, d1
	bne.w advance
equal
	subq.l #1, d2
	bne.w compare
	tst.b d1
	bne.w other
	movea.l a0, a3
	bra.w advance
other
	move.w CaseRow.Mode(a0), d0
	bset d0, d3
advance
	move.l CaseRow.Next(a0), d0
	bra.w scan
resolve
	cmpa.w #0, a3
	beq.w missing
	cmpi.w #SECONDARY, CaseRow.Mode(a3)
	beq.w mapped
	tst.w CaseRow.Mode(a3)
	bne.w unchanged
	tst.l d5
	ble.w unchanged
	btst #PRIMARY, d3
	bne.w bad
	move.w #PRIMARY, CaseRow.Mode(a3)
	bra.w unchanged
missing
	tst.l d5
	bpl.w usage
	; An IFND may introduce a case alias only if the next declaration
	; ties that exact spelling to the earlier primary spelling.
	btst #PRIMARY, d3
	beq.w unchanged
	btst #SECONDARY, d3
	bne.w bad
	btst #USE_ONLY, d3
	bne.w bad
	move.l memory.Block.Used(a6), CASE_PENDING(a5)
	moveq #SECONDARY, d5
	bra.w append
usage
	tst.l d5
	bne.w definition
	btst #SECONDARY, d3
	bne.w bad
	bra.w append
definition
	moveq #PRIMARY, d5
	btst #PRIMARY, d3
	beq.w append
	btst #USE_ONLY, d3
	bne.w bad
	moveq #SECONDARY, d5
append
	movea.l a6, a0
	move.l memory.Block.Used(a6), d0
	add.l d7, d0
	addi.l #CaseRow.Text+1, d0
	andi.l #$fffffffe, d0
	move.l d0, d2
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a6), a5
	move.l memory.Block.Used(a6), d0
	lea 0(a5, d0.l), a3
	move.l 0(a5, d4.l), CaseRow.Next(a3)
	move.l d0, 0(a5, d4.l)
	move.l d2, memory.Block.Used(a6)
	move.w d6, CaseRow.Owner(a3)
	move.w d7, CaseRow.Length(a3)
	move.w d5, CaseRow.Mode(a3)
	lea CaseRow.Text(a3), a0
copy
	move.b (a4)+, (a0)+
	subq.l #1, d7
	bne.w copy
	cmpi.w #SECONDARY, d5
	bne.w unchanged
mapped
	move.l a3, d0
	sub.l a5, d0
	cmpi.l #$ffffff, d0
	bhi.w bad
	lea CasePrefix(pc), a0
	moveq #CASE_PREFIX_BYTES-1, d1
prefix
	move.b (a0)+, (a2)+
	dbra d1, prefix
	lea CaseDigits(pc), a0
	moveq #5, d1
	lsl.l #8, d0
hex
	rol.l #4, d0
	moveq #15, d2
	and.l d0, d2
	move.b 0(a0, d2.w), (a2)+
	dbra d1, hex
	moveq #CASE_NAME_BYTES, d1
	bra.w good
unchanged
	moveq #0, d1
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; equate

; A1=table block, A0/D0=next physical spelling. A translated direct alias
; is either "New = Old" or "New EQU Old". The two names must differ only in case.
checkAlias	.block
	movem.l d1-d5/a0-a4, -(sp)
	tst.l memory.Block.Used(a1)
	beq.w good
	movea.l memory.Block.Pointer(a1), a4
	move.l CASE_PENDING(a4), d2
	beq.w good
	clr.l CASE_PENDING(a4)
	adda.l d2, a4
	moveq #0, d4
	move.w CaseRow.Length(a4), d4
	lea CaseRow.Text(a4), a4
	movea.l a0, a2
	lea 0(a0, d0.l), a3
	bsr.w nextWord
	cmp.l d4, d0
	bne.w bad
	movea.l a4, a1
first
	cmpm.b (a1)+, (a0)+
	bne.w bad
	subq.l #1, d0
	bne.w first
	bsr.w nextWord
	cmpi.l #1, d0
	bne.w keyword
	cmpi.b #'=', (a0)
	bne.w bad
	bra.w rhs
keyword
	move.l d4, -(sp)
	jsr profileImport.find
	move.l (sp)+, d4
	cmpi.l #profileImport.EQU_OP, d0
	bne.w bad
rhs
	bsr.w nextWord
	cmp.l d4, d0
	bne.w bad
	moveq #0, d5
target
	move.b (a4)+, d1
	move.b (a0)+, d2
	eor.b d2, d1
	beq.w same
	cmpi.b #32, d1
	bne.w bad
	moveq #1, d5
same
	subq.l #1, d0
	bne.w target
	tst.l d5
	beq.w bad
	bsr.w nextWord
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d5/a0-a4
	tst.l d0
	rts
	.bend  ; checkAlias
