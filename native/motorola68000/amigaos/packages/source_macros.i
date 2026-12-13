; @opforge-owner: opforge.packages.source_translation
; Lower definitions to unscoped segments. A bare call is resolved later,
; when guarded definitions and active includes have actually executed.
	.priv
MacroTokens	.byte 1, 5, "macro", 2, 4, "endm", 0
MacroPrefix	.byte "__mot_macro_"
PREFIX_BYTES = $-MacroPrefix
MacroHeader	.byte " .segment"
MacroTail	.byte " .endsegment"
MacroSuffix	.byte $27, $5c, "0", $27, ",", $27, $27
	.align 2

; A0/D0=identifier, A1/D1=output/capacity. Keep the original case.
; The shared binder compares the stored and authored leaf spellings.
; D0/CCR=status, D1=bytes. All other registers preserved.
	.pub
callName	.block
	movem.l d2-d4/a0-a2, -(sp)
	bsr.w insnIdent
	bne.w bad
	move.l d0, d2
	addi.l #PREFIX_BYTES, d0
	cmp.l d1, d0
	bhi.w bad
	move.l a1, d3
	lea MacroPrefix(pc), a2
	moveq #PREFIX_BYTES-1, d4
prefix
	move.b (a2)+, (a1)+
	dbra d4, prefix
letter
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bne.w letter
	move.l a1, d1
	sub.l d3, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d4/a0-a2
	tst.l d0
	rts
	.bend  ; callName

; A0/D0=physical text following the macro name. No opForge named,
; parenthesized or angle-bracket argument syntax on bare legacy calls.
; D0/CCR=0 for plain operands. All other registers preserved.
callOperands	.block
	movem.l d1/a2-a3, -(sp)
	movea.l a0, a2
	lea 0(a0, d0.l), a3
	bsr.w skip
	cmpa.l a3, a2
	bhs.w good
	cmpi.b #'(', (a2)
	beq.w bad
next
	cmpa.l a3, a2
	bhs.w good
	move.b (a2)+, d1
	cmpi.b #';', d1
	beq.w good
	cmpi.b #'=', d1
	beq.w bad
	cmpi.b #'>', d1
	beq.w bad
	cmpi.b #'<', d1
	bne.w next
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #'<', (a2)+
	beq.w next
bad
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1/a2-a3
	tst.l d0
	rts
	.bend  ; callOperands

	.priv
macroLine	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a4
	movea.l a1, a5
	movea.l a2, a6
	move.l a3, d7
	move.l d1, d6
	movea.l a0, a2
	lea 0(a0, d0.l), a3
	bsr.w nextWord
	beq.w unchanged
	cmpi.b #'*', (a0)
	beq.w unchanged
	cmpa.l a4, a0
	beq.w label
	lea MacroTokens(pc), a1
	bsr.w findByTable
	beq.w body
	cmpi.l #2, d0
	beq.w endMacro
	bsr.w nextWord
	beq.w bad
	bra.w header
label
	move.l d0, d5
	bsr.w nextWord
	beq.w body
	lea MacroTokens(pc), a1
	bsr.w findByTable
	beq.w body
	cmpi.l #1, d0
	bne.w bad
	movea.l a4, a0
	move.l d5, d0
	cmpi.b #':', -1(a0, d0.l)
	bne.w header
	subq.l #1, d0
header
	tst.l Condition.Depth(a6)
	bne.w bad
	move.l d0, d5
	bsr.w skip
	cmpa.l a3, a2
	bhs.w reserved
	cmpi.b #';', (a2)
	beq.w reserved
	cmpi.b #'*', (a2)
	bne.w bad
reserved
	movea.l d7, a3
	bsr.w reservedMnemonic
	bne.w bad
	move.l d5, d0
	movea.l a5, a1
	move.l d6, d1
	subi.l #9, d1
	blo.w bad
	bsr.w callName
	bne.w bad
	adda.l d1, a5
	move.w #1, Condition.Macro(a6)
	lea MacroHeader(pc), a0
	moveq #8, d0
	bra.w append
endMacro
	tst.w Condition.Macro(a6)
	beq.w bad
	tst.w Condition.Depth(a6)
	bne.w bad
	bsr.w nextWord
	bne.w bad
	clr.w Condition.Macro(a6)
	lea MacroTail(pc), a0
	moveq #11, d0
	moveq #0, d1
append
	move.b (a0)+, (a5)+
	addq.l #1, d1
	dbra d0, append
	bra.w good
body
	tst.w Condition.Macro(a6)
	beq.w unchanged
	; An indented non-instruction in a macro body may name a helper
	; defined after this macro. Leave the actual binding to expansion.
	movea.l a5, a6
	movea.l a4, a2
	bsr.w nextWord
	beq.w unchanged
	cmpa.l a4, a0
	beq.w original
	bsr.w insnIdent
	bne.w original
	move.l d0, d5
	lea ControlNames(pc), a1
	bsr.w findByTable
	bne.w original
	move.l d5, d0
	jsr profileImport.find
	bne.w original
	move.l d5, d0
	move.l a3, -(sp)
	movea.l d7, a3
	bsr.w reservedMnemonic
	movea.l (sp)+, a3
	bne.w original
	move.w #$202e, (a5)+
	movea.l a5, a1
	subq.l #2, d6
	move.l d6, d1
	move.l d5, d0
	bsr.w callName
	bne.w bad
	adda.l d1, a5
	sub.l d1, d6
	bra.w operands
original
	movea.l a4, a2
operands
	movea.l a6, a1
	moveq #0, d5
	moveq #0, d4
scan
	cmpa.l a3, a2
	bhs.w finish
	move.b (a2)+, d0
	cmpi.b #$22, d0
	beq.w quote
	cmpi.b #$27, d0
	beq.w quote
	cmpi.b #';', d0
	bne.w check
	tst.b d5
	beq.w finish
	bra.w put
quote
	bset #0, d4
	tst.b d5
	beq.w open
	cmp.b d5, d0
	bne.w put
	clr.b d5
	bra.w put
open
	move.b d0, d5
	bra.w put
check
	cmpi.b #$5c, d0
	beq.w param
	cmpa.l a3, a2
	bhs.w put
	cmpi.b #'.', d0
	bne.w at
	cmpi.b #'@', (a2)
	beq.w bad
	bra.w digit
at
	cmpi.b #'@', d0
	bne.w put
digit
	cmpi.b #'1', (a2)
	blo.w put
	cmpi.b #'9', (a2)
	bls.w bad
put
	subq.l #1, d6
	bmi.w bad
	move.b d0, (a5)+
	bra.w scan
param
	cmpa.l a3, a2
	bhs.w bad
	move.b (a2)+, d0
	cmpi.b #'@', d0
	beq.w unique
	cmpi.b #'0', d0
	beq.w suffix
	cmpi.b #'1', d0
	blo.w bad
	cmpi.b #'9', d0
	bhi.w bad
	cmpa.l a3, a2
	bhs.w positional
	cmpi.b #'0', (a2)
	blo.w positional
	cmpi.b #'9', (a2)
	bls.w bad
positional
	subq.l #1, d6
	ble.w bad
	move.b #'.', (a5)+
	bra.w put
suffix
	move.l a2, d0
	sub.l a4, d0
	cmpi.l #3, d0
	blo.w bad
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #4, d0
	blo.w bad
	lea -3(a2), a0
	lea MacroSuffix(pc), a6
	moveq #6, d0
match
	cmpm.b (a0)+, (a6)+
	bne.w bad
	dbra d0, match
	movem.l a1-a3, -(sp)
	movea.l a4, a2
	bsr.w nextWord
	beq.w invalid
	lea ControlNames(pc), a1
	bsr.w findByTable
	cmpi.l #C_IFC, d0
	beq.w compare
	cmpi.l #C_IFNC, d0
	bne.w invalid
compare
	bsr.w skip
	addq.l #3, a2
	cmpa.l 4(sp), a2
	bne.w invalid
	addq.l #4, a2
	bsr.w nextWord
	bne.w invalid
	movem.l (sp)+, a1-a3
	bra.w scan
invalid
	lea 12(sp), sp
	bra.w bad
unique
	btst #0, d4
	bne.w bad
	bset #1, d4
	cmpa.l a3, a2
	bhs.w previous
	move.b (a2), d0
	bsr.w letter
	beq.w insert
previous
	lea -2(a2), a0
	cmpa.l a4, a0
	bls.w bad
	move.b -1(a0), d0
	bsr.w letter
	bne.w bad
insert
	subi.l #9, d6
	blo.w bad
	lea InvocationText(pc), a0
	moveq #8, d0
copy
	move.b (a0)+, (a5)+
	dbra d0, copy
	bra.w scan
letter
	cmpi.b #'_', d0
	beq.w yes
	ori.b #32, d0
	subi.b #'a', d0
	cmpi.b #25, d0
	bhi.w no
yes
	moveq #0, d0
	rts
no
	moveq #1, d0
	rts
finish
	cmpi.b #3, d4
	beq.w bad
	move.l a5, d1
	sub.l a1, d1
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
	.bend  ; macroLine
