; @opforge-owner: opforge.packages.source_import
; A0/D0=raw call, A3/D3=declared keyword, A4=active capsule,
; D2=inherited label, D6=caller role, D7=definition role.
; D0/CCR=0 accepted. Clobbers D1-D7/A0-A4.
validate	.block
	cmpi.l #profiles.MOT, d6
	bne.w bad
	tst.l d0
	beq.w bad
	movea.l a0, a2
	move.l d0, d5
	move.l d2, d6
	movea.l a4, a0
	bsr.w family
	beq.w active
	cmpi.l #2, d7
	beq.w bad
	bra.w good
active
	movea.l a3, a0
	move.l d3, d0
	lea 0(a2, d5.l), a3
	bsr.w find
	move.l d0, d5
	tst.l d5
	beq.w ordinary
	cmpi.l #2, d7
	bne.w bad
	tst.l d6
	bne.w bad
	move.l a1, d6  ; unique spelling within the rule table
	move.l a2, d7
	bsr.w nextWord
	beq.w bad
	; The profile has checked the assignment expression and emitted a
	; canonical operation. A renamed import cannot bypass that step.
	cmpi.l #EQU_OP, d5
	blo.w regular
	cmpa.l d7, a0
	bne.w bad
	cmpi.b #':', -1(a2)
	beq.w bad
	bsr.w nextWord
	beq.w bad
	bsr.w find
	cmp.l d5, d0
	bne.w bad
	bra.w good
regular
	cmpi.b #':', -1(a2)
	beq.w labelled
	cmpa.l d7, a0
	bne.w keyword
	cmpi.l #1, d5
	beq.w keyword
	bra.w bad
labelled
	cmpi.l #4, d5
	blo.w bad
	cmpi.l #10, d5
	bls.w readOperation
	; Address moves and size-selected instructions keep a lexical label.
	cmpi.l #ADDRESS_MOVE, d5
	blo.w bad
	cmpi.l #RAW_MASK, d5
	bhi.w bad
readOperation
	bsr.w nextWord
	beq.w bad
keyword
	move.l d0, d7
	bsr.w find
	tst.l d0
	beq.w alias
	cmpa.l d6, a1
	bne.w bad
	bra.w operands
alias
	cmpi.l #RAW_MASK, d5
	beq.w bad
	cmpi.l #SDK_FIELD, d5
	blo.w operands
	bsr.w helperAlias
	bne.w bad
operands
	bsr.w skip
	cmpi.l #1, d5
	beq.w endOfCall
	cmpi.l #2, d5
	beq.w alignCall
	cmpi.l #3, d5
	beq.w path
	cmpi.l #6, d5
	bls.w values
	cmpi.l #10, d5
	bls.w repeat
	bra.w helperOperands
ordinary
	cmpi.l #2, d7
	beq.w bad
	bsr.w nextWord
	beq.w good
	bsr.w find
	tst.l d0
	bne.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; validate

; Resolve the selected capsule, independent of the command's initial CPU.
; A0=package, D0/CCR=0 for a matching family. Preserves A2-A6/D2-D7.
family	.block
	; The validated target key (cpu--dialect) survives dictionary retirement.
	; Inspect only its CPU component, both at acquisition and at emission.
	move.l package.Header.TargetOffset(a0), d0
	lea 0(a0, d0.l), a1
	moveq #0, d1
	move.w package.Header.TargetBytes(a0), d1
	add.l d1, d0
	bcs.w bad
	cmp.l package.Header.RuntimeBytes(a0), d0
	bhi.w bad
	cmpi.l #8, d1
	blo.w bad
	cmpi.b #'6', (a1)
	beq.w bare
	cmpi.l #9, d1
	blo.w bad
	move.b (a1)+, d0
	ori.b #32, d0
	cmpi.b #'m', d0
	bne.w bad
bare
	cmpi.b #'-', 5(a1)
	bne.w bad
	cmpi.b #'-', 6(a1)
	bne.w bad
	cmpi.b #'6', (a1)+
	bne.w bad
	cmpi.b #'8', (a1)+
	bne.w bad
	cmpi.b #'0', (a1)+
	bne.w bad
	moveq #0, d0
	move.b (a1)+, d0
	subi.b #'0', d0
	cmpi.l #8, d0
	bhi.w bad
	move.l #$15f, d1
	btst d0, d1
	beq.w bad
	cmpi.b #'0', (a1)
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; family
