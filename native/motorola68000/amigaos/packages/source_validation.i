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
	cmpi.l #SPEED_SMALL_VALUE, d5
	bhs.w regular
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
	cmpi.l #3, d5
	bne.w dataLabel
	; A file label belongs only to a literal INCBIN call. It may
	; neither select a renamed alias nor label a source include.
	lea BinaryKeyword(pc), a1
	cmpa.l d6, a1
	bne.w bad
	cmpa.l d7, a0
	bne.w bad
	movea.l a0, a2
	bsr.w identifier
	bne.w bad
	cmpa.l a3, a2
	bhs.w bad
	cmpi.b #':', (a2)+
	bne.w bad
	bsr.w nextWord
	beq.w bad
	bsr.w find
	cmpa.l d6, a1
	bne.w bad
	bra.w operands
dataLabel
	cmpi.l #4, d5
	blo.w bad
	cmpi.l #10, d5
	bls.w readOperation
	; Address moves and size-selected instructions keep a lexical label.
	cmpi.l #SPEED_SMALL_VALUE, d5
	bhs.w readOperation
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
	beq.w alias
	cmpa.l d6, a1
	bne.w bad
	bra.w operands
alias
	cmpi.l #SPEED_SMALL_VALUE, d5
	bhs.w bad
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
	blo.w repeat
	beq.w reserveCount
	cmpi.l #SPEED_SMALL_VALUE, d5
	bhs.w speedCall
	bra.w helperOperands
ordinary
	cmpi.l #2, d7
	beq.w bad
	bsr.w nextWord
	beq.w good
	bsr.w find
	bne.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; validate

; A0=package. D0/CCR=0 for the active 68080 CPU only. D1/A1 scratch.
speedCpu	.block
	bsr.w family
	bne.w done
	; Family left A1 at the last digit of the checked CPU component.
	cmpi.b #'8', -1(a1)
	bne.w reject
done
	rts
	.bend  ; speedCpu

; A0=two bytes, D0=register class or zero. D1 scratch.
REG_DATA = 1
REG_ADDRESS = 2
REG_STACK = 3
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

	.priv
; The provider role, spelling and absence of an alias are checked above.
; Check the authored call too, even when automatic selection is disabled.
speedCall	.block
	movea.l a4, a0
	bsr.w speedCpu
	bne.w reject
	cmpi.l #SPEED_ZERO_CHECK, d5
	beq.w data
	bsr.w literal
	bne.w reject
	bsr.w comma
	bne.w reject
	cmpi.l #SPEED_SMALL_VALUE, d5
	bne.w arithmetic
	cmpi.l #-128, d4
	blt.w reject
	cmpi.l #127, d4
	bgt.w reject
	bra.w data
arithmetic
	cmpi.l #SPEED_PLUS_BYTE, d5
	bhs.w quick
	cmpi.l #65535, d4
	bhi.w reject
	cmpi.l #SPEED_WORD_COMPARE, d5
	bne.w data
	bsr.w literal
	bne.w data
	cmpi.l #32767, d4
	bhi.w reject
	bsr.w comma
	bne.w reject
	bsr.w readRegister
	cmpi.l #REG_ADDRESS, d0
	blo.w reject
	bra.w endOfCall
data
	bsr.w readRegister
	cmpi.l #REG_DATA, d0
	bne.w reject
	bra.w endOfCall
quick
	subq.l #1, d4
	cmpi.l #7, d4
	bhi.w reject
	bsr.w skip
	bra.w quickDestination
	.bend  ; speedCall

readRegister	.block
	move.l a3, d0
	sub.l a2, d0
	cmpi.l #2, d0
	blo.w absent
	movea.l a2, a0
	bsr.w registerKind
	tst.l d0
	beq.w absent
	addq.l #2, a2
	rts
absent
	moveq #0, d0
	rts
	.bend  ; readRegister

	.pub
; A2/A3=bounded destination, D5=quick helper ID. D0/CCR=status.
; A2 advanced. D1,D3-D4,A0-A1 scratch. Encoding validates the final EA.
quickDestination	.block
	cmpa.l a3, a2
	bhs.w reject
	movea.l a2, a1
	bsr.w readRegister
	beq.w memory
	bsr.w endOfCall
	bne.w symbol
	movea.l a1, a0
	bsr.w registerKind
	cmpi.l #REG_DATA, d0
	beq.w good
	cmpi.l #SPEED_PLUS_BYTE, d5
	beq.w reject
	cmpi.l #SPEED_MINUS_BYTE, d5
	beq.w reject
good
	moveq #0, d0
	rts
symbol
	movea.l a1, a2
memory
	moveq #0, d3
	cmpi.b #'-', (a2)
	bne.w base
	addq.l #1, a2
	cmpa.l a3, a2
	bhs.w reject
	moveq #1, d3
base
	cmpi.b #'(', (a2)
	bne.w absolute
	addq.l #1, a2
	bsr.w readRegister
	cmpi.l #REG_ADDRESS, d0
	blo.w reject
	cmpa.l a3, a2
	bhs.w reject
	cmpi.b #')', (a2)+
	bne.w reject
	tst.l d3
	bne.w endOfCall
	cmpa.l a3, a2
	bhs.w endOfCall
	cmpi.b #'+', (a2)
	bne.w endOfCall
	addq.l #1, a2
	bra.w endOfCall
absolute
	tst.l d3
	bne.w number
	move.b (a2), d0
	cmpi.b #'9', d0
	bls.w number
	bsr.w identifier
	bne.w reject
	bra.w endOfCall
number
	bsr.w literal
	bne.w reject
	bra.w endOfCall
	.bend  ; quickDestination

; D5=validated speed helper ID. A0/D0=canonical rule spelling and length.
; D0/CCR=0 for an invalid ID. D1 scratch. Use the same names for selection and validation.
speedName	.block
	cmpi.l #SPEED_SMALL_VALUE, d5
	blo.w bad
	cmpi.l #SPEED_MINUS_LONG, d5
	bhi.w bad
	lea SpeedRules(pc), a0
	moveq #0, d0
next
	move.b (a0)+, d1
	move.b (a0)+, d0
	cmp.b d5, d1
	beq.w done
	adda.l d0, a0
	bra.w next
bad
	moveq #0, d0
done
	tst.l d0
	rts
	.bend  ; speedName
