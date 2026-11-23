; Directive evaluation chooses a rule per authored input, then applies its
; writes in package order. Guards see the staged state and no partial update
; escapes a rejected directive.
Input	.struct
End	.long ?
Context	.long ?
Evaluate	.long ?
Options	.long ?
Directive	.long ?
Count	.long ?
Pending	.long ?
Shape	.word ?
	.endstruct
INPUT_VALUES = (Input.Shape+2+3)&$fffffffc
INPUT_RULES = INPUT_VALUES+KEY_LIMIT*4
INPUT_BYTES = INPUT_RULES+KEY_LIMIT*8
Chosen	.struct
Rule	.long ?
Value	.long ?
	.endstruct
CHOSEN_BYTES = Chosen.Value+4

; D0.W=head,A0=packed operands,A1=end,A2=package,
; A3=expression context,A4=shared scalar evaluator with A0/A1/A2 inputs.
; D0/CCR=0 applied,1 invalid/illegal,2 absent. D1=unresolved on success.
; Other registers preserved.
apply	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #INPUT_BYTES, sp
	movea.l sp, a6
	move.l a1, Input.End(a6)
	move.l a3, Input.Context(a6)
	move.l a4, Input.Evaluate(a6)
	clr.l Input.Pending(a6)
	movea.l a0, a5
	bsr.w find
	bne.w done
	movea.l a2, a4
	adda.l package.Header.StatePlan(a2), a4
	move.l a0, Input.Directive(a6)
	move.w Directive.Shape(a0), Input.Shape(a6)
	moveq #0, d7
	move.w Directive.Options(a0), d7
	move.l d7, Input.Count(a6)
	movea.l a4, a1
	adda.l Directive.Rows(a0), a1
	move.l a1, Input.Options(a6)
	lea INPUT_RULES(a6), a0
clearSelections
	clr.l Chosen.Rule(a0)
	adda.w #CHOSEN_BYTES, a0
	subq.w #1, d7
	bne.w clearSelections
	cmpi.w #NO_OPERANDS, Input.Shape(a6)
	beq.w noOperands
input
	moveq #0, d7
	cmpi.w #KEYED, Input.Shape(a6)
	bne.w value
	bsr.w readName
	bne.w bad
	movea.l Input.Directive(a6), a0
	bsr.w findOption
	bne.w bad
	move.l d1, d7
	cmpa.l Input.End(a6), a5
	bhs.w bad
	cmpi.b #34, (a5)+  ; prepared root equality
	bne.w bad
value
	cmpa.l Input.End(a6), a5
	bhs.w bad
	cmpi.b #1, (a5)
	bhi.w scalar
	bsr.w readName
	bne.w bad
	move.l d1, d5
	moveq #0, d4
	bra.w select
scalar
	cmpi.w #NAMED, Input.Shape(a6)
	beq.w bad
	movea.l a5, a0
	movea.l Input.End(a6), a1
	move.l a2, -(sp)
	movea.l Input.Context(a6), a2
	movea.l Input.Evaluate(a6), a3
	jsr (a3)
	move.l package.Context.High(a2), d5
	movea.l (sp)+, a2
	tst.l d0
	bne.w bad
	tst.l d5
	bne.w bad
	or.l d2, Input.Pending(a6)
	movea.l a0, a5
	move.l d1, d5
	moveq #1, d4
	bra.w select
noOperands
	cmpa.l Input.End(a6), a5
	bne.w bad
	moveq #0, d7
	moveq #-1, d5
	moveq #0, d4
select
	move.l d7, d6
	lsl.w #3, d6
	lea INPUT_RULES(a6), a3
	tst.l Chosen.Rule(a3, d6.w)
	bne.w bad
	move.l d7, d0
	lsl.w #4, d0
	movea.l Input.Options(a6), a0
	adda.w d0, a0
	bsr.w findRule
	bne.w bad
	btst #RULE_ALLOWED_BIT, Rule.Flags+1(a1)
	beq.w bad
	move.l a1, Chosen.Rule(a3, d6.w)
	move.l d5, Chosen.Value(a3, d6.w)
	cmpa.l Input.End(a6), a5
	beq.w stage
	cmpi.w #KEYED, Input.Shape(a6)
	bne.w bad
	cmpi.b #syntax.PRVM_TOKEN_KIND_COMMA, (a5)+
	bne.w bad
	bra.w input
stage
	lea Values, a0
	lea INPUT_VALUES(a6), a1
	bsr.w copyState
	lea INPUT_RULES(a6), a5
	move.l Input.Count(a6), d7
nextOption
	movea.l Chosen.Rule(a5), a3
	move.l a3, d0
	beq.w next
	lea INPUT_VALUES(a6), a1
	moveq #0, d0
	move.w Rule.RequiredKey(a3), d0
	cmpi.w #NO_REQUIRED_KEY, d0
	beq.w writes
	lsl.w #2, d0
	move.l 0(a1, d0.w), d0
	cmp.l Rule.RequiredValue(a3), d0
	bne.w bad
writes
	moveq #0, d0
	move.w Rule.Names(a3), d0
	add.l d0, d0
	add.l Rule.Payload(a3), d0
	lea 0(a4, d0.l), a0
	moveq #0, d2
	move.w Rule.Writes(a3), d2
write
	moveq #0, d0
	move.w Write.Key(a0), d0
	lsl.w #2, d0
	move.l Write.Value(a0), d1
	tst.w Write.Source(a0)
	beq.w store
	move.l Chosen.Value(a5), d1
store
	move.l d1, 0(a1, d0.w)
	adda.w #WRITE_BYTES, a0
	subq.w #1, d2
	bne.w write
next
	adda.w #CHOSEN_BYTES, a5
	subq.w #1, d7
	bne.w nextOption
	lea INPUT_VALUES(a6), a0
	lea Values, a1
	bsr.w copyState
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l Input.Pending(a6), d1
	adda.w #INPUT_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; apply
	.priv

; A5=operand cursor,A6=input. D1=package name,D0/CCR=status.
; Advance A5 over the name token on success.
readName	.block
	move.l Input.End(a6), d0
	sub.l a5, d0
	cmpi.l #4, d0
	blo.w bad
	cmpi.b #1, (a5)
	bhi.w bad
	tst.b 3(a5)
	bne.w bad
	moveq #0, d1
	move.w 1(a5), d1
	adda.w #4, a5
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; readName

	.pub
; A0=validated directive,A2=package,D1=authored key ID. D0/status,
; A0=option,D1=canonical option index,D2=canonical package key ID.
findOption	.block
	movem.l d3-d4/a1/a3-a4, -(sp)
	movea.l a2, a4
	adda.l package.Header.StatePlan(a2), a4
	moveq #0, d3
	move.w Directive.Options(a0), d3
	moveq #0, d4
	movea.l a4, a3
	adda.l Directive.Rows(a0), a3
scan
	tst.w d3
	beq.w absent
	moveq #0, d0
	move.w Option.Names(a3), d0
	movea.l a4, a0
	adda.l Option.NameRows(a3), a0
	movea.l a0, a1
	bsr.w containsName
	beq.w matched
	adda.w #OPTION_BYTES, a3
	addq.w #1, d4
	subq.w #1, d3
	bra.w scan
matched
	moveq #0, d2
	move.w (a1), d2
	move.l d4, d1
	movea.l a3, a0
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, d3-d4/a1/a3-a4
	tst.l d0
	rts
	.bend  ; findOption

; A0=validated option,A2=package,D1=named argument. D0/CCR=status.
; Classify spelling before layout applies profile/ordered-state guards.
hasNamedRule	.block
	movem.l d1-d5/a0-a1/a4, -(sp)
	moveq #0, d4
	move.l d1, d5
	movea.l a2, a4
	adda.l package.Header.StatePlan(a2), a4
	bsr.w findRule
	movem.l (sp)+, d1-d5/a0-a1/a4
	tst.l d0
	rts
	.bend  ; hasNamedRule
	.priv

; A0=validated option,A4=plan,D4=0 name/empty or 1 scalar,D5=operand.
; A1=first matching rule,D0/status. D6/A3 kept.
findRule	.block
	moveq #0, d2
	move.w Option.Rules(a0), d2
	movea.l a4, a1
	adda.l Option.RuleRows(a0), a1
scan
	tst.w d4
	bne.w scalar
	tst.l d5
	bmi.w found  ; no-input forms contain only unconditional operands
	moveq #0, d0
	move.w Rule.Names(a1), d0
	beq.w next
	movea.l a4, a0
	adda.l Rule.Payload(a1), a0
	move.l d5, d1
	bsr.w containsName
	beq.w found
	bra.w next
scalar
	btst #RULE_RANGE_BIT, Rule.Flags+1(a1)
	beq.w next
	cmp.l Rule.Minimum(a1), d5
	blo.w next
	cmp.l Rule.Maximum(a1), d5
	bls.w found
next
	adda.w #RULE_BYTES, a1
	subq.w #1, d2
	bne.w scan
	bra.w bad
found
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; findRule

; A0=name IDs,D0.W=count,D1=name. D0/CCR=status, A0 advances.
containsName	.block
	tst.w d0
	beq.w absent
next
	cmp.w (a0)+, d1
	beq.w found
	subq.w #1, d0
	bne.w next
absent
	moveq #1, d0
	rts
found
	moveq #0, d0
	rts
	.bend  ; containsName

; A0/A1=source/destination,A4=plan. Only committed keys take part.
copyState	.block
	moveq #0, d0
	move.w Header.Keys(a4), d0
	beq.w done
copy
	move.l (a0)+, (a1)+
	subq.w #1, d0
	bne.w copy
done
	rts
	.bend  ; copyState
	.pub
