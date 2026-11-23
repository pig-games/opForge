; Directive rows share the enclosing StateVM span and key bounds.
; A0=directive,A4=bounded state plan,A5=package,A6=end. D0/CCR=status.
validateDirective	.block
	movem.l d2-d7/a1-a3, -(sp)
	tst.w Directive.Reserved(a0)
	bne.w bad
	moveq #0, d4
	move.w Directive.Shape(a0), d4
	cmpi.w #KEYED, d4
	bhi.w bad
	moveq #0, d7
	move.w Directive.Options(a0), d7
	beq.w bad
	cmpi.w #255, d7
	bhi.w bad
	cmpi.w #KEYED, d4
	beq.w optionSpan
	cmpi.w #1, d7
	bne.w bad
optionSpan
	move.l d7, d1
	lsl.l #4, d1
	move.l Directive.Rows(a0), d0
	bsr.w span
	bne.w bad
	movea.l a3, a1
option
	tst.w Option.Reserved(a1)
	bne.w bad
	cmpi.w #1, Option.ScalarAtoms(a1)
	bhi.w bad
	moveq #0, d3
	move.w Option.Names(a1), d3
	cmpi.w #KEYED, d4
	beq.w keyedNames
	tst.w d3
	bne.w bad
	bra.w ruleSpan
keyedNames
	tst.w d3
	beq.w bad
	move.l d3, d1
	add.l d1, d1
	move.l Option.NameRows(a1), d0
	bsr.w span
	bne.w bad
	bsr.w validateNames
	bne.w bad
ruleSpan
	moveq #0, d6
	move.w Option.Rules(a1), d6
	beq.w bad
	move.l d6, d1
	mulu.w #RULE_BYTES, d1
	move.l Option.RuleRows(a1), d0
	bsr.w span
	bne.w bad
	movea.l a3, a2
rule
	moveq #0, d2
	move.w Rule.Flags(a2), d2
	cmpi.w #3, d2
	bhi.w bad
	move.w Rule.RequiredKey(a2), d0
	cmpi.w #NO_REQUIRED_KEY, d0
	beq.w range
	cmp.w Header.Keys(a4), d0
	bhs.w bad
range
	btst #RULE_RANGE_BIT, d2
	beq.w payload
	cmpi.w #POSITIONAL, d4
	blo.w bad
	move.l Rule.Minimum(a2), d0
	cmp.l Rule.Maximum(a2), d0
	bhi.w bad
payload
	moveq #0, d3
	move.w Rule.Names(a2), d3
	cmpi.w #NO_OPERANDS, d4
	beq.w noNames
	tst.w d3
	bne.w writeSpan
	btst #RULE_RANGE_BIT, d2
	beq.w bad
	bra.w writeSpan
noNames
	tst.w d3
	bne.w bad
writeSpan
	moveq #0, d5
	move.w Rule.Writes(a2), d5
	beq.w bad
	move.l d5, d1
	lsl.l #3, d1
	add.l d3, d1
	add.l d3, d1
	move.l Rule.Payload(a2), d0
	bsr.w span
	bne.w bad
	bsr.w validateNames
	bne.w bad
write
	move.w Write.Key(a3), d0
	cmp.w Header.Keys(a4), d0
	bhs.w bad
	move.w Write.Source(a3), d0
	beq.w writeNext
	cmpi.w #WRITE_SCALAR, d0
	bne.w bad
	btst #RULE_RANGE_BIT, d2
	beq.w bad
	tst.l Write.Value(a3)
	bne.w bad
writeNext
	adda.w #WRITE_BYTES, a3
	subq.w #1, d5
	bne.w write
	adda.w #RULE_BYTES, a2
	subq.w #1, d6
	bne.w rule
	adda.w #OPTION_BYTES, a1
	subq.w #1, d7
	bne.w option
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a1-a3
	tst.l d0
	rts
	.bend  ; validateDirective

; A3=bounded package name rows,D3.W=count,A5=package. Advance A3 on success.
validateNames	.block
	tst.w d3
	beq.w good
next
	move.w (a3)+, d0
	cmp.w package.Header.NameCount(a5), d0
	bhs.w bad
	subq.w #1, d3
	bne.w next
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; validateNames
