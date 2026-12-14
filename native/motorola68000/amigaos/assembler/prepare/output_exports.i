; @opforge-owner: opforge.assembler.prepare.output_metadata
; A0=selected Lexical, A1=owned block, D0=local ID. Keep the requested
; external spelling independent of first-use case and module visibility.
; D1=selection policy. Compare as unsigned bytes, reject duplicates.
	.pub
addUnitName	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d0, d7
	swap d7
	move.w d1, d7
	swap d7
	movea.l a1, a6
	cmpa.w #0, a0
	beq.w bad
	cmpi.l #source.UNIT_ALLOW_ABSOLUTE, d1
	bne.w single
	cmpi.l #5, Lexical.TokenCount(a0)
	bne.w bad
	movea.l Lexical.Tokens(a0), a1
	lea 4*source.TOKEN_BYTES(a1), a1
	cmpi.w #tokens.KIND_COMMA, -source.TOKEN_BYTES+source.Token.Kind(a1)
	bne.w bad
	cmpi.w #tokens.KIND_IDENTIFIER, source.Token.Kind(a1)
	bne.w bad
	cmpi.l #14, source.Token.Length(a1)
	bne.w bad
	movea.l Lexical.Lexemes(a0), a2
	adda.l source.Token.Offset(a1), a2
	lea Policy(pc), a3
	moveq #13, d2
policyByte
	move.b (a2)+, d0
	cmpi.b #'_', d0
	beq.w compareByte
	ori.b #32, d0
compareByte
	cmp.b (a3)+, d0
	bne.w bad
	dbra d2, policyByte
	bra.w name
single
	cmpi.l #3, Lexical.TokenCount(a0)
	bne.w bad
name
	movea.l Lexical.Tokens(a0), a1
	lea 2*source.TOKEN_BYTES(a1), a1
	cmpi.w #tokens.KIND_IDENTIFIER, source.Token.Kind(a1)
	bne.w bad
	move.l Lexical.SourceBytes(a0), d2
	move.l Lexical.SpellingStart(a0), d3
	movea.l Lexical.Source(a0), a0
	move.l source.Token.Start(a1), d0
	move.l source.Token.End(a1), d1
	jsr syntax.rawSpan
	bne.w bad
	movea.l a1, a5
	move.l d1, d6
	beq.w bad
	cmpi.l #255, d6
	bhi.w bad
	move.l d6, d5
	addi.l #source.UnitName.Text+1, d5
	bclr #0, d5
	movea.l a6, a0
	move.l memory.Block.Used(a6), d0
	add.l d5, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a6), a4
	move.l memory.Block.Used(a6), d4
next
	tst.l d4
	beq.w insert
	cmp.w (a4), d7
	beq.w bad
	lea source.UnitName.Text(a4), a1
	movea.l a5, a0
	moveq #0, d3
	move.w 2(a4), d3
	move.l d6, d2
compare
	tst.l d2
	beq.w shorter
	tst.l d3
	beq.w advance
	cmpm.b (a1)+, (a0)+
	blo.w insert
	bhi.w advance
	subq.l #1, d2
	subq.l #1, d3
	bra.w compare
shorter
	tst.l d3
	beq.w bad
	bra.w insert
advance
	moveq #0, d0
	move.w 2(a4), d0
	addi.l #source.UnitName.Text+1, d0
	bclr #0, d0
	adda.l d0, a4
	sub.l d0, d4
	bra.w next
insert
	lea 0(a4, d4.l), a0
	lea 0(a0, d5.l), a1
	tst.l d4
	beq.w save
shift
	move.w -(a0), -(a1)
	subq.l #2, d4
	bne.w shift
save
	clr.w -2(a4, d5.l)
	move.w d7, (a4)+
	move.w d6, (a4)+
	swap d7
	move.w d7, (a4)+
	clr.w (a4)+
copy
	move.b (a5)+, (a4)+
	subq.l #1, d6
	bne.w copy
	add.l d5, memory.Block.Used(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
Policy	.byte "allow_absolute"
	.bend  ; addUnitName

; A0=declaration token, A1=unit names, D2=active one-based slot or zero.
; A permissive import admits
; only a subsequent immutable declaration. D1=1 when replacing an import.
unitDefinition	.block
	movem.l d2-d4/a1, -(sp)
	move.w d2, d4
	move.l memory.Block.Used(a1), d3
	movea.l memory.Block.Pointer(a1), a1
	move.w source.NameToken.Id(a0), d1
next
	tst.l d3
	beq.w good
	cmp.w source.UnitName.Id(a1), d1
	beq.w found
	moveq #0, d2
	move.w source.UnitName.Length(a1), d2
	addi.l #source.UnitName.Text+1, d2
	bclr #0, d2
	adda.l d2, a1
	sub.l d2, d3
	bra.w next
found
	tst.w source.UnitName.Mode(a1)
	beq.w good
	cmpi.w #source.UNIT_ALLOW_ABSOLUTE, source.UnitName.Mode(a1)
	bne.w bad
	cmpi.b #source.TOKEN_CONSTANT_DECLARATION, source.DECLARATION_MARKER(a0)
	bne.w bad
	move.w #source.UNIT_ABSOLUTE, source.UnitName.Mode(a1)
	move.w d4, source.UnitName.Target(a1)
	moveq #1, d1
	bra.w ready
good
	moveq #0, d1
ready
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d4/a1
	tst.l d0
	rts
	.bend  ; unitDefinition
	.priv
