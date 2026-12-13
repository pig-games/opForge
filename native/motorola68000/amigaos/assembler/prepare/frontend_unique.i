; @opforge-owner: opforge.assembler.prepare.frontend
; Recognize contiguous .unique() on TKVM code tokens. A0=identifier,
; D1=remaining rows, A6=scratch. D0/CCR=one-based marker column or zero,
; other registers preserved. TKVM may include a qualified suffix in the
; identifier itself or emit a dot followed by the bare leaf.
invocationToken	.block
	cmpi.l #3, d1
	blo.w absent
	cmpi.w #tokens.KIND_OPEN_PAREN, writer.Token.Kind+writer.TOKEN_BYTES(a0)
	bne.w absent
	cmpi.w #tokens.KIND_CLOSE_PAREN, writer.Token.Kind+2*writer.TOKEN_BYTES(a0)
	bne.w absent
	move.l writer.Token.End+2*writer.TOKEN_BYTES(a0), d0
	subq.l #2, d0
	cmp.l writer.Token.End(a0), d0
	bne.w absent
	move.l writer.Token.Length(a0), d0
	cmpi.l #6, d0
	blo.w absent
	bhi.w qualified
	move.l a0, d0
	sub.l a6, d0
	cmpi.l #TOKENS+writer.TOKEN_BYTES, d0
	blo.w absent
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind-writer.TOKEN_BYTES(a0)
	bne.w absent
	move.l writer.Token.End(a0), d0
	subq.l #7, d0
	cmp.l writer.Token.Start-writer.TOKEN_BYTES(a0), d0
	bne.w absent
	moveq #6, d0
qualified
	add.l writer.Token.Offset(a0), d0
	bcs.w absent
	cmpi.l #LEXEME_BYTES, d0
	bhi.w absent
	movem.l d1-d2/a0-a1, -(sp)
	lea LEXEMES(a6), a1
	adda.l d0, a1
	cmpi.l #6, writer.Token.Length(a0)
	beq.w compare
	cmpi.b #'.', -7(a1)
	bne.w mismatch
compare
	lea -6(a1), a1
	lea InvocationLeaf(pc), a0
	moveq #6, d0
	bsr.w equal
	bne.w mismatch
	movem.l (sp)+, d1-d2/a0-a1
	move.l writer.Token.End(a0), d0
	subq.l #7, d0
	rts
mismatch
	movem.l (sp)+, d1-d2/a0-a1
absent
	moveq #0, d0
	rts
	.bend  ; invocationToken
InvocationLeaf	.byte "unique"

; A0=whole-line plan frame, D7=TKVM count, A6=scratch. D0/CCR=status,
; preserves other registers. Mark only matched PRVM name and literal rows.
; The owned plan carries these annotations across capture and nested calls.
markInvocation	.block
	movem.l d1-d3/a0-a1, -(sp)
	move.l macro_plans.Frame.RecipeCount(a0), d2
	movea.l macro_plans.Frame.RecipeEvents(a0), a1
	move.l d7, d1
	lea TOKENS(a6), a0
scan
	cmpi.l #3, d1
	blo.w ready
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a0)
	bne.w next
	bsr.w invocationToken
	beq.w next
	move.l d0, d3
	subq.l #1, d3
seek
	cmpi.l #2, d2
	blo.w bad
	cmp.l macro_plans.Row.SpellingStart(a1), d3
	beq.w found
	blo.w bad
	adda.w #macro_plans.ROW_BYTES, a1
	subq.l #1, d2
	bra.w seek
found
	cmpi.w #parser_abi.PRVM_RESULT_MACRO_NAMED, macro_plans.Row.Kind(a1)
	bne.w bad
	addq.l #7, d3
	cmp.l macro_plans.Row.SpellingEnd(a1), d3
	bne.w bad
	cmpi.w #parser_abi.PRVM_RESULT_MACRO_LITERAL, macro_plans.Row.Kind+macro_plans.ROW_BYTES(a1)
	bne.w bad
	cmp.l macro_plans.Row.SpellingStart+macro_plans.ROW_BYTES(a1), d3
	bne.w bad
	addq.l #2, d3
	cmp.l macro_plans.Row.SpellingEnd+macro_plans.ROW_BYTES(a1), d3
	bhi.w bad
	move.w #fragment_binding.UNIQUE_MARK, macro_plans.Row.Flags(a1)
	move.w #fragment_binding.UNIQUE_MARK, macro_plans.Row.Flags+macro_plans.ROW_BYTES(a1)
next
	adda.w #writer.TOKEN_BYTES, a0
	subq.l #1, d1
	bra.w scan
ready
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; markInvocation
