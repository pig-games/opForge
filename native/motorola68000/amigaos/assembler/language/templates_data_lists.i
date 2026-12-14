; @opforge-owner: opforge.assembler.language.templates
	.pub
; D1=List word, A3/D0=element spelling/bytes. D0/CCR=element kind or zero.
; Shared lowercase names are also used by the bound macro header.
dataListKind	.block
	movem.l d1-d2/a0, -(sp)
	ori.l #$20202020, d1
	cmp.l ListName, d1
	bne.w missing
	cmpi.l #5, d0
	beq.w identifier
	cmpi.l #4, d0
	bne.w missing
	move.l (a3), d0
	ori.l #$20202020, d0
	lea DataNames, a0
	moveq #LIST_BYTE, d2
next
	cmp.l (a0)+, d0
	beq.w found
	addq.l #1, d2
	cmpi.l #LIST_EXPR, d2
	bls.w next
	bra.w missing
identifier
	move.l (a3), d0
	ori.l #$20202020, d0
	cmp.l IdentName, d0
	bne.w missing
	move.b 4(a3), d0
	ori.b #$20, d0
	cmp.b IdentName+4, d0
	bne.w missing
	moveq #LIST_IDENT, d2
	bra.w found
missing
	moveq #0, d2
found
	move.l d2, d0
	movem.l (sp)+, d1-d2/a0
	rts
	.bend  ; dataListKind

; The final data actual occupies one ordinary slot, including every comma.
; A4=unpublished call, D0=element kind. D0/CCR=status, other registers kept.
; Validate expressions without folding. For literal lists, copy the bounded
; input before expanding strings in place. No per-element allocation.
	.priv
normalizeList	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #source.MAX_LINE, sp
	move.l d0, d7
	moveq #0, d6
	move.w CallFrame.ArgCount(a4), d6
	beq.w bad
	subq.w #1, d6
	add.w d6, d6
	lea CallFrame.Argument(a4), a0
	lea TEXT(a4), a3
	lea TEXT_END0(a4), a5
	tst.w d6
	beq.w first
	adda.w CallFrame.ArgEnd0-2(a4, d6.w), a0
	adda.w -2(a5, d6.w), a3
first
	lea CallFrame.Argument(a4), a1
	adda.w CallFrame.ArgBytes(a4), a1
	cmpa.l a1, a0
	bhs.w bad
	cmpi.l #LIST_IDENT, d7
	beq.w identifiers
	cmpi.l #LIST_EXPR, d7
	beq.w expressions
	cmpi.l #SCALAR_EXPR, d7
	beq.w expressions
	cmpi.l #LIST_LONG, d7
	bhi.w bad
	movea.l a0, a2
	movea.l sp, a5
copy
	move.b (a0)+, (a5)+
	cmpa.l a1, a0
	blo.w copy
	movea.l sp, a0
	movea.l a5, a1
	lea CallFrame.Argument+ARG_LIMIT(a4), a5
	lea TEXT+TEXT_LIMIT(a4), a6
	moveq #0, d5  ; brace depth
	moveq #0, d4  ; flattened count
item
	cmpa.l a1, a0
	bhs.w bad
	move.b (a0)+, d0
	cmpi.b #abi.PRVM_TOKEN_KIND_NUMBER, d0
	beq.w number
	cmpi.b #abi.PRVM_TOKEN_KIND_OPEN_BRACE, d0
	beq.w nested
	cmpi.b #abi.PRVM_TOKEN_KIND_STRING, d0
	bne.w bad
	cmpi.l #LIST_BYTE, d7
	bne.w bad
	cmpa.l a1, a0
	bhs.w bad
	moveq #0, d3
	move.b (a0)+, d3
string
	tst.w d3
	beq.w separator
	cmpa.l a1, a0
	bhs.w bad
	moveq #0, d1
	move.b (a0)+, d1
	bsr.w emit
	bne.w bad
	subq.w #1, d3
	bra.w string
nested
	addq.w #1, d5
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_BRACE, (a0)
	bne.w item
	bra.w separator
number
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #source.NUMBER_BYTES-1, d0
	blo.w bad
	move.l (a0)+, d1
	cmpi.l #LIST_LONG, d7
	beq.w accepted
	cmpi.l #$ffff, d1
	bhi.w bad
	cmpi.l #LIST_WORD, d7
	beq.w accepted
	cmpi.l #$ff, d1
	bhi.w bad
accepted
	bsr.w emit
	bne.w bad
separator
	cmpa.l a1, a0
	beq.w finish
	move.b (a0)+, d0
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, d0
	beq.w item
	cmpi.b #abi.PRVM_TOKEN_KIND_CLOSE_BRACE, d0
	bne.w bad
	subq.w #1, d5
	bcs.w bad
	bra.w separator
finish
	tst.w d5
	bne.w bad
	tst.w d4
	beq.w bad
	lea CallFrame.Argument(a4), a0
	suba.l a0, a2
	move.w a2, CallFrame.ArgBytes(a4)
	move.w a2, CallFrame.ArgEnd0(a4, d6.w)
	lea TEXT(a4), a0
	suba.l a0, a3
	move.w a3, TEXT_BYTES(a4)
	lea TEXT_END0(a4), a0
	move.w a3, 0(a0, d6.w)
	bra.w good
; Every member is a single unqualified name. Keep the original text so
; the iterator and forwarded list both retain caller capitalization.
identifiers
	lea TEXT(a4), a2
	suba.l a2, a3
	move.w a3, d0
	cmp.w TEXT_BYTES(a4), d0
	bhs.w bad
	addq.w #1, d0
	move.w d0, CallFrame.IdentList(a4)
identifier
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #source.NAME_TOKEN_BYTES, d0
	blo.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_IDENTIFIER, (a0)
	bne.w bad
	tst.b source.NameToken.Qualifier(a0)
	bne.w bad
	addq.l #source.NAME_TOKEN_BYTES, a0
	cmpa.l a1, a0
	beq.w good
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a0)+
	bne.w bad
	bra.w identifier
expressions
	movea.l sp, a3
	lea source.MAX_LINE(sp), a4
	jsr closedExpression.compileValueUnfolded
	bne.w bad
	cmpa.l a1, a0
	beq.w good
	bhi.w bad
	cmpi.l #SCALAR_EXPR, d7
	beq.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a0)+
	bne.w bad
	cmpa.l a1, a0
	blo.w expressions
bad
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	adda.w #source.MAX_LINE, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts

; D1=u32. Append both canonical packed number and matching lexical spelling.
; D4 counts elements, A2/A3 are cursors, A5/A6 limits. Clobbers D0-D2.
emit
	tst.w d4
	beq.w value
	cmpa.l a5, a2
	bhs.w overflow
	cmpa.l a6, a3
	bhs.w overflow
	move.b #abi.PRVM_TOKEN_KIND_COMMA, (a2)+
	move.b #',', (a3)+
value
	move.l a5, d0
	sub.l a2, d0
	cmpi.l #source.NUMBER_BYTES, d0
	blo.w overflow
	move.b #abi.PRVM_TOKEN_KIND_NUMBER, (a2)+
	move.l d1, (a2)+
	cmpa.l a6, a3
	bhs.w overflow
	move.b #'$', (a3)+
	moveq #28, d2
digit
	move.l d1, d0
	lsr.l d2, d0
	tst.l d0
	bne.w write
	cmpi.w #4, d2
	bhi.w advance
write
	andi.w #15, d0
	cmpa.l a6, a3
	bhs.w overflow
	cmpi.b #10, d0
	blo.w decimal
	addi.b #39, d0
decimal
	addi.b #'0', d0
	move.b d0, (a3)+
advance
	subq.w #4, d2
	bpl.w digit
	addq.w #1, d4
	moveq #0, d0
	rts
overflow
	moveq #1, d0
	rts
	.bend  ; normalizeList
