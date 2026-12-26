; @opforge-owner: opforge.assembler.prepare.frontend
	.pub
; Resolve a structured reference for the source-control loop owner.
; A0=frontend,D0=leaf ID. D0/CCR=status,D1=static handle or bit31|slot
; with D2=layout choices.
structuredReference	.block
	movem.l a0/a2, -(sp)
	movea.l Frame.Scratch(a0), a2
	lea SCOPE_STATE(a2), a0
	adda.l #TEMPLATE_STATE, a2
	jsr templates.bodyValue
	movem.l (sp)+, a0/a2
	rts
	.bend  ; structuredReference

; A0=frontend,D0=iterator leaf,D1=node handle. D0/CCR=status, others kept.
structuredBindIterator	.block
	movem.l d2/a0/a2, -(sp)
	movea.l Frame.Scratch(a0), a2
	lea SCOPE_STATE(a2), a0
	moveq #0, d2
	move.w CONDITION_STATE+conditionals.State.Depth(a2), d2
	add.w CONDITION_STATE+conditionals.State.Deferred(a2), d2
	adda.l #TEMPLATE_STATE, a2
	jsr templates.bindIterationLocal
	movem.l (sp)+, d2/a0/a2
	rts
	.bend  ; structuredBindIterator

; A0=frontend. D1=local arena mark. Other registers preserved.
structuredLocalMark	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.localMark
	movea.l (sp)+, a0
	rts
	.bend  ; structuredLocalMark

; A0=frontend,D1=local arena mark. D0/CCR=status, other registers preserved.
structuredLocalRewind	.block
	move.l a0, -(sp)
	movea.l Frame.Scratch(a0), a0
	adda.l #TEMPLATE_STATE, a0
	jsr templates.rewindLocals
	movea.l (sp)+, a0
	rts
	.bend  ; structuredLocalRewind

	.priv
TOK = writer.TOKEN_BYTES
INSPECT_LAYOUT_CELL = 4
; A5=frontend,A6=scratch,A3=authoring frontend or zero for a generated record.
; Only generated records with a live lexical map can inspect a captured body.
; Guard expressions can also contain .declared in authored records.
; D0/CCR=status,A0 scratch. Other registers preserved.
inspectStructuredOperands	.block
	clr.w CONDITION_STATE+conditionals.State.InspectedOperand(a6)
	; Consumed definitions leave authored tokens but an empty writer record.
	movea.l Frame.Output(a5), a0
	cmpi.b #writer.RECORD_HEADER_BYTES-1, writer.RecordHeader.Length(a0)
	beq.w ordinary
	cmpa.w #0, a3
	bne.w mapped
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	tst.w templates.State.LexicalReady(a0)
	beq.w ordinary
mapped
	bsr.w declarationGuard
	bne.w body
	bsr.w inspectDeclared
	bne.w done
body
	cmpa.w #0, a3
	bne.w ordinary
	tst.l Frame.QueryBody(a5)
	beq.w ordinary
	jsr templates.hasCapturedBody  ; both guard helpers preserve the template state in A0
	bne.w inspectCapturedOperands
ordinary
	moveq #0, d0
done
	rts
	.bend  ; inspectStructuredOperands

; A5=frontend,A6=scratch. D0/CCR=status. Other registers preserved.
; Use the live TKVM ordinals and corrected writer offsets to replace complete
; structured operands. Keep the original text for spelling and listings.
inspectCapturedOperands	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l Frame.Output(a5), a4
	btst #scopes.LEXICAL_BLOCK_BIT, writer.RecordHeader.Flags(a4)
	bne.w ordinary
	move.l LINE_FRAME+writer.Frame.Count(a6), d6
	moveq #0, d7
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d7
	cmp.l d6, d7
	bhs.w ordinary
	lea TOKENS(a6), a3
	move.l d7, d0
	mulu.w #TOK, d0
	adda.l d0, a3
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind(a3)
	bne.w advance
	addq.l #1, d7
	adda.w #TOK, a3
advance
	addq.l #1, d7
	adda.w #TOK, a3
scan
	move.l d6, d0
	sub.l d7, d0
	cmpi.l #2, d0
	blo.w ordinary
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind(a3)
	bne.w advance
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind+TOK(a3)
	bne.w advance
	cmpi.l #4, d0
	blo.w qualifiedMember
	cmpi.w #tokens.KIND_OPEN_PAREN, writer.Token.Kind+2*TOK(a3)
	bne.w member
	cmpi.l #6, d0
	blo.w advance
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind+3*TOK(a3)
	bne.w advance
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind+4*TOK(a3)
	bne.w advance
	cmpi.w #tokens.KIND_CLOSE_PAREN, writer.Token.Kind+5*TOK(a3)
	bne.w advance
	lea TOK(a3), a0
	lea LengthName, a1
	bsr.w inspectKeyword
	bne.w advance
	moveq #6, d5
	moveq #BODY_COUNT, d4
	move.l d7, d0
	addq.l #3, d0
	bra.w reference
member
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind+2*TOK(a3)
	bne.w qualifiedMember
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind+3*TOK(a3)
	bne.w qualifiedMember
	lea 3*TOK(a3), a0
	moveq #BODY_MNEMONIC, d4
	lea MnemonicName, a1
	bsr.w inspectKeyword
	beq.w splitMember
	moveq #BODY_TEXT, d4
	lea TextName, a1
	bsr.w inspectKeyword
	bne.w qualifiedMember
splitMember
	moveq #4, d5
	move.l d7, d0
	bra.w reference
qualifiedMember
	; TKVM can bind a contiguous qualified name as one identifier. Split the
	; member suffix before binding the capture leaf in the current invocation.
	lea TOK(a3), a0
	moveq #BODY_MNEMONIC, d4
	lea MnemonicName, a1
	moveq #MnemonicNameEnd-MnemonicName, d0
	bsr.w memberLeaf
	bne.w bindMember
	lea TOK(a3), a0
	moveq #BODY_TEXT, d4
	lea TextName, a1
	moveq #TextNameEnd-TextName, d0
	bsr.w memberLeaf
	beq.w advance
bindMember
	lea SCOPE_STATE(a6), a1
	jsr scopes.bindCanonicalOrigin
	bne.w done
	tst.l d2
	bne.w advance
	moveq #2, d5
	move.l d1, d0
	bra.w resolve
reference
	lea PACKED_MAP(a6), a2
	add.l d0, d0
	moveq #0, d1
	move.w 0(a2, d0.l), d1
	moveq #0, d2
	move.b writer.RecordHeader.Length(a4), d2
	subq.l #parser_abi.PRVM_PACKED_DOT_BYTES-1, d2
	cmp.l d2, d1
	bhi.w advance
	lea 0(a4, d1.l), a0
	cmpi.b #parser_abi.PRVM_TOKEN_KIND_DOT, (a0)+
	bne.w advance
	cmpi.b #writer.TOKEN_NAME_MAX, writer.NameToken.Kind(a0)
	bhi.w advance
	tst.b writer.NameToken.Qualifier(a0)
	bne.w advance
	moveq #0, d0
	move.w writer.NameToken.Id(a0), d0
resolve
	movea.l a5, a0
	bsr.w structuredReference
	bne.w advance
	tst.l d1
	beq.w advance
	bmi.w layoutOperand
	move.l d4, d0
	movea.l Frame.QueryBody(a5), a2
	movea.l a5, a0
	jsr (a2)
	tst.l d0
	bne.w unavailable
	bra.w replace
layoutOperand
	bclr #templates.LAYOUT_LOCAL_BIT, d1
	cmpi.l #BODY_COUNT, d4
	beq.w layoutCount
	cmpi.l #BODY_TEXT, d4
	bne.w advance
	tst.w CONDITION_STATE+conditionals.State.Active(a6)
	beq.w textSlot
	bsr.w queueTextRead
	bne.w done
textSlot
	addq.l #writer.CAPTURE_TEXT_CELL, d1
	bra.w layoutCell
layoutCount
	addq.l #1, d1  ; the count follows the handle
layoutCell
	moveq #INSPECT_LAYOUT_CELL, d4
	tst.w CONDITION_STATE+conditionals.State.Active(a6)
	beq.w replace
	move.w #1, CONDITION_STATE+conditionals.State.LayoutOptional(a6)
replace
	bsr.w replaceInspection
	bne.w done
	add.l d5, d7
	mulu.w #TOK, d5
	adda.l d5, a3
	bra.w scan
unavailable
	tst.w CONDITION_STATE+conditionals.State.Active(a6)
	beq.w advance
	bra.w done
ordinary
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; inspectCapturedOperands

; D1=layout capture base. Publish one active check per slot before this row.
; D0/CCR=status; preserve the operand scanner's registers.
queueTextRead	.block
	movem.l d2/a0, -(sp)
	moveq #0, d2
	move.w Frame.PendingTextReadCount(a5), d2
	lea Frame.PendingTextReads(a5), a0
	move.l d2, d0
find
	tst.l d0
	beq.w append
	cmp.w (a0)+, d1
	beq.w good
	subq.l #1, d0
	bra.w find
append
	cmpi.l #TOKEN_CAPACITY/2, d2
	bhs.w bad
	move.w d1, (a0)
	addq.w #1, Frame.PendingTextReadCount(a5)
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	move.w templates.State.AuthoredLine(a0), Frame.PendingTextReadLine(a5)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/a0
	tst.l d0
	rts
	.bend  ; queueTextRead

; D0/CCR=0 for a condition containing .declared. Keep the lexical
; recipe when a template substitutes an identifier into the query.
declarationGuard	.block
	movem.l d1/a0-a1, -(sp)
	move.l LINE_FRAME+writer.Frame.Count(a6), d1
	subq.l #7, d1
	bcs.w absent
	cmpi.w #tokens.KIND_DOT, TOKENS+writer.Token.Kind(a6)
	bne.w absent
	lea TOKENS+TOK(a6), a0
	lea IfKeyword, a1
	bsr.w inspectKeyword
	beq.w guard
	lea ElseIfKeyword, a1
	bsr.w inspectKeyword
	bne.w absent
guard
	lea TOKENS+3*TOK(a6), a0
	lea DeclaredKeyword, a1
scan
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind-TOK(a0)
	bne.w advance
	bsr.w inspectKeyword
	beq.w done
advance
	adda.w #TOK, a0
	dbra d1, scan
absent
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; declarationGuard

; A5=frontend, A6=scratch. Inspect names in a bound condition before
; expression compilation. D0/CCR=status. Other registers preserved.
inspectDeclared	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l Frame.Output(a5), a4
	move.l LINE_FRAME+writer.Frame.Count(a6), d6
	subq.l #5, d6
	moveq #2, d7
	lea TOKENS+2*TOK(a6), a3
scan
	cmp.l d6, d7
	bhi.w good
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind(a3)
	bne.w advance
	lea TOK(a3), a0
	lea DeclaredKeyword, a1
	bsr.w inspectKeyword
	bne.w advance
	cmpi.w #tokens.KIND_OPEN_PAREN, writer.Token.Kind+2*TOK(a3)
	bne.w bad
	cmpi.w #tokens.KIND_REGISTER, writer.Token.Kind+3*TOK(a3)
	bhi.w bad
	cmpi.w #tokens.KIND_CLOSE_PAREN, writer.Token.Kind+4*TOK(a3)
	bne.w bad
	; A macro opens an implicit lexical block. Query the caller's module
	; by spelling, not the operand's as-yet undeclared block-local ID.
	move.l writer.Token.Length+3*TOK(a3), d0
	beq.w bad
	lea LEXEMES(a6), a0
	adda.l writer.Token.Offset+3*TOK(a3), a0
	move.l d0, d2
plain
	subq.l #1, d2
	cmpi.b #'.', 0(a0, d2.l)
	beq.w bad
	tst.l d2
	bne.w plain
	lea SCOPE_STATE(a6), a1
	move.w layout.State.Current(a1), -(sp)
	move.w layout.MODULE_STATE+modules.State.Active(a1), layout.State.Current(a1)
	jsr scopes.bindCanonicalOrigin
	lea SCOPE_STATE(a6), a1
	move.w (sp)+, layout.State.Current(a1)
	tst.l d0
	bne.w done
	move.l d1, d0
	jsr conditionals.declared
	bne.w done
	moveq #5, d5
	moveq #BODY_COUNT, d4
	bsr.w replaceInspection
	bne.w done
	addq.l #4, d7
	adda.w #4*TOK, a3
advance
	addq.l #1, d7
	adda.w #TOK, a3
	bra.w scan
bad
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; inspectDeclared
IfKeyword	.byte "if", 0
ElseIfKeyword	.byte "elseif", 0
DeclaredKeyword	.byte "declared", 0
	.align 2

; A0=TKVM name row,A1=keyword. D0/CCR=0 equal. Other registers preserved.
inspectKeyword	.block
	movem.l d1-d2/a0-a2, -(sp)
	move.l writer.Token.Length(a0), d1
	move.l writer.Token.Offset(a0), d0
	lea LEXEMES(a6), a2
	adda.l d0, a2
compare
	tst.l d1
	beq.w end
	move.b (a1)+, d2
	beq.w absent
	cmp.b (a2)+, d2
	bne.w absent
	subq.l #1, d1
	bra.w compare
end
	tst.b (a1)
	bne.w absent
	moveq #0, d0
	bra.w done
absent
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a2
	rts
	.bend  ; inspectKeyword

; A0=TKVM identifier,A1=member name,D0=suffix bytes including dot.
; A0/D0=bare capture leaf, or D0=zero on mismatch. Other registers preserved.
memberLeaf	.block
	movem.l d1-d2/a1-a2, -(sp)
	move.l writer.Token.Length(a0), d1
	sub.l d0, d1
	bls.w absent
	move.l writer.Token.Offset(a0), d0
	lea LEXEMES(a6), a0
	adda.l d0, a0
	lea 0(a0, d1.l), a2
	cmpi.b #'.', (a2)+
	bne.w absent
compare
	move.b (a1)+, d2
	beq.w matched
	cmp.b (a2)+, d2
	beq.w compare
absent
	moveq #0, d1
matched
	move.l d1, d0
	movem.l (sp)+, d1-d2/a1-a2
	rts
	.bend  ; memberLeaf

; Replace D5 lexical rows starting at D7 in A4's writer record. D4=query
; kind,D1=count or string size,A1=borrowed string. D0/CCR=status.
; The packed and lexical maps stay synchronized at untouched boundaries.
replaceInspection	.block
	movem.l d1-d7/a0-a3, -(sp)
	lea PACKED_MAP(a6), a2
	move.l d7, d0
	add.l d0, d0
	adda.l d0, a2
	moveq #0, d2
	move.w (a2), d2
	move.l d5, d3
	add.l d3, d3
	move.w 0(a2, d3.l), d3
	andi.l #$ffff, d3
	moveq #0, d0
	move.b writer.RecordHeader.Length(a4), d0
	addq.l #1, d0
	cmp.l d0, d3
	bhi.w bad
	sub.l d2, d3
	bls.w bad
	moveq #parser_abi.PRVM_NUMBER_BYTES, d6
	cmpi.l #BODY_COUNT, d4
	beq.w width
	cmpi.l #INSPECT_LAYOUT_CELL, d4
	bne.w stringWidth
	moveq #writer.NAME_TOKEN_BYTES, d6
	bra.w width
stringWidth
	move.l d1, d6
	addq.l #parser_abi.PRVM_PACKED_STRING_HEADER_BYTES, d6
width
	sub.l d3, d6
	add.l d6, d0
	cmpi.l #writer.MAX_LINE, d0
	bhi.w bad
	cmp.l Frame.Capacity(a5), d0
	bhi.w bad
	subq.l #1, d0
	move.b d0, writer.RecordHeader.Length(a4)
	lea 0(a4, d2.l), a0
	movea.l a0, a3
	adda.l d3, a3
	move.l a3, d3
	sub.l a4, d3
	addq.l #1, d0
	sub.l d6, d0
	sub.l d3, d0  ; unchanged tail, possibly empty
	beq.w payload
	tst.l d6
	beq.w payload
	movea.l a3, a2
	adda.l d6, a2
	tst.l d6
	blt.w shiftLeft
	adda.l d0, a3
	adda.l d0, a2
shiftRight
	move.b -(a3), -(a2)
	subq.l #1, d0
	bne.w shiftRight
	bra.w payload
shiftLeft
	move.b (a3)+, (a2)+
	subq.l #1, d0
	bne.w shiftLeft
payload
	cmpi.l #INSPECT_LAYOUT_CELL, d4
	beq.w layoutCount
	cmpi.l #BODY_COUNT, d4
	bne.w string
	move.b #parser_abi.PRVM_TOKEN_KIND_NUMBER, (a0)+
	move.l d1, (a0)
	bra.w map
layoutCount
	clr.b (a0)+
	move.w d1, (a0)+
	clr.b (a0)
	bra.w map
string
	move.w #1, CONDITION_STATE+conditionals.State.InspectedOperand(a6)
	move.b #parser_abi.PRVM_TOKEN_KIND_STRING, (a0)+
	move.b d1, (a0)+
	tst.l d1
	beq.w map
copyName
	move.b (a1)+, (a0)+
	subq.l #1, d1
	bne.w copyName
map
	lea PACKED_MAP(a6), a2
	move.l d7, d0
	add.l d0, d0
	adda.l d0, a2
	move.l d5, d1
	subq.l #1, d1
collapse
	move.w d2, (a2)+
	dbra d1, collapse
	move.l LINE_FRAME+writer.Frame.Count(a6), d1
	sub.l d7, d1
	sub.l d5, d1
shiftMap
	add.w d6, (a2)+
	dbra d1, shiftMap
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; replaceInspection

LengthName	.byte "len", 0
MnemonicName	.byte "mnemonic", 0
MnemonicNameEnd
TextName	.byte "text", 0
TextNameEnd
	.align 2
