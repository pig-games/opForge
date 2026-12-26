; @opforge-owner: opforge.assembler.prepare.frontend
; Only semantic replay may enable search, never capture, preview or
; template definition. D0/CCR=0 ordinary, 1 consumed, -1 rejected.
profileSearch	.block
	movem.l d1/a0-a1, -(sp)
	tst.l d1
	beq.w ordinary
	cmpi.w #tokens.KIND_IDENTIFIER, TOKENS+writer.Token.Kind(a6)
	bne.w ordinary
	cmpi.l #1, TOKENS+writer.Token.Start(a6)
	beq.w ordinary
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	tst.w templates.State.Open(a0)
	bne.w ordinary
	movea.l CAPTURE_RECORD(a6), a1
	jsr capture.spellingView
	tst.l d1
	bne.w ordinary
	movea.l a6, a1
	adda.l #CONDITION_STATE, a1
	move.w conditionals.State.Active(a1), d1
	movea.l Frame.Package(a5), a1
	jsr translation.searchDirective
	cmpi.l #1, d0
	bne.w done
	move.l Frame.Origin(a5), d1
	bsr.w assetSearch
	bne.w bad
	moveq #1, d0
	bra.w done
bad
	moveq #-1, d0
	bra.w done
ordinary
	moveq #0, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; profileSearch

; D0=1 register or 0 query, D1=physical origin, A5/A6=front/scratch.
; D0/CCR=0 authorized, 1 rejected or absent. Preserve all other registers.
assetSearch	.block
	movem.l a0-a2, -(sp)
	movea.l Frame.AssetSearch(a5), a2
	cmpa.l #0, a2
	beq.w missing
	movea.l a5, a0
	lea PROFILE_SEARCH(a6), a1
	jsr (a2)
	bra.w done
missing
	moveq #1, d0
done
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; assetSearch

; Select an already-defined profile template before ordinary statement
; dispatch. Work only on the private replay rows. Never intern a failed
; candidate, replay a skipped declaration, or modify the capture record.
profileCall	.block
	movem.l d2/d4-d7/a0-a4, -(sp)
	move.l d3, PROFILE_END(a6)
	move.l d1, d7
	beq.w good
	movea.l Frame.Package(a5), a0
	jsr profileImport.family
	bne.w good
	move.w #1, SCOPE_STATE+scopes.SECTION_STATE+sections.State.Profile(a6)
	move.l #1<<binding_records.EXACT_LEAF_BIT, SCOPE_STATE+layout.State.DeclarationFlags(a6)
	move.l d3, -(sp)
	bsr.w profileNames
	movem.l (sp)+, d4
	bne.w bad
	move.l d3, PROFILE_END(a6)
	lea TOKENS(a6), a3
	btst #capture.PRIOR_BIT, BOUND_FLAGS(a6)
	beq.w ordinary
	cmpi.l #3, d7
	bne.w bad
	lea 2*writer.TOKEN_BYTES(a3), a3
	bra.w original
ordinary
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a3)
	bne.w good
	cmpi.l #1, writer.Token.Start(a3)
	beq.w original
	movea.l a6, a4
	adda.l #TEMPLATE_STATE, a4
	tst.w templates.State.Count(a4)
	beq.w good
	tst.w templates.State.Open(a4)
	bne.w good
	bra.w spelling
original
	cmp.l writer.Token.Offset(a3), d4
	bls.w good
	; TKVM folds identifier lexemes. A definition or a prior-name
	; operand needs the original spelling, even with no templates yet.
	bsr.w profilePhysicalName
	bne.w bad
	lea LEXEMES(a6), a1
	adda.l writer.Token.Offset(a3), a1
	tst.l d2
	beq.w good
copy
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bne.w copy
	bra.w good
spelling
	bsr.w profilePhysicalName
	bne.w bad
	move.l d2, d0
	lea LEXEMES+1(a6), a2
	adda.l d3, a2
	movea.l a2, a1
	move.l #LEXEME_BYTES-1, d1
	sub.l d3, d1
	bls.w bad
	jsr translation.callName
	bne.w good
	; Follow the same definition-order chain as bound template calls.
	; A folded bucket only narrows the search. Exact case still matters.
	move.l d1, d5
	move.l d1, d0
	movea.l a2, a0
	jsr scopes.templateSpellingKey
	move.l d1, d0
	movea.l templates.DEFS+memory.Block.Pointer(a4), a1
	adda.l #templates.CANDIDATES, a4
	movea.l a4, a0
	jsr templateIndex.first
next
	move.w d1, d4
	beq.w good
	subq.w #1, d1
	mulu.w #templates.DEF_BYTES, d1
	lea 0(a1, d1.l), a0
	tst.w templates.Def.Kind(a0)
	bne.w advance
	moveq #0, d0
	move.w templates.Def.Name(a0), d0
	movea.l a2, a0
	move.l d5, d1
	bsr.w exactTemplateName
	bmi.w bad
	beq.w selected
advance
	move.w d4, d1
	movea.l a4, a0
	jsr templateIndex.next
	bra.w next
good
	move.l d7, d1
	moveq #0, d0
	bra.w done
selected
	movea.l CAPTURE_RECORD(a6), a1
	jsr capture.spellingView
	move.l writer.Token.End(a3), d2
	subq.l #1, d2
	sub.l d1, d2
	bcs.w bad
	sub.l d2, d0
	bcs.w bad
	adda.l d2, a0
	jsr translation.callOperands
	bne.w bad
	; A selected legacy macro can omit its last actual argument.
	; The shared statement binder still sees all commas on ordinary calls.
	cmpi.l #3, d7
	blo.w head
	move.l d7, d0
	mulu.w #writer.TOKEN_BYTES, d0
	lea 0(a3, d0.l), a0
	cmpi.w #tokens.KIND_COMMA, -writer.TOKEN_BYTES+writer.Token.Kind(a0)
	bne.w head
	subq.l #1, d7
	tst.l Frame.SourceBytes(a5)
	beq.w head
	move.l -writer.TOKEN_BYTES+writer.Token.Start(a0), d0
	subq.l #1, d0
	move.l d0, CODE_END(a6)
head
	move.l d5, d1
	cmpi.l #TOKEN_CAPACITY, d7
	bhs.w bad
	move.l d7, d0
	mulu.w #writer.TOKEN_BYTES, d0
	lea 0(a3, d0.l), a0
	lea writer.TOKEN_BYTES(a0), a1
shift
	move.l -(a0), -(a1)
	cmpa.l a3, a0
	bhi.w shift
	move.b #'.', -1(a2)
	move.w #tokens.KIND_DOT, writer.Token.Kind(a3)
	clr.w writer.Token.Reserved(a3)
	move.l d3, writer.Token.Offset(a3)
	move.l #1, writer.Token.Length(a3)
	move.l writer.Token.Start(a3), writer.Token.End(a3)
	subq.l #1, writer.Token.Start(a3)
	addq.l #1, d3
	move.l d3, writer.TOKEN_BYTES+writer.Token.Offset(a3)
	move.l d1, writer.TOKEN_BYTES+writer.Token.Length(a3)
	add.l d1, d3
	addq.l #1, d7
	bra.w good
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/d4-d7/a0-a4
	tst.l d0
	rts
	.bend  ; profileCall

profilePhysicalName	.block
	movea.l CAPTURE_RECORD(a6), a1
	jsr capture.spellingView
	move.l writer.Token.Start(a3), d2
	subq.l #1, d2
	sub.l d1, d2
	bcs.w unavailable
	sub.l d2, d0
	bcs.w unavailable
	adda.l d2, a0
	move.l writer.Token.Length(a3), d2
	cmp.l d2, d0
	blo.w unavailable
	moveq #0, d0
	rts
unavailable
	moveq #1, d0
	rts
	.bend  ; profilePhysicalName

; Apply the family spelling policy before binding private replay tokens.
; A capture may be reused, so append replacements only to the lexeme scratch.
profileNames	.block
	movem.l d1-d2/d4-d7/a0-a4, -(sp)
	movea.l a6, a4
	adda.l #CONDITION_STATE, a4
	tst.w conditionals.State.Active(a4)
	beq.w good
	movea.l a6, a4
	adda.l #TEMPLATE_STATE, a4
	tst.w templates.State.Open(a4)
	bne.w good
	movea.l CAPTURE_RECORD(a6), a1
	jsr capture.spellingView
	lea PROFILE_NAMES(a6), a1
	jsr translation.checkAlias
	bne.w bad
	lea TOKENS(a6), a3
	move.l d7, d6
	cmpi.l #2, d6
	blo.w good
	moveq #0, d5
	cmpi.w #tokens.KIND_OP_EQ, writer.TOKEN_BYTES+writer.Token.Kind(a3)
	beq.w definition
	cmpi.w #tokens.KIND_IDENTIFIER, writer.TOKEN_BYTES+writer.Token.Kind(a3)
	bne.w keyword
	lea LEXEMES(a6), a0
	adda.l writer.TOKEN_BYTES+writer.Token.Offset(a3), a0
	move.l writer.TOKEN_BYTES+writer.Token.Length(a3), d0
	jsr profileImport.isEquate
	bne.w keyword
definition
	moveq #1, d5
	bra.w next
keyword
	cmpi.w #tokens.KIND_DOT, writer.Token.Kind(a3)
	beq.w skipDot
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a3)
	bne.w good
	lea LEXEMES(a6), a0
	adda.l writer.Token.Offset(a3), a0
	move.l writer.Token.Length(a3), d0
	jsr profileImport.definesOperand
	move.l d0, d5
	bra.w operand
skipDot
	btst #capture.PRIOR_BIT, BOUND_FLAGS(a6)
	beq.w directive
	lea LEXEMES(a6), a0
	adda.l writer.TOKEN_BYTES+writer.Token.Offset(a3), a0
	move.l writer.TOKEN_BYTES+writer.Token.Length(a3), d0
	jsr profileImport.priorOperand
	move.l d0, d5
directive
	lea writer.TOKEN_BYTES(a3), a3
	subq.l #1, d6
operand
	lea writer.TOKEN_BYTES(a3), a3
	subq.l #1, d6
	beq.w good
next
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a3)
	bne.w advance
	bsr.w profilePhysicalName
	bne.w bad
	move.l d2, d0
	moveq #0, d1
	move.w SCOPE_STATE+layout.MODULE_STATE+modules.State.Active(a6), d1
	move.l d5, d2
	lea PROFILE_NAMES(a6), a1
	lea LEXEMES(a6), a2
	adda.l d3, a2
	cmpi.l #LEXEME_BYTES-translation.CASE_NAME_BYTES, d3
	bhi.w bad
	jsr translation.equate
	bne.w bad
	tst.l d1
	beq.w advance
	move.l d3, writer.Token.Offset(a3)
	move.l d1, writer.Token.Length(a3)
	add.l d1, d3
advance
	moveq #0, d5
	lea writer.TOKEN_BYTES(a3), a3
	subq.l #1, d6
	bne.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/d4-d7/a0-a4
	tst.l d0
	rts
	.bend  ; profileNames

; A rewritten statement argument must reach the lexical template consumer
; with the same spelling as the bound token. Project only changed rows into
; session scratch. Preserve all separators, quotes and comment bytes.
; D0=first appended lexeme offset,D1=token count,D3=used lexeme bytes.
projectProfileLine	.block
	movem.l d1-d7/a0-a4, -(sp)
	; Appended call heads follow the mapped operands in lexeme scratch.
	cmp.l PROFILE_END(a6), d0
	beq.w good
	move.l d0, d7
	move.l d1, d6
	movea.l CAPTURE_RECORD(a6), a1
	jsr capture.spellingView
	tst.l d1
	bne.w bad
	movea.l a0, a4
	move.l d0, d5
	add.l d3, d0
	lea PROFILE_LINE(a6), a0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a2
	move.l a2, Frame.Source(a5)
	lea TOKENS(a6), a3
	moveq #0, d4
	moveq #0, d2
next
	move.l writer.Token.Start(a3), d0
	subq.l #1, d0
	add.l d2, writer.Token.Start(a3)
	cmp.l writer.Token.Offset(a3), d7
	bhi.w unchanged
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a3)
	bne.w unchanged
	move.l writer.Token.Offset(a3), d1
	cmp.l PROFILE_END(a6), d1
	bhs.w unchanged
	cmp.l d5, d0
	bhi.w bad
	move.l d0, d1
	sub.l d4, d1
	bcs.w bad
	beq.w replace
copy
	move.b 0(a4, d4.l), (a2)+
	addq.l #1, d4
	subq.l #1, d1
	bne.w copy
replace
	move.l writer.Token.End(a3), d4
	subq.l #1, d4
	cmp.l d5, d4
	bhi.w bad
	sub.l d4, d0
	add.l d0, d2
	move.l writer.Token.Length(a3), d1
	add.l d1, d2
	lea LEXEMES(a6), a0
	adda.l writer.Token.Offset(a3), a0
nameCopy
	move.b (a0)+, (a2)+
	subq.l #1, d1
	bne.w nameCopy
unchanged
	add.l d2, writer.Token.End(a3)
	lea writer.TOKEN_BYTES(a3), a3
	subq.l #1, d6
	bne.w next
tail
	cmp.l d5, d4
	bhs.w ready
	move.b 0(a4, d4.l), (a2)+
	addq.l #1, d4
	bra.w tail
ready
	add.l d2, d5
	move.l d5, Frame.SourceBytes(a5)
	add.l d2, CODE_END(a6)
	clr.l CAPTURE_RECORD(a6)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; projectProfileLine
