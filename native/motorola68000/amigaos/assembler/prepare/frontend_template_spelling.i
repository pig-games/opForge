; A0=macro plan frame,A5=session,A6=scratch. Add one prospective declaration
; or scope-name span inside the original spelling already owned by the plan.
; Preserve registers. Canonical declaration and scope roles are selected later.
addTemplatePlanSpelling	.block
	movem.l d0-d4/a0-a4, -(sp)
	movea.l a0, a4
	move.l macro_plans.Frame.Count(a4), d4
	cmpi.l #macro_plans.MAX_ROWS, d4
	bhs.w done
	movea.l Frame.Output(a5), a0
	moveq #0, d3
	btst #0, writer.RecordHeader.Flags(a0)
	bne.w checkScopeOperand
	cmpi.b #writer.TOKEN_NAME_MAX, writer.RECORD_HEADER_BYTES(a0)
	bhi.w checkScopeOperand
	tst.w LINE_FRAME+writer.Frame.HeadToken(a6)
	bne.w token
checkScopeOperand
	lea SCOPE_STATE(a6), a1
	jsr scopes.statementRole
	cmpi.l #scopes.KEY_NAMESPACE, d0
	beq.w operand
	cmpi.l #scopes.KEY_STRUCT, d0
	bne.w done
operand
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d3
	addq.l #2, d3
token
	cmp.l macro_plans.Frame.TokenCount(a4), d3
	bhs.w done
	lea TOKENS(a6), a1
	move.l d3, d0
	mulu.w #writer.TOKEN_BYTES, d0
	adda.l d0, a1
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind(a1)
	bne.w done
	movea.l macro_plans.Frame.PackedMap(a4), a2
	move.l d3, d0
	add.l d0, d0
	moveq #0, d1
	move.w 2(a2, d0.l), d1
	sub.w 0(a2, d0.l), d1
	cmpi.w #writer.NAME_TOKEN_BYTES, d1
	bne.w done
	move.l writer.Token.Start(a1), d1
	move.l writer.Token.End(a1), d2
	subq.l #1, d1
	subq.l #1, d2
	movea.l macro_plans.Frame.Events(a4), a3
	cmp.l d1, d2
	bls.w done
	moveq #0, d0
	cmp.l macro_plans.Row.SpellingStart(a3), d1
	blo.w detached
	cmp.l macro_plans.Row.SpellingEnd(a3), d2
	bls.w spellingReady
detached
	moveq #macro_plans.DISPLAY_DETACHED, d0
spellingReady
	move.w d0, -(sp)
	move.l d4, d0
	lsl.l #5, d0
	adda.l d0, a3
	move.w #macro_plans.DISPLAY_NAME, macro_plans.Row.Kind(a3)
	move.w (sp)+, macro_plans.Row.Flags(a3)
	move.l d3, macro_plans.Row.PackedStart(a3)
	move.l d3, d0
	addq.l #1, d0
	move.l d0, macro_plans.Row.PackedEnd(a3)
	move.l d1, macro_plans.Row.SpellingStart(a3)
	move.l d2, macro_plans.Row.SpellingEnd(a3)
	move.l d3, macro_plans.Row.Aux0(a3)
	clr.l macro_plans.Row.Aux1(a3)
	clr.l macro_plans.Row.Aux2(a3)
	addq.l #1, macro_plans.Frame.Count(a4)
done
	movem.l (sp)+, d0-d4/a0-a4
	rts
	.bend  ; addTemplatePlanSpelling

; A1=template state,A5=session,A6=scratch. Physical or already-expanded
; lexical calls can borrow the caller's first token until templates.line copies
; it into its call frame. Numeric body lines already carry their candidate.
setTemplateCallSpelling	.block
	movem.l d0-d1/a0-a2, -(sp)
	movea.l a1, a2
	movea.l Frame.Output(a5), a0
	cmpi.b #writer.RECORD_HEADER_BYTES+writer.NAME_TOKEN_BYTES-1, writer.RecordHeader.Length(a0)
	blo.w done
	btst #0, writer.RecordHeader.Flags(a0)
	bne.w done
	cmpi.b #writer.TOKEN_NAME_MAX, writer.RECORD_HEADER_BYTES(a0)
	bhi.w done
	cmpi.w #tokens.KIND_IDENTIFIER, writer.Token.Kind+TOKENS(a6)
	bne.w done
	moveq #0, d0
	moveq #0, d1
	bsr.w occurrenceSpelling
	bne.w done
	move.l a1, templates.State.DisplayName(a2)
	move.l d1, templates.State.DisplayNameBytes(a2)
	clr.l templates.State.DisplayNameToken(a2)
done
	movem.l (sp)+, d0-d1/a0-a2
	rts
	.bend  ; setTemplateCallSpelling

; A1=template state,A5=session,A6=scratch. Borrow the original call source
; while the current capture lease is still valid. All registers preserved.
templateListingInput	.block
	tst.l templates.State.ListingBuffer(a1)
	beq.w done
	movem.l d0-d1/a0-a1, -(sp)
	move.l CAPTURE_RECORD(a6), d0
	beq.w direct
	movea.l d0, a1
	jsr capture.spellingView
	bra.w publish
direct
	movea.l Frame.Source(a5), a0
	move.l Frame.SourceBytes(a5), d0
publish
	movea.l 12(sp), a1
	move.l a0, templates.State.ListingSource(a1)
	move.l d0, templates.State.ListingBytes(a1)
	move.l LINE_NUMBER(a6), templates.State.ListingLine(a1)
	movem.l (sp)+, d0-d1/a0-a1
done
	rts
	.bend  ; templateListingInput

; A1/D0=bound source,A6=scratch. The template cursor owns the display line.
publishTemplateListing	.block
	move.l a0, -(sp)
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	move.l a1, templates.State.ListingSource(a0)
	move.l d0, templates.State.ListingBytes(a0)
	movea.l (sp)+, a0
	rts
	.bend  ; publishTemplateListing

; A1/D0=bound segment body,A4=validated call,A5=session,A6=scratch.
; Write the authored label before the trimmed body, using the space reserved
; before RAW_LINE. D0/status,D1=tokens,D2=joined bytes,D3=lexemes,D4=code end,
; A1=joined source on success. Clobbers A0/A2.
tokenizeLabeledTemplate	.block
	jsr templates.segmentSpelling
	move.l Frame.Source(a5), -(sp)
	move.l Frame.SourceBytes(a5), -(sp)
	move.l CODE_END(a6), -(sp)
	move.l a1, Frame.Source(a5)
	move.l d0, Frame.SourceBytes(a5)
	bsr.w tokenizeLine
	movea.l Frame.Source(a5), a1
	move.l Frame.SourceBytes(a5), d2
	move.l CODE_END(a6), d4
	move.l (sp)+, CODE_END(a6)
	move.l (sp)+, Frame.SourceBytes(a5)
	move.l (sp)+, Frame.Source(a5)
	tst.l d0
	rts
	.bend  ; tokenizeLabeledTemplate

; A5=session,A6=scratch. The joined line already has TKVM rows and a packed
; head. Select call arguments with the same descriptor path as physical calls.
; The tokenizer supplies the exact code extent, including whitespace. D0=status.
planExpandedCall	.block
	move.l Frame.Source(a5), -(sp)
	move.l Frame.SourceBytes(a5), -(sp)
	move.l CAPTURE_RECORD(a6), -(sp)
	move.l CODE_END(a6), -(sp)
	movea.l a6, a0
	adda.l #RAW_SOURCE, a0
	move.l (a0), Frame.Source(a5)
	move.l RAW_BYTES-RAW_SOURCE(a0), Frame.SourceBytes(a5)
	move.l RAW_CODE_END-RAW_SOURCE(a0), CODE_END(a6)
	clr.l CAPTURE_RECORD(a6)
	bsr.w initialPlan
	move.l (sp)+, CODE_END(a6)
	move.l (sp)+, CAPTURE_RECORD(a6)
	move.l (sp)+, Frame.SourceBytes(a5)
	move.l (sp)+, Frame.Source(a5)
	tst.l d0
	rts
	.bend  ; planExpandedCall
