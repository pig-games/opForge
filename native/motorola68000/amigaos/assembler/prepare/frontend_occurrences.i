; Part of opforge.assembler.prepare.frontend.
; The sink consumes these copied spans after the lexical page is unpinned.
	.priv
; Return this record's scope role in D0, or -1 when no classification was requested.
classifyOccurrence	.block
	moveq #-1, d0
	tst.w Frame.EnableOccurrences(a5)
	beq.w done
	movem.l a0-a1, -(sp)
	movea.l Frame.Output(a5), a0
	lea SCOPE_STATE(a6), a1
	jsr scopes.statementRole
	move.w d0, Frame.OccurrenceRole(a5)
	move.w SCOPE_STATE+layout.MODULE_STATE+modules.State.Visibility(a6), Frame.OccurrenceVisibility(a5)
	move.w SCOPE_STATE+layout.State.Current(a6), Frame.OccurrenceScope(a5)
	clr.w Frame.OccurrenceNamedHead(a5)
	cmpi.b #8, writer.RecordHeader.Length(a0)
	blo.w restored
	cmpi.b #writer.TOKEN_NAME_MAX, writer.RECORD_HEADER_BYTES(a0)
	bhi.w restored
	move.w #1, Frame.OccurrenceNamedHead(a5)
	cmpi.w #scopes.KEY_NAMESPACE, Frame.OccurrenceRole(a5)
	bne.w restored
	; An explicit namespace operand takes precedence over the address label.
	cmpi.b #writer.RECORD_HEADER_BYTES+2*writer.NAME_TOKEN_BYTES+1, writer.RecordHeader.Length(a0)
	bls.w restored
	move.w #-1, Frame.OccurrenceNamedHead(a5)
restored
	movem.l (sp)+, a0-a1
done
	rts
	.bend  ; classifyOccurrence

; After selected scope lowering, the emitted prefix is authoritative for
; declaration kind and ID. The pre-lowering role retains consumed scope events.
publishOccurrence	.block
	tst.w Frame.EnableOccurrences(a5)
	beq.w disabled
	movem.l d0-d7/a0-a4, -(sp)
	movea.l Frame.Output(a5), a4
	moveq #0, d7
	move.w Frame.OccurrenceRole(a5), d7
	moveq #0, d6
	move.w Frame.OccurrenceVisibility(a5), d6
	cmpi.w #scopes.KEY_ENDSTRUCT, d7
	beq.w closeStruct
	moveq #0, d4
	move.b writer.RecordHeader.Length(a4), d0
	cmpi.b #8, d0
	blo.w scopesOnly
	cmpi.b #writer.TOKEN_NAME_MAX, writer.RECORD_HEADER_BYTES(a4)
	bhi.w scopesOnly
	move.b 8(a4), d0
	cmpi.b #writer.TOKEN_LABEL_DECLARATION, d0
	beq.w leaf
	cmpi.b #writer.TOKEN_CONSTANT_DECLARATION, d0
	beq.w leaf
	cmpi.b #writer.TOKEN_MUTABLE_DECLARATION, d0
	beq.w leaf
	cmpi.b #writer.TOKEN_CONDITIONAL_DECLARATION, d0
	bne.w scopesOnly
leaf
	moveq #0, d0
	moveq #0, d1
	bsr.w occurrenceSpelling
	bne.w scopesOnly
	moveq #0, d4
	move.w 5(a4), d4
	moveq #occurrences.DECLARATION, d5
	moveq #0, d3
	bsr.w addOccurrence
scopesOnly
	cmpi.w #scopes.KEY_BLOCK, d7
	beq.w blockScope
	cmpi.w #scopes.KEY_NAMESPACE, d7
	beq.w namedScope
	cmpi.w #scopes.KEY_MODULE, d7
	beq.w operandScope
	cmpi.w #scopes.KEY_STRUCT, d7
	beq.w structScope
	cmpi.w #scopes.KEY_ENDBLOCK, d7
	beq.w exitScope
	cmpi.w #scopes.KEY_ENDNAMESPACE, d7
	beq.w exitScope
	cmpi.w #scopes.KEY_ENDMODULE, d7
	beq.w exitScope
	cmpi.w #scopes.KEY_END, d7
	bne.w done
	tst.w Frame.OccurrenceScope(a5)
	beq.w done
exitScope
	moveq #occurrences.SCOPE_EXIT, d5
	moveq #0, d1
	bra.w scopeEvent
blockScope
	tst.w Frame.OccurrenceCount(a5)
	bne.w namedScope
	moveq #occurrences.ANONYMOUS_SCOPE, d5
	moveq #0, d1
	bra.w scopeEvent
structScope
	clr.w Frame.StructNameBytes(a5)
namedScope
	tst.w Frame.OccurrenceNamedHead(a5)
	bmi.w operandScope
	tst.w Frame.OccurrenceCount(a5)
	beq.w testOperand
	movea.l Frame.Occurrences+Projection.Source(a5), a1
	moveq #0, d1
	move.w Frame.Occurrences+Projection.Length(a5), d1
	bra.w namedReady
testOperand
	; The selected statement head follows a possible column or explicit label.
	; A struct opener's label is consumed, while a namespace label is retained.
	moveq #0, d0
	tst.w Frame.OccurrenceNamedHead(a5)
	beq.w operandScope
	moveq #0, d1
	bsr.w occurrenceSpelling
	bra.w testSpelling
operandScope
	bsr.w activeTemplateSource
	bls.w sourceOperand
	tst.l templates.State.DisplayNameBytes(a0)
	beq.w sourceOperand
	move.l templates.State.DisplayNameToken(a0), d0
	move.l d0, d1
	bra.w operandSpelling
sourceOperand
	moveq #0, d0
	move.w LINE_FRAME+writer.Frame.HeadToken(a6), d0
	addq.l #2, d0  ; dot and directive name
	move.l LINE_FRAME+writer.Frame.Count(a6), d1
	subq.l #1, d1  ; end of the sole validated scope-name operand
operandSpelling
	bsr.w occurrenceSpelling
testSpelling
	bne.w done
namedReady
	cmpi.w #scopes.KEY_STRUCT, d7
	bne.w namedEvent
	move.w d1, Frame.StructNameBytes(a5)
	move.w d6, Frame.StructVisibility(a5)
	lea Frame.StructName(a5), a0
	move.l d1, d2
	subq.w #1, d2
structCopy
	move.b (a1)+, (a0)+
	dbra d2, structCopy
	lea Frame.StructName(a5), a1
namedEvent
	moveq #occurrences.NAMED_SCOPE, d5
scopeEvent
	; A consumed or rejected lexical transition has no observed boundary.
	move.w Frame.OccurrenceScope(a5), d0
	cmp.w SCOPE_STATE+layout.State.Current(a6), d0
	beq.w done
	moveq #0, d3
	cmpi.w #scopes.KEY_NAMESPACE, d7
	beq.w lexicalScope
	cmpi.w #scopes.KEY_ENDNAMESPACE, d7
	bne.w scopeFlagsReady
lexicalScope
	moveq #occurrences.OCCURRENCE_LEXICAL_SCOPE, d3
scopeFlagsReady
	moveq #0, d4
	bsr.w addOccurrence
	bra.w done
closeStruct
	moveq #0, d1
	move.w Frame.StructNameBytes(a5), d1
	beq.w done
	moveq #occurrences.SCOPE_EXIT, d5
	move.l d1, d2
	moveq #0, d1
	moveq #occurrences.OCCURRENCE_BEFORE, d3
	moveq #0, d4
	bsr.w addOccurrence
	move.l d2, d1
	moveq #occurrences.DECLARATION, d5
	moveq #0, d3
	move.w 5(a4), d4
	move.w Frame.StructVisibility(a5), d6
	lea Frame.StructName(a5), a1
	bsr.w addOccurrence
	clr.w Frame.StructNameBytes(a5)
done
	movem.l (sp)+, d0-d7/a0-a4
disabled
	rts
	.bend  ; publishOccurrence

; D0/D1=inclusive physical TKVM ordinals. D0/CCR=status,A1=borrowed source
; bytes,D1=length. The original source view can start inside the physical line.
occurrenceSpelling	.block
	movem.l d2-d4/a0/a2, -(sp)
	bsr.w activeTemplateSource
	bls.w source
	cmp.l templates.State.DisplayNameToken(a0), d0
	bne.w source
	move.l templates.State.DisplayNameBytes(a0), d2
	beq.w source
	move.l d2, d1
	movea.l templates.State.DisplayName(a0), a1
	moveq #0, d0
	bra.w bounded
source
	move.l LINE_FRAME+writer.Frame.Count(a6), d2
	cmp.l d0, d1
	blo.w bad
	cmp.l d2, d1
	bhs.w bad
	lea TOKENS(a6), a2
	mulu.w #writer.TOKEN_BYTES, d0
	mulu.w #writer.TOKEN_BYTES, d1
	move.l writer.Token.Start(a2, d0.l), d3
	move.l writer.Token.End(a2, d1.l), d4
	bsr.w rawSourceView
	bne.w bad
	move.l d3, d0
	move.l d2, d3
	move.l d1, d2
	move.l d4, d1
	jsr syntaxView.rawSpan
	bne.w bad
bounded
	cmpi.l #OCCURRENCE_NAME_BYTES, d1
	bhi.w bad
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d4/a0/a2
	tst.l d0
	rts
	.bend  ; occurrenceSpelling

; A1/D1=borrowed spelling and length,D3=timing,D4=ID,D5=role,D6=visibility.
; Copy the exact source span while its page and lexical view are valid.
addOccurrence	.block
	movem.l d0-d1/a0-a2, -(sp)
	moveq #0, d0
	move.w Frame.OccurrenceCount(a5), d0
	mulu.w #PROJECTION_BYTES, d0
	lea Frame.Occurrences(a5), a0
	adda.l d0, a0
	moveq #0, d0
	move.w Frame.OccurrenceCount(a5), d0
	mulu.w #OCCURRENCE_NAME_BYTES, d0
	lea Frame.OccurrenceNames(a5), a2
	adda.l d0, a2
	move.l a2, Projection.Source(a0)
	move.w d4, Projection.Id(a0)
	move.w d1, Projection.Length(a0)
	move.b d5, Projection.Role(a0)
	move.b d6, Projection.Visibility(a0)
	move.w d3, Projection.Flags(a0)
	subq.w #1, d1
	bmi.w done
copy
	move.b (a1)+, (a2)+
	dbra d1, copy
done
	addq.w #1, Frame.OccurrenceCount(a5)
	movem.l (sp)+, d0-d1/a0-a2
	rts
	.bend  ; addOccurrence

; A5=frontend,D4=scope ID,D5=role,A1/D1=spelling. Publish an inert
; prepared source record for an implicit module transition.
derivedOccurrence	.block
	moveq #0, d3
	moveq #0, d6
	bsr.w addOccurrence
	movea.l Frame.Output(a5), a0
	move.b #writer.RECORD_HEADER_BYTES-1, writer.RecordHeader.Length(a0)
	clr.b writer.RecordHeader.Flags(a0)
	move.w #1, writer.RecordHeader.Line(a0)
	move.l #writer.RECORD_HEADER_BYTES, Frame.Used(a5)
	rts
	.bend  ; derivedOccurrence
