; Parse the selected hook's raw token groups and hand owned arguments to the
; template owner. The ordinary output draft still owns all section selection.

PrepareWord .byte "prepare", 0
NameKey .byte "name"
SectionKey .byte "output_section"
SectionPrefix .byte "__opforge_prepare_"
SECTION_PREFIX_BYTES = 18
SECTION_NAME_BYTES = SECTION_PREFIX_BYTES+4
PREPARE_ARGUMENT_LIMIT = 11
PrepareWork .struct
Target .res source.NAME_TOKEN_BYTES
Remaining .long ?
Cursor .long ?
ArgCount .long ?
PackedNext .long ?
TextNext .long ?
Section .res SECTION_NAME_BYTES
Normalized .res 256
Rows .res PREPARE_ARGUMENT_LIMIT*named.ARGUMENT_BYTES
Packed .res 2*source.MAX_LINE
Text .res tokenizer.SOURCE_BUFFER_CAPACITY+2*source.MAX_LINE
.endstruct
PREPARE_BYTES = (PrepareWork.Text+tokenizer.SOURCE_BUFFER_CAPACITY+2*source.MAX_LINE+3)&$fffffffc

; A5=draft,A6=output work. D0 is zero for ordinary operands, positive for a
; selected prepare option, or negative for a duplicate. Preserve caller state.
prepareOption .block
	movem.l d1-d3/a0-a4, -(sp)
	movea.l Work.Cursor(a6), a4
	move.l 4(a4), d0
	move.l 8(a4), d1
	sub.l d0, d1
	cmpi.l #2, d1
	blo.w ordinary
	mulu.w #source.TOKEN_BYTES, d0
	movea.l Work.Input(a6), a3
	movea.l Lexical.Tokens(a3), a2
	adda.l d0, a2
	cmpi.w #tokens.KIND_IDENTIFIER, source.Token.Kind(a2)
	bne.w ordinary
	cmpi.w #tokens.KIND_OP_EQ, source.TOKEN_BYTES+source.Token.Kind(a2)
	bne.w ordinary
	cmpi.l #7, source.Token.Length(a2)
	bne.w ordinary
	bsr.w libraryLexeme
	bne.w bad
	lea PrepareWord(pc), a1
	bsr.w wordEquals
	bne.w ordinary
	tst.l Work.PrepareArgument(a6)
	bne.w bad
	move.l a4, Work.PrepareArgument(a6)
	clr.l Work.InSections(a6)
	moveq #1, d0
	bra.w done
ordinary
	moveq #0, d0
	bra.w done
bad
	moveq #-1, d0
done
	movem.l (sp)+, d1-d3/a0-a4
	tst.l d0
	rts
	.bend  ; prepareOption

; A5=draft,A6=output work. Parse the retained argument after ordinary
; options are validated. Publish no template frame until all bounds hold.
runPrepare .block
	movem.l d1-d7/a0-a4, -(sp)
	suba.l #PREPARE_BYTES, sp
	movea.l sp, a4
	movea.l Work.Input(a6), a3
	tst.l Lexical.RunPrepare(a3)
	beq.w bad
	tst.l Lexical.BindPrepareName(a3)
	beq.w bad
	clr.l PrepareWork.ArgCount(a4)
	lea PrepareWork.Packed(a4), a0
	move.l a0, PrepareWork.PackedNext(a4)
	lea PrepareWork.Text(a4), a0
	move.l a0, PrepareWork.TextNext(a4)
	movea.l Work.PrepareArgument(a6), a2
	move.l 4(a2), d0
	addq.l #2, d0 ; skip prepare and =
	move.l 8(a2), d1
	movea.l a3, a0
	bsr.w operandView
	bne.w bad
	movea.l a0, a2
	move.l a1, PrepareWork.Remaining(a4)
nextName
	cmpa.l a1, a2
	bhs.w bad
	cmpi.b #source.TOKEN_NAME_MAX, (a2)
	bhi.w bad
	adda.w #source.NAME_TOKEN_BYTES, a2
	cmpa.l a1, a2
	bhs.w bad
	cmpi.b #tokens.KIND_DOT, (a2)
	bne.w nameEnd
	addq.l #1, a2
	bra.w nextName
nameEnd
	cmpi.b #tokens.KIND_OPEN_PAREN, (a2)
	bne.w bad
	movea.l a2, a1
	bsr.w prepareSpelling
	bne.w bad
	movea.l a1, a0
	move.l d1, d0
	bsr.w bindPrepareSpelling
	bne.w bad
	clr.b PrepareWork.Target+source.NameToken.Kind(a4)
	move.w d1, PrepareWork.Target+source.NameToken.Id(a4)
	move.b d2, PrepareWork.Target+source.NameToken.Qualifier(a4)
	movea.l a2, a0
	movea.l PrepareWork.Remaining(a4), a1
	jsr nested.rawGroupBytes
	bne.w bad
	adda.l d1, a0
	cmpa.l a1, a0
	bne.w bad
	subq.l #1, a1
	move.l a1, PrepareWork.Remaining(a4)
	addq.l #1, a2
	cmpa.l a1, a2
	beq.w implicit
nextValue
	cmpi.l #PREPARE_ARGUMENT_LIMIT-2, PrepareWork.ArgCount(a4)
	bhs.w bad
	move.l a1, d0
	sub.l a2, d0
	cmpi.l #source.NAME_TOKEN_BYTES+2, d0
	blo.w bad
	cmpi.b #source.TOKEN_NAME_MAX, (a2)
	bhi.w bad
	cmpi.b #tokens.KIND_OP_EQ, source.NAME_TOKEN_BYTES(a2)
	bne.w bad
	moveq #0, d7
	move.w source.NameToken.Id(a2), d7
	lea source.NAME_TOKEN_BYTES+1(a2), a0
	move.l a6, -(sp)
	jsr nested.rawSpan
	movea.l a6, a2
	movea.l (sp)+, a6
	bne.w bad
	move.l a2, PrepareWork.Cursor(a4)
	movea.l a2, a1
	cmpi.b #tokens.KIND_OPEN_BRACE, (a0)
	bne.w argument
	jsr nested.rawGroupBytes
	bne.w bad
	move.l a1, d0
	sub.l a0, d0
	cmp.l d0, d1
	bne.w bad
	addq.l #1, a0
	subq.l #1, a1
argument
	moveq #0, d6
	bsr.w appendSpelledArgument
	bne.w bad
	movea.l PrepareWork.Cursor(a4), a2
	movea.l PrepareWork.Remaining(a4), a1
	cmpa.l a1, a2
	beq.w implicit
	cmpi.b #tokens.KIND_COMMA, (a2)+
	bne.w bad
	bra.w nextValue

implicit
	bsr.w appendNameArgument
	bne.w bad
	bsr.w appendSectionArgument
	bne.w bad

	; The section binder works against the disjoint section snapshot. Move
	; the generated slot to the front, preserving the declared order.
	lea PrepareWork.Section(a4), a0
	move.l a0, Work.Value(a6)
	move.l #SECTION_NAME_BYTES, Work.ValueBytes(a6)
	bsr.w sectionNames
	bne.w bad
	lea Draft.Sections(a5), a0
	moveq #0, d0
	move.w Draft.SectionCount(a5), d0
	subq.w #1, d0
	add.w d0, d0
	adda.w d0, a0
	move.w (a0), d2
shiftSections
	tst.w d0
	beq.w insertSection
	move.w -2(a0), (a0)
	subq.l #2, a0
	subq.w #2, d0
	bra.w shiftSections
insertSection
	move.w d2, (a0)
	lea Lexical.Packed(a3), a0
	moveq #0, d1
	move.w source.RecordHeader.Line(a0), d1
	movea.l a3, a0
	movea.l Work.Scope(a6), a1
	lea PrepareWork.Target(a4), a2
	movea.l Lexical.RunPrepare(a3), a3
	move.l PrepareWork.ArgCount(a4), d0
	move.l a3, -(sp)
	lea PrepareWork.Rows(a4), a3
	movea.l (sp)+, a4
	jsr (a4)
	bra.w done
bad
	moveq #1, d0
done
	adda.l #PREPARE_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; runPrepare

; A0/A1=exact packed token bounds in Lexical.Packed,A3=Lexical.
; Return A1/D1=exact source spelling from the original lexical rows.
prepareSpelling .block
	movem.l d2-d7/a0/a2, -(sp)
	lea Lexical.Packed(a3), a2
	move.l a0, d6
	sub.l a2, d6
	sub.l Lexical.PackedBias(a3), d6
	move.l a1, d7
	sub.l a2, d7
	sub.l Lexical.PackedBias(a3), d7
	cmp.l d6, d7
	bls.w bad
	movea.l Lexical.PackedMap(a3), a2
	movea.l Lexical.Tokens(a3), a0
	move.l Lexical.TokenCount(a3), d5
	moveq #0, d0
first
	tst.l d5
	beq.w bad
	cmp.w (a2)+, d6
	beq.w firstFound
	adda.w #source.TOKEN_BYTES, a0
	subq.l #1, d5
	bra.w first
firstFound
	move.l source.Token.Start(a0), d0
last
	cmp.w (a2)+, d7
	beq.w span
	subq.l #1, d5
	beq.w bad
	adda.w #source.TOKEN_BYTES, a0
	bra.w last
span
	move.l source.Token.End(a0), d1
	movea.l Lexical.Source(a3), a0
	move.l Lexical.SourceBytes(a3), d2
	move.l Lexical.SpellingStart(a3), d3
	jsr syntax.rawSpan
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0/a2
	tst.l d0
	rts
	.bend  ; prepareSpelling

; D7=key ID,D6=optional flag,A0/A1=packed span. Copy both views into
; disjoint stack storage before module/template resolution can use scratch.
appendSpelledArgument .block
	movem.l d1-d3/a0-a2, -(sp)
	move.l a1, d2
	sub.l a0, d2
	bsr.w prepareSpelling
	bne.w done
	move.l d1, d3
	movea.l a1, a2
	bsr.w appendPrepareArgument
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; appendSpelledArgument

; D7=key,D6=flags,A0/D2=packed bytes,A2/D3=spelling. Copy one complete row.
appendPrepareArgument .block
	movem.l d1-d5/a0-a2, -(sp)
	move.l PrepareWork.ArgCount(a4), d0
	mulu.w #named.ARGUMENT_BYTES, d0
	lea PrepareWork.Rows(a4), a1
	adda.l d0, a1
	move.w d7, named.Argument.Key(a1)
	move.w d6, named.Argument.Reserved(a1)
	move.l PrepareWork.PackedNext(a4), d4
	move.l d4, named.Argument.Packed(a1)
	add.l d2, d4
	move.l d4, named.Argument.PackedEnd(a1)
	move.l PrepareWork.TextNext(a4), d5
	move.l d5, named.Argument.Text(a1)
	add.l d3, d5
	move.l d3, named.Argument.TextBytes(a1)
	lea PrepareWork.Text(a4), a1
	cmpa.l d4, a1
	blo.w bad
	lea PREPARE_BYTES(a4), a1
	cmpa.l d5, a1
	blo.w bad
	movea.l PrepareWork.PackedNext(a4), a1
	move.l d2, d0
	bsr.w copyBytes
	move.l d4, PrepareWork.PackedNext(a4)
	movea.l a2, a0
	movea.l PrepareWork.TextNext(a4), a1
	move.l d3, d0
	bsr.w copyBytes
	move.l d5, PrepareWork.TextNext(a4)
	addq.l #1, PrepareWork.ArgCount(a4)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d5/a0-a2
	tst.l d0
	rts
	.bend  ; appendPrepareArgument

; A0/D0=raw spelling,A3=Lexical,A4=hook work,A6=output work.
; D0/status,D1=source ID,D2=qualifier. Other registers preserved.
bindPrepareSpelling .block
	movem.l a0-a2, -(sp)
	lea PrepareWork.Normalized(a4), a1
	move.l #255, d1
	jsr textNames.normalize
	bne.w done
	move.l d1, d0
	lea PrepareWork.Normalized(a4), a0
	movea.l Work.Scope(a6), a1
	movea.l Lexical.BindPrepareName(a3), a2
	jsr (a2)
done
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; bindPrepareSpelling

; Supply the decoded basename as a string token and escaped source spelling.
appendNameArgument .block
	lea NameKey(pc), a0
	moveq #4, d0
	bsr.w bindPrepareSpelling
	bne.w done
	move.l d1, d7
	moveq #0, d5
	move.w Draft.PathBytes(a5), d5
	lea Draft.Path(a5), a0
	movea.l a0, a1
	adda.l d5, a1
	movea.l a0, a2
scan
	cmpa.l a1, a0
	bhs.w basename
	move.b (a0)+, d0
	cmpi.b #'/', d0
	beq.w separator
	cmpi.b #':', d0
	bne.w scan
separator
	movea.l a0, a2
	bra.w scan
basename
	move.l a1, d5
	sub.l a2, d5
	beq.w bad
	cmpi.l #254, d5
	bhi.w bad
	suba.w #768, sp
	movea.l sp, a1
	move.b #tokens.KIND_STRING, (a1)+
	move.b d5, (a1)+
	movea.l a2, a0
	move.l d5, d0
	bsr.w copyBytes
	lea 256(sp), a2
	movea.l a2, a1
	move.b #34, (a1)+
	lea 2(sp), a0
	move.l d5, d2
quote
	move.b (a0)+, d0
	cmpi.b #34, d0
	beq.w escape
	cmpi.b #92, d0
	bne.w character
escape
	move.b #92, (a1)+
character
	move.b d0, (a1)+
	subq.l #1, d2
	bne.w quote
	move.b #34, (a1)+
	move.l a1, d3
	sub.l a2, d3
	movea.l sp, a0
	move.l d5, d2
	addq.l #2, d2
	moveq #1<<named.OPTIONAL_BIT, d6
	bsr.w appendPrepareArgument
	adda.w #768, sp
	bra.w done
bad
	moveq #1, d0
done
	tst.l d0
	rts
	.bend  ; appendNameArgument

; Supply the output-local section name as an ordinary identifier token.
appendSectionArgument .block
	lea SectionKey(pc), a0
	moveq #14, d0
	bsr.w bindPrepareSpelling
	bne.w done
	move.l d1, d7
	lea SectionPrefix(pc), a0
	lea PrepareWork.Section(a4), a1
	moveq #SECTION_PREFIX_BYTES, d0
	bsr.w copyBytes
	moveq #0, d0
	move.w Lexical.Packed+source.RecordHeader.Line(a3), d0
	moveq #3, d4
hex
	rol.w #4, d0
	moveq #15, d1
	and.b d0, d1
	cmpi.b #9, d1
	bls.w digit
	addi.b #'a'-'9'-1, d1
digit
	addi.b #'0', d1
	move.b d1, (a1)+
	dbra d4, hex
	lea PrepareWork.Section(a4), a0
	moveq #SECTION_NAME_BYTES, d0
	bsr.w bindPrepareSpelling
	bne.w done
	subq.l #4, sp
	clr.b source.NameToken.Kind(sp)
	move.w d1, source.NameToken.Id(sp)
	move.b d2, source.NameToken.Qualifier(sp)
	movea.l sp, a0
	moveq #source.NAME_TOKEN_BYTES, d2
	lea PrepareWork.Section(a4), a2
	moveq #SECTION_NAME_BYTES, d3
	moveq #1<<named.OPTIONAL_BIT, d6
	bsr.w appendPrepareArgument
	addq.l #4, sp
done
	tst.l d0
	rts
	.bend  ; appendSectionArgument
