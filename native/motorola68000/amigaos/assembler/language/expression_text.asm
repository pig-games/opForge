; Text/category projection of the existing EXVM syntax observation tape.
; @opforge-owner: opforge.assembler.language.expression_text
	.module opforge.assembler.language.expression_text
	.cpu 68020
	.use opforge.assembler.source.records as source
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.prepare.syntax_view as view
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.vm.exvm.runtime as syntax
	.use opforge.vm.tkvm.abi as tokens
	.use opforge.vm.tkvm.runtime as tokenizer
	.use opforge.vm.prvm.statement_text as utf8
	.pub
EXPRESSION = 0
TEXT = 1
OPTION_KIND = 2
OPTION = OPTION_KIND
TOKEN_LIMIT = tokenizer.TOKEN_BUFFER_CAPACITY
TEXT_LIMIT = 3*tokenizer.SOURCE_BUFFER_CAPACITY
Frame	.struct
Tokens	.long ?
Count	.long ?
Lexemes	.long ?
LexemeBytes	.long ?
First	.long ?
Last	.long ?
Output	.long ?
Capacity	.long ?
Kind	.long ?
Used	.long ?
KeyOffset	.long ?
KeyBytes	.long ?
ValueOffset	.long ?
ValueBytes	.long ?
ValueKind	.long ?
ValueFirst	.long ?
ValueLast	.long ?
Source	.long ?
SourceBytes	.long ?
SpellingStart	.long ?
ValueLeaf	.long ?  ; EXVM constructor kind for a literal atom, zero for a compound
	.endstruct
FRAME_BYTES = Frame.ValueLeaf+4
	.priv
Item	.struct
TextStart	.long ?
TextBytes	.long ?
First	.word ?
Last	.word ?
Leaf	.word ?
Kind	.word ?
	.endstruct
ITEM_BYTES = Item.Kind+2
Work	.struct
Depth	.long ?
Used	.long ?
Events	.long ?
Budget	.long ?
First	.long ?
Last	.long ?
View	.res view.FRAME_BYTES
Map	.res (TOKEN_LIMIT+1)*2
Packed	.res source.MAX_LINE
Tape	.res syntax.BUILD_LIMIT*syntax.SYNTAX_EVENT_BYTES
Stack	.res syntax.BUILD_LIMIT*ITEM_BYTES
	.endstruct
WORK_BYTES = (Work.Stack+syntax.BUILD_LIMIT*ITEM_BYTES+3)&$fffffffc
OP_SUBTRACT = 2
OP_EQUAL = 13
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=Frame over borrowed lexical rows. Output is bounded text scratch, disjoint
; from inputs. D0/status, other registers preserved. No syntax/binding decisions
; are made here: dummy IDs feed the ordinary EXVM parser; constructor events
; alone determine expression shape. All published fields are valid on success.
project	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.l #WORK_BYTES, sp
	movea.l sp, a6
	movea.l a0, a5
	clr.l Work.Depth(a6)
	clr.l Work.Used(a6)
	move.l #65536, Work.Budget(a6)
	move.l Frame.Count(a5), d0
	cmpi.l #TOKEN_LIMIT, d0
	bhi.w bad
	move.l Frame.First(a5), d1
	move.l Frame.Last(a5), d2
	cmp.l d0, d2
	bhi.w bad
	cmp.l d2, d1
	bhs.w bad
	move.l d1, Work.First(a6)
	move.l d2, Work.Last(a6)
	lea Work.View(a6), a2
	movea.l a5, a0
	movea.l a2, a1
	moveq #6-1, d0
copyView
	move.l (a0)+, (a1)+
	dbra d0, copyView
	lea Work.Packed(a6), a0
	move.l a0, view.Frame.Packed(a2)
	move.l #source.MAX_LINE, view.Frame.Capacity(a2)
	lea Work.Map(a6), a0
	move.l a0, view.Frame.Map(a2)
	move.l #TOKEN_LIMIT+1, view.Frame.MapCapacity(a2)
	move.l Frame.Source(a5), view.Frame.Source(a2)
	move.l Frame.SourceBytes(a5), view.Frame.SourceBytes(a2)
	move.l Frame.SpellingStart(a5), view.Frame.SpellingStart(a2)
	movea.l a2, a0
	jsr view.pack
	bne.w bad
	lea Work.Packed(a6), a0
	movea.l a0, a1
	adda.l Work.View+view.Frame.Used(a6), a1
	lea Work.Tape(a6), a3
	lea Work.Stack(a6), a4
	jsr expression.observeSyntax
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	lea Work.Tape(a6), a0
	move.l a3, d0
	sub.l a0, d0
	beq.w bad
	move.l d0, Work.Events(a6)
	movea.l a0, a4
observe
	move.l Work.Events(a6), d0
	cmpi.l #syntax.SYNTAX_EVENT_BYTES, d0
	blo.w bad
	moveq #0, d4
	move.b syntax.SyntaxEvent.Kind(a4), d4
	cmpi.l #syntax.SYNTAX_STRING, d4
	bls.w leaf
	; A root equality is projected as a key/value pair, not a text expression.
	cmpi.l #syntax.SYNTAX_EVENT_BYTES, d0
	bne.w reduce
	cmpi.b #syntax.SYNTAX_BINARY, d4
	bne.w reduce
	cmpi.b #OP_EQUAL, syntax.SyntaxEvent.Detail(a4)
	beq.w option
reduce
	moveq #0, d3
	move.w syntax.SyntaxEvent.Arity(a4), d3
	cmp.l Work.Depth(a6), d3
	bhi.w bad
	move.l Work.Depth(a6), d2
	sub.l d3, d2
	cmpi.l #syntax.BUILD_LIMIT, d2
	bhs.w bad
	bsr.w getItem
	movea.l a0, a2
	tst.l d3
	bne.w children
	move.l Work.Used(a6), Item.TextStart(a2)
children
	move.l Item.TextStart(a2), d5
	moveq #0, d6
	cmpi.b #syntax.SYNTAX_BINARY, d4
	bne.w expressionNode
	cmpi.b #OP_SUBTRACT, syntax.SyntaxEvent.Detail(a4)
	bne.w expressionNode
	cmpi.w #2, d3
	bne.w bad
	cmpi.w #TEXT, Item.Kind(a2)
	bne.w expressionNode
	cmpi.w #TEXT, Item.Kind+ITEM_BYTES(a2)
	bne.w expressionNode
	move.l Item.TextBytes(a2), d6
	add.l d5, d6
	move.l Work.Used(a6), d0
	cmp.l Frame.Capacity(a5), d0
	bhs.w bad
	movea.l Frame.Output(a5), a0
	movea.l a0, a1
	adda.l d0, a1
	addq.l #1, a1
	adda.l d6, a0
	movea.l a0, a3
	addq.l #1, a3
shift
	cmpa.l a3, a1
	bls.w shifted
	move.b -2(a1), -(a1)
	bra.w shift
shifted
	move.b #'-', (a0)
	addq.l #1, Work.Used(a6)
	move.l Item.TextBytes(a2), d6
	add.l Item.TextBytes+ITEM_BYTES(a2), d6
	addq.l #1, d6
	move.w #TEXT, Item.Kind(a2)
	bra.w node
expressionNode
	move.l d5, Work.Used(a6)
	clr.w Item.Kind(a2)
	moveq #0, d6
node
	move.l d6, Item.TextBytes(a2)
	clr.w Item.Leaf(a2)
	moveq #0, d0
	move.w syntax.SyntaxEvent.Start(a4), d0
	bsr.w ordinal
	bne.w bad
	move.w d1, Item.First(a2)
	moveq #0, d0
	move.w syntax.SyntaxEvent.End(a4), d0
	bsr.w ordinal
	bne.w bad
	move.w d1, Item.Last(a2)
	addq.l #1, d2
	move.l d2, Work.Depth(a6)
	bra.w nextEvent
leaf
	tst.w syntax.SyntaxEvent.Arity(a4)
	bne.w bad
	move.l Work.Depth(a6), d2
	cmpi.l #syntax.BUILD_LIMIT, d2
	bhs.w bad
	bsr.w getItem
	movea.l a0, a2
	move.l Work.Used(a6), Item.TextStart(a2)
	move.w d4, Item.Leaf(a2)
	move.w #TEXT, Item.Kind(a2)
	moveq #0, d0
	move.w syntax.SyntaxEvent.Start(a4), d0
	bsr.w ordinal
	bne.w bad
	move.w d1, Item.First(a2)
	move.l d1, d0
	bsr.w token
	cmpi.w #syntax.SYNTAX_REGISTER, d4
	bhi.w normalizedLeaf
	tst.l Frame.Source(a5)
	beq.w normalizedLeaf
	moveq #0, d0
	move.w syntax.SyntaxEvent.Start(a4), d0
	moveq #0, d1
	move.w syntax.SyntaxEvent.End(a4), d1
	lea Work.View(a6), a0
	jsr view.lookupRaw
	bra.w leafReady
normalizedLeaf
	bsr.w lexeme
leafReady
	tst.l d0
	bne.w bad
	move.l Work.Used(a6), d0
	movea.l Frame.Output(a5), a0
	adda.l d0, a0
	move.l Frame.Capacity(a5), d6
	sub.l d0, d6
	bcs.w bad
	cmpi.w #syntax.SYNTAX_STRING, d4
	bne.w copyText
	move.l d1, d0
	movea.l a1, a3
	movea.l a0, a1
	movea.l a3, a0
	move.l d6, d1
	lea Work.Budget(a6), a2
	jsr utf8.lossy
	bne.w bad
	move.l d1, d6
	move.l Work.Depth(a6), d2
	bsr.w getItem
	movea.l a0, a2
	bra.w textCopied
copyText
	cmp.l d6, d1
	bhi.w bad
	move.l d1, d6
copyByte
	tst.l d1
	beq.w textCopied
	move.b (a1)+, (a0)+
	subq.l #1, d1
	bra.w copyByte
textCopied
	move.l d6, Item.TextBytes(a2)
	add.l d6, Work.Used(a6)
	moveq #0, d0
	move.w syntax.SyntaxEvent.End(a4), d0
	bsr.w ordinal
	bne.w bad
	move.w d1, Item.Last(a2)
	addq.l #1, Work.Depth(a6)
nextEvent
	adda.w #syntax.SYNTAX_EVENT_BYTES, a4
	subi.l #syntax.SYNTAX_EVENT_BYTES, Work.Events(a6)
	bne.w observe
	cmpi.l #1, Work.Depth(a6)
	bne.w bad
	moveq #0, d2
	bsr.w getItem
	moveq #0, d0
	move.w Item.Kind(a0), d0
	move.l d0, Frame.Kind(a5)
	move.l Item.TextStart(a0), Frame.ValueOffset(a5)
	move.l Item.TextBytes(a0), Frame.ValueBytes(a5)
	move.w Item.Leaf(a0), d0
	move.l d0, Frame.ValueLeaf(a5)
	bra.w published
option
	cmpi.l #2, Work.Depth(a6)
	bne.w bad
	moveq #0, d2
	bsr.w getItem
	cmpi.w #syntax.SYNTAX_IDENTIFIER, Item.Leaf(a0)
	beq.w key
	cmpi.w #syntax.SYNTAX_REGISTER, Item.Leaf(a0)
	bne.w reduce
key
	move.l Item.TextStart(a0), Frame.KeyOffset(a5)
	move.l Item.TextBytes(a0), Frame.KeyBytes(a5)
	adda.w #ITEM_BYTES, a0
	moveq #0, d0
	move.w Item.Kind(a0), d0
	move.l d0, Frame.ValueKind(a5)
	move.l Item.TextStart(a0), Frame.ValueOffset(a5)
	move.l Item.TextBytes(a0), Frame.ValueBytes(a5)
	move.w Item.Leaf(a0), d0
	move.l d0, Frame.ValueLeaf(a5)
	moveq #0, d0
	move.w Item.First(a0), d0
	move.l d0, Frame.ValueFirst(a5)
	moveq #0, d0
	move.w Item.Last(a0), d0
	move.l d0, Frame.ValueLast(a5)
	bsr.w valueBounds
	bne.w bad
	move.l #OPTION_KIND, Frame.Kind(a5)
published
	move.l Work.Used(a6), Frame.Used(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.l #WORK_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; project
	.priv
; D0=absolute lexical ordinal -> A0=borrowed row; D0 unchanged.
token	.block
	move.l d0, d1
	mulu.w #source.TOKEN_BYTES, d1
	movea.l Frame.Tokens(a5), a0
	adda.l d1, a0
	rts
	.bend  ; token
; A0=lexical row -> A1=declared lexeme,D1=bytes. Numeric value tail ignored.
lexeme	.block
	move.l source.Token.Offset(a0), d0
	move.l source.Token.Length(a0), d1
	move.l Frame.LexemeBytes(a5), d5
	sub.l d0, d5
	bcs.w bad
	cmp.l d5, d1
	bhi.w bad
	movea.l Frame.Lexemes(a5), a1
	adda.l d0, a1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; lexeme
; AST spans intentionally omit grouping. After root equality and leaf-key proof,
; recover its complete RHS using the existing raw wrapper/token framing only.
; No expression grammar or category decision is repeated here.
valueBounds	.block
	movem.l d1-d7/a0-a4, -(sp)
	lea Work.Packed(a6), a0
	move.l Work.Last(a6), d0
	sub.l Work.First(a6), d0
	add.l d0, d0
	lea Work.Map(a6), a1
	moveq #0, d1
	move.w 0(a1, d0.l), d1
	movea.l a0, a1
	adda.l d1, a1
unwrap
	cmpi.b #nested.RAW_PAREN_OPEN, (a0)
	bne.w optionBody
	movem.l a0-a1, -(sp)
	moveq #nested.RAW_PAREN_OPEN, d1
	jsr nested.unwrap
	bne.w retained
	addq.l #8, sp
	bra.w unwrap
retained
	movem.l (sp)+, a0-a1
optionBody
	movea.l a1, a4
	move.l Frame.ValueFirst(a5), d0
	sub.l Work.First(a6), d0
	add.l d0, d0
	lea Work.Map(a6), a0
	moveq #0, d1
	move.w 0(a0, d0.l), d1
	lea Work.Packed(a6), a3
	adda.l d1, a3
	moveq #0, d2
	bsr.w getItem
	moveq #0, d0
	move.w Item.Last(a0), d0
	sub.l Work.First(a6), d0
	add.l d0, d0
	lea Work.Map(a6), a0
	moveq #0, d1
	move.w 0(a0, d0.l), d1
	lea Work.Packed(a6), a0
	adda.l d1, a0
keyEnd
	cmpa.l a3, a0
	bhs.w bad
	cmpi.b #nested.RAW_PAREN_CLOSE, (a0)
	bne.w equality
	addq.l #1, a0
	bra.w keyEnd
equality
	cmpi.b #34, (a0)+  ; root equality was already proven by EXVM
	bne.w bad
	cmpa.l a4, a0
	bhs.w bad
	move.l a0, d0
	lea Work.Packed(a6), a0
	sub.l a0, d0
	bsr.w ordinal
	bne.w bad
	move.l d1, Frame.ValueFirst(a5)
	move.l a4, d0
	lea Work.Packed(a6), a0
	sub.l a0, d0
	bsr.w ordinal
	bne.w bad
	move.l d1, Frame.ValueLast(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; valueBounds

; D2=abstract stack index -> A0=item, others preserved.
getItem	.block
	move.l d2, d0
	lsl.l #4, d0
	lea Work.Stack(a6), a0
	adda.l d0, a0
	rts
	.bend  ; getItem
; D0=packed projection boundary -> D1=original lexical ordinal.
ordinal	.block
	move.l Work.Last(a6), d3
	sub.l Work.First(a6), d3
	moveq #0, d1
	lea Work.Map(a6), a0
find
	cmp.w (a0)+, d0
	beq.w found
	addq.l #1, d1
	cmp.l d3, d1
	bls.w find
	moveq #1, d0
	rts
found
	add.l Work.First(a6), d1
	moveq #0, d0
	rts
	.bend  ; ordinal
	.endsection
	.endmodule
