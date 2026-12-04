; Normalize package state inputs before ordinary scope binding.
; @opforge-owner: opforge.assembler.prepare.state_directives
	.module opforge.assembler.prepare.state_directives
	.cpu 68020
	.use opforge.assembler.layout.state as state
	.use opforge.assembler.language.expression_text as projection
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.assembler.prepare.output_metadata as metadata
	.use opforge.assembler.source.records as source
	.use opforge.packages.format as package
	.use opforge.vm.exvm.runtime as syntax
	.use opforge.vm.prvm.abi as abi

	.priv
Work	.struct
Input	.long ?
Output	.long ?
Lookup	.long ?
Context	.long ?
Directive	.long ?
Option	.long ?
Cursor	.long ?
Remaining	.long ?
First	.long ?
Last	.long ?
Projection	.res projection.FRAME_BYTES
Text	.res projection.TEXT_LIMIT
	.endstruct
WORK_BYTES = (Work.Text+projection.TEXT_LIMIT+3)&$fffffffc

.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=borrowed Lexical, A1=disjoint raw output, A2=validated package,
; A3=contextual spelling lookup, A4=lookup context. D0=prefix bytes through
; the directive head, D1=output capacity. D0/CCR=0 normalized, 1 invalid,
; or 2 unhandled. D1=normalized bytes (zero unless normalized).
; Callback: A0/D0=exact spelling, A1=context. D0=0 found, 1 absent,
; D1=package name ID. Other registers except A0 preserved.
; Names retain package identity, while raw grouped value spans go through
; ordinary reference binding before the shared scalar compiler sees them.
normalize	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.l #WORK_BYTES, sp
	movea.l sp, a6
	move.l a0, Work.Input(a6)
	move.l a1, Work.Output(a6)
	move.l a3, Work.Lookup(a6)
	move.l a4, Work.Context(a6)
	move.l d0, d6
	cmpi.l #source.RECORD_HEADER_BYTES+1+source.NAME_TOKEN_BYTES, d6
	blo.w bad
	cmp.l metadata.Lexical.Bytes(a0), d6
	bhi.w bad
	cmpi.l #source.MAX_LINE, metadata.Lexical.Bytes(a0)
	bhi.w bad
	lea metadata.Lexical.Packed(a0), a0
	lea -1-source.NAME_TOKEN_BYTES(a0, d6.l), a0
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a0)
	bne.w bad
	cmpi.b #source.TOKEN_NAME_MAX, 1(a0)
	bhi.w bad
	tst.b 4(a0)
	bne.w bad
	move.l d1, d5
	moveq #0, d0
	move.w 2(a0), d0
	jsr state.find
	bne.w done
	moveq #0, d7
	move.w state.Directive.Shape(a0), d7
	cmpi.w #state.POSITIONAL, d7
	beq.w selected
	cmpi.w #state.KEYED, d7
	bne.w unhandled
selected
	move.l a0, Work.Directive(a6)
	cmpi.l #source.MAX_LINE, d5
	bls.w boundedOutput
	move.l #source.MAX_LINE, d5
boundedOutput
	movea.l Work.Output(a6), a5
	move.l a5, d0
	add.l d5, d0
	bcs.w bad
	movea.l d0, a4
	movea.l Work.Input(a6), a0
	movea.l metadata.Lexical.Describe(a0), a1
	move.l a1, d0
	beq.w bad
	jsr (a1)
	bne.w bad
	cmpi.l #2, d1
	blo.w bad
	cmpi.l #64, d1
	bhi.w bad
	cmpi.w #abi.PRVM_RESULT_MACRO_LINE, (a1)
	bne.w bad
	subq.l #1, d1
	cmpi.w #state.KEYED, d7
	beq.w rows
	cmpi.l #1, d1
	bne.w bad
	movea.l a2, a0
	adda.l package.Header.StatePlan(a2), a0
	movea.l Work.Directive(a6), a3
	adda.l state.Directive.Rows(a3), a0
	move.l a0, Work.Option(a6)
rows
	move.l d1, Work.Remaining(a6)
	lea abi.PRVM_RESULT_RECORD_SIZE(a1), a1
	move.l a1, Work.Cursor(a6)
	movea.l Work.Input(a6), a0
	lea metadata.Lexical.Packed(a0), a0
	move.l d6, d0
	bsr.w copy
	bne.w bad
	lea Work.Projection(a6), a0
	movea.l Work.Input(a6), a1
	move.l metadata.Lexical.Tokens(a1), projection.Frame.Tokens(a0)
	move.l metadata.Lexical.TokenCount(a1), projection.Frame.Count(a0)
	move.l metadata.Lexical.Lexemes(a1), projection.Frame.Lexemes(a0)
	move.l metadata.Lexical.LexemeBytes(a1), projection.Frame.LexemeBytes(a0)
	move.l metadata.Lexical.Source(a1), projection.Frame.Source(a0)
	move.l metadata.Lexical.SourceBytes(a1), projection.Frame.SourceBytes(a0)
	move.l metadata.Lexical.SpellingStart(a1), projection.Frame.SpellingStart(a0)
	lea Work.Text(a6), a1
	move.l a1, projection.Frame.Output(a0)
	move.l #projection.TEXT_LIMIT, projection.Frame.Capacity(a0)
argument
	movea.l Work.Cursor(a6), a1
	cmpi.w #abi.PRVM_RESULT_MACRO_ARGUMENT, (a1)
	bne.w bad
	lea Work.Projection(a6), a0
	move.l 4(a1), d0
	move.l 8(a1), d1
	move.l d0, Work.First(a6)
	move.l d1, Work.Last(a6)
	move.l d0, projection.Frame.First(a0)
	move.l d1, projection.Frame.Last(a0)
	jsr projection.project
	bne.w bad
	move.l Work.Projection+projection.Frame.Kind(a6), d0
	cmpi.w #state.KEYED, d7
	beq.w keyed
	cmpi.l #projection.OPTION, d0
	beq.w scalar  ; a positional root equality remains a scalar expression
	bra.w value
keyed
	cmpi.l #projection.OPTION, d0
	bne.w bad
	lea Work.Text(a6), a0
	adda.l Work.Projection+projection.Frame.KeyOffset(a6), a0
	move.l Work.Projection+projection.Frame.KeyBytes(a6), d0
	bsr.w lookup
	bne.w bad
	movea.l Work.Directive(a6), a0
	jsr state.findOption
	bne.w bad
	move.l a0, Work.Option(a6)
	move.l d2, d1
	bsr.w putName
	bne.w bad
	moveq #abi.PRVM_TOKEN_KIND_OP_EQ, d0
	bsr.w putByte
	bne.w bad
	move.l Work.Projection+projection.Frame.ValueFirst(a6), Work.First(a6)
	move.l Work.Projection+projection.Frame.ValueLast(a6), Work.Last(a6)
value
	move.l Work.Projection+projection.Frame.ValueLeaf(a6), d0
	cmpi.l #syntax.SYNTAX_IDENTIFIER, d0
	blo.w scalar
	cmpi.l #syntax.SYNTAX_STRING, d0
	bhi.w scalar
	lea Work.Text(a6), a0
	adda.l Work.Projection+projection.Frame.ValueOffset(a6), a0
	move.l Work.Projection+projection.Frame.ValueBytes(a6), d0
	bsr.w lookup
	bne.w scalarAtom
	movea.l Work.Option(a6), a0
	jsr state.hasNamedRule
	bne.w scalarAtom
	bsr.w putName
	bne.w bad
	bra.w next
scalarAtom
	movea.l Work.Option(a6), a0
	tst.w state.Option.ScalarAtoms(a0)
	beq.w bad
scalar
	movea.l Work.Input(a6), a0
	move.l Work.First(a6), d0
	move.l Work.Last(a6), d1
	jsr metadata.operandView
	bne.w bad
	move.l a1, d2
	sub.l a0, d2
	moveq #nested.RAW_PAREN_OPEN, d0
	bsr.w putByte
	bne.w bad
	move.l d2, d0
	bsr.w copy
	bne.w bad
	moveq #nested.RAW_PAREN_CLOSE, d0
	bsr.w putByte
	bne.w bad
next
	subq.l #1, Work.Remaining(a6)
	beq.w complete
	addi.l #abi.PRVM_RESULT_RECORD_SIZE, Work.Cursor(a6)
	moveq #abi.PRVM_TOKEN_KIND_COMMA, d0
	bsr.w putByte
	bne.w bad
	bra.w argument
complete
	movea.l Work.Output(a6), a0
	move.l a5, d1
	sub.l a0, d1
	move.l d1, d0
	subq.l #1, d0
	move.b d0, source.RecordHeader.Length(a0)
	moveq #0, d0
	bra.w restore
unhandled
	moveq #2, d0
	bra.w done
bad
	moveq #1, d0
done
	moveq #0, d1
restore
	adda.l #WORK_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; normalize

	.priv
; A0/D0=spelling, Work provides callback/context. D0/status,D1=name ID.
lookup	.block
	movea.l Work.Context(a6), a1
	movea.l Work.Lookup(a6), a3
	move.l a3, d1
	beq.w missing
	jsr (a3)
	tst.l d0
	rts
missing
	moveq #1, d0
	rts
	.bend  ; lookup

; A4=end,A5=cursor,D1=name ID. Advance only across a complete name.
putName	.block
	move.l a4, d0
	sub.l a5, d0
	cmpi.l #source.NAME_TOKEN_BYTES, d0
	blo.w bad
	clr.b (a5)+
	move.w d1, (a5)+
	clr.b (a5)+
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; putName

; A4=end,A5=cursor,D0.B=token. D0/status.
putByte	.block
	cmpa.l a4, a5
	bhs.w bad
	move.b d0, (a5)+
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; putByte

; A0=bounded source,D0=nonzero byte count,A4=end,A5=destination.
copy	.block
	move.l a4, d3
	sub.l a5, d3
	cmp.l d0, d3
	blo.w bad
loop
	move.b (a0)+, (a5)+
	subq.l #1, d0
	bne.w loop
	rts
bad
	moveq #1, d0
	rts
	.bend  ; copy

	.endsection
	.endmodule
