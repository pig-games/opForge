; Source-name facts over one borrowed original lexical view.
; @opforge-owner: opforge.assembler.prepare.name_source
	.module opforge.assembler.prepare.name_source
	.cpu 68020
	.use opforge.assembler.prepare.syntax_view as view
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.assembler.prepare.name_observations as names
	.use opforge.assembler.source.records as source
	.use opforge.vm.exvm.runtime as syntax
	.use opforge.vm.tkvm.abi as tokens
	.pub
Row	.struct
First	.long ?
Last	.long ?
Separator	.long ?
.endstruct
ROW_BYTES = Row.Separator+4
Frame	.struct
Tokens	.long ?
Count	.long ?
Lexemes	.long ?
LexemeBytes	.long ?
PackedMap	.long ?
PackedBias	.long ?
Record	.long ?
Facts	.long ?
Demand	.long ?
Captured	.long ?
Rows	.res 3*ROW_BYTES
.endstruct
FRAME_BYTES = Frame.Rows+3*ROW_BYTES
	.priv
Work	.struct
Input	.long ?
Ordinal	.long ?
View	.res view.FRAME_BYTES
Observer	.res names.FRAME_BYTES
Packed	.res source.MAX_LINE
Map	.res (view.TOKEN_LIMIT+1)*2
Tape	.res syntax.BUILD_LIMIT*syntax.SYNTAX_EVENT_BYTES
Scratch	.res names.SCRATCH_BYTES
.endstruct
WORK_BYTES = (Work.Scratch+names.SCRATCH_BYTES+3)&$fffffffc
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; operand_surface visitor ABI. Capture offsets only; no parser runs while the
; source-form adapter's facet workspace is active. Missing maps remain unknown.
; D0=ordinal,A0/A1=original operand,A2=optional descriptor,D1=separator offset,
; A3=Frame. Returns status; other registers preserved.
capture	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a3, a5
	move.l d0, d7
	cmpi.l #3, d7
	bhs.w done
	move.l Frame.Demand(a5), d0
	btst d7, d0
	beq.w done
	move.l a0, d4
	sub.l Frame.Record(a5), d4
	move.l a1, d5
	sub.l Frame.Record(a5), d5
	move.l d1, d6
	move.l d4, d0
	bsr.w originalOrdinal
	bne.w done
	move.l d1, d4
	move.l d5, d0
	bsr.w originalOrdinal
	bne.w done
	move.l d1, d5
	moveq #-1, d3
	move.l a2, d0
	beq.w rowReady
	move.l d6, d0
	bsr.w originalOrdinal
	bne.w done
	move.l d1, d3
rowReady
	move.l d7, d0
	mulu.w #ROW_BYTES, d0
	lea Frame.Rows(a5), a0
	adda.l d0, a0
	move.l d4, Row.First(a0)
	move.l d5, Row.Last(a0)
	move.l d3, Row.Separator(a0)
	move.l Frame.Captured(a5), d0
	bset d7, d0
	move.l d0, Frame.Captured(a5)
done
	moveq #0, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; capture

; A0=Frame after the source-form traversal. Only complete observations publish
; valid bits. Unavailable syntax leaves a conservative unknown fact; ordinary
; preparation remains responsible for rejecting malformed source operands.
collect	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.l #WORK_BYTES, sp
	movea.l sp, a6
	move.l a0, Work.Input(a6)
	movea.l a0, a5
	movea.l Frame.Facts(a5), a0
	clr.w (a0)
	clr.l Work.Ordinal(a6)
	lea Work.View(a6), a0
	movea.l a5, a1
	moveq #4-1, d0
copyView
	move.l (a1)+, (a0)+
	dbra d0, copyView
	lea Work.Packed(a6), a0
	move.l a0, Work.View+view.Frame.Packed(a6)
	move.l #source.MAX_LINE, Work.View+view.Frame.Capacity(a6)
	lea Work.Map(a6), a0
	move.l a0, Work.View+view.Frame.Map(a6)
	move.l #view.TOKEN_LIMIT+1, Work.View+view.Frame.MapCapacity(a6)
	clr.l Work.View+view.Frame.Source(a6)
	clr.l Work.View+view.Frame.SourceBytes(a6)
	clr.l Work.View+view.Frame.SpellingStart(a6)
	lea Work.Observer(a6), a0
	lea Work.Tape(a6), a1
	move.l a1, names.Frame.Tape(a0)
	move.l #view.lookup, names.Frame.Lookup(a0)
	lea Work.View(a6), a1
	move.l a1, names.Frame.Context(a0)
	lea Work.Scratch(a6), a1
	move.l a1, names.Frame.Scratch(a0)
	move.l #names.SCRATCH_BYTES, names.Frame.ScratchBytes(a0)
	clr.w names.Frame.Reserved(a0)
next
	move.l Work.Ordinal(a6), d7
	cmpi.l #3, d7
	bhs.w done
	move.l Frame.Captured(a5), d0
	and.l Frame.Demand(a5), d0
	btst d7, d0
	beq.w advanced
	move.l d7, d0
	mulu.w #ROW_BYTES, d0
	lea Frame.Rows(a5), a4
	adda.l d0, a4
	move.l Row.First(a4), Work.View+view.Frame.First(a6)
	move.l Row.Last(a4), Work.View+view.Frame.Last(a6)
	lea Work.View(a6), a0
	jsr view.pack
	bne.w advanced
	move.l Work.View+view.Frame.Used(a6), Work.Observer+names.Frame.SourceBytes(a6)
	lea Work.Observer(a6), a0
	jsr names.begin
	bne.w advanced
	lea Work.Packed(a6), a0
	movea.l a0, a1
	adda.l Work.View+view.Frame.Used(a6), a1
	tst.l Row.Separator(a4)
	bmi.w whole
	move.l Row.Separator(a4), d0
	cmp.l Row.First(a4), d0
	bls.w advanced
	addq.l #1, d0
	cmp.l Row.Last(a4), d0
	bhs.w advanced
	subq.l #1, d0
	sub.l Row.First(a4), d0
	add.l d0, d0
	lea Work.Map(a6), a2
	moveq #0, d1
	move.w 0(a2, d0.l), d1
	movea.l a1, a3
	movea.l a0, a1
	adda.l d1, a1
	movem.l a1/a3, -(sp)
	moveq #names.CHILD_KEEP, d1
	bsr.w child
	movem.l (sp)+, a0/a1
	bne.w advanced
	addq.l #1, a0
whole
	moveq #names.CHILD_KEEP, d1
	bsr.w child
	bne.w advanced
	lea Work.Observer(a6), a0
	jsr names.finish
	bne.w advanced
	movea.l Frame.Facts(a5), a0
	bset d7, source.NameFacts.Valid(a0)
	tst.l d1
	beq.w advanced
	bset d7, source.NameFacts.Duplicate(a0)
advanced
	addq.l #1, Work.Ordinal(a6)
	bra.w next
done
	moveq #0, d0
	adda.l #WORK_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; collect
	.priv
; A0/A1=one original operand or synthesized-call child,D1=KEEP/DISCARD.
; Existing wrapper framing owns Indirect/Tuple composition. Explicit call
; arguments remain inside EXVM, so their parentheses are ordinary grouping.
child	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l d1, d7
	cmpa.l a1, a0
	bhs.w bad
	cmpi.b #tokens.KIND_HASH, (a0)
	bne.w wrapper
	addq.l #1, a0
	moveq #names.CHILD_DISCARD, d7
	bra.w scalar
wrapper
	moveq #0, d1
	move.b (a0), d1
	cmpi.b #nested.RAW_PAREN_OPEN, d1
	beq.w unwrap
	cmpi.b #nested.RAW_BRACKET_OPEN, d1
	bne.w scalar
unwrap
	movem.l a0-a1, -(sp)
	jsr nested.unwrap
	beq.w wrapped
	movem.l (sp)+, a0-a1
	bra.w scalar
wrapped
	addq.l #8, sp
	moveq #names.CHILD_DISCARD, d7
	movea.l a0, a3
	movea.l a1, a4
	move.l a6, -(sp)
	jsr nested.rawSpan
	movea.l a6, a2
	movea.l (sp)+, a6
	bne.w bad
	cmpa.l a4, a2
	beq.w scalar
sequence
	movea.l a3, a0
	movea.l a2, a1
	moveq #names.CHILD_DISCARD, d1
	bsr.w child
	bne.w bad
	cmpa.l a4, a2
	beq.w good
	cmpi.b #tokens.KIND_COMMA, (a2)+
	bne.w bad
	movea.l a2, a3
	movea.l a3, a0
	movea.l a4, a1
	move.l a6, -(sp)
	jsr nested.rawSpan
	movea.l a6, a2
	movea.l (sp)+, a6
	bne.w bad
	bra.w sequence
scalar
	move.l a0, d6
	lea Work.Packed(a6), a2
	sub.l a2, d6
	lea Work.Tape(a6), a3
	lea Work.Scratch(a6), a4
	jsr expression.observeSyntax
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	lea Work.Tape(a6), a0
	move.l a3, d0
	sub.l a0, d0
	move.l d0, Work.Observer+names.Frame.TapeBytes(a6)
	lea Work.Observer(a6), a0
	move.l d7, d1
	move.l d6, d2
	jsr names.add
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; child

; D0=original writer offset -> D1=first physical lexical boundary.
originalOrdinal	.block
	sub.l Frame.PackedBias(a5), d0
	bcs.w bad
	movea.l Frame.PackedMap(a5), a0
	moveq #0, d1
next
	cmp.l Frame.Count(a5), d1
	bhi.w bad
	cmp.w (a0)+, d0
	beq.w good
	addq.l #1, d1
	bra.w next
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; originalOrdinal
	.endsection
	.endmodule
