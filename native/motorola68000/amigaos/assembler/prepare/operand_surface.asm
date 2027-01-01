; Atomic operand-source normalization from package-owned PRVM descriptors.
; @opforge-owner: opforge.assembler.prepare.operand_surface
	.module opforge.assembler.prepare.operand_surface
	.cpu 68020
	.use opforge.packages.format as package
	.use opforge.assembler.source.records as source
	.use opforge.assembler.prepare.operand_binding as binding
	.use opforge.assembler.prepare.nested_operands as nested
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.operand_surface as service
	.pub
Descriptor	.struct
Kind	.word ?
Flags	.word ?
TokenStart	.long ?
TokenEnd	.long ?
SourceStart	.long ?
SourceEnd	.long ?
Callee	.long ?
Separator	.long ?
Direction	.long ?
	.endstruct
DESCRIPTOR_BYTES = Descriptor.Direction+4
	.priv
Work	.struct
Record	.long ?
Package	.long ?
Capacity	.long ?
Visitor	.long ?
VisitorContext	.long ?
Bytes	.long ?
End	.long ?
Cursor	.long ?
OperandEnd	.long ?
Count	.long ?
Ordinal	.long ?
Growth	.long ?
Mnemonic	.word ?
Qualifier	.byte ?
Padding	.byte ?
Request	.res abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE
Results	.res 3*abi.PRVM_RESULT_RECORD_SIZE
; Original separator byte offsets, retained while facet scratch is reused.
Separators	.res 3*4
Facets	.res abi.PRVM_OPERAND_SURFACE_MAX_TOKENS*abi.PRVM_TOKEN_RECORD_SIZE
Staged	.res source.MAX_LINE
	.endstruct
WORK_BYTES = Work.Staged+source.MAX_LINE
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=mutable packed record,A1=validated package,D0=caller capacity bytes.
; D0/CCR=0 success,2 malformed/overflow. Other registers preserved.
; Source bytes and provenance are copied unchanged; only complete call envelopes
; returned by PRVM are staged. No source write occurs until aggregate preflight.
line	.block
	movem.l a2-a3, -(sp)
	suba.l a2, a2
	suba.l a3, a3
	bsr.w lineWithVisitor
	movem.l (sp)+, a2-a3
	tst.l d0
	rts
	.bend  ; line

; Same normalization, with A2=optional visitor,A3=borrowed context. The visitor
; receives D0=ordinal,A0/A1=original operand,A2=optional Descriptor,
; D1=original packed separator offset or -1,A3=context. It returns D0=status,
; preserving other registers. Views expire at callback return; no record write
; occurs until every visit and aggregate capacity check succeeds.
lineWithVisitor	.block
	; The package has already validated the complete immutable plan. Empty
	; metadata needs no operand scratch or record traversal on unaffected targets.
	move.l a1, -(sp)
	adda.l package.Header.OperandSourcePlan(a1), a1
	tst.w service.Plan.Count(a1)
	movea.l (sp)+, a1
	bne.w active
	cmpa.w #0, a2
	bne.w active
	moveq #0, d0
	rts
active
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #WORK_BYTES, sp
	movea.l sp, a5
	move.l a0, Work.Record(a5)
	move.l a1, Work.Package(a5)
	move.l d0, Work.Capacity(a5)
	move.l a2, Work.Visitor(a5)
	move.l a3, Work.VisitorContext(a5)
	moveq #0, d0
	move.b (a0), d0
	addq.l #1, d0
	move.l d0, Work.Bytes(a5)
	cmpi.l #4, d0
	blo.w invalid
	cmp.l Work.Capacity(a5), d0
	bhi.w invalid
	movea.l a0, a1
	adda.l d0, a1
	move.l a1, Work.End(a5)
	jsr binding.instructionHead
	cmpi.l #1, d0
	beq.w success
	tst.l d0
	bne.w invalid
	move.w abi.PackedName.Id(a0), Work.Mnemonic(a5)
	move.b abi.PackedName.Qualifier(a0), Work.Qualifier(a5)
	addq.l #abi.PRVM_PACKED_NAME_BYTES, a0
	cmpa.l a1, a0
	bhs.w success
	move.l a0, Work.Cursor(a5)
	clr.l Work.Ordinal(a5)
	clr.l Work.Growth(a5)
	; The validated plan may have no row for this mnemonic. Keep rawSpan
	; and separator validation on every operand. Only PRVM can select a
	; qualifier, operand or rewrite. Visitors always get the full traversal.
	movea.l Work.Package(a5), a0
	movea.l a0, a2
	adda.l package.Header.OperandSourcePlan(a0), a2
	tst.l Work.Visitor(a5)
	bne.w request
	move.l package.Header.OperandSourceBytes(a0), d0
	move.w Work.Mnemonic(a5), d1
	movea.l a2, a0
	jsr service.mayMatch
	bne.w request
	suba.l a4, a4
	bra.w operand
request
	lea Work.Results(a5), a0
	moveq #3*abi.PRVM_RESULT_RECORD_SIZE/4-1, d0
clearResults
	clr.l (a0)+
	dbra d0, clearResults
	lea Work.Request(a5), a0
	moveq #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE/2-1, d0
clearRequest
	clr.w (a0)+
	dbra d0, clearRequest
	lea Work.Request(a5), a4
	move.l #abi.PRVM_MAGIC_OPRP, abi.PRVM_FRAME_MAGIC(a4)
	move.w #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, abi.PRVM_FRAME_FRAME_SIZE(a4)
	move.w #abi.PRVM_ENTRY_KIND_OPERAND_SURFACE, abi.PRVM_FRAME_ENTRY_KIND(a4)
	move.w #abi.PRVM_TOKEN_RECORD_SIZE, abi.PRVM_FRAME_TOKEN_RECORD_SIZE(a4)
	move.l Work.Record(a5), abi.PRVM_FRAME_SOURCE_PTR(a4)
	move.l Work.Bytes(a5), abi.PRVM_FRAME_SOURCE_LEN(a4)
	movea.l Work.Package(a5), a0
	move.l package.Header.OperandSourceBytes(a0), abi.PRVM_FRAME_PROGRAM_LEN(a4)
	move.l a2, abi.PRVM_FRAME_PROGRAM_PTR(a4)
	move.l #abi.PRVM_RESULT_RECORD_SIZE, abi.PRVM_FRAME_RESULT_CAPACITY(a4)
	move.w Work.Mnemonic(a5), abi.PRVM_OPERAND_SURFACE_FRAME_MNEMONIC(a4)
	move.b Work.Qualifier(a5), abi.PRVM_OPERAND_SURFACE_FRAME_QUALIFIER(a4)
operand
	movea.l Work.Cursor(a5), a0
	movea.l Work.End(a5), a1
	cmpa.l a1, a0
	bhs.w publish
	cmpi.l #3, Work.Ordinal(a5)
	bhs.w publish
	jsr nested.rawSpan
	bne.w invalid
	cmpa.l a0, a6
	beq.w invalid
	move.l a6, Work.OperandEnd(a5)
	cmpa.w #0, a4
	beq.w advance
	movea.l a6, a1
	lea Work.Facets(a5), a2
	clr.l Work.Count(a5)
facet
	cmpa.l a1, a0
	bhs.w invoke
	jsr nested.rawTokenBytes
	bne.w invalid
	cmpi.l #abi.PRVM_OPERAND_SURFACE_MAX_TOKENS, Work.Count(a5)
	bhs.w invalid
	; Packed identities, numbers and capsules remain opaque. Only punctuation
	; with a one-byte framed extent enters the lexical structural domain.
	moveq #abi.PRVM_TOKEN_KIND_IDENTIFIER, d0
	cmpi.l #1, d1
	bne.w facetKind
	moveq #0, d0
	move.b (a0), d0
	cmpi.w #abi.PRVM_TOKEN_KIND_COMMA, d0
	beq.w facetKind
	cmpi.w #abi.PRVM_TOKEN_KIND_COLON, d0
	beq.w facetKind
	cmpi.w #abi.PRVM_OPERAND_SURFACE_POSTFIX_DIRECTION, d0
	beq.w facetKind
	cmpi.w #abi.PRVM_OPERAND_SURFACE_SHIFT_RIGHT, d0
	beq.w facetKind
	cmpi.w #abi.PRVM_TOKEN_KIND_OPEN_BRACKET, d0
	blo.w opaque
	cmpi.w #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, d0
	bls.w facetKind
opaque
	moveq #abi.PRVM_TOKEN_KIND_IDENTIFIER, d0
facetKind
	move.w d0, abi.TokenRecord.Kind(a2)
	clr.w abi.TokenRecord.NumericStatus(a2)
	move.l a0, d0
	sub.l Work.Record(a5), d0
	move.l d0, abi.TokenRecord.SourceStart(a2)
	add.l d1, d0
	move.l d0, abi.TokenRecord.SourceEnd(a2)
	clr.l abi.TokenRecord.LexemeOffset(a2)
	clr.l abi.TokenRecord.LexemeBytes(a2)
	adda.l d1, a0
	adda.w #abi.PRVM_TOKEN_RECORD_SIZE, a2
	addq.l #1, Work.Count(a5)
	bra.w facet
invoke
	lea Work.Facets(a5), a0
	move.l a0, abi.PRVM_FRAME_TOKEN_PTR(a4)
	move.l Work.Count(a5), abi.PRVM_FRAME_TOKEN_COUNT(a4)
	move.l Work.Ordinal(a5), d0
	move.b d0, abi.PRVM_OPERAND_SURFACE_FRAME_OPERAND(a4)
	lsl.l #5, d0
	lea Work.Results(a5), a0
	adda.l d0, a0
	move.l a0, abi.PRVM_FRAME_RESULT_PTR(a4)
	move.l #4096, abi.PRVM_FRAME_STEP_BUDGET(a4)
	movea.l a4, a0
	moveq #abi.PRVM_OPERAND_SURFACE_REQUEST_SIZE, d0
	jsr service.run
	bne.w invalid
	tst.l d1
	beq.w nextOperand
	movea.l abi.PRVM_FRAME_RESULT_PTR(a4), a0
	move.l Descriptor.Separator(a0), d0
	cmp.l Work.Count(a5), d0
	bne.w facetOffset
	move.l Descriptor.SourceEnd(a0), d1
	bra.w saveOffset
facetOffset
	mulu.w #abi.PRVM_TOKEN_RECORD_SIZE, d0
	lea Work.Facets(a5), a0
	adda.l d0, a0
	move.l abi.TokenRecord.SourceStart(a0), d1
saveOffset
	move.l Work.Ordinal(a5), d0
	lsl.l #2, d0
	lea Work.Separators(a5), a1
	move.l d1, 0(a1, d0.l)
	addq.l #7, Work.Growth(a5)
	movea.l abi.PRVM_FRAME_RESULT_PTR(a4), a0
	btst #2, Descriptor.Flags+1(a0)
	beq.w dottedGrowth
	addq.l #6, Work.Growth(a5)
	cmp.l Descriptor.SourceEnd(a0), d1
	beq.w dottedGrowth
	subq.l #1, Work.Growth(a5)
dottedGrowth
	btst #1, Descriptor.Flags+1(a0)
	bne.w nextOperand
	; An undotted envelope adds six bytes; the dotted form adds seven.
	subq.l #1, Work.Growth(a5)
nextOperand
	bsr.w notify
	bne.w invalid
advance
	addq.l #1, Work.Ordinal(a5)
	movea.l Work.OperandEnd(a5), a0
	cmpa.l Work.End(a5), a0
	bhs.w publish
	cmpi.b #abi.PRVM_TOKEN_KIND_COMMA, (a0)+
	bne.w invalid
	cmpa.l Work.End(a5), a0
	bhs.w invalid
	move.l a0, Work.Cursor(a5)
	bra.w operand
publish
	tst.l Work.Growth(a5)
	beq.w success
	move.l Work.Bytes(a5), d0
	add.l Work.Growth(a5), d0
	bcs.w invalid
	cmpi.l #source.MAX_LINE, d0
	bhi.w invalid
	cmp.l Work.Capacity(a5), d0
	bhi.w invalid
	move.l d0, d7
	lea Work.Staged(a5), a3
	movea.l Work.Record(a5), a0
	moveq #0, d6
stage
	cmp.l Work.Ordinal(a5), d6
	bhs.w tail
	move.l d6, d0
	lsl.l #5, d0
	lea Work.Results(a5), a2
	adda.l d0, a2
	tst.w Descriptor.Kind(a2)
	beq.w nextStage
	movea.l Work.Record(a5), a1
	adda.l Descriptor.SourceStart(a2), a1
	bsr.w copy
	btst #1, Descriptor.Flags+1(a2)
	beq.w callee
	move.b #abi.PRVM_TOKEN_KIND_DOT, (a3)+
callee
	move.b #abi.PRVM_TOKEN_KIND_IDENTIFIER, (a3)+
	move.l Descriptor.Callee(a2), d0
	move.w d0, (a3)+
	clr.b (a3)+
	move.b #abi.PRVM_TOKEN_KIND_OPEN_PAREN, (a3)+
	move.l d6, d0
	lsl.l #2, d0
	movea.l Work.Record(a5), a1
	lea Work.Separators(a5), a6
	adda.l 0(a6, d0.l), a1
	bsr.w copy
	move.b #abi.PRVM_TOKEN_KIND_COMMA, (a3)+
	btst #2, Descriptor.Flags+1(a2)
	beq.w separated
	move.b #abi.PRVM_TOKEN_KIND_NUMBER, (a3)+
	move.l Descriptor.Direction(a2), (a3)+
	movea.l Work.Record(a5), a0
	adda.l Descriptor.SourceEnd(a2), a0
	bra.w closeCall
separated
	addq.l #1, a0
	movea.l Work.Record(a5), a1
	adda.l Descriptor.SourceEnd(a2), a1
	bsr.w copy
closeCall
	move.b #abi.PRVM_TOKEN_KIND_CLOSE_PAREN, (a3)+
nextStage
	addq.l #1, d6
	bra.w stage
tail
	movea.l Work.End(a5), a1
	bsr.w copy
	subq.l #1, d7
	move.b d7, Work.Staged(a5)
	lea Work.Staged(a5), a0
	movea.l Work.Record(a5), a3
publishByte
	move.b (a0)+, (a3)+
	dbra d7, publishByte
success
	moveq #0, d0
	bra.w done
invalid
	moveq #2, d0
done
	adda.w #WORK_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; lineWithVisitor
	.priv
; The traversal owns source/facet framing. Visitors capture offsets only;
; parsing after normalization can use the caller's original lexical view.
notify	.block
	cmpi.l #0, Work.Visitor(a5)
	beq.w absent
	movem.l d1-d7/a0-a6, -(sp)
	movea.l Work.Cursor(a5), a0
	movea.l Work.OperandEnd(a5), a1
	move.l Work.Ordinal(a5), d0
	move.l d0, d1
	lsl.l #5, d1
	lea Work.Results(a5), a2
	adda.l d1, a2
	tst.w Descriptor.Kind(a2)
	beq.w ordinary
	move.l d0, d1
	lsl.l #2, d1
	lea Work.Separators(a5), a6
	move.l 0(a6, d1.l), d1
	btst #2, Descriptor.Flags+1(a2)
	beq.w invoke
	movea.l Work.Record(a5), a1
	adda.l d1, a1
	bra.w ordinary
ordinary
	suba.l a2, a2
	moveq #-1, d1
invoke
	movea.l Work.VisitorContext(a5), a3
	movea.l Work.Visitor(a5), a6
	jsr (a6)
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
absent
	moveq #0, d0
	rts
	.bend  ; notify

; Copy borrowed A0..A1 into preflighted A3; other registers unchanged.
copy	.block
	cmpa.l a1, a0
	bhs.w done
next
	move.b (a0)+, (a3)+
	cmpa.l a1, a0
	blo.w next
done
	rts
	.bend  ; copy
	.endsection
	.endmodule
