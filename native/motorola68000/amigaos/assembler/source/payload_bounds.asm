; Bounded opaque payloads shared by prepared-record consumers.
; @opforge-owner: opforge.assembler.source.payload_bounds
.module opforge.assembler.source.payload_bounds
.cpu 68020
.use opforge.assembler.source.records as source
.use opforge.vm.prvm.abi as abi
.pub
.ifdef OPFORGE_BUILD_LIBOPFORGE
.section front_code, kind=code
.else
.section code, kind=code
.endif
; A0=complete wrapper28,A1=exact end. D0/status; success A0=label prefix,
; A2=complete inner output record (A1 remains its exact end). Other registers
; preserved. Failure leaves both output pointers unchanged.
outputLabel	.block
	movem.l d1-d2/a3, -(sp)
	move.l a1, d0
	sub.l a0, d0
	bcs.w bad
	cmpi.l #source.LABELED_OUTPUT_PREFIX_BYTES+source.OUTPUT_PREFIX_BYTES, d0
	blo.w bad
	moveq #0, d1
	move.b source.RecordHeader.Length(a0), d1
	addq.l #1, d1
	cmp.l d0, d1
	bne.w bad
	cmpi.b #source.LAYOUT_LABELED_OUTPUT, source.LabeledOutput.Opcode(a0)
	bne.w bad
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a0)
	beq.w bad
	cmpi.b #1, source.LabeledOutput.Label(a0)
	bhi.w bad
	tst.b source.LabeledOutput.Label+source.NameToken.Qualifier(a0)
	bne.w bad
	cmpi.b #source.TOKEN_LABEL_DECLARATION, source.LabeledOutput.Declaration(a0)
	bne.w bad
	lea source.LABELED_OUTPUT_PREFIX_BYTES(a0), a3
	move.l a1, d0
	sub.l a3, d0
	moveq #0, d1
	move.b source.RecordHeader.Length(a3), d1
	addq.l #1, d1
	cmp.l d0, d1
	bne.w bad
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a3)
	beq.w bad
	cmpi.b #source.LAYOUT_MAP_OUTPUT, source.LayoutRecord.Opcode(a3)
	beq.w valid
	cmpi.b #source.LAYOUT_EXPORT_SECTIONS, source.LayoutRecord.Opcode(a3)
	beq.w valid
	cmpi.b #source.LAYOUT_HUNK_OUTPUT, source.LayoutRecord.Opcode(a3)
	beq.w valid
	cmpi.b #source.LAYOUT_FLAT_OUTPUT, source.LayoutRecord.Opcode(a3)
	beq.w valid
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.LayoutRecord.Opcode(a3)
	bne.w bad
valid
	lea source.LabeledOutput.Label(a0), a0
	movea.l a3, a2
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a3
	tst.l d0
	rts
	.bend  ; outputLabel

; A0=complete prepared expression-output record,A1=exact end.
; D0/CCR=status; A0=first capsule (or end) only on success. Other registers
; preserved. Path stays opaque; this validates framing, not output semantics.
outputExpressions	.block
	movem.l d1-d4/a2-a3, -(sp)
	move.l a1, d0
	sub.l a0, d0
	bcs.w bad
	cmpi.l #source.OUTPUT_PREFIX_BYTES+2+source.EXPRESSION_OUTPUT_TAIL_BYTES+1, d0
	blo.w bad
	moveq #0, d4
	move.b source.RecordHeader.Length(a0), d4
	addq.l #1, d4
	cmp.l d0, d4
	bne.w bad
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.OutputPrefix.Opcode(a0)
	bne.w bad
	moveq #0, d1
	move.b source.OutputPrefix.Count(a0), d1
	beq.w bad
	cmpi.l #8, d1
	bhi.w bad
	add.l d1, d1
	addq.l #source.OUTPUT_PREFIX_BYTES, d1
	movea.l a0, a2
	adda.l d1, a2
	add.l #source.EXPRESSION_OUTPUT_TAIL_BYTES, d1
	cmp.l d0, d1
	bhi.w bad
	moveq #0, d2
	move.b source.ExpressionOutputTail.FillBytes(a2), d2
	moveq #0, d3
	move.b source.ExpressionOutputTail.LoadBytes(a2), d3
	moveq #0, d4
	move.b source.ExpressionOutputTail.PathBytes(a2), d4
	beq.w bad
	add.l d4, d1
	add.l d2, d1
	add.l d3, d1
	cmp.l d0, d1
	bne.w bad
	lea source.ExpressionOutputTail.Payload(a2), a2
	adda.l d4, a2
	movea.l a2, a3
	move.l d2, d1
	bsr.w capsule
	bne.w bad
	move.l d3, d1
	bsr.w capsule
	bne.w bad
	cmpa.l a1, a2
	bne.w bad
	movea.l a3, a0
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a2-a3
	tst.l d0
	rts
capsule
	tst.l d1
	beq.w valid
	cmpi.l #3, d1
	blo.w invalid
	cmpi.b #abi.PRVM_TOKEN_KIND_COMPILED_EXPRESSION, (a2)
	beq.w tagged
	cmpi.b #abi.PRVM_TOKEN_KIND_TYPED_EXPRESSION, (a2)
	bne.w invalid
tagged
	moveq #0, d0
	move.b 1(a2), d0
	addq.l #2, d0
	cmp.l d1, d0
	bne.w invalid
	adda.l d1, a2
valid
	moveq #0, d0
	rts
invalid
	moveq #1, d0
	rts
	.bend  ; outputExpressions

; A0=already discovered NameFacts token,A1=exact record end. Never suffix-sniff
; expression bytes. Success D1=valid mask,D2=duplicate mask,A0=end; other
; registers preserved. Failed views preserve A0 and publish zero masks.
nameFacts	.block
	movem.l d3/a0, -(sp)
	move.l a1, d0
	sub.l a0, d0
	bcs.w bad
	cmpi.l #source.NAME_FACTS_TOKEN_BYTES, d0
	bne.w bad
	cmpi.b #source.TOKEN_NAME_FACTS, source.NameFactsToken.Kind(a0)
	bne.w bad
	cmpi.b #source.NAME_FACTS_TOKEN_BYTES, source.NameFactsToken.Bytes(a0)
	bne.w bad
	moveq #0, d1
	moveq #0, d2
	move.b source.NameFactsToken.Facts+source.NameFacts.Valid(a0), d1
	move.b source.NameFactsToken.Facts+source.NameFacts.Duplicate(a0), d2
	bsr.w nameFactMasks
	bne.w bad
	addq.l #source.NAME_FACTS_TOKEN_BYTES, 4(sp)
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #0, d2
	moveq #1, d0
done
	movem.l (sp)+, d3/a0
	tst.l d0
	rts
	.bend  ; nameFacts

; D1/D2=valid/duplicate masks. Validate the complete three-operand domain;
; duplicate observations require a valid expression observation. Others kept.
nameFactMasks	.block
	move.l d3, -(sp)
	move.l d2, d3
	andi.l #$fffffff8, d3
	bne.w bad
	move.l d1, d3
	andi.l #$ffffff08, d3
	bne.w bad
	move.l d1, d3
	not.l d3
	and.l d2, d3
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l (sp)+, d3
	tst.l d0
	rts
	.bend  ; nameFactMasks

; A0=binary token,A1=bounded record end. D0/CCR=status,D1=logical bytes,
; D2=complete token bytes. A terminal extent must fit signed DOS offsets.
; Other registers preserved; failed views publish zero.
binary	.block
	move.l a1, d0
	sub.l a0, d0
	bcs.w bad
	cmpi.l #source.BINARY_BYTES_HEADER_BYTES, d0
	blo.w bad
	cmpi.b #source.TOKEN_BINARY_BYTES, source.BinaryBytesToken.Kind(a0)
	bne.w bad
	moveq #0, d1
	move.b source.BinaryBytesToken.Length(a0), d1
	beq.w extent
	move.l d1, d2
	addi.l #source.BINARY_BYTES_HEADER_BYTES, d2
	cmp.l d2, d0
	blo.w bad
	moveq #0, d0
	rts
extent
	cmpi.l #source.BINARY_EXTENT_BYTES, d0
	bne.w bad
	move.l source.BinaryExtent.Size(a0), d1
	ble.w bad
	move.l source.BinaryExtent.Offset(a0), d0
	bmi.w bad
	add.l d1, d0
	bvs.w bad
	moveq #source.BINARY_EXTENT_BYTES, d2
	moveq #0, d0
	rts
bad
	moveq #0, d1
	moveq #0, d2
	moveq #1, d0
	rts
.bend  ; binary
; A0=LE16 string length,A1=expression end. Advance only after full validation.
; D0/CCR=status; other registers preserved except successful A0 advancement.
string	.block
	move.l d1, -(sp)
	move.l a1, d0
	sub.l a0, d0
	bcs.w bad
	cmpi.l #2, d0
	blo.w bad
	moveq #0, d1
	move.b 1(a0), d1
	lsl.w #8, d1
	move.b (a0), d1
	subq.l #2, d0
	cmp.l d1, d0
	blo.w bad
	addq.l #2, a0
	adda.l d1, a0
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l (sp)+, d1
	tst.l d0
	rts
.bend
; D0=kind42..44,D1=record flags,A0=after kind,A1=record end.
; D0/CCR=status,D1=matched(0/1). A0 advances only for a validated tail.
; Nonterminal43/44 retain declaration meaning; all other registers preserved.
plan	.block
	movem.l d2-d3, -(sp)
	move.l d1, d2
	moveq #source.FLAG_PLAN, d3
	cmpi.b #source.MACRO_PLAN, d0
	beq.w required
	btst #source.LINE_PLAN_BIT, d2
	beq.w ordinary
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #source.PLAN_TOKEN_BYTES-1, d0
	bne.w ordinary
	cmpi.b #source.PLAN_TOKEN_BYTES, source.PlanToken.Bytes-1(a0)
	bne.w ordinary
	moveq #source.LINE_PLAN_FLAG, d3
required
	andi.w #source.FLAG_PLAN+source.LINE_PLAN_FLAG, d2
	cmp.w d3, d2
	bne.w bad
	move.l a1, d0
	sub.l a0, d0
	cmpi.l #source.PLAN_TOKEN_BYTES-1, d0
	bne.w bad
	cmpi.b #source.PLAN_TOKEN_BYTES, source.PlanToken.Bytes-1(a0)
	bne.w bad
	tst.l (a0)
	beq.w bad
	movea.l a1, a0
	moveq #1, d1
	moveq #0, d0
	bra.w done
ordinary
	moveq #0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d3
	tst.l d0
	rts
.bend
; A0..A1=raw .error operands. D0/CCR=status,A0=decoded bytes and D1=length
; on success. A single packed string must cover the entire operand range.
errorLiteral	.block
	move.l a1, d0
	sub.l a0, d0
	bcs.w bad
	cmpi.l #abi.PRVM_PACKED_STRING_HEADER_BYTES, d0
	blo.w bad
	cmpi.b #abi.PRVM_TOKEN_KIND_STRING, (a0)+
	bne.w bad
	moveq #0, d1
	move.b (a0)+, d1
	subq.l #abi.PRVM_PACKED_STRING_HEADER_BYTES, d0
	cmp.l d1, d0
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; errorLiteral
.endsection
.endmodule
