; Resolve selected source output controls in their statement-time context.
; @opforge-owner: opforge.assembler.output.control

	.module opforge.assembler.output.control
	.cpu 68020
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.payload_bounds as payloads
	.use opforge.assembler.output.plan as plan
	.use opforge.assembler.prepare.expression as expression
	.use opforge.packages.format as package
	.use opforge.platform.memory as memory
	.priv
Work	.struct
Destination	.long ?
Context	.long ?
InputEnd	.long ?
Tail	.long ?
FillBytes	.long ?
LoadBytes	.long ?
Cursor	.res plan.CURSOR_BYTES
Record	.res source.MAX_LINE
	.endstruct
WORK_BYTES = Work.Record+source.MAX_LINE
	.section code, kind=code
	.pub
; A0=exact record,A1=end,A2=Context,A3=optional caller-owned Block.
; D0/CCR=status; all other registers preserved. Validate before appending.
; Sizing may defer unavailable expression values; strict emission must resolve.
; Destination belongs to output, and remains valid after assembly.release.
observe	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #WORK_BYTES, sp
	movea.l sp, a6
	move.l a3, Work.Destination(a6)
	move.l a2, Work.Context(a6)
	move.l a1, Work.InputEnd(a6)
	movea.l a0, a4
	move.l a1, d7
	sub.l a0, d7
	bcs.w bad
	cmpi.l #source.OutputPrefix.Slots, d7
	blo.w bad
	cmpi.l #source.MAX_LINE, d7
	bhi.w bad
	moveq #0, d0
	move.b source.RecordHeader.Length(a4), d0
	addq.l #1, d0
	cmp.l d7, d0
	bne.w bad
	lea Work.Record(a6), a5
	cmpi.b #source.LAYOUT_MAP_OUTPUT, source.LayoutRecord.Opcode(a4)
	beq.w copyStatic
	cmpi.b #source.LAYOUT_EXPORT_SECTIONS, source.LayoutRecord.Opcode(a4)
	beq.w copyStatic
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.LayoutRecord.Opcode(a4)
	beq.w dynamic
	cmpi.b #source.LAYOUT_FLAT_OUTPUT, source.LayoutRecord.Opcode(a4)
	beq.w copyStatic
	cmpi.b #source.LAYOUT_HUNK_OUTPUT, source.LayoutRecord.Opcode(a4)
	bne.w bad
copyStatic
	move.l d7, d0
	movea.l a4, a0
	movea.l a5, a1
	bsr.w copy
	bra.w validate
dynamic
	movea.l a4, a0
	movea.l Work.InputEnd(a6), a1
	jsr payloads.outputExpressions
	bne.w bad
	moveq #0, d0
	move.b source.OutputPrefix.Count(a4), d0
	add.l d0, d0
	addi.l #source.OutputPrefix.Slots, d0
	move.l d0, d6
	lea 0(a4, d6.l), a3
	moveq #0, d1
	move.b source.ExpressionOutputTail.FillBytes(a3), d1
	move.l d1, Work.FillBytes(a6)
	moveq #0, d1
	move.b source.ExpressionOutputTail.LoadBytes(a3), d1
	move.l d1, Work.LoadBytes(a6)
	moveq #0, d2
	move.b source.ExpressionOutputTail.PathBytes(a3), d2
	; The canonical prefix/tail retains its numeric fields and drops only the
	; two capsule lengths and expression payloads from the immutable recipe.
	move.l d6, d0
	addi.l #source.FlatOutputTail.PathBytes, d0
	movea.l a4, a0
	movea.l a5, a1
	bsr.w copy
	move.b d2, (a1)+
	lea source.ExpressionOutputTail.Payload(a3), a0
	move.l d2, d0
	bsr.w copy
	move.l a1, d7
	sub.l a5, d7
	move.l d7, d0
	subq.l #1, d0
	move.b d0, source.RecordHeader.Length(a5)
	move.b #source.LAYOUT_FLAT_OUTPUT, source.LayoutRecord.Opcode(a5)
	lea 0(a5, d6.l), a3
	move.l a3, Work.Tail(a6)
	move.l Work.FillBytes(a6), d3
	beq.w load
	btst #2, source.FlatOutputTail.Options+source.FlatOutputOptions.Flags+1(a3)
	beq.w bad
	bsr.w scalar
	bne.w bad
	cmpi.l #255, d1
	bhi.w bad
	movea.l Work.Tail(a6), a3
	move.w d1, source.FlatOutputTail.Options+source.FlatOutputOptions.Fill(a3)
load
	move.l Work.LoadBytes(a6), d3
	beq.w expressionsDone
	movea.l Work.Tail(a6), a3
	btst #3, source.FlatOutputTail.Options+source.FlatOutputOptions.Flags+1(a3)
	beq.w bad
	bsr.w scalar
	bne.w bad
	movea.l Work.Tail(a6), a3
	move.l d1, source.FlatOutputTail.Options+source.FlatOutputOptions.Load(a3)
expressionsDone
	cmpa.l Work.InputEnd(a6), a0
	bne.w bad
validate
	; Reuse the canonical artifact descriptor validator for both producers.
	lea Work.Cursor(a6), a0
	move.l a5, plan.Cursor.Records(a0)
	move.l d7, plan.Cursor.Bytes(a0)
	clr.l plan.Cursor.Offset(a0)
	jsr plan.next
	bne.w bad
	cmp.l plan.Cursor.Offset(a0), d7
	bne.w bad
	move.l Work.Destination(a6), d0
	beq.w good
	movea.l d0, a0
	move.l memory.Block.Used(a0), d0
	add.l d7, d0
	bcs.w bad
	move.l #source.RECORD_LIMIT, d1
	jsr memory.reserveBounded
	bne.w bad
	movea.l a0, a4
	movea.l memory.Block.Pointer(a4), a1
	adda.l memory.Block.Used(a4), a1
	movea.l a5, a0
	move.l d7, d0
	bsr.w copy
	add.l d7, memory.Block.Used(a4)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #WORK_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; observe

	.priv
; A0=wrapper,D3=exact bytes,A6=Work. A0 advances; D1=low32 scalar.
; Normal scalar projection owns type and unresolved semantics, not output code.
scalar	.block
	movem.l a1-a2, -(sp)
	movea.l a0, a1
	adda.l d3, a1
	cmpa.l Work.InputEnd(a6), a1
	bhi.w bad
	movea.l Work.Context(a6), a2
	jsr expression.evaluate
	bne.w bad
	cmpa.l a1, a0
	bne.w bad
	tst.l d2
	beq.w good
	cmpi.w #1, package.Context.Pass(a2)
	bne.w bad
	moveq #0, d1
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a1-a2
	tst.l d0
	rts
	.bend  ; scalar

; A0/A1 advance over D0 bytes. Other data registers stay unchanged.
copy	.block
	tst.l d0
	beq.w done
next
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w next
done
	rts
	.bend  ; copy
	.endsection
	.endmodule
