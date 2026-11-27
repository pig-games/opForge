; Bounded one-unit HUNK_INDEX over borrowed section and export names.
; @opforge-owner: opforge.assembler.output.hunk_library
	.module opforge.assembler.output.hunk_library
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.output.hunk_image as hunk
	.use opforge.assembler.output.hunk_debug as debug
	.use opforge.assembler.output.ordinal_sort as ordering
	.priv
Context	.struct
Strings	.res memory.Block.Used+4
Records	.res memory.Block.Used+4
Ordinals	.res memory.Block.Used+4
RowCount	.long ?
Destination	.long ?
Source	.long ?
Rows	.long ?
Views	.long ?
Unit	.long ?
UnitBytes	.long ?
Count	.long ?
RowBytes	.long ?
Slot	.long ?
Part	.long ?
Definitions	.long ?
Total	.long ?
	.endstruct
CONTEXT_BYTES = Context.Total+4
	.section code, kind=code
	.pub
; A0=destination Block,A1=validated hunk.Frame,A2=sorted export rows Block,
; A3=array of {name pointer,name byte length},A4=unit basename,D1=unit bytes.
; Rows use debug.Row; Slot is emitted part ordinal, Line must be zero. Caller
; supplies unique section names and globally unique exports. Rows may be unsorted;
; a temporary pointer array orders exact names without changing caller rows.
; Names and records must not alias destination. Appends complete HUNK_INDEX;
; failure leaves Used unchanged. D0/CCR=0 success or 1 failure; others preserved.
build	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -CONTEXT_BYTES(sp), sp
	movea.l sp, a6
	move.l a0, Context.Destination(a6)
	move.l a1, Context.Source(a6)
	move.l a2, Context.Rows(a6)
	move.l a3, Context.Views(a6)
	move.l a4, Context.Unit(a6)
	move.l d1, Context.UnitBytes(a6)
	lea Context.Strings(a6), a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	lea Context.Records(a6), a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	lea Context.Ordinals(a6), a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	move.l hunk.Frame.Count(a1), d7
	beq.w bad
	cmpi.l #hunk.MAX_SEGMENTS, d7
	bhi.w bad
	move.l d7, Context.Count(a6)
	move.l hunk.Frame.Segments(a1), Context.Part(a6)
	move.l memory.Block.Used(a2), d0
	beq.w bad
	cmp.l memory.Block.Capacity(a2), d0
	bhi.w bad
	cmpi.l #memory.LIMIT, d0
	bhi.w bad
	move.l d0, Context.RowBytes(a6)
	movea.l memory.Block.Pointer(a2), a2
	move.l a2, d2
	beq.w bad
	add.l d0, d2
	bcs.w bad
	moveq #0, d6
checkRows
	cmpi.l #debug.ROW_BYTES, d0
	blo.w bad
	tst.l debug.Row.Line(a2)
	bne.w bad
	move.l debug.Row.Slot(a2), d2
	cmp.l d7, d2
	bhs.w bad
	move.l debug.Row.NameBytes(a2), d2
	beq.w bad
	cmpi.l #65534, d2
	bhi.w bad
	move.l debug.Row.Name(a2), d3
	beq.w bad
	add.l d2, d3
	bcs.w bad
	addq.l #1, d6
	adda.l #debug.ROW_BYTES, a2
	subi.l #debug.ROW_BYTES, d0
	bne.w checkRows
	cmpi.l #65535, d6
	bhi.w bad
	move.l d6, Context.RowCount(a6)
	move.l d6, d0
	lsl.l #2, d0
	lea Context.Ordinals(a6), a0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a3
	movea.l Context.Rows(a6), a0
	movea.l memory.Block.Pointer(a0), a2
	move.l d6, d0
fillOrdinals
	move.l a2, (a3)+
	adda.l #debug.ROW_BYTES, a2
	subq.l #1, d0
	bne.w fillOrdinals
	lea Context.Ordinals(a6), a0
	movea.l memory.Block.Pointer(a0), a0
	move.l d6, d0
	lea debug.compareRows, a1
	jsr ordering.sort
	bne.w bad
	; Fixed record area: unit header, section headers and definitions.
	mulu.l #6, d6
	move.l d7, d0
	mulu.l #10, d0
	add.l d6, d0
	addq.l #6, d0
	lea Context.Records(a6), a0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a5
	lea Context.Strings(a6), a0
	moveq #16, d0
	move.l #65536, d1
	jsr memory.reserveBounded
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	clr.b (a1)
	move.l #1, memory.Block.Used(a0)
	movea.l Context.Unit(a6), a1
	move.l Context.UnitBytes(a6), d1
	tst.l d1
	beq.w bad
	bsr.w intern
	bne.w bad
	move.w d2, (a5)+
	clr.w (a5)+
	move.w d7, (a5)+
	clr.l Context.Slot(a6)
section
	movea.l Context.Views(a6), a0
	movea.l (a0)+, a1
	move.l (a0)+, d1
	move.l a0, Context.Views(a6)
	bsr.w intern
	bne.w bad
	move.w d2, (a5)+
	movea.l Context.Part(a6), a4
	move.l hunk.Part.Size(a4), d3
	move.l d3, d0
	addq.l #3, d0
	bcs.w bad
	lsr.l #2, d0
	cmpi.l #65535, d0
	bhi.w bad
	move.w d0, (a5)+
	moveq #0, d0
	move.w hunk.Part.Kind(a4), d0
	cmpi.w #1, d0
	blo.w bad
	cmpi.w #3, d0
	bhi.w bad
	cmpi.w #3, d0
	beq.w bss
	cmp.l hunk.Part.Used(a4), d3
	bne.w bad
	bra.w shapeGood
bss
	tst.l hunk.Part.Used(a4)
	bne.w bad
shapeGood
	tst.l hunk.Part.DebugBytes(a4)
	bne.w bad
	addi.w #$3e8, d0
	move.w d0, (a5)+
	clr.w (a5)+
	move.l a5, Context.Definitions(a6)
	clr.w (a5)+
	movea.l Context.Ordinals+memory.Block.Pointer(a6), a3
	move.l Context.RowCount(a6), d7
exports
	movea.l (a3)+, a2
	move.l debug.Row.Slot(a2), d0
	cmp.l Context.Slot(a6), d0
	bne.w nextExport
	move.l debug.Row.Offset(a2), d0
	cmpi.l #65535, d0
	bhi.w bad
	cmp.l d3, d0
	bhi.w bad
	movea.l debug.Row.Name(a2), a1
	move.l debug.Row.NameBytes(a2), d1
	beq.w bad
	bsr.w intern
	bne.w bad
	move.w d2, (a5)+
	move.w debug.Row.Offset+2(a2), (a5)+
	move.w #1, (a5)+
	movea.l Context.Definitions(a6), a0
	addq.w #1, (a0)
nextExport
	subq.l #1, d7
	bne.w exports
	addi.l #hunk.SEGMENT_BYTES, Context.Part(a6)
	addq.l #1, Context.Slot(a6)
	move.l Context.Slot(a6), d0
	cmp.l Context.Count(a6), d0
	blo.w section
	lea Context.Records(a6), a0
	move.l a5, d0
	sub.l memory.Block.Pointer(a0), d0
	move.l d0, memory.Block.Used(a0)
	lea Context.Strings(a6), a0
	move.l memory.Block.Used(a0), d1
	addq.l #1, d1
	andi.l #$fffffffe, d1
	cmpi.l #65535, d1
	bhi.w bad
	move.l d0, -(sp)
	move.l d1, -(sp)
	move.l d1, d0
	move.l #65536, d1
	jsr memory.reserveBounded
	move.l (sp)+, d1
	move.l (sp)+, d2
	tst.l d0
	bne.w bad
	move.l d2, d0
	move.l memory.Block.Used(a0), d2
	cmp.l d1, d2
	beq.w stringsPadded
	movea.l memory.Block.Pointer(a0), a1
	adda.l d2, a1
	clr.b (a1)
stringsPadded
	move.l d1, memory.Block.Used(a0)
	add.l d1, d0
	addi.l #13, d0  ; header, string-size word and longword rounding
	andi.l #$fffffffc, d0
	move.l d0, Context.Total(a6)
	movea.l Context.Destination(a6), a0
	add.l memory.Block.Used(a0), d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a5
	adda.l memory.Block.Used(a0), a5
	move.l #$3fb, (a5)+
	move.l Context.Total(a6), d0
	subq.l #8, d0
	lsr.l #2, d0
	move.l d0, (a5)+
	move.w d1, (a5)+
	lea Context.Strings(a6), a0
	bsr.w copyBlock
	lea Context.Records(a6), a0
	bsr.w copyBlock
	move.l Context.Total(a6), d0
	movea.l Context.Destination(a6), a0
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	adda.l d0, a1
padding
	cmpa.l a1, a5
	beq.w publish
	clr.b (a5)+
	bra.w padding
publish
	add.l d0, memory.Block.Used(a0)
	moveq #0, d7
	bra.w cleanup
bad
	moveq #1, d7
cleanup
	lea Context.Ordinals(a6), a0
	jsr memory.release
	lea Context.Strings(a6), a0
	jsr memory.release
	lea Context.Records(a6), a0
	jsr memory.release
	move.l d7, d0
	lea CONTEXT_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; build
	.priv

; Intern exact bytes. A1=name,D1=length,A6=context; D2=16-bit offset.
; D0/CCR=status. Preserves D1,D3-D7/A1-A6. Rejects embedded NUL.
intern	.block
	movem.l d3-d6/a0/a2-a4, -(sp)
	cmpi.l #65534, d1
	bhi.w bad
	move.l a1, d0
	beq.w bad
	add.l d1, d0
	bcs.w bad
	movea.l a1, a2
	move.l d1, d3
validate
	tst.l d3
	beq.w validated
	tst.b (a2)+
	beq.w bad
	subq.l #1, d3
	bra.w validate
validated
	lea Context.Strings(a6), a0
	movea.l memory.Block.Pointer(a0), a3
	move.l memory.Block.Used(a0), d6
	moveq #0, d2
candidate
	movea.l a3, a4
	movea.l a1, a2
	move.l d1, d3
compare
	tst.l d3
	beq.w endName
	move.b (a4)+, d4
	beq.w different
	cmp.b (a2)+, d4
	bne.w different
	subq.l #1, d3
	bra.w compare
endName
	tst.b (a4)
	beq.w good
different
	moveq #0, d5
skip
	addq.l #1, d5
	tst.b (a3)+
	bne.w skip
	add.l d5, d2
	cmp.l d6, d2
	blo.w candidate
	move.l d6, d0
	add.l d1, d0
	addq.l #1, d0
	cmpi.l #65535, d0
	bhi.w bad
	move.l d0, d5
	move.l d1, -(sp)
	move.l #65536, d1
	jsr memory.reserveBounded
	move.l (sp)+, d1
	tst.l d0
	bne.w bad
	movea.l memory.Block.Pointer(a0), a3
	adda.l d6, a3
	move.l d5, memory.Block.Used(a0)
	movea.l a1, a2
	move.l d1, d3
append
	tst.l d3
	beq.w terminate
	move.b (a2)+, (a3)+
	subq.l #1, d3
	bra.w append
terminate
	clr.b (a3)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d6/a0/a2-a4
	tst.l d0
	rts
	.bend  ; intern

; A0=nonempty scratch Block,A5=destination. Advances A5; clobbers D2/A1.
copyBlock	.block
	movea.l memory.Block.Pointer(a0), a1
	move.l memory.Block.Used(a0), d2
copy
	move.b (a1)+, (a5)+
	subq.l #1, d2
	bne.w copy
	rts
	.bend  ; copyBlock
	.endsection
	.endmodule
