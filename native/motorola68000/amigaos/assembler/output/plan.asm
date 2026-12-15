; Artifact descriptors over owned packed records; no source names are looked up.
; @opforge-owner: opforge.assembler.output.plan
	.module opforge.assembler.output.plan
	.cpu 68020
	.use opforge.assembler.layout.sections as sections
	.use opforge.assembler.layout.hunk_placement as placement
	.use opforge.assembler.output.records as records
	.use opforge.assembler.source.records as source
	.use opforge.assembler.output.providers as providers
	.pub
BIN = providers.BIN
HUNK = providers.HUNK
PRG = providers.PRG
MAP = source.OUTPUT_FORMAT_MAP
EXPORT_SECTIONS = source.OUTPUT_FORMAT_EXPORT_SECTIONS
ITEM = 0
END = 1
INVALID = 2
Cursor	.struct
Records	.long ?
Bytes	.long ?
Offset	.long ?
Options	.long ?  ; immutable flat options or map/export/Hunk debug mode byte
	.endstruct
CURSOR_BYTES = Cursor.Options+4
	.priv
SpanWork	.struct
Count	.long ?
Spans	.long ?
Options	.long ?
	.endstruct
SPAN_WORK_BYTES = SpanWork.Options+4
	.section code, kind=code
	.pub
	.pub
; A0=Cursor. Advance over records and return one validated output descriptor.
; D0/CCR=ITEM/END/INVALID. ITEM: D1=format,D2=count,A1=u16 slots,A2=path,D3=path
; bytes. Views last until the caller releases packed records. D4-D7/A0/A3-A6
; preserved. MAP and EXPORT_SECTIONS return D2=0/A1=0 with a mode byte.
; Only runtime Cursor has pointers; persisted descriptors do not.
next	.block
	movem.l d4-d7/a3-a6, -(sp)
	movea.l a0, a6
	clr.l Cursor.Options(a6)
	movea.l Cursor.Records(a6), a3
	move.l Cursor.Bytes(a6), d7
	move.l Cursor.Offset(a6), d6
record
	cmp.l d7, d6
	beq.w finished
	bhi.w bad
	movea.l a3, a4
	adda.l d6, a4
	moveq #0, d4
	move.b (a4), d4
	addq.w #1, d4
	cmpi.w #4, d4
	blo.w bad
	move.l d7, d0
	sub.l d6, d0
	cmp.l d0, d4
	bhi.w bad
	add.l d4, d6
	move.l d6, Cursor.Offset(a6)
	btst #4, 1(a4)
	beq.w record
	cmpi.w #5, d4
	blo.w bad
	cmpi.b #source.LAYOUT_MAP_OUTPUT, source.LayoutRecord.Opcode(a4)
	beq.w mapDescriptor
	cmpi.b #source.LAYOUT_EXPORT_SECTIONS, source.LayoutRecord.Opcode(a4)
	beq.w exportDescriptor
	cmpi.b #20, 4(a4)
	beq.w descriptor
	cmpi.b #21, 4(a4)
	bne.w record
descriptor
	cmpi.w #9, d4
	blo.w bad
	moveq #0, d2
	move.b source.OutputPrefix.Count(a4), d2
	bne.w explicit
	cmpi.b #source.LAYOUT_HUNK_OUTPUT, source.LayoutRecord.Opcode(a4)
	bne.w bad
explicit
	cmpi.w #sections.SLOT_COUNT, d2
	bhi.w bad
	move.l d2, d0
	add.l d0, d0
	addq.l #8, d0
	cmp.l d4, d0
	bhs.w bad
	lea 6(a4), a1
	movea.l a1, a5
	moveq #0, d5
	move.l d2, d0
	beq.w format
slots
	moveq #0, d1
	move.w (a5)+, d1
	cmpi.w #sections.SLOT_COUNT, d1
	bhs.w bad
	btst d1, d5
	bne.w bad
	bset d1, d5
	subq.w #1, d0
	bne.w slots
format
	moveq #0, d1
	move.b (a5)+, d1
	cmpi.b #20, 4(a4)
	bne.w flatKind
	cmpi.w #HUNK, d1
	beq.w path
	cmpi.w #source.HUNK_DEBUG_LINE, d1
	beq.w withSourceInfo
	cmpi.w #source.HUNK_DEBUG_FULL, d1
	beq.w withSourceInfo
	cmpi.w #source.HUNK_OBJECT_FORMAT, d1
	beq.w withSourceInfo
	tst.w d2
	beq.w bad
	cmpi.w #source.HUNK_LIBRARY_FORMAT, d1
	beq.w withSourceInfo
	cmpi.w #source.HUNK_LIBRARY_SECTIONS, d1
	beq.w withSourceInfo
	cmpi.w #source.HUNK_LIBRARY_FIRST_EXPORTS, d1
	bne.w bad
withSourceInfo
	lea -1(a5), a3
	move.l a3, Cursor.Options(a6)
	moveq #HUNK, d1
	bra.w path
flatKind
	cmpi.w #BIN, d1
	beq.w path
	cmpi.w #PRG, d1
	bne.w bad
path
	cmpi.w #HUNK, d1
	beq.w pathSize
	cmpi.w #9+source.FLAT_OUTPUT_OPTION_BYTES, d4
	blo.w bad
	move.l a5, Cursor.Options(a6)
	move.w source.FlatOutputOptions.Flags(a5), d0
	andi.w #$fff0, d0
	bne.w bad
	cmpi.w #255, source.FlatOutputOptions.Fill(a5)
	bhi.w bad
	move.w source.FlatOutputOptions.Flags(a5), d0
	andi.w #source.OUTPUT_IMAGE+source.OUTPUT_FILL, d0
	beq.w optionsReady
	cmpi.w #source.OUTPUT_IMAGE+source.OUTPUT_FILL, d0
	bne.w bad
	move.l source.FlatOutputOptions.End(a5), d0
	sub.l source.FlatOutputOptions.Start(a5), d0
	bcs.w bad
	addq.l #1, d0
	bcs.w bad
optionsReady
	adda.w #source.FLAT_OUTPUT_OPTION_BYTES, a5
pathSize
	moveq #0, d3
	move.b (a5)+, d3
	beq.w bad
	move.l d2, d0
	add.l d0, d0
	add.l d3, d0
	addq.l #8, d0
	cmpi.w #HUNK, d1
	beq.w pathLength
	addi.l #source.FLAT_OUTPUT_OPTION_BYTES, d0
pathLength
	cmp.l d4, d0
	bne.w bad
	movea.l a5, a2
	move.l d3, d0
pathBytes
	move.b (a5)+, d5
	cmpi.b #32, d5
	blo.w bad
	subq.w #1, d0
	bne.w pathBytes
	moveq #ITEM, d0
	bra.w done
mapDescriptor
	cmpi.w #source.MAP_OUTPUT_PREFIX_BYTES+1, d4
	blo.w bad
	moveq #MAP, d1
	moveq #source.MAP_SYMBOLS_PUBLIC, d5
	lea source.MapOutput.Symbols(a4), a5
	bra.w metadataPath
exportDescriptor
	cmpi.w #source.EXPORT_SECTIONS_OUTPUT_PREFIX_BYTES+1, d4
	blo.w bad
	moveq #EXPORT_SECTIONS, d1
	moveq #source.EXPORT_SECTIONS_BSS, d5
	lea source.ExportSectionsOutput.Include(a4), a5
metadataPath
	cmp.b (a5), d5
	blo.w bad
	move.l a5, Cursor.Options(a6)
	moveq #0, d3
	move.b 1(a5), d3
	beq.w bad
	addq.l #2, a5
	move.l a5, d0
	sub.l a4, d0
	add.l d3, d0
	cmp.l d4, d0
	bne.w bad
	movea.l a5, a2
	moveq #0, d2
	suba.l a1, a1
	move.l d3, d0
	bra.w pathBytes
finished
	moveq #END, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d4-d7/a3-a6
	tst.l d0
	rts
	.bend  ; next

; A0=completed section state,D0=exact slot,D1=payload bytes.
; D0/CCR=status,D1=offset,D2=initialized extent. Other registers preserved.
; Source mapped slots retain their own extents, while targets include appends.
sectionData	.block
	movem.l d3-d4/a0-a3, -(sp)
	cmpi.l #sections.SLOT_COUNT, d0
	bhs.w bad
	move.l d1, d3
	move.l d0, d4
	addq.w #1, d4
	mulu.w #sections.SLOT_BYTES, d0
	lea sections.SLOTS(a0), a1
	lea 0(a1, d0.l), a2
	tst.w sections.SectionSlot.Seen(a2)
	beq.w bad
	move.l sections.SectionSlot.Start(a2), d1
	moveq #0, d2
	cmpi.w #sections.KIND_BSS, sections.SectionSlot.Kind(a2)
	beq.w good
	move.l d1, d2
	add.l sections.SectionSlot.Limit(a2), d2
	bcs.w bad
	lea sections.SLOT_COUNT*sections.SLOT_BYTES(a1), a3
mapped
	cmp.w sections.SectionSlot.Target(a1), d4
	bne.w advance
	move.l sections.SectionSlot.Start(a1), d0
	add.l sections.SectionSlot.Limit(a1), d0
	bcs.w bad
	cmp.l d2, d0
	bls.w advance
	move.l d0, d2
advance
	adda.w #sections.SLOT_BYTES, a1
	cmpa.l a3, a1
	blo.w mapped
	cmp.l d3, d2
	bhi.w bad
	sub.l d1, d2
	bcs.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d4/a0-a3
	tst.l d0
	rts
	.bend  ; sectionData

; Adapt selected completed section geometry into bounded transport spans.
; A0=sections,A1=u16 slots,D0=count,D1=payload bytes,A2=destination with space for sections.SLOT_COUNT Spans,
; A3=validated flat options. D0/status,D1=span count,D2=PRG default load.
; Actual placements are validated first; only then are concat addresses changed
; to output offsets. No payload is copied. Other registers/pointers preserved.
spans	.block
	movem.l d3-d7/a0-a6, -(sp)
	suba.w #SPAN_WORK_BYTES, sp
	move.l d0, SpanWork.Count(sp)
	move.l a2, SpanWork.Spans(sp)
	move.l a3, SpanWork.Options(sp)
	move.l d1, d7
	move.l d0, d6
	beq.w bad
	cmpi.l #sections.SLOT_COUNT, d6
	bhi.w bad
	movea.l a0, a6
	movea.l a2, a5
	movea.l a1, a4
	tst.w sections.State.PlaceReady(a6)
	beq.w bad
fragment
	moveq #0, d0
	move.w (a4)+, d0
	cmpi.w #sections.SLOT_COUNT, d0
	bhs.w bad
	; A placed section may have an empty initialized payload, including BSS.
	move.l d0, d3
	movea.l a6, a0
	jsr placement.hasPlace
	bne.w bad
	move.l d3, d0
	move.l d0, d1
	addq.w #1, d1
	mulu.w #sections.SLOT_BYTES, d0
	lea sections.SLOTS(a6), a0
	adda.l d0, a0
	tst.w sections.SectionSlot.Seen(a0)
	beq.w bad
	tst.w sections.SectionSlot.Target(a0)
	bne.w bad
	move.l sections.SectionSlot.Origin(a0), records.Span.Address(a5)
	move.l d3, d0
	move.l d7, d1
	movea.l a6, a0
	bsr.w sectionData
	bne.w bad
	move.l d1, records.Span.Offset(a5)
	move.l d2, records.Span.Bytes(a5)
	adda.w #records.SPAN_BYTES, a5
	subq.l #1, d6
	bne.w fragment
	; Stable sort by placed base, independent of declaration/selection order.
	move.l SpanWork.Count(sp), d6
sortPass
	movea.l SpanWork.Spans(sp), a0
	move.l SpanWork.Count(sp), d5
	subq.l #1, d5
	beq.w sorted
sortPair
	move.l records.Span.Address(a0), d0
	cmp.l records.Span.Address+records.SPAN_BYTES(a0), d0
	bls.w nextPair
	.for field in {0, 4, 8}
	move.l field(a0), d0
	move.l field+records.SPAN_BYTES(a0), d1
	move.l d1, field(a0)
	move.l d0, field+records.SPAN_BYTES(a0)
	.endfor
nextPair
	adda.w #records.SPAN_BYTES, a0
	subq.l #1, d5
	bne.w sortPair
	subq.l #1, d6
	bne.w sortPass
sorted
	movea.l SpanWork.Spans(sp), a0
	movea.l a0, a1
	movea.l SpanWork.Options(sp), a3
	move.l records.Span.Address(a0), d2  ; empty-only PRG fallback
	move.l SpanWork.Count(sp), d6
	moveq #0, d4  ; initialized count
	moveq #0, d5  ; concatenated extent
	moveq #0, d7  ; previous inclusive end
selected
	move.l records.Span.Bytes(a0), d1
	beq.w nextSelected
	move.l records.Span.Address(a0), d0
	tst.l d4
	bne.w continuation
	move.l d0, d2
	bra.w extent
continuation
	btst #1, source.FlatOutputOptions.Flags+1(a3)
	bne.w extent
	btst #0, source.FlatOutputOptions.Flags+1(a3)
	beq.w extent
	addq.l #1, d7
	bcs.w bad
	cmp.l d0, d7
	bne.w bad
extent
	move.l d0, d7
	add.l d1, d7
	subq.l #1, d7
	; An inclusive end at ffffffff is valid for image/concat, but default
	; contiguous follows Rust's checked exclusive-end arithmetic.
	move.l d1, d3
	subq.l #1, d3
	add.l d0, d3
	bcs.w bad
	btst #1, source.FlatOutputOptions.Flags+1(a3)
	beq.w concatenate
	cmp.l source.FlatOutputOptions.Start(a3), d0
	blo.w bad
	cmp.l source.FlatOutputOptions.End(a3), d3
	bhi.w bad
	bra.w copy
concatenate
	btst #0, source.FlatOutputOptions.Flags+1(a3)
	beq.w offset
	cmpi.l #$ffffffff, d3
	beq.w bad
offset
	move.l d5, d0
copy
	move.l d0, records.Span.Address(a1)
	move.l d1, records.Span.Bytes(a1)
	move.l records.Span.Offset(a0), records.Span.Offset(a1)
	add.l d1, d5
	bcs.w bad
	addq.l #1, d4
	adda.w #records.SPAN_BYTES, a1
nextSelected
	adda.w #records.SPAN_BYTES, a0
	subq.l #1, d6
	bne.w selected
	move.l d4, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #SPAN_WORK_BYTES, sp
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; spans
	.endsection
	.endmodule
