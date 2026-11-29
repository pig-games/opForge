; Serialize a semantic output draft through the existing section-slot owner.
; Included by prepare.sections; publication changes neither state nor record
; until all sizes, selection order and opaque expression framing are valid.

	.priv
OutputRecordWork	.struct
Destination	.long ?
SectionState	.long ?
StagedState	.long ?
Capacity	.long ?
Bytes	.long ?
InnerBytes	.long ?
WrapperBytes	.long ?
Slots	.res source.SECTION_CAPACITY*2
Record	.res source.MAX_LINE
.endstruct
OUTPUT_RECORD_WORK_BYTES = (OutputRecordWork.Record+source.MAX_LINE+3)&$fffffffc

; A0=normalized record,A1=scope,A2=staged State,A3=owned Draft,
; D1=actual State; only the logical prefix publishes after validation.
; D0=destination capacity. D0/CCR=status; other registers preserved.
; Draft and destination are disjoint. Labels retain their ordinary declaration
; prefix; the assembly statement owner executes them at the selected position.
writeOutputDraft	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #OUTPUT_RECORD_WORK_BYTES, sp
	movea.l a3, a5
	movea.l sp, a3
	move.l a0, OutputRecordWork.Destination(a3)
	move.l d1, OutputRecordWork.SectionState(a3)
	move.l a2, OutputRecordWork.StagedState(a3)
	move.l d0, OutputRecordWork.Capacity(a3)
	movea.l a1, a6
	clr.l OutputRecordWork.WrapperBytes(a3)
	cmpi.l #source.RECORD_HEADER_BYTES+5, d0
	blo.w bad
	moveq #0, d1
	move.b source.RecordHeader.Length(a0), d1
	addq.l #1, d1
	cmp.l d0, d1
	bhi.w bad
	cmpi.l #source.RECORD_HEADER_BYTES+5, d1
	blo.w bad
	cmpi.b #7, source.RECORD_HEADER_BYTES(a0)
	beq.w sourceReady
	cmpi.l #source.RECORD_HEADER_BYTES+10, d1
	blo.w bad
	cmpi.b #1, source.RECORD_HEADER_BYTES(a0)
	bhi.w bad
	tst.b source.RECORD_HEADER_BYTES+source.NameToken.Qualifier(a0)
	bne.w bad
	cmpi.b #source.TOKEN_LABEL_DECLARATION, source.RECORD_HEADER_BYTES+source.NAME_TOKEN_BYTES(a0)
	bne.w bad
	cmpi.b #7, source.RECORD_HEADER_BYTES+source.NAME_TOKEN_BYTES+1(a0)
	bne.w bad
	move.l #source.LABELED_OUTPUT_PREFIX_BYTES, OutputRecordWork.WrapperBytes(a3)
sourceReady
	moveq #0, d5
	move.w outputMetadata.Draft.Format(a5), d5
	cmpi.w #source.OUTPUT_FORMAT_MAP, d5
	beq.w formatReady
	cmpi.w #source.OUTPUT_FORMAT_EXPORT_SECTIONS, d5
	beq.w formatReady
	cmpi.w #1, d5
	blo.w bad
	cmpi.w #3, d5
	bhi.w bad
formatReady
	moveq #0, d7
	move.w outputMetadata.Draft.SectionCount(a5), d7
	cmpi.w #source.OUTPUT_FORMAT_MAP, d5
	beq.w noSelection
	cmpi.w #source.OUTPUT_FORMAT_EXPORT_SECTIONS, d5
	beq.w noSelection
	tst.w d7
	beq.w bad
	cmpi.w #source.SECTION_CAPACITY, d7
	bhi.w bad
	cmpi.w #2, d5
	bne.w pathSize
	cmpi.w #source.HUNK_OUTPUT_CAPACITY, d7
	bhi.w bad
	bra.w pathSize
noSelection
	tst.w d7
	bne.w bad
pathSize
	moveq #0, d4
	move.w outputMetadata.Draft.PathBytes(a5), d4
	beq.w bad
	cmpi.w #255, d4
	bhi.w bad
	moveq #0, d1
	move.w outputMetadata.Draft.FillBytes(a5), d1
	cmpi.w #255, d1
	bhi.w bad
	moveq #0, d2
	move.w outputMetadata.Draft.LoadBytes(a5), d2
	cmpi.w #255, d2
	bhi.w bad
	add.l d2, d1
	cmpi.w #source.OUTPUT_FORMAT_EXPORT_SECTIONS, d5
	beq.w exportSize
	cmpi.w #source.OUTPUT_FORMAT_MAP, d5
	bne.w selectedSize
	cmpi.w #source.MAP_SYMBOLS_PUBLIC, outputMetadata.Draft.Mode(a5)
	bhi.w bad
	moveq #source.MAP_OUTPUT_PREFIX_BYTES, d0
	bra.w metadataSize
exportSize
	cmpi.w #source.EXPORT_SECTIONS_BSS, outputMetadata.Draft.Mode(a5)
	bhi.w bad
	moveq #source.EXPORT_SECTIONS_OUTPUT_PREFIX_BYTES, d0
metadataSize
	tst.l d1
	bne.w bad
	add.l d4, d0
	bra.w sizeReady
selectedSize
	move.l d7, d0
	add.l d0, d0
	add.l d4, d0
	addq.l #source.OUTPUT_PREFIX_BYTES+2, d0
	cmpi.w #2, d5
	bne.w flatSize
	tst.l d1
	bne.w bad
	bra.w sizeReady
flatSize
	addi.l #source.FLAT_OUTPUT_OPTION_BYTES, d0
	tst.l d1
	beq.w sizeReady
	addq.l #2, d0
	add.l d1, d0
sizeReady
	move.l d0, OutputRecordWork.InnerBytes(a3)
	add.l OutputRecordWork.WrapperBytes(a3), d0
	cmpi.l #source.MAX_LINE, d0
	bhi.w bad
	cmp.l OutputRecordWork.Capacity(a3), d0
	bhi.w bad
	move.l d0, OutputRecordWork.Bytes(a3)
	; Reuse slot() against a staged owner. Its ordinary reference allocation is
	; committed together with the successful descriptor, including first Hunk order.
	movea.l OutputRecordWork.StagedState(a3), a4
	cmpi.w #source.OUTPUT_FORMAT_EXPORT_SECTIONS, d5
	bne.w mapRequested
	ori.w #GEOMETRY_NAMES, State.GeometryRequests(a4)
	bra.w build
mapRequested
	cmpi.w #source.OUTPUT_FORMAT_MAP, d5
	bne.w selectStart
	ori.w #GEOMETRY_NAMES, State.GeometryRequests(a4)
	tst.w outputMetadata.Draft.Mode(a5)
	beq.w build
	ori.w #1<<MAP_SYMBOLS_BIT, State.GeometryRequests(a4)
	bra.w build
selectStart
	cmpi.w #source.HUNK_LIBRARY_FORMAT, outputMetadata.Draft.Mode(a5)
	beq.w libraryRequests
	cmpi.w #source.HUNK_LIBRARY_SECTIONS, outputMetadata.Draft.Mode(a5)
	bne.w lineInfo
libraryRequests
	ori.w #GEOMETRY_NAMES+(1<<MAP_SYMBOLS_BIT)+(1<<HUNK_LIBRARY_ROOTS_BIT), State.GeometryRequests(a4)
	bra.w beginSelection
lineInfo
	tst.w outputMetadata.Draft.Mode(a5)
	beq.w beginSelection
	ori.w #1<<HUNK_LINES_BIT, State.GeometryRequests(a4)
	cmpi.w #source.HUNK_DEBUG_FULL, outputMetadata.Draft.Mode(a5)
	bne.w beginSelection
	ori.w #1<<HUNK_SYMBOLS_BIT, State.GeometryRequests(a4)
beginSelection
	moveq #0, d6
	moveq #0, d4
selectSection
	move.l d4, d0
	add.l d0, d0
	lea outputMetadata.Draft.Sections(a5), a0
	moveq #0, d1
	move.w 0(a0, d0.w), d1
	move.l d1, d0
	cmp.w State.SlotCount(a4), d0
	bhs.w bad
	cmpi.w #2, d5
	bne.w deferredSection
	btst d0, d6
	bne.w bad
	bset d0, d6
	bra.w storeSection
deferredSection
	move.l d1, d0
storeSection
	move.l d4, d1
	add.l d1, d1
	lea OutputRecordWork.Slots(a3), a0
	move.w d0, 0(a0, d1.w)
	addq.w #1, d4
	cmp.w d7, d4
	blo.w selectSection
	cmpi.w #2, d5
	bne.w build
	lea OUTPUT_SLOTS(a4), a1
	tst.w State.OutputSeen(a4)
	beq.w firstHunk
	cmp.w State.OutputCount(a4), d7
	bne.w bad
	moveq #0, d4
sameOrder
	move.l d4, d0
	add.l d0, d0
	lea OutputRecordWork.Slots(a3), a0
	move.w 0(a0, d0.w), d1
	cmp.b 0(a1, d4.w), d1
	bne.w bad
	addq.w #1, d4
	cmp.w d7, d4
	blo.w sameOrder
	bra.w build
firstHunk
	move.w d7, State.OutputCount(a4)
	move.w #1, State.OutputSeen(a4)
	move.l d6, State.Selected(a4)
	moveq #0, d4
storeOrder
	move.l d4, d0
	add.l d0, d0
	lea OutputRecordWork.Slots(a3), a0
	move.w 0(a0, d0.w), d1
	move.b d1, 0(a1, d4.w)
	addq.w #1, d4
	cmp.w d7, d4
	blo.w storeOrder
build
	lea OutputRecordWork.Record(a3), a1
	tst.l OutputRecordWork.WrapperBytes(a3)
	beq.w inner
	movea.l OutputRecordWork.Destination(a3), a0
	moveq #source.RECORD_HEADER_BYTES, d0
	bsr.w copyOutputBytes
	move.b #source.LAYOUT_LABELED_OUTPUT, (a1)+
	moveq #source.NAME_TOKEN_BYTES+1, d0
	bsr.w copyOutputBytes
	move.l OutputRecordWork.Bytes(a3), d0
	subq.l #1, d0
	move.b d0, OutputRecordWork.Record+source.RecordHeader.Length(a3)
	move.b #source.FLAG_LAYOUT, OutputRecordWork.Record+source.RecordHeader.Flags(a3)
inner
	movea.l a1, a4
	movea.l OutputRecordWork.Destination(a3), a0
	moveq #source.RECORD_HEADER_BYTES, d0
	bsr.w copyOutputBytes
	move.l OutputRecordWork.InnerBytes(a3), d0
	subq.l #1, d0
	move.b d0, source.RecordHeader.Length(a4)
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a4)
	moveq #source.LAYOUT_EXPORT_SECTIONS, d0
	cmpi.w #source.OUTPUT_FORMAT_EXPORT_SECTIONS, d5
	beq.w metadataHeader
	cmpi.w #source.OUTPUT_FORMAT_MAP, d5
	bne.w selectedHeader
	moveq #source.LAYOUT_MAP_OUTPUT, d0
metadataHeader
	move.b d0, (a1)+
	move.w outputMetadata.Draft.Mode(a5), d0
	move.b d0, (a1)+
	bra.w path
selectedHeader
	moveq #source.LAYOUT_HUNK_OUTPUT, d0
	cmpi.w #2, d5
	beq.w header
	moveq #source.LAYOUT_FLAT_OUTPUT, d0
	move.w outputMetadata.Draft.FillBytes(a5), d1
	or.w outputMetadata.Draft.LoadBytes(a5), d1
	beq.w header
	moveq #source.LAYOUT_OUTPUT_EXPRESSION, d0
header
	move.b d0, (a1)+
	move.b d7, (a1)+
	lea OutputRecordWork.Slots(a3), a0
	move.l d7, d0
	add.l d0, d0
	bsr.w copyOutputBytes
	cmpi.w #2, d5
	bne.w flatHeader
	move.w outputMetadata.Draft.Mode(a5), d0
	bne.w hunkFormat
	move.l d5, d0
hunkFormat
	move.b d0, (a1)+
	bra.w path
flatHeader
	move.b d5, (a1)+
	lea outputMetadata.Draft.Options(a5), a0
	moveq #source.FLAT_OUTPUT_OPTION_BYTES, d0
	bsr.w copyOutputBytes
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.LayoutRecord.Opcode(a4)
	bne.w path
	move.w outputMetadata.Draft.FillBytes(a5), d0
	move.b d0, (a1)+
	move.w outputMetadata.Draft.LoadBytes(a5), d0
	move.b d0, (a1)+
path
	moveq #0, d0
	move.w outputMetadata.Draft.PathBytes(a5), d0
	move.b d0, (a1)+
	lea outputMetadata.Draft.Path(a5), a0
	bsr.w copyOutputBytes
	lea outputMetadata.Draft.Fill(a5), a0
	moveq #0, d0
	move.w outputMetadata.Draft.FillBytes(a5), d0
	bsr.w copyOutputBytes
	lea outputMetadata.Draft.Load(a5), a0
	moveq #0, d0
	move.w outputMetadata.Draft.LoadBytes(a5), d0
	bsr.w copyOutputBytes
	cmpi.b #source.LAYOUT_OUTPUT_EXPRESSION, source.LayoutRecord.Opcode(a4)
	bne.w validateLabel
	movea.l a4, a0
	jsr payloads.outputExpressions
	bne.w bad
validateLabel
	tst.l OutputRecordWork.WrapperBytes(a3)
	beq.w publish
	lea OutputRecordWork.Record(a3), a0
	jsr payloads.outputLabel
	bne.w bad
publish
	movea.l OutputRecordWork.StagedState(a3), a0
	movea.l OutputRecordWork.SectionState(a3), a1
	bsr.w publishNamesState
	lea OutputRecordWork.Record(a3), a0
	movea.l OutputRecordWork.Destination(a3), a1
	move.l OutputRecordWork.Bytes(a3), d0
	bsr.w copyOutputBytes
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #OUTPUT_RECORD_WORK_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; writeOutputDraft

; Copy D0 bounded bytes. A0/A1 advance and D0 becomes zero; others unchanged.
copyOutputBytes	.block
	tst.l d0
	beq.w done
next
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w next
done
	rts
	.bend  ; copyOutputBytes
	.pub
