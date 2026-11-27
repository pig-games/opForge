; @opforge-owner: opforge.assembler.output.artifacts
; Hunk section selection, relocation adaptation and bounded file output.
; Stream validated Hunk parts through the shared transport. Metadata uses one
; reusable 4 KiB buffer; payloads borrow the completed assembly output directly.
; D0/CCR=status. No section, fixup or transport ownership is transferred.
writeHunk	.block
	bsr.w reserveStream
	bne.w bad
	lea State.HunkStream(a6), a1
	lea State.HunkFrame(a6), a2
	move.l a2, hunk_stream.Frame.Source(a1)
	move.l memory.Block.Pointer(a0), hunk_stream.Frame.Buffer(a1)
	move.l #STREAM_BYTES, hunk_stream.Frame.Capacity(a1)
	cmpi.w #source.HUNK_LIBRARY_FORMAT, State.SelectedHunkMode(a6)
	beq.w library
	cmpi.w #source.HUNK_LIBRARY_SECTIONS, State.SelectedHunkMode(a6)
	bne.w executable
library
	move.l State.Options+Request.Libraries(a6), d0
	beq.w libraryIndex
	movea.l d0, a0
	tst.l linklib.State.Records+memory.Block.Used(a0)
	bne.w bad
libraryIndex
	bsr.w collectLibraryIndex
	bne.w bad
	lea State.HunkStream(a6), a0
	movea.l State.HunkLibraryIndex+memory.Block.Pointer(a6), a1
	move.l State.HunkLibraryIndex+memory.Block.Used(a6), d1
	jsr hunk_stream.beginLibrary
	bra.w started
executable
	move.l State.Options+Request.Libraries(a6), d0
	beq.w beginExecutable
	movea.l d0, a1
	tst.l linklib.State.Records+memory.Block.Used(a1)
	beq.w beginExecutable
	lea State.HunkLink(a6), a0
	lea State.HunkFrame(a6), a2
	movea.l State.Options+Request.Relocs(a6), a3
	lea State.SlotToPart(a6), a4
	movea.l State.Options+Request.DosBase(a6), a5
	jsr linkSession.build
	bne.w bad
	move.l a1, State.HunkStream+hunk_stream.Frame.Source(a6)
beginExecutable
	lea State.HunkStream(a6), a0
	jsr hunk_stream.begin
started
	bne.w bad
	lea State.OutputWrite(a6), a0
	move.l State.SelectedOutputPath(a6), output_io.Frame.Path(a0)
	clr.l output_io.Frame.PrefixBytes(a0)
	move.l #hunk_stream.next, output_io.Frame.Generator(a0)
	lea State.HunkStream(a6), a2
	move.l a2, output_io.Frame.Context(a0)
	bsr.w transport
	rts
bad
	moveq #1, d0
	rts
	.bend  ; writeHunk

; Build selected native Hunk sections from numeric assembly metadata.
; The flat path keeps its existing write buffer. A Hunk selection borrows its
; parts until writeSelected consumes it. D0/CCR=status.
selectOutput	.block
	movem.l d1-d7/a0-a6, -(sp)
	clr.w State.HunkSelected(a6)
	movea.l State.Options+Request.Assembly(a6), a5
	move.l assembly.Frame.Used(a5), State.WriteBytes(a6)
	movea.l State.Options+Request.Data(a6), a0
	move.l memory.Block.Pointer(a0), State.WritePointer(a6)
	movea.l assembly.Frame.Sections(a5), a5
	cmpi.w #1, State.SelectedOutputKind(a6)
	beq.w requireFlat
	cmpi.w #output_plan.HUNK, State.SelectedOutputKind(a6)
	bne.w sourceFormat
	; CLI Hunk output still needs the source-owned section selection.
	; Mapped flat geometry must not silently provide an implicit selection.
	tst.w sections.State.OutputSeen(a5)
	beq.w badSelect
	cmpi.w #sections.SECTION_MODE, sections.State.Mode(a5)
	bne.w badSelect
	bra.w sourceFormat
requireFlat
	; Fragment geometry alone does not choose a Hunk artifact. Without a
	; source Hunk descriptor, BIN uses addressed spans over the retained buffer.
	tst.w sections.State.OutputSeen(a5)
	bne.w badSelect
	bra.w selected
sourceFormat
	cmpi.w #sections.SECTION_MODE, sections.State.Mode(a5)
	bne.w selected
	lea State.HunkParts(a6), a4
	lea State.HunkFrame(a6), a1
	clr.l hunk.Frame.Count(a1)
	lea State.SlotToPart(a6), a1
	moveq #sections.SLOT_COUNT-1, d0
clearPartMap
	move.b #$ff, (a1)+
	dbra d0, clearPartMap
	moveq #0, d7
	move.w sections.State.OrderCount(a5), d6
	lea sections.ORDER(a5), a3
part
	tst.w d6
	beq.w serialize
	moveq #0, d0
	move.b (a3)+, d0
	move.l d0, d4
	mulu.w #sections.SLOT_BYTES, d0
	lea sections.SLOTS(a5), a2
	adda.l d0, a2
	moveq #0, d1
	move.w sections.SectionSlot.Kind(a2), d1
	move.l sections.SectionSlot.Used(a2), d2
	cmpi.w #source.HUNK_LIBRARY_FORMAT, State.SelectedHunkMode(a6)
	beq.w libraryPart
	cmpi.w #source.HUNK_LIBRARY_SECTIONS, State.SelectedHunkMode(a6)
	bne.w skipEmpty
libraryPart
	cmpi.l #4, sections.SectionSlot.Align(a2)
	bhi.w badSelect
	bra.w keepPart
skipEmpty
	cmpi.w #3, d1
	beq.w keepPart
	tst.l d2
	beq.w nextPart
keepPart
	cmpi.l #hunk.MAX_SEGMENTS, d7
	bhs.w badSelect
	lea State.SlotToPart(a6), a1
	move.b d7, 0(a1, d4.w)
	lea State.PartSlots(a6), a1
	move.b d4, 0(a1, d7.w)
	move.w d1, hunk.Part.Kind(a4)
	clr.w hunk.Part.Reserved(a4)
	clr.l hunk.Part.Data(a4)
	move.l d2, hunk.Part.Used(a4)
	move.l sections.SectionSlot.Allocation(a2), hunk.Part.Size(a4)
	clr.l hunk.Part.Fixups(a4)
	clr.l hunk.Part.FixupCount(a4)
	clr.l hunk.Part.DebugBytes(a4)
	cmpi.w #3, d1
	beq.w partReady
	move.l sections.SectionSlot.Start(a2), d0
	add.l d2, d0
	bcs.w badSelect
	cmp.l State.WriteBytes(a6), d0
	bhi.w badSelect
	move.l memory.Block.Pointer(a0), d0
	add.l sections.SectionSlot.Start(a2), d0
	bcs.w badSelect
	move.l d0, hunk.Part.Data(a4)
partReady
	adda.w #hunk.SEGMENT_BYTES, a4
	addq.l #1, d7
nextPart
	subq.w #1, d6
	bra.w part
serialize
	bsr.w collectRelocs
	bne.w badSelect
	tst.w State.SelectedHunkMode(a6)
	beq.w frame
	cmpi.w #source.HUNK_LIBRARY_FORMAT, State.SelectedHunkMode(a6)
	beq.w frame
	cmpi.w #source.HUNK_LIBRARY_SECTIONS, State.SelectedHunkMode(a6)
	beq.w frame
	bsr.w collectHunkInfo
	bne.w badSelect
frame
	lea State.HunkFrame(a6), a0
	lea State.HunkParts(a6), a2
	move.l a2, hunk.Frame.Segments(a0)
	move.l d7, hunk.Frame.Count(a0)
	move.w #1, State.HunkSelected(a6)
selected
	moveq #0, d0
	bra.w selectDone
badSelect
	moveq #1, d0
selectDone
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; selectOutput

; Convert slot-number relocation records to emitted Hunk indices. Output parts
; stay in selected order; each part's fixups are contiguous and offset-ordered.
collectRelocs	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l State.Options+Request.Relocs(a6), a0
	move.l memory.Block.Used(a0), d0
	cmpi.l #65535*assembly.OUTPUT_RELOC_BYTES, d0
	bhi.w bad
	divu.w #assembly.OUTPUT_RELOC_BYTES, d0
	move.l d0, d1
	swap d1
	tst.w d1
	bne.w bad
	moveq #0, d1
	move.w d0, d1
	mulu.w #hunk.FIXUP_BYTES, d1
	move.l d1, d0
	lea State.HunkRelocs(a6), a0
	jsr memory.reserve
	bne.w bad
	clr.l memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a5
	move.l d7, d6
	moveq #0, d4
part
	cmp.l d6, d4
	bhs.w doneParts
	move.l d4, d0
	mulu.w #hunk.SEGMENT_BYTES, d0
	lea State.HunkParts(a6), a4
	adda.l d0, a4
	clr.l hunk.Part.FixupCount(a4)
	move.l a5, hunk.Part.Fixups(a4)
	lea State.PartSlots(a6), a0
	moveq #0, d3
	move.b 0(a0, d4.w), d3
	movea.l State.Options+Request.Relocs(a6), a0
	movea.l memory.Block.Pointer(a0), a3
	move.l memory.Block.Used(a0), d5
	moveq #0, d2  ; previous accepted offset
	moveq #0, d7  ; a mapped or reopened fragment may arrive out of offset order
record
	tst.l d5
	beq.w nextPart
	cmpi.l #assembly.OUTPUT_RELOC_BYTES, d5
	blo.w bad
	cmp.b assembly.OutputReloc.Source(a3), d3
	bne.w skipRecord
	btst #assembly.OUTPUT_RELOC_FLAT_ONLY_BIT, assembly.OutputReloc.Flags+1(a3)
	bne.w skipRecord
	moveq #0, d0
	move.b assembly.OutputReloc.Target(a3), d0
	cmpi.w #source.LINKLIB_FIRST_TARGET, d0
	bhs.w skipRecord
	cmpi.l #sections.SLOT_COUNT, d0
	bhs.w bad
	lea State.SlotToPart(a6), a0
	moveq #0, d1
	move.b 0(a0, d0.w), d1
	cmpi.w #$ff, d1
	beq.w bad
	move.l d1, hunk.Reloc.Target(a5)
	move.l assembly.OutputReloc.Offset(a3), d0
	cmp.l d2, d0
	bhs.w ordered
	moveq #1, d7
ordered
	move.l d0, d2
	move.l d0, hunk.Reloc.Offset(a5)
	addq.l #1, hunk.Part.FixupCount(a4)
	adda.w #hunk.FIXUP_BYTES, a5
skipRecord
	adda.w #assembly.OUTPUT_RELOC_BYTES, a3
	subi.l #assembly.OUTPUT_RELOC_BYTES, d5
	bra.w record
nextPart
	tst.l d7
	beq.w advancePart
	movea.l hunk.Part.Fixups(a4), a0
	move.l hunk.Part.FixupCount(a4), d0
	jsr ordinalSort.sortLongPairsBySecond
	bne.w bad
advancePart
	addq.l #1, d4
	bra.w part
doneParts
	lea State.HunkRelocs(a6), a0
	move.l a5, d0
	sub.l memory.Block.Pointer(a0), d0
	move.l d0, memory.Block.Used(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; collectRelocs

; A6=State, D7=number of emitted parts. Build opt-in debugger records
; after placement. Borrowed per-part pointers are installed after growth ends.
; D0/CCR=status, other registers preserved.
collectHunkInfo	.block
	movem.l d1-d7/a0-a5, -(sp)
	cmpi.w #source.HUNK_DEBUG_FULL, State.SelectedHunkMode(a6)
	bne.w encode
	tst.w State.HunkSymbolsReady(a6)
	bne.w encode
	moveq #0, d0
	bsr.w appendHunkSymbols
	bne.w done
	move.w #1, State.HunkSymbolsReady(a6)
encode
	lea State.HunkDebugBytes(a6), a5
	clr.l memory.Block.Used(a5)
	lea State.HunkParts(a6), a4
	lea State.PartSlots(a6), a3
	move.l d7, d6
	beq.w good
part
	move.l memory.Block.Used(a5), d4
	lea State.HunkDebugRows(a6), a0
	movea.l a5, a1
	moveq #0, d0
	move.b (a3)+, d0
	moveq #0, d1
	move.w State.SelectedHunkMode(a6), d1
	jsr hunkInfo.encode
	bne.w done
	move.l d4, hunk.Part.DebugData(a4)
	move.l memory.Block.Used(a5), d0
	sub.l d4, d0
	move.l d0, hunk.Part.DebugBytes(a4)
	adda.w #hunk.SEGMENT_BYTES, a4
	subq.l #1, d6
	bne.w part
	lea State.HunkParts(a6), a4
	move.l d7, d6
	move.l memory.Block.Pointer(a5), d0
resolve
	add.l d0, hunk.Part.DebugData(a4)
	adda.w #hunk.SEGMENT_BYTES, a4
	subq.l #1, d6
	bne.w resolve
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; collectHunkInfo

; Use existing final declaration occurrences. An address label anchors itself;
; scalar values, aliases and ambient addresses have no Hunk symbol record.
; A6=State,D0=0 for debugger symbols, nonzero for public library labels.
; D0/CCR=status; other registers preserved.
appendHunkSymbols	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l d0, d5
	movea.l State.Options+Request.SymbolRows(a6), a5
	move.l a5, d0
	beq.w bad
	movea.l a5, a0
	jsr symbolRows.count
	move.l d0, d7
	moveq #0, d6
	movea.l State.Options+Request.Assembly(a6), a4
	movea.l assembly.Frame.Sections(a4), a4
	lea sections.SLOTS(a4), a4
next
	cmp.l d7, d6
	beq.w good
	movea.l a5, a0
	move.l d6, d1
	jsr symbolRows.raw
	bne.w bad
	tst.l d5
	beq.w addressLabel
	btst #symbolRows.PUBLIC_BIT, symbolRows.Row.Flags+3(a1)
	beq.w advance
addressLabel
	move.l symbolRows.Row.Id(a1), d0
	cmp.l symbolRows.Row.AnchorId(a1), d0
	bne.w advance
	move.l symbolRows.Row.Fragment(a1), d0
	beq.w advance
	subq.l #1, d0
	cmpi.l #sections.SLOT_COUNT, d0
	bhs.w bad
	move.l d0, d4
	mulu.w #sections.SLOT_BYTES, d4
	lea 0(a4, d4.l), a3
	move.l symbolRows.Row.Value(a1), d3
	sub.l sections.SectionSlot.Origin(a3), d3
	bcs.w bad
	moveq #0, d4
	move.w sections.SectionSlot.Target(a3), d4
	beq.w symbol
	move.l d4, d0
	subq.l #1, d0
symbol
	move.l symbolRows.Row.NameBytes(a1), d1
	movea.l a2, a1
	moveq #0, d2
	lea State.HunkDebugRows(a6), a0
	tst.l d5
	beq.w append
	lea State.SlotToPart(a6), a3
	moveq #0, d4
	move.b 0(a3, d0.w), d4
	cmpi.w #$ff, d4
	beq.w advance
	move.l d4, d0
	lea State.HunkLibraryRows(a6), a0
append
	jsr hunkInfo.append
	bne.w done
advance
	addq.l #1, d6
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; appendHunkSymbols

; A6=artifact State. Build a bounded archive index from selected layout views.
; D0/CCR=status; other registers preserved.
collectLibraryIndex	.block
	movem.l d1-d7/a0-a5, -(sp)
	lea -hunk.MAX_SEGMENTS*8(sp), sp
	clr.l State.HunkLibraryRows+memory.Block.Used(a6)
	clr.l State.HunkLibraryIndex+memory.Block.Used(a6)
	moveq #1, d0
	bsr.w appendHunkSymbols
	bne.w done
	movea.l sp, a4
	lea State.PartSlots(a6), a5
	move.l State.HunkFrame+hunk.Frame.Count(a6), d7
	beq.w bad
names
	moveq #0, d0
	move.b (a5)+, d0
	mulu.w #geometryNames.ROW_BYTES, d0
	lea State.GeometryNames+geometryNames.Snapshot.Rows(a6), a1
	adda.l d0, a1
	lea State.GeometryNames+geometryNames.Snapshot.Bank(a6), a0
	jsr geometryNames.view
	bne.w done
	move.l a0, (a4)+
	move.l d1, (a4)+
	subq.l #1, d7
	bne.w names
	movea.l State.SelectedOutputPath(a6), a4
	movea.l a4, a5
basename
	move.b (a5)+, d0
	beq.w extent
	cmpi.b #':', d0
	beq.w separator
	cmpi.b #'/', d0
	beq.w separator
	cmpi.b #92, d0
	bne.w basename
separator
	movea.l a5, a4
	bra.w basename
extent
	move.l a5, d1
	sub.l a4, d1
	subq.l #1, d1
	lea State.HunkLibraryIndex(a6), a0
	lea State.HunkFrame(a6), a1
	lea State.HunkLibraryRows(a6), a2
	movea.l sp, a3
	moveq #0, d2
	cmpi.w #source.HUNK_LIBRARY_SECTIONS, State.SelectedHunkMode(a6)
	bne.w indexMode
	moveq #1, d2
indexMode
	lea State.HunkDebugBytes(a6), a5
	jsr hunkLibrary.build
	bra.w done
bad
	moveq #1, d0
done
	lea hunk.MAX_SEGMENTS*8(sp), sp
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; collectLibraryIndex
