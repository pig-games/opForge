; @opforge-owner: opforge.assembler.output.artifacts
ListingView	.struct
Source	.long ?
Geometry	.long ?
Symbols	.long ?
SymbolCount	.long ?
Total	.long ?
Warnings	.long ?
WarningOffset	.long ?
WarningEnd	.long ?
WarningContext	.long ?
ContextNext	.long ?
ContextEnd	.long ?
ContextBase	.long ?  ; negative acquired text index base
WarningNumber	.long ?
Order	.res memory.Block.Used+4
Buffer	.res memory.Block.Used+4
Image	.res record_output.FRAME_BYTES
Phase	.long ?
Index	.long ?
Input	.res listingText.LINE_BYTES
	.endstruct
LISTING_VIEW_BYTES = ListingView.Input+listingText.LINE_BYTES
LIST_LINES = 1
LIST_WARNINGS = 2
LIST_SYMBOLS = 3
LIST_MEMORY = 4
LIST_GENERATED = 5
LIST_DATA_BYTES = 16

; Compose a listing over borrowed source, symbol and sparse-image views.
; Own only one formatted row and a symbol ordinal array during transport.
writeListing	.block
	lea -LISTING_VIEW_BYTES(sp), sp
	movea.l sp, a5
	movea.l a5, a0
	move.w #LISTING_VIEW_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	movea.l State.Options+Request.Assembly(a6), a0
	move.l assembly.Frame.Listing(a0), d0
	beq.w bad
	move.l d0, ListingView.Source(a5)
	lea State.GeometryNames(a6), a1
	move.l a1, ListingView.Geometry(a5)
	move.l assembly.Frame.Warnings(a0), ListingView.Warnings(a5)
	bsr.w reserveStream
	bne.w finish
	lea ListingView.Image(a5), a1
	bsr.w recordView
	movea.l a1, a0
	jsr record_output.beginData
	bne.w finish
	move.l ListingView.Image+record_output.Frame.SpanBytes(a5), d1
	beq.w symbols
	movea.l ListingView.Image+record_output.Frame.Spans(a5), a0
count
	move.l record_output.Span.Bytes(a0), d0
	add.l d0, ListingView.Total(a5)
	bcs.w bad
	adda.w #record_output.SPAN_BYTES, a0
	subi.l #record_output.SPAN_BYTES, d1
	bne.w count
symbols
	move.l State.Options+Request.SymbolRows(a6), d0
	beq.w transportListing
	move.l d0, ListingView.Symbols(a5)
	movea.l d0, a0
	jsr symbolRows.count
	move.l d0, ListingView.SymbolCount(a5)
	beq.w transportListing
	lsl.l #2, d0
	lea ListingView.Order(a5), a0
	jsr memory.reserveExact
	bne.w finish
	movea.l memory.Block.Pointer(a0), a0
	move.l ListingView.SymbolCount(a5), d0
	movea.l a0, a1
	moveq #0, d1
ordinal
	move.l d1, (a1)+
	addq.l #1, d1
	cmp.l d0, d1
	blo.w ordinal
	lea listingSymbolName, a1
	movea.l ListingView.Symbols(a5), a2
	jsr ordinalSort.listingSymbols
	bne.w finish
transportListing
	lea State.OutputWrite(a6), a0
	lea State.MetadataOutput+metadata_output.Frame.ResolvedList(a6), a1
	move.l a1, output_io.Frame.Path(a0)
	lea ListingTitle(pc), a1
	move.l a1, output_io.Frame.Prefix(a0)
	move.l #LISTING_TITLE_BYTES, output_io.Frame.PrefixBytes(a0)
	move.l #listingNext, output_io.Frame.Generator(a0)
	move.l a5, output_io.Frame.Context(a0)
	bsr.w transport
	bra.w finish
bad
	moveq #1, d0
finish
	move.l d0, -(sp)
	lea ListingView.Order(a5), a0
	jsr memory.release
	lea ListingView.Buffer(a5), a0
	jsr memory.release
	move.l (sp)+, d0
	lea LISTING_VIEW_BYTES(sp), sp
	tst.l d0
	rts
	.bend  ; writeListing

; Name leases are borrowed from immutable symbolRows storage through the sort.
listingSymbolName	.block
	movem.l a1-a2, -(sp)
	jsr symbolRows.raw
	bne.w done
	move.l symbolRows.Row.NameBytes(a1), d1
	movea.l a2, a0
done
	movem.l (sp)+, a1-a2
	tst.l d0
	rts
	.bend  ; listingSymbolName

; Same generator ABI as the other completed artifacts.
listingNext	.block
	movem.l d2-d7/a1-a6, -(sp)
	movea.l a0, a5
	move.l ListingView.Phase(a5), d0
	beq.w columns
	cmpi.l #LIST_LINES, d0
	beq.w line
	cmpi.l #LIST_WARNINGS, d0
	beq.w warning
	cmpi.l #LIST_SYMBOLS, d0
	beq.w symbol
	cmpi.l #LIST_MEMORY, d0
	beq.w memoryFooter
	bra.w generated
columns
	addq.l #1, ListingView.Phase(a5)
	lea listingText.Columns, a0
	move.l #listingText.COLUMN_BYTES, d1
	bra.w item
line
	movea.l ListingView.Source(a5), a3
	move.l ListingView.Index(a5), d2
	cmp.l listing.State.Count(a3), d2
	bhs.w summary
	mulu.l #listing.ROW_BYTES, d2
	movea.l listing.State.Rows+memory.Block.Pointer(a3), a4
	adda.l d2, a4
	addq.l #1, ListingView.Index(a5)
	tst.l listing.Row.Number(a4)
	beq.w line  ; private prepared bytes have no printed source row
	move.l listing.Row.WarningEnd(a4), d0
	beq.w ordinaryLine
	move.l listing.Row.WarningStart(a4), d1
	cmp.l d1, d0
	bls.w bad
	move.l d1, ListingView.WarningOffset(a5)
	cmp.l listing.State.Warnings+memory.Block.Used(a3), d0
	bhi.w bad
	move.l d0, ListingView.WarningEnd(a5)
	move.l listing.Row.Context(a4), ListingView.WarningContext(a5)
	beq.w bad  ; missing provenance
	move.l ListingView.WarningContext(a5), ListingView.WarningNumber(a5)
	clr.l ListingView.ContextNext(a5)
	move.l #LIST_WARNINGS, ListingView.Phase(a5)
ordinaryLine
	lea ListingView.Input(a5), a6
	move.l ListingView.Image+record_output.Frame.Buffer(a5), listingText.Line.Source(a6)
	move.l listing.Row.TextBytes(a4), d0
	move.l d0, listingText.Line.SourceBytes(a6)
	beq.w sourceReady
	cmp.l ListingView.Image+record_output.Frame.Capacity(a5), d0
	bhi.w bad
	lea listing.State.Text(a3), a0
	movea.l listingText.Line.Source(a6), a1
	move.l listing.Row.TextOffset(a4), d1
	jsr pages.copy
	bne.w bad
sourceReady
	move.l listing.Row.DataOffset(a4), d0
	move.l listing.Row.DataBytes(a4), d1
	move.l d0, d2
	add.l d1, d2
	bcs.w bad
	cmp.l ListingView.Image+record_output.Frame.DataBytes(a5), d2
	bhi.w bad
	add.l ListingView.Image+record_output.Frame.Data(a5), d0
	move.l d0, listingText.Line.Data(a6)
	move.l d1, listingText.Line.DataBytes(a6)
	move.l listing.Row.Address(a4), listingText.Line.Address(a6)
	move.l listing.Row.Number(a4), listingText.Line.Number(a6)
	move.l listing.Row.Status(a4), listingText.Line.Status(a6)
	move.l listing.Row.Aux(a4), listingText.Line.Aux(a6)
	move.l listing.Row.SectionAfter(a4), d0
	bmi.w sectionReady
	clr.l listingText.Line.SectionBytes(a6)
	tst.l d0
	beq.w sectionReady
	movea.l ListingView.Geometry(a5), a0
	subq.l #1, d0
	moveq #0, d1
	move.w geometryNames.Snapshot.SlotCount(a0), d1
	cmp.l d1, d0
	bhs.w bad
	mulu.w #geometryNames.ROW_BYTES, d0
	lea geometryNames.Snapshot.Rows(a0, d0.w), a1
	lea geometryNames.Snapshot.Bank(a0), a0
	jsr geometryNames.view
	bne.w bad
	move.l a0, listingText.Line.Section(a6)
	move.l d1, listingText.Line.SectionBytes(a6)
sectionReady
	lea listingText.writeLine, a2
	bra.w format
warning
	move.l ListingView.WarningOffset(a5), d0
	cmp.l ListingView.WarningEnd(a5), d0
	bhs.w warningRowsDone
	lea ListingView.Input(a5), a6
	movea.l ListingView.Source(a5), a3
	move.l ListingView.ContextNext(a5), d1
	beq.w startContext
	cmp.l ListingView.ContextEnd(a5), d1
	bhi.w warningMessage
	bra.w contextRow
startContext
	move.l ListingView.WarningContext(a5), d1
	bmi.w startAcquired
	move.l listing.State.Context+memory.Block.Used(a3), d2
	lsr.l #listing.CONTEXT_SHIFT, d2
	cmp.l d2, d1
	bhi.w bad
	bra.w contextBounds
startAcquired
	movea.l a3, a0
	jsr listing.acquiredWindow
	bne.w bad
	neg.l d3
	move.l d3, ListingView.ContextBase(a5)
	move.l d1, ListingView.WarningNumber(a5)
	cmp.l d2, d1
	bhi.w contextMissing
contextBounds
	move.l d1, d3
	addq.l #2, d3
	cmp.l d2, d3
	bls.w contextEnd
	move.l d2, d3
contextEnd
	move.l d3, ListingView.ContextEnd(a5)
	subq.l #2, d1
	cmpi.l #1, d1
	bge.w contextRow
	moveq #1, d1
contextRow
	move.l d1, listingText.DiagnosticLine.Number(a6)
	addq.l #1, d1
	move.l d1, ListingView.ContextNext(a5)
	subq.l #1, d1
	tst.l ListingView.WarningContext(a5)
	bpl.w lookupContext
	move.l ListingView.ContextBase(a5), d0
	sub.l d1, d0
	move.l d0, d1
lookupContext
	movea.l a3, a0
	jsr listing.contextLine
	bne.w bad
	move.l d4, listingText.DiagnosticLine.SourceBytes(a6)
	move.l ListingView.Image+record_output.Frame.Buffer(a5), listingText.DiagnosticLine.Source(a6)
	tst.l d4
	beq.w contextColumn
	cmp.l ListingView.Image+record_output.Frame.Capacity(a5), d4
	bhi.w bad
	lea listing.State.Text(a3), a0
	movea.l listingText.DiagnosticLine.Source(a6), a1
	move.l d3, d1
	move.l d4, d0
	jsr pages.copy
	bne.w bad
contextColumn
	clr.l listingText.DiagnosticLine.Column(a6)
	move.l listingText.DiagnosticLine.Number(a6), d0
	cmp.l ListingView.WarningNumber(a5), d0
	bne.w formatContext
	movea.l listing.State.Warnings+memory.Block.Pointer(a3), a0
	move.l ListingView.WarningOffset(a5), d0
	move.l 0(a0, d0.l), listingText.DiagnosticLine.Column(a6)
	bra.w formatContext
contextMissing
	move.l d1, listingText.DiagnosticLine.Number(a6)
	clr.l listingText.DiagnosticLine.Column(a6)
	move.l #1, ListingView.ContextNext(a5)
	clr.l ListingView.ContextEnd(a5)
	subq.l #1, d1
	cmp.l d2, d1
	beq.w endOfFile
	move.l #ListingUnavailable, listingText.DiagnosticLine.Source(a6)
	move.l #ListingUnavailableEnd-ListingUnavailable, listingText.DiagnosticLine.SourceBytes(a6)
	bra.w formatContext
endOfFile
	move.l #ListingEof, listingText.DiagnosticLine.Source(a6)
	move.l #ListingEofEnd-ListingEof, listingText.DiagnosticLine.SourceBytes(a6)
formatContext
	lea listingText.writeDiagnosticLine, a2
	bra.w format
warningMessage
	movea.l listing.State.Warnings+memory.Block.Pointer(a3), a0
	move.l ListingView.WarningOffset(a5), d0
	adda.l d0, a0
	addi.l #listing.WARNING_BYTES, ListingView.WarningOffset(a5)
	clr.l ListingView.ContextNext(a5)
	move.l listing.Warning.Text(a0), d2
	beq.w byteWarningMessage
	move.l listing.Warning.TextBytes(a0), d3
	move.l d3, d1
	addi.l #ListingWarningPrefixEnd-ListingWarningPrefix+1, d1
	bcs.w bad
	cmp.l ListingView.Image+record_output.Frame.Capacity(a5), d1
	bhi.w bad
	movea.l ListingView.Image+record_output.Frame.Buffer(a5), a0
	movea.l a0, a1
	lea ListingWarningPrefix(pc), a2
	moveq #ListingWarningPrefixEnd-ListingWarningPrefix-1, d0
copyWarningPrefix
	move.b (a2)+, (a1)+
	dbra d0, copyWarningPrefix
	subq.l #1, d2
	movea.l listing.State.WarningText+memory.Block.Pointer(a3), a2
	adda.l d2, a2
copyWarningText
	tst.l d3
	beq.w warningNewline
	move.b (a2)+, (a1)+
	subq.l #1, d3
	bra.w copyWarningText
warningNewline
	move.b #10, (a1)
	bra.w item
byteWarningMessage
	lea ListingByteWarning(pc), a0
	move.l #ListingByteWarningEnd-ListingByteWarning, d1
	bra.w item
warningRowsDone
	move.l #LIST_LINES, ListingView.Phase(a5)
	bra.w line
summary
	lea ListingView.Input(a5), a6
	movea.l ListingView.Source(a5), a0
	move.l listing.State.SourceCount(a0), listingText.Summary.Lines(a6)
	clr.l listingText.Summary.Errors(a6)
	move.l ListingView.Warnings(a5), listingText.Summary.Warnings(a6)
	move.l ListingView.SymbolCount(a5), listingText.Summary.Symbols(a6)
	move.l #LIST_SYMBOLS, ListingView.Phase(a5)
	clr.l ListingView.Index(a5)
	lea listingText.writeSummary, a2
	bra.w format
symbol
	lea ListingView.Input(a5), a6
	move.l ListingView.Index(a5), d1
	cmp.l ListingView.SymbolCount(a5), d1
	bhs.w memoryFooter
	movea.l ListingView.Order+memory.Block.Pointer(a5), a0
	lsl.l #2, d1
	move.l 0(a0, d1.l), d1
	movea.l ListingView.Symbols(a5), a0
	jsr symbolRows.raw
	bne.w bad
	move.l a2, listingText.Symbol.Name(a6)
	move.l symbolRows.Row.NameBytes(a1), listingText.Symbol.NameBytes(a6)
	move.l symbolRows.Row.Value(a1), listingText.Symbol.Value(a6)
	move.l symbolRows.Row.Flags(a1), d0
	move.l d0, d1
	andi.l #1<<symbolRows.PUBLIC_BIT, d0
	move.l d0, listingText.Symbol.Visibility(a6)
	lsr.l #symbolRows.WRITABLE_BIT, d1
	move.l d1, listingText.Symbol.Writable(a6)
	lea listingText.writeSymbol, a2
	addq.l #1, ListingView.Index(a5)
	bra.w format
memoryFooter
	lea ListingView.Input(a5), a6
	clr.l listingText.Memory.TotalHigh(a6)
	move.l ListingView.Total(a5), listingText.Memory.TotalLow(a6)
	move.l ListingView.Total(a5), listingText.Memory.Generated(a6)
	move.l #LIST_GENERATED, ListingView.Phase(a5)
	lea listingText.memoryFooter, a2
	bra.w format
generated
	lea ListingView.Image(a5), a0
	moveq #LIST_DATA_BYTES, d1
	jsr record_output.dataRow
	cmpi.l #record_output.END, d0
	beq.w done
	tst.l d0
	bne.w bad
	lea ListingView.Input(a5), a6
	move.l d2, listingText.Generated.Address(a6)
	move.l a1, listingText.Generated.Data(a6)
	move.l d1, listingText.Generated.DataBytes(a6)
	lea listingText.writeGenerated, a2
format
	movea.l a6, a0
	suba.l a1, a1
	moveq #0, d0
	jsr (a2)
	bne.w bad
	lea ListingView.Buffer(a5), a0
	move.l d1, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	move.l memory.Block.Capacity(a0), d0
	movea.l a6, a0
	jsr (a2)
	bne.w bad
	movea.l a1, a0
item
	moveq #record_output.ITEM, d0
	bra.w done
bad
	moveq #record_output.INVALID, d0
done
	movem.l (sp)+, d2-d7/a1-a6
	tst.l d0
	rts
	.bend  ; listingNext

ListingWarningPrefix	.byte "WARNING: "
ListingWarningPrefixEnd
ListingByteWarning	.byte "WARNING: Value truncated to byte", 10
ListingByteWarningEnd
ListingUnavailable	.byte "<source unavailable>"
ListingUnavailableEnd
ListingEof	.byte "<end of file>"
ListingEofEnd
ListingTitle	.byte "opForge Assembler | native | BS54", 10
ListingTitleEnd
LISTING_TITLE_BYTES = ListingTitleEnd-ListingTitle
	.align 2
