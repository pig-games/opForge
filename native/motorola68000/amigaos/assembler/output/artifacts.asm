; Artifact lifecycle and transport over borrowed completed assembly views.
; @opforge-owner: opforge.assembler.output.artifacts
; @opforge-evidence: level=D; role=permanent-contract; authority=focused-contract; lifecycle=permanent
	.module opforge.assembler.output.artifacts
	.cpu 68020
.ifdef OPFORGE_NATIVE_68080
	.use opforge.platform.copy_span (replay080 as copyGroup)
.else
	.use opforge.platform.copy_span (replay020 as copyGroup)
.endif
	.use opforge.assembler.api as api
	.use opforge.assembler.layout.assembly as assembly
	.use opforge.assembler.layout.sections as sections
	.use opforge.assembler.source.records as source
	.use opforge.assembler.output.hunk_image as hunk
	.use opforge.assembler.output.hunk_stream as hunk_stream
	.use opforge.assembler.output.hunk_debug as hunkInfo
	.use opforge.assembler.output.hunk_library as hunkLibrary
	.use opforge.assembler.output.hunk_link_session as linkSession
	.use opforge.assembler.layout.linklib as linklib
	.use opforge.assembler.source.archive_build as archiveBuild
	.use opforge.assembler.output.destinations as destinations
	.use opforge.assembler.output.map_geometry as mapGeometry
	.use opforge.assembler.output.map_text as mapText
	.use opforge.assembler.output.listing_text as listingText
	.use opforge.assembler.output.ordinal_sort as ordinalSort
	.use opforge.assembler.source.listing_rows as listing
	.use opforge.platform.paged_store as pages
	.use opforge.assembler.output.symbol_rows as symbolRows
	.use opforge.assembler.prepare.geometry_names as geometryNames
	.use opforge.assembler.output.plan as output_plan
	.use opforge.assembler.output.io as output_io
	.use opforge.assembler.output.records as record_output
	.use opforge.assembler.output.spans as output_spans
	.use opforge.assembler.output.flat as flat_output
	.use opforge.assembler.prepare.metadata as metadata
	.use opforge.assembler.output.metadata as metadata_output
	.use opforge.platform.files as files
	.use opforge.platform.memory as memory
	.include "../../debug/memory_telemetry.i"
	.pub
; Data is exclusively borrowed for write. Flat artifacts may temporarily
; project it and restore it before returning. Other Block views are immutable.
; Config is prepared metadata.Config.
; Mode=0 harness, nonzero Shell; Kind uses output.plan/records format values.
Request	.struct
Assembly	.long ?
Data	.long ?
Spans	.long ?
Relocs	.long ?
Records	.long ?
Config	.long ?
DosBase	.long ?
Path	.long ?
Base	.long ?
Kind	.word ?
Mode	.word ?
Default	.word ?
StartSet	.word ?
Start	.long ?
SymbolRows	.long ?  ; optional published occurrence view
ListPath	.long ?  ; optional CLI name including explicit empty for the default
Libraries	.long ?  ; optional final active linklib.State
ArchiveBuild	.long ?  ; optional missing archive path set
Origins	.long ?  ; borrowed block of physical source paths, row zero reserved
AssetPaths	.long ?  ; borrowed block of packed NUL input paths
	.endstruct
REQUEST_BYTES = Request.AssetPaths+4
; Output-owned cursors, selections, temporary allocations and optional payload store.
; Options snapshots Request without allocating or retaining a whole driver context.
State	.struct
Options	.res REQUEST_BYTES
UnitNames	.res memory.Block.Used+4
UnitPrefix	.res output_io.PATH_BYTES+20
ChipSlots	.long ?
FastSlots	.long ?
PartNames	.res hunk.MAX_SEGMENTS*hunk_stream.NAME_BYTES
UnitPart	.long ?  ; current hunk.Part during object metadata construction
UnitSlot	.long ?
HunkRelocs	.res memory.Block.Used+4
HunkDebugRows	.res memory.Block.Used+4
HunkDebugBytes	.res memory.Block.Used+4
HunkLibraryRows	.res memory.Block.Used+4
HunkLibraryIndex	.res memory.Block.Used+4
HunkLink	.res linkSession.STATE_BYTES
HunkSymbolsReady	.word ?
SelectedHunkMode	.word ?
HunkFrame	.res hunk.Frame.Used+4
HunkStream	.res hunk_stream.FRAME_BYTES
PendingData	.long ?  ; borrowed until the next hunk_stream.next
PendingBytes	.long ?
Backing	.res pages.STATE_BYTES
HunkParts	.res hunk.MAX_SEGMENTS*hunk.SEGMENT_BYTES
SlotToPart	.res sections.SLOT_COUNT
PartSlots	.res hunk.MAX_SEGMENTS
TextBuffer	.res memory.Block.Used+4
GeometryNames	.res geometryNames.SNAPSHOT_BYTES
ResolvedOutputs	.res memory.Block.Used+4  ; caller-owned successful-pass descriptors
RecordFrame	.res record_output.FRAME_BYTES
FlatFrame	.res flat_output.FRAME_BYTES
FlatSpans	.res sections.SLOT_COUNT*record_output.SPAN_BYTES
SelectedRangeSet	.word ?
SelectedRangeStart	.long ?
SelectedRangeEnd	.long ?
MetadataOutput	.res metadata_output.FRAME_BYTES
OutputCursor	.res output_plan.CURSOR_BYTES
OutputWrite	.res output_io.FRAME_BYTES
OutputPath	.res metadata_output.PATH_BYTES
SelectedOutputPath	.long ?
SelectedOutputKind	.word ?
Prefix	.word ?
PrefixBytes	.long ?
WritePointer	.long ?
WriteBytes	.long ?
	.endstruct
STATE_BYTES = State.WriteBytes+4
STREAM_BYTES = 4096
PACKED_BYTES = 4*pages.PAGE_BYTES
OK = 0
INVALID = 1
MISSING_RECORD_OUTPUT = 2
PROGRESS_RECORD_OUTPUT = 31
	.section code, kind=code
	.pub
; Snapshot explicit borrowed views/options and resolve names before assembly.
; Inputs: A0=State (initially zero), A1=Request; Request may alias State.Options.
; Borrowed pointers live through finish; call finish before reusing a live State.
; Outputs: D0/CCR=OK, INVALID, or MISSING_RECORD_OUTPUT (--go without record output).
; Other registers preserved. Scratch ownership stays with State; finish on every path.
configure	.block
	movem.l d1-d2/a0-a2/a6, -(sp)
	movea.l a0, a6
	clr.w State.HunkSymbolsReady(a6)
	clr.w State.SelectedHunkMode(a6)
	move.w #REQUEST_BYTES-1, d1
copyRequest
	move.b (a1)+, (a0)+
	dbra d1, copyRequest
	lea State.MetadataOutput(a6), a0
	move.l State.Options+Request.Base(a6), metadata_output.Frame.Base(a0)
	move.w State.Options+Request.Default(a6), metadata_output.Frame.Default(a0)
	move.w State.Options+Request.Kind(a6), metadata_output.Frame.CliKind(a0)
	move.l State.Options+Request.Path(a6), metadata_output.Frame.CliPath(a0)
	move.l State.Options+Request.ListPath(a6), metadata_output.Frame.CliList(a0)
	move.l State.Options+Request.Config(a6), metadata_output.Frame.Config(a0)
	clr.w metadata_output.Frame.HexSet(a0)
	clr.b metadata_output.Frame.ResolvedList(a0)
	clr.l metadata_output.Frame.BinIndex(a0)
	tst.w State.Options+Request.Mode(a6)
	beq.w good
	jsr metadata_output.resolve
	bne.w done
	lea State.MetadataOutput+metadata_output.Frame.ResolvedCli(a6), a1
	move.l a1, State.Options+Request.Path(a6)
	tst.w State.Options+Request.StartSet(a6)
	beq.w good
	cmpi.w #record_output.HEX, State.Options+Request.Kind(a6)
	beq.w good
	cmpi.w #record_output.SREC, State.Options+Request.Kind(a6)
	beq.w good
	tst.w State.MetadataOutput+metadata_output.Frame.HexSet(a6)
	bne.w good
	moveq #MISSING_RECORD_OUTPUT, d0
	bra.w done
good
	moveq #OK, d0
done
	movem.l (sp)+, d1-d2/a0-a2/a6
	tst.l d0
	rts
	.bend  ; configure

; Write all CLI and source-directed artifacts from one completed assembly.
; Inputs: A0=configured State; borrowed views now contain the completed result.
; Outputs: D0/CCR=0 success, 1 output failure. Other registers preserved.
; State owns reusable transport/relocation scratch until finish, including failures.
write	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	bsr.w writeAll
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; write

; Release owned buffers and close the optional scratch file for Hunk payloads.
; Inputs: A0=State. Outputs: none; all registers preserved; CCR unspecified.
; Safe after configure/write failure and repeated calls. Borrowed views untouched.
finish	.block
	movem.l d0-d2/a0-a2/a6, -(sp)
	movea.l a0, a6
	lea State.Backing(a6), a0
	jsr pages.cleanup
	lea State.GeometryNames(a6), a0
	jsr geometryNames.releaseSnapshot
	lea State.UnitNames(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.TextBuffer(a6), a0
	jsr memory.release
	lea State.ResolvedOutputs(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.HunkRelocs(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.HunkDebugRows(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.HunkDebugBytes(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.HunkLibraryRows(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.HunkLibraryIndex(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.HunkLink(a6), a0
	jsr linkSession.release
	movem.l (sp)+, d0-d2/a0-a2/a6
	rts
	.bend  ; finish
	.priv
; Install DOS only for the transport boundary; retain the state base on return.
; A0=output_io.Frame. D0/CCR=status; other registers follow output_io.write ABI.
transport	.block
	move.l a6, -(sp)
	movea.l State.Options+Request.DosBase(a6), a6
	jsr output_io.write
	movea.l (sp)+, a6
	tst.l d0
	rts
	.bend  ; transport

; Execute requested artifacts after one completed assembly. The harness retains
; its explicit capture path; Shell invocations additionally honor source paths.
writeAll	.block
	lea State.Backing(a6), a0
	tst.l pages.State.Configured(a0)
	beq.w sourceMode
	move.l pages.State.LogicalUsed(a0), d0
	cmp.l pages.State.Limit(a0), d0
	bne.w bad
	jsr pages.seal
	bne.w bad
sourceMode
	tst.l State.Options+Request.ArchiveBuild(a6)
	bne.w writeLibraryOutput
	movea.l State.Options+Request.Assembly(a6), a0
	cmpi.w #assembly.UNIT_CODE, assembly.Frame.ObjectSections(a0)
	blo.w listing
	bsr.w checkUnitOutputs
	bne.w bad
listing
	tst.b State.MetadataOutput+metadata_output.Frame.ResolvedList(a6)
	beq.w ordinary
	bsr.w writeListing
	bne.w bad
ordinary
	tst.w State.Options+Request.Kind(a6)
	beq.w explicit
	cmpi.w #3, State.Options+Request.Kind(a6)
	beq.w sources
explicit
	cmpi.w #record_output.HEX, State.Options+Request.Kind(a6)
	beq.w recordArtifact
	cmpi.w #record_output.SREC, State.Options+Request.Kind(a6)
	beq.w recordArtifact
	move.w State.Options+Request.Kind(a6), d1
	move.l State.Options+Request.Path(a6), State.SelectedOutputPath(a6)
	clr.l State.OutputCursor+output_plan.Cursor.Options(a6)
	clr.l State.PrefixBytes(a6)
	cmpi.w #api.OUTPUT_OBJECT, d1
	bne.w provider
	bsr.w writeObject
	bne.w bad
	bra.w sources
provider
	tst.w d1
	beq.w autoArtifact
	bsr.w writeProvider
	bne.w bad
	bra.w sources
autoArtifact
	bsr.w writeAuto
	bne.w bad
	bra.w complete
recordArtifact
	movea.l State.Options+Request.Assembly(a6), a0
	movea.l assembly.Frame.Sections(a0), a1
	tst.w sections.State.OutputSeen(a1)
	bne.w bad
	move.w State.Options+Request.Kind(a6), d0
	move.w d0, State.SelectedOutputKind(a6)
	move.l State.Options+Request.Path(a6), State.SelectedOutputPath(a6)
	bsr.w writeRecords
	bne.w bad
sources
	tst.w State.Options+Request.Mode(a6)
	beq.w sourceDescriptors
	bsr.w writeMetadataBins
	bne.w bad
	lea State.MetadataOutput(a6), a0
	tst.w metadata_output.Frame.HexSet(a0)
	beq.w sourceDescriptors
	lea metadata_output.Frame.ResolvedHex(a0), a1
	move.l a1, State.SelectedOutputPath(a6)
	move.w #record_output.HEX, State.SelectedOutputKind(a6)
	lea writeRecords(pc), a4
	bsr.w writeFlatArtifact
	bne.w bad
sourceDescriptors
	bsr.w beginOutputs
next
	lea State.OutputCursor(a6), a0
	jsr output_plan.next
	cmpi.l #output_plan.END, d0
	beq.w complete
	tst.l d0
	bne.w bad
	move.w d1, State.SelectedOutputKind(a6)
	bsr.w copyOutputPath
	clr.l State.PrefixBytes(a6)
	cmpi.w #output_plan.MAP, d1
	beq.w mapArtifact
	cmpi.w #output_plan.EXPORT_SECTIONS, d1
	beq.w exportArtifact
	bsr.w isUnit
	bne.w sourceProvider
	bsr.w writeObject
	bra.w written
sourceProvider
	bsr.w writeProvider
	bra.w written

exportArtifact
	lea writeExportedSections(pc), a4
	bsr.w writeFlatArtifact
	bra.w written
mapArtifact
	bsr.w writeMap
	bra.w written
written
	bne.w bad
	bra.w next
complete
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; writeAll

beginOutputs	.block
	lea State.OutputCursor(a6), a0
	lea State.ResolvedOutputs(a6), a1
	move.l memory.Block.Pointer(a1), output_plan.Cursor.Records(a0)
	move.l memory.Block.Used(a1), output_plan.Cursor.Bytes(a0)
	clr.l output_plan.Cursor.Offset(a0)
	rts
	.bend  ; beginOutputs

copyOutputPath	.block
	lea State.OutputPath(a6), a3
	move.l a3, State.SelectedOutputPath(a6)
	move.l d3, d4
copyPath
	move.b (a2)+, (a3)+
	subq.w #1, d4
	bne.w copyPath
	clr.b (a3)
	rts
	.bend  ; copyOutputPath

	.include "artifact_archive_build.i"

	.include "artifact_providers.i"

; Transport an already selected payload range and optional PRG prefix.
; A6=State. D0/CCR=status; A0/A2 scratch.
writeFixed	.block
	lea State.OutputWrite(a6), a0
	move.l State.SelectedOutputPath(a6), output_io.Frame.Path(a0)
	move.l State.WritePointer(a6), output_io.Frame.Data(a0)
	move.l State.WriteBytes(a6), output_io.Frame.Bytes(a0)
	lea State.Prefix(a6), a2
	move.l a2, output_io.Frame.Prefix(a0)
	move.l State.PrefixBytes(a6), output_io.Frame.PrefixBytes(a0)
	clr.l output_io.Frame.Generator(a0)
	clr.l output_io.Frame.Context(a0)
	bsr.w transport
	rts
	.bend  ; writeFixed

; A6=State. Return A0=owned generator buffer block and D0/CCR=status.
reserveStream	.block
	lea State.TextBuffer(a6), a0
	move.l #STREAM_BYTES, d0
	jmp memory.reserveExact
	.bend  ; reserveStream

	.include "artifact_map.i"
	.include "artifact_exports.i"
	.include "artifact_flat.i"

	.include "artifact_bins.i"

; Format sparse initialized spans through a fixed 4 KiB transport buffer.
; D0/CCR=status; caller owns one assembly result and all requested artifacts.
writeRecords	.block
	bsr.w reserveStream
	bne.w bad
	lea State.RecordFrame(a6), a1
	bsr.w recordView
	move.w State.SelectedOutputKind(a6), record_output.Frame.Format(a1)
	move.w State.Options+Request.StartSet(a6), record_output.Frame.StartSet(a1)
	move.l State.Options+Request.Start(a6), record_output.Frame.Start(a1)
	movea.l a1, a0
	jsr record_output.begin
	bne.w bad
	lea State.OutputWrite(a6), a0
	move.l State.SelectedOutputPath(a6), output_io.Frame.Path(a0)
	clr.l output_io.Frame.PrefixBytes(a0)
	move.l #record_output.next, output_io.Frame.Generator(a0)
	lea State.RecordFrame(a6), a2
	move.l a2, output_io.Frame.Context(a0)
	bsr.w transport
	.MEMORY_PROGRESS State.Options+Request.DosBase(a6), #PROGRESS_RECORD_OUTPUT, output_spans.Events, record_output.RecordCount, record_output.OutputBytes
	rts
bad
	moveq #1, d0
	rts
	.bend  ; writeRecords

; A0=stream scratch Block,A1=record iterator,A6=artifact State.
recordView	.block
	move.l memory.Block.Pointer(a0), record_output.Frame.Buffer(a1)
	move.l #STREAM_BYTES, record_output.Frame.Capacity(a1)
	movea.l State.Options+Request.Data(a6), a0
	move.l memory.Block.Pointer(a0), record_output.Frame.Data(a1)
	movea.l State.Options+Request.Assembly(a6), a0
	move.l assembly.Frame.Used(a0), record_output.Frame.DataBytes(a1)
	movea.l State.Options+Request.Spans(a6), a0
	move.l memory.Block.Pointer(a0), record_output.Frame.Spans(a1)
	move.l memory.Block.Used(a0), record_output.Frame.SpanBytes(a1)
	rts
	.bend  ; recordView

	.include "artifact_listing.i"
	.include "artifact_backing.i"
	.include "artifact_hunk.i"
	.include "artifact_object.i"

	.endsection
	.endmodule
