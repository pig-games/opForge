; Physical source/asset acquisition owner for the preparation coordinator.
; Discovery, semantic replay, record sinks and configuration transport remain callers.
; @opforge-owner: opforge.assembler.source.acquisition
	.module opforge.assembler.source.acquisition
	.cpu 68020
	.use opforge.assembler.source.captures as captures
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.capture as capture
	.use opforge.assembler.source.line_input as lines
	.use opforge.assembler.source.paths as paths
	.use opforge.assembler.source.file_data as filedata
	.use opforge.assembler.source.declarations as declarations
	.use opforge.assembler.source.replay as replay
	.use opforge.assembler.source.listing_rows as listing
	.use opforge.assembler.source.record_sink as sink
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.assembler.prepare.library_namespace as libraryNamespace
	.use opforge.assembler.modules.configuration as configuration
	.use opforge.assembler.modules.configuration_program as cfg
	.use opforge.vm.tkvm.runtime as ownedToken
	.use opforge.assembler.language.conditionals as conditionals
	.use opforge.assembler.source.defines as defines
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.symbols.imports as imports
	.use opforge.packages.source_import as profileImport
	.use opforge.packages.source_translation as translation
	.use opforge.vm.tkvm.abi as token
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.packages.format as package
	.use opforge.packages.source_profiles as profiles
	.use opforge.vm.prvm.abi as abi
	.use opforge.vm.prvm.macro_runtime as parser
	.use amigaos.dos.interface as dos
	.use opforge.platform.memory as memory
	.use opforge.assembler.source.archive_build as archiveBuild
	.include "../../debug/hotspot_telemetry.i"
	.include "../../debug/memory_telemetry.i"
	.include "../../debug/capture_telemetry.i"
	.include "../../debug/capture_lifetime.i"
	.pub
PATH_BYTES = paths.CAPACITY
IO_BYTES = 4096
LINE_BYTES = source.MAX_SOURCE_LINE_BYTES
RECORD_BYTES = 256
INCLUDE_LIMIT = 8
IO_STORAGE_BYTES = IO_BYTES*(INCLUDE_LIMIT+1)+LINE_BYTES+RECORD_BYTES
ORIGIN_LIMIT = memory.LIMIT/PATH_BYTES-1
CONFIGURE_RECORDS = 0
BODY = 1
OK = 0
INVALID = 1
IO_FAILED = 2
ALLOCATION_FAILED = 3
Request	.struct
Dos	.long ?
Configuration	.long ?  ; borrowed configuration.Frame; needed only for CONFIGURE_RECORDS
Roots	.long ?  ; borrowed RootCount consecutive PATH_BYTES rows
RootCount	.long ?
OriginSeed	.long ?  ; reserve candidate root IDs; dynamic IDs start above it
Backing	.long ?  ; optional existing capture backing directory
AssetBacking	.long ?  ; optional directory for the root's private binary spool
AssetFront	.long ?  ; only this root frontend may publish run-local extents
CaptureBudget	.long ?
RetireChildren	.long ?  ; ownership policy, only after successful replay/reader ack
Acquired	.long ?  ; A0=journal context,A1=bounded path,D1=owner; no result/retention
JournalContext	.long ?
PreserveSource	.long ?  ; retain exact physical spelling for listing replay
CaptureHeadroom	.long ?  ; extra Fast RAM left for higher-priority payloads
ArchivePending	.long ?  ; optional coordinator-owned missing archive dependency
Syntax	.word ?  ; resolved build default for every physical source
Aliases	.word ?
	.endstruct
; Preserve alignment of following memory owners.
REQUEST_BYTES = (Request.Aliases+2+3)&$fffffffc
FileSpec	.struct
Path	.long ?
Owner	.long ?  ; emitting/root file ordinal, independent of physical origin
Origin	.long ?  ; explicit root origin; zero allocates a dynamic origin
Derived	.long ?  ; previously selected configuration binding, zero ordinary
RootFile	.word ?
Policy	.word ?  ; CONFIGURE_RECORDS physical root, BODY selected semantic child
SelectedName	.long ?  ; borrowed spelling, stable for entire logical read
SelectedBytes	.long ?  ; zero selects whole entry/derived file
	.endstruct
FILE_SPEC_BYTES = FileSpec.SelectedBytes+4
Reader	.struct
Stream	.res lines.SCRATCH_BYTES
Owner	.long ?
Origin	.long ?
Line	.long ?
Derived	.long ?
Front	.long ?  ; borrowed actual Frame for this physical extent
ListingFlags	.long ?
Listing	.long ?
ListingSlice	.long ?
ActiveOrigin	.long ?  ; semantic ancestor for cycles; separate from saved Path
DefineDepth	.long ?  ; source-authored template nesting for definition expansion
Syntax	.word ?  ; effective for this physical extent only
HeaderState	.word ?
Profile	.res translation.STATE_BYTES
Review	.res 12  ; provider review phase and fingerprint
RootFile	.word ?
Policy	.word ?
Path	.res PATH_BYTES
	.endstruct
READER_BYTES = Reader.Path+PATH_BYTES
Lookup	.struct
Kind	.long ?
Owner	.long ?
Author	.long ?  ; origin of the definition authorizing this relative name
Active	.long ?  ; active captured callsite for source cycles
Name	.long ?
Fallback	.long ?  ; selected outside the definition directory
Candidates	.long ?  ; optional missing archive path collection
Search	.long ?  ; search policy for this request, consumed by find
	.endstruct
LOOKUP_BYTES = Lookup.Search+4
Scanner	.struct
Conditions	.res conditionals.SCRATCH_BYTES
TemplateDepth	.word ?
LoopDepth	.word ?
IncludeSeen	.word ?
Pending	.word ?
ListingIncludeSeen	.word ?
	.endstruct
SCANNER_BYTES = Scanner.ListingIncludeSeen+2
Result	.struct
Status	.long ?
SyntaxDiagnostic	.long ?  ; static header failure text, zero for other results
LexerStatus	.long ?  ; physical TKVM failure, zero otherwise
LexerOffset	.long ?  ; zero-based byte offset when LexerStatus is set
Start	.long ?
End	.long ?
Owner	.long ?
Origin	.long ?
Line	.long ?
Path	.res PATH_BYTES
	.endstruct
RESULT_BYTES = Result.Path+PATH_BYTES
State	.struct
Settings	.res REQUEST_BYTES
Captures	.res captures.STATE_BYTES
Io	.res memory.Block.Used+4
Roots	.res memory.Block.Used+4
Origins	.res memory.Block.Used+4
Current	.res READER_BYTES
Stack	.res INCLUDE_LIMIT*READER_BYTES
Depth	.long ?
NextOrigin	.long ?
Line	.long ?  ; owned Io allocation's raw physical-line subview
Record	.long ?  ; owned Io allocation's writer subview; caller constructs Front
ExpandedLine	.long ?  ; optional disjoint definition expansion within Io
LineOrigin	.long ?  ; identity of the bytes currently in raw Line
LineNumber	.long ?
LineUsed	.long ?
SourceBytes	.long ?
ScannedBytes	.long ?
OpenHandle	.long ?  ; selected but not yet transferred to Current
Resolver	.res paths.STATE_BYTES
ResolveRequest	.res paths.REQUEST_BYTES
Lookup	.res LOOKUP_BYTES
Name	.res PATH_BYTES
Selected	.res PATH_BYTES
PendingName	.res PATH_BYTES
PendingAuthor	.long ?
SelectionName	.long ?
SelectionBytes	.long ?
SelectionDerived	.long ?
SelectionState	.long ?  ; 0 seeking, 1 selected, 2 closed
Scanner	.res SCANNER_BYTES
ParseRequest	.res abi.PRVM_REQUEST_FRAME_SIZE
ParseResult	.res abi.PRVM_RESULT_RECORD_SIZE
Author	.res PATH_BYTES  ; immutable definition path used during relative resolution
Result	.res RESULT_BYTES
AutoImported	.long ?  ; selection mask shared by the module and its static includes
ProfileWork	.res memory.Block.Used+4
Assets	.res filedata.SPOOL_BYTES  ; owned through final output, beyond reader retirement
AssetPaths	.res memory.Block.Used+4  ; packed input names without source-line origins
Configured	.long ?
	.endstruct
STATE_BYTES = State.Configured+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=initially-zero State,A1=Request. Snapshot options and own the same fixed
; IO/line/writer geometry as the driver. D0/CCR=status; other registers kept.
; Root rows are copied. Configuration and observer context borrow until finish.
; On failure every owned allocation/handle is released before returning.
configure	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	clr.l State.Lookup+Lookup.Candidates(a6)
	lea State.Settings(a6), a0
	move.w #REQUEST_BYTES-1, d0
copySettings
	move.b (a1)+, (a0)+
	dbra d0, copySettings
	cmpi.w #profiles.COUNT, State.Settings+Request.Syntax(a6)
	bhs.w invalidInput
	tst.l State.Settings+Request.Dos(a6)
	beq.w invalidInput
	move.l State.Settings+Request.RootCount(a6), d0
	cmpi.l #memory.LIMIT/PATH_BYTES, d0
	bhi.w invalidInput
	move.l State.Settings+Request.OriginSeed(a6), d1
	cmpi.l #ORIGIN_LIMIT, d1
	bhi.w invalidInput
	move.l d1, State.NextOrigin(a6)
	moveq #0, d7
	jsr defines.enabled
	beq.w ioSize
	move.l #LINE_BYTES, d7
ioSize
	move.l #IO_STORAGE_BYTES, d0
	add.l d7, d0
	lea State.Io(a6), a0
	jsr memory.reserveExact
	bne.w allocation
	move.l memory.Block.Pointer(a0), d0
	addi.l #IO_BYTES*(INCLUDE_LIMIT+1), d0
	move.l d0, State.Line(a6)
	addi.l #LINE_BYTES, d0
	move.l d0, State.Record(a6)
	clr.l State.ExpandedLine(a6)
	tst.l d7
	beq.w rootsSize
	addi.l #RECORD_BYTES, d0
	move.l d0, State.ExpandedLine(a6)
rootsSize
	move.l State.Settings+Request.RootCount(a6), d0
	lsl.l #8, d0
	beq.w rootsReady
	tst.l State.Settings+Request.Roots(a6)
	beq.w invalidInput
	move.l d0, d7
	lea State.Roots(a6), a0
	jsr memory.reserveExact
	bne.w allocation
	move.l d7, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	movea.l State.Settings+Request.Roots(a6), a0
	move.l d7, d0
copyRoots
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w copyRoots
rootsReady
	clr.l State.Settings+Request.Roots(a6)  ; copied into the owned Roots block
	tst.l State.Settings+Request.Backing(a6)
	beq.w ready
	lea State.Captures(a6), a0
	movea.l State.Settings+Request.Dos(a6), a1
	movea.l State.Settings+Request.Backing(a6), a2
	move.l State.Settings+Request.CaptureBudget(a6), d0
	move.l State.Settings+Request.CaptureHeadroom(a6), d2
	jsr captures.configure
	bne.w failed
ready
	move.l #1, State.Configured(a6)
	moveq #OK, d0
	bra.w done
invalidInput
	moveq #INVALID, d0
	bra.w failed
allocation
	moveq #ALLOCATION_FAILED, d0
failed
	movea.l a6, a0
	bsr.w finish
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; configure

; A0=State,A1=FileSpec,A2=actual already-begun Front. Read one complete root
; including statically eligible textual includes. CONFIGURE_RECORDS calls the borrowed
; configuration.index owner; discovery owns its begin/end and graph lifecycle.
; D0/CCR=status,D1=start,D2=end. Other registers preserved. Result is a bounded
; snapshot valid until the next operation/finish. Exact original spelling is
; retained only when requested or needed by the existing grammar recipes.
readSelected	.block
	movem.l d3-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a4
	movea.l a2, a5
	clr.l State.Result+Result.LexerStatus(a6)
	clr.l State.Result+Result.LexerOffset(a6)
	tst.l State.Configured(a6)
	beq.w invalidInput
	tst.l State.Depth(a6)
	bne.w invalidInput
	tst.l State.Current+Reader.Stream+lines.State.Handle(a6)
	bne.w invalidInput
	clr.l State.LineOrigin(a6)
	clr.l State.LineNumber(a6)
	clr.l State.LineUsed(a6)
	clr.l State.Result+Result.SyntaxDiagnostic(a6)
	move.l FileSpec.SelectedBytes(a4), d0
	cmpi.l #PATH_BYTES-1, d0
	bhi.w invalidInput
	tst.l d0
	beq.w selectorReady
	tst.l FileSpec.SelectedName(a4)
	beq.w invalidInput
selectorReady
	move.l d0, State.SelectionBytes(a6)
	move.l FileSpec.SelectedName(a4), State.SelectionName(a6)
	move.l FileSpec.Derived(a4), State.SelectionDerived(a6)
	clr.l State.SelectionState(a6)
	clr.l State.AutoImported(a6)
	move.l State.Captures+captures.State.Bytes(a6), State.Result+Result.Start(a6)
	bsr.w constructReader
	bne.w failed
	movea.l a5, a0
	jsr frontend.activate
	bne.w failed
	cmpi.w #CONFIGURE_RECORDS, State.Current+Reader.Policy(a6)
	bne.w policyReady
	lea State.Scanner+Scanner.Conditions(a6), a0
	jsr conditionals.beginAcquisition
	bne.w failed
	clr.w State.Scanner+Scanner.TemplateDepth(a6)
	clr.w State.Scanner+Scanner.LoopDepth(a6)
	clr.w State.Scanner+Scanner.IncludeSeen(a6)
	clr.w State.Scanner+Scanner.Pending(a6)
	clr.w State.Scanner+Scanner.ListingIncludeSeen(a6)
policyReady
	lea State.Current+Reader.Path(a6), a0
	bsr.w openPath
	tst.l d0
	beq.w ioFailed
	move.l d0, State.Current+Reader.Stream+lines.State.Handle(a6)
	bsr.w retainOrigin
	bne.w failed
	lea State.Captures(a6), a0
	move.l State.Current+Reader.Owner(a6), d1
	move.l State.Current+Reader.Derived(a6), d2
	jsr captures.newRegion
	.CAPTURE_LIFE_REGION State.Captures+captures.State.Current(a6), State.Current+Reader.Owner(a6)
	bne.w failed
	cmpi.w #CONFIGURE_RECORDS, State.Current+Reader.Policy(a6)
	bne.w configurationRegionReady
	bsr.w startConfigurationRegion
configurationRegionReady
	moveq #0, d6
	bsr.w readPhysical
	bne.w failed
	cmpi.w #CONFIGURE_RECORDS, State.Current+Reader.Policy(a6)
	bne.w complete
	lea State.Captures(a6), a0
	jsr captures.seal
	bne.w failed
complete
	; The entire static subtree is now closed; only fresh reads own full bodies.
	bsr.w finishConfigurationRegion
	lea State.Captures(a6), a0
	move.l captures.State.Current(a0), d1
	jsr captures.complete
	bne.w failed
	moveq #OK, d0
	bra.w snapshot
ioFailed
	moveq #IO_FAILED, d0
	bra.w failed
invalidInput
	moveq #INVALID, d0
failed
	bsr.w publishResult
	bsr.w closeReaders
	bra.w resultReady
snapshot
	bsr.w publishResult
resultReady
	clr.l State.SelectionName(a6)
	clr.l State.SelectionBytes(a6)
	move.l State.Result+Result.Start(a6), d1
	move.l State.Result+Result.End(a6), d2
	movem.l (sp)+, d3-d7/a0-a6
	tst.l d0
	rts
	.bend  ; readSelected

; A0=quiescent State,A1=validated origin Block,D0=highest origin. Transfer ownership.
adoptOrigins	.block
	movem.l d1-d4/a0-a3, -(sp)
	move.l d0, d4
	tst.l State.Configured(a0)
	beq.w invalidInput
	tst.l State.Depth(a0)
	bne.w invalidInput
	tst.l State.Current+Reader.Stream+lines.State.Handle(a0)
	bne.w invalidInput
	tst.l State.OpenHandle(a0)
	bne.w invalidInput
	cmpi.l #ORIGIN_LIMIT, d4
	bhi.w invalidInput
	lea State.Origins(a0), a2
	cmpa.l a1, a2
	beq.w invalidInput
	move.l memory.Block.Pointer(a1), d1
	beq.w invalidInput
	cmp.l memory.Block.Pointer(a2), d1
	beq.w invalidInput
	move.l memory.Block.Capacity(a1), d2
	cmpi.l #memory.LIMIT, d2
	bhi.w invalidInput
	add.l d1, d2
	bcs.w invalidInput
	move.l d4, d3
	addq.l #1, d3
	lsl.l #8, d3
	cmp.l memory.Block.Used(a1), d3
	bne.w invalidInput
	cmp.l memory.Block.Capacity(a1), d3
	bhi.w invalidInput
	movea.l a0, a3
	movea.l a2, a0
	jsr memory.release
	move.l memory.Block.Pointer(a1), memory.Block.Pointer(a2)
	move.l memory.Block.Capacity(a1), memory.Block.Capacity(a2)
	move.l memory.Block.Used(a1), memory.Block.Used(a2)
	clr.l memory.Block.Pointer(a1)
	clr.l memory.Block.Capacity(a1)
	clr.l memory.Block.Used(a1)
	cmp.l State.Settings+Request.OriginSeed(a3), d4
	bhs.w counted
	move.l State.Settings+Request.OriginSeed(a3), d4
counted
	move.l d4, State.NextOrigin(a3)
	moveq #OK, d0
	bra.w done
invalidInput
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d4/a0-a3
	tst.l d0
	rts
	.bend  ; adoptOrigins

; A0=State. A1=actual owned capture State; other registers and CCR preserved.
; Borrow lasts through the owner's lifetime; callers use captures APIs only.
captureOwner	.block
	lea State.Captures(a0), a1
	rts
	.bend  ; captureOwner
; A0=State. A1=actual origin Block descriptor; other registers/CCR preserved.
; Read-only descriptor borrow survives table growth until finish.
originOwner	.block
	lea State.Origins(a0), a1
	rts
	.bend  ; originOwner
; A0=State. A1=read-only owned search-root Block; other registers/CCR kept.
; Descriptor borrow survives growth and expires at retireReaders/finish.
rootOwner	.block
	lea State.Roots(a0), a1
	rts
	.bend  ; rootOwner
; A0=configured State. A1=owned fixed RECORD_BYTES writer buffer; others/CCR
; preserved. Front construction borrows it until retireReaders/finish.
writer	.block
	movea.l State.Record(a0), a1
	rts
	.bend  ; writer
; A0=State. A1=read-only Result snapshot, expires on next operation/finish.
; Other registers and CCR preserved.
resultView	.block
	lea State.Result(a0), a1
	rts
	.bend  ; resultView

; A0=State,D1=requested physical origin,D2=requested line. A1/D1 return a
; borrowed raw line/bytes only when actual buffer identity matches; otherwise
; A1=0,D1=0. No retained copy/reread. View expires at next acquisition operation,
; retireReaders or finish. All other registers and original CCR preserved.
lineView	.block
	move.w ccr, -(sp)
	tst.l State.Io+memory.Block.Pointer(a0)
	beq.w unavailable
	tst.l State.Line(a0)
	beq.w unavailable
	tst.l d1
	beq.w unavailable
	cmp.l State.LineOrigin(a0), d1
	bne.w unavailable
	cmp.l State.LineNumber(a0), d2
	bne.w unavailable
	tst.l State.LineUsed(a0)
	beq.w unavailable
	cmpi.l #LINE_BYTES, State.LineUsed(a0)
	bhi.w unavailable
	movea.l State.Line(a0), a1
	move.l State.LineUsed(a0), d1
	bra.w done
unavailable
	suba.l a1, a1
	moveq #0, d1
done
	move.w (sp)+, ccr
	rts
	.bend  ; lineView

; A0=State,D1=origin. D0/CCR=status,A1=borrowed NUL path row; others kept.
; Numeric origin IDs remain stable; the row view expires on origin-table growth.
origin	.block
	movem.l d1-d2/a0, -(sp)
	tst.l d1
	beq.w bad
	cmpi.l #ORIGIN_LIMIT, d1
	bhi.w bad
	lsl.l #8, d1
	move.l d1, d2
	addi.l #PATH_BYTES, d2
	movea.l State.Origins+memory.Block.Pointer(a0), a1
	cmp.l State.Origins+memory.Block.Used(a0), d2
	bhi.w bad
	adda.l d1, a1
	tst.b (a1)
	beq.w bad
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; origin

; A0=quiescent State. End the configuration borrow before its frontend/scope
; storage is released. BODY materialization remains available; future CONFIGURE_RECORDS
; reads reject the detached configuration. D0/CCR=status; other registers kept.
endConfiguration	.block
	tst.l State.Depth(a0)
	bne.w invalidInput
	tst.l State.Current+Reader.Stream+lines.State.Handle(a0)
	bne.w invalidInput
	tst.l State.OpenHandle(a0)
	bne.w invalidInput
	clr.l State.Settings+Request.Configuration(a0)
	clr.l State.Current+Reader.Front(a0)
	clr.l State.SelectionName(a0)
	clr.l State.SelectionBytes(a0)
	movem.l d1/a1, -(sp)
	lea State.Stack+Reader.Front(a0), a1
	moveq #INCLUDE_LIMIT-1, d1
fronts
	clr.l (a1)
	adda.l #READER_BYTES, a1
	dbra d1, fronts
	lea State.ParseRequest(a0), a1
	move.w #abi.PRVM_REQUEST_FRAME_SIZE-1, d1
request
	clr.b (a1)+
	dbra d1, request
	movem.l (sp)+, d1/a1
	moveq #OK, d0
	rts
invalidInput
	moveq #INVALID, d0
	rts
	.bend  ; endConfiguration

; A0=State after all source publication/acknowledgement. Retire raw capture
; payload/regions before frontend completion, retaining physical IO/search roots
; and origin diagnostics for their independent lifetimes. Reject live readers,
; pending handles or pinned capture views before changing storage.
; D0/CCR=status, other registers preserved. Repeated empty retirement is safe.
retireCaptures	.block
	move.l a0, -(sp)
	tst.l State.Depth(a0)
	bne.w invalidInput
	tst.l State.Current+Reader.Stream+lines.State.Handle(a0)
	bne.w invalidInput
	tst.l State.OpenHandle(a0)
	bne.w invalidInput
	lea State.Captures(a0), a0
	jsr captures.retireAll
	beq.w done
invalidInput
	moveq #INVALID, d0
done
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; retireCaptures

; A0=State after all source publication. Reject live readers before releasing
; physical IO/search buffers. Captures/origins remain owned for their independent
; publication/diagnostic lifetime. New reads/adoption require a fresh configure.
; D0/CCR=status; other registers kept. Repeated quiescent retirement is safe.
retireReaders	.block
	movem.l d1/a0-a1, -(sp)
	bsr.w endConfiguration
	bne.w done
	tst.l State.Depth(a0)
	bne.w invalidInput
	tst.l State.Current+Reader.Stream+lines.State.Handle(a0)
	bne.w invalidInput
	tst.l State.OpenHandle(a0)
	bne.w invalidInput
	move.l a0, -(sp)
	lea State.Io(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp), a0
	lea State.Roots(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp)+, a0
	clr.l State.Line(a0)
	clr.l State.LineOrigin(a0)
	clr.l State.LineNumber(a0)
	clr.l State.LineUsed(a0)
	clr.l State.Record(a0)
	clr.l State.SelectionName(a0)
	clr.l State.SelectionBytes(a0)
	clr.l State.Lookup+Lookup.Name(a0)
	clr.l State.Settings+Request.AssetFront(a0)
	clr.l State.Settings+Request.AssetBacking(a0)
	lea State.ResolveRequest(a0), a1
	move.w #paths.REQUEST_BYTES-1, d1
resolver
	clr.b (a1)+
	dbra d1, resolver
	clr.l State.Configured(a0)
	moveq #OK, d0
	bra.w done
invalidInput
	moveq #INVALID, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; retireReaders

; A0=State, A1=buffer, D1=absolute offset, D2=positive byte count.
; D0/CCR=status. A1 returns the requested read-only span for immediate
; use. Preserve others. Valid after retireReaders until finish.
readAsset	.block
	move.l a0, -(sp)
	lea State.Assets(a0), a0
	jsr filedata.read
	movea.l (sp)+, a0
	rts
	.bend  ; readAsset

; A0=State. Close all owned source/asset handles, release buffers/paths/captures,
; then clear retained text and borrowed request views. All registers and original
; CCR/status preserved. Safe after partial configure/read and repeated calls.
finish	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	movea.l a0, a6
	bsr.w closeReaders
	lea State.Assets(a6), a0
	jsr filedata.finish
	lea State.Captures(a6), a0
	jsr captures.cleanup
	lea State.ProfileWork(a6), a0
	jsr memory.release
	lea State.Io(a6), a0
	jsr memory.release
	lea State.Roots(a6), a0
	jsr memory.release
	lea State.Origins(a6), a0
	jsr memory.release
	lea State.AssetPaths(a6), a0
	jsr memory.release
	movea.l a6, a0
	move.l #STATE_BYTES, d0
clear
	clr.b (a0)+
	subq.l #1, d0
	bne.w clear
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; finish

	.include "acquisition_scan.i"
	.include "acquisition_selected.i"
	.include "acquisition_configuration.i"
	.priv
	.include "acquisition_reader.i"
	.include "acquisition_lookup.i"
	.include "acquisition_import.i"
	.include "acquisition_capture.i"
	.include "acquisition_selection.i"
	.endsection
	.section data, kind=data
.ifdef OPFORGE_CAPTURE_LIFETIME_AUDIT
	.align 2
CaptureLifeLayout
	.word capture.HEADER_BYTES, capture.Record.Count, capture.Record.Bytes
	.word capture.Record.LexemeBytes, capture.Record.RecipeCount, capture.Record.CopyBytes
	.word capture.Record.HeadBytes, capture.Record.SourceBytes
	.word source.TOKEN_BYTES, source.Token.Kind, source.Token.Reserved
	.word source.Token.Start, source.Token.End, source.Token.Offset, source.Token.Length
.endif
	.endsection
	.endmodule
