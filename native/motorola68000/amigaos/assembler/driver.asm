; Streaming native binary-source contract; input identity belongs to the caller.
; @opforge-owner: opforge.assembler.driver
; @opforge-evidence: level=D; role=permanent-contract; authority=focused-contract; lifecycle=permanent
	.module opforge.assembler.driver
; Whole-source observers below require one contiguous arena per logical region.
; The shared capture store resolves records across independent physical chunks.
.ifdef OPFORGE_CAPTURE_LIFETIME_AUDIT
.error "chunked capture does not support the contiguous-region lifetime observer"
.endif
	.cpu 68020
	.use amigaos.exec as exec
	.use amigaos.dos.interface as dos
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.modules.bindings as modules
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.assembler.prepare.name_observations as nameObservations
	.use opforge.assembler.language.statement_execution as statement_execution
	.use opforge.assembler.source.acquisition as acquisition
	.use opforge.assembler.source.program as program
	.use opforge.assembler.source.captures as captures
	.use opforge.assembler.source.replay as replay
	.use opforge.assembler.source.record_sink as record_sink
	.use opforge.assembler.source.listing_rows as listing
	.use opforge.assembler.source.capture as capture
	.use opforge.platform.paged_store as pages
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.layout.assembly as assembly
	.use opforge.assembler.layout.state as layoutState
	.use opforge.assembler.layout.session as assemblySession
	.use opforge.assembler.prepare.expression as expression
	.use opforge.assembler.symbols.acquisition_bindings as acquisitionBindings
	.use opforge.assembler.source.acquisition_decisions as decisions
	.use opforge.assembler.layout.sections as sections
	.use opforge.assembler.layout.hunk_placement as placement
	.use opforge.assembler.layout.section_claims as sectionClaims
	.use opforge.assembler.prepare.section_selection as sectionSelection
	.use opforge.assembler.output.artifacts as artifacts
	.use opforge.assembler.output.hunk_debug as hunkInfo
	.use opforge.assembler.output.numbers as numbers
	.use opforge.assembler.output.symbol_rows as symbolRows
	.use opforge.assembler.modules.output_symbols as providerSymbols
	.use opforge.assembler.output.plan as output_plan
	.use opforge.assembler.output.records as record_output
	.use opforge.assembler.output.spans as output_spans
	.use opforge.assembler.prepare.metadata as metadata
	.use opforge.packages.format as package
	.use opforge.packages.loader as loader
	.use opforge.assembler.api as api
	.use opforge.platform.files as incrementalStore
	.use opforge.assembler.layout.linklib as linklib
	.use opforge.assembler.source.archive_build as archiveBuild
	.use opforge.assembler.modules.incremental as moduleIncremental
	.use opforge.packages.source_profiles as profiles
	.use opforge.assembler.modules.configuration_program as configProgram
	.use opforge.assembler.modules.configuration as configuration
	.use opforge.platform.memory as memory
	.use opforge.assembler.source.records as source
	.use opforge.assembler.symbols.storage as storage
	.use opforge.assembler.values.values as values
	.use opforge.assembler.modules.graph as graph
	.use opforge.assembler.source.record_view as views
	.use opforge.assembler.layout.block_index as blocks
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.source.paths as paths
	.use opforge.assembler.modules.compiler as moduleCompile
	.use opforge.assembler.modules.producer as producer
	.use opforge.assembler.modules.templates as moduleTemplates
	.use opforge.assembler.language.templates as templateRecords
	.use opforge.assembler.language.statements as statementRecords
	.use opforge.assembler.modules.statement_image as statementImage
	.use opforge.assembler.modules.image as moduleImage
	.use opforge.assembler.modules.records as moduleRecords
	.use opforge.assembler.modules.registry as moduleRegistry
	.use opforge.assembler.modules.object_store as moduleObjectStore
	.use opforge.assembler.modules.assembly_interface as assemblyInterface
	.use opforge.assembler.modules.interfaces as moduleInterfaces
	.use opforge.assembler.modules.admission as moduleAdmission
	.use opforge.assembler.prepare.sections as sectionPrepare
	.use opforge.assembler.symbols.imports as imports
	.use opforge.assembler.symbols.preparation_values as prep
.ifdef OPFORGE_DEBUG_CONTRACTS
.ifdef OPFORGE_MEMORY_TELEMETRY
	.use opforge.assembler.language.repeat_activation as activation
	.use opforge.assembler.language.branches as branches
	.use opforge.assembler.language.repetition as repetition
	.use opforge.assembler.symbols.scalar_observations as scalar_observations
.ifdef OPFORGE_PREPARATION_PROGRESS
	.use opforge.assembler.layout.encoding as encoding
.endif
.endif
.endif
	.use opforge.assembler.source.control as source_control
	.use opforge.assembler.source.defines as defines
	.use opforge.assembler.symbols.binding_records as records
	.include "../debug/memory_telemetry.i"
	.include "../debug/binding_telemetry.i"
	.include "../debug/capture_telemetry.i"
	.include "../debug/capture_lifetime.i"
HEADER_BYTES = package.HEADER_BYTES
CAPTURE_RESIDENT_BYTES = 512*1024
IO_BYTES = 4096
INCLUDE_DEPTH = 8
LINE_BYTES = 4096
RECORD_BYTES = 256
RECORD_LIMIT = source.RECORD_LIMIT
CANDIDATE_LIMIT = graph.LIMIT; discovery shares the module-graph upper bound
PATH_BYTES = acquisition.PATH_BYTES
ORIGIN_LIMIT = acquisition.ORIGIN_LIMIT
STEP_BIND = 2
PROGRESS_SOURCE_BEGIN = 1
PROGRESS_SOURCE_END = 2
PROGRESS_ORDER = 10
PROGRESS_BIND = 11
PROGRESS_MATERIALIZE = 12
PROGRESS_INDEX = 13
PROGRESS_PARAMETERS = 14
PROGRESS_PREPARED = 15
PROGRESS_ASSEMBLE = 20
PROGRESS_ASSEMBLED = 21
PROGRESS_OUTPUT = 22
PROGRESS_BLOCK_WORK = 23
PROGRESS_ASSEMBLY_FAILURE = 24
PROGRESS_ASSEMBLY_NAME = 25
PROGRESS_ASSEMBLY_POSITION = 26
PROGRESS_ASSEMBLY_RECORDS = 27
PROGRESS_ASSEMBLY_SECTIONS = 28
PROGRESS_ASSEMBLY_SELECTION = 29
PROGRESS_FRAGMENT = 450
PROGRESS_PREPARED_STORE_FAILURE = 453
PROGRESS_PACKAGE = 30
PROGRESS_ASSEMBLY_RECORD_HEAD = 32
PROGRESS_ASSEMBLY_WORK = 300
PROGRESS_PREPARATION_FAILURE = 301
PROGRESS_STATEMENT_FAILURE = 316
; Captured plan owner snapshot: scalar triples, no retained buffer pointers.
PROGRESS_CAPTURED_PLAN_LINE = 317
PROGRESS_CAPTURED_PLAN_BIND = 318
PROGRESS_CAPTURED_PLAN_RESULT = 319
; Bounded setup observations precede source provenance. No release emission.
PROGRESS_FRONTEND_SIZE = 330
PROGRESS_FRONTEND_STORAGE = 331
PROGRESS_FRONTEND_BEGIN = 332
PROGRESS_SOURCE_CONTROL_BEGIN = 333
PROGRESS_INPUT_DISCOVERY = 334
PROGRESS_INPUT_CANDIDATES = 335
PROGRESS_SCOPED_ROOTS = 310
PROGRESS_SCOPED_SIZING = 311
PROGRESS_SCOPED_ITERABLE = 312
PROGRESS_SCALAR_OBSERVATIONS = 313
PROGRESS_WIDTH_REUSE = 314
STEP_INDEX = 4
STEP_SELECT = 5
STEP_PARAMETERS = 6
Span	.struct
Start	.long ?
End	.long ?
File	.long ?
	.endstruct
SPAN_BYTES = graph.SPAN_BYTES
CAPTURE_REGION_BYTES = capture.REGION_BYTES
; Report physical capture ownership. Missing any gate captures no observer
; references. Enabled operands stay below the native macro spelling budgets.
.ifndef OPFORGE_DEBUG_CONTRACTS
SOURCE_CAPTURE_SNAPSHOT	.macro boundary
.endmacro
.else
.ifndef OPFORGE_MEMORY_TELEMETRY
SOURCE_CAPTURE_SNAPSHOT	.macro boundary
.endmacro
.else
.ifndef OPFORGE_CAPTURE_TELEMETRY
SOURCE_CAPTURE_SNAPSHOT	.macro boundary
.endmacro
.else
; These are owner-local offsets/constants, never aliases to owned storage.
CAP_DIR = acquisition.State.Captures+captures.State.Store+pages.State.Directory
CAP_LINE = acquisition.State.Captures+captures.State.Line
CAP_SHIFT = pages.ROW_SHIFT
CAP_ROW = pages.ROW_BYTES
CAP_STORAGE = pages.Row.Storage
CAP_ORDER = program.State.Schedule
CAP_COUNT = program.State.ScheduleCount
SOURCE_CAPTURE_SNAPSHOT	.macro boundary
	.CAPTURE_CHUNK_SNAPSHOT .boundary, SourceAcquisition+CAP_DIR, CAP_SHIFT, CAP_ROW, CAP_STORAGE, SourceAcquisition+CAP_LINE, SourceProgram+CAP_ORDER, SourceProgram+CAP_COUNT, program.WORK_BYTES
.endmacro
.endif
.endif
.endif
; End capture snapshot wrapper.
	.include "../debug/hotspot_telemetry.i"
	.section code, kind=code
	.pub
; A0=api.Request, A1=api.Result, separate aligned caller-owned records.
; D0/CCR=api status; all other registers preserved. Borrows request storage
; for this synchronous call. One active call per loaded engine; nested or
; concurrent calls report BUSY. The result carries no engine pointers.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: facade
assemble	.block
	movem.l d1-d2/a0-a2/a6, -(sp)
	move.l a1, d0
	beq.w invalidResult
	btst #0, d0
	bne.w invalidResult
	clr.l api.Result.Status(a1)
	clr.l api.Result.Reason(a1)
	clr.l api.Result.Source(a1)
	clr.l api.Result.Line(a1)
	clr.l api.Result.Reused(a1)
	clr.l api.Result.Rebuilt(a1)
	move.l a0, d0
	beq.w invalidRequest
	btst #0, d0
	bne.w invalidRequest
	cmpi.w #api.MODE_DISCOVERY, api.Request.Mode(a0)
	bhi.w invalidRequest
	cmpi.w #profiles.COUNT, api.Request.Syntax(a0)
	bhs.w invalidRequest
	cmpi.w #api.OUTPUT_OBJECT, api.Request.OutputKind(a0)
	bhi.w invalidRequest
	movea.l a0, a2
	.exec.forbid
	tst.w ActiveRequest
	bne.w busy
	move.w #1, ActiveRequest
	.exec.permit base=a6
	move.l 12(sp), RunResult
	move.l a2, RunRequest
	movea.l a2, a0
	moveq #0, d0
	clr.l RunArchive
	bsr.w assembleWithArchives
	clr.l RunRequest
	clr.l RunResult
	clr.w ActiveRequest
	bra.w publish
busy
	.exec.permit base=a6
	moveq #api.BUSY, d0
	bra.w publish
invalidRequest
	moveq #api.INVALID_REQUEST, d0
publish
	movea.l 12(sp), a1
	move.l d0, api.Result.Status(a1)
	bra.w done
invalidResult
	moveq #api.INVALID_REQUEST, d0
done
	movem.l (sp)+, d1-d2/a0-a2/a6
	tst.l d0
	rts
	.bend  ; assemble

	.priv
	.include "driver_archives.i"

; @opforge-owner: opforge.assembler.driver
; @opforge-role: facade
assembleRequest	.block
	movem.l d1-d2/a0, -(sp)
	move.l api.Request.DefineBytes(a0), d0
	movea.l api.Request.Defines(a0), a0
	jsr defines.configure
	movea.l 8(sp), a0
	clr.w AcquiredGraphShared
	clr.w CollectHunkDebug
	clr.w ArchiveSourceReplay
	moveq #0, d2
	moveq #0, d0
attempt
	move.l d0, d1
	bsr.w executeOnce
	tst.l d0
	bpl.w done
	cmpi.l #RETRY_ARCHIVE, d0
	beq.w done
	cmpi.l #RETRY_ACQUIRED_GRAPH, d0
	beq.w graphRetry
	cmpi.l #RETRY_REFERENCE_OUTPUT, d0
	bne.w ordinaryRetry
	move.l d1, d0
	bra.w restart
ordinaryRetry
	neg.l d0
	bra.w restart
graphRetry
	addq.l #1, d2
	cmpi.l #graph.LIMIT, d2
	bhs.w unstable
	move.l d1, d0
restart
	movea.l 8(sp), a0
	bra.w attempt
unstable
	movea.l RunResult, a0
	move.l #api.FAILURE_PREPARATION, api.Result.Reason(a0)
	moveq #api.FAILED, d0
done
	move.l AcquiredParameterScope+memory.Block.Pointer, d1
	beq.w releaseRecipes
	movea.l d1, a0
	jsr scopes.release
	lea AcquiredParameterScope, a0
	jsr memory.release
releaseRecipes
	lea AcquiredUses, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	move.l d0, -(sp)
	moveq #0, d0
	jsr defines.configure
	move.l (sp)+, d0
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; assembleRequest

RETRY_LISTING = -1
RETRY_MAP_SYMBOLS = -2
RETRY_ACQUIRED_GRAPH = -3
RETRY_REFERENCE_OUTPUT = -4
RETRY_ARCHIVE = -5
; A source-selected listing or symbol map can require another preparation.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: facade
executeOnce	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l RunResult, a1
	clr.l api.Result.Reason(a1)
	clr.l api.Result.Source(a1)
	clr.l api.Result.Line(a1)
	clr.l api.Result.Reused(a1)
	clr.l api.Result.Rebuilt(a1)
	clr.l InAssembly
	clr.l SourceOrdinal
	clr.l SourceLine
	clr.w AcquiredGraphPending
	clr.l PendingAcquiredUse
	clr.w CollectListing
	clr.w RequireMapSymbols
	clr.w PrivateSourceSymbols
	clr.w RootArchiveSymbols
	clr.w RequestedHunkDebug
	cmpi.l #-RETRY_MAP_SYMBOLS, d0
	bne.w listingMode
	move.w #1, RequireMapSymbols
	bra.w listingPath
listingMode
	move.w d0, CollectListing
listingPath
	move.l api.Request.ListPath(a0), d0
	move.l d0, CliListing
	beq.w listingPolicy
	move.w #1, CollectListing
listingPolicy
	move.l api.Request.PackagePath(a0), InputName
	move.l api.Request.SourcePath(a0), EntryPath
	move.w api.Request.Mode(a0), CliMode
	move.w api.Request.WarningsAsErrors(a0), CliWarningsAsErrors
	move.l api.Request.CaptureDirectory(a0), CaptureDirectory
	move.w api.Request.ReferenceModules(a0), ReferenceModules
	tst.w ArchiveSourceReplay
	bne.w preserveSource
	tst.w CollectHunkDebug
	bne.w preserveSource
	tst.w CollectListing
	beq.w modulePolicy
preserveSource
	move.w #1, ReferenceModules  ; stored objects lack some exported labels and source rows
modulePolicy
	tst.w AcquiredGraphShared
	bne.w sharedModulePolicy
	tst.l AcquiredUses+memory.Block.Used
	beq.w incrementalPolicy
sharedModulePolicy
	move.w #1, ReferenceModules
incrementalPolicy
	move.l api.Request.IncrementalDirectory(a0), CacheSettings+moduleIncremental.Settings.Directory
	move.w api.Request.Rebuild(a0), CacheSettings+moduleIncremental.Settings.Rebuild
	move.w api.Request.Syntax(a0), CacheSettings+moduleIncremental.Settings.Syntax
	move.w api.Request.Syntax(a0), AcquisitionOptions+acquisition.Request.Syntax
	move.w api.Request.Aliases(a0), CacheSettings+moduleIncremental.Settings.Aliases
	move.w api.Request.Aliases(a0), AcquisitionOptions+acquisition.Request.Aliases
	move.w api.Request.OutputKind(a0), CliOutputKind
	lea ArtifactState+artifacts.State.Options, a1
	move.w api.Request.StartSet(a0), artifacts.Request.StartSet(a1)
	move.l api.Request.Start(a0), artifacts.Request.Start(a1)
	move.l api.Request.OutputBase(a0), artifacts.Request.Base(a1)
	move.w api.Request.OutputDefault(a0), artifacts.Request.Default(a1)
	move.w api.Request.OutputKind(a0), artifacts.Request.Kind(a1)
	move.w api.Request.Mode(a0), artifacts.Request.Mode(a1)
	move.l api.Request.OutputPath(a0), artifacts.Request.Path(a1)
	move.l a0, -(sp)
	lea MetadataConfig, a0
	jsr metadata.clear
	movea.l (sp)+, a0
	.CAPTURE_CLEAR
	.CAPTURE_STORE_CLEAR pages.diskReads, pages.diskReadBytes, pages.diskWrites, pages.diskWriteBytes, pages.faults, pages.evictions, pages.peakPayload
	.HOTSPOT_CLEAR
	.MEMORY_COUNTER_CLEAR output_spans.Events
	.MEMORY_COUNTER_CLEAR activation.Selections
	.MEMORY_COUNTER_CLEAR activation.Roots
	.MEMORY_COUNTER_CLEAR activation.GlobalSelections
	move.l api.Request.ModuleRoots(a0), CliModuleRoots
	move.l api.Request.ModuleCount(a0), CliModuleCount
	move.l api.Request.IncludeRoots(a0), CliIncludeRoots
	move.l api.Request.IncludeCount(a0), CliIncludeCount
	move.l api.Request.Defines(a0), CacheSettings+moduleIncremental.Settings.Defines
	move.l api.Request.DefineBytes(a0), CacheSettings+moduleIncremental.Settings.DefineBytes
	lea PackageSource, a1
	move.l api.Request.Catalog(a0), loader.Frame.Catalog(a1)
	move.l api.Request.CatalogBytes(a0), loader.Frame.CatalogBytes(a1)
	move.l api.Request.Cpu(a0), loader.Frame.Cpu(a1)
	move.l api.Request.Dialect(a0), loader.Frame.Dialect(a1)
	move.l api.Request.PackageRoot(a0), loader.Frame.Root(a1)
	clr.l PackageStatus
	tst.l InputName
	bne.w packageConfigured
	tst.l loader.Frame.Cpu(a1)
	beq.w invalidConfig
packageConfigured
	cmpi.w #api.OUTPUT_SOURCE, CliOutputKind
	beq.w outputConfigured
	tst.l ArtifactState+artifacts.State.Options+artifacts.Request.Path
	beq.w invalidConfig
outputConfigured
	tst.w CliMode
	beq.w configured
	cmpi.l #8, CliModuleCount
	bhi.w invalidConfig
	cmpi.l #16, CliIncludeCount
	bhi.w invalidConfig
	tst.l CliModuleCount
	beq.w includesReady
	tst.l CliModuleRoots
	beq.w invalidConfig
includesReady
	tst.l CliIncludeCount
	beq.w entryReady
	tst.l CliIncludeRoots
	beq.w invalidConfig
entryReady
	movea.l api.Request.SourcePath(a0), a1
	move.l a1, d0
	beq.w invalidConfig
	lea SourcePath, a0
	move.w #PATH_BYTES, d0
copyPath
	move.b (a1)+, (a0)+
	beq.w configured
	subq.w #1, d0
	bne.w copyPath
	bra.w invalidConfig
configured
	.MEMORY_PHASE #0
	.CAPTURE_LIFE_CLEAR
	move.l #api.FAILED, ReturnCode
	move.l #api.FAILURE_SYSTEM, FailureReason
	lea DosName, a1
	moveq #36, d0
	.exec.openLibrary
	tst.l d0
	beq.w cleanup
	move.l d0, DosBase
	bsr.w beginProgress
	move.l #api.FAILURE_PREPARATION, FailureReason
	bsr.w incrementalBegin
	bne.w failed
	tst.l CaptureDirectory
	beq.w captureConfigured
	movea.l CaptureDirectory, a0
	movea.l DosBase, a2
	jsr incrementalStore.ensureDirectory
	bne.w captureFailed
	lea PreparedStore, a0
	movea.l DosBase, a1
	movea.l CaptureDirectory, a2
	move.l #source.RECORD_LIMIT, pages.State.Limit(a0)
	move.l #4*pages.PAGE_BYTES, d0
	jsr pages.configure
	bne.w failed
	tst.w ReferenceModules
	bne.w captureConfigured
	lea PrivateRegistry, a0
	movea.l DosBase, a1
	movea.l CaptureDirectory, a2
	bsr.w configureModuleObjects
	bne.w failed
captureConfigured
	tst.w CollectListing
	beq.w sourceReady
	tst.l CaptureDirectory
	beq.w sourceReady
	lea ListingSource+listing.State.Text, a0
	movea.l DosBase, a1
	movea.l CaptureDirectory, a2
	move.l #4*pages.PAGE_BYTES, d0
	jsr pages.configure
	bne.w failed
sourceReady
	.MEMORY_CLOCK DosBase, #0
	.MEMORY_STAGE #1
	clr.w PrepStep
	bsr.w prepare
	bne.w failed
	move.w RequestedHunkDebug, d0
	cmp.w CollectHunkDebug, d0
	bls.w preparedOutput
	move.w d0, CollectHunkDebug
	move.l #RETRY_REFERENCE_OUTPUT, ReturnCode
	bra.w cleanup
preparedOutput
	; Final CPU package selection precedes emission-span capture in both entry APIs.
	lea MetadataConfig, a0
	jsr metadata.select
	tst.w CollectListing
	bne.w selectedListing
	tst.w metadata.Config.ListSet(a0)
	beq.w selectedListing
	move.l #RETRY_LISTING, ReturnCode
	bra.w cleanup
selectedListing
	tst.w PrivateSourceSymbols
	beq.w artifactsReady
	tst.w RootArchiveSymbols
	bne.w artifactsReady
	tst.l Work+assembly.Frame.SymbolRows
	beq.w artifactsReady
	move.l #RETRY_MAP_SYMBOLS, ReturnCode
	bra.w cleanup
artifactsReady
	lea ArtifactState+artifacts.State.Options, a1
	move.l #Work, artifacts.Request.Assembly(a1)
	move.l #Output, artifacts.Request.Data(a1)
	move.l #EmissionSpans, artifacts.Request.Spans(a1)
	move.l #RelocBlock, artifacts.Request.Relocs(a1)
	move.l #LinkLibraries, artifacts.Request.Libraries(a1)
	move.l #SourceAcquisition+acquisition.State.Origins, artifacts.Request.Origins(a1)
	move.l #SourceAcquisition+acquisition.State.AssetPaths, artifacts.Request.AssetPaths(a1)
	move.l RunArchive, artifacts.Request.ArchiveBuild(a1)
	move.l #Records, artifacts.Request.Records(a1)
	move.l #MetadataConfig, artifacts.Request.Config(a1)
	move.l Work+assembly.Frame.SymbolRows, artifacts.Request.SymbolRows(a1)
	move.l CliListing, artifacts.Request.ListPath(a1)
	move.l DosBase, artifacts.Request.DosBase(a1)
	lea ArtifactState, a0
	jsr artifacts.configure
	cmpi.l #artifacts.MISSING_RECORD_OUTPUT, d0
	beq.w missingRecordOutput
	tst.l d0
	bne.w failed
	movea.l EntryPath, a1
	moveq #api.LINKING, d0
	bsr.w beginModuleProgress
	move.l #api.FAILURE_ASSEMBLY, FailureReason
	.MEMORY_CLOCK DosBase, #1
	.MEMORY_PHASE #1
	.CAPTURE_LIFE_PHASE #capture_life.ASSEMBLY
	bsr.w run
	bne.w failed
	.MEMORY_PROGRESS_RECORDS DosBase, #PROGRESS_ASSEMBLED, #0, #0, Records, memory.Block.Used
	.MEMORY_CLOCK DosBase, #2
	.MEMORY_PHASE #2
	.CAPTURE_LIFE_PHASE #capture_life.OUTPUT
	.MEMORY_PROGRESS_RECORDS DosBase, #PROGRESS_OUTPUT, #0, #0, Records, memory.Block.Used
	cmpi.w #assembly.UNIT_CODE, Work+assembly.Frame.ObjectSections
	blo.w writeArtifacts
	tst.l CacheSession+moduleIncremental.Session.Hits
	beq.w writeArtifacts
	lea SourceAcquisition, a0
	lea CacheSession+moduleIncremental.Session.Sources, a1
	jsr acquisition.keepJournalInputs
	bne.w outputFailed
writeArtifacts
	lea ArtifactState, a0
	jsr artifacts.write
	bne.w outputFailed
	moveq #api.LINKED, d0
	bsr.w endModuleProgress
	tst.w CliWarningsAsErrors
	beq.w warningsReady
	lea Work, a0
	tst.l assembly.Frame.Warnings(a0)
	beq.w warningsReady
	move.l #api.FAILURE_WARNINGS, FailureReason
	move.l #WarningsFailure, d2
	bsr.w reportMessage
	bra.w cleanup
warningsReady
	lea CacheSession, a0
	jsr moduleIncremental.commitSchedule
	clr.l ReturnCode
	bra.w cleanup
captureFailed
	move.l #api.FAILURE_CAPTURE, FailureReason
	move.l #CaptureBackingFailure, d2
	bsr.w reportMessage
	bra.w cleanup
outputFailed
	move.l #api.FAILURE_OUTPUT, FailureReason
	move.l #OutputFailure, d2
	bsr.w reportMessage
	bra.w cleanup
missingRecordOutput
	move.l #api.FAILURE_OUTPUT, FailureReason
	move.l #GoFailure, d2
	bsr.w reportMessage
	bra.w cleanup
failed
	tst.b ArchivePending+archiveBuild.Dependency.Source
	beq.w ordinaryFailure
	move.l #RETRY_ARCHIVE, ReturnCode
	bra.w cleanup
ordinaryFailure
	cmpi.l #RETRY_REFERENCE_OUTPUT, ReturnCode
	beq.w cleanup
	tst.w AcquiredGraphPending
	beq.w reportPreparationFailure
	move.l #RETRY_ACQUIRED_GRAPH, ReturnCode
	bra.w cleanup
reportPreparationFailure
	tst.l PreparedStore+pages.State.Failure
	beq.w captureStatus
	.MEMORY_PROGRESS DosBase, #PROGRESS_PREPARED_STORE_FAILURE, PreparedStore+pages.State.Failure, PreparedStore+pages.State.LogicalUsed, Records+memory.Block.Used
	move.l #api.FAILURE_CAPTURE, FailureReason
	move.l #PreparedStoreFailure, d2
	bsr.w reportMessage
	bra.w cleanup
captureStatus
	move.l SourceAcquisition+acquisition.State.Captures+captures.State.Store+pages.State.Failure, d0
	beq.w sourceFailed
	move.l #CaptureIoFailure, d1
	cmpi.l #pages.FAILURE_BUDGET, d0
	beq.w captureBudgetFailed
	cmpi.l #pages.FAILURE_ALLOCATION, d0
	beq.w captureAllocationFailed
	cmpi.l #pages.FAILURE_LEASE, d0
	beq.w captureLeaseFailed
	bra.w reportCaptureFailure
captureBudgetFailed
	move.l #CaptureBudgetFailure, d1
	bra.w reportCaptureFailure
captureAllocationFailed
	move.l #CaptureAllocationFailure, d1
	bra.w reportCaptureFailure
captureLeaseFailed
	move.l #CaptureLeaseFailure, d1
reportCaptureFailure
	move.l #api.FAILURE_CAPTURE, FailureReason
	move.l d1, d2
	bsr.w reportMessage
	bra.w cleanup
sourceFailed
	tst.l PackageStatus
	beq.w reportSource
	move.l #api.FAILURE_PACKAGE, FailureReason
reportSource
	bsr.w reportFailure
	bra.w cleanup
invalidConfig
	move.l #api.INVALID_REQUEST, ReturnCode
cleanup
	cmpi.l #api.FAILED, ReturnCode
	bne.w retire
	movea.l RunResult, a0
	move.l FailureReason, api.Result.Reason(a0)
retire
	bsr.w retireAcquisitionSizing
	lea LiveRecords, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea AcquisitionDecisions, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	clr.l Work+assembly.Frame.Acquisition
	clr.l Work+assembly.Frame.AcquisitionPlace
	bsr.w incrementalFinish
	bsr.w retireSourcePublicationBorrows
	lea InterfaceSession, a0
	jsr moduleInterfaces.releaseSession
	lea PrivateRegistry, a0
	jsr moduleRegistry.release
	clr.l PrivatePublishedCount
	clr.l PrivateTextChecked
	clr.l PrivateTextUnsafe
	.CAPTURE_LIFE_PHASE #capture_life.CLEANUP
	bsr.w closeInput
	lea PreparedView, a0
	jsr views.finish
	lea PreparedStore, a0
	jsr pages.cleanup
	lea PreparedIndex, a0
	jsr blocks.release
	lea SectionClaims, a0
	jsr sectionClaims.release
	clr.l SourceSelectionPending
	tst.l FrontStarted
	beq.w freeBlocks
	lea SourceReplay, a0
	jsr replay.finish
	lea Front, a0
	jsr frontend.finish
	clr.l FrontStarted
freeBlocks
	lea MetadataConfig, a0
	jsr metadata.release
	bsr.w releaseScheduledFrontend
	bsr.w releaseCapturedSources
	jsr nameObservations.clearDemand
	bsr.w releasePackageLeases
	lea PackageSource, a0
	jsr loader.release
	lea RuntimeBlock, a0
	jsr memory.release
	lea PrepBlock, a0
	jsr memory.release
	lea Records, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea SymbolStorage, a0
	jsr storage.release
	lea ValueOwner, a0
	jsr values.release
	; Retire the borrowed symbol and package views with their owners.
	lea Context, a0
	moveq #package.CONTEXT_BYTES-1, d0
clearContext
	clr.b (a0)+
	dbra d0, clearContext
	lea Parameters, a0
	jsr memory.release
	lea Output, a0
	jsr memory.release
	lea EmissionSpans, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea ArtifactState, a0
	jsr artifacts.finish
	lea ListingSource, a0
	jsr listing.release
	lea MapSymbols, a0
	jsr symbolRows.release
	clr.l Work+assembly.Frame.SymbolRows
	lea RelocBlock, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea LinkLibraries+linklib.State.Records, a0
	jsr memory.release
	lea OriginSpans, a0
	jsr memory.release
	lea PreparedOccurrences, a0
	jsr memory.release
	lea PreparedSpellings, a0
	jsr memory.release
	lea DiagnosticSpellings, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea SourceAcquisition, a0
	jsr acquisition.finish
	lea PlannedRoots, a0
	jsr memory.release
	lea ModuleStarts, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea ModuleOwners, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	.MEMORY_PHASE #3
	move.l DosBase, d0
	beq.w done
	.CAPTURE_STORE_REPORT DosBase, pages.diskReads, pages.diskReadBytes, pages.diskWrites, pages.diskWriteBytes, pages.faults, pages.evictions, pages.peakPayload
	.MEMORY_PROGRESS DosBase, #moduleRegistry.PROGRESS_STORE_IO, moduleRegistry.DiskReads, moduleRegistry.DiskWrites, moduleRegistry.CacheHits
	.MEMORY_PROGRESS DosBase, #moduleRegistry.PROGRESS_IMPORT_TARGETS, moduleRegistry.ImportTargetHits, moduleRegistry.ImportTargetMisses, #0
	.MEMORY_PROGRESS DosBase, #moduleRegistry.PROGRESS_STORE_BYTES, moduleRegistry.DiskReadBytes, moduleRegistry.DiskWriteBytes, #0
	.CAPTURE_REPORT DosBase
	.CAPTURE_LIFE_REPORT DosBase
	.HOTSPOT_REPORT DosBase
	.MEMORY_SAVE DosBase
	bsr.w finishProgress
	movea.l d0, a1
	clr.l DosBase
	.exec.closeLibrary
done
	move.l ReturnCode, d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; executeOnce
	.include "driver_progress.i"
	.include "driver_diagnostics.i"

; Read exactly D3 bytes into D2 from the open InputHandle. D0/CCR=status.
; Preserves all other registers. No seek, whole-source buffer or byte-at-a-time I/O.
readExact	.block
	movem.l d1-d4/a0-a1/a6, -(sp)
	movea.l DosBase, a6
loop
	tst.l d3
	beq.w good
	move.l d3, d4
	.dos.read file=InputHandle
	tst.l d0
	ble.w bad
	cmp.l d4, d0
	bhi.w bad
	add.l d0, d2
	sub.l d0, d3
	bra.w loop
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a1/a6
	tst.l d0
	rts
	.bend  ; readExact

prepare	.block
	clr.l LayoutCpuRequest
	lea PackageSource, a0
	move.l DosBase, loader.Frame.DosBase(a0)
	move.l InputName, loader.Frame.Path(a0)
	clr.w loader.Frame.AllowTrailing(a0)
	tst.w CliMode
	bne.w load
	move.w #1, loader.Frame.AllowTrailing(a0)
load
	jsr loader.acquire
	move.l d0, PackageStatus
	bne.w bad
	move.l loader.Frame.Handle(a0), InputHandle
	clr.l loader.Frame.Handle(a0)  ; manifest handle transfers to this caller
	movea.l loader.Frame.Data(a0), a4
	.MEMORY_PROGRESS_BLOCK DosBase, #PROGRESS_PACKAGE, PackageSource, loader.Frame.Storage, loader.Frame.Bytes, loader.Frame.ReadCalls
	movea.l a4, a0
	jsr nameObservations.prepareDemand
	jsr frontend.scratchSize
	.MEMORY_SETUP_RESULT DosBase, #PROGRESS_FRONTEND_SIZE
	bne.w closeBad
	move.l d1, d0
	lea PrepBlock, a0
	jsr memory.reserveExact
	.MEMORY_SETUP_RESULT DosBase, #PROGRESS_FRONTEND_STORAGE
	bne.w closeBad
	lea PrepBlock, a0
	movea.l memory.Block.Pointer(a0), a1
	lea Front, a0
	move.l a4, frontend.Frame.Package(a0)
	move.l a1, frontend.Frame.Scratch(a0)
	move.l #activatePackage, frontend.Frame.SwitchPackage(a0)
	move.l #packageForLayout, Work+assembly.Frame.SwitchPackage
	clr.w Work+assembly.Frame.ActionPackages
	; Source roots/candidate count are planned before physical-owner configure.
	.MEMORY_STAGE #0
	cmpi.w #2, CliMode
	beq.w cliDiscovery
	tst.w CliMode
	beq.w readManifest
	move.l #1, SourceCount
	move.l #1, GraphMode
	clr.l DiscoverMode
	bsr.w planExplicitSources
	bne.w closeBad
	move.l SourceCount, d0
	bra.w sourceCountReady
cliDiscovery
	.MEMORY_STAGE #6
	bsr.w prepareCliInputs
	.MEMORY_SETUP_RESULT DosBase, #PROGRESS_INPUT_DISCOVERY
	.MEMORY_PROGRESS DosBase, #PROGRESS_INPUT_CANDIDATES, SourceCount, #0, #0
	.MEMORY_STAGE #0
	bne.w closeBad
	bra.w rootsDone
readManifest
	move.l #ManifestWord, d2
	moveq #2, d3
	bsr.w readExact
	bne.w closeBad
	moveq #0, d0
	move.w ManifestWord, d0
	move.l d0, d1
	andi.l #$8000, d1
	move.l d1, GraphMode
	move.l d0, d1
	andi.l #$4000, d1
	move.l d1, DiscoverMode
	andi.l #$3fff, d0
	beq.w closeBad
	move.l d0, SourceCount
	tst.l DiscoverMode
	bne.w discoverManifest
	tst.l GraphMode
	beq.w sourceCountReady
	bsr.w planExplicitSources
	bne.w closeBad
	move.l SourceCount, d0
	bra.w sourceCountReady
discoverManifest
	tst.l GraphMode
	beq.w closeBad
	cmpi.l #2, d0
	blo.w closeBad
	move.l d0, SearchPathCount
	bsr.w readManifestPath
	bne.w closeBad
	lea SourceProgram, a0
	lea SourcePath, a1
	jsr program.addEntry
	bne.w closeBad
	subq.l #1, SearchPathCount
searchRoot
	bsr.w readManifestPath
	bne.w closeBad
	lea SourceProgram, a0
	lea SourcePath, a1
	movea.l DosBase, a2
	.MEMORY_STAGE #6
	jsr program.scanRoot
	.MEMORY_STAGE #0
	bne.w closeBad
	subq.l #1, SearchPathCount
	bne.w searchRoot
	move.l #ManifestWord, d2
	moveq #2, d3
	bsr.w readExact
	bne.w closeBad
	moveq #0, d0
	move.w ManifestWord, d0
	cmpi.l #16, d0
	bhi.w closeBad
	move.l d0, RootCount
	move.l d0, IncludeRootsRemaining
	lsl.l #8, d0
	lea PlannedRoots, a0
	jsr memory.reserveExact
	bne.w closeBad
	move.l RootCount, d0
	lsl.l #8, d0
	move.l d0, memory.Block.Used(a0)
includeRoot
	tst.l IncludeRootsRemaining
	beq.w rootsDone
	bsr.w readManifestPath
	bne.w closeBad
	bsr.w savePlannedRoot
	bne.w closeBad
	subq.l #1, IncludeRootsRemaining
	bra.w includeRoot
rootsDone
	tst.w CliMode
	bne.w candidateCountReady
	movea.l DosBase, a6
	move.l InputHandle, d1
	move.l #ManifestWord, d2
	moveq #1, d3
	.dos.read
	tst.l d0
	bne.w closeBad
candidateCountReady
	lea SourceProgram, a0
	jsr program.sealPaths
	bne.w closeBad
	move.l d1, d0
sourceCountReady
	move.l d0, SourceCount
	lea SourceProgram, a0
	jsr program.configurationContext
	movea.l a1, a0
	bsr.w beginSourceAcquisition
	bne.w closeBad
	bsr.w beginRootFrontend
	bne.w closeBad
	tst.l GraphMode
	bne.w graphAcquisition
	bsr.w prepareSequentialSources
	bne.w closeBad
	bra.w sourcesPrepared
graphAcquisition
	bsr.w prepareOrderedSources
	bne.w closeBad
sourcesPrepared
	move.l SourceCount, SourceOrdinal
	.MEMORY_STAGE #5
	bsr.w closeInput
	bne.w bad
	move.w #STEP_BIND, PrepStep
	.MEMORY_PROGRESS_RECORDS DosBase, #PROGRESS_ORDER, SourceOrdinal, SourceLine, Records, memory.Block.Used
	bsr.w completeRootRecords
	bne.w completionBad
	bsr.w archiveNeedsSource
	bne.w bad
	bsr.w sealAcquisitionBindings
	bne.w completionBad
	lea Front, a0
	.MEMORY_PROGRESS_RECORDS DosBase, #PROGRESS_BIND, SourceOrdinal, SourceLine, Records, memory.Block.Used
	move.l frontend.Frame.NameCount(a0), NameCount
	move.w #STEP_INDEX, PrepStep
	.MEMORY_PROGRESS_RECORDS DosBase, #PROGRESS_MATERIALIZE, SourceOrdinal, SourceLine, Records, memory.Block.Used
	tst.l GraphMode
	beq.w ordinaryIndex
	movea.l Front+frontend.Frame.Scratch, a0
	tst.l frontend.SCOPE_STATE+scopes.SECTION_STATE+sectionPrepare.State.LogicalDeclared(a0)
	beq.w ordinaryIndex
	bsr.w captureLogicalSelection
	bne.w completionBad
	bra.w blocksSelected
ordinaryIndex
	tst.l CaptureDirectory
	beq.w indexContiguous
	bsr.w indexPreparedStore
	bne.w completionBad
	bra.w blocksSelected
indexContiguous
	lea Records, a0
	movea.l memory.Block.Pointer(a0), a1
	move.l memory.Block.Used(a0), d0
	lea Front, a0
	jsr frontend.indexBlocks
	bne.w completionBad
	tst.l d1
	beq.w blocksSelected
	tst.l GraphMode
	beq.w blocksSelected
	move.w #STEP_SELECT, PrepStep
	lea Records, a0
	movea.l memory.Block.Pointer(a0), a1
	move.l memory.Block.Used(a0), d0
	lea Front, a0
	jsr frontend.selectBlocks
	bne.w completionBad
	.MEMORY_PROGRESS DosBase, #PROGRESS_BLOCK_WORK, blocks.QueueAdds, blocks.Scanned, blocks.Marks
blocksSelected
	move.w #STEP_PARAMETERS, PrepStep
	.MEMORY_PROGRESS_RECORDS DosBase, #PROGRESS_INDEX, SourceOrdinal, SourceLine, Records, memory.Block.Used
	lea Front, a0
	jsr frontend.parameterBytes
	move.l d0, ParameterBytes
	move.l d1, ParameterCount
	tst.l d0
	beq.w parametersSaved
	lea Parameters, a0
	jsr memory.reserve
	bne.w completionBad
	movea.l memory.Block.Pointer(a0), a1
	lea Front, a0
	move.l ParameterBytes, d0
	jsr frontend.copyParameters
	bne.w completionBad
parametersSaved
	; Numeric member fallbacks outlive preparation; values own their copied plans.
	lea ValueOwner, a0
	move.l NameCount, d0
	jsr values.init
	bne.w completionBad
	lea Front, a0
	lea ValueOwner, a1
	jsr frontend.exportBindings
	bne.w completionBad
	jsr frontend.exportSeeds
	bne.w completionBad
	; Export field identities before discarding the lexical binding arena.
	move.l NameCount, d0
	add.l d0, d0
	lea SymbolStorage+storage.State.MemberKeys, a0
	jsr memory.reserve
	bne.w completionBad
	movea.l memory.Block.Pointer(a0), a1
	move.l NameCount, d0
	add.l d0, d0
	move.l d0, memory.Block.Used(a0)
	lea Front, a0
	jsr frontend.copyMemberKeys
	bne.w completionBad
	.MEMORY_PROGRESS_RECORDS DosBase, #PROGRESS_PARAMETERS, SourceOrdinal, SourceLine, Records, memory.Block.Used
	lea PlannedRoots, a0
	jsr memory.release
	bsr.w privateRetainKnown
	movea.l Front+frontend.Frame.Scratch, a0
	adda.l #frontend.SCOPE_STATE+scopes.SECTION_STATE, a0
	move.w sectionPrepare.State.GeometryRequests(a0), d0
	btst #sectionPrepare.HUNK_LINES_BIT, d0
	beq.w checkListingSymbols
	move.w #source.HUNK_DEBUG_LINE, RequestedHunkDebug
	btst #sectionPrepare.HUNK_SYMBOLS_BIT, d0
	beq.w checkListingSymbols
	move.w #source.HUNK_DEBUG_FULL, RequestedHunkDebug
	bset #sectionPrepare.MAP_SYMBOLS_BIT, d0
checkListingSymbols
	; A missing Hunk selection keeps the original CODE context underneath
	; switching sections. An explicit selection keeps its own order.
	clr.l Work+assembly.Frame.OpeningHunk
	move.l sectionPrepare.State.ChipSlots(a0), ArtifactState+artifacts.State.ChipSlots
	move.l sectionPrepare.State.FastSlots(a0), ArtifactState+artifacts.State.FastSlots
	tst.w sectionPrepare.State.OutputCount(a0)
	bne.w outputPolicy
	tst.w sectionPrepare.State.OutputSeen(a0)
	bne.w openingHunk
	cmpi.w #api.OUTPUT_HUNK, CliOutputKind
	beq.w openingHunk
	cmpi.w #api.OUTPUT_OBJECT, CliOutputKind
	bne.w outputPolicy
openingHunk
	tst.w sectionPrepare.State.ExplicitSection(a0)
	bne.w completionBad
	cmpi.w #source.SECTION_CAPACITY, sectionPrepare.State.SlotCount(a0)
	bhs.w completionBad
	move.l #1, Work+assembly.Frame.OpeningHunk
outputPolicy
	lea sectionPrepare.UNIT_NAMES(a0), a1
	clr.w Work+assembly.Frame.ObjectSections
	clr.l Work+assembly.Frame.UnitNames
	btst #sectionPrepare.OBJECT_BIT, d0
	beq.w noObjectDeclaration
	move.w #assembly.UNIT_SECTIONS, Work+assembly.Frame.ObjectSections
	tst.l sectionPrepare.State.LogicalDeclared(a0)
	bne.w completionBad
	cmpi.w #api.OUTPUT_SOURCE, CliOutputKind
	beq.w unit
	cmpi.w #api.OUTPUT_HUNK, CliOutputKind
	beq.w requireOpening
	cmpi.w #api.OUTPUT_OBJECT, CliOutputKind
	bne.w completionBad
	bra.w requireOpening
noObjectDeclaration
	cmpi.w #api.OUTPUT_OBJECT, CliOutputKind
	bne.w ordinaryOutput
requireOpening
	tst.l Work+assembly.Frame.OpeningHunk
	beq.w completionBad
	move.w #assembly.UNIT_CODE, Work+assembly.Frame.ObjectSections
	bra.w unit
ordinaryOutput
	tst.l memory.Block.Used(a1)
	bne.w completionBad
	bra.w listingSymbols
unit
	; Publish the chosen mode and its declarations together, once per root.
	lea ArtifactState+artifacts.State.UnitNames, a2
	move.l a2, Work+assembly.Frame.UnitNames
	move.l memory.Block.Pointer(a1), memory.Block.Pointer(a2)
	move.l memory.Block.Capacity(a1), memory.Block.Capacity(a2)
	move.l memory.Block.Used(a1), memory.Block.Used(a2)
	clr.l memory.Block.Pointer(a1)
	clr.l memory.Block.Capacity(a1)
	clr.l memory.Block.Used(a1)
	bset #sectionPrepare.MAP_SYMBOLS_BIT, d0
listingSymbols
	tst.w CollectListing
	beq.w outputViews
	bset #sectionPrepare.MAP_SYMBOLS_BIT, d0
outputViews
	tst.w d0
	beq.w outputNamesReady
	btst #sectionPrepare.MAP_SYMBOLS_BIT, d0
	beq.w geometryNamesOnly
	move.l #MapSymbols, Work+assembly.Frame.SymbolRows
	move.l #PreparedOccurrences, MapSymbols+symbolRows.State.Occurrences
	move.l #PreparedSpellings, MapSymbols+symbolRows.State.Spellings
geometryNamesOnly
	lea ArtifactState+artifacts.State.GeometryNames, a1
	jsr sectionPrepare.takeGeometryNames
	bne.w completionBad
outputNamesReady
	tst.l Work+assembly.Frame.SymbolRows
	bne.w occurrenceRowsReady
	lea PreparedOccurrences, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea PreparedSpellings, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
occurrenceRowsReady
	bsr.w retireSourcePublicationBorrows
	lea SourceReplay, a0
	jsr replay.finish
	lea Front, a0
	jsr frontend.finish
	clr.l FrontStarted
	clr.l ProducerSession+producer.Session.RootFront
	clr.l ProducerSession+producer.Session.RootSink
	clr.l ProducerSession+producer.Session.RootScope
	clr.l ProducerSession+producer.Session.Acquisition
	bsr.w releaseScheduledFrontend
	; Keep bounded origin filenames for diagnostics through assembly and output.
	; They never participate in packed execution; final cleanup releases them.
	lea PrepBlock, a0
	jsr memory.release
	lea SourceAcquisition, a0
	jsr acquisition.retireReaders
	bne.w bad
	tst.l CaptureDirectory
	beq.w recordsRebuilt
	bsr.w materializePreparedStore
	bne.w bad
recordsRebuilt
	tst.l SourceSelectionPending
	beq.w discoveryReady
	bsr.w prepareSelectionDiscovery
	bne.w bad
discoveryReady
	jsr nameObservations.clearDemand
	; Retained CPU controls need the initial dictionary for layout admission.
	movea.l PackageSource+loader.Frame.Data, a4
	tst.w Front+frontend.Frame.DeferredCpu
	bne.w retainAlternates
	lea PackageSource, a0
	lea RuntimeBlock, a1
	jsr loader.retainRuntime
	bne.w bad
	movea.l RuntimeBlock+memory.Block.Pointer, a4
retainAlternates
	bsr.w retainPackageLeases
	bne.w bad
	lea Records, a0
	.MEMORY_LAYOUT package.Header.RuntimeBytes(a4), memory.Block.Used(a0), SourceBytes
	.MEMORY_PROGRESS_RECORDS DosBase, #PROGRESS_PREPARED, #0, #0, Records, memory.Block.Used
	lea Front, a0
	clr.l frontend.Frame.Package(a0)
	clr.l frontend.Frame.Source(a0)
	clr.l frontend.Frame.SourceBytes(a0)
	clr.l frontend.Frame.Scratch(a0)
	clr.l frontend.Frame.Output(a0)
	moveq #0, d0
	rts
completionBad
	clr.l SourceOrdinal
	clr.l SourceLine
	bra.w bad
closeBad
	; execute reports the still-live source path, then performs all cleanup.
bad
	; Retain partial packed-record and source counts in debug telemetry on a
	; preparation failure, before execute releases the owned buffers.
	.MEMORY_LAYOUT #0, Records+memory.Block.Used, SourceBytes
	moveq #1, d0
	rts
	.bend  ; prepare

; A first-section index can use exact root rows if the output has no other
; symbol consumers and no private module contributes to that concrete section.
; Public object addresses in all selected sections still seed reachability.
; D0/CCR indicates whether this execution must restart with source replay.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: facade
archiveNeedsSource	.block
	tst.l PrivateRegistry+moduleRegistry.State.Modules+memory.Block.Used
	beq.w ready
	movea.l Front+frontend.Frame.Scratch, a0
	adda.l #frontend.SCOPE_STATE+scopes.SECTION_STATE, a0
	move.w sectionPrepare.State.GeometryRequests(a0), d0
	btst #sectionPrepare.HUNK_LIBRARY_ROOTS_BIT, d0
	beq.w ready
	btst #sectionPrepare.ALL_SYMBOL_ROWS_BIT, d0
	bne.w replay
	btst #sectionPrepare.HUNK_SYMBOLS_BIT, d0
	bne.w replay
	tst.w CollectListing
	bne.w replay
	tst.l sectionPrepare.State.LogicalDeclared(a0)
	bne.w replay
	tst.w sectionPrepare.State.OutputCount(a0)
	beq.w replay
	moveq #0, d1
	move.b sectionPrepare.OUTPUT_SLOTS(a0), d1
	lea PrivateRegistry, a0
	jsr moduleRegistry.sectionUnshared
	bne.w replay
	move.w #1, RootArchiveSymbols
	bra.w ready
replay
	move.w #1, ArchiveSourceReplay
	move.l #RETRY_REFERENCE_OUTPUT, ReturnCode
	moveq #1, d0
	rts
ready
	moveq #0, d0
	rts
	.bend  ; archiveNeedsSource

; Configure the CLI's preparation-only discovery and include search storage.
; D0/CCR=status. The caller owns all blocks and releases them on either path.
prepareCliInputs	.block
	move.l #1, GraphMode
	move.l #1, DiscoverMode
	lea OrderPlan, a1
	move.l DosBase, program.PlanInput.Dos(a1)
	move.l #SourcePath, program.PlanInput.Entry(a1)
	move.l CliModuleRoots, program.PlanInput.Roots(a1)
	move.l CliModuleCount, program.PlanInput.Count(a1)
	lea SourceProgram, a0
	jsr program.plan
	bne.w bad
	move.l d1, SourceCount
	move.l CliIncludeCount, RootCount
	move.l RootCount, d0
	lsl.l #8, d0
	lea PlannedRoots, a0
	jsr memory.reserveExact
	bne.w bad
	move.l RootCount, d0
	lsl.l #8, d0
	move.l d0, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	movea.l CliIncludeRoots, a0
	bsr.w copy
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; prepareCliInputs

; Consume one explicit manifest path and open that actual guest file.
; The manifest remains open independently. Each source has fresh buffered I/O.

; Read and validate a manifest path without opening it. D0/CCR=status.
readManifestPath	.block
	move.l #ManifestWord, d2
	moveq #2, d3
	bsr.w readExact
	bne.w bad
	moveq #0, d4
	move.w ManifestWord, d4
	beq.w bad
	cmpi.l #255, d4
	bhi.w bad
	move.l #SourcePath, d2
	move.l d4, d3
	bsr.w readExact
	bne.w bad
	lea SourcePath, a0
	move.l d4, d0
check
	move.b (a0)+, d1
	cmpi.b #32, d1
	blo.w bad
	cmpi.b #126, d1
	bhi.w bad
	subq.l #1, d0
	bne.w check
	clr.b (a0)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; readManifestPath

closeInput	.block
	movea.l DosBase, a6
	move.l InputHandle, d1
	beq.w good
	clr.l InputHandle
	.dos.close
	tst.l d0
	beq.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; closeInput

run	.block
	move.l #1, InAssembly
	.MEMORY_PROGRESS_RECORDS DosBase, #PROGRESS_ASSEMBLE, #0, #0, Records, memory.Block.Used
	lea Work, a0
	clr.w assembly.Frame.Failure(a0)
	move.l #-1, assembly.Frame.RecordOffset(a0)
	move.l NameCount, d0
	beq.w bad
	cmpi.l #65536, d0
	bhi.w bad
	lea Context, a1
	move.l #ValueOwner, package.Context.Owner(a1)
	lea SymbolStorage, a0
	jsr storage.grow
	bne.w bad
	lea Context, a0
	lea Parameters, a1
	move.l memory.Block.Pointer(a1), package.Context.Parameters(a0)
	move.l ParameterCount, package.Context.ParameterCount(a0)
	move.l ParameterBytes, package.Context.ParameterBytes(a0)
	move.l RuntimeBlock+memory.Block.Pointer, d0
	bne.w runtimePackage
	move.l PackageSource+loader.Frame.Data, d0
	move.l #-1, LayoutCpuRequest
runtimePackage
	move.l d0, package.Context.Package(a0)
	lea Work, a0
	clr.l assembly.Frame.Store(a0)
	lea Records, a1
	move.l memory.Block.Pointer(a1), assembly.Frame.Records(a0)
	move.l memory.Block.Used(a1), assembly.Frame.RecordBytes(a0)
	lea ModuleStarts, a1
	move.l memory.Block.Pointer(a1), assembly.Frame.ModuleStarts(a0)
	move.l memory.Block.Used(a1), d0
	lsr.l #2, d0
	move.l d0, assembly.Frame.ModuleCount(a0)
	move.l #Context, assembly.Frame.Context(a0)
	move.l #ArtifactState+artifacts.State.ResolvedOutputs, assembly.Frame.OutputRecords(a0)
	move.l #LinkLibraries, assembly.Frame.LinkLibraries(a0)
	move.l #allocateOutput, assembly.Frame.Allocate(a0)
	move.l #acquisition.readAsset, assembly.Frame.AssetRead(a0)
	move.l #SourceAcquisition, assembly.Frame.AssetContext(a0)
	move.l #appendReloc, assembly.Frame.AddReloc(a0)
	move.l #reportWarning, assembly.Frame.Warn(a0)
	lea Front, a1
	move.w frontend.Frame.AsciiName(a1), assembly.Frame.AsciiName(a0)
	move.w frontend.Frame.PetsciiName(a1), assembly.Frame.PetsciiName(a0)
	lea SymbolStorage+storage.State.MemberKeys, a1
	move.l memory.Block.Pointer(a1), assembly.Frame.MemberKeys(a0)
	clr.l assembly.Frame.Emitted(a0)
	clr.l assembly.Frame.Instruction(a0)
	clr.l assembly.Frame.Listing(a0)
	clr.l assembly.Frame.AddressedFlat(a0)
	tst.w CliMode
	beq.w listingSpans
	lea MetadataConfig+metadata.Config.Effective, a1
	cmpi.w #output_plan.BIN, CliOutputKind
	beq.w sourceHexSpans  ; explicit BIN suppresses source metadata BINs
	move.l metadata.Config.BinCount(a1), assembly.Frame.AddressedFlat(a0)
	bne.w listingSpans
sourceHexSpans
	cmpi.w #record_output.HEX, CliOutputKind
	beq.w listingSpans  ; explicit HEX owns the record format
	tst.w metadata.Config.HexSet(a1)
	beq.w listingSpans
	move.l #1, assembly.Frame.AddressedFlat(a0)
listingSpans
	tst.w CollectListing
	beq.w ordinarySpans
	move.l #ListingSource, assembly.Frame.Listing(a0)
	bra.w captureSpans
ordinarySpans
	cmpi.w #output_plan.BIN, CliOutputKind
	beq.w captureSpans
	tst.w CliOutputKind
	beq.w captureSpans  ; harness auto may select raw-PC flat output
	cmpi.w #record_output.HEX, CliOutputKind
	beq.w captureSpans
	cmpi.w #record_output.SREC, CliOutputKind
	beq.w captureSpans
	tst.l assembly.Frame.AddressedFlat(a0)
	beq.w assemble
captureSpans
	move.l #appendEmission, assembly.Frame.Emitted(a0)
assemble
	lea Work, a0
	tst.w CollectHunkDebug
	beq.w noHunkObserver
	move.l #appendHunkEmission, assembly.Frame.Emitted(a0)
noHunkObserver
	move.l #PrivateRegistry, assembly.Frame.Registry(a0)
	clr.l assembly.Frame.Seed(a0)
	tst.l PrivatePublishedCount
	beq.w incomingReady
	move.l #privateGlobalSeed, assembly.Frame.Seed(a0)
incomingReady
	tst.l SourceSelectionPending
	beq.w selectedAssembly
	bsr.w resolveLogicalSelection
	bne.w bad
	lea Work, a0
selectedAssembly
	jsr assembly.assemble
	beq.w appendSymbols
	bsr.w admitLayoutCpu
	bne.w assembled
	bra.w selectedAssembly
appendSymbols
	tst.w RootArchiveSymbols
	bne.w rootSymbolsReady
	movea.l Work+assembly.Frame.SymbolRows, a0
	cmpa.w #0, a0
	beq.w assembled
	tst.l PrivatePublishedCount
	beq.w assembled
	lea PrivateRegistry, a1
	jsr providerSymbols.append
	bra.w assembled
rootSymbolsReady
	moveq #0, d0
assembled
	.MEMORY_PROGRESS DosBase, #PROGRESS_WIDTH_REUSE, assembly.WidthQueries, assembly.WidthStores, assembly.WidthHits
	.MEMORY_PROGRESS DosBase, #PROGRESS_ASSEMBLY_WORK, assembly.TraversalPasses, assembly.TraversalRecords, PrivatePublishedCount
	.MEMORY_PROGRESS DosBase, #PROGRESS_SCOPED_ROOTS, activation.Selections, activation.Roots, activation.GlobalSelections
	.MEMORY_PROGRESS DosBase, #PROGRESS_SCOPED_SIZING, assembly.SizingPasses, branches.DeferredEvaluations, #0
	.MEMORY_PROGRESS DosBase, #PROGRESS_SCOPED_ITERABLE, repetition.IterableScopes, repetition.IterableBindings, #0
	.MEMORY_PROGRESS DosBase, #PROGRESS_SCALAR_OBSERVATIONS, scalar_observations.ActivePasses, scalar_observations.ChangedRows, scalar_observations.RestoredRows
	rts
bad
	moveq #1, d0
	rts
	.bend  ; run

; A0=assembly.Frame,D2=buffer offset,D4=nonzero statement byte source.
; Observe only initialized code statements in selected sections.
; D0/CCR=status; other registers preserved.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
appendHunkEmission	.block
	movem.l d1-d7/a0-a3, -(sp)
	tst.l d4
	beq.w skip
	movea.l assembly.Frame.Sections(a0), a1
	tst.w sections.State.Active(a1)
	beq.w skip
	tst.w sections.State.HunkSelected(a1)
	beq.w skip
	cmpi.w #1, sections.State.ActiveKind(a1)
	bne.w skip
	moveq #0, d5
	move.w sections.State.HunkCurrent(a1), d5
	move.l d5, d0
	mulu.w #sections.SLOT_BYTES, d0
	lea sections.SLOTS(a1), a3
	adda.l d0, a3
	move.l d2, d6
	sub.l sections.SectionSlot.Start(a3), d6
	bcs.w bad
	moveq #0, d7
	move.w assembly.Frame.Line(a0), d7
	beq.w skip
	move.l assembly.Frame.RecordOffset(a0), d0
	lea SourceReplay, a0
	jsr replay.preparedLocation
	bne.w bad
	lea ArtifactState+artifacts.State.HunkDebugRows, a0
	move.l d5, d0
	move.l d2, d1
	move.l d7, d2
	move.l d6, d3
	jsr hunkInfo.append
	bra.w restore
skip
	moveq #0, d0
	bra.w restore
bad
	moveq #1, d0
restore
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	bne.w failed
	bra.w appendEmission
failed
	rts
	.bend  ; appendHunkEmission

; A0=assembly.Frame,D1=address,D2=buffer offset,D3=initialized bytes.
; Capture numeric final-pass spans for requested addressed or flat output.
; D0/CCR=status; other registers preserved. Section-owned binary/Hunk geometry
; stays in its existing owner. Hunk listings also use placed image spans.
appendEmission	.block
	movem.l a0-a1, -(sp)
	movea.l assembly.Frame.Listing(a0), a1
	cmpa.w #0, a1
	beq.w imageSpan
	move.l assembly.Frame.RecordOffset(a0), d0
	movea.l a1, a0
	jsr listing.observeBytes
	movea.l (sp), a0
	bne.w done
imageSpan
	movea.l assembly.Frame.Sections(a0), a1
	tst.l assembly.Frame.AddressedFlat(a0)
	bne.w addressed
	tst.w sections.State.OutputSeen(a1)
	beq.w outputFormat
	tst.l assembly.Frame.Listing(a0)
	bne.w addressed
	bra.w sectionPayload
outputFormat
	cmpi.w #output_plan.BIN, CliOutputKind
	beq.w addressed
	tst.w CliOutputKind
	bne.w addressed
	tst.w sections.State.Mode(a1)  ; harness auto retains section-owned output
	bne.w sectionPayload
	bra.w capture
addressed
	tst.w sections.State.Mode(a1)
	beq.w capture
	tst.w sections.State.Active(a1)
	beq.w capture  ; ambient PC emissions are not section-owned
	; Section payload exists independently of the global addressed image.
	; Mapping and object routing already expose the canonical destination.
	moveq #0, d0
	move.w sections.State.HunkCurrent(a1), d0
	movea.l a1, a0
	jsr placement.hasPlace
	cmpi.l #placement.PLACE_ABSENT, d0
	beq.w sectionPayload  ; valid section payload with no global image bytes
	tst.l d0
	bne.w done  ; malformed completed geometry is a real observation failure
capture
	lea EmissionSpans, a0
	jsr output_spans.append
	bra.w done
sectionPayload
	moveq #0, d0
done
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; appendEmission

; Assembly sizing-pass callback. D0=needed bytes,A0=Frame; other registers preserved.
; Reserve the exact resident size or attach a scratch store for large Hunk output.
; D0/CCR=status on return.
allocateOutput	.block
	movem.l d1-d2/a0-a2, -(sp)
	movea.l a0, a2
	cmpi.l #memory.LIMIT, d0
	bls.w resident
	movea.l CaptureDirectory, a1
	lea ArtifactState, a0
	jsr artifacts.configureBacking
	bra.w done
resident
	lea Output, a0
	jsr memory.reserveExact
	bne.w done
	move.l memory.Block.Pointer(a0), assembly.Frame.Output(a2)
	move.l memory.Block.Capacity(a0), assembly.Frame.Capacity(a2)
done
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	rts
	.bend  ; allocateOutput

; A0=assembly.Frame,D0=source slot,D1=target slot,D2=section offset,D5=flags.
; Append an offset-based relocation while pass two emits in section order.
appendReloc	.block
	movem.l d1-d7/a0-a6, -(sp)
	cmpi.l #sections.SLOT_COUNT, d0
	bhs.w bad
	cmpi.l #sections.SLOT_COUNT, d1
	blo.w targetReady
	cmpi.l #source.LINKLIB_FIRST_TARGET, d1
	blo.w bad
	move.l d1, d3
	subi.l #source.LINKLIB_FIRST_TARGET, d3
	cmp.l LinkLibraries+linklib.State.Count, d3
	bhs.w bad
	btst #assembly.OUTPUT_RELOC_FLAT_ONLY_BIT, d5
	bne.w bad
targetReady
	move.l d0, d6
	move.l d1, d7
	move.l d2, d4
	lea RelocBlock, a0
	move.l memory.Block.Used(a0), d0
	add.l #assembly.OUTPUT_RELOC_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	lea RelocBlock, a0
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	move.b d6, assembly.OutputReloc.Source(a1)
	move.b d7, assembly.OutputReloc.Target(a1)
	move.l d4, assembly.OutputReloc.Offset(a1)
	move.w d5, assembly.OutputReloc.Flags(a1)
	addi.l #assembly.OUTPUT_RELOC_BYTES, memory.Block.Used(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; appendReloc

; D0 bytes A0->A1, distinct allocations. Clobbers D0/A0/A1/CCR.
copy	.block
	tst.l d0
	beq.w done
loop
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w loop
done
	rts
	.bend  ; copy
	.include "driver_prepared_store.i"
	.include "driver_selection.i"
	.include "driver_lexical_store.i"
	.include "driver_packages.i"
	.include "source/live_sizing.i"
; @opforge-owner: opforge.assembler.source.program
; @opforge-role: delegation
planExplicitSources	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l SourceCount, d6
	beq.w bad
	cmpi.l #acquisition.ORIGIN_LIMIT, d6
	bhi.w bad
	move.l d6, d0
	lsl.l #8, d0
	lea ExplicitPaths, a0
	jsr memory.reserveExact
	bne.w bad
	move.l d6, d0
	lsl.l #8, d0
	move.l d0, memory.Block.Used(a0)
	moveq #0, d7
next
	cmp.l d6, d7
	bhs.w complete
	tst.w CliMode
	bne.w pathReady
	bsr.w readManifestPath
	bne.w bad
pathReady
	move.l d7, d0
	lsl.l #8, d0
	movea.l ExplicitPaths+memory.Block.Pointer, a1
	adda.l d0, a1
	lea SourcePath, a0
	move.l #PATH_BYTES, d0
	bsr.w copy
	addq.l #1, d7
	bra.w next
complete
	tst.w CliMode
	bne.w adopt
	movea.l DosBase, a6
	move.l InputHandle, d1
	move.l #ManifestWord, d2
	moveq #1, d3
	.dos.read
	tst.l d0
	bne.w bad
adopt
	moveq #program.MANIFEST, d2
	cmpi.w #1, CliMode
	bne.w modeReady
	moveq #program.SINGLE, d2
modeReady
	lea SourceProgram, a0
	lea ExplicitPaths, a1
	move.l d6, d1
	jsr program.adoptPaths
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; planExplicitSources

; @opforge-owner: opforge.assembler.source.replay
; @opforge-role: delegation
replayCapturedSpan	.block
	movem.l a0-a1, -(sp)
	movea.l a0, a1
	lea SourceReplay, a0
	jsr replay.span
	bsr.w retireAcquisitionSizing
	beq.w done
	move.l SourceReplay+replay.State.Origin, OriginId
	move.l SourceReplay+replay.State.Origin, SourceOrdinal
	move.l SourceReplay+replay.State.Line, SourceLine
done
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; replayCapturedSpan

; @opforge-owner: opforge.assembler.source.program
; @opforge-role: delegation
releaseScheduledFrontend	.block
	move.w ccr, -(sp)
	movem.l d0/a0, -(sp)
	lea SourceProgram, a0
	jsr program.finish
	movem.l (sp)+, d0/a0
	move.w (sp)+, ccr
	rts
	.bend  ; releaseScheduledFrontend

; @opforge-owner: opforge.assembler.source.acquisition
; @opforge-role: delegation
releaseCapturedSources	.block
	movem.l d1-d7/a0-a6, -(sp)
	.CAPTURE_LIFE_PHASE #capture_life.CAPTURE_RELEASE
	lea SourceAcquisition, a0
	jsr acquisition.retireCaptures
	bne.w done
	.SOURCE_CAPTURE_SNAPSHOT CAPTURE_RELEASE
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; releaseCapturedSources

; @opforge-owner: opforge.assembler.source.program
; @opforge-role: delegation
orderFailureLocation	.block
	movem.l d0-d1/a0-a1, -(sp)
	lea SourceProgram, a0
	jsr program.failureView
	move.l acquisition.Result.Origin(a1), d0
	move.l d0, OriginId
	bne.w originReady
	move.l acquisition.Result.Owner(a1), d0
originReady
	move.l d0, SourceOrdinal
	move.l acquisition.Result.Line(a1), SourceLine
	move.l acquisition.Result.LexerStatus(a1), d0
	beq.w path
	move.l d0, Front+frontend.Frame.LexerStatus
	move.l acquisition.Result.LexerOffset(a1), Front+frontend.Frame.LexerOffset
path
	lea acquisition.Result.Path(a1), a0
	lea SourcePath, a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	movem.l (sp)+, d0-d1/a0-a1
	rts
	.bend  ; orderFailureLocation

; Configure one synchronous source program; callback owns private publication.
; @opforge-owner: opforge.assembler.source.program
; @opforge-role: delegation
prepareOrderedSources	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea AcquiredUses, a0
	moveq #0, d0
	jsr program.checkAcquiredUses
	lea OrderOptions, a1
	move.l Front+frontend.Frame.Package, program.Request.Package(a1)
	move.l #SourceAcquisition, program.Request.Acquisition(a1)
	move.l DosBase, program.Request.Dos(a1)
	move.l CaptureDirectory, program.Request.LexicalDirectory(a1)
	move.l #Front, program.Request.RootFront(a1)
	move.l #publishSource, program.Request.Publish(a1)
	move.l #CacheSession, program.Request.Cache(a1)
	move.l #AcquiredUses, program.Request.Uses(a1)
	move.l AcquiredParameterScope+memory.Block.Pointer, program.Request.ParameterScope(a1)
	tst.l AcquiredUses+memory.Block.Used
	beq.w graphModeReady
	clr.l program.Request.Cache(a1)
graphModeReady
	move.l #program.MANIFEST, program.Request.Mode(a1)
	tst.l DiscoverMode
	beq.w singleMode
	move.l #program.DISCOVERY, program.Request.Mode(a1)
	bra.w policy
singleMode
	cmpi.w #1, CliMode
	bne.w policy
	move.l #program.SINGLE, program.Request.Mode(a1)
policy
	move.l #program.STREAM_SEALED, program.Request.Stream(a1)
	clr.l program.Request.Retire(a1)
	tst.l CaptureDirectory
	beq.w resident
	tst.w ReferenceModules
	bne.w begin
	move.l #1, program.Request.Retire(a1)
	bra.w begin
resident
	tst.l DiscoverMode
	beq.w begin
	move.l #program.STREAM_ONE, program.Request.Stream(a1)
	move.l #1, program.Request.Retire(a1)
	tst.w ReferenceModules
	beq.w begin
	move.l #program.STREAM_PREFIX, program.Request.Stream(a1)
begin
	lea SourceProgram, a0
	.MEMORY_STAGE #6
	jsr program.run
	.MEMORY_STAGE #0
	beq.w prepared
	cmpi.l #program.PUBLICATION_FAILED, d0
	beq.w bad
	bsr.w orderFailureLocation
	bra.w bad
prepared
	lea AcquiredUses, a0
	moveq #1, d0
	jsr program.checkAcquiredUses
	bne.w bad
	.SOURCE_CAPTURE_SNAPSHOT CAPTURE_REPLAY
	lea SourceProgram, a0
	jsr program.finish
	bne.w bad
	bsr.w releaseCapturedSources
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; prepareOrderedSources

; A1=bounded publication view, valid only for this synchronous call.
; Root/private frontends remain stationary. D0/CCR=status; others preserved.
; Every return retires producer/cache borrows before graph ack is permitted.
; Compilation/replay owns module work; this callback commits root execution metadata.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: facade
publishSource	.block
	; The observer retains the first frontier, including streaming discovery.
	.SOURCE_CAPTURE_SNAPSHOT CAPTURE_ACQUISITION
	movem.l d1-d7/a0-a6, -(sp)
	move.l a1, PublicationView
	clr.l BodyReady
	movea.l program.View.Row(a1), a4
	move.l program.Work.File(a4), SourceOrdinal
	move.l program.Work.Line(a4), SourceLine
	lea SourceAcquisition, a0
	move.l SourceOrdinal, d1
	jsr acquisition.origin
	bne.w done
	movea.l a1, a0
	lea SourcePath, a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	move.l program.Work.NameBytes(a4), ProducerAttempt+REQUEST_NAME_BYTES
	movea.l PublicationView, a1
	movea.l program.View.Names(a1), a0
	adda.l program.Work.Name(a4), a0
	lea ProducerAttempt+REQUEST_NAME, a1
	move.l ProducerAttempt+REQUEST_NAME_BYTES, d0
	bsr.w copy
	clr.b (a1)
	lea Front, a0
	jsr frontend.activate
	bne.w done
	move.l Records+memory.Block.Used, d6
	move.l d6, PublicationStart
	; program.publish has already identified the selected entry binding.
	cmpi.w #frontend.METADATA_ROOT, Front+frontend.Frame.MetadataScope
	beq.w replay
	bsr.w tryPrivateModule
	bne.w done
	tst.l d1
	bne.w published
replay
	bsr.w materializeSourceBody
	bne.w done
	bsr.w replayReportedSpan
	bne.w done
published
	movea.l PublicationView, a4
	movea.l program.View.Row(a4), a3
	move.l program.Work.NameBytes(a3), d0
	beq.w flat
	movea.l program.View.Names(a4), a0
	adda.l program.Work.Name(a3), a0
	movea.l Front+frontend.Frame.Scratch, a1
	adda.l #frontend.SCOPE_STATE, a1
	movea.l a1, a2
	jsr scopes.bindOrigin
	bne.w publicationBad
	sub.w layout.State.Base(a2), d1
	bcs.w publicationBad
	andi.l #65535, d1
	cmp.w layout.State.Count(a2), d1
	bhs.w publicationBad
	add.l d1, d1
	movea.l scopes.MODULE_STATE+modules.FLAGS_POINTER(a2), a0
	adda.l d1, a0
	move.w (a0), d0
	andi.w #modules.MODULE_ID, d0
	beq.w publicationBad
	ori.w #modules.SELECTED, (a0)
	cmpi.l #1, program.Work.File(a3)
	bne.w selected
	ori.w #modules.ENTRY_FILE, (a0)
selected
	move.w #1, scopes.MODULE_STATE+modules.State.Selection(a2)
	move.l d1, d4
	lsr.l #1, d4
	addq.l #1, d4  ; retain the module binding owner beside its source boundary
	lea ModuleStarts, a0
	move.l memory.Block.Used(a0), d5
	cmpi.l #graph.LIMIT*4, d5
	bhs.w publicationBad
	move.l d5, d0
	addq.l #4, d0
	jsr memory.reserve
	bne.w publicationBad
	lea ModuleOwners, a0
	move.l d5, d0
	lsr.l #1, d0
	addq.l #2, d0
	jsr memory.reserve
	bne.w publicationBad
	movea.l memory.Block.Pointer(a0), a1
	move.l d5, d0
	lsr.l #1, d0
	move.w d4, 0(a1, d0.l)
	addq.l #2, d0
	move.l d0, memory.Block.Used(a0)
	lea ModuleStarts, a0
	movea.l memory.Block.Pointer(a0), a1
	move.l d6, 0(a1, d5.l)
	addq.l #4, memory.Block.Used(a0)
	moveq #0, d0
	bra.w done
flat
	clr.l GraphMode
	moveq #0, d0
	bra.w done
publicationBad
	moveq #1, d0
done
	move.l d0, d7
	bsr.w retireSourcePublicationBorrows
	bsr.w retireSourceBody
	or.l d0, d7
	clr.l PublicationView
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; publishSource

	.include "modules/private.i"
	.include "modules/incremental.i"
	.include "modules/interfaces.i"
	.include "source/cursor.i"
	.include "source/acquisition_adapter.i"
	.endsection
	.section data, kind=data
.ifdef OPFORGE_CAPTURE_LIFETIME_AUDIT
; Borrowed layout packet keeps the observer independent of production modules.
	.align 2
CaptureLifeLayout
	.word capture.HEADER_BYTES, capture.Record.Count, capture.Record.Bytes
	.word capture.Record.LexemeBytes, capture.Record.RecipeCount, capture.Record.CopyBytes
	.word capture.Record.HeadBytes, capture.Record.SourceBytes
	.word source.TOKEN_BYTES, source.Token.Kind, source.Token.Reserved
	.word source.Token.Start, source.Token.End, source.Token.Offset, source.Token.Length
.endif
GoFailure	.byte "opforge: --go requires Hex or S-record output (CLI or metadata)", 10, 0
CaptureBackingFailure	.byte "capture store: cannot create disk backing storage", 10, 0
CaptureIoFailure	.byte "capture store: disk read, write or seek failed", 10, 0
PreparedStoreFailure	.byte "prepared records: bounded storage failed", 10, 0
CaptureBudgetFailure	.byte "capture store: resident payload budget exhausted (record too large or readers pinned)", 10, 0
CaptureAllocationFailure	.byte "capture store: memory allocation failed", 10, 0
CaptureLeaseFailure	.byte "capture store: invalid or unbalanced reader lease", 10, 0
DosName
	.dos.libraryName
CacheUnavailable	.byte "incremental: cache unavailable; assembling fresh", 10, 0
WarningsFailure	.byte "--Werror: warnings treated as errors", 10, 0
OutputFailure	.byte "opforge: output failed", 10, 0
PackageFailure	.byte "package: missing, invalid or incompatible runtime package", 10
PackageFailureEnd
SelectedModuleKeyword	.byte "module"
SelectedEndmoduleKeyword	.byte "endmodule"
WarningPrefix	.byte "warning: "
WarningPrefixEnd
WarningMessage	.byte "warning: Value truncated to byte"
WarningLocation	.byte " [file "
WarningFile	.byte "00000000"
	.byte ", line "
WarningLine	.byte "00000000", "]", 10
WarningMessageEnd
FailureMessage	.byte "binary source: unsupported or invalid input [file "
FailureFile	.byte "00000000"
	.byte ", line "
FailureLine	.byte "00000000", "]", 10
FailureMessageEnd
AcquisitionDecisionFailure	.byte "include acquisition decision changed during assembly", 10
AcquisitionDecisionFailureEnd

FailurePrepStep	.byte "preparation step: "
FailurePrepStepValue	.byte "00000000", 10
FailurePrepStepEnd
FailurePath	.byte "source: "
FailureSourceLine	.byte "line: "
FailureNewline	.byte 10
	.endsection
	.section bss, kind=bss
	.align 4
DosBase	.res long, 1
RunRequest	.res long, 1
RunResult	.res long, 1
RunArchive	.res long, 1
ArchivePending	.res byte, archiveBuild.DEPENDENCY_BYTES
FailureReason	.res long, 1
ActiveRequest	.res word, 1
PrivateReused	.res word, 1
InputName	.res long, 1
EntryPath	.res long, 1  ; borrowed original root, independent of mutable SourcePath
CliMode	.res word, 1
CliOutputKind	.res word, 1
CliWarningsAsErrors	.res word, 1
CaptureDirectory	.res long, 1
ReferenceModules	.res word, 1
ArchiveSourceReplay	.res word, 1
CollectListing	.res word, 1
CollectHunkDebug	.res word, 1
RequestedHunkDebug	.res word, 1
RequireMapSymbols	.res word, 1
PrivateSourceSymbols	.res word, 1
RootArchiveSymbols	.res word, 1
CliListing	.res long, 1
	.align 4
	.align 4
CliModuleRoots	.res long, 1
CliModuleCount	.res long, 1
CliIncludeRoots	.res long, 1
CliIncludeCount	.res long, 1
ReturnCode	.res long, 1
InputHandle	.res long, 1
SourceCount	.res long, 1
GraphMode	.res long, 1
DiscoverMode	.res long, 1
SearchPathCount	.res long, 1
PreparedStore	.res byte, pages.STATE_BYTES
PreparedView	.res byte, views.FRAME_BYTES
PreparedIndex	.res byte, memory.Block.Used+4
PreparedCount	.res long, 1
SourceSelectionPending	.res long, 1
SelectionOrigins	.res byte, blocks.MODULE_ORIGINS_BYTES
SectionClaims	.res byte, sectionClaims.STATE_BYTES
OrderPlan	.res byte, program.PLAN_BYTES
OrderOptions	.res byte, program.REQUEST_BYTES
ExplicitPaths	.res byte, memory.Block.Used+4
ResidualCount	.res long, 1
SourceProgram	.res byte, program.STATE_BYTES
SourceAcquisition	.res byte, acquisition.STATE_BYTES
AcquisitionOptions	.res byte, acquisition.REQUEST_BYTES
AcquisitionFile	.res byte, acquisition.FILE_SPEC_BYTES
SourceReplay	.res byte, replay.STATE_BYTES
AcquiredUses	.res byte, memory.Block.Used+4
AcquiredParameterScope	.res byte, memory.Block.Used+4
PendingAcquiredUse	.res long, 1
PendingAcquiredProvider	.res long, 1
AcquiredGraphPending	.res word, 1
AcquiredGraphShared	.res word, 1
RootRecordSink	.res byte, record_sink.STATE_BYTES
LiveRecords	.res byte, memory.Block.Used+4
AcquisitionDecisions	.res byte, memory.Block.Used+4
AcquisitionSizing	.res word, 1
AcquisitionPlace	.res byte, (source.PLACE_RECORD_BYTES+1)&$fffffffe
BodyReady	.res long, 1
BodySpan	.res byte, SPAN_BYTES
ProducerSession	.res byte, producer.SESSION_BYTES
ProducerAttempt	.res byte, producer.ATTEMPT_BYTES
; Numeric field offsets into the current request; ProducerAttempt remains the
; relocatable BSS anchor, including before cache hydration.
REQUEST_NAME = producer.Attempt.Request+producer.Request.Name
REQUEST_NAME_BYTES = producer.Attempt.Request+producer.Request.NameBytes
REQUEST_SPAN = producer.Attempt.Request+producer.Request.Span
PublicationView	.res long, 1
PublicationStart	.res long, 1
PrivateRegistry	.res byte, moduleRegistry.STATE_BYTES
CacheSession	.res byte, moduleIncremental.SESSION_BYTES
CacheSettings	.res byte, moduleIncremental.SETTINGS_BYTES
CacheRequest	.res byte, moduleIncremental.REQUEST_BYTES
CacheCommit	.res byte, moduleIncremental.COMMIT_BYTES
CacheStatus	.res byte, moduleIncremental.STATUS_BYTES
CacheDependencies	.res byte, memory.Block.Used+4
ConfigurationProgram	.res byte, memory.Block.Used+4
ConfigurationBuild	.res byte, configProgram.FRAME_BYTES
ConfigurationRoles	.res byte, configuration.FRAME_BYTES
InterfaceSession	.res byte, moduleInterfaces.SESSION_BYTES
	.align 4
PrivatePublishedCount	.res long, 1
PrivateTextChecked	.res long, 1
PrivateTextUnsafe	.res long, 1

ModuleStarts	.res byte, memory.Block.Used+4
ModuleOwners	.res byte, memory.Block.Used+4
OriginSpans	.res byte, memory.Block.Used+4
ListingSource	.res byte, listing.STATE_BYTES
PreparedOccurrences	.res byte, memory.Block.Used+4
PreparedSpellings	.res byte, memory.Block.Used+4
DiagnosticSpellings	.res byte, memory.Block.Used+4
PlannedRoots	.res byte, memory.Block.Used+4
RootCount	.res long, 1
IncludeRootsRemaining	.res long, 1
OriginId	.res long, 1
CachePathResolver	.res byte, paths.STATE_BYTES
SourceOrdinal	.res long, 1
SourceLine	.res long, 1
InAssembly	.res long, 1
PrepStep	.res word, 1
ManifestWord	.res word, 1
SourcePath	.res byte, 256
	.align 4
FrontStarted	.res long, 1
SourceBytes	.res long, 1
NameCount	.res long, 1
Front	.res byte, frontend.FRAME_BYTES
Work	.res byte, assembly.FRAME_BYTES
Context	.res byte, package.CONTEXT_BYTES
ValueOwner	.res byte, values.OWNER_BYTES
PackageSource	.res byte, loader.FRAME_BYTES
PackageLeases	.res byte, memory.Block.Used+4
LayoutCpuRequest	.res long, 1  ; zero outside frozen layout, -1 ready, positive pending
PackageStatus	.res long, 1
RuntimeBlock	.res byte, memory.Block.Used+4
PrepBlock	.res byte, memory.Block.Used+4
Records	.res byte, memory.Block.Used+4
SymbolStorage	.res byte, storage.STATE_BYTES
Parameters	.res byte, memory.Block.Used+4
ParameterBytes	.res long, 1
ParameterCount	.res long, 1
Output	.res byte, memory.Block.Used+4
RelocBlock	.res byte, memory.Block.Used+4
LinkLibraries	.res byte, linklib.STATE_BYTES
	.align 4
EmissionSpans	.res byte, memory.Block.Used+4
	.align 4
MetadataConfig	.res byte, metadata.CONFIG_BYTES
ArtifactState	.res byte, artifacts.STATE_BYTES
MapSymbols	.res byte, symbolRows.STATE_BYTES
	.align 4
	.endsection
	.section bss, kind=bss
	.endsection
	.endmodule
