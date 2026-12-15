; Configured module producer: private compilation and accepted publication.
; Session borrows root/interface/registry owners and persistence callbacks.
; Attempt owns compiler context, replay, declarations and the immutable image.
; Request copies the name/span/seed choice; dependency row/name borrows remain
; live through compile. No actual Front descriptor is swapped or impersonated.
; Compiler and interfaces.Session execute one private frontend at a time;
; independently owned attempts do not imply concurrent compiler sessions.
; @opforge-owner: opforge.assembler.modules.producer
	.module opforge.assembler.modules.producer
	.cpu 68020
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.assembler.source.replay as replay
	.use opforge.assembler.source.record_sink as record_sink
	.use opforge.assembler.source.acquisition as acquisition
	.use opforge.assembler.modules.compiler as moduleCompile
	.use opforge.assembler.modules.interfaces as moduleInterfaces
	.use opforge.assembler.modules.interface_store as moduleInterfaceStore
	.use opforge.assembler.modules.provider as moduleProvider
	.use opforge.assembler.modules.image as moduleImage
	.use opforge.assembler.modules.registry as moduleRegistry
	.use opforge.assembler.modules.admission as moduleAdmission
	.use opforge.assembler.modules.records as moduleRecords
	.use opforge.assembler.modules.bindings as modules
	.use opforge.assembler.modules.assembly_interface as assemblyInterface
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.symbols.imports as imports
	.use opforge.assembler.symbols.lexical_store as lexical
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.assembler.layout.sections as sections
	.use opforge.assembler.prepare.sections as sectionPrepare
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.captures as captures
	.use opforge.assembler.source.paths as paths
	.use opforge.platform.memory as memory
	.use opforge.packages.format as package
	.use opforge.vm.prvm.abi as parser_abi
	.pub
PATH_BYTES = paths.CAPACITY
BLOCK_BYTES = memory.Block.Used+4
OK = 0
INVALID = 1
MISS = 2
ACTIVATION_INVALID = -1
Dependency	.struct
Name	.long ?  ; offset in Request.Names
Bytes	.long ?
.endstruct
DEPENDENCY_BYTES = Dependency.Bytes+4
Request	.struct
Name	.res PATH_BYTES+4
NameBytes	.long ?
Span	.res record_sink.SPAN_BYTES
SeedScope	.long ?
Rows	.long ?  ; borrowed Dependency rows, newest-first, including aliases
RowBytes	.long ?
Names	.long ?  ; borrowed dependency spelling pool
NamePoolBytes	.long ?
Line	.long ?
.endstruct
REQUEST_BYTES = Request.Line+4
Session	.struct
RootFront	.long ?
RootSink	.long ?
RootScope	.long ?
Registry	.long ?
Interfaces	.long ?
Captures	.long ?
Origins	.long ?
Dos	.long ?
ScratchDirectory	.long ?
Persist	.long ?  ; A0=Attempt,A1=Session,D1=registry ID; status; no occurrence append
Context	.long ?  ; borrowed persistence callback context
Acquisition	.long ?  ; borrowed physical source/asset owner through private replay
.endstruct
SESSION_BYTES = Session.Acquisition+4
Attempt	.struct
Compiler	.res moduleCompile.CONTEXT_BYTES  ; first: callback Context is this owner
Session	.long ?
Request	.res REQUEST_BYTES
Replay	.res replay.STATE_BYTES
Interface	.res moduleInterfaces.ATTEMPT_BYTES
Image	.res BLOCK_BYTES
Dependencies	.res BLOCK_BYTES
SectionMeta	.res sections.SLOT_COUNT*moduleImage.SECTION_BYTES
Entry	.res records.ENTRY_BYTES
DependencyName	.res PATH_BYTES
DependencyBytes	.long ?
CompareName	.res PATH_BYTES
InstalledModule	.long ?
ModuleId	.long ?
Frontend	.long ?  ; transient compiler frontend, never root substitution
InventoryRecords	.long ?
DependencyCursor	.long ?
Admitted	.long ?  ; after this point every failure is fatal
Published	.long ?
.endstruct
ATTEMPT_BYTES = Attempt.Published+4
	.section code, kind=code
	.pub
; A0=zero-initialized Attempt,A1=Session,A2=bounded Request. Reset a retired
; attempt and copy its request. D0/CCR=status; other registers preserved.
begin	.block
	movem.l d1-d3/a0-a5, -(sp)
	movea.l a0, a5
	jsr release
	move.l a1, Attempt.Session(a5)
	move.l Request.NameBytes(a2), d0
	beq.w bad
	cmpi.l #PATH_BYTES, d0
	bhs.w bad
	move.l Request.RowBytes(a2), d0
	andi.l #DEPENDENCY_BYTES-1, d0
	bne.w bad
	move.l Request.Rows(a2), d0
	add.l Request.RowBytes(a2), d0
	bcs.w bad
	movea.l a2, a0
	lea Attempt.Request(a5), a1
	move.l #REQUEST_BYTES, d0
	bsr.w copy
	lea Attempt.Interface(a5), a0
	movea.l Attempt.Session(a5), a1
	movea.l Session.Interfaces(a1), a1
	jsr moduleInterfaces.prepareAttempt
	clr.l Attempt.Admitted(a5)
	clr.l Attempt.Published(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a5
	tst.l d0
	rts
	.bend  ; begin

; A0=Attempt. Compile in the actual private Front/record owners. D0/status is
; compiler/admission status, or ACTIVATION_INVALID (fatal). D1 retains the
; original compiler status for progress; root activation runs on every return.
; Failure before admission permits fallback; success owns Image and inventory.
compile	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l Attempt.Session(a5), a4
	movea.l Session.RootFront(a4), a0
	move.l frontend.Frame.Package(a0), moduleCompile.Context.Package(a5)
	move.l #initialize, moduleCompile.Context.Initialize(a5)
	move.l #replayPrivate, moduleCompile.Context.Replay(a5)
	lea Attempt.Interface(a5), a0
	move.l a0, moduleCompile.Context.Interfaces(a5)
	move.l #inventory, moduleCompile.Context.Inventory(a5)
	lea Attempt.Interface+moduleInterfaces.Attempt.Dependencies(a5), a0
	move.l a0, moduleCompile.Context.Dependencies(a5)
	lea Attempt.Interface+moduleInterfaces.Attempt.Imports(a5), a0
	move.l a0, moduleCompile.Context.Imports(a5)
	move.l #1, moduleCompile.Context.CaptureTemplates(a5)
	movea.l a5, a0
	lea Attempt.Image(a5), a1
	jsr moduleCompile.compile
	; Compiler retired its private Front/Records and sink before returning.
	clr.l Attempt.Frontend(a5)
	clr.l Attempt.InventoryRecords(a5)
	clr.l Attempt.Replay+replay.State.Front(a5)
	clr.l Attempt.Replay+replay.State.Sink(a5)
	move.l d0, d7
	move.l d0, d6
	movea.l Session.RootFront(a4), a0
	jsr frontend.activate
	tst.l d0
	bne.w activationFailure
	tst.l d7
	bne.w result
	bsr.w eligible
	move.l d0, d7
	bra.w result
activationFailure
	moveq #ACTIVATION_INVALID, d7
result
	move.l d7, d0
	move.l d6, d1
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; compile
	.priv
; A0=private Front,A1=Compiler first in Attempt. Seed configuration before
; providers; retain every declared edge and register each provider once.
initialize	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a5
	move.l a0, Attempt.Frontend(a5)
	; Global metadata needs shared replay even when it emits no record.
	clr.l frontend.Frame.Metadata(a0)
	movea.l frontend.Frame.Scratch(a0), a6
	adda.l #frontend.SCOPE_STATE, a6
	movea.l Attempt.Session(a5), a4
	tst.l Session.ScratchDirectory(a4)
	beq.w storageReady
	lea layout.LEXICAL_STATE(a6), a0
	movea.l Session.Dos(a4), a1
	movea.l Session.ScratchDirectory(a4), a2
	jsr lexical.configure
	bne.w bad
storageReady
	lea Attempt.Interface(a5), a0
	movea.l Attempt.Frontend(a5), a1
	movea.l Session.Interfaces(a4), a2
	jsr moduleInterfaces.beginAttempt
	bne.w bad
	movea.l Attempt.Request+Request.SeedScope(a5), a0
	movea.l a6, a1
	jsr scopes.seedConfiguration
	bne.w bad
	moveq #0, d7
next
	cmp.l Attempt.Request+Request.RowBytes(a5), d7
	beq.w good
	bhi.w bad
	movea.l Attempt.Request+Request.Rows(a5), a0
	adda.l d7, a0
	move.l Dependency.Bytes(a0), d0
	beq.w bad
	cmpi.l #PATH_BYTES, d0
	bhs.w bad
	move.l d0, Attempt.DependencyBytes(a5)
	move.l Dependency.Name(a0), d1
	movea.l Attempt.Request+Request.Names(a5), a0
	adda.l d1, a0
	lea Attempt.DependencyName(a5), a1
	bsr.w copy
	move.l d7, d6
	addi.l #DEPENDENCY_BYTES, d6
	bsr.w findGlobalModule
	bne.w bad
	move.l d1, d5
	lea Attempt.Dependencies(a5), a0
	move.l memory.Block.Used(a0), d4
	move.l d4, d0
	addq.l #4, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	move.l d5, 0(a1, d4.l)
	addq.l #4, memory.Block.Used(a0)
	move.l d4, d0
deduplicate
	tst.l d0
	beq.w seed
	cmp.l (a1)+, d5
	beq.w advance
	subq.l #4, d0
	bra.w deduplicate
seed
	move.l d5, d1
	bsr.w moduleId
	bne.w bad
	move.l d1, d3
	movea.l a6, a0
	lea Attempt.DependencyName(a5), a1
	move.l Attempt.DependencyBytes(a5), d0
	jsr moduleInterfaces.declareModule
	bne.w bad
	lea Attempt.Interface(a5), a0
	move.l d3, d2
	jsr moduleInterfaces.addPrivate
	bne.w bad
advance
	move.l d6, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #moduleCompile.REPLAY_UNSUPPORTED, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; initialize

; A0=actual private Front,A1=prepared record sink,A2=Compiler/Attempt.
; D0/CCR=status; others kept. File actions borrow the session acquisition owner.
replayPrivate	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a2, a5
	lea Attempt.Replay(a5), a6
	move.l a0, replay.State.Front(a6)
	movea.l Attempt.Session(a5), a4
	move.l Session.Captures(a4), replay.State.Captures(a6)
	move.l Session.Origins(a4), replay.State.Origins(a6)
	move.l a1, replay.State.Sink(a6)
	clr.l replay.State.Materialize(a6)
	clr.l replay.State.Binary(a6)
	clr.l replay.State.Library(a6)
	clr.l replay.State.Namespace(a6)
	clr.l frontend.Frame.AssetSearch(a0)
	move.l Session.Acquisition(a4), replay.State.Context(a6)
	beq.w replayReady
	move.l #acquisition.assetSearch, frontend.Frame.AssetSearch(a0)
	move.l #acquisition.materialize, replay.State.Materialize(a6)
	move.l #acquisition.binary, replay.State.Binary(a6)
	move.l #acquisition.libraryPath, replay.State.Library(a6)
	move.l #acquisition.visitLibraryNamespace, replay.State.Namespace(a6)
replayReady
	movea.l a6, a0
	jsr replay.begin
	bne.w finish
	lea Attempt.Request+Request.Span(a5), a1
	jsr replay.span
finish
	jsr replay.finish
	tst.l d0
	beq.w done
	moveq #moduleCompile.REPLAY_UNSUPPORTED, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; replayPrivate

	.pub
; A0=Attempt with validated cached Image. Rebuild only live configured handles.
; D0/CCR=0 accepted,2 stale provider/configuration; others preserved.
hydrate	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	bsr.w _restore
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; hydrate

; A0=successfully compiled or hydrated Attempt. D0/CCR=1 when a symbol map
; requires shared source traversal. All other registers preserved.
needsSymbolReplay	.block
	move.l a0, -(sp)
	movea.l Attempt.Image+memory.Block.Pointer(a0), a0
	adda.l moduleImage.Header.Semantics(a0), a0
	moveq #0, d0
	tst.l assemblyInterface.Header.Symbols(a0)
	seq d0
	neg.b d0
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; needsSymbolReplay

; A0=Attempt. Fresh/cache paths converge here. Success owns installed registry
; identity and source provenance. Admission is one-way; every failure is fatal.
; Persist executes before occurrence append. D0/CCR=status; others kept.
publish	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	tst.l Attempt.Published(a5)
	bne.w bad
	move.l #1, Attempt.Admitted(a5)
	bsr.w _publish
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; publish

; A0=Attempt. Retire only owned storage; no borrowed session/root is released.
; Safe after partial compile/hydration and repeated calls. Registers/CCR kept.
release	.block
	move.w ccr, -(sp)
	movem.l d0/a0-a1/a5, -(sp)
	movea.l a0, a5
	bsr.w _release
	; Retire compact callback views and request borrows, retaining inline scratch.
	lea Attempt.Compiler(a5), a1
	move.l #moduleCompile.CONTEXT_BYTES, d0
	bsr.w clear
	clr.l Attempt.Request+Request.SeedScope(a5)
	clr.l Attempt.Request+Request.Rows(a5)
	clr.l Attempt.Request+Request.RowBytes(a5)
	clr.l Attempt.Request+Request.Names(a5)
	clr.l Attempt.Frontend(a5)
	clr.l Attempt.InventoryRecords(a5)
	clr.l Attempt.Session(a5)
	clr.l Attempt.Replay+replay.State.Front(a5)
	clr.l Attempt.Replay+replay.State.Captures(a5)
	clr.l Attempt.Replay+replay.State.Origins(a5)
	clr.l Attempt.Replay+replay.State.Sink(a5)
	clr.l Attempt.Replay+replay.State.Context(a5)
	movem.l (sp)+, d0/a0-a1/a5
	move.w (sp)+, ccr
	rts
	.bend  ; release
	.priv
; A5=Attempt. Shared checked identity bridge adapters; no hidden root selection.
moduleId	.block
	movem.l a0, -(sp)
	movea.l Attempt.Session(a5), a0
	movea.l Session.Interfaces(a0), a0
	jsr moduleInterfaces.moduleId
	movem.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; moduleId
; A1=name,D2=length -> D1=stored provider from the live registry.
; D0/CCR=status; other registers preserved.
provider	.block
	move.l a0, -(sp)
	movea.l Attempt.Session(a5), a0
	movea.l Session.Registry(a0), a0
	jsr moduleRegistry.findObject
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; provider
; A5=Attempt,D1=registry ID. All transaction/disk I/O belongs to caller.
persist	.block
	movem.l a0-a2, -(sp)
	movea.l Attempt.Session(a5), a1
	movea.l Session.Persist(a1), a2
	cmpa.l #0, a2
	beq.w bad
	movea.l a5, a0
	jsr (a2)
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; persist
; A0=source,A1=destination,D0=bytes. Others kept; CCR unspecified.
copy	.block
	movem.l d0/a0-a1, -(sp)
	tst.l d0
	beq.w done
next
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w next
done
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; copy
	.include "producer_inventory.i"
	.include "producer_admission.i"
	.include "producer_helpers.i"
	.include "producer_publish.i"
	.include "producer_cached.i"
	.endsection
	.endmodule
