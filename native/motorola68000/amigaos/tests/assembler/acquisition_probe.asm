; Actual physical file/include capture with functional acquisition observations.
; @opforge-owner: opforge.tests.assembler.acquisition_probe
	.module opforge.tests.assembler.acquisition_probe
	.cpu 68020
	.use opforge.assembler.source.acquisition as acquisition
	.use opforge.assembler.source.captures as captures
	.use opforge.assembler.source.capture as capture
	.use opforge.platform.paged_store as captureStore
	.use opforge.assembler.source.declarations as declarations
	.use opforge.assembler.source.replay as replay
	.use opforge.assembler.source.record_sink as sink
	.use opforge.vm.prvm.abi as abi
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.packages.validation as validation
	.use opforge.assembler.modules.configuration as configuration
	.use opforge.assembler.modules.graph as graph
	.use opforge.platform.memory as memory
	.use opforge.platform.library_vectors as vectors
	.use opforge.tests.support.result_io as resultIo
EXEC_BASE = 4
ROOT_INCLUDE_LINE = 5
	.include "acquisition_fixture.i"
Journal	.struct
Acquired	.long ?
Refusals	.long ?
Failures	.long ?
	.endstruct
JOURNAL_BYTES = Journal.Failures+4
	.section entry, kind=code
entry	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l #20, ExitCode
	movea.l EXEC_BASE.w, a6
	lea DosName, a1
	moveq #0, d0
	jsr vectors.EXEC_OPEN_LIBRARY(a6)
	move.l d0, DosBase
	beq.w cleanup
	lea Options, a1
	move.l d0, acquisition.Request.Dos(a1)
	move.l #Config, acquisition.Request.Configuration(a1)
	move.l #Roots, acquisition.Request.Roots(a1)
	move.l #1, acquisition.Request.RootCount(a1)
	move.l #1, acquisition.Request.OriginSeed(a1)
	move.l #observedSource, acquisition.Request.Acquired(a1)
	move.l #Observations, acquisition.Request.JournalContext(a1)
	lea Acquisition, a0
	jsr acquisition.configure
	bne.w cleanup
	move.l #21, ExitCode
	lea DeclarationBlock, a0
	move.l #declarations.SCRATCH_BYTES, d0
	jsr memory.reserveExact
	bne.w cleanup
	movea.l memory.Block.Pointer(a0), a0
	jsr declarations.begin
	lea Stem, a1
	moveq #6, d0
	moveq #1, d1
	jsr declarations.fileDerived
	bne.w cleanup
	movea.l DeclarationBlock+memory.Block.Pointer, a2
	lea Acquisition, a0
	lea File, a1
	jsr acquisition.scanDeclarations
	bne.w cleanup
	movea.l DeclarationBlock+memory.Block.Pointer, a0
	moveq #1, d0
	jsr declarations.explicitFile
	cmpi.l #1, d0
	bne.w cleanup
	tst.l Observations+Journal.Acquired
	bne.w cleanup
	tst.l Acquisition+acquisition.State.Captures+captures.State.Count
	bne.w cleanup
	tst.l Acquisition+acquisition.State.SourceBytes
	bne.w cleanup
	cmpi.l #FIXTURE_ROOT_BYTES, Acquisition+acquisition.State.ScannedBytes
	bne.w cleanup
	; Validate the immutable fixture once before trusted frontend entry.
	lea Package, a0
	move.l #PackageEnd-Package, d0
	suba.l a1, a1
	jsr validation.validate
	bne.w cleanup
	lea Package, a0
	jsr frontend.scratchSize
	bne.w cleanup
	move.l d1, d0
	lea Scratch, a0
	jsr memory.reserveExact
	bne.w cleanup
	move.l memory.Block.Pointer(a0), Front+frontend.Frame.Scratch
	move.l #Package, Front+frontend.Frame.Package
	move.l Acquisition+acquisition.State.Record, Front+frontend.Frame.Output
	move.l #acquisition.RECORD_BYTES, Front+frontend.Frame.Capacity
	move.w #1, Front+frontend.Frame.RootFile
	move.l #1, Started
	lea Front, a0
	jsr frontend.begin
	bne.w cleanup
	lea Graph, a0
	move.l #graph.SCRATCH_BYTES, d0
	jsr memory.reserveExact
	bne.w cleanup
	movea.l memory.Block.Pointer(a0), a0
	jsr graph.begin
	bne.w cleanup
	lea Config, a0
	move.l #Front, configuration.Frame.Session(a0)
	movea.l Front+frontend.Frame.Scratch, a1
	adda.l #frontend.SCOPE_STATE, a1
	move.l a1, configuration.Frame.Scope(a0)
	move.l Graph+memory.Block.Pointer, configuration.Frame.Graph(a0)
	move.l #frontend.bindCaptureWithSyntax, configuration.Frame.BindCapture(a0)
	move.l #frontend.declarationRole, configuration.Frame.DeclarationRole(a0)
	move.l #frontend.updateRole, configuration.Frame.UpdateRole(a0)
	move.l #frontend.loopRole, configuration.Frame.LoopRole(a0)
	move.l #frontend.fileRole, configuration.Frame.FileRole(a0)
	move.l #frontend.captureStatementRole, configuration.Frame.StatementRole(a0)
	move.l #frontend.captureHead, configuration.Frame.Head(a0)
	move.l Front+frontend.Frame.Output, configuration.Frame.Output(a0)
	move.l #acquisition.RECORD_BYTES, configuration.Frame.Capacity(a0)
	move.w #1, configuration.Frame.Priority(a0)
	jsr configuration.begin
	bne.w cleanup
	move.l #22, ExitCode
	lea Acquisition, a0
	lea File, a1
	lea Front, a2
	jsr acquisition.readSelected
	bne.w cleanup
	tst.l d1
	bne.w cleanup
	cmp.l Acquisition+acquisition.State.Captures+captures.State.Bytes, d2
	bne.w cleanup
	lea Config, a0
	jsr configuration.endIndex
	bne.w cleanup
	; A fresh selected root retains every ordinary child row in its one logical
	; capture region. Completion belongs to the root including static children.
	move.l #245, ExitCode
	lea Acquisition+acquisition.State.Captures, a0
	moveq #0, d1
	move.l captures.State.Bytes(a0), d2
	moveq #1, d3
	jsr captures.spanComplete
	bne.w cleanup
	cmpi.l #1, d1
	bne.w cleanup
	; Distinct status-packet codes isolate the first selected-read invariant.
	move.l #231, ExitCode
	cmpi.l #2, Observations+Journal.Acquired
	bne.w cleanup
	move.l Observations+Journal.Failures, d0
	beq.w observersPassed
	move.l d0, ExitCode
	bra.w cleanup
observersPassed
	move.l #233, ExitCode
	cmpi.l #2, Observations+Journal.Refusals
	bne.w cleanup
	move.l #235, ExitCode
	cmpi.l #FIXTURE_SOURCE_BYTES, Acquisition+acquisition.State.SourceBytes
	bne.w cleanup
	move.l #236, ExitCode
	cmpi.l #1, Acquisition+acquisition.State.Captures+captures.State.Count
	bne.w cleanup
	move.l #237, ExitCode
	tst.l Acquisition+acquisition.State.Depth
	bne.w cleanup
	move.l #238, ExitCode
	tst.l Acquisition+acquisition.State.OpenHandle
	bne.w cleanup
	move.l #239, ExitCode
	cmpi.l #1, Acquisition+acquisition.State.Result+acquisition.Result.Owner
	bne.w cleanup
	move.l #240, ExitCode
	cmpi.l #1, Acquisition+acquisition.State.Result+acquisition.Result.Origin
	bne.w cleanup
	move.l #241, ExitCode
	moveq #0, d5
	moveq #0, d7
record
	cmp.l Acquisition+acquisition.State.Captures+captures.State.Bytes, d5
	beq.w counted
	bhi.w cleanup
	lea Acquisition+acquisition.State.Captures, a0
	move.l d5, d1
	moveq #1, d2
	jsr captures.locate
	bne.w cleanup
	movea.l a0, a1
	lea Acquisition+acquisition.State.Captures, a0
	jsr captures.acquire
	bne.w cleanup
	jsr capture.resolve
	bne.w releaseFailed
	move.l capture.Record.Bytes(a1), d6
	tst.l d7
	bne.w pinnedChecked
	move.l #243, ExitCode
	move.l d6, d0
	bsr.w negativePinnedRefusal
	bne.w releaseFailed
	move.l #241, ExitCode
pinnedChecked
	move.l capture.Record.Origin(a1), d3
	cmpi.l #1, d3
	beq.w released
	cmpi.l #2, d3
	bne.w releaseFailed
	cmpi.w #1, capture.Record.Line(a1)
	blo.w releaseFailed
	cmpi.w #3, capture.Record.Line(a1)
	bhi.w releaseFailed
released
	lea Acquisition+acquisition.State.Captures, a0
	move.l d5, d1
	jsr captures.releaseView
	add.l d6, d5
	addq.l #1, d7
	bra.w record
releaseFailed
	lea Acquisition+acquisition.State.Captures, a0
	move.l d5, d1
	jsr captures.releaseView
	bra.w cleanup
counted
	cmpi.l #8, d7
	bne.w cleanup
	bsr.w originNotices
	bne.w cleanup
	cmpi.l #6, Observations+Journal.Acquired
	bne.w cleanup
	cmpi.l #4, NoticeChecks
	bne.w cleanup
	tst.l Observations+Journal.Failures
	bne.w cleanup
	move.l #244, ExitCode
	bsr.w selectedBody
	bne.w cleanup
	clr.l ExitCode
cleanup
	tst.l Started
	beq.w graphOwner
	lea Front, a0
	jsr frontend.finish
	clr.l Started
graphOwner
	lea Graph, a0
	move.l memory.Block.Pointer(a0), d0
	beq.w graphGone
	movea.l d0, a0
	jsr graph.release
	lea Graph, a0
	jsr memory.release
graphGone
	tst.l ExitCode
	bne.w readersReady
	lea Acquisition, a0
	jsr acquisition.retireCaptures
	bne.w retirementFailed
	tst.l Acquisition+acquisition.State.Captures+captures.State.Count
	bne.w retirementFailed
	tst.l Acquisition+acquisition.State.Captures+captures.State.Regions+memory.Block.Pointer
	bne.w retirementFailed
	tst.l Acquisition+acquisition.State.Captures+captures.State.Line+memory.Block.Pointer
	bne.w retirementFailed
	tst.l Acquisition+acquisition.State.Io+memory.Block.Pointer
	beq.w retirementFailed
	tst.l Acquisition+acquisition.State.Roots+memory.Block.Pointer
	beq.w retirementFailed
	jsr acquisition.retireReaders
	bne.w retirementFailed
	tst.l Acquisition+acquisition.State.Io+memory.Block.Pointer
	bne.w retirementFailed
	moveq #1, d1
	moveq #ROOT_INCLUDE_LINE, d2
	jsr acquisition.lineView
	tst.l d1
	bne.w retirementFailed
	cmpa.w #0, a1
	bne.w retirementFailed
	tst.l Acquisition+acquisition.State.Origins+memory.Block.Pointer
	bne.w readersReady
retirementFailed
	move.l #24, ExitCode
readersReady
	lea AssetRecords, a0
	jsr memory.release
	lea Scratch, a0
	jsr memory.release
	lea DeclarationBlock, a0
	jsr memory.release
	lea Acquisition, a0
	jsr acquisition.finish
	move.l Acquisition+acquisition.State.Io+memory.Block.Pointer, d0
	or.l Acquisition+acquisition.State.Origins+memory.Block.Pointer, d0
	or.l Acquisition+acquisition.State.Roots+memory.Block.Pointer, d0
	beq.w cleaned
	move.l #24, ExitCode
cleaned
	move.l ExitCode, Result+4
	move.l DosBase, d0
	beq.w done
	movea.l d0, a6
	move.l #OutputName, d1
	move.l #Result, d2
	moveq #8, d3
	jsr resultIo.writeExact
	tst.l d0
	beq.w close
	move.l #25, ExitCode
close
	movea.l DosBase, a1
	movea.l EXEC_BASE.w, a6
	jsr vectors.EXEC_CLOSE_LIBRARY(a6)
done
	movem.l (sp)+, d1-d7/a0-a6
	move.l ExitCode, d0
	rts
	.bend  ; entry

; A1=first real immutable main capture,D0=bytes. The documented lease failure
; poisons this separate actual owner, never the continuing positive acquisition.
; Copy via captures APIs, pin, refuse retirement, verify every byte, unpin/finish.
; D0/CCR=status; other registers preserved.
negativePinnedRefusal	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a4
	move.l d0, d7
	lea NegativeAcquisition+acquisition.State.Captures, a0
	moveq #1, d1
	moveq #0, d2
	jsr captures.newRegion
	bne.w failed
	movea.l a4, a1
	move.l d7, d0
	jsr captures.append
	bne.w failed
	moveq #0, d1
	moveq #1, d2
	jsr captures.locate
	bne.w failed
	movea.l a0, a1
	lea NegativeAcquisition+acquisition.State.Captures, a0
	jsr captures.acquire
	bne.w failed
	move.l #1, NegativePinned
	movem.l d1-d2/a0-a1, -(sp)
	lea NegativeAcquisition, a0
	jsr acquisition.retireCaptures
	move.l d0, d3
	movem.l (sp)+, d1-d2/a0-a1
	cmpi.l #acquisition.INVALID, d3
	bne.w failed
	cmpi.l #captureStore.FAILURE_LEASE, NegativeAcquisition+acquisition.State.Captures+captures.State.Store+captureStore.State.Failure
	bne.w failed
	jsr capture.resolve
	bne.w failed
	cmp.l capture.Record.Bytes(a1), d7
	bne.w failed
	movea.l a4, a3
	movea.l a1, a2
	move.l d7, d6
compare
	move.b (a3)+, d0
	cmp.b (a2)+, d0
	bne.w failed
	subq.l #1, d6
	bne.w compare
	moveq #0, d5
	bra.w cleanup
failed
	moveq #1, d5
cleanup
	tst.l NegativePinned
	beq.w finish
	lea NegativeAcquisition+acquisition.State.Captures, a0
	moveq #0, d1
	jsr captures.releaseView
	clr.l NegativePinned
finish
	lea NegativeAcquisition, a0
	jsr acquisition.finish
	tst.l NegativeAcquisition+acquisition.State.Captures+captures.State.Store+captureStore.State.Directory+memory.Block.Pointer
	bne.w leaked
	tst.l NegativeAcquisition+acquisition.State.Captures+captures.State.Regions+memory.Block.Pointer
	beq.w done
leaked
	moveq #1, d5
done
	move.l d5, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; negativePinnedRefusal

; Actual repeated reads rebind and reuse origin 1 independently of notifications.
; Asset acquisition uses the real binary callback/sink and the same owner/path ABI.
originNotices	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l #3, NoticeCase
	move.l #ChildPath, File+acquisition.FileSpec.Path
	move.l #1, File+acquisition.FileSpec.Origin
	clr.w File+acquisition.FileSpec.RootFile
	move.w #acquisition.BODY, File+acquisition.FileSpec.Policy
	clr.l File+acquisition.FileSpec.SelectedName
	clr.l File+acquisition.FileSpec.SelectedBytes
	lea Acquisition, a0
	lea File, a1
	lea Front, a2
	jsr acquisition.readSelected
	bne.w done
	move.l #4, NoticeCase
	clr.l File+acquisition.FileSpec.Origin
	jsr acquisition.readSelected
	bne.w done
	cmpi.l #1, Acquisition+acquisition.State.Result+acquisition.Result.Origin
	bne.w failed
	cmpi.l #2, Acquisition+acquisition.State.NextOrigin
	bne.w failed
	move.l #5, NoticeCase
	move.l #AssetReplay, Front+frontend.Frame.SourceContext
	move.l #Front, AssetReplay+replay.State.Front
	move.l #AssetSink, AssetReplay+replay.State.Sink
	move.l #1, AssetReplay+replay.State.File
	move.l #1, AssetReplay+replay.State.Origin
	move.l #AssetRecords, AssetSink+sink.State.Records
	movea.l Front+frontend.Frame.Output, a0
	lea ChildLeaf, a1
	moveq #ChildLeafEnd-ChildLeaf-1, d0
name
	move.b (a1)+, (a0)+
	dbra d0, name
	clr.l AssetPlan+abi.PRVM_FILE_PATH_OFFSET
	move.l #ChildLeafEnd-ChildLeaf, AssetPlan+abi.PRVM_FILE_PATH_BYTES
	; Invalid streaming prefix fails after the asset opens and is reported.
	move.l #1, AssetPlan+abi.PRVM_FILE_PREFIX_BYTES
	lea Front, a0
	lea AssetPlan, a1
	lea Acquisition, a2
	jsr acquisition.binary
	cmpi.l #acquisition.INVALID, d0
	bne.w failed
	tst.l AssetRecords+memory.Block.Used
	bne.w failed
	move.l #6, NoticeCase
	clr.l AssetPlan+abi.PRVM_FILE_PREFIX_BYTES
	lea Front, a0
	lea AssetPlan, a1
	lea Acquisition, a2
	jsr acquisition.binary
	clr.l Front+frontend.Frame.SourceContext
	tst.l d0
	bne.w done
	tst.l AssetRecords+memory.Block.Used
	bne.w success
failed
	clr.l Front+frontend.Frame.SourceContext
	moveq #1, d0
	bra.w done
success
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; originNotices

; BODY must select only sample even when siblings contain invalid syntax and
; missing includes. Retain the authored include and all inactive branch lines;
; semantic replay, rather than this physical read, selects file actions later.
selectedBody	.block
	movem.l d1-d7/a0-a6, -(sp)
	clr.l Acquisition+acquisition.State.Settings+acquisition.Request.Acquired
	move.l #RootPath, File+acquisition.FileSpec.Path
	move.l #1, File+acquisition.FileSpec.Origin
	move.w #1, File+acquisition.FileSpec.RootFile
	move.l #SelectedName, File+acquisition.FileSpec.SelectedName
	move.l #6, File+acquisition.FileSpec.SelectedBytes
	lea Acquisition, a0
	lea File, a1
	lea Front, a2
	jsr acquisition.readSelected
	bne.w done
	move.l d1, d5
	move.l d2, d7
	; Completion queries are bounded and owner-specific, including empty spans.
	lea Acquisition+acquisition.State.Captures, a0
	moveq #1, d3
	jsr captures.spanComplete
	bne.w done
	cmpi.l #1, d1
	bne.w failed
	move.l d5, d1
	move.l d7, d2
	moveq #2, d3
	jsr captures.spanComplete
	bne.w done
	tst.l d1
	bne.w failed
	move.l d7, d1
	move.l d5, d2
	moveq #1, d3
	jsr captures.spanComplete
	bne.w done
	tst.l d1
	bne.w failed
	move.l d5, d1
	move.l d5, d2
	jsr captures.spanComplete
	bne.w done
	cmpi.l #1, d1
	bne.w failed
	moveq #4, d4
next
	cmp.l d7, d5
	beq.w counted
	bhi.w failed
	lea Acquisition+acquisition.State.Captures, a0
	move.l d5, d1
	moveq #1, d2
	jsr captures.locate
	bne.w done
	movea.l a0, a1
	lea Acquisition+acquisition.State.Captures, a0
	jsr captures.acquire
	bne.w done
	jsr capture.resolve
	bne.w release
	move.l capture.Record.Bytes(a1), d6
	cmp.w capture.Record.Line(a1), d4
	bne.w mismatch
	moveq #0, d0
release
	lea Acquisition+acquisition.State.Captures, a0
	move.l d5, d1
	jsr captures.releaseView
	tst.l d0
	bne.w done
	add.l d6, d5
	addq.l #1, d4
	bra.w next
mismatch
	moveq #1, d0
	bra.w release
counted
	cmpi.l #10, d4
	bne.w failed
	moveq #0, d0
	bra.w done
failed
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; selectedBody

; Notifications must follow physical-open order with the actual emitting owner.
; Check source registration/rebinding through origin independently of the callback
; ABI, then poison every register and CCR: advisory callbacks have no status.
observedSource	.block
	move.l #101, d7
	addq.l #1, Journal.Acquired(a0)
	cmpi.l #1, d1
	bne.w bad
	move.l Journal.Acquired(a0), d6
	lea RootPath, a2
	moveq #1, d5
	cmpi.l #1, d6
	beq.w path
	lea ChildPath, a2
	cmpi.l #2, d6
	bne.w later
	moveq #2, d5
	bra.w path
later
	move.l #102, d7
	cmp.l NoticeCase, d6
	bne.w bad
	cmpi.l #6, d6
	bhi.w bad
path
	move.l #103, d7
	bsr.w sameObservedPath
	bne.w bad
	move.l #104, d7
	lea Acquisition, a0
	move.l d5, d1
	jsr acquisition.origin
	bne.w bad
	bsr.w sameObservedPath
	bne.w bad
	cmpi.l #2, d6
	beq.w lineIdentity
	cmpi.l #1, d6
	beq.w good
	addq.l #1, NoticeChecks
	bra.w refusedDone
lineIdentity
	move.l #105, d7
	; The raw buffer still holds the parent's include while the child opens.
	lea Acquisition, a0
	moveq #1, d1
	moveq #ROOT_INCLUDE_LINE, d2
	move.w #4, ccr
	jsr acquisition.lineView
	bne.w bad
	move.l #106, d7
	cmpi.l #ExpectedIncludeEnd-ExpectedInclude, d1
	bne.w bad
	move.l #107, d7
	cmpa.w #0, a1
	beq.w bad
	lea ExpectedInclude, a0
	move.l d1, d2
lineByte
	move.l #108, d7
	move.b (a0)+, d0
	cmp.b (a1)+, d0
	bne.w bad
	subq.l #1, d2
	bne.w lineByte
	lea Acquisition, a0
	moveq #1, d1
	moveq #ROOT_INCLUDE_LINE+1, d2
	jsr acquisition.lineView
	move.l #109, d7
	tst.l d1
	bne.w bad
	move.l #110, d7
	cmpa.w #0, a1
	beq.w good
bad
	tst.l Observations+Journal.Failures
	bne.w good
	move.l d7, Observations+Journal.Failures
good
	lea Acquisition, a0
	jsr acquisition.retireCaptures
	move.l #113, d7
	cmpi.l #acquisition.INVALID, d0
	bne.w refusedBad
	addq.l #1, Observations+Journal.Refusals
	bra.w refusedDone
refusedBad
	tst.l Observations+Journal.Failures
	bne.w refusedDone
	move.l d7, Observations+Journal.Failures
refusedDone
	moveq #-7, d0
	moveq #-7, d1
	moveq #-7, d2
	moveq #-7, d3
	moveq #-7, d4
	moveq #-7, d5
	moveq #-7, d6
	moveq #-7, d7
	movea.l d0, a0
	movea.l d0, a1
	movea.l d0, a2
	movea.l d0, a3
	movea.l d0, a4
	movea.l d0, a5
	movea.l d0, a6
	move.w #$1f, ccr
	rts
	.bend  ; observedSource

; A1=borrowed actual path,A2=expected path. D0/CCR=0 equal,1 invalid/different;
; other registers kept. Require a matching NUL within the bounded callback row.
sameObservedPath	.block
	movem.l d1-d2/a1-a2, -(sp)
	move.w #acquisition.PATH_BYTES-1, d2
byte
	move.b (a1)+, d1
	cmp.b (a2)+, d1
	bne.w bad
	tst.b d1
	beq.w good
	dbra d2, byte
bad
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a1-a2
	tst.l d0
	rts
	.bend  ; sameObservedPath
	.endsection
	.section data, kind=data
DosName	.byte "dos.library", 0
OutputName	.byte "output.bin", 0
RootPath	.byte "Work:source.asm", 0
ChildPath	.byte "Work:parts/child.inc", 0
ChildLeaf	.byte "child.inc"
ChildLeafEnd
Stem	.byte "source", 0
SelectedName	.byte "SaMpLe"
ExpectedInclude	.byte ".include ", 34, "child.inc", 34
ExpectedIncludeEnd
	.align 4
Result	.long $41435131, 20  ; ACQ1 plus checked status
File
	.long RootPath, 1, 1, 0
	.word 1, acquisition.CONFIGURE_RECORDS
	.long SelectedName, 6
Roots	.byte "Work:parts", 0
RootsEnd
	.for acquisition.PATH_BYTES-(RootsEnd-Roots)
	.byte 0
	.endfor
	.align 4
Package	.incbin "acquisition_package.bin"
PackageEnd
	.endsection
	.section bss, kind=bss
	.align 4
Acquisition	.res byte, acquisition.STATE_BYTES
NegativeAcquisition	.res byte, acquisition.STATE_BYTES
NegativePinned	.res long, 1
Options	.res byte, acquisition.REQUEST_BYTES
Front	.res byte, frontend.FRAME_BYTES
Config	.res byte, configuration.FRAME_BYTES
Scratch	.res byte, memory.Block.Used+4
DeclarationBlock	.res byte, memory.Block.Used+4
AssetRecords	.res byte, memory.Block.Used+4
AssetSink	.res byte, sink.STATE_BYTES
AssetReplay	.res byte, replay.STATE_BYTES
AssetPlan	.res byte, abi.PRVM_RESULT_RECORD_SIZE
NoticeCase	.res long, 1
NoticeChecks	.res long, 1
Graph	.res byte, memory.Block.Used+4
Observations	.res byte, JOURNAL_BYTES
ExitCode	.res long, 1
DosBase	.res long, 1
Started	.res long, 1
	.endsection
	.output "acquisition-probe.hunk", format=hunk, sections=entry, code, data, bss
	.endmodule
