; A0=stationary configuration.Frame borrowed from program before begin.
; Final planned roots/candidate count are known; owner copies root path rows.
; D0/CCR=status; other registers preserved. Root Front borrows fixed writer.
beginSourceAcquisition	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a3
	lea AcquisitionOptions, a1
	move.l DosBase, acquisition.Request.Dos(a1)
	move.l a3, acquisition.Request.Configuration(a1)
	move.l PlannedRoots+memory.Block.Pointer, acquisition.Request.Roots(a1)
	move.l RootCount, acquisition.Request.RootCount(a1)
	lea AcquiredUses, a0
	jsr program.countAcquiredModules
	add.l SourceCount, d0
	move.l d0, acquisition.Request.OriginSeed(a1)
	move.l CaptureDirectory, acquisition.Request.Backing(a1)
	move.l CaptureDirectory, acquisition.Request.AssetBacking(a1)
	move.l #Front, acquisition.Request.AssetFront(a1)
	move.l #CAPTURE_RESIDENT_BYTES, acquisition.Request.CaptureBudget(a1)
	; Configuration, root and private module frontends can own spelling pages.
	move.l #3*lexical.NAME_RESIDENT_BYTES, acquisition.Request.CaptureHeadroom(a1)
	move.l #ArchivePending, acquisition.Request.ArchivePending(a1)
	moveq #0, d0
	move.w CollectListing, d0
	move.l d0, acquisition.Request.PreserveSource(a1)
	clr.l acquisition.Request.RetireChildren(a1)
	tst.w ReferenceModules
	bne.w retentionReady
	tst.l CaptureDirectory
	beq.w retentionReady
	move.l #1, acquisition.Request.RetireChildren(a1)
retentionReady
	move.l #moduleIncremental.recordSource, acquisition.Request.Acquired(a1)
	move.l #CacheSession, acquisition.Request.JournalContext(a1)
	bsr.w incrementalInvariantKey
	lea AcquisitionOptions, a1
	lea SourceAcquisition, a0
	jsr acquisition.configure
	bne.w done
	clr.l AcquisitionOptions+acquisition.Request.Roots
	clr.l AcquisitionOptions+acquisition.Request.Configuration
	lea PlannedRoots, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea SourceAcquisition, a0
	jsr acquisition.writer
	move.l a1, Front+frontend.Frame.Output
	move.l #acquisition.RECORD_BYTES, Front+frontend.Frame.Capacity
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; beginSourceAcquisition

; Activate permanent root semantic ownership after physical writer allocation.
; D0/CCR=status; other registers preserved. No configuration Frame is copied.
beginRootFrontend	.block
	movem.l d1-d7/a0-a6, -(sp)
	bsr.w configureSourceReplay
	bne.w done
	lea Front, a0
	move.l #MetadataConfig, frontend.Frame.Metadata(a0)
	move.l AcquisitionOptions+acquisition.Request.PreserveSource, frontend.Frame.PreserveSource(a0)
	move.l #1, FrontStarted
	jsr frontend.begin
	bne.w done
	bsr.w configureLexicalStorage
	bne.w done
	jsr source_control.begin
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; beginRootFrontend

; Copy the physical owner's bounded failure snapshot into coordinator diagnostics.
; No source identity used for lookup/publication is recovered from these fields.
; All registers and original status/CCR preserved.
sourceAcquisitionFailure	.block
	move.w ccr, -(sp)
	movem.l d0-d2/a0-a2, -(sp)
	lea SourceAcquisition, a0
	jsr acquisition.resultView
	move.l acquisition.Result.Origin(a1), d0
	bne.w originReady
	move.l acquisition.Result.Owner(a1), d0
originReady
	move.l d0, OriginId
	move.l d0, SourceOrdinal
	move.l acquisition.Result.Line(a1), SourceLine
	lea acquisition.Result.Path(a1), a0
	lea SourcePath, a1
	move.w #acquisition.PATH_BYTES-1, d0
copy
	move.b (a0)+, (a1)+
	dbra d0, copy
	movem.l (sp)+, d0-d2/a0-a2
	move.w (sp)+, ccr
	rts
	.bend  ; sourceAcquisitionFailure

; Explicit unordered manifests retain file order and ordinary semantic handling.
; Each complete physical file enters the same owned capture/replay path; successful
; replay acknowledges its capture before the next path is read from the manifest.
; D0/CCR=status; other registers preserved. InputHandle remains manifest-owned.
prepareSequentialSources	.block
	movem.l d1-d7/a0-a6, -(sp)
	moveq #1, d7
next
	move.l d7, SourceOrdinal
	bsr.w readManifestPath
	bne.w failed
	lea AcquisitionFile, a1
	move.l #SourcePath, acquisition.FileSpec.Path(a1)
	move.l d7, acquisition.FileSpec.Owner(a1)
	move.l d7, acquisition.FileSpec.Origin(a1)
	clr.l acquisition.FileSpec.Derived(a1)
	clr.w acquisition.FileSpec.RootFile(a1)
	cmpi.l #1, d7
	bne.w rootReady
	move.w #1, acquisition.FileSpec.RootFile(a1)
rootReady
	move.w #acquisition.BODY, acquisition.FileSpec.Policy(a1)
	clr.l acquisition.FileSpec.SelectedName(a1)
	clr.l acquisition.FileSpec.SelectedBytes(a1)
	lea SourceAcquisition, a0
	lea Front, a2
	jsr acquisition.readSelected
	beq.w captured
	bsr.w sourceAcquisitionFailure
	bra.w failed
captured
	move.l d1, ProducerAttempt+REQUEST_SPAN+Span.Start
	move.l d2, ProducerAttempt+REQUEST_SPAN+Span.End
	move.l d7, ProducerAttempt+REQUEST_SPAN+Span.File
	lea ProducerAttempt+REQUEST_SPAN, a0
	bsr.w replayReportedSpan
	bne.w failed
	move.l ProducerAttempt+REQUEST_SPAN+Span.Start, d1
	move.l ProducerAttempt+REQUEST_SPAN+Span.End, d2
	cmp.l d1, d2
	beq.w acknowledged
	lea SourceAcquisition, a0
	jsr acquisition.captureOwner
	movea.l a1, a0
	move.l ProducerAttempt+REQUEST_SPAN+Span.Start, d1
	jsr captures.retire
	bne.w failed
acknowledged
	addq.l #1, d7
	cmp.l SourceCount, d7
	bls.w next
	movea.l DosBase, a6
	move.l InputHandle, d1
	move.l #ManifestWord, d2
	moveq #1, d3
	.dos.read
	tst.l d0
	bne.w failed
	lea SourceAcquisition, a0
	jsr acquisition.retireCaptures
	bne.w failed
	.SOURCE_CAPTURE_SNAPSHOT CAPTURE_RELEASE
	moveq #0, d0
	bra.w done
failed
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; prepareSequentialSources

; Acknowledge semantic publication only after all producer/cache consumers finish.
; program calls this before publication ack/config retirement, and failure cleanup
; calls it before freeing any configuration scope. All registers/CCR preserved.
retireSourcePublicationBorrows	.block
	move.w ccr, -(sp)
	movem.l d0/a0-a1, -(sp)
	bsr.w privateReleaseAttempt
	lea CacheSession, a0
	jsr moduleIncremental.retireRequest
	clr.l AcquisitionOptions+acquisition.Request.Configuration
	clr.l CacheRequest+moduleIncremental.Request.Scope
	clr.l CacheRequest+moduleIncremental.Request.Origins+memory.Block.Pointer
	clr.l CacheRequest+moduleIncremental.Request.Origins+memory.Block.Capacity
	clr.l CacheRequest+moduleIncremental.Request.Origins+memory.Block.Used
	clr.l CacheCommit+moduleIncremental.Commit.Configuration+memory.Block.Pointer
	clr.l CacheCommit+moduleIncremental.Commit.Configuration+memory.Block.Capacity
	clr.l CacheCommit+moduleIncremental.Commit.Configuration+memory.Block.Used
	clr.l CacheCommit+moduleIncremental.Commit.Image+memory.Block.Pointer
	clr.l CacheCommit+moduleIncremental.Commit.Image+memory.Block.Capacity
	clr.l CacheCommit+moduleIncremental.Commit.Image+memory.Block.Used
	clr.l CacheCommit+moduleIncremental.Commit.Dependencies+memory.Block.Pointer
	clr.l CacheCommit+moduleIncremental.Commit.Dependencies+memory.Block.Capacity
	clr.l CacheCommit+moduleIncremental.Commit.Dependencies+memory.Block.Used
	movem.l (sp)+, d0/a0-a1
	move.w (sp)+, ccr
	rts
	.bend  ; retireSourcePublicationBorrows

; Copy one validated manifest include-root row into the caller's temporary plan.
; Acquisition.configure copies these rows into its actual owned search table.
; D0/CCR=status; A0/A1 clobbered, others preserved.
savePlannedRoot	.block
	move.l RootCount, d0
	sub.l IncludeRootsRemaining, d0
	bmi.w invalidInput
	lsl.l #8, d0
	movea.l PlannedRoots+memory.Block.Pointer, a1
	adda.l d0, a1
	lea SourcePath, a0
	move.w #PATH_BYTES/4-1, d0
copy
	move.l (a0)+, (a1)+
	dbra d0, copy
	moveq #0, d0
	rts
invalidInput
	moveq #1, d0
	rts
	.bend  ; savePlannedRoot

; Reuse a complete fresh span after an object miss; only projections need a read.
; Original spans keep graph ownership. BodyReady owns only a separate body read.
; D0/CCR=status,A0=borrowed replay span on success; remaining registers kept.
; Both callers hold PublicationView through compilation/replay and retirement.
materializeSourceBody	.block
	movem.l d1-d3/a1-a2, -(sp)
	tst.l BodyReady
	bne.w good
	movea.l PublicationView, a1
	movea.l program.View.Row(a1), a1
	move.l program.Work.Start(a1), d1
	move.l program.Work.End(a1), d2
	move.l program.Work.File(a1), d3
	lea SourceAcquisition+acquisition.State.Captures, a0
	jsr captures.spanComplete
	bne.w done
	tst.l d1
	bne.w good
	move.l program.Work.File(a1), BodySpan+Span.File
	lea SourceProgram, a0
	lea Front, a2
	jsr program.materialize
	bne.w done
	move.l d1, BodySpan+Span.Start
	move.l d2, BodySpan+Span.End
	move.l #1, BodyReady
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a1-a2
	tst.l d0
	bne.w returned
	movea.l PublicationView, a0
	movea.l program.View.Row(a0), a0
	tst.l BodyReady
	beq.w spanReady
	lea BodySpan, a0
spanReady
	tst.l d0
returned
	rts
	.bend  ; materializeSourceBody

; Retire only after private/root replay and all source views have returned.
; D0/CCR=status; other registers preserved. Failure cleanup still owns storage.
retireSourceBody	.block
	movem.l d1-d2/a0, -(sp)
	tst.l BodyReady
	beq.w good
	move.l BodySpan+Span.Start, d1
	move.l BodySpan+Span.End, d2
	cmp.l d1, d2
	beq.w clear
	lea SourceAcquisition+acquisition.State.Captures, a0
	jsr captures.retire
	bne.w done
clear
	clr.l BodyReady
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; retireSourceBody
