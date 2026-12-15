; Driver acquisition adapter for selected children. Semantic replay remains in
; source.replay; physical reader suspension and source IO remain here.
; Bind explicit root source owners/options; no callback borrows a driver context.
configureSourceReplay	.block
	movem.l a0-a1, -(sp)
	lea RootRecordSink, a1
	move.l #Records, record_sink.State.Records(a1)
	clr.l record_sink.State.Prepared(a1)
	tst.l CaptureDirectory
	beq.w provenance
	move.l #PreparedStore, record_sink.State.Prepared(a1)
provenance
	move.l #OriginSpans, record_sink.State.Origins(a1)
	move.l #PreparedOccurrences, record_sink.State.Occurrences(a1)
	move.l #PreparedSpellings, record_sink.State.Spellings(a1)
	move.l #DiagnosticSpellings, record_sink.State.DiagnosticSpellings(a1)
	move.w #1, Front+frontend.Frame.EnableOccurrences
	movea.l a1, a0
	jsr record_sink.begin
	lea SourceReplay, a0
	move.l a1, replay.State.Sink(a0)
	move.l #Front, replay.State.Front(a0)
	move.l #acquisition.assetSearch, Front+frontend.Frame.AssetSearch
	move.l #SourceAcquisition+acquisition.State.Captures, replay.State.Captures(a0)
	move.l #SourceAcquisition+acquisition.State.Origins, replay.State.Origins(a0)
	move.l #acquisition.materialize, replay.State.Materialize(a0)
	move.l #acquisition.binary, replay.State.Binary(a0)
	move.l #acquisition.libraryPath, replay.State.Library(a0)
	move.l #acquisition.visitLibraryNamespace, replay.State.Namespace(a0)
	move.l #SourceAcquisition, replay.State.Context(a0)
	move.l #testAcquisitionWhile, replay.State.Control+source_control.State.ActualWhile(a0)
	move.l #testAcquisitionIf, replay.State.Control+source_control.State.ActualIf(a0)
	move.l #testAcquisitionMatch, replay.State.Control+source_control.State.ActualMatch(a0)
	move.l #observeAcquiredUse, replay.State.Control+source_control.State.AcquiredUse(a0)
	clr.l replay.State.Listing(a0)
	tst.w CollectListing
	beq.w replayReady
	move.l #ListingSource, replay.State.Listing(a0)
replayReady
	jsr replay.begin
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; configureSourceReplay

; A0=Front,A1=normalized .use. Observe the owned physical recipe. A new
; import first runs ordinary binding in this disposable publication attempt.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
observeAcquiredUse	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #layout.NAME_BYTES, sp
	move.l d0, d7
	movea.l a0, a6
	movea.l a1, a5
	move.l PublicationView, d0
	beq.w bad
	movea.l d0, a4
	movea.l a5, a0
	jsr scopes.directiveHead
	bne.w done
	moveq #0, d1
	move.b source.RecordHeader.Length(a0), d1
	addq.l #1, d1
	add.l a0, d1
	sub.l a2, d1
	cmpi.l #5+source.NAME_TOKEN_BYTES, d1
	blo.w bad
	lea 5(a2), a5
	moveq #0, d6
	suba.l a2, a2
	cmpi.l #scopes.KEY_MODULE, d7
	bne.w physical
	movea.l a6, a0
	jsr frontend.scopeState
	movea.l a1, a2
	movea.l a5, a0
	movea.l sp, a1
	jsr imports.targetSpelling
	bne.w done
	move.l d1, d6
	move.l a0, d5
	lea SourceReplay, a0
	jsr replay.skipSibling
	bne.w done
physical
	movea.l a6, a0
	jsr frontend.physicalCapture
	move.l a1, d0
	beq.w bad
	movea.l a1, a3
	lea SourceReplay, a0
	move.l capture.Record.Origin(a3), d1
	jsr replay.location
	bne.w done
	movea.l a3, a0
	movea.l a1, a3
	movea.l a0, a1
	movea.l program.View.Row(a4), a0
	movea.l program.View.Names(a4), a2
	adda.l program.Work.Name(a0), a2
	move.l program.Work.NameBytes(a0), d1
	movea.l d5, a4
	move.l d6, d2
	lea AcquiredUses, a0
	jsr program.observeUse
	cmpi.l #program.NEW_USE, d0
	beq.w discovered
	tst.l d0
	bne.w done
	tst.l d6
	bne.w done
	movea.l a6, a0
	jsr frontend.scopeState
	movea.l a5, a0
	lea scopes.bind, a2
	jsr imports.admitAcquired
	bra.w done
discovered
	tst.l d6
	bne.w retry
	move.l a0, PendingAcquiredUse
	movea.l a6, a0
	jsr frontend.scopeState
	movea.l a5, a0
	lea scopes.bind, a2
	jsr imports.configurationTarget
	bne.w done
	move.l d1, PendingAcquiredProvider
	move.l #captureAcquiredParameters, layout.State.AcquiredUse(a1)
	bra.w done
retry
	move.w #1, AcquiredGraphPending
bad
	moveq #1, d0
done
	adda.w #layout.NAME_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; observeAcquiredUse

; A0=live scope after ordinary import evaluation. Copy this provider's
; immutable typed set into the sparse scope owned across graph retries.
; D0/CCR=1 ends the disposable replay, with a retry only after success.
; @opforge-owner: opforge.assembler.driver
; @opforge-role: delegation
captureAcquiredParameters	.block
	movem.l d1-d2/a0-a3, -(sp)
	movea.l a0, a3
	lea layout.VALUE_STATE(a3), a0
	jsr prep.parameterView
	bne.w done
	tst.l d1
	beq.w retry
	move.l AcquiredParameterScope+memory.Block.Pointer, d0
	bne.w copy
	lea AcquiredParameterScope, a0
	move.l #scopes.SCRATCH_BYTES, d0
	jsr memory.reserveExact
	bne.w done
	movea.l memory.Block.Pointer(a0), a0
	moveq #1, d0
	moveq #0, d1
	jsr scopes.begin
	bne.w done
	move.l a0, d0
copy
	movea.l d0, a1
	movea.l a3, a0
	move.l PendingAcquiredProvider, d2
	jsr scopes.seedModuleParameters
	bne.w done
	movea.l PendingAcquiredUse, a0
	move.l d1, program.UseRecipe.Parameters(a0)
retry
	move.w #1, AcquiredGraphPending
done
	clr.l PendingAcquiredUse
	movem.l (sp)+, d1-d2/a0-a3
	moveq #1, d0
	rts
	.bend  ; captureAcquiredParameters

; Root physical lookup adapter for configuration, with explicit file selection.

captureView	.block
	move.l a1, -(sp)
	movea.l a0, a1
	lea SourceAcquisition+acquisition.State.Captures, a0
	jsr captures.acquire
	movea.l (sp)+, a1
	rts
	.bend  ; captureView
releaseCaptureView	.block
	move.w ccr, -(sp)
	move.l a0, -(sp)
	lea SourceAcquisition+acquisition.State.Captures, a0
	jsr captures.releaseView
	movea.l (sp)+, a0
	move.w (sp)+, ccr
	rts
	.bend  ; releaseCaptureView
; Frontend result adapter for the root physical streaming path.
drainPrepared	.block
	move.l a0, -(sp)
	lea SourceReplay, a0
	jsr replay.drain
	beq.w done
	; Copy a failed semantic location into the physical diagnostic packet only.
	move.l SourceReplay+replay.State.Origin, OriginId
	move.l SourceReplay+replay.State.Line, SourceLine
done
	movea.l (sp)+, a0
	rts
	.bend  ; drainPrepared
