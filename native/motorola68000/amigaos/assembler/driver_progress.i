; Report synchronous phase changes. D0=event,D1=scope,A1=borrowed
; label on entry (zero on exit). Observers cannot change assembly state.
notifyProgress	.block
	move.w ccr, -(sp)
	movem.l d0-d1/a0-a3, -(sp)
	movea.l RunRequest, a0
	movea.l api.Request.Progress(a0), a3
	cmpa.w #0, a3
	beq.w done
	movea.l api.Request.Context(a0), a0
	movea.l DosBase, a2
	jsr (a3)
done
	movem.l (sp)+, d0-d1/a0-a3
	move.w (sp)+, ccr
	rts
	.bend  ; notifyProgress

beginProgress	.block
	movem.l d0-d1/a1, -(sp)
	movea.l EntryPath, a1
	moveq #api.BUILD, d1
	moveq #api.PREPARING, d0
	bsr.w notifyProgress
	movem.l (sp)+, d0-d1/a1
	rts
	.bend  ; beginProgress

; D0=event,A1=borrowed label. Preserve the caller's status registers.
beginModuleProgress	.block
	move.l d1, -(sp)
	moveq #api.MODULE, d1
	bsr.w notifyProgress
	move.l (sp)+, d1
	rts
	.bend  ; beginModuleProgress

; D0=event. All other registers preserved.
endModuleProgress	.block
	movem.l d1/a1, -(sp)
	suba.l a1, a1
	bsr.w beginModuleProgress
	movem.l (sp)+, d1/a1
	rts
	.bend  ; endModuleProgress

; Complete one private attempt; a fallback is deferred, never called assembled.
; D0=attempt status,D1=handled. All registers and incoming CCR preserved.
finishModuleProgress .block
	move.w ccr, -(sp)
	movem.l d0/a0, -(sp)
	tst.l d0
	bne.w failed
	moveq #api.DEFERRED, d0
	tst.l d1
	beq.w report
	moveq #api.REUSED, d0
	tst.w PrivateReused
	bne.w report
	moveq #api.ASSEMBLED, d0
	bra.w report
failed
	moveq #api.PROGRESS_FAILED, d0
report
	bsr.w endModuleProgress
	movem.l (sp)+, d0/a0
	move.w (sp)+, ccr
	rts
	.bend ; finishModuleProgress

; End after output and cleanup. A pending root/link phase failed; successfully
; linked output was already closed. All registers/CCR preserved, including DOS.
finishProgress	.block
	move.w ccr, -(sp)
	movem.l d0-d1/a1, -(sp)
	moveq #api.PROGRESS_FAILED, d0
	cmpi.l #RETRY_ARCHIVE, ReturnCode
	bne.w endModule
	moveq #api.DEFERRED, d0
endModule
	bsr.w endModuleProgress
	moveq #api.BUILD, d1
	suba.l a1, a1
	cmpi.l #RETRY_ARCHIVE, ReturnCode
	beq.w report
	moveq #api.PROGRESS_FAILED, d0
	tst.l ReturnCode
	bmi.w prepared
	bne.w report
	moveq #api.FINISHED, d0
	bra.w report
prepared
	moveq #api.PREPARED, d0
report
	bsr.w notifyProgress
	movem.l (sp)+, d0-d1/a1
	move.w (sp)+, ccr
	rts
	.bend ; finishProgress

; Ordinary shared replay has no private module name publication. Label its
; captured source path without changing diagnostic cursors or semantic owners.
; A0=Span. D0/CCR=replay status; other registers preserved. No borrowed pointer
; survives begin, which copies the path into its bounded presentation frame.
replayReportedSpan .block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	move.l Span.File(a4), d1
	lsl.l #8, d1
	move.l d1, d0
	addi.l #PATH_BYTES, d0
	bcs.w replay
	cmp.l SourceAcquisition+acquisition.State.Origins+memory.Block.Used, d0
	bhi.w replay
	movea.l SourceAcquisition+acquisition.State.Origins+memory.Block.Pointer, a1
	adda.l d1, a1
	moveq #api.PREPARING, d0
	bsr.w beginModuleProgress
replay
	movea.l a4, a0
	bsr.w replayCapturedSpan
	move.l d0, d7
	moveq #api.PREPARED, d0
	tst.l d7
	beq.w report
	moveq #api.PROGRESS_FAILED, d0
	tst.b ArchivePending+archiveBuild.Dependency.Source
	beq.w report
	moveq #api.DEFERRED, d0
report
	bsr.w endModuleProgress
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend ; replayReportedSpan
