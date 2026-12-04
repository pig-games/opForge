; @opforge-owner: opforge.assembler.driver
ArchiveChild	.struct
Request	.res api.REQUEST_BYTES
Result	.res api.RESULT_BYTES
Dependency	.res archiveBuild.DEPENDENCY_BYTES
	.endstruct
ARCHIVE_CHILD_BYTES = ArchiveChild.Dependency+archiveBuild.DEPENDENCY_BYTES

; A0=actual request,D0=ancestor count. The public assembly API owns the
; invocation lock. Each attempt retires its complete assembly state before a
; producer starts. A producer holds only its request and missing paths live.
assembleWithArchives	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d0, d7
	moveq #0, d6
	movea.l a0, a5
	movea.l RunResult, a4
	movea.l RunArchive, a3
	suba.l a6, a6
attempt
	movea.l a5, a0
	bsr.w assembleRequest
	cmpi.l #RETRY_ARCHIVE, d0
	bne.w done
	cmpi.l #8, d7
	bhs.w failed
	addq.l #1, d6
	cmpi.l #source.LINKLIB_TARGET_LIMIT-source.LINKLIB_FIRST_TARGET, d6
	bhi.w failed
	movea.l a3, a2
ancestor
	move.l a2, d0
	beq.w previous
	lea ArchivePending+archiveBuild.Dependency.Source, a0
	lea archiveBuild.Dependency.Source(a2), a1
	jsr paths.same
	beq.w failed
	movea.l archiveBuild.Dependency.Parent(a2), a2
	bra.w ancestor
previous
	move.l a6, d0
	beq.w allocateChild
	movea.l ArchivePending+archiveBuild.Dependency.Candidates+memory.Block.Pointer, a0
	movea.l ArchiveChild.Dependency+archiveBuild.Dependency.Candidates+memory.Block.Pointer(a6), a1
	jsr paths.same
	beq.w failed
	lea ArchiveChild.Dependency(a6), a0
	jsr archiveBuild.release
	bra.w prepareChild
allocateChild
	suba.l #ARCHIVE_CHILD_BYTES, sp
	movea.l sp, a6
prepareChild
	movea.l a5, a0
	lea ArchiveChild.Request(a6), a1
	move.w #api.REQUEST_BYTES-1, d0
copyRequest
	move.b (a0)+, (a1)+
	dbra d0, copyRequest
	lea ArchivePending, a0
	lea ArchiveChild.Dependency(a6), a1
	move.l a1, RunArchive
	move.w #archiveBuild.DEPENDENCY_BYTES-1, d0
takePending
	move.b (a0), (a1)+
	clr.b (a0)+
	dbra d0, takePending
	move.l a3, ArchiveChild.Dependency+archiveBuild.Dependency.Parent(a6)
	lea ArchiveChild.Request(a6), a0
	lea ArchiveChild.Result(a6), a1
	move.l a0, RunRequest
	move.l a1, RunResult
	lea ArchiveChild.Dependency+archiveBuild.Dependency.Source(a6), a1
	move.l a1, api.Request.SourcePath(a0)
	move.w #api.MODE_DISCOVERY, api.Request.Mode(a0)
	move.w #api.OUTPUT_SOURCE, api.Request.OutputKind(a0)
	clr.l api.Request.OutputPath(a0)
	clr.l api.Request.ListPath(a0)
	clr.w api.Request.StartSet(a0)
	move.w #1, api.Request.ReferenceModules(a0)
	clr.l api.Request.IncrementalDirectory(a0)
	clr.w api.Request.Rebuild(a0)
	move.l d7, d0
	addq.l #1, d0
	bsr.w assembleWithArchives
	move.l d0, d5
	move.l a5, RunRequest
	move.l a4, RunResult
	move.l a3, RunArchive
	move.l ArchiveChild.Result+api.Result.Reason(a6), api.Result.Reason(a4)
	move.l d5, d0
	beq.w attempt
	bra.w done
failed
	lea ArchivePending, a0
	jsr archiveBuild.release
	move.l #api.FAILURE_PREPARATION, api.Result.Reason(a4)
	moveq #api.FAILED, d0
done
	move.l a6, d1
	beq.w restore
	lea ArchiveChild.Dependency(a6), a0
	jsr archiveBuild.release
	adda.l #ARCHIVE_CHILD_BYTES, sp
restore
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; assembleWithArchives
