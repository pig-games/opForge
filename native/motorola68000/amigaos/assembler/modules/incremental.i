; Cache transaction adapters: CLI settings, borrowed semantic views and hydration.
; The module owns wire validation, keys, IO, contexts, stamps and generations.
cacheInspect	.block
	movem.l a0-a2, -(sp)
	lea CacheSession, a0
	lea CacheStatus, a2
	jsr moduleIncremental.inspect
	movem.l (sp)+, a0-a2
	rts
	.bend  ; cacheInspect

incrementalBegin	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea CacheSettings, a0
	move.l DosBase, moduleIncremental.Settings.Dos(a0)
	move.l #SourcePath, moduleIncremental.Settings.Root(a0)
	move.l #CachePathResolver, moduleIncremental.Settings.Paths(a0)
	move.w CliMode, moduleIncremental.Settings.Mode(a0)
	move.w CliWarningsAsErrors, moduleIncremental.Settings.WarningsAsErrors(a0)
	move.w CliOutputKind, moduleIncremental.Settings.OutputKind(a0)
	move.w ArtifactState+artifacts.State.Options+artifacts.Request.StartSet, moduleIncremental.Settings.StartSet(a0)
	move.l ArtifactState+artifacts.State.Options+artifacts.Request.Start, moduleIncremental.Settings.Start(a0)
	move.l PackageSource+loader.Frame.Cpu, moduleIncremental.Settings.Cpu(a0)
	move.l PackageSource+loader.Frame.Dialect, moduleIncremental.Settings.Dialect(a0)
	move.l PackageSource+loader.Frame.Root, moduleIncremental.Settings.RootPackage(a0)
	move.l CliModuleRoots, moduleIncremental.Settings.ModuleRoots(a0)
	move.l CliModuleCount, moduleIncremental.Settings.ModuleCount(a0)
	move.l CliIncludeRoots, moduleIncremental.Settings.IncludeRoots(a0)
	move.l CliIncludeCount, moduleIncremental.Settings.IncludeCount(a0)
	tst.w ReferenceModules
	bne.w disable
	tst.w CliMode
	bne.w ready
disable
	clr.l moduleIncremental.Settings.Directory(a0)
ready
	movea.l a0, a1
	lea CacheSession, a0
	jsr moduleIncremental.begin
	bsr.w cacheInspect
	tst.l CacheSession+moduleIncremental.Session.Unavailable
	beq.w initialized
	move.l #CacheUnavailable, d2
	bsr.w reportMessage
initialized
	moveq #0, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; incrementalBegin

; D1=module registry ordinal, before or after admission. Fill semantic borrows.
prepareCacheRequest	.block
	movem.l d0/a0-a1, -(sp)
	lea CacheRequest, a1
	move.l #ProducerAttempt+REQUEST_NAME, moduleIncremental.Request.Name(a1)
	move.l ProducerAttempt+REQUEST_NAME_BYTES, moduleIncremental.Request.NameBytes(a1)
	move.l d1, moduleIncremental.Request.Ordinal(a1)
	move.l ProducerAttempt+REQUEST_SPAN+Span.File, moduleIncremental.Request.Owner(a1)
	move.l ProducerAttempt+producer.Attempt.Request+producer.Request.SeedScope, moduleIncremental.Request.Scope(a1)
	clr.l moduleIncremental.Request.Kind(a1)
	movea.l Front+frontend.Frame.Scratch, a0
	adda.l #frontend.SCOPE_STATE, a0
	cmpa.l moduleIncremental.Request.Scope(a1), a0
	bne.w ownerReady
	move.l #1, moduleIncremental.Request.Kind(a1)
ownerReady
	move.l #PrivateRegistry, moduleIncremental.Request.Registry(a1)
	move.l Front+frontend.Frame.Package, moduleIncremental.Request.Package(a1)
	move.l ProducerAttempt+producer.Attempt.Request+producer.Request.Rows, moduleIncremental.Request.Providers(a1)
	move.l ProducerAttempt+producer.Attempt.Request+producer.Request.RowBytes, moduleIncremental.Request.ProviderBytes(a1)
	move.l ProducerAttempt+producer.Attempt.Request+producer.Request.Names, moduleIncremental.Request.ProviderNames(a1)
	move.l ProducerAttempt+producer.Attempt.Request+producer.Request.NamePoolBytes, moduleIncremental.Request.ProviderNameBytes(a1)
	lea SourceAcquisition+acquisition.State.Origins, a0
	lea moduleIncremental.Request.Origins(a1), a1
	moveq #memory.Block.Used+4, d0
	bsr.w copy
	movem.l (sp)+, d0/a0-a1
	rts
	.bend  ; prepareCacheRequest

; D0/status,D1=accepted hit. Stale candidate validation misses before hydration;
; allocation/publication failure after hydration starts remains fatal.
incrementalTry	.block
	movem.l d2-d7/a0-a6, -(sp)
	move.l PrivateRegistry+moduleRegistry.State.Modules+memory.Block.Used, d1
	move.l #moduleRegistry.MODULE_BYTES, d0
	divu.l d0, d1
	bsr.w prepareCacheRequest
	lea CacheSession, a0
	lea CacheRequest, a1
	jsr moduleIncremental.preflight
	bsr.w cacheInspect
	tst.l d1
	beq.w miss
	lea CacheSession, a0
	lea ProducerAttempt+producer.Attempt.Image, a1
	jsr moduleIncremental.takeImage
	bne.w fatal
	bsr.w incrementalRestorePublication
	cmpi.l #2, d0
	beq.w stale
	tst.l d0
	bne.w fatal
	moveq #1, d1
	moveq #0, d0
	bra.w done
stale
	lea ProducerAttempt+producer.Attempt.Image, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
miss
	moveq #0, d1
	moveq #0, d0
	bra.w done
fatal
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; incrementalTry

incrementalAccepted	.block
	move.l a0, -(sp)
	lea CacheSession, a0
	jsr moduleIncremental.accept
	bsr.w cacheInspect
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; incrementalAccepted

; Caller maps lexical dependency handles; transaction module only sees stored IDs.
incrementalSave	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea CacheSession, a0
	lea SourceAcquisition+acquisition.State.Origins, a1
	jsr moduleIncremental.refreshOrigins
	tst.l CacheStatus+moduleIncremental.Status.Enabled
	beq.w good
	lea CacheDependencies, a0
	move.l ProducerAttempt+producer.Attempt.Dependencies+memory.Block.Used, d0
	jsr memory.reserveExact
	bne.w good
	clr.l memory.Block.Used(a0)
	movea.l ProducerAttempt+producer.Attempt.Dependencies+memory.Block.Pointer, a4
	movea.l memory.Block.Pointer(a0), a5
	move.l ProducerAttempt+producer.Attempt.Dependencies+memory.Block.Used, d7
next
	tst.l d7
	beq.w commit
	move.l (a4)+, d1
	bsr.w storedInterfaceModuleId
	bne.w good
	move.l d1, (a5)+
	addq.l #4, CacheDependencies+memory.Block.Used
	subq.l #4, d7
	bra.w next
commit
	bsr.w buildConfigurationProgram
	lea ConfigurationProgram, a0
	lea CacheCommit+moduleIncremental.Commit.Configuration, a1
	moveq #memory.Block.Used+4, d0
	bsr.w copy
	lea ProducerAttempt+producer.Attempt.Image, a0
	lea CacheCommit+moduleIncremental.Commit.Image, a1
	moveq #memory.Block.Used+4, d0
	bsr.w copy
	lea CacheDependencies, a0
	lea CacheCommit+moduleIncremental.Commit.Dependencies, a1
	moveq #memory.Block.Used+4, d0
	bsr.w copy
	lea CacheSession, a0
	lea CacheCommit, a1
	jsr moduleIncremental.save
	bsr.w cacheInspect
good
	moveq #0, d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; incrementalSave

incrementalReleaseAttempt	.block
	movem.l d0/a0, -(sp)
	lea CacheSession, a0
	jsr moduleIncremental.releaseAttempt
	lea CacheDependencies, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea ConfigurationProgram, a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	bsr.w cacheInspect
	movem.l (sp)+, d0/a0
	rts
	.bend  ; incrementalReleaseAttempt

incrementalInvariantKey	.block
	movem.l a0-a1, -(sp)
	movea.l Front+frontend.Frame.Package, a1
	lea CacheSession, a0
	jsr moduleIncremental.invariant
	bsr.w cacheInspect
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; incrementalInvariantKey

configureModuleObjects	.block
	movem.l a0-a1, -(sp)
	movea.l a0, a1
	lea CacheSession, a0
	jsr moduleIncremental.configureObjects
	bsr.w cacheInspect
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; configureModuleObjects

storeModuleObject	.block
	movem.l a0-a1, -(sp)
	movea.l a0, a1
	lea CacheSession, a0
	jsr moduleIncremental.storeObject
	bsr.w cacheInspect
	movem.l (sp)+, a0-a1
	tst.l d0
	rts
	.bend  ; storeModuleObject

incrementalPublished	.block
	movem.l d1/a0, -(sp)
	move.l ProducerAttempt+producer.Attempt.ModuleId, d1
	lea CacheSession, a0
	jsr moduleIncremental.published
	bsr.w cacheInspect
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; incrementalPublished

incrementalFinish	.block
	movem.l d0-d1/a0-a1, -(sp)
	movea.l RunResult, a1
	tst.l CacheSession+moduleIncremental.Session.Enabled
	beq.w release
	move.l CacheSession+moduleIncremental.Session.Hits, api.Result.Reused(a1)
	move.l CacheSession+moduleIncremental.Session.Misses, api.Result.Rebuilt(a1)
	moveq #api.BUILD, d1
	moveq #api.INCREMENTAL, d0
	bsr.w notifyProgress
release
	lea CacheSession, a0
	jsr moduleIncremental.finish
	bsr.w cacheInspect
	movem.l (sp)+, d0-d1/a0-a1
	tst.l d0
	rts
	.bend  ; incrementalFinish

; Extract unbound configuration input from the immutable graph span. The root
; is always live. Unsafe include search or a partial region uses ordinary source
; acquisition next build. This buffer lives only through the existing commit.
buildConfigurationProgram	.block
	movem.l d0-d7/a0-a6, -(sp)
	clr.l ConfigurationProgram+memory.Block.Used
	movea.l PublicationView, a0
	move.l a0, d0
	beq.w done
	movea.l program.View.Row(a0), a4
	cmpi.l #1, program.Work.File(a4)
	beq.w done
	move.l program.Work.Start(a4), d1
	cmp.l program.Work.End(a4), d1
	beq.w done
	move.l program.Work.File(a4), d2
	lea SourceAcquisition+acquisition.State.Captures, a0
	jsr captures.locate
	bne.w done
	move.l capture.Region.Flags(a0), d0
	andi.l #capture.CFG_SAFE, d0
	beq.w done
	move.l program.Work.Start(a4), d0
	cmp.l capture.Region.Base(a0), d0
	bne.w done
	move.l program.Work.End(a4), d0
	cmp.l capture.Region.End(a0), d0
	bne.w done
	lea ConfigurationBuild, a1
	move.l capture.Region.OriginStart(a0), configProgram.BuildFrame.OriginStart(a1)
	move.l capture.Region.OriginEnd(a0), configProgram.BuildFrame.OriginEnd(a1)
	move.l capture.Region.Derived(a0), configProgram.BuildFrame.Derived(a1)
	move.l #SourceAcquisition+acquisition.State.Captures, configProgram.BuildFrame.Captures(a1)
	move.l a4, configProgram.BuildFrame.Span(a1)
	movea.l PublicationView, a0
	movea.l program.View.Names(a0), a0
	adda.l program.Work.Name(a4), a0
	move.l a0, configProgram.BuildFrame.Name(a1)
	move.l program.Work.NameBytes(a4), configProgram.BuildFrame.NameBytes(a1)
	move.l CacheSession+moduleIncremental.Session.Invariant+memory.Block.Pointer, configProgram.BuildFrame.Identity(a1)
	move.l CacheSession+moduleIncremental.Session.Invariant+memory.Block.Used, configProgram.BuildFrame.IdentityBytes(a1)
	move.l #ConfigurationProgram, configProgram.BuildFrame.Output(a1)
	move.l #ConfigurationRoles, configProgram.BuildFrame.Roles(a1)
	lea ConfigurationRoles, a0
	move.l #Front, configuration.Frame.Session(a0)
	move.l #frontend.declarationRole, configuration.Frame.DeclarationRole(a0)
	move.l #frontend.updateRole, configuration.Frame.UpdateRole(a0)
	move.l #frontend.loopRole, configuration.Frame.LoopRole(a0)
	move.l #frontend.fileRole, configuration.Frame.FileRole(a0)
	move.l #frontend.captureStatementRole, configuration.Frame.StatementRole(a0)
	move.l #frontend.captureHead, configuration.Frame.Head(a0)
	lea ConfigurationBuild, a0
	jsr configProgram.build
done
	movem.l (sp)+, d0-d7/a0-a6
	rts
	.bend  ; buildConfigurationProgram
