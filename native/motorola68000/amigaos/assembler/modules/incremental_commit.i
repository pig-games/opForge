; Private implementation of modules.incremental; A6=explicit Session.

_save	.block
	movem.l d1-d7/a0-a5, -(sp)
	subq.w #4, sp  ; exact sparse-guard extent, private to this save
	tst.l Session.Enabled(a6)
	beq.w good
	tst.l Session.Key+memory.Block.Used(a6)
	beq.w good
	; Count source/include/asset rows acquired by this physical module file.
	movea.l Session.Sources+memory.Block.Pointer(a6), a4
	move.l Session.Sources+memory.Block.Used(a6), d7
	moveq #0, d6
sourceCount
	tst.l d7
	beq.w sourceReady
	move.l cfg.Source.Owner(a4), d0
	cmp.l Session.Current+Request.Owner(a6), d0
	bne.w sourceNext
	addq.l #1, d6
sourceNext
	adda.l #SOURCE_BYTES, a4
	subi.l #SOURCE_BYTES, d7
	bra.w sourceCount
sourceReady
	tst.l d6
	beq.w good
	move.l Session.CommitData+Commit.Dependencies+memory.Block.Used(a6), d5
	lsr.l #2, d5
	movea.l Session.CommitData+Commit.Image+memory.Block.Pointer(a6), a0
	move.l Session.CommitData+Commit.Image+memory.Block.Used(a6), d0
	jsr moduleImage.validate
	bne.w good
	movea.l Session.CommitData+Commit.Image+memory.Block.Pointer(a6), a0
	move.l Session.CommitData+Commit.Image+memory.Block.Used(a6), d0
	bsr.w _measureOriginGuards
	bne.w good
	move.l d1, (sp)
	move.l d6, d0
	mulu.l #SOURCE_BYTES, d0
	move.l d5, d1
	mulu.l #DEPENDENCY_BYTES, d1
	add.l d1, d0
	bcs.w good
	addi.l #HEADER_BYTES, d0
	bcs.w good
	add.l Session.Key+memory.Block.Used(a6), d0
	bcs.w good
	add.l Session.CommitData+Commit.Configuration+memory.Block.Used(a6), d0
	bcs.w good
	add.l (sp), d0
	bcs.w good
	move.l d0, d4
	lea Session.Entry(a6), a0
	jsr memory.reserveExact
	bne.w good
	move.l d4, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a5
	movea.l a5, a1
	bsr.w clear
	move.l #MAGIC, Header.Magic(a5)
	move.l d4, Header.Bytes(a5)
	move.l Session.NextGeneration(a6), Header.Generation(a5)
	move.l Session.Key+memory.Block.Used(a6), Header.KeyBytes(a5)
	move.l d6, Header.SourceCount(a5)
	move.l d5, Header.DependencyCount(a5)
	move.l (sp), Header.GuardBytes(a5)
	move.l Session.CommitData+Commit.Configuration+memory.Block.Used(a6), Header.ConfigurationBytes(a5)
	move.l Session.CommitData+Commit.Image+memory.Block.Used(a6), Header.ImageBytes(a5)
	lea HEADER_BYTES(a5), a3
	movea.l Session.Key+memory.Block.Pointer(a6), a0
	movea.l a3, a1
	move.l Session.Key+memory.Block.Used(a6), d0
	bsr.w copy
	movea.l a1, a3
	movea.l Session.Sources+memory.Block.Pointer(a6), a4
	move.l Session.Sources+memory.Block.Used(a6), d7
sources
	tst.l d7
	beq.w sourcesDone
	move.l cfg.Source.Owner(a4), d0
	cmp.l Session.Current+Request.Owner(a6), d0
	bne.w nextSource
	movea.l a4, a0
	movea.l a3, a1
	move.l #SOURCE_BYTES, d0
	bsr.w copy
	adda.l #SOURCE_BYTES, a3
nextSource
	adda.l #SOURCE_BYTES, a4
	subi.l #SOURCE_BYTES, d7
	bra.w sources
sourcesDone
	lea HEADER_BYTES(a5), a0
	adda.l Session.Key+memory.Block.Used(a6), a0
	move.l d6, d7
	bsr.w _checkSources
	bne.w good
	movea.l Session.CommitData+Commit.Dependencies+memory.Block.Pointer(a6), a4
	move.l d5, d7
dependencies
	tst.l d7
	beq.w publication
	move.l (a4)+, d1
	move.l d1, Dependency.Module(a3)
	move.l d1, d0
	mulu.l #GENERATION_BYTES, d0
	move.l d0, d2
	addi.l #GENERATION_BYTES, d0
	cmp.l Session.Generations+memory.Block.Used(a6), d0
	bhi.w good
	movea.l Session.Generations+memory.Block.Pointer(a6), a0
	move.l Generation.Number(a0, d2.l), d0
	beq.w good  ; dependency could not persist: do not cache its consumer
	move.l d0, Dependency.Generation(a3)
	move.l d1, d0
	mulu.l #moduleRegistry.MODULE_BYTES, d0
	movea.l Session.Current+Request.Registry(a6), a0
	movea.l moduleRegistry.State.Modules+memory.Block.Pointer(a0), a0
	adda.l d0, a0
	lea moduleRegistry.Module.FileName(a0), a0
	lea Dependency.Name(a3), a1
	move.l #moduleObjectStore.NAME_BYTES, d0
	bsr.w copy
	adda.w #DEPENDENCY_BYTES, a3
	subq.l #1, d7
	bra.w dependencies
publication
	bsr.w _writeConfiguration
	bne.w good
	movea.l Session.CommitData+Commit.Image+memory.Block.Pointer(a6), a0
	move.l Session.CommitData+Commit.Image+memory.Block.Used(a6), d0
	movea.l a3, a1
	move.l (sp), d1
	bsr.w _writeOriginGuards
	bne.w good
	cmp.l (sp), d1
	bne.w good
	; Seal all payload bytes after vector conversion and tail-guard construction.
	lea HEADER_BYTES(a5), a0
	move.l Header.Bytes(a5), d0
	subi.l #HEADER_BYTES, d0
	bsr.w _digest
	move.l d1, Header.ContentDigest(a5)
	move.l d2, Header.ContentDigest+4(a5)
	; Remove the validity marker first, even when the subsequent replacement fails.
	bsr.w _invalidateModuleCache
	bne.w good
	lea Session.ImagePath(a6), a0
	lea Session.CommitData+Commit.Image(a6), a1
	movea.l Session.Config+Settings.Dos(a6), a2
	jsr files.save
	bne.w good
	lea Session.ImagePath(a6), a0
	movea.l Session.Entry+memory.Block.Pointer(a6), a1
	lea Header.ImageInfo(a1), a1
	jsr files.stamp
	bne.w good
	lea Session.MetaPath(a6), a0
	lea Session.Entry(a6), a1
	jsr files.save
	bne.w good
	move.l #1, Session.Saved(a6)
good
	moveq #0, d0
	addq.w #4, sp
	movem.l (sp)+, d1-d7/a0-a5
	rts
	.bend  ; _save

; A3=destination after dependencies,A5=OFI Header,A6=Session.
; D0/CCR=status,A3 advances over the optional configuration program; others
; preserved. Convert only the copied vector: the caller's current-ID program
; remains immutable. Every vector entry must name a guarded source of this owner.
_writeConfiguration	.block
	movem.l d1-d7/a0-a2/a4-a5, -(sp)
	move.l Header.ConfigurationBytes(a5), d0
	beq.w good
	cmp.l Session.CommitData+Commit.Configuration+memory.Block.Capacity(a6), d0
	bhi.w bad
	movea.l Session.CommitData+Commit.Configuration+memory.Block.Pointer(a6), a0
	move.l a0, d1
	beq.w bad
	moveq #0, d1
	moveq #0, d2
	jsr cfg.validate
	bne.w bad
	move.l Header.ConfigurationBytes(a5), d0
	movea.l a3, a1
	bsr.w copy
	movea.l a3, a5
	movea.l a5, a0
	jsr cfg.positions
	movea.l a3, a4
	move.l cfg.Header.OriginCount(a5), d5
	move.l (a4), d0
	cmp.l Session.Current+Request.Owner(a6), d0
	bne.w bad
origin
	move.l (a4), d0
	beq.w bad
	cmpi.l #memory.LIMIT/PATH_BYTES-1, d0
	bhi.w bad
	mulu.l #PATH_BYTES, d0
	move.l d0, d1
	addi.l #PATH_BYTES, d1
	move.l Session.Current+Request.Origins+memory.Block.Used(a6), d2
	cmp.l Session.Current+Request.Origins+memory.Block.Capacity(a6), d2
	bhi.w bad
	cmp.l d2, d1
	bhi.w bad
	move.l Session.Current+Request.Origins+memory.Block.Pointer(a6), d2
	beq.w bad
	add.l d2, d1
	bcs.w bad
	add.l d2, d0
	movea.l d0, a0
	tst.b (a0)
	beq.w bad
	; Current origin rows are bounded independently of the source-table paths.
	movea.l a0, a1
	move.w #PATH_BYTES-1, d0
bounded
	tst.b (a1)+
	beq.w pathReady
	dbra d0, bounded
	bra.w bad
pathReady
	movea.l Session.Entry+memory.Block.Pointer(a6), a2
	move.l Header.SourceCount(a2), d4
	adda.l Header.KeyBytes(a2), a2
	adda.w #HEADER_BYTES, a2
	moveq #0, d6
find
	cmp.l d4, d6
	bhs.w bad
	move.l cfg.Source.Owner(a2), d0
	cmp.l Session.Current+Request.Owner(a6), d0
	bne.w advance
	lea cfg.Source.Path(a2), a1
	bsr.w samePath
	tst.l d0
	beq.w matched
advance
	adda.l #SOURCE_BYTES, a2
	addq.l #1, d6
	bra.w find
matched
	move.l d6, (a4)+
	subq.l #1, d5
	bne.w origin
	movea.l a5, a0
	move.l cfg.Header.Bytes(a5), d0
	movea.l Session.Entry+memory.Block.Pointer(a6), a1
	move.l Header.SourceCount(a1), d1
	moveq #1, d2
	jsr cfg.validate
	bne.w bad
	movea.l a5, a3
	adda.l cfg.Header.Bytes(a5), a3
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a2/a4-a5
	tst.l d0
	rts
	.bend  ; _writeConfiguration

_published	.block
	movem.l d1-d4/a0-a2, -(sp)
	tst.l Session.Enabled(a6)
	beq.w good
	move.l Session.Current+Request.Ordinal(a6), d3
	mulu.l #GENERATION_BYTES, d3
	cmp.l Session.Generations+memory.Block.Used(a6), d3
	bne.w bad
	lea Session.Generations(a6), a0
	move.l d3, d0
	addi.l #GENERATION_BYTES, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d3, a1
	clr.l Generation.Number(a1)
	move.l #1, Generation.Changed(a1)
	tst.l Session.Hit(a6)
	bne.w hit
	addq.l #1, Session.Misses(a6)
	tst.l Session.Saved(a6)
	beq.w commit
	move.l Session.NextGeneration(a6), Generation.Number(a1)
	bra.w commit
hit
	clr.l Generation.Changed(a1)
	move.l Session.NextGeneration(a6), Generation.Number(a1)
commit
	addi.l #GENERATION_BYTES, memory.Block.Used(a0)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a2
	tst.l d0
	rts
	.bend  ; _published

	.pub
; A0/A1=equal-size bytes,D0=length. D0/CCR=0 equal,1 distinct; others kept.
equal	.block
	movem.l d1/a0-a1, -(sp)
	tst.l d0
	beq.w good
next
	cmpm.b (a0)+, (a1)+
	bne.w bad
	subq.l #1, d0
	bne.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; equal
	.priv

_releaseAttempt	.block
	movem.l d0/a0, -(sp)
	lea Session.Key(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea Session.Entry(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea Session.Image(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movem.l (sp)+, d0/a0
	rts
	.bend  ; _releaseAttempt

_finish	.block
	movem.l d0-d7/a0-a6, -(sp)
	tst.l Session.Enabled(a6)
	beq.w release
	tst.w Session.Config+Settings.Quiet(a6)
	bne.w release
	lea Report, a0
	lea Session.Report(a6), a1
	move.l #REPORT_BYTES, d0
	bsr.w copy
	move.l Session.Hits(a6), d0
	lea Session.Report+ReportLayout.Hits(a6), a0
	bsr.w _hex
	move.l Session.Misses(a6), d0
	lea Session.Report+ReportLayout.Misses(a6), a0
	bsr.w _hex
	.enterDos
	.dos.output
	.leaveDos
	move.l d0, d1
	pea Session.Report(a6)
	move.l (sp)+, d2
	move.l #REPORT_BYTES, d3
	.enterDos
	.dos.write
	.leaveDos
release
	bsr.w _releaseAttempt
	lea Session.Invariant(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea Session.Sources(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea Session.Generations(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	clr.l Session.Enabled(a6)
	movem.l (sp)+, d0-d7/a0-a6
	rts
	.bend  ; _finish

_hex	.block
	movem.l d0-d3/a0, -(sp)
	moveq #COUNTER_DIGITS-1, d3
next
	rol.l #4, d0
	move.l d0, d1
	andi.l #15, d1
	addi.b #'0', d1
	cmpi.b #'9', d1
	bls.w digit
	addq.b #7, d1
digit
	move.b d1, (a0)+
	dbra d3, next
	movem.l (sp)+, d0-d3/a0
	rts
	.bend  ; _hex
