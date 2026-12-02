; Private implementation of modules.incremental; A6=explicit Session.

_begin	.block
	movem.l d1-d7/a0-a6, -(sp)
	clr.l Session.Enabled(a6)
	clr.l Session.Unavailable(a6)
	clr.l Session.Shared(a6)
	clr.l Session.DigestPackage(a6)
	clr.l Session.Hits(a6)
	clr.l Session.Misses(a6)
	movea.l Session.Config+Settings.Directory(a6), a0
	move.l a0, d0
	beq.w good
	tst.b (a0)
	beq.w good
	movea.l Session.Config+Settings.Dos(a6), a2
	jsr files.ensureDirectory
	bne.w bad
	move.l #Empty, d1
	moveq #dos.READ_LOCK, d2
	.enterDos
	.dos.lock
	.leaveDos
	move.l d0, d4
	beq.w bad
	move.l d4, d1
	pea Session.WorkingPath(a6)
	move.l (sp)+, d2
	move.l #PATH_BYTES, d3
	.enterDos
	.dos.nameFromLock
	.leaveDos
	move.l d0, d5
	move.l d4, d1
	.enterDos
	.dos.unLock
	.leaveDos
	tst.l d5
	beq.w bad
	pea Session.RootPath(a6)
	move.l (sp)+, d1
	moveq #dos.READ_LOCK, d2
	.enterDos
	.dos.lock
	.leaveDos
	move.l d0, d4
	beq.w good
	move.l d4, d1
	pea Session.CanonicalRoot(a6)
	move.l (sp)+, d2
	move.l #PATH_BYTES, d3
	.enterDos
	.dos.nameFromLock
	.leaveDos
	move.l d0, d5
	move.l d4, d1
	.enterDos
	.dos.unLock
	.leaveDos
	tst.l d5
	beq.w good
	pea Session.ToolName(a6)
	move.l (sp)+, d1
	move.l #PATH_BYTES, d2
	.enterDos
	.dos.getProgramName
	.leaveDos
	tst.l d0
	beq.w good  ; no reliable tool identity: safely compile without reuse
	.enterDos
	.dos.getProgramDir
	.leaveDos
	move.l d0, d1
	beq.w good
	pea Session.ToolPath(a6)
	move.l (sp)+, d2
	move.l #PATH_BYTES, d3
	.enterDos
	.dos.nameFromLock
	.leaveDos
	tst.l d0
	beq.w good
	lea Session.ToolName(a6), a0
	lea Session.ToolPath(a6), a1
	; ProgramName may contain the invocation path. ProgramDir owns the executable;
	; append only its leaf, independent of the current source directory.
	movea.l a0, a2
name
	move.b (a0)+, d0
	beq.w leaf
	cmpi.b #'/', d0
	beq.w separator
	cmpi.b #':', d0
	bne.w name
separator
	movea.l a0, a2
	bra.w name
leaf
	movea.l a2, a0
	bsr.w join
	bne.w good
	bsr.w _toolIdentity
	bne.w good
	move.l #1, Session.Enabled(a6)
good
	moveq #0, d0
	bra.w done
bad
	move.l #1, Session.Unavailable(a6)
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _begin

_try	.block
	movem.l d2-d7/a0-a5, -(sp)
	clr.l Session.Hit(a6)
	clr.l Session.Saved(a6)
	move.l #1, Session.NextGeneration(a6)
	tst.l Session.Enabled(a6)
	beq.w miss
	bsr.w _paths
	bne.w miss
	clr.l Session.MetadataLoaded(a6)
	lea Session.MetaPath(a6), a0
	lea Session.Entry(a6), a1
	movea.l Session.Config+Settings.Dos(a6), a2
	jsr files.load
	bne.w buildKey
	move.l #1, Session.MetadataLoaded(a6)
buildKey
	bsr.w _buildKey
	bne.w disableReuse
	move.l Session.Key+memory.Block.Used(a6), d0
	neg.l d0
	andi.l #3, d0
	lea Session.Zero(a6), a0
	bsr.w _keyAppend
	bne.w disableReuse
	tst.l Session.MetadataLoaded(a6)
	beq.w miss
	movea.l Session.Entry+memory.Block.Pointer(a6), a5
	cmpi.l #HEADER_BYTES, Session.Entry+memory.Block.Used(a6)
	blo.w miss
	cmpi.l #MAGIC, Header.Magic(a5)
	bne.w miss
	move.l Header.Generation(a5), d0
	beq.w miss
	addq.l #1, d0
	beq.w miss
	move.l d0, Session.NextGeneration(a6)
	tst.w Session.Config+Settings.Rebuild(a6)
	bne.w miss
	move.l Header.Bytes(a5), d0
	cmp.l Session.Entry+memory.Block.Used(a6), d0
	bne.w miss
	move.l Header.KeyBytes(a5), d6
	cmp.l Session.Key+memory.Block.Used(a6), d6
	bne.w miss
	move.l Header.SourceCount(a5), d7
	beq.w miss
	cmpi.l #memory.LIMIT/SOURCE_BYTES, d7
	bhi.w miss
	move.l d7, d5
	mulu.l #SOURCE_BYTES, d5
	move.l Header.DependencyCount(a5), d4
	cmpi.l #memory.LIMIT/DEPENDENCY_BYTES, d4
	bhi.w miss
	mulu.l #DEPENDENCY_BYTES, d4
	move.l #HEADER_BYTES, d0
	add.l d6, d0
	bcs.w miss
	add.l d5, d0
	bcs.w miss
	add.l d4, d0
	bcs.w miss
	add.l Header.ConfigurationBytes(a5), d0
	bcs.w miss
	add.l Header.GuardBytes(a5), d0
	bcs.w miss
	cmp.l Session.Entry+memory.Block.Used(a6), d0
	bne.w miss
	bsr.w _checkContentDigest
	bne.w miss
	lea HEADER_BYTES(a5), a0
	movea.l Session.Key+memory.Block.Pointer(a6), a1
	move.l d6, d0
	bsr.w equal
	bne.w miss
	lea HEADER_BYTES(a5), a0
	adda.l d6, a0
	bsr.w _currentSources
	bne.w miss
	bsr.w _checkSources
	bne.w miss
	adda.l d5, a0
	move.l Header.DependencyCount(a5), d7
	bsr.w _checkDependencies
	bne.w miss
	move.l Header.ConfigurationBytes(a5), d0
	beq.w configurationReady
	lea HEADER_BYTES(a5), a0
	adda.l d6, a0
	adda.l d5, a0
	adda.l d4, a0
	move.l Header.SourceCount(a5), d1
	moveq #1, d2
	jsr cfg.validate
	bne.w miss
configurationReady
	lea Session.ImagePath(a6), a0
	lea Session.CurrentInfo(a6), a1
	movea.l Session.Config+Settings.Dos(a6), a2
	jsr files.stamp
	bne.w miss
	lea Header.ImageInfo(a5), a0
	lea Session.CurrentInfo(a6), a1
	moveq #16, d0
	bsr.w equal
	bne.w miss
	lea Session.ImagePath(a6), a0
	lea Session.Image(a6), a1
	movea.l Session.Config+Settings.Dos(a6), a2
	jsr files.load
	bne.w releaseMiss
	move.l Session.Image+memory.Block.Used(a6), d0
	cmp.l Header.ImageBytes(a5), d0
	bne.w releaseMiss
	movea.l Session.Image+memory.Block.Pointer(a6), a0
	jsr moduleImage.validate
	bne.w releaseMiss
	movea.l Session.Image+memory.Block.Pointer(a6), a0
	move.l Session.Image+memory.Block.Used(a6), d0
	move.l Header.GuardBytes(a5), d1
	movea.l Session.Entry+memory.Block.Pointer(a6), a1
	adda.l Session.Entry+memory.Block.Used(a6), a1
	suba.l d1, a1
	bsr.w _checkOriginGuards
	bne.w releaseMiss
	moveq #1, d1
	moveq #0, d0
	bra.w done

disableReuse
	clr.l Session.Enabled(a6)
	clr.l Session.Key+memory.Block.Used(a6)
	bra.w miss
releaseMiss
	lea Session.Image(a6), a0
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
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; _try

; A5=metadata with validated exact total extent. D0/CCR=status; all other
; registers preserved. Digest every payload byte before interpreting any table,
; including sparse configuration rows. ImageInfo is deliberately outside it:
; the object stamp is obtained only after successful object publication.
_checkContentDigest	.block
	movem.l d1-d2/a0, -(sp)
	move.l Header.Bytes(a5), d0
	cmpi.l #HEADER_BYTES, d0
	blo.w bad
	cmpi.l #memory.LIMIT, d0
	bhi.w bad
	subi.l #HEADER_BYTES, d0
	lea HEADER_BYTES(a5), a0
	bsr.w _digest
	cmp.l Header.ContentDigest(a5), d1
	bne.w bad
	cmp.l Header.ContentDigest+4(a5), d2
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; _checkContentDigest

_checkDependencies	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
next
	tst.l d7
	beq.w good
	move.l Dependency.Module(a4), d6
	cmpi.l #65535, d6
	bhi.w bad
	mulu.l #GENERATION_BYTES, d6
	move.l d6, d0
	addi.l #GENERATION_BYTES, d0
	bcs.w bad
	cmp.l Session.Generations+memory.Block.Used(a6), d0
	bhi.w bad
	movea.l Session.Generations+memory.Block.Pointer(a6), a0
	adda.l d6, a0
	tst.l Generation.Changed(a0)
	bne.w bad
	move.l Generation.Number(a0), d0
	cmp.l Dependency.Generation(a4), d0
	bne.w bad
	movea.l Session.Current+Request.Registry(a6), a0
	lea Dependency.Name(a4), a1
	moveq #0, d2
length
	tst.b 0(a1, d2.l)
	beq.w named
	addq.l #1, d2
	cmpi.l #moduleObjectStore.NAME_BYTES, d2
	bhs.w bad
	bra.w length
named
	jsr moduleRegistry.findObject
	bne.w bad
	cmp.l Dependency.Module(a4), d1
	bne.w bad
	adda.w #DEPENDENCY_BYTES, a4
	subq.l #1, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _checkDependencies

_paths	.block
	movem.l d1, -(sp)
	move.l Session.Current+Request.Ordinal(a6), d1
	bsr.w _modulePaths
	movem.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; _paths

_modulePaths	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l Session.Current+Request.Name(a6), a1
	move.l Session.Current+Request.NameBytes(a6), d2
	lea Session.FileName(a6), a2
	jsr moduleObjectStore.makeName
	bne.w done
	movea.l Session.Config+Settings.Directory(a6), a0
	lea Session.ImagePath(a6), a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	lea Session.FileName(a6), a0
	lea Session.ImagePath(a6), a1
	bsr.w join
	bne.w done
	lea Session.ImagePath(a6), a0
	lea Session.MetaPath(a6), a1
	move.l #PATH_BYTES*2, d0
	bsr.w copy
	; Generated names always end in .ofm; companion replaces only the last byte.
	lea Session.MetaPath(a6), a0
scan
	tst.b (a0)+
	bne.w scan
	move.b #'i', -2(a0)
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _modulePaths

	.pub
; A0=NUL leaf,A1=bounded writable path. D0/CCR=status; others preserved.
join	.block
	movem.l d1-d3/a0-a2, -(sp)
	movea.l a1, a2
	moveq #0, d2
end
	cmpi.l #PATH_BYTES-2, d2
	bhs.w bad
	move.b (a2)+, d0
	beq.w append
	addq.l #1, d2
	bra.w end
append
	subq.l #1, a2
	tst.l d2
	beq.w text
	cmpi.b #':', -1(a2)
	beq.w text
	cmpi.b #'/', -1(a2)
	beq.w text
	move.b #'/', (a2)+
	addq.l #1, d2
text
	cmpi.l #PATH_BYTES-1, d2
	bhs.w bad
	move.b (a0)+, (a2)+
	beq.w good
	addq.l #1, d2
	bra.w text
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; join
	.priv

_digest	.block
	jmp digest.bytes
	.bend  ; _digest

_digestBytes	.block
	jmp digest.update
	.bend  ; _digestBytes
