; Optional early configuration lookup. A6=Session; no graph publication.
CONFIGURATION_FILES = 512
CONFIGURATION_NAME_BYTES = 32
CONFIGURATION_LIMIT = 1048576
CONFIGURATION_DOS_EXAMINE = -102
CONFIGURATION_DOS_EXNEXT = -108
CONFIGURATION_NO_MORE = 232
CONFIGURATION_FIB_FRAME_BYTES = files.FIB_BYTES+4; DOS FIB longword alignment slack

; A1=cfg.Lookup,A2=cfg.View. D0/CCR=0 optional result,D1=hit.
; Borrowed View expires at _releaseConfiguration. All other registers preserved.
_earlyConfiguration	.block
	movem.l d2-d7/a0-a5, -(sp)
	movea.l a1, a4
	movea.l a2, a3
	clr.l cfg.View.Program(a3)
	clr.l cfg.View.Sources(a3)
	clr.l cfg.View.SourceCount(a3)
	tst.l Session.Enabled(a6)
	beq.w miss
	tst.w Session.Config+Settings.Rebuild(a6)
	bne.w miss
	tst.l Session.Invariant+memory.Block.Used(a6)
	beq.w miss
	; This entry point cannot overlap an ordinary candidate borrow.
	tst.l Session.Entry+memory.Block.Used(a6)
	bne.w miss
	movea.l cfg.Lookup.Name(a4), a1
	move.l cfg.Lookup.NameBytes(a4), d2
	moveq #0, d1
	lea Session.FileName(a6), a2
	jsr moduleObjectStore.makeName
	bne.w miss
	bsr.w _configurationFiles
	bne.w miss
	movea.l Session.ConfigurationFiles+memory.Block.Pointer(a6), a5
	move.l Session.ConfigurationFiles+memory.Block.Used(a6), d7
next
	tst.l d7
	beq.w miss
	movea.l a5, a0
	bsr.w _configurationName
	bne.w advance
	movea.l Session.Config+Settings.Directory(a6), a0
	lea Session.MetaPath(a6), a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	movea.l a5, a0
	lea Session.MetaPath(a6), a1
	bsr.w join
	bne.w advance
	lea Session.MetaPath(a6), a0
	lea Session.Entry(a6), a1
	movea.l Session.Config+Settings.Dos(a6), a2
	move.l #CONFIGURATION_LIMIT, d0
	jsr files.loadBounded
	bne.w reject
	bsr.w _configurationCandidate
	bne.w reject
	move.l #1, Session.ConfigurationBorrow(a6)
	moveq #1, d1
	moveq #0, d0
	bra.w done
reject
	bsr.w _discardConfiguration
advance
	adda.w #CONFIGURATION_NAME_BYTES, a5
	subi.l #CONFIGURATION_NAME_BYTES, d7
	bra.w next
miss
	moveq #0, d1
	moveq #0, d0
done
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; _earlyConfiguration

; Validate all container arithmetic before following any variable section.
; A4=Lookup,A3=View. Other registers preserved; D0/CCR=status.
_configurationCandidate	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l Session.Entry+memory.Block.Pointer(a6), a5
	move.l Session.Entry+memory.Block.Used(a6), d7
	cmpi.l #HEADER_BYTES, d7
	blo.w bad
	cmpi.l #MAGIC, Header.Magic(a5)
	bne.w bad
	cmp.l Header.Bytes(a5), d7
	bne.w bad
	move.l Header.KeyBytes(a5), d0
	andi.l #3, d0
	bne.w bad
	move.l Header.SourceCount(a5), d6
	beq.w bad
	cmpi.l #CONFIGURATION_LIMIT/SOURCE_BYTES, d6
	bhi.w bad
	mulu.l #SOURCE_BYTES, d6
	move.l Header.DependencyCount(a5), d5
	cmpi.l #CONFIGURATION_LIMIT/DEPENDENCY_BYTES, d5
	bhi.w bad
	mulu.l #DEPENDENCY_BYTES, d5
	move.l #HEADER_BYTES, d0
	add.l Header.KeyBytes(a5), d0
	bcs.w bad
	move.l d0, d4
	add.l d6, d0
	bcs.w bad
	add.l d5, d0
	bcs.w bad
	move.l d0, d3
	move.l Header.ConfigurationBytes(a5), d2
	beq.w bad
	add.l d2, d0
	bcs.w bad
	add.l Header.GuardBytes(a5), d0
	bcs.w bad
	cmp.l d7, d0
	bne.w bad
	bsr.w _checkContentDigest
	bne.w bad
	lea 0(a5, d3.l), a0
	move.l d2, d0
	move.l Header.SourceCount(a5), d1
	moveq #1, d2
	jsr cfg.validate
	bne.w bad
	movea.l a0, a2
	move.l cfg.Header.NameBytes(a2), d0
	cmp.l cfg.Lookup.NameBytes(a4), d0
	bne.w bad
	move.l cfg.Header.IdentityBytes(a2), d0
	cmp.l Session.Invariant+memory.Block.Used(a6), d0
	bne.w bad
	move.l cfg.Header.Derived(a2), d0
	cmp.l cfg.Lookup.Derived(a4), d0
	bne.w bad
	movea.l a2, a0
	movem.l a3-a4, -(sp)
	jsr cfg.positions
	movea.l a3, a5
	movea.l a1, a0
	movea.l 4(sp), a4
	movea.l cfg.Lookup.Name(a4), a1
	move.l cfg.Lookup.NameBytes(a4), d0
	bsr.w equal
	bne.w positionsBad
	movea.l a2, a0
	movea.l Session.Invariant+memory.Block.Pointer(a6), a1
	move.l Session.Invariant+memory.Block.Used(a6), d0
	bsr.w equal
	bne.w positionsBad
	; Validate all wire strings before any selected row becomes a path.
	movea.l Session.Entry+memory.Block.Pointer(a6), a0
	move.l Header.SourceCount(a0), d7
	adda.l d4, a0
	addq.l #cfg.Source.Path, a0
strings
	bsr.w _configurationString
	bne.w positionsBad
	adda.l #SOURCE_BYTES, a0
	subq.l #1, d7
	bne.w strings
	movea.l Session.Entry+memory.Block.Pointer(a6), a0
	adda.l d3, a0
	move.l cfg.Header.OriginCount(a0), d7
	moveq #0, d6
origins
	move.l (a5)+, d0
	mulu.l #SOURCE_BYTES, d0
	movea.l Session.Entry+memory.Block.Pointer(a6), a2
	adda.l d4, a2
	adda.l d0, a2
	lea cfg.Source.Path(a2), a0
	tst.l d6
	bne.w authorize
	movea.l cfg.Lookup.Path(a4), a1
	bsr.w samePath
	bne.w positionsBad
	bra.w access
authorize
	bsr.w _configurationAuthorize
	bne.w positionsBad
access
	lea cfg.Source.Path(a2), a0
	lea Session.CurrentInfo(a6), a1
	move.l a2, -(sp)
	movea.l Session.Config+Settings.Dos(a6), a2
	jsr files.stamp
	movea.l (sp)+, a2
	tst.l d0
	bne.w positionsBad
	lea cfg.Source.Info(a2), a0
	lea Session.CurrentInfo(a6), a1
	moveq #16, d0
	bsr.w equal
	bne.w positionsBad
	pea cfg.Source.Path(a2)
	move.l (sp)+, d1
	move.l #CACHE_DOS_OLD_FILE, d2
	.cacheDos CACHE_DOS_OPEN
	tst.l d0
	beq.w positionsBad
	move.l d0, d1
	.cacheDos CACHE_DOS_CLOSE
	tst.l d0
	beq.w positionsBad
	addq.l #1, d6
	subq.l #1, d7
	bne.w origins
	movem.l (sp)+, a3-a4
	movea.l Session.Entry+memory.Block.Pointer(a6), a0
	move.l Header.SourceCount(a0), cfg.View.SourceCount(a3)
	lea 0(a0, d4.l), a1
	move.l a1, cfg.View.Sources(a3)
	lea 0(a0, d3.l), a1
	move.l a1, cfg.View.Program(a3)
	moveq #0, d0
	bra.w done
positionsBad
	movem.l (sp)+, a3-a4
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; _configurationCandidate

; Only literal, first-winner include programs are emitted by the producer.
; Reapply ordinary path authorization to each selected cached origin. A0=path,
; A4=Lookup. D0/CCR=status; other registers preserved. No file is opened here.
_configurationAuthorize	.block
	movem.l d1-d7/a0-a5, -(sp)
	lea -paths.REQUEST_BYTES(sp), sp
	movea.l a0, a5
	movea.l cfg.Lookup.Path(a4), a0
	lea Session.ImagePath(a6), a1
	jsr paths.parent
	bne.w bad
	moveq #-1, d7
base
	lea Session.ImagePath(a6), a0
	jsr paths.normalize
	bne.w next
	movea.l a5, a0
	lea Session.MetaPath(a6), a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	lea Session.MetaPath(a6), a0
	jsr paths.normalize
	bne.w bad
	movea.l a5, a1
canonical
	move.b (a0)+, d0
	cmp.b (a1)+, d0
	bne.w bad
	tst.b d0
	bne.w canonical
	lea Session.MetaPath(a6), a0
	lea Session.ImagePath(a6), a1
	tst.b (a1)
	beq.w next
prefix
	move.b (a1)+, d1
	beq.w boundary
	move.b (a0)+, d2
	beq.w next
	cmpi.b #'A', d1
	blo.w foldSecond
	cmpi.b #'Z', d1
	bhi.w foldSecond
	addi.b #32, d1
foldSecond
	cmpi.b #'A', d2
	blo.w compare
	cmpi.b #'Z', d2
	bhi.w compare
	addi.b #32, d2
compare
	cmp.b d1, d2
	bne.w next
	bra.w prefix
boundary
	cmpi.b #':', -2(a1)
	beq.w relative
	cmpi.b #'/', (a0)
	bne.w next
	addq.l #1, a0
relative
	tst.b (a0)
	beq.w next
	move.l a0, paths.Request.Name(sp)
	move.l #0, paths.Request.Count(sp)
	move.l Session.Config+Settings.IncludeRoots(a6), paths.Request.Roots(sp)
	move.l Session.Config+Settings.IncludeCount(a6), paths.Request.Count(sp)
	lea Session.ImagePath(a6), a1
	move.l a1, paths.Request.Path(sp)
	move.l cfg.Lookup.Path(a4), paths.Request.Author(sp)
	movea.l Session.Config+Settings.Paths(a6), a0
	movea.l sp, a1
	jsr paths.resolve
	tst.l d0
	beq.w done
next
	addq.l #1, d7
	cmp.l Session.Config+Settings.IncludeCount(a6), d7
	bhs.w bad
	move.l d7, d0
	lsl.l #8, d0
	movea.l Session.Config+Settings.IncludeRoots(a6), a0
	adda.l d0, a0
	lea Session.ImagePath(a6), a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	bra.w base
bad
	moveq #1, d0
done
	lea paths.REQUEST_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; _configurationAuthorize

; A0=cfg.Source.Path; D0/CCR=status, all other registers preserved.
_configurationString	.block
	movem.l d1/a0, -(sp)
	move.w #PATH_BYTES-1, d1
next
	tst.b (a0)+
	beq.w good
	dbra d1, next
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; _configurationString

; Match a fully validated directory leaf to the requested generated stem.
_configurationName	.block
	movem.l d1/a0-a1, -(sp)
	lea Session.FileName(a6), a1
	moveq #0, d1
length
	tst.b 0(a0, d1.l)
	beq.w suffix
	addq.l #1, d1
	cmpi.l #30, d1
	bls.w length
	bra.w bad
suffix
	subi.l #9, d1
	bls.w bad
	cmpi.b #'-', 0(a0, d1.l)
	bne.w bad
stem
	cmpm.b (a0)+, (a1)+
	bne.w bad
	subq.l #1, d1
	bne.w stem
	cmpi.b #'-', (a1)
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; _configurationName

; One bounded directory scan per session. Capacity marks an attempted scan;
; overflow and IO errors discard the list and conservatively disable lookup.
_configurationFiles	.block
	movem.l d1-d7/a0-a5, -(sp)
	tst.l Session.ConfigurationFiles+memory.Block.Capacity(a6)
	bne.w good
	lea Session.ConfigurationFiles(a6), a0
	move.l #CONFIGURATION_FILES*CONFIGURATION_NAME_BYTES, d0
	jsr memory.reserveExact
	bne.w bad
	lea -CONFIGURATION_FIB_FRAME_BYTES(sp), sp
	move.l sp, d0
	addq.l #3, d0
	andi.l #$fffffffc, d0
	movea.l d0, a4
	move.l Session.Config+Settings.Directory(a6), d1
	moveq #-2, d2
	.cacheDos CACHE_DOS_LOCK
	move.l d0, d7
	beq.w frameBad
	move.l d7, d1
	move.l a4, d2
	.cacheDos CONFIGURATION_DOS_EXAMINE
	tst.l d0
	beq.w unlockBad
next
	move.l d7, d1
	move.l a4, d2
	.cacheDos CONFIGURATION_DOS_EXNEXT
	tst.l d0
	beq.w end
	tst.l files.Fib.EntryType(a4)
	bpl.w next
	lea files.Fib.Name(a4), a0
	moveq #0, d6
length
	cmpi.l #30, d6
	bhi.w next
	tst.b 0(a0, d6.l)
	beq.w suffix
	addq.l #1, d6
	bra.w length
suffix
	cmpi.l #10, d6
	blo.w next
	cmpi.b #'.', -4(a0, d6.l)
	bne.w next
	cmpi.b #'o', -3(a0, d6.l)
	bne.w next
	cmpi.b #'f', -2(a0, d6.l)
	bne.w next
	cmpi.b #'i', -1(a0, d6.l)
	bne.w next
	cmpi.b #'-', -9(a0, d6.l)
	bne.w next
	lea -8(a0, d6.l), a1
	moveq #3, d5
hex
	move.b (a1)+, d0
	cmpi.b #'0', d0
	blo.w next
	cmpi.b #'9', d0
	bls.w digit
	cmpi.b #'A', d0
	blo.w next
	cmpi.b #'F', d0
	bhi.w next
digit
	dbra d5, hex
	move.l Session.ConfigurationFiles+memory.Block.Used(a6), d0
	cmpi.l #CONFIGURATION_FILES*CONFIGURATION_NAME_BYTES, d0
	bhs.w unlockBad
	movea.l Session.ConfigurationFiles+memory.Block.Pointer(a6), a1
	adda.l d0, a1
	moveq #CONFIGURATION_NAME_BYTES, d0
	bsr.w clear
	addq.l #1, d6
	move.l d6, d0
	bsr.w copy
	addi.l #CONFIGURATION_NAME_BYTES, Session.ConfigurationFiles+memory.Block.Used(a6)
	bra.w next
end
	.cacheDos CACHE_DOS_IOERR
	cmpi.l #CONFIGURATION_NO_MORE, d0
	bne.w unlockBad
	move.l d7, d1
	.cacheDos CACHE_DOS_UNLOCK
	lea CONFIGURATION_FIB_FRAME_BYTES(sp), sp
	bra.w good
unlockBad
	move.l d7, d1
	.cacheDos CACHE_DOS_UNLOCK
frameBad
	clr.l Session.ConfigurationFiles+memory.Block.Used(a6)
	lea CONFIGURATION_FIB_FRAME_BYTES(sp), sp
bad
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; _configurationFiles

_releaseConfiguration	.block
	moveq #0, d0
	tst.l Session.ConfigurationBorrow(a6)
	beq.w done
	bpl.w release
	moveq #1, d0  ; a source changed while current origins were registered
release
	clr.l Session.ConfigurationBorrow(a6)
	bsr.w _discardConfiguration
done
	tst.l d0
	rts
	.bend  ; _releaseConfiguration
_discardConfiguration	.block
	movem.l d0/a0, -(sp)
	lea Session.Entry(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movem.l (sp)+, d0/a0
	rts
	.bend  ; _discardConfiguration
_releaseConfigurationFiles	.block
	movem.l d0/a0, -(sp)
	lea Session.ConfigurationFiles(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movem.l (sp)+, d0/a0
	rts
	.bend  ; _releaseConfigurationFiles

; A4=current journal Source with a fresh or previously certified stamp.
; While installing an early view it must agree with the stamp that guarded
; those bytes. Never renew an old program against a newer filesystem stamp.
; All registers kept; a mismatch latches fatal acquisition status until release.
_configurationSource	.block
	move.w ccr, -(sp)
	movem.l d0-d3/a0-a3, -(sp)
	tst.l Session.ConfigurationBorrow(a6)
	beq.w done
	movea.l Session.Entry+memory.Block.Pointer(a6), a3
	move.l Header.SourceCount(a3), d3
	adda.l Header.KeyBytes(a3), a3
	adda.w #HEADER_BYTES, a3
next
	tst.l d3
	beq.w bad
	lea cfg.Source.Path(a4), a0
	lea cfg.Source.Path(a3), a1
	bsr.w samePath
	beq.w found
	adda.l #SOURCE_BYTES, a3
	subq.l #1, d3
	bra.w next
found
	lea cfg.Source.Info(a4), a0
	lea cfg.Source.Info(a3), a1
	moveq #16, d0
	bsr.w equal
	beq.w done
bad
	move.l #-1, Session.ConfigurationBorrow(a6)
done
	movem.l (sp)+, d0-d3/a0-a3
	move.w (sp)+, ccr
	rts
	.bend  ; _configurationSource
