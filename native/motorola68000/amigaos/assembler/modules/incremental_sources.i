; Private implementation of modules.incremental; A6=explicit Session.

_recordSource	.block
	movem.l d0-d7/a0-a6, -(sp)
	tst.l Session.Enabled(a6)
	beq.w done
	movea.l a0, a5
	move.l d2, d5
	movea.l Session.Sources+memory.Block.Pointer(a6), a4
	move.l Session.Sources+memory.Block.Used(a6), d7
next
	tst.l d7
	beq.w append
	move.l Session.SourceOwner(a6), d0
	cmp.l cfg.Source.Owner(a4), d0
	bne.w advance
	movea.l a5, a0
	lea cfg.Source.Path(a4), a1
	bsr.w samePath
	bne.w advance
	tst.l cfg.Source.Guard(a4)
	beq.w existing  ; ordinary source access already guards the bytes
	tst.l d5
	beq.w strengthen
	cmpi.l #cfg.ARCHIVE_PRESENCE, cfg.Source.Guard(a4)
	bne.w existing
	cmpi.l #cfg.ARCHIVE_PRESENCE, d5
	beq.w existing
strengthen
	move.l d5, cfg.Source.Guard(a4)
	bsr.w sourceStamp
	bne.w disable
existing
	bsr.w _configurationSource
	bra.w done
advance
	adda.l #SOURCE_BYTES, a4
	subi.l #SOURCE_BYTES, d7
	bra.w next
append
	lea Session.Sources(a6), a0
	move.l memory.Block.Used(a0), d6
	move.l d6, d0
	addi.l #SOURCE_BYTES, d0
	jsr memory.reserve
	bne.w disable
	movea.l memory.Block.Pointer(a0), a4
	adda.l d6, a4
	move.l Session.SourceOwner(a6), cfg.Source.Owner(a4)
	movea.l a5, a0
	lea cfg.Source.Path(a4), a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	bsr.w sourceStamp
	bne.w disable
	move.l d5, cfg.Source.Guard(a4)
	bsr.w _configurationSource
	addi.l #SOURCE_BYTES, Session.Sources+memory.Block.Used(a6)
	bra.w done
disable
	tst.l Session.ConfigurationBorrow(a6)
	beq.w optional
	move.l #-1, Session.ConfigurationBorrow(a6)
optional
	clr.l Session.Enabled(a6)
done
	movem.l (sp)+, d0-d7/a0-a6
	rts
	.bend  ; _recordSource

; A4=journal row,A5=resolved file,A6=cache; D0/CCR=status.
sourceStamp	.block
	movea.l a5, a0
	lea cfg.Source.Info(a4), a1
	movea.l Session.Config+Settings.Dos(a6), a2
	jmp files.stamp
	.bend  ; sourceStamp

_checkSources	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -16(sp), sp
	movea.l a0, a4
next
	tst.l d7
	beq.w good
	lea cfg.Source.Path(a4), a0
	movea.l a0, a1
	move.w #PATH_BYTES-1, d0
validatePath
	tst.b (a1)+
	beq.w pathReady
	dbra d0, validatePath
	bra.w bad
pathReady
	movea.l sp, a1
	movea.l Session.Config+Settings.Dos(a6), a2
	jsr files.stamp
	bne.w bad
	cmpi.l #cfg.ARCHIVE_CONTENT, cfg.Source.Guard(a4)
	bhi.w bad
	cmpi.l #cfg.ARCHIVE_PRESENCE, cfg.Source.Guard(a4)
	beq.w advanceGuard
	lea cfg.Source.Info(a4), a0
	movea.l sp, a1
	moveq #16, d0
	bsr.w equal
	bne.w bad
advanceGuard
	adda.l #SOURCE_BYTES, a4
	subq.l #1, d7
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	lea 16(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _checkSources

_currentSources	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l Session.Sources+memory.Block.Pointer(a6), a4
	move.l Session.Sources+memory.Block.Used(a6), d6
	moveq #0, d5
next
	tst.l d6
	beq.w counted
	move.l cfg.Source.Owner(a4), d0
	cmp.l Session.Current+Request.Owner(a6), d0
	bne.w advance
	tst.l cfg.Source.Guard(a4)
	bne.w advance  ; archive paths are validated separately, after matching sources
	movea.l a5, a3
	move.l d7, d4
find
	tst.l d4
	beq.w bad
	; Validate every saved string before the path comparer can scan it.
	lea cfg.Source.Path(a3), a0
	movea.l a0, a1
	move.w #PATH_BYTES-1, d0
bounded
	tst.b (a1)+
	beq.w compare
	dbra d0, bounded
	bra.w bad
compare
	lea cfg.Source.Path(a4), a1
	bsr.w samePath
	bne.w nextSaved
	tst.l cfg.Source.Guard(a3)
	beq.w matched
nextSaved
	adda.l #SOURCE_BYTES, a3
	subq.l #1, d4
	bra.w find
matched
	addq.l #1, d5
advance
	adda.l #SOURCE_BYTES, a4
	subi.l #SOURCE_BYTES, d6
	bra.w next
counted
	movea.l a5, a3
saved
	tst.l d7
	beq.w matchedAll
	tst.l cfg.Source.Guard(a3)
	bne.w skipArchive
	subq.l #1, d5
skipArchive
	adda.l #SOURCE_BYTES, a3
	subq.l #1, d7
	bra.w saved
matchedAll
	tst.l d5
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _currentSources
