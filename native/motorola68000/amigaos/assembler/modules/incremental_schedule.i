; @opforge-owner: opforge.assembler.modules.incremental
; Project schedule envelope. The planner owns the payload. The cache owns the
; invocation key, all candidate stamps, acquired source stamps and file commit.
	.priv
PlanHeader	.struct
Magic	.long ?
Digest	.res 8
Key	.res 8
Sources	.long ?
	.endstruct
PLAN_HEADER_BYTES = PlanHeader.Sources+4
PLAN_MAGIC = $4f465331  ; OFS1
	.pub
; A0=session,A1=sorted candidate path Block,D1=count. Return A1/D1=borrowed
; planner payload/size, zero bytes on miss. D2 is nonzero if recording is enabled.
openSchedule	.block
	movem.l d3-d7/a0/a2-a6, -(sp)
	movea.l a0, a6
	clr.b Session.PlanPath(a6)
	move.l d1, d7
	move.l d1, d4
	movea.l memory.Block.Pointer(a1), a4
	movea.l a4, a5
	tst.l Session.Enabled(a6)
	beq.w miss
	tst.l Session.Invariant+memory.Block.Used(a6)
	beq.w miss
	movea.l Session.Invariant+memory.Block.Pointer(a6), a0
	move.l Session.Invariant+memory.Block.Used(a6), d0
	bsr.w _digest
candidate
	tst.l d7
	beq.w keyed
	movea.l a4, a0
	moveq #0, d0
length
	cmpi.l #PATH_BYTES, d0
	bhs.w miss
	addq.l #1, d0
	tst.b (a0)+
	bne.w length
	movea.l a4, a0
	bsr.w _digestBytes
	lea Session.CurrentInfo(a6), a1
	movea.l Session.Config+Settings.Dos(a6), a2
	jsr files.stamp
	bne.w miss
	lea Session.CurrentInfo(a6), a0
	moveq #16, d0
	bsr.w _digestBytes
	adda.w #PATH_BYTES, a4
	subq.l #1, d7
	bra.w candidate
keyed
	move.l d1, Session.PlanKey(a6)
	move.l d2, Session.PlanKey+4(a6)
	movea.l Session.Config+Settings.Directory(a6), a0
	lea Session.PlanPath(a6), a1
	move.l #PATH_BYTES, d0
	bsr.w copy
	lea ScheduleFile, a0
	lea Session.PlanPath(a6), a1
	bsr.w join
	beq.w pathReady
	clr.b Session.PlanPath(a6)
	bra.w miss
pathReady
	tst.w Session.Config+Settings.Rebuild(a6)
	bne.w miss
	lea Session.PlanPath(a6), a0
	lea Session.PlanFile(a6), a1
	movea.l Session.Config+Settings.Dos(a6), a2
	jsr files.load
	bne.w miss
	move.l Session.PlanFile+memory.Block.Used(a6), d6
	cmpi.l #PLAN_HEADER_BYTES, d6
	bls.w miss
	movea.l Session.PlanFile+memory.Block.Pointer(a6), a3
	cmpi.l #PLAN_MAGIC, PlanHeader.Magic(a3)
	bne.w miss
	move.l PlanHeader.Key(a3), d0
	cmp.l Session.PlanKey(a6), d0
	bne.w miss
	move.l PlanHeader.Key+4(a3), d0
	cmp.l Session.PlanKey+4(a6), d0
	bne.w miss
	lea PlanHeader.Key(a3), a0
	move.l d6, d0
	subi.l #PlanHeader.Key, d0
	bsr.w _digest
	cmp.l PlanHeader.Digest(a3), d1
	bne.w miss
	cmp.l PlanHeader.Digest+4(a3), d2
	bne.w miss
	move.l PlanHeader.Sources(a3), d7
	beq.w miss
	cmpi.l #memory.LIMIT/SOURCE_BYTES, d7
	bhi.w miss
	move.l d7, d5
	mulu.l #SOURCE_BYTES, d5
	subi.l #PLAN_HEADER_BYTES, d6
	sub.l d5, d6
	bls.w miss
	; Discovery also reads unselected candidates. Repeat their access checks
	; only when the key matches and a plan could actually replace discovery.
	movea.l a5, a4
	move.l d4, d3
access
	movea.l a4, a0
	bsr.w scheduleReadable
	bne.w miss
	adda.w #PATH_BYTES, a4
	subq.l #1, d3
	bne.w access
	lea PLAN_HEADER_BYTES(a3), a0
	bsr.w _checkSources
	bne.w miss
	bsr.w checkScheduleAccess
	bne.w miss
	lea PLAN_HEADER_BYTES(a3, d5.l), a1
	move.l d6, d1
	bra.w done
miss
	bsr.w discardSchedule
	suba.l a1, a1
	moveq #0, d1
done
	moveq #0, d2
	tst.b Session.PlanPath(a6)
	sne d2
	movem.l (sp)+, d3-d7/a0/a2-a6
	tst.l d1
	rts
	.bend  ; openSchedule

	.priv
scheduleReadable	.block
	movem.l d1-d2, -(sp)
	move.l a0, d1
	move.l #dos.MODE_OLD_FILE, d2
	.enterDos
	.dos.open
	.leaveDos
	tst.l d0
	beq.w bad
	move.l d0, d1
	.enterDos
	.dos.close
	.leaveDos
	tst.l d0
	beq.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2
	tst.l d0
	rts
	.bend  ; scheduleReadable

; A5=candidate paths,D4=count,A0=stamp-checked sources,D7=count.
; Apply the ordinary configuration include authority under each physical owner.
checkScheduleAccess	.block
	movem.l d1-d7/a0-a5, -(sp)
	lea -cfg.LOOKUP_BYTES(sp), sp
	movea.l sp, a4
	movea.l a0, a3
next
	move.l cfg.Source.Owner(a3), d0
	subq.l #1, d0
	cmp.l d4, d0
	bhs.w bad
	lsl.l #8, d0
	lea 0(a5, d0.l), a1
	move.l a1, cfg.Lookup.Path(a4)
	lea cfg.Source.Path(a3), a0
	bsr.w samePath
	beq.w advance  ; candidate paths have already been opened
	lea cfg.Source.Path(a3), a0
	bsr.w _configurationAuthorize
	bne.w bad
	lea cfg.Source.Path(a3), a0
	bsr.w scheduleReadable
	bne.w bad
advance
	adda.w #SOURCE_BYTES, a3
	subq.l #1, d7
	bne.w next
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	lea cfg.LOOKUP_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; checkScheduleAccess

	.pub
; A0=session. The live entry must have observed exactly the saved entry inputs.
; Install the checked journal only after all comparisons and allocation succeed.
adoptScheduleSources	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	tst.l Session.Enabled(a6)
	beq.w bad
	movea.l Session.PlanFile+memory.Block.Pointer(a6), a5
	move.l PlanHeader.Sources(a5), d7
	adda.w #PLAN_HEADER_BYTES, a5
	movea.l a5, a3
	move.l d7, d6
	movea.l Session.Sources+memory.Block.Pointer(a6), a4
	move.l Session.Sources+memory.Block.Used(a6), d5
next
	cmpi.l #1, cfg.Source.Owner(a3)
	bne.w advance
	tst.l cfg.Source.Guard(a3)
	bne.w advance
	bsr.w skipArchiveSources
	tst.l d5
	beq.w bad
	cmpi.l #1, cfg.Source.Owner(a4)
	bne.w bad
	lea cfg.Source.Path(a3), a0
	lea cfg.Source.Path(a4), a1
	bsr.w samePath
	bne.w bad
	lea cfg.Source.Info(a3), a0
	lea cfg.Source.Info(a4), a1
	moveq #16, d0
	bsr.w equal
	bne.w bad
	adda.w #SOURCE_BYTES, a4
	subi.l #SOURCE_BYTES, d5
advance
	adda.w #SOURCE_BYTES, a3
	subq.l #1, d6
	bne.w next
	bsr.w skipArchiveSources
	tst.l d5
	bne.w bad
	mulu.l #SOURCE_BYTES, d7
	lea Session.Sources(a6), a0
	move.l d7, d0
	jsr memory.reserveExact
	bne.w bad
	move.l d7, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	movea.l a5, a0
	move.l d7, d0
	bsr.w copy
	bsr.w discardSchedule
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; adoptScheduleSources

	.priv
; A4/D5 walk the current journal, skipping archive prerequisites already
; checked by openSchedule. Only the cursor and CCR change.
skipArchiveSources	.block
next
	tst.l d5
	beq.w done
	tst.l cfg.Source.Guard(a4)
	beq.w done
	adda.w #SOURCE_BYTES, a4
	subi.l #SOURCE_BYTES, d5
	bra.w next
done
	rts
	.bend  ; skipArchiveSources

	.pub

; A0=session. End an unsuccessful borrow, retaining the new build key.
closeSchedule	.block
	movem.l a6, -(sp)
	movea.l a0, a6
	bsr.w discardSchedule
	movem.l (sp)+, a6
	rts
	.bend  ; closeSchedule

; A0=session,A1=owned planner payload. Wrap the successful plan for commit
; after artifacts and warnings. Cache allocation failure is advisory.
stageSchedule	.block
	movem.l d0-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	tst.b Session.PlanPath(a6)
	beq.w done
	tst.l Session.Enabled(a6)
	beq.w done
	move.l Session.Sources+memory.Block.Used(a6), d6
	beq.w done
	move.l d6, d0
	add.l memory.Block.Used(a5), d0
	addi.l #PLAN_HEADER_BYTES, d0
	move.l d0, d7
	lea Session.PlanFile(a6), a0
	jsr memory.reserveExact
	bne.w done
	move.l d7, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a4
	move.l #PLAN_MAGIC, PlanHeader.Magic(a4)
	move.l Session.PlanKey(a6), PlanHeader.Key(a4)
	move.l Session.PlanKey+4(a6), PlanHeader.Key+4(a4)
	move.l d6, d0
	divu.w #SOURCE_BYTES, d0
	move.l d0, PlanHeader.Sources(a4)
	lea PLAN_HEADER_BYTES(a4), a1
	movea.l Session.Sources+memory.Block.Pointer(a6), a0
	move.l d6, d0
	bsr.w copy
	lea PLAN_HEADER_BYTES(a4,d6.l), a1
	movea.l memory.Block.Pointer(a5), a0
	move.l memory.Block.Used(a5), d0
	bsr.w copy
	lea PlanHeader.Key(a4), a0
	move.l d7, d0
	subi.l #PlanHeader.Key, d0
	bsr.w _digest
	move.l d1, PlanHeader.Digest(a4)
	move.l d2, PlanHeader.Digest+4(a4)
	move.l #1, Session.PlanPending(a6)
done
	movem.l (sp)+, d0-d7/a0-a6
	rts
	.bend  ; stageSchedule

; A0=session. Publish optional checkpoint only on successful build completion.
commitSchedule	.block
	movem.l d0/a0-a2, -(sp)
	tst.l Session.PlanPending(a0)
	beq.w done
	movea.l Session.Config+Settings.Dos(a0), a2
	lea Session.PlanFile(a0), a1
	lea Session.PlanPath(a0), a0
	jsr files.save
done
	movem.l (sp)+, d0/a0-a2
	rts
	.bend  ; commitSchedule

	.priv
discardSchedule	.block
	move.l a0, -(sp)
	lea Session.PlanFile(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	clr.l Session.PlanPending(a6)
	movea.l (sp)+, a0
	rts
	.bend  ; discardSchedule
