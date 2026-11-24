; @opforge-owner: opforge.assembler.source.program
; Only a sealed discovery plan with explicit, independently acquired modules
; and no configuration values to seed can be replayed. Source and object
; admission remain with acquisition and incremental; no bindings are saved.
	.priv
Saved	.struct
Count	.long ?
Dependencies	.long ?
Origins	.long ?
Names	.long ?
	.endstruct
SAVED_BYTES = Saved.Names+4
FILE_SET_BYTES = (graph.LIMIT+7)/8

; A0=source Block, A1=destination cursor. Advance A1 by Used.
packBlock	.block
	move.l memory.Block.Used(a0), d0
	movea.l memory.Block.Pointer(a0), a0
	bra.w copy
	.bend  ; packBlock

; A4=wire cursor,D1=validated length,A0=destination Block. Advance A4.
unpackBlock	.block
	move.l d1, d0
	jsr memory.reserveExact
	bne.w done
	move.l d1, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	movea.l a4, a0
	move.l d1, d0
	bsr.w copy
	movea.l a0, a4
	moveq #0, d0
done
	rts
	.bend  ; unpackBlock

; D3=candidate count before releasing configuration. Produce from the owned
; publication rows and acquisition's capture regions and origins.
recordSchedule	.block
	movem.l d0-d7/a0-a5, -(sp)
	lea -FILE_SET_BYTES(sp), sp
	movea.l sp, a3
	movea.l a3, a0
	moveq #FILE_SET_BYTES, d0
	bsr.w clearBytes
	tst.l State.PlanEnabled(a6)
	beq.w done
	tst.l State.Restored(a6)
	bne.w done
	tst.l State.SeededParameters(a6)
	bne.w done
	tst.l State.SeededMaps(a6)
	bne.w done
	move.l State.ScheduleCount(a6), d7
	cmpi.l #2, d7
	blo.w done
	bsr.w captureOwner
	cmp.l captures.State.Count(a0), d7
	bne.w done
	movea.l State.Settings+Request.Acquisition(a6), a0
	jsr acquisition.originOwner
	movea.l a1, a5
	move.l State.Schedule+memory.Block.Used(a6), d0
	add.l State.Rows+memory.Block.Used(a6), d0
	add.l State.Names+memory.Block.Used(a6), d0
	add.l memory.Block.Used(a5), d0
	addi.l #SAVED_BYTES, d0
	move.l d0, d6
	lea State.PlanOrigin(a6), a0
	jsr memory.reserveExact
	bne.w done
	move.l d6, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	move.l d7, Saved.Count(a1)
	move.l State.Rows+memory.Block.Used(a6), Saved.Dependencies(a1)
	move.l memory.Block.Used(a5), Saved.Origins(a1)
	move.l State.Names+memory.Block.Used(a6), Saved.Names(a1)
	adda.w #SAVED_BYTES, a1
	movea.l a1, a4
	lea State.Schedule(a6), a0
	bsr.w packBlock
	lea State.Rows(a6), a0
	bsr.w packBlock
	movea.l a5, a0
	bsr.w packBlock
	lea State.Names(a6), a0
	bsr.w packBlock
next
	move.l Work.File(a4), d2
	bsr.w claimFile
	bne.w release
	move.l Work.Start(a4), d1
	bsr.w captureOwner
	jsr captures.locate
	bne.w release
	cmp.l capture.Region.File(a0), d2
	bne.w release
	tst.l capture.Region.Derived(a0)
	bne.w release
	move.l capture.Region.Flags(a0), d0
	andi.l #capture.CFG_SAFE, d0
	beq.w release
	tst.l Work.NameBytes(a4)
	beq.w release
	move.l Work.Binding(a4), d0
	beq.w release
	clr.l Work.Binding(a4)
	cmp.l State.RootBinding(a6), d0
	bne.w foreign
	cmpi.l #1, d2
	bne.w release
	move.l #1, Work.Binding(a4)
	bra.w strip
foreign
	cmpi.l #1, d2
	beq.w release
strip
	clr.l Work.Start(a4)
	clr.l Work.End(a4)
	adda.w #WORK_BYTES, a4
	subq.l #1, d7
	bne.w next
	movea.l State.Settings+Request.Cache(a6), a0
	lea State.PlanOrigin(a6), a1
	jsr incremental.stageSchedule
release
	lea State.PlanOrigin(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
done
	lea FILE_SET_BYTES(sp), sp
	movem.l (sp)+, d0-d7/a0-a5
	rts
	.bend  ; recordSchedule

readSchedule	.block
	movem.l d0-d7/a0-a5, -(sp)
	lea -FILE_SET_BYTES(sp), sp
	movea.l sp, a3
	movea.l a3, a0
	moveq #FILE_SET_BYTES, d0
	bsr.w clearBytes
	tst.l State.Settings+Request.Stream(a6)
	bne.w done
	tst.l State.Settings+Request.Retire(a6)
	beq.w done
	move.l State.Settings+Request.Cache(a6), d0
	beq.w done
	movea.l d0, a0
	lea State.Paths(a6), a1
	move.l State.PathCount(a6), d1
	jsr incremental.openSchedule
	move.l d2, State.PlanEnabled(a6)
	tst.l d1
	beq.w done
	cmpi.l #SAVED_BYTES, d1
	blo.w reject
	move.l d1, d6
	movea.l a1, a5
	move.l Saved.Count(a5), d7
	cmpi.l #2, d7
	blo.w reject
	cmp.l State.PathCount(a6), d7
	bhi.w reject
	move.l d7, d5
	mulu.l #WORK_BYTES, d5
	move.l Saved.Dependencies(a5), d0
	move.l d0, d1
	andi.l #DEPENDENCY_BYTES-1, d1
	bne.w reject
	add.l d5, d0
	bcs.w reject
	move.l Saved.Origins(a5), d1
	beq.w reject
	tst.b d1
	bne.w reject
	add.l d1, d0
	bcs.w reject
	add.l Saved.Names(a5), d0
	bcs.w reject
	addi.l #SAVED_BYTES, d0
	bcs.w reject
	cmp.l d6, d0
	bne.w reject
	lea SAVED_BYTES(a5), a4
	lea State.Schedule(a6), a0
	move.l d5, d1
	bsr.w unpackBlock
	bne.w reject
	lea State.Rows(a6), a0
	move.l Saved.Dependencies(a5), d1
	bsr.w unpackBlock
	bne.w reject
	lea State.PlanOrigin(a6), a0
	move.l Saved.Origins(a5), d1
	bsr.w unpackBlock
	bne.w reject
	lea State.Names(a6), a0
	move.l Saved.Names(a5), d1
	bsr.w unpackBlock
	bne.w reject
	movea.l State.PlanOrigin+memory.Block.Pointer(a6), a4
	move.l Saved.Origins(a5), d6
validateOrigin
	movea.l a4, a0
	move.w #PATH_BYTES-1, d0
bounded
	tst.b (a0)+
	beq.w originReady
	dbra d0, bounded
	bra.w reject
originReady
	adda.w #PATH_BYTES, a4
	subi.l #PATH_BYTES, d6
	bne.w validateOrigin
	movea.l State.Rows+memory.Block.Pointer(a6), a4
	move.l Saved.Dependencies(a5), d6
dependencies
	tst.l d6
	beq.w work
	move.l Dependency.Name(a4), d0
	move.l Dependency.Bytes(a4), d1
	bsr.w planName
	bne.w reject
	adda.w #DEPENDENCY_BYTES, a4
	subq.l #DEPENDENCY_BYTES, d6
	bra.w dependencies
work
	movea.l State.Schedule+memory.Block.Pointer(a6), a4
	moveq #0, d4
	move.l d7, d6
	move.l State.PathCount(a6), d3
row
	move.l Work.File(a4), d2
	bsr.w claimFile
	bne.w reject
	subq.l #1, d2
	lsl.l #8, d2
	movea.l State.Paths+memory.Block.Pointer(a6), a0
	adda.l d2, a0
	addi.l #PATH_BYTES, d2
	cmp.l Saved.Origins(a5), d2
	bhs.w reject
	movea.l State.PlanOrigin+memory.Block.Pointer(a6), a1
	adda.l d2, a1
same
	cmpm.b (a0)+, (a1)+
	bne.w reject
	tst.b -1(a0)
	bne.w same
	move.l Work.Name(a4), d0
	move.l Work.NameBytes(a4), d1
	bsr.w planName
	bne.w reject
	move.l Work.DepStart(a4), d0
	move.l Work.DepEnd(a4), d1
	cmp.l d0, d1
	blo.w reject
	cmp.l Saved.Dependencies(a5), d1
	bhi.w reject
	or.l d1, d0
	andi.l #DEPENDENCY_BYTES-1, d0
	bne.w reject
	move.l Work.Start(a4), d0
	or.l Work.End(a4), d0
	bne.w reject
	cmpi.l #1, Work.File(a4)
	bne.w foreign
	cmpi.l #1, Work.Binding(a4)
	bne.w reject
	addq.l #1, d4
	bra.w advance
foreign
	tst.l Work.Binding(a4)
	bne.w reject
advance
	adda.w #WORK_BYTES, a4
	subq.l #1, d6
	bne.w row
	cmpi.l #1, d4
	bne.w reject
	move.l d7, State.ScheduleCount(a6)
	move.l #1, State.Restored(a6)
	bra.w done
reject
	bsr.w rejectSchedule
done
	lea FILE_SET_BYTES(sp), sp
	movem.l (sp)+, d0-d7/a0-a5
	rts
	.bend  ; readSchedule

rejectSchedule	.block
	movea.l State.Settings+Request.Cache(a6), a0
	jsr incremental.closeSchedule
	.for area in {State.Schedule, State.Rows, State.Names, State.PlanOrigin}
	lea area(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	.endfor
	clr.l State.Restored(a6)
	clr.l State.ScheduleCount(a6)
	rts
	.bend  ; rejectSchedule

; D2=one-based file ID,D3=candidate count,A3=zeroed file bitset.
; Every selected owner is unique.
claimFile	.block
	move.l d2, d0
	subq.l #1, d0
	cmp.l d3, d0
	bhs.w bad
	move.l d0, d1
	lsr.l #3, d1
	bset d0, 0(a3, d1.w)
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; claimFile

; D0=offset,D1=length,A5=wire header. D0/CCR=status.
planName	.block
	tst.l d1
	beq.w bad
	cmpi.l #records.NAME_BYTES, d1
	bhi.w bad
	add.l d1, d0
	bcs.w bad
	cmp.l Saved.Names(a5), d0
	bhi.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; planName

; Reconcile the actual entry and its occurrence identities before adopting
; the foreign origin table or allowing the first normal publication.
restoreRoot	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l State.Graph+memory.Block.Pointer(a6), a0
	cmpi.w #1, graph.GraphState.Count(a0)
	bne.w bad
	move.l State.RootBinding(a6), d1
	jsr graph.nodeForBinding
	bne.w bad
	movea.l a0, a5
	move.l graph.Node.Start(a5), d1
	moveq #1, d2
	bsr.w captureOwner
	jsr captures.locate
	bne.w bad
	move.l capture.Region.Flags(a0), d0
	andi.l #capture.CFG_SAFE, d0
	beq.w bad
	move.l State.RootBinding(a6), d1
	bsr.w bindingName
	bne.w bad
	movea.l State.Schedule+memory.Block.Pointer(a6), a4
findRoot
	tst.l Work.Binding(a4)
	bne.w root
	adda.w #WORK_BYTES, a4
	bra.w findRoot
root
	move.l State.NameBytes(a6), d0
	cmp.l Work.NameBytes(a4), d0
	bne.w bad
	lea State.Name(a6), a0
	movea.l State.Names+memory.Block.Pointer(a6), a1
	adda.l Work.Name(a4), a1
	bsr.w equalEntryName
	bne.w bad
	movea.l State.Settings+Request.Acquisition(a6), a0
	jsr acquisition.originOwner
	move.l memory.Block.Used(a1), d7
	cmp.l State.PlanOrigin+memory.Block.Used(a6), d7
	bhi.w bad
	movea.l memory.Block.Pointer(a1), a2
	movea.l State.PlanOrigin+memory.Block.Pointer(a6), a3
prefix
	tst.l d7
	beq.w admit
	tst.b (a2)
	beq.w advance
	movea.l a2, a0
	movea.l a3, a1
same
	cmpm.b (a0)+, (a1)+
	bne.w bad
	tst.b -1(a0)
	bne.w same
advance
	adda.w #PATH_BYTES, a2
	adda.w #PATH_BYTES, a3
	subi.l #PATH_BYTES, d7
	bra.w prefix
admit
	movea.l State.Settings+Request.Cache(a6), a0
	jsr incremental.adoptScheduleSources
	bne.w bad
	movea.l State.Settings+Request.Acquisition(a6), a0
	lea State.PlanOrigin(a6), a1
	move.l memory.Block.Used(a1), d0
	lsr.l #8, d0
	subq.l #1, d0
	jsr acquisition.adoptOrigins
	bne.w failed
	move.l graph.Node.Start(a5), Work.Start(a4)
	move.l graph.Node.End(a5), Work.End(a4)
	move.l #1, State.RootBinding(a6)
	moveq #0, d0
	bra.w done
failed
	move.l #1, State.Failed(a6)  ; source ownership has already transferred
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; restoreRoot
