; Validate focused request spans before any caller workspace is written.
; @opforge-owner: opforge.vm.prvm.statement_request
	.module opforge.vm.prvm.statement_request
	.cpu 68020
	.use opforge.vm.prvm.statement_abi as abi
	.use opforge.vm.prvm.statement_inputs as inputs
	.pub
Check	.struct
Pointer	.word ?
Extent	.word ?
CountShift	.word ?
Aligned	.word ?
Mutable	.word ?
	.endstruct
CHECK_BYTES = Check.Mutable+2
	.priv
Bound	.struct
Start	.long ?
End	.long ?
	.endstruct
BOUND_BYTES = Bound.End+4
BOUND_CAPACITY = 12
	.pub
	.section code, kind=code
; A0=request,D0=available bytes. D0=status/CCR; other registers preserved.
; Output/workspace must be disjoint from every readable span and each other.
compile	.block
	movem.l d1-d3/a1, -(sp)
	lea CompileChecks, a1
	moveq #5, d1
	moveq #abi.COMPILE_FRAME_BYTES, d2
	moveq #abi.CompileFrame.StepBudget, d3
	bsr.w validate
	tst.l d0
	movem.l (sp)+, d1-d3/a1
	rts
	.bend  ; compile
; Same frame ABI,A1=optional shared budget cell. No cell/input/output overlap.
compileBudget	.block
	movem.l d1-d3/a1-a2, -(sp)
	movea.l a1, a2
	lea CompileChecks, a1
	moveq #5, d1
	moveq #abi.COMPILE_FRAME_BYTES, d2
	moveq #abi.CompileFrame.StepBudget, d3
	bsr.w validateBudget
	tst.l d0
	movem.l (sp)+, d1-d3/a1-a2
	rts
	.bend  ; compileBudget
matchBudget	.block
	movem.l d1-d3/a1-a2, -(sp)
	movea.l a1, a2
	lea MatchChecks, a1
	moveq #6, d1
	moveq #abi.MATCH_FRAME_BYTES, d2
	moveq #abi.MatchFrame.StepBudget, d3
	bsr.w validateBudget
	tst.l d0
	movem.l (sp)+, d1-d3/a1-a2
	rts
	.bend  ; matchBudget
; A0/D0=request/available bytes,A1=trusted Check table,D1=check count,
; D2=frame bytes,D3=budget field offset. D0=status/CCR; others preserved.
; Check.CountShift is log2(row stride), zero for byte extents. Tables belong to
; the calling request owner; mutable spans must be disjoint from all inputs.
validate	.block
	move.l a2, -(sp)
	suba.l a2, a2
	bsr.w validateBudget
	movea.l (sp)+, a2
	tst.l d0
	rts
	.bend  ; validate
; Same trusted-table ABI plus A2=optional shared cell. Validate the cell, then
; treat it as mutable against the frame and EVERY table span before any writes.
validateBudget	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -BOUND_CAPACITY*BOUND_BYTES(sp), sp
	movea.l sp, a6
	movea.l a0, a4
	movea.l a1, a3
	move.l d1, d7
	ble.w invalid
	cmpi.l #BOUND_CAPACITY-1, d7
	bhi.w invalid
	cmp.l d2, d0
	blo.w invalid
	move.l a4, d1
	btst #0, d1
	bne.w invalid
	move.l d2, d0
	jsr inputs.span
	bne.w done
	tst.l 0(a4, d3.l)
	bmi.w invalid
	; Keep writable bounds first. Reads only have to check that prefix.
	; A5 points to the next free slot, D6 counts writable bounds.
	movea.l a6, a5
	moveq #0, d6
	move.l a2, d0
	beq.w frame
	cmpi.l #BOUND_CAPACITY-2, d7
	bhi.w invalid
	movea.l a2, a0
	jsr inputs.budget
	bne.w done
	movea.l a2, a0
	moveq #4, d0
	movea.l a4, a1
	move.l d2, d1
	jsr inputs.separate
	bne.w done
	move.l a2, (a5)+
	move.l a2, d0
	addq.l #4, d0
	move.l d0, (a5)+
	moveq #1, d6
frame
	movea.l a5, a2  ; first readable slot
	move.l a4, (a5)+
	move.l a4, d0
	add.l d2, d0
	move.l d0, (a5)+
	move.l d6, d5
	addq.l #1, d5  ; total nonempty bounds including the frame
next
	moveq #0, d0
	move.w Check.Pointer(a3), d0
	movea.l 0(a4, d0.l), a0
	moveq #0, d0
	move.w Check.Extent(a3), d0
	move.l 0(a4, d0.l), d4
	moveq #0, d0
	move.w Check.CountShift(a3), d0
	cmpi.l #5, d0
	bhi.w invalid
	move.l #$7fffffff, d1
	lsr.l d0, d1
	cmp.l d1, d4
	bhi.w invalid
	lsl.l d0, d4
extentReady
	move.l a0, d1
	tst.w Check.Aligned(a3)
	beq.w addressReady
	btst #0, d1
	bne.w invalid
addressReady
	move.l d4, d0
	jsr inputs.span
	bne.w done
	tst.l d4
	beq.w advance
	move.l a0, d2
	add.l d2, d4  ; exclusive end, wrap checked by inputs.span
	move.l d6, d3
	tst.w Check.Mutable(a3)
	beq.w compare
	move.l d5, d3  ; writes must be disjoint from every prior range
compare
	movea.l a6, a1
	bra.w remaining
prior
	cmp.l Bound.End(a1), d2
	bhs.w priorNext
	cmp.l Bound.Start(a1), d4
	bhi.w invalid
priorNext
	adda.w #BOUND_BYTES, a1
remaining
	dbra d3, prior
	tst.w Check.Mutable(a3)
	beq.w append
	; The frame guarantees a readable row at the prefix boundary.
	; Move it to the free slot, then insert the new write in its place.
	move.l (a2), (a5)+
	move.l Bound.End(a2), (a5)+
	move.l d2, (a2)+
	move.l d4, (a2)+
	addq.l #1, d6
	bra.w stored
append
	move.l d2, (a5)+
	move.l d4, (a5)+
stored
	addq.l #1, d5
advance
	adda.w #CHECK_BYTES, a3
	subq.l #1, d7
	bne.w next
	moveq #abi.OK, d0
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
done
	lea BOUND_CAPACITY*BOUND_BYTES(sp), sp
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; validateBudget
	.endsection
	.priv
	.section data, kind=data
	.align 2
CompileChecks
	.word abi.CompileFrame.ProgramPtr, abi.CompileFrame.ProgramBytes, 0, 0, 0
	.word abi.CompileFrame.TokenPtr, abi.CompileFrame.TokenCount, 5, 1, 0
	.word abi.CompileFrame.ArenaPtr, abi.CompileFrame.ArenaBytes, 0, 0, 0
	.word abi.CompileFrame.OutputPtr, abi.CompileFrame.OutputCapacity, 0, 1, 1
	.word abi.CompileFrame.WorkspacePtr, abi.CompileFrame.WorkspaceCapacity, 0, 1, 1
MatchChecks
	.word abi.MatchFrame.ProgramPtr, abi.MatchFrame.ProgramBytes, 0, 0, 0
	.word abi.MatchFrame.PlanPtr, abi.MatchFrame.PlanBytes, 0, 1, 0
	.word abi.MatchFrame.TokenPtr, abi.MatchFrame.TokenCount, 5, 1, 0
	.word abi.MatchFrame.ArenaPtr, abi.MatchFrame.ArenaBytes, 0, 0, 0
	.word abi.MatchFrame.OutputPtr, abi.MatchFrame.OutputCapacity, 0, 1, 1
	.word abi.MatchFrame.WorkspacePtr, abi.MatchFrame.WorkspaceCapacity, 0, 1, 1
	.endsection
	.endmodule
