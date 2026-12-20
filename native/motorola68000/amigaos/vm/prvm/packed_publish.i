; Commit one complete record from State.Stage(A3) to the checked frame.
; Return its count and size. A non-match succeeds with no result records.
	lea State.Stage(a3), a0
	movea.l abi.PRVM_FRAME_RESULT_PTR(a4), a1
	moveq #abi.PRVM_RESULT_RECORD_SIZE/4-1, d0
publish
	move.l (a0)+, (a1)+
	dbra d0, publish
	moveq #1, d1
	moveq #abi.PRVM_RESULT_RECORD_SIZE, d3
	clr.l d2
	moveq #abi.PRVM_STATUS_OK, d0
	bra.w finish
noMatch
	clr.l d2
	moveq #abi.PRVM_STATUS_OK, d0
	bra.w failure
