; Charge one step from State.Budget(A3). The caller has validated the budget.
; D0/CCR = OK or BUDGET_EXCEEDED. Exhaustion leaves the budget at zero.
; Preserve all other registers, including the caller's error offset in D2.
tick	.block
	tst.l State.Budget(a3)
	beq.w exhausted
	subq.l #1, State.Budget(a3)
	moveq #abi.PRVM_STATUS_OK, d0
	rts
exhausted
	moveq #abi.PRVM_STATUS_BUDGET_EXCEEDED, d0
	rts
	.bend  ; tick
