; Focused current streaming invocation request checks; no caller scope tables.
; @opforge-owner: opforge.vm.prvm.statement_invoke_req
	.module opforge.vm.prvm.statement_invoke_req
	.cpu 68020
	.use opforge.vm.prvm.statement_abi as abi
	.use opforge.vm.prvm.statement_request as request
	.pub
	.section code, kind=code
; A0/D0=InvocationInput/bytes,A1=required shared budget cell.
; D0/status/CCR; other registers preserved. Check all inputs before charging.
headBudget	.block
	movem.l d1-d3/a1-a2, -(sp)
	movea.l a1, a2
	lea HeadChecks, a1
	moveq #3, d1
	moveq #abi.INVOCATION_INPUT_BYTES, d2
	moveq #abi.InvocationInput.StepBudget, d3
	jsr request.validateBudget
	tst.l d0
	movem.l (sp)+, d1-d3/a1-a2
	rts
	.bend  ; headBudget
; A0/D0=SelectFrame/bytes,A1=shared budget. D0/status/CCR; others preserved.
selectBudget	.block
	movem.l d1-d3/a1-a2, -(sp)
	movea.l a1, a2
	lea SelectChecks, a1
	moveq #7, d1
	moveq #abi.SELECT_FRAME_BYTES, d2
	moveq #abi.SelectFrame.StepBudget, d3
	jsr request.validateBudget
	tst.l d0
	movem.l (sp)+, d1-d3/a1-a2
	rts
	.bend  ; selectBudget
fallbackBudget	.block
	jmp request.compileBudget
	.bend  ; fallbackBudget
fallback	.block
	jmp request.compile
	.bend  ; fallback
	.endsection
	.priv
	.section data, kind=data
	.align 2
HeadChecks
	.word abi.InvocationInput.ProgramPtr, abi.InvocationInput.ProgramBytes, 0, 0, 0
	.word abi.InvocationInput.TokenPtr, abi.InvocationInput.TokenCount, 5, 1, 0
	.word abi.InvocationInput.ArenaPtr, abi.InvocationInput.ArenaBytes, 0, 0, 0
SelectChecks
	.word abi.SelectFrame.ProgramPtr, abi.SelectFrame.ProgramBytes, 0, 0, 0
	.word abi.SelectFrame.TokenPtr, abi.SelectFrame.TokenCount, 5, 1, 0
	.word abi.SelectFrame.ArenaPtr, abi.SelectFrame.ArenaBytes, 0, 0, 0
	.word abi.SelectFrame.OutputPtr, abi.SelectFrame.OutputCapacity, 0, 1, 1
	.word abi.SelectFrame.FallbackPtr, abi.SelectFrame.FallbackCapacity, 0, 1, 1
	.word abi.SelectFrame.WorkspacePtr, abi.SelectFrame.WorkspaceCapacity, 0, 1, 1
	.word abi.SelectFrame.StatePtr, abi.SelectFrame.StateBytes, 0, 1, 1
	.endsection
	.endmodule
