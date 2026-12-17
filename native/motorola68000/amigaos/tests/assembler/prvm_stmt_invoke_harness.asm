; Current invocation fixture layout and numeric-only service adapter.
; @opforge-owner: opforge.tests.assembler.prvm_stmt_invoke_harness
	.module opforge.tests.assembler.prvm_stmt_invoke_harness
	.cpu 68020
	.use opforge.vm.prvm.statement_abi as abi
	.use opforge.vm.prvm.statement_route as route
	.use opforge.vm.prvm.statement_fallback as fallback
	.use opforge.vm.prvm.statement_select as selector
	.use opforge.vm.prvm.statement_invoke_req as request
	.use opforge.vm.prvm.statement_policy as policy
	.use opforge.vm.prvm.statement_inputs as inputs
	.use opforge.vm.prvm.statement_text as text
	.use opforge.tests.assembler.prvm_stmt_budget_harness as budgetTests
	.pub
ScopeRow	.struct
KeywordOffset	.long ?
KeywordBytes	.long ?
PlanId	.long ?
TemplateId	.long ?
	.endstruct
SCOPE_ROW_BYTES = ScopeRow.TemplateId+4
PlanRef	.struct
Ptr	.long ?
Bytes	.long ?
	.endstruct
PLAN_REF_BYTES = PlanRef.Bytes+4
Header	.struct
Mode	.long ?
Budget	.long ?
OutputCapacity	.long ?
WorkspaceCapacity	.long ?
ProgramBytes	.long ?
PlanBytes	.long ?
TokenCount	.long ?
ArenaBytes	.long ?
NamesCount	.long ?
ScopeCount	.long ?
KeywordsBytes	.long ?
PlanCount	.long ?
HeadBytes	.long ?
	.endstruct
HEADER_BYTES = Header.HeadBytes+4
Context	.struct
Program	.long ?
Tokens	.long ?
Arena	.long ?
Scope	.long ?
Keywords	.long ?
Plans	.long ?
Head	.long ?
Output	.long ?
Fallback	.long ?
Workspace	.long ?
	.endstruct
CONTEXT_BYTES = Context.Workspace+4
CASE_ROUTE = 6
CASE_FALLBACK = 7
CASE_SELECT = 8
	.priv
STATE_OFFSET = abi.SELECT_FRAME_BYTES
SHARED_BUDGET_OFFSET = STATE_OFFSET+selector.STATE_BYTES
POLICY_OFFSET = SHARED_BUDGET_OFFSET+4
HEAD_PTR_OFFSET = POLICY_OFFSET+4
HEAD_BYTES_OFFSET = HEAD_PTR_OFFSET+4
PREFIX_OFFSET = HEAD_BYTES_OFFSET+4
LABEL_OFFSET = PREFIX_OFFSET+4
HEAD_TOKEN_OFFSET = LABEL_OFFSET+4
LOCAL_BYTES = HEAD_TOKEN_OFFSET+4
	.pub
	.section code, kind=code
; A0=Context,A1=Header52. D0/status,D1/primary,D2/secondary,D3/tertiary.
; Other registers preserved. Scope rows and plan refs are test transport only;
; this caller owns enumeration, longest-prefix choice and fallback sequencing.
run	.block
	movem.l d4-d7/a0-a6, -(sp)
	lea -LOCAL_BYTES(sp), sp
	movea.l sp, a6
	movea.l a0, a4
	movea.l a1, a5
	move.l Header.Budget(a5), SHARED_BUDGET_OFFSET(a6)
	cmpi.l #CASE_ROUTE, (a5)  ; Header.Mode (zero offset)
	beq.w routeCase
	cmpi.l #CASE_FALLBACK, (a5)
	beq.w fallbackCase
	cmpi.l #CASE_SELECT, (a5)
	beq.w selectCase
	moveq #abi.INVALID_ARGUMENT, d0
	bra.w failed
routeCase
	move.l (a4), (a6)
	move.l Header.ProgramBytes(a5), abi.InvocationInput.ProgramBytes(a6)
	move.l Context.Tokens(a4), abi.InvocationInput.TokenPtr(a6)
	move.l Header.TokenCount(a5), abi.InvocationInput.TokenCount(a6)
	move.l Context.Arena(a4), abi.InvocationInput.ArenaPtr(a6)
	move.l Header.ArenaBytes(a5), abi.InvocationInput.ArenaBytes(a6)
	move.l Header.Budget(a5), abi.InvocationInput.StepBudget(a6)
	movea.l a6, a0
	moveq #abi.INVOCATION_INPUT_BYTES, d0
	lea SHARED_BUDGET_OFFSET(a6), a1
	jsr route.extract
	bne.w failed
	tst.l d1
	beq.w routeAbsent
	move.l d2, LABEL_OFFSET(a6)
	move.l d3, HEAD_TOKEN_OFFSET(a6)
	move.l d3, d4
	lsl.l #5, d4
	movea.l Context.Tokens(a4), a0
	adda.l d4, a0
	move.l abi.TokenView.LiteralBytes(a0), HEAD_BYTES_OFFSET(a6)
	movea.l Context.Arena(a4), a1
	adda.l abi.TokenView.LiteralOffset(a0), a1
	move.l a1, HEAD_PTR_OFFSET(a6)
	bsr.w preparePrefix
	bne.w failed
	move.l PREFIX_OFFSET(a6), d1
	beq.w routeAbsent
	cmpi.l #abi.ROUTE_BYTES, Header.OutputCapacity(a5)
	blo.w overflow
	movea.l Context.Output(a4), a0
	move.l LABEL_OFFSET(a6), d2
	move.l HEAD_TOKEN_OFFSET(a6), d3
	move.l d2, (a0)+
	move.l d3, (a0)+
	move.l d1, (a0)
	moveq #1, d1
	bsr.w controls
	bra.w done
routeAbsent
	moveq #0, d2
	moveq #0, d3
	bsr.w controls
	bra.w done
fallbackCase
	move.l (a4), (a6)  ; Context.Program / FallbackFrame.ProgramPtr (zero offsets)
	move.l Header.ProgramBytes(a5), abi.FallbackFrame.ProgramBytes(a6)
	move.l Context.Tokens(a4), abi.FallbackFrame.TokenPtr(a6)
	move.l Header.TokenCount(a5), abi.FallbackFrame.TokenCount(a6)
	move.l Context.Arena(a4), abi.FallbackFrame.ArenaPtr(a6)
	move.l Header.ArenaBytes(a5), abi.FallbackFrame.ArenaBytes(a6)
	move.l Context.Output(a4), abi.FallbackFrame.OutputPtr(a6)
	move.l Header.OutputCapacity(a5), abi.FallbackFrame.OutputCapacity(a6)
	move.l Context.Workspace(a4), abi.FallbackFrame.WorkspacePtr(a6)
	move.l Header.WorkspaceCapacity(a5), abi.FallbackFrame.WorkspaceCapacity(a6)
	move.l Header.Budget(a5), abi.FallbackFrame.StepBudget(a6)
	movea.l a6, a0
	moveq #abi.FALLBACK_FRAME_BYTES, d0
	jsr fallback.run
	moveq #0, d3
	bra.w done
selectCase
	move.l Context.Head(a4), HEAD_PTR_OFFSET(a6)
	move.l Header.HeadBytes(a5), HEAD_BYTES_OFFSET(a6)
	bsr.w preparePrefix
	bne.w failed
	tst.l PREFIX_OFFSET(a6)
	beq.w selectAbsent
	bsr.w preflightPlans
	bne.w failed
	move.l (a4), (a6)
	move.l Header.ProgramBytes(a5), abi.SelectFrame.ProgramBytes(a6)
	move.l Context.Tokens(a4), abi.SelectFrame.TokenPtr(a6)
	move.l Header.TokenCount(a5), abi.SelectFrame.TokenCount(a6)
	move.l Context.Arena(a4), abi.SelectFrame.ArenaPtr(a6)
	move.l Header.ArenaBytes(a5), abi.SelectFrame.ArenaBytes(a6)
	move.l Context.Output(a4), abi.SelectFrame.OutputPtr(a6)
	move.l Header.OutputCapacity(a5), abi.SelectFrame.OutputCapacity(a6)
	move.l Context.Fallback(a4), abi.SelectFrame.FallbackPtr(a6)
	move.l Header.OutputCapacity(a5), abi.SelectFrame.FallbackCapacity(a6)
	move.l Context.Workspace(a4), abi.SelectFrame.WorkspacePtr(a6)
	move.l Header.WorkspaceCapacity(a5), abi.SelectFrame.WorkspaceCapacity(a6)
	lea STATE_OFFSET(a6), a0
	move.l a0, abi.SelectFrame.StatePtr(a6)
	move.l #selector.STATE_BYTES, abi.SelectFrame.StateBytes(a6)
	move.l Header.Budget(a5), abi.SelectFrame.StepBudget(a6)
	movea.l a6, a0
	moveq #abi.SELECT_FRAME_BYTES, d0
	lea SHARED_BUDGET_OFFSET(a6), a1
	jsr selector.begin
	bne.w failed
	bsr.w offerPass
	bne.w failed
	lea STATE_OFFSET(a6), a0
	jsr selector.finish
	bne.w failed
	tst.l d1
	bne.w selected
	lea STATE_OFFSET(a6), a0
	move.l SHARED_BUDGET_OFFSET(a6), d6
	jsr selector.derive
	bne.w failed
	sub.l SHARED_BUDGET_OFFSET(a6), d6
	bsr.w offerPass
	bne.w failed
	lea STATE_OFFSET(a6), a0
	jsr selector.finish
	bne.w failed
	; After publication, the derived scratch rows are disposable. Repeat
	; the same derivation with full validation and exactly the steps used.
	movem.l d0-d3, -(sp)
	move.l d6, -(sp)
	movea.l sp, a1
	lea STATE_OFFSET+selector.State.Fallback(a6), a0
	moveq #abi.FALLBACK_FRAME_BYTES, d0
	jsr fallback.stage
	or.l (sp)+, d0
	movem.l (sp)+, d0-d3
	beq.w selected
	moveq #abi.INVALID_ARGUMENT, d0
	bra.w failed
selected
	bsr.w controls
	bra.w done
selectAbsent
	moveq #abi.OK, d0
	bra.w failed
overflow
	moveq #abi.OUTPUT_OVERFLOW, d0

failed
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
done
	lea LOCAL_BYTES(sp), sp
	tst.l d0
	movem.l (sp)+, d4-d7/a0-a6
	rts
	.bend  ; run
	.priv
; Resolve and validate each test key, selecting the longest matching exposure.
preparePrefix	.block
	movea.l (a4), a0
	move.l Header.ProgramBytes(a5), d0
	lea SHARED_BUDGET_OFFSET(a6), a2
	jsr policy.match
	bne.w done
	move.l a1, POLICY_OFFSET(a6)
	movea.l a1, a2
	lea PrefixHead, a0
	moveq #4, d0
	lea PrefixKey, a1
	moveq #4, d1
	lea SHARED_BUDGET_OFFSET(a6), a3
	jsr budgetTests.prefix
	bne.w done
	movea.l HEAD_PTR_OFFSET(a6), a0
	move.l HEAD_BYTES_OFFSET(a6), d0
	lea SHARED_BUDGET_OFFSET(a6), a1
	jsr text.validate
	bne.w done
	clr.l PREFIX_OFFSET(a6)
	movea.l Context.Scope(a4), a3
	move.l Header.ScopeCount(a5), d7
loop
	tst.l d7
	beq.w success
	bsr.w matchKey
	bne.w done
	tst.l d1
	beq.w next
	move.l ScopeRow.KeywordBytes(a3), d0
	cmp.l PREFIX_OFFSET(a6), d0
	bls.w next
	move.l d0, PREFIX_OFFSET(a6)
next
	adda.w #SCOPE_ROW_BYTES, a3
	subq.l #1, d7
	bra.w loop
success
	moveq #abi.OK, d0
done
	tst.l d0
	rts
	.bend  ; preparePrefix
; A3=test row. Validate bounded key extent before passing borrowed key to VM.
matchKey	.block
	movem.l a0-a3, -(sp)
	move.l ScopeRow.KeywordOffset(a3), d0
	cmp.l Header.KeywordsBytes(a5), d0
	bhi.w invalid
	move.l Header.KeywordsBytes(a5), d1
	sub.l d0, d1
	cmp.l ScopeRow.KeywordBytes(a3), d1
	blo.w invalid
	movea.l Context.Keywords(a4), a1
	adda.l d0, a1
	move.l ScopeRow.KeywordBytes(a3), d1
	movea.l HEAD_PTR_OFFSET(a6), a0
	move.l HEAD_BYTES_OFFSET(a6), d0
	movea.l POLICY_OFFSET(a6), a2
	lea SHARED_BUDGET_OFFSET(a6), a3
	jsr route.prefix
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
done
	tst.l d0
	movem.l (sp)+, a0-a3
	rts
	.bend  ; matchKey
; Check every test descriptor before beginning a mutable accumulator.
preflightPlans	.block
	movea.l Context.Plans(a4), a3
	move.l Header.PlanCount(a5), d7
loop
	tst.l d7
	beq.w rows
	move.l (a3), d0
	btst #0, d0
	bne.w invalid
	movea.l d0, a0
	move.l PlanRef.Bytes(a3), d0
	jsr inputs.span
	bne.w done
	movea.l Context.Output(a4), a1
	move.l Header.OutputCapacity(a5), d1
	bsr.w separatePlan
	bne.w done
	movea.l Context.Fallback(a4), a1
	move.l Header.OutputCapacity(a5), d1
	bsr.w separatePlan
	bne.w done
	movea.l Context.Workspace(a4), a1
	move.l Header.WorkspaceCapacity(a5), d1
	bsr.w separatePlan
	bne.w done
	movea.l a6, a1
	move.l #LOCAL_BYTES, d1
	bsr.w separatePlan
	bne.w done
	adda.w #PLAN_REF_BYTES, a3
	subq.l #1, d7
	bra.w loop
rows
	movea.l Context.Scope(a4), a3
	move.l Header.ScopeCount(a5), d7
row
	tst.l d7
	beq.w success
	move.l ScopeRow.PlanId(a3), d0
	cmp.l Header.PlanCount(a5), d0
	bhs.w invalid
	adda.w #SCOPE_ROW_BYTES, a3
	subq.l #1, d7
	bra.w row
success
	moveq #abi.OK, d0
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
done
	tst.l d0
	rts
	.bend  ; preflightPlans
separatePlan	.block
	movea.l (a3), a0
	move.l PlanRef.Bytes(a3), d0
	jmp inputs.separate
	.bend  ; separatePlan
; Enumerate only the chosen longest key. Definition handles remain opaque to VM.
offerPass	.block
	movea.l Context.Scope(a4), a3
	move.l Header.ScopeCount(a5), d7
loop
	tst.l d7
	beq.w success
	move.l ScopeRow.KeywordBytes(a3), d0
	cmp.l PREFIX_OFFSET(a6), d0
	bne.w next
	bsr.w matchKey
	bne.w done
	tst.l d1
	beq.w next
	move.l ScopeRow.PlanId(a3), d2
	move.l d2, d0
	lsl.l #3, d0
	movea.l Context.Plans(a4), a1
	adda.l d0, a1
	move.l PlanRef.Bytes(a1), d1
	movea.l (a1), a1
	move.l ScopeRow.TemplateId(a3), d3
	lea STATE_OFFSET(a6), a0
	jsr selector.offer
	bne.w done
next
	adda.w #SCOPE_ROW_BYTES, a3
	subq.l #1, d7
	bra.w loop
success
	moveq #abi.OK, d0
done
	tst.l d0
	rts
	.bend  ; offerPass
; Preserve the semantic result while checking shared-cell ownership controls.
controls	.block
	movem.l d0-d3, -(sp)
	move.l SHARED_BUDGET_OFFSET(a6), d0
	cmp.l Header.Budget(a5), d0
	bhi.w failed
	movea.l a6, a0
	move.l Header.Mode(a5), d1
	moveq #abi.INVOCATION_INPUT_BYTES, d0
	cmpi.l #CASE_ROUTE, d1
	beq.w ready
	moveq #abi.SELECT_FRAME_BYTES, d0
ready
	jsr budgetTests.run
	bne.w failed
	cmpi.l #CASE_SELECT, Header.Mode(a5)
	bne.w passed
	tst.l Header.PlanCount(a5)
	beq.w passed
	movea.l Context.Plans(a4), a1
	move.l PlanRef.Bytes(a1), d1
	movea.l (a1), a1
	lea STATE_OFFSET(a6), a0
	jsr budgetTests.offer
	bne.w failed
passed
	movem.l (sp)+, d0-d3
	bra.w done
failed
	movem.l (sp)+, d0-d3
	moveq #abi.INVALID_ARGUMENT, d0
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
done
	tst.l d0
	rts
	.bend  ; controls
	.endsection
	.section data, kind=data
	.align 4
PrefixHead	.byte "NNNN"
PrefixKey	.byte "NNNX"
	.endsection
	.endmodule
