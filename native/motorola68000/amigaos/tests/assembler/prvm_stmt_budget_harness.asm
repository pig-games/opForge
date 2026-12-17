; Caller ownership controls for shared A9 budget cells, using current fixtures.
; @opforge-owner: opforge.tests.assembler.prvm_stmt_budget_harness
	.module opforge.tests.assembler.prvm_stmt_budget_harness
	.cpu 68020
	.use opforge.vm.prvm.statement_abi as abi
	.use opforge.vm.prvm.statement_route as route
	.use opforge.vm.prvm.statement_select as selector
	.use opforge.vm.prvm.statement_match as matcher
	.pub
ROUTE = 6
SELECT = 8
	.priv
BudgetSample	.struct
Budget	.long ?
Status	.long ?
Matched	.long ?
Captures	.long ?
Remaining	.long ?
Initial	.long ?
	.endstruct
PROBE_BYTES = BudgetSample.Initial+4
	.pub
	.section code, kind=code
; A0=successful current InvocationInput/SelectFrame,D0=frame bytes,D1=kind above.
; D0/status (zero pass,4 invariant failure); others preserved. Controls never
; alter semantic inputs. Mutable output/workspace words are restored exactly.
run	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	move.l d0, d6
	move.l d1, d7
	clr.l -(sp)
	movea.l sp, a1
	moveq #abi.BUDGET_EXCEEDED, d5
	bsr.w probe
	addq.l #4, sp
	bne.w done
	cmpi.l #ROUTE, d7
	bne.w selectFrame
	lea abi.InvocationInput.StepBudget(a4), a1
	bra.w frameCell
selectFrame
	lea abi.SelectFrame.StepBudget(a4), a1
frameCell
	moveq #abi.INVALID_ARGUMENT, d5
	bsr.w probe
	bne.w done
	movea.l (a4), a1  ; both frames' ProgramPtr (zero offset)
	adda.w #abi.MATCH_HEADER_BYTES+abi.TypePolicy.Identifier, a1
	bsr.w probe
	bne.w done
	cmpi.l #ROUTE, d7
	bne.w selectInputs
	tst.l abi.InvocationInput.TokenCount(a4)
	beq.w routeArena
	movea.l abi.InvocationInput.TokenPtr(a4), a1
	adda.w #abi.TokenView.ColStart, a1
	bsr.w probe
	bne.w done
routeArena
	cmpi.l #4, abi.InvocationInput.ArenaBytes(a4)
	blo.w passed
	movea.l abi.InvocationInput.ArenaPtr(a4), a1
	bsr.w probe
	bne.w done
	bra.w passed

selectInputs
	tst.l abi.SelectFrame.TokenCount(a4)
	beq.w selectArena
	movea.l abi.SelectFrame.TokenPtr(a4), a1
	adda.w #abi.TokenView.ColStart, a1
	bsr.w probe
	bne.w done
selectArena
	cmpi.l #4, abi.SelectFrame.ArenaBytes(a4)
	blo.w selectState
	movea.l abi.SelectFrame.ArenaPtr(a4), a1
	bsr.w probe
	bne.w done
selectState
	movea.l abi.SelectFrame.StatePtr(a4), a1
	bsr.w mutable
	bne.w done

selectOutput
	cmpi.l #4, abi.SelectFrame.OutputCapacity(a4)
	blo.w fallbackOutput
	movea.l abi.SelectFrame.OutputPtr(a4), a1
	bsr.w mutable
	bne.w done
fallbackOutput
	cmpi.l #4, abi.SelectFrame.FallbackCapacity(a4)
	blo.w workspace
	movea.l abi.SelectFrame.FallbackPtr(a4), a1
	bsr.w mutable
	bne.w done
workspace
	cmpi.l #4, abi.SelectFrame.WorkspaceCapacity(a4)
	blo.w passed
	movea.l abi.SelectFrame.WorkspacePtr(a4), a1
	bsr.w mutable
	bra.w done
passed
	moveq #abi.OK, d0
done
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; run
; A0=begun State,A1/D1=one caller plan/bytes. D0/status/CCR; others preserved.
; An offered immutable plan cannot also supply the shared budget cell.
offer	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	movea.l a1, a5
	bsr.w selectedBudget
	bne.w restore
	move.l selector.State.Budget(a4), -(sp)
	move.l (a5), -(sp)
	move.l a5, selector.State.Budget(a4)
	moveq #0, d2
	moveq #0, d3
	jsr selector.offer
	cmpi.l #abi.INVALID_ARGUMENT, d0
	bne.w failed
	move.l (sp), d0
	cmp.l (a5), d0
	bne.w failed
	moveq #abi.OK, d0
	bra.w done
failed
	moveq #abi.INVALID_ARGUMENT, d0
done
	addq.l #4, sp
	move.l (sp)+, selector.State.Budget(a4)
restore
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; offer

; Compare the staged frame through both matcher paths using a private budget.
; A4=selected state. Preserve the published selection and shared budget.
selectedBudget	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -PROBE_BYTES(sp), sp
	movea.l sp, a6
	lea selector.State.ValidationSteps(a4), a5
	move.l (a5), d6
	ble.w failed
	moveq #0, d7
probeBudget
	move.l d6, d0
	tst.l d7
	bne.w exact
	subq.l #1, d0
	bra.w seed
exact
	cmpi.l #1, d7
	beq.w seed
	addi.l #1000000, d0
seed
	move.l d0, BudgetSample.Initial(a6)
	move.l d0, (a6)  ; BudgetSample.Budget (zero offset)
	lea selector.State.Match(a4), a0
	moveq #abi.MATCH_FRAME_BYTES, d0
	movea.l a6, a1
	jsr matcher.runBudget
	movem.l d0-d2, BudgetSample.Status(a6)
	move.l (a6), BudgetSample.Remaining(a6)
	move.l BudgetSample.Initial(a6), (a6)
	move.l a5, d1
	lea selector.State.Match(a4), a0
	moveq #abi.MATCH_FRAME_BYTES, d0
	movea.l a6, a1
	jsr matcher.runSelected
	cmp.l BudgetSample.Status(a6), d0
	bne.w failed
	cmp.l BudgetSample.Matched(a6), d1
	bne.w failed
	cmp.l BudgetSample.Captures(a6), d2
	bne.w failed
	move.l (a6), d0
	cmp.l BudgetSample.Remaining(a6), d0
	bne.w failed
	tst.l d7
	bne.w advance
	cmpi.l #abi.BUDGET_EXCEEDED, BudgetSample.Status(a6)
	bne.w failed
	tst.l (a6)
	bne.w failed
advance
	addq.l #1, d7
	cmpi.l #3, d7
	blo.w probeBudget
	moveq #abi.OK, d0
	bra.w done
failed
	moveq #abi.INVALID_ARGUMENT, d0
done
	lea PROBE_BYTES(sp), sp
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; selectedBudget
; A0/D0=four-byte head,A1/D1=four-byte key,A2=validated policy,A3=live budget.
; D0/status/CCR (zero pass); others preserved. Probe each immutable input as a
; budget cell, requiring INVALID_ARGUMENT and unchanged complete input bytes.
prefix	.block
	movem.l d1-d7/a0-a6, -(sp)
	cmpi.l #4, d0
	bne.w invalid
	cmpi.l #4, d1
	bne.w invalid
	movea.l a0, a4
	movea.l a1, a5
	movea.l a2, a6
	move.l (a4), d4
	move.l (a5), d5
	move.l (a6), d6
	move.l 4(a6), d7
	movea.l a4, a3
	bsr.w prefixProbe
	bne.w done
	movea.l a5, a3
	bsr.w prefixProbe
	bne.w done
	; Select an aligned positive word fully within the trailing ASCII ranges.
	; A9 can begin at an odd address in the packed match program.
	lea 4(a6), a3
	move.l a3, d0
	btst #0, d0
	beq.w policyCell
	subq.l #1, a3
policyCell
	bsr.w prefixProbe
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
done
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; prefix
	.priv
; A3=aliased positive cell; A4/A5/A6 and D4-D7 retain all immutable bytes.
prefixProbe	.block
	movea.l a4, a0
	moveq #4, d0
	movea.l a5, a1
	moveq #4, d1
	movea.l a6, a2
	jsr route.prefix
	cmpi.l #abi.INVALID_ARGUMENT, d0
	bne.w failed
	cmp.l (a4), d4
	bne.w failed
	cmp.l (a5), d5
	bne.w failed
	cmp.l (a6), d6
	bne.w failed
	cmp.l 4(a6), d7
	bne.w failed
	moveq #abi.OK, d0
	bra.w done
failed
	moveq #abi.INVALID_ARGUMENT, d0
done
	tst.l d0
	rts
	.bend  ; prefixProbe
; A1=caller-owned mutable word. Seed a valid positive cell, restore every byte.
mutable	.block
	move.l (a1), -(sp)
	move.l #1000000, (a1)
	move.l a1, -(sp)
	bsr.w probe
	movea.l (sp)+, a1
	move.l (sp)+, (a1)
	tst.l d0
	rts
	.bend  ; mutable
; A1=shared cell,D5=expected status. Require exact rejection AND no cell mutation.
probe	.block
	movea.l a1, a5
	move.l (a5), -(sp)
	movea.l a4, a0
	move.l d6, d0
	cmpi.l #ROUTE, d7
	bne.w select
	jsr route.extract
	bra.w returned
select
	jsr selector.begin
returned
	cmp.l d5, d0
	bne.w failed
	move.l (sp), d0
	cmp.l (a5), d0
	bne.w failed
	moveq #abi.OK, d0
	bra.w done
failed
	moveq #abi.INVALID_ARGUMENT, d0
done
	addq.l #4, sp
	tst.l d0
	rts
	.bend  ; probe
	.endsection
	.endmodule
