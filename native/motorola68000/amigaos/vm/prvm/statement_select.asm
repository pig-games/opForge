; Streaming PRVM overload accumulator. The caller enumerates exposed definitions.
; @opforge-owner: opforge.vm.prvm.statement_select
	.module opforge.vm.prvm.statement_select
	.cpu 68020
	.use opforge.vm.prvm.statement_abi as abi
	.use opforge.vm.prvm.statement_inputs as inputs
	.use opforge.vm.prvm.statement_facets as facets
	.use opforge.vm.prvm.statement_policy as policy
	.use opforge.vm.prvm.statement_match as matcher
	.use opforge.vm.prvm.statement_fallback as fallback
	.use opforge.vm.prvm.statement_invoke_req as request
	.include "../../debug/telemetry_macros.i"
	.pub
State	.struct
Frame	.long ?
Budget	.long ?
ValidationSteps	.long ?
InvocationPolicy	.long ?
Views	.long ?
ViewCount	.long ?
BestBuffer	.long ?
CandidateBuffer	.long ?
CaptureCapacity	.long ?
MatchWorkspace	.long ?
MatchCapacity	.long ?
DerivedPtr	.long ?
DerivedCapacity	.long ?
BestPlan	.long ?
BestTemplate	.long ?
BestCount	.long ?
BestLiteralScore	.long ?
BestAtomScore	.long ?
Tied	.long ?
Matched	.long ?
FallbackCount	.long ?
FallbackUsed	.long ?
Match	.res abi.MATCH_FRAME_BYTES
Fallback	.res abi.FALLBACK_FRAME_BYTES
	.endstruct
STATE_BYTES = State.Fallback+abi.FALLBACK_FRAME_BYTES
WORK_BYTES_PER_INPUT = 2*abi.TOKEN_BYTES+4*abi.CAPTURE_BYTES
	.section code, kind=code
; A0/D0=SelectFrame/bytes,A1=required shared budget cell. D0/status/CCR;
; others preserved. Frame/input spans remain immutable until finish. State and
; workspace are exclusive caller-owned staging. No output is published by begin.
begin	.block
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	movea.l a1, a5
	jsr request.selectBudget
	bne.w done
	move.l a5, d0
	beq.w invalid
	cmpi.l #STATE_BYTES, abi.SelectFrame.StateBytes(a4)
	blo.w invalid
	; Policy and facet validation consume consecutive ticks. Remember
	; their combined cost only after both succeed for this selection.
	move.l (a5), d6
	movea.l abi.SelectFrame.ProgramPtr(a4), a0
	move.l abi.SelectFrame.ProgramBytes(a4), d0
	movea.l a5, a2
	jsr policy.match
	bne.w done
	movea.l a1, a3
	movea.l abi.SelectFrame.TokenPtr(a4), a0
	move.l abi.SelectFrame.TokenCount(a4), d0
	movea.l abi.SelectFrame.ArenaPtr(a4), a1
	move.l abi.SelectFrame.ArenaBytes(a4), d1
	jsr facets.validate
	bne.w done
	move.l abi.SelectFrame.TokenCount(a4), d7
	cmpi.l #$7fffffff/WORK_BYTES_PER_INPUT, d7
	bhi.w overflow
	move.l d7, d0
	mulu.l #WORK_BYTES_PER_INPUT, d0
	cmp.l abi.SelectFrame.WorkspaceCapacity(a4), d0
	bhi.w overflow
	movea.l abi.SelectFrame.StatePtr(a4), a6
	movea.l a6, a0
	move.l #STATE_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	move.l a4, (a6)  ; State.Frame
	move.l a5, State.Budget(a6)
	sub.l (a5), d6
	move.l d6, State.ValidationSteps(a6)
	move.l a3, State.InvocationPolicy(a6)
	move.l abi.SelectFrame.TokenPtr(a4), State.Views(a6)
	move.l d7, State.ViewCount(a6)
	movea.l abi.SelectFrame.WorkspacePtr(a4), a0
	move.l a0, State.DerivedPtr(a6)
	move.l d7, d0
	lsl.l #6, d0
	move.l d0, State.DerivedCapacity(a6)
	adda.l d0, a0
	move.l a0, State.BestBuffer(a6)
	move.l d7, d0
	mulu.l #2*abi.CAPTURE_BYTES, d0
	move.l d0, State.CaptureCapacity(a6)
	adda.l d0, a0
	move.l a0, State.CandidateBuffer(a6)
	adda.l d0, a0
	move.l a0, State.MatchWorkspace(a6)
	move.l a0, d0
	sub.l abi.SelectFrame.WorkspacePtr(a4), d0
	move.l abi.SelectFrame.WorkspaceCapacity(a4), d1
	sub.l d0, d1
	move.l d1, State.MatchCapacity(a6)
	moveq #abi.OK, d0
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
	bra.w done
overflow
	moveq #abi.OUTPUT_OVERFLOW, d0
done
	.TELEMETRY_VM_LEAVE
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; begin
; A0=begun State,A1/D1=one plan/bytes,D2=stable definition handle,
; D3=stable template handle. D0/status/CCR; other registers preserved.
; Only the offered plan's semantics are checked. Every candidate is considered;
; ties remain pending until finish, since a later more-specific match can win.
offer	.block
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	move.l d1, d5
	movea.l a1, a0
	move.l d1, d0
	jsr inputs.span
	bne.w done
	move.l d5, d0
	movea.l a6, a1
	move.l #STATE_BYTES, d1
	jsr inputs.separate
	bne.w done
	movea.l (a6), a4
	move.l d5, d0
	movea.l abi.SelectFrame.OutputPtr(a4), a1
	move.l abi.SelectFrame.OutputCapacity(a4), d1
	jsr inputs.separate
	bne.w done
	move.l d5, d0
	movea.l abi.SelectFrame.FallbackPtr(a4), a1
	move.l abi.SelectFrame.FallbackCapacity(a4), d1
	jsr inputs.separate
	bne.w done
	move.l d5, d0
	movea.l abi.SelectFrame.WorkspacePtr(a4), a1
	move.l abi.SelectFrame.WorkspaceCapacity(a4), d1
	jsr inputs.separate
	bne.w done
	movea.l a5, a1
	move.l d5, d1
	lea State.Match(a6), a3
	move.l abi.SelectFrame.ProgramPtr(a4), (a3)
	move.l abi.SelectFrame.ProgramBytes(a4), abi.MatchFrame.ProgramBytes(a3)
	move.l a1, abi.MatchFrame.PlanPtr(a3)
	move.l d1, abi.MatchFrame.PlanBytes(a3)
	move.l State.Views(a6), abi.MatchFrame.TokenPtr(a3)
	move.l State.ViewCount(a6), abi.MatchFrame.TokenCount(a3)
	move.l abi.SelectFrame.ArenaPtr(a4), abi.MatchFrame.ArenaPtr(a3)
	move.l abi.SelectFrame.ArenaBytes(a4), abi.MatchFrame.ArenaBytes(a3)
	move.l State.CandidateBuffer(a6), abi.MatchFrame.OutputPtr(a3)
	move.l State.CaptureCapacity(a6), abi.MatchFrame.OutputCapacity(a3)
	move.l State.MatchWorkspace(a6), abi.MatchFrame.WorkspacePtr(a3)
	move.l State.MatchCapacity(a6), abi.MatchFrame.WorkspaceCapacity(a3)
	move.l abi.SelectFrame.StepBudget(a4), abi.MatchFrame.StepBudget(a3)
	move.l d2, d6
	move.l d3, d7
	movea.l a3, a0
	moveq #abi.MATCH_FRAME_BYTES, d0
	movea.l State.Budget(a6), a1
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	lea State.ValidationSteps(a6), a2
	move.l a2, d1
	jsr matcher.runSelected
	bne.w done
	tst.l d1
	beq.w done
	move.l d2, d5
	movea.l abi.MatchFrame.PlanPtr(a3), a2
	move.l abi.PlanHeader.LiteralScore(a2), d3
	move.l abi.PlanHeader.AtomScore(a2), d4
	tst.l State.Matched(a6)
	beq.w winner
	cmp.l State.BestLiteralScore(a6), d3
	bhi.w winner
	blo.w success
	cmp.l State.BestAtomScore(a6), d4
	bhi.w winner
	blo.w success
	move.l #1, State.Tied(a6)
	bra.w success
winner
	movea.l State.Budget(a6), a0
	jsr inputs.tick
	bne.w done
	move.l d6, State.BestPlan(a6)
	move.l d7, State.BestTemplate(a6)
	move.l d5, State.BestCount(a6)
	move.l d3, State.BestLiteralScore(a6)
	move.l d4, State.BestAtomScore(a6)
	move.l #1, State.Matched(a6)
	clr.l State.Tied(a6)
	movea.l State.CandidateBuffer(a6), a0
	movea.l State.BestBuffer(a6), a1
	move.l d5, d0
	mulu.l #abi.CAPTURE_BYTES, d0
copy
	tst.l d0
	beq.w success
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bra.w copy
success
	moveq #abi.OK, d0
done
	.TELEMETRY_VM_LEAVE
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; offer
; A0=State after a complete normal no-match. D0/status/CCR; others preserved.
; Convert only now; callers then enumerate the selected definitions once more.
; No output is published. A match, ambiguity or repeated fallback is rejected.
derive	.block
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l State.Matched(a6), d0
	or.l State.Tied(a6), d0
	or.l State.FallbackUsed(a6), d0
	bne.w invalid
	movea.l (a6), a4
	lea State.Fallback(a6), a3
	move.l abi.SelectFrame.ProgramPtr(a4), (a3)
	move.l abi.SelectFrame.ProgramBytes(a4), abi.FallbackFrame.ProgramBytes(a3)
	move.l abi.SelectFrame.TokenPtr(a4), abi.FallbackFrame.TokenPtr(a3)
	move.l abi.SelectFrame.TokenCount(a4), abi.FallbackFrame.TokenCount(a3)
	move.l abi.SelectFrame.ArenaPtr(a4), abi.FallbackFrame.ArenaPtr(a3)
	move.l abi.SelectFrame.ArenaBytes(a4), abi.FallbackFrame.ArenaBytes(a3)
	move.l abi.SelectFrame.FallbackPtr(a4), abi.FallbackFrame.OutputPtr(a3)
	move.l abi.SelectFrame.FallbackCapacity(a4), abi.FallbackFrame.OutputCapacity(a3)
	move.l State.DerivedPtr(a6), abi.FallbackFrame.WorkspacePtr(a3)
	move.l State.DerivedCapacity(a6), abi.FallbackFrame.WorkspaceCapacity(a3)
	move.l abi.SelectFrame.StepBudget(a4), abi.FallbackFrame.StepBudget(a3)
	movea.l a3, a0
	moveq #abi.FALLBACK_FRAME_BYTES, d0
	movea.l State.Budget(a6), a1
	.TELEMETRY_VM_OPCODE runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	move.l State.ValidationSteps(a6), d1
	move.l State.InvocationPolicy(a6), d2
	jsr fallback.stageSelected
	bne.w done
	; Without a split the views are exact copies. Otherwise let the
	; first offer validate the new rows at the usual point in matching.
	cmp.l State.ViewCount(a6), d1
	beq.w derived
	clr.l State.ValidationSteps(a6)
derived
	move.l State.DerivedPtr(a6), State.Views(a6)
	move.l d1, State.ViewCount(a6)
	move.l d1, State.FallbackCount(a6)
	move.l #1, State.FallbackUsed(a6)
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
done
	.TELEMETRY_VM_LEAVE
	tst.l d0
	movem.l (sp)+, d1-d7/a0-a6
	rts
	.bend  ; derive
; A0=State after a complete pass. D0/status/CCR,D1=matched,D2=captures,
; D3=fallback views; others preserved. Publish Selection16 and captures/views
; together only for a unique winner. Error/no-match leaves outputs untouched.
finish	.block
	.TELEMETRY_VM_ENTER runtime_profile.OPFORGE_RUNTIME_VM_PRVM, runtime_profile.OPFORGE_RUNTIME_PROGRAM_PARSER
	movem.l d4-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l (a6), a4
	tst.l State.Tied(a6)
	bne.w ambiguous
	tst.l State.Matched(a6)
	beq.w absent
	move.l State.BestCount(a6), d4
	mulu.l #abi.CAPTURE_BYTES, d4
	move.l d4, d0
	addi.l #abi.SELECTION_BYTES, d0
	cmp.l abi.SelectFrame.OutputCapacity(a4), d0
	bhi.w overflow
	move.l State.FallbackCount(a6), d5
	lsl.l #5, d5
	cmp.l abi.SelectFrame.FallbackCapacity(a4), d5
	bhi.w overflow
	movea.l State.Budget(a6), a0
	jsr inputs.tick
	bne.w failed
	movea.l abi.SelectFrame.OutputPtr(a4), a1
	move.l State.BestPlan(a6), (a1)+
	move.l State.BestTemplate(a6), (a1)+
	move.l State.FallbackUsed(a6), (a1)+
	move.l State.BestCount(a6), (a1)+
	movea.l State.BestBuffer(a6), a0
	move.l d4, d0
copyCaptures
	tst.l d0
	beq.w fallbackOutput
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bra.w copyCaptures
fallbackOutput
	movea.l State.DerivedPtr(a6), a0
	movea.l abi.SelectFrame.FallbackPtr(a4), a1
	move.l d5, d0
copyViews
	tst.l d0
	beq.w matched
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bra.w copyViews
matched
	moveq #1, d1
	move.l State.BestCount(a6), d2
	move.l State.FallbackCount(a6), d3
	moveq #abi.OK, d0
	bra.w done
ambiguous
	moveq #abi.INVALID_TOKEN, d0
	bra.w failed
overflow
	moveq #abi.OUTPUT_OVERFLOW, d0
	bra.w failed
absent
	moveq #abi.OK, d0
failed
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
done
	.TELEMETRY_VM_LEAVE
	tst.l d0
	movem.l (sp)+, d4-d7/a0-a6
	rts
	.bend  ; finish
	.endsection
	.endmodule
