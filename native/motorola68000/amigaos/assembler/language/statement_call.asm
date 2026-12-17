; Query caller-visible statement exposures without materializing a namespace.
; @opforge-owner: opforge.assembler.language.statement_call
	.module opforge.assembler.language.statement_call
	.cpu 68020
	.use opforge.assembler.language.statements as store
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.symbols.scope_layout as layout
	.use opforge.assembler.modules.bindings as modules
	.use opforge.assembler.symbols.imports as imports
	.use opforge.assembler.symbols.binding_records as records
	.use opforge.vm.prvm.statement_abi as abi
	.use opforge.vm.prvm.statement_inputs as inputs
	.use opforge.vm.prvm.statement_route as route
	.use opforge.vm.prvm.statement_policy as policy
	.use opforge.vm.prvm.statement_select as selector
	.include "../../debug/telemetry_macros.i"
	.pub
; imports.exposurePublish bounds each complete key to records.NAME_BYTES-1.
KEY_BYTES = records.NAME_BYTES
State	.struct
Definitions	.long ?
CallerScope	.long ?
Program	.long ?
ProgramBytes	.long ?
RemainingBudget	.long ?
Policy	.long ?
Head	.long ?
HeadBytes	.long ?
Key	.long ?
KeyCapacity	.long ?
ClosedCount	.long ?
ImportOrder	.long ?
RouteSlot	.long ?  ; borrowed only between prepare and select
Route	.res abi.ROUTE_BYTES
Found	.long ?
Prepared	.long ?
Name	.long ?  ; stable selected source identity, independent of borrowed rows
Matches	.long ?  ; distinct definitions for the longest exposed keyword
LastHandle	.long ?
CaptureLabel	.long ?
DataList	.long ?
ListIndex	.long ?  ; number of scalar and comma views preceding the list
	.endstruct
STATE_BYTES = State.ListIndex+4
	.priv
HEAD_LIMIT = 12
ROUTE_SETS = 32
ROUTE_WAYS = 4
; Bounded selection replay. Retain the winning exposure order, never operands
; or a chosen overload. Larger groups continue to use both full scans.
OFFER_LIMIT = 3
OfferRow	.struct
Cost	.long ?  ; traversal steps since the preceding selector call
Handle	.word ?  ; one-based closed definition
	.endstruct
OFFER_BYTES = OfferRow.Handle+2
Slot	.struct
Length	.word ?
Definitions	.word ?
Imports	.word ?
Module	.word ?
Owner	.word ?
Base	.word ?
Policy	.res abi.INVOCATION_POLICY_BYTES
Cost	.long ?
Head	.res HEAD_LIMIT
; Store only immutable routing results. Label/head positions are per call.
ImportOrder	.long ?
ListIndex	.long ?
PrefixBytes	.long ?
Matches	.word ?  ; bounded by the closed definition count
CaptureLabel	.byte ?
DataList	.byte ?
TailCost	.long ?
OfferCount	.word ?  ; zero until the entire selection walk succeeded
Offers	.res OFFER_LIMIT*OFFER_BYTES
	.endstruct
SLOT_BYTES = Slot.Offers+OFFER_LIMIT*OFFER_BYTES
; Each set has one round-robin replacement counter after its slots.
SET_NEXT = ROUTE_WAYS*SLOT_BYTES
SET_BYTES = SET_NEXT+2
	.pub
INDEX_BYTES = ROUTE_SETS*SET_BYTES
PrepareFrame	.struct
State	.long ?
Definitions	.long ?
CallerScope	.long ?
Program	.long ?
ProgramBytes	.long ?
HeadViews	.long ?
HeadCount	.long ?
HeadArena	.long ?
HeadArenaBytes	.long ?
StepBudget	.long ?
Key	.long ?
KeyCapacity	.long ?
Head	.long ?
HeadCapacity	.long ?
Index	.long ?  ; live session-owned INDEX_BYTES, cleared on begin
	.endstruct
PREPARE_FRAME_BYTES = PrepareFrame.Index+4
SelectFrame	.struct
State	.long ?
Views	.long ?
Count	.long ?
Arena	.long ?
ArenaBytes	.long ?
Output	.long ?
OutputCapacity	.long ?
Fallback	.long ?
FallbackCapacity	.long ?
Workspace	.long ?
WorkspaceCapacity	.long ?
	.endstruct
SELECT_FRAME_BYTES = SelectFrame.WorkspaceCapacity+4
	.priv
PHASE_ROUTE = 0
PHASE_IMPORTS = 1
PHASE_LOCALS = 2
Local	.struct
Handle	.long ?
Phase	.long ?
PriorBudget	.long ?
Offers	.long ?
Entry	.long ?
Plan	.long ?
PlanBytes	.long ?
Keyword	.long ?
KeywordBytes	.long ?
Cursor	.res imports.EXPOSURE_CURSOR_BYTES
Exposure	.res imports.TEMPLATE_EXPOSURE_FRAME_BYTES
Exposed	.res imports.EXPOSURE_ROW_BYTES
Input	.res abi.INVOCATION_INPUT_BYTES
Select	.res abi.SELECT_FRAME_BYTES
Selector	.res selector.STATE_BYTES
	.endstruct
LOCAL_BYTES = Local.Selector+selector.STATE_BYTES
	.pub
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=internal PrepareFrame with session, scope, program, budget and index,
; A1/D0=plain lexical head/length. D1 bounds the cost of the skipped views.
; D0/CCR=1 only for a proved cached miss. Other registers preserved. As for
; prepare, the caller owns the query and releases borrowed fields with finish.
knownMiss	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l a0, a5
	move.l d0, d7
	beq.w unknown
	cmpi.l #HEAD_LIMIT, d7
	bhi.w unknown
	movea.l PrepareFrame.State(a5), a4
	move.l a1, State.Head(a4)
	move.l PrepareFrame.CallerScope(a5), State.CallerScope(a4)
	move.l PrepareFrame.StepBudget(a5), d2
	sub.l d1, d2
	bcs.w unknown
	sub.l d7, d2
	bcs.w unknown
	move.l d2, State.RemainingBudget(a4)
	movea.l PrepareFrame.Program(a5), a0
	move.l PrepareFrame.ProgramBytes(a5), d0
	lea State.RemainingBudget(a4), a2
	jsr policy.match
	bne.w unknown
	move.l a1, State.Policy(a4)
	movea.l PrepareFrame.Definitions(a5), a0
	jsr store.count
	move.l d0, State.ClosedCount(a4)
	bsr.w probeHead
	beq.w unknown
	tst.l Slot.PrefixBytes(a3)
	bne.w unknown
	move.l State.RemainingBudget(a4), d0
	cmp.l Slot.Cost(a3), d0
	blo.w unknown
	moveq #1, d0
	bra.w done
unknown
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	rts
	.bend  ; knownMiss

; A0=State. Clear only borrowed query state; execution owns all scratch.
; D0/CCR=zero; others preserved. Name/Route are numeric result handles only.
begin	.block
	bsr.w finish
	rts
	.bend  ; begin
finish	.block
	movem.l d1/a0, -(sp)
	moveq #STATE_BYTES/4-1, d1
clear
	clr.l (a0)+
	dbra d1, clear
	moveq #abi.OK, d0
	movem.l (sp)+, d1/a0
	rts
	.bend  ; finish
; A0/D0=PrepareFrame/bytes. D0/status/CCR,D1=found; others preserved.
; Definitions/imports remain frozen through select. Scratch key and retained
; head borrow the execution arena, disjoint from source facets and owner stores.
prepare	.block
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_SELECTION
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #LOCAL_BYTES, sp
	movea.l a0, a5
	movea.l sp, a6
	suba.l a4, a4
	moveq #PREPARE_FRAME_BYTES, d1
	bsr.w frame
	bne.w failed
	movea.l (a5), a4
	movea.l a4, a0
	bsr.w finish
	move.l PrepareFrame.Definitions(a5), (a4)
	move.l PrepareFrame.CallerScope(a5), State.CallerScope(a4)
	move.l PrepareFrame.Program(a5), State.Program(a4)
	move.l PrepareFrame.ProgramBytes(a5), State.ProgramBytes(a4)
	move.l PrepareFrame.StepBudget(a5), State.RemainingBudget(a4)
	move.l PrepareFrame.Key(a5), State.Key(a4)
	move.l PrepareFrame.KeyCapacity(a5), State.KeyCapacity(a4)
	move.l PrepareFrame.Head(a5), State.Head(a4)
	bsr.w prepareCheck
	bne.w failed
	lea Local.Input(a6), a0
	move.l State.Program(a4), (a0)
	move.l State.ProgramBytes(a4), abi.InvocationInput.ProgramBytes(a0)
	move.l PrepareFrame.HeadViews(a5), abi.InvocationInput.TokenPtr(a0)
	move.l PrepareFrame.HeadCount(a5), abi.InvocationInput.TokenCount(a0)
	move.l PrepareFrame.HeadArena(a5), abi.InvocationInput.ArenaPtr(a0)
	move.l PrepareFrame.HeadArenaBytes(a5), abi.InvocationInput.ArenaBytes(a0)
	move.l State.RemainingBudget(a4), abi.InvocationInput.StepBudget(a0)
	lea State.RemainingBudget(a4), a1
	moveq #abi.INVOCATION_INPUT_BYTES, d0
	jsr route.extract
	bne.w failed
	tst.l d1
	beq.w prepared
	move.l a2, State.Policy(a4)
	move.l d2, State.Route+abi.Route.LabelToken(a4)
	move.l d3, State.Route+abi.Route.HeadToken(a4)
	lsl.l #5, d3
	movea.l PrepareFrame.HeadViews(a5), a0
	adda.l d3, a0
	move.l abi.TokenView.LiteralBytes(a0), d2
	cmp.l PrepareFrame.HeadCapacity(a5), d2
	bhi.w overflow
	cmp.l State.RemainingBudget(a4), d2
	bhi.w exhausted
	sub.l d2, State.RemainingBudget(a4)
	move.l d2, State.HeadBytes(a4)
	movea.l a0, a1
	movea.l PrepareFrame.HeadArena(a5), a0
	adda.l abi.TokenView.LiteralOffset(a1), a0
	movea.l State.Head(a4), a1
copy
	tst.l d2
	beq.w scan
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bra.w copy
scan
	movea.l State.Definitions(a4), a0
	jsr store.count
	move.l d0, State.ClosedCount(a4)
	clr.l Local.Phase(a6)
	bsr.w routeHead
	bne.w failed
	tst.l State.Route+abi.Route.PrefixBytes(a4)
	beq.w prepared
	move.l #1, State.Found(a4)
prepared
	move.l #1, State.Prepared(a4)
	move.l State.Found(a4), d1
	moveq #abi.OK, d0
	bra.w done
overflow
	moveq #abi.OUTPUT_OVERFLOW, d0
	bra.w failed
exhausted
	moveq #abi.BUDGET_EXCEEDED, d0
failed
	moveq #0, d1
done
	tst.l d1
	bne.w retained
	move.l a4, d2
	beq.w retained
	move.l d0, -(sp)
	movea.l a4, a0
	bsr.w finish
	move.l (sp)+, d0
retained
	.TELEMETRY_SERVICE_LEAVE
	adda.w #LOCAL_BYTES, sp
	tst.l d0
	movem.l (sp)+, d2-d7/a0-a6
	rts
	.bend  ; prepare
; A0/D0=SelectFrame/bytes. D0/status/CCR,D1=matched,D2=captures,D3=fallback
; views; others preserved. Normal ambiguity/errors never derive fallback views.
; Borrowed plans/owner spans expire here; only numeric Route/Name remain live.
select	.block
	.TELEMETRY_SERVICE_ENTER runtime_profile.OPFORGE_RUNTIME_SERVICE_SELECTION
	movem.l d4-d7/a0-a6, -(sp)
	suba.w #LOCAL_BYTES, sp
	movea.l a0, a5
	movea.l sp, a6
	moveq #SELECT_FRAME_BYTES, d1
	bsr.w frame
	bne.w rejected
	movea.l (a5), a4
	tst.l State.Prepared(a4)
	beq.w invalid
	tst.l State.Found(a4)
	beq.w absent
	bsr.w selectRequest
	lea Local.Select(a6), a0
	moveq #abi.SELECT_FRAME_BYTES, d0
	lea State.RemainingBudget(a4), a1
	jsr selector.begin
	bne.w failed
	bsr.w selectedPass
	bne.w failed
	lea Local.Selector(a6), a0
	jsr selector.finish
	bne.w failed
	tst.l d1
	bne.w chosen
	tst.l State.DataList(a4)
	bne.w invalid
	jsr selector.derive
	bne.w failed
	bsr.w selectedPass
	bne.w failed
	lea Local.Selector(a6), a0
	jsr selector.finish
	bne.w failed
	tst.l d1
	beq.w absent
chosen
	movem.l d1-d3, -(sp)
	move.l Local.Selector+selector.State.BestPlan(a6), d1
	addq.l #1, d1
	move.l d1, State.LastHandle(a4)  ; exact selected row survives borrow expiry
	movea.l State.Definitions(a4), a0
	jsr store.view
	bne.w chosenFailed
	moveq #0, d0
	move.w store.Row.Name(a1), d0
	move.l d0, State.Name(a4)
	moveq #abi.OK, d0
chosenFailed
	movem.l (sp)+, d1-d3
	tst.l d0
	bne.w failed
	bra.w expire
invalid
	moveq #abi.INVALID_ARGUMENT, d0
	bra.w failed
absent
	moveq #abi.OK, d0
failed
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
expire
	; Numeric route and selected source name survive; borrowed pointers do not.
	movem.l d0/a0, -(sp)
	movea.l a4, a0
	moveq #State.Route/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	clr.l State.Prepared(a4)
	clr.l State.Found(a4)
	movem.l (sp)+, d0/a0
	bra.w done
rejected
	moveq #0, d1
	moveq #0, d2
	moveq #0, d3
done
	.TELEMETRY_SERVICE_LEAVE
	adda.w #LOCAL_BYTES, sp
	tst.l d0
	movem.l (sp)+, d4-d7/a0-a6
	rts
	.bend  ; select
	.priv
	.include "statement_call_index.i"
	.include "statement_call_scope.i"
	.include "statement_call_check.i"
	.endsection
	.endmodule
