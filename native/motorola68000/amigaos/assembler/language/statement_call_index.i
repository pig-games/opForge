; @opforge-owner: opforge.assembler.language.statement_call
; Cache complete head routes, including misses, for the append-only stores
; in one frontend session. Neither the spelling nor visibility alone selects
; an overload. Every positive hit still checks this call's label and operands.
; A4=query, A5=prepare frame, A6=locals. D0=status, others preserved.
routeHead	.block
	movem.l d1-d7/a0-a3, -(sp)
	move.l State.HeadBytes(a4), d7
	beq.w scan
	cmpi.l #HEAD_LIMIT, d7
	bhi.w scan
	move.l State.RemainingBudget(a4), d6
	bsr.w probeHead
	beq.w missing
	sub.l Slot.Cost(a3), d6
	bcs.w scan
	move.l d6, State.RemainingBudget(a4)
	move.l Slot.PrefixBytes(a3), State.Route+abi.Route.PrefixBytes(a4)
	beq.w hit
	move.l Slot.ImportOrder(a3), State.ImportOrder(a4)
	move.l Slot.ListIndex(a3), State.ListIndex(a4)
	; prepare cleared the high bytes of the widened fields.
	move.w Slot.Matches(a3), State.Matches+2(a4)
	move.b Slot.CaptureLabel(a3), State.CaptureLabel+3(a4)
	move.b Slot.DataList(a3), State.DataList+3(a4)
hit
	move.l a3, State.RouteSlot(a4)
	moveq #abi.OK, d0
	bra.w done
missing
	tst.w d5
	bpl.w learn
	; All slots occupied. A3 points at this set's replacement counter.
	move.w (a3), d0
	addq.w #1, (a3)
	andi.w #ROUTE_WAYS-1, d0
	mulu.w #SLOT_BYTES, d0
	suba.w #SET_NEXT, a3
	adda.w d0, a3
learn
	movem.l d6-d7/a2-a3, -(sp)
	bsr.w scanDefinitions
	movem.l (sp)+, d6-d7/a2-a3
	tst.l d0
	bne.w done
	clr.w Slot.OfferCount(a3)
	move.l State.Route+abi.Route.PrefixBytes(a4), Slot.PrefixBytes(a3)
	move.l State.ImportOrder(a4), Slot.ImportOrder(a3)
	move.l State.ListIndex(a4), Slot.ListIndex(a3)
	move.w State.Matches+2(a4), Slot.Matches(a3)
	move.b State.CaptureLabel+3(a4), Slot.CaptureLabel(a3)
	move.b State.DataList+3(a4), Slot.DataList(a3)
	sub.l State.RemainingBudget(a4), d6
	move.l d6, Slot.Cost(a3)
	move.l State.ClosedCount(a4), d1
	move.w d1, Slot.Definitions(a3)
	move.w layout.IMPORT_STATE+imports.COUNT(a2), Slot.Imports(a3)
	move.w layout.MODULE_STATE+modules.State.Active(a2), Slot.Module(a3)
	move.w layout.State.TemplateOwner(a2), Slot.Owner(a3)
	move.w layout.State.Base(a2), Slot.Base(a3)
	movea.l State.Policy(a4), a0
	lea Slot.Policy(a3), a1
	moveq #abi.INVOCATION_POLICY_BYTES-1, d1
savePolicy
	move.b (a0)+, (a1)+
	dbra d1, savePolicy
	move.w d7, Slot.Length(a3)
	movea.l State.Head(a4), a0
	lea Slot.Head(a3), a1
save
	move.b (a0)+, (a1)+
	subq.l #1, d7
	bne.w save
	bra.w hit
scan
	bsr.w scanDefinitions
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; routeHead

; A4=query, A5=prepare frame, D7=bounded head length. D0/CCR=hit.
; A2=scope, A3=matched or first free slot (D5.W negative if full).
; Clobbers D1-D2/D5/A0-A1. Probing alone never learns or evicts a route.
probeHead	.block
	movea.l State.Head(a4), a0
	move.l d7, d0
	move.l d7, d1
hash
	rol.l #5, d0
	moveq #0, d2
	move.b (a0)+, d2
	eor.l d2, d0
	subq.l #1, d1
	bne.w hash
	; Mix high bytes too, so different prefixes with a common suffix compete less.
	move.l d0, d1
	swap d1
	eor.l d1, d0
	move.l d0, d1
	lsr.l #8, d1
	eor.l d1, d0
	andi.l #ROUTE_SETS-1, d0
	mulu.w #SET_BYTES, d0
	movea.l PrepareFrame.Index(a5), a3
	adda.l d0, a3

	; During this session the closed definition and import stores only
	; append. Module and private-template visibility may change at any line.
	movea.l State.CallerScope(a4), a2
	.TELEMETRY_COMPACT runtime_profile.compactLookup, #1
	moveq #ROUTE_WAYS-1, d5
probe
	; Entries are never removed, so the first empty slot ends the search.
	tst.w Slot.Length(a3)
	beq.w learn
	cmp.w Slot.Length(a3), d7
	bne.w more
	move.l State.ClosedCount(a4), d0
	cmp.w Slot.Definitions(a3), d0
	bne.w more
	move.w layout.IMPORT_STATE+imports.COUNT(a2), d0
	cmp.w Slot.Imports(a3), d0
	bne.w more
	move.w layout.MODULE_STATE+modules.State.Active(a2), d0
	cmp.w Slot.Module(a3), d0
	bne.w more
	move.w layout.State.TemplateOwner(a2), d0
	cmp.w Slot.Owner(a3), d0
	bne.w more
	move.w layout.State.Base(a2), d0
	cmp.w Slot.Base(a3), d0
	bne.w more
	movea.l State.Policy(a4), a0
	lea Slot.Policy(a3), a1
	moveq #abi.INVOCATION_POLICY_BYTES-1, d0
policy
	cmpm.b (a0)+, (a1)+
	bne.w more
	dbra d0, policy
	movea.l State.Head(a4), a0
	lea Slot.Head(a3), a1
	move.l d7, d0
compare
	cmpm.b (a0)+, (a1)+
	bne.w more
	subq.l #1, d0
	bne.w compare
	moveq #1, d0
	rts
more
	adda.w #SLOT_BYTES, a3
	dbra d5, probe
learn
	moveq #0, d0
	rts
	.bend  ; probeHead
