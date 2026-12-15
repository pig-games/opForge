; @opforge-owner: opforge.assembler.language.statement_call
; One bounded negative index per frontend session. Retain only successful
; route misses, with their exact scan cost. Positive routes still traverse
; every overload and the normal validation, import and selection machinery.
; A4=query, A5=prepare frame, A6=locals. D0=status, others preserved.
routeHead	.block
	movem.l d1-d7/a0-a3, -(sp)
	move.l State.HeadBytes(a4), d7
	beq.w scan
	cmpi.l #HEAD_LIMIT, d7
	bhi.w scan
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
	move.l d0, d1
	lsr.l #8, d1
	eor.l d1, d0
	andi.l #ROUTE_SLOTS-1, d0
	mulu.w #MISS_BYTES, d0
	movea.l PrepareFrame.Index(a5), a3
	adda.l d0, a3

	; During this session the closed definition and import stores only
	; append. Module and private-template visibility may change at any line.
	movea.l State.CallerScope(a4), a2
	move.l State.RemainingBudget(a4), d6
	cmp.w Miss.Length(a3), d7
	bne.w learn
	move.l State.ClosedCount(a4), d0
	cmp.w Miss.Definitions(a3), d0
	bne.w learn
	move.w layout.IMPORT_STATE+imports.COUNT(a2), d0
	cmp.w Miss.Imports(a3), d0
	bne.w learn
	move.w layout.MODULE_STATE+modules.State.Active(a2), d0
	cmp.w Miss.Module(a3), d0
	bne.w learn
	move.w layout.State.TemplateOwner(a2), d0
	cmp.w Miss.Owner(a3), d0
	bne.w learn
	move.w layout.State.Base(a2), d0
	cmp.w Miss.Base(a3), d0
	bne.w learn
	movea.l State.Policy(a4), a0
	lea Miss.Policy(a3), a1
	moveq #abi.INVOCATION_POLICY_BYTES-1, d0
policy
	cmpm.b (a0)+, (a1)+
	bne.w learn
	dbra d0, policy
	movea.l State.Head(a4), a0
	lea Miss.Head(a3), a1
	move.l d7, d0
compare
	cmpm.b (a0)+, (a1)+
	bne.w learn
	subq.l #1, d0
	bne.w compare
	sub.l Miss.Cost(a3), d6
	bcs.w scan
	move.l d6, State.RemainingBudget(a4)
	moveq #abi.OK, d0
	bra.w done
learn
	movem.l d6-d7/a2-a3, -(sp)
	bsr.w scanDefinitions
	movem.l (sp)+, d6-d7/a2-a3
	tst.l d0
	bne.w done
	tst.l State.Route+abi.Route.PrefixBytes(a4)
	bne.w done
	sub.l State.RemainingBudget(a4), d6
	move.l d6, Miss.Cost(a3)
	move.l State.ClosedCount(a4), d1
	move.w d1, Miss.Definitions(a3)
	move.w layout.IMPORT_STATE+imports.COUNT(a2), Miss.Imports(a3)
	move.w layout.MODULE_STATE+modules.State.Active(a2), Miss.Module(a3)
	move.w layout.State.TemplateOwner(a2), Miss.Owner(a3)
	move.w layout.State.Base(a2), Miss.Base(a3)
	movea.l State.Policy(a4), a0
	lea Miss.Policy(a3), a1
	moveq #abi.INVOCATION_POLICY_BYTES-1, d1
savePolicy
	move.b (a0)+, (a1)+
	dbra d1, savePolicy
	move.w d7, Miss.Length(a3)
	movea.l State.Head(a4), a0
	lea Miss.Head(a3), a1
save
	move.b (a0)+, (a1)+
	subq.l #1, d7
	bne.w save
	bra.w done
scan
	bsr.w scanDefinitions
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; routeHead
