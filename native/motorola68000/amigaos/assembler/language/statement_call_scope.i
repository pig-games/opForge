; Source-owned exposure scans. A4=State,A5=caller frame,A6=Local.
; Imports choose exposure/precedence; shared PRVM compares and selects signatures.
selectedPass	.block
	move.l #PHASE_IMPORTS, Local.Phase(a6)
	bsr.w scanDefinitions
	bne.w done
	cmpi.l #imports.PRIVATE_ORDER, State.ImportOrder(a4)
	bne.w locals
	moveq #abi.OK, d0
	bra.w done
locals
	move.l #PHASE_LOCALS, Local.Phase(a6)
	bsr.w scanDefinitions
done
	rts
	.bend  ; selectedPass
; Scan every closed descriptor before matching begins. Store/allocator ownership
; proves disjoint live owner pools; validate even unselected plan spans here.
scanDefinitions	.block
	.TELEMETRY_COMPACT runtime_profile.compactTableRows, State.ClosedCount(a4)
	move.l #1, Local.Handle(a6)
row
	move.l Local.Handle(a6), d1
	cmp.l State.ClosedCount(a4), d1
	bhi.w valid
	bsr.w tick
	bne.w done
	movea.l State.Definitions(a4), a0
	jsr store.view
	bne.w done
	move.l a1, Local.Entry(a6)
	move.l a2, Local.Plan(a6)
	move.l d2, Local.PlanBytes(a6)
	move.l a3, Local.Keyword(a6)
	move.l d3, Local.KeywordBytes(a6)
	tst.l Local.Phase(a6)
	bne.w cursor
	movea.l a2, a0
	move.l d2, d0
	bsr.w descriptor
	bne.w done
cursor
	lea Local.Cursor(a6), a0
	moveq #imports.EXPOSURE_CURSOR_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
expose
	bsr.w tick
	bne.w done
	bsr.w exposureRequest
	lea Local.Exposure(a6), a0
	jsr scopes.templateExposure
	tst.l d0
	bne.w done
	tst.l d1
	beq.w advance
	.TELEMETRY_CANDIDATE runtime_profile.OPFORGE_RUNTIME_CANDIDATE_SELECTION
	move.l Local.Exposed+imports.ExposureRow.ImportOrder(a6), d7
	tst.l Local.Phase(a6)
	beq.w routeKey
	cmpi.l #PHASE_LOCALS, Local.Phase(a6)
	beq.w localKey
	tst.l d7
	beq.w expose
	cmp.l State.ImportOrder(a4), d7
	bne.w expose
	bra.w selectedKey
localKey
	tst.l d7
	bne.w advance
selectedKey
	move.l Local.Exposed+imports.ExposureRow.KeyBytes(a6), d1
	cmp.l State.Route+abi.Route.PrefixBytes(a4), d1
	bne.w unmatched
	bsr.w matchKey
	bne.w done
	tst.l d1
	beq.w unmatched
	lea Local.Selector(a6), a0
	movea.l Local.Plan(a6), a1
	move.l Local.PlanBytes(a6), d1
	move.l Local.Handle(a6), d2
	subq.l #1, d2
	movea.l Local.Entry(a6), a2
	moveq #0, d3
	move.w store.Row.Template(a2), d3
	jsr selector.offer
	bne.w done
	bra.w advance  ; one offer per definition, regardless of spelling duplicates
unmatched
	cmpi.l #PHASE_LOCALS, Local.Phase(a6)
	beq.w advance
	bra.w expose
routeKey
	bsr.w matchKey
	bne.w done
	tst.l d1
	beq.w expose
	move.l Local.Exposed+imports.ExposureRow.KeyBytes(a6), d0
	cmp.l State.Route+abi.Route.PrefixBytes(a4), d0
	blo.w expose
	beq.w order
	move.l d0, State.Route+abi.Route.PrefixBytes(a4)
	clr.l State.ImportOrder(a4)
	clr.l State.Matches(a4)
	clr.l State.LastHandle(a4)
	clr.l State.CaptureLabel(a4)
	clr.l State.DataList(a4)
order
	move.l Local.Handle(a6), d0
	cmp.l State.LastHandle(a4), d0
	beq.w precedence
	move.l d0, State.LastHandle(a4)
	addq.l #1, State.Matches(a4)
	movea.l Local.Entry(a6), a0
	moveq #0, d0
	move.b store.Row.CaptureLabel(a0), d0
	or.l d0, State.CaptureLabel(a4)
	move.b store.Row.DataList(a0), d0
	beq.w precedence
	move.l d0, State.DataList(a4)
	moveq #0, d0
	move.w store.Row.CaptureCount(a0), d0
	subq.l #1, d0
	add.l d0, d0
	; The label consumes one view without a comma before the first operand.
	sub.l State.CaptureLabel(a4), d0
	move.l d0, State.ListIndex(a4)
precedence
	cmp.l State.ImportOrder(a4), d7
	bls.w expose
	move.l d7, State.ImportOrder(a4)
	bra.w expose
advance
	addq.l #1, Local.Handle(a6)
	bra.w row
valid
	moveq #abi.OK, d0
done
	tst.l d0
	rts
	.bend  ; scanDefinitions
; One complete key overwrites reusable caller scratch; no exposure pointer escapes.
exposureRequest	.block
	lea Local.Exposure(a6), a0
	move.l State.CallerScope(a4), (a0)
	movea.l Local.Entry(a6), a1
	moveq #0, d0
	move.w store.Row.Name(a1), d0
	move.l d0, Local.Exposure+imports.TemplateExposureFrame.DefinitionId(a6)
	move.l Local.Keyword(a6), imports.TemplateExposureFrame.OriginalKey(a0)
	move.l Local.KeywordBytes(a6), imports.TemplateExposureFrame.OriginalKeyBytes(a0)
	lea Local.Cursor(a6), a1
	move.l a1, imports.TemplateExposureFrame.Cursor(a0)
	move.l State.Key(a4), imports.TemplateExposureFrame.KeyArena(a0)
	move.l State.KeyCapacity(a4), imports.TemplateExposureFrame.KeyCapacity(a0)
	clr.l imports.TemplateExposureFrame.KeyUsed(a0)
	lea Local.Exposed(a6), a1
	move.l a1, imports.TemplateExposureFrame.RowOutput(a0)
	move.l #imports.EXPOSURE_ROW_BYTES, imports.TemplateExposureFrame.RowCapacity(a0)
	movea.l Local.Entry(a6), a1
	moveq #0, d0
	move.w store.Row.Visibility(a1), d0
	move.l d0, imports.TemplateExposureFrame.Visibility(a0)
	rts
	.bend  ; exposureRequest
matchKey	.block
	movea.l State.Head(a4), a0
	move.l State.HeadBytes(a4), d0
	movea.l State.Key(a4), a1
	move.l Local.Exposed+imports.ExposureRow.KeyBytes(a6), d1
	movea.l State.Policy(a4), a2
	lea State.RemainingBudget(a4), a3
	jsr route.prefix
	rts
	.bend  ; matchKey
; Charge traversal and each exposure request in the same cell as PRVM matching.
tick	.block
	move.l a0, -(sp)
	lea State.RemainingBudget(a4), a0
	jsr inputs.tick
	movea.l (sp)+, a0
	rts
	.bend  ; tick
