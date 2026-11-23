; Internal source-owner packets; shared PRVM validates semantic input/output ABI.
; A0/D0=frame/bytes,D1=required bytes. Validate State before clearing it.
frame	.block
	movem.l d1-d2/a0-a1, -(sp)
	cmp.l d1, d0
	blo.w invalid
	move.l a0, d2
	andi.l #3, d2
	bne.w invalid
	move.l d1, d0
	jsr inputs.span
	bne.w done
	movea.l (a0), a1
	move.l a1, d2
	andi.l #3, d2
	bne.w invalid
	exg a0, a1
	moveq #STATE_BYTES, d0
	jsr inputs.span
	bne.w done
	moveq #STATE_BYTES, d0
	jsr inputs.separate
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
done
	tst.l d0
	movem.l (sp)+, d1-d2/a0-a1
	rts
	.bend  ; frame
; The source owner allocates distinct live scratch/definition pools. Check the
; explicit borrowed scratch extents before exposure/head copying; no pool list.
prepareCheck	.block
	cmpi.l #KEY_BYTES, State.KeyCapacity(a4)
	blo.w invalid
	movea.l State.Key(a4), a0
	move.l State.KeyCapacity(a4), d0
	jsr inputs.span
	bne.w done
	movea.l State.Head(a4), a0
	move.l PrepareFrame.HeadCapacity(a5), d0
	jsr inputs.span
	bne.w done
	movea.l State.Key(a4), a1
	move.l State.KeyCapacity(a4), d1
	jsr inputs.separate
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
done
	rts
	.bend  ; prepareCheck
; A0/D0=one owner-borrowed closed descriptor/bytes. Check even unselected spans;
; allocator/store ownership proves separation, matcher validates selected plans.
descriptor	.block
	move.l d1, -(sp)
	move.l a0, d1
	btst #0, d1
	bne.w invalid
	jsr inputs.span
	bra.w done
invalid
	moveq #abi.INVALID_ARGUMENT, d0
done
	tst.l d0
	movem.l (sp)+, d1
	rts
	.bend  ; descriptor
; Borrow the current call's outputs; PRVM validates all pairwise disjointness.
selectRequest	.block
	lea Local.Select(a6), a0
	move.l State.Program(a4), (a0)
	move.l State.ProgramBytes(a4), abi.SelectFrame.ProgramBytes(a0)
	move.l SelectFrame.Views(a5), abi.SelectFrame.TokenPtr(a0)
	move.l SelectFrame.Count(a5), abi.SelectFrame.TokenCount(a0)
	move.l SelectFrame.Arena(a5), abi.SelectFrame.ArenaPtr(a0)
	move.l SelectFrame.ArenaBytes(a5), abi.SelectFrame.ArenaBytes(a0)
	move.l SelectFrame.Output(a5), abi.SelectFrame.OutputPtr(a0)
	move.l SelectFrame.OutputCapacity(a5), abi.SelectFrame.OutputCapacity(a0)
	move.l SelectFrame.Fallback(a5), abi.SelectFrame.FallbackPtr(a0)
	move.l SelectFrame.FallbackCapacity(a5), abi.SelectFrame.FallbackCapacity(a0)
	move.l SelectFrame.Workspace(a5), abi.SelectFrame.WorkspacePtr(a0)
	move.l SelectFrame.WorkspaceCapacity(a5), abi.SelectFrame.WorkspaceCapacity(a0)
	lea Local.Selector(a6), a1
	move.l a1, abi.SelectFrame.StatePtr(a0)
	move.l #selector.STATE_BYTES, abi.SelectFrame.StateBytes(a0)
	move.l State.RemainingBudget(a4), abi.SelectFrame.StepBudget(a0)
	rts
	.bend  ; selectRequest
