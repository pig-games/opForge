; @opforge-owner: opforge.assembler.source.control
; Recognize only an exact captured-value operand. Ordinary list/count loops
; retain their package grammar and evaluator.
	.priv
; A0=writer record,D0=loop kind,D2=operand offset,A4=frontend.
; D0/status,D1=captured handle or zero. Other registers preserved.
structuredOperand	.block
	movem.l d2-d4/a0-a2, -(sp)
	clr.l State.PendingChoices(a5)
	moveq #0, d1
	cmpi.l #abi.PRVM_LOOP_MATCHED, d0
	beq.w forHeader
	cmpi.l #abi.PRVM_LOOP_BFOR, d0
	bne.w ordinary
forHeader
	tst.l State.PendingVariable(a5)
	bmi.w ordinary
	moveq #0, d3
	move.b source.RecordHeader.Length(a0), d3
	addq.l #1, d3
	sub.l d2, d3
	cmpi.l #1+source.NAME_TOKEN_BYTES, d3
	bne.w ordinary
	adda.l d2, a0
	cmpi.b #abi.PRVM_TOKEN_KIND_DOT, (a0)+
	bne.w ordinary
	cmpi.b #source.TOKEN_NAME_MAX, (a0)
	bhi.w ordinary
	tst.b source.NameToken.Qualifier(a0)
	bne.w ordinary
	moveq #0, d0
	move.w source.NameToken.Id(a0), d0
	movea.l a4, a0
	jsr frontend.structuredReference
	bne.w ordinary
	move.l d2, State.PendingChoices(a5)
	bra.w good
ordinary
	moveq #0, d1
good
	moveq #0, d0
	movem.l (sp)+, d2-d4/a0-a2
	rts
	.bend  ; structuredOperand

; A4=frontend,A5=State. Only exact structured loops are materialized beneath
; retained scalar conditions. Other loop grammars remain runtime-owned.
; D0/CCR=0 eligible,1 ordinary. Other registers preserved.
retainedStructuredLoop	.block
	movem.l d1-d3/a0-a1, -(sp)
	movea.l State.Record(a5), a0
	bsr.w classifyLoop
	cmpi.l #abi.PRVM_LOOP_ENDFOR, d0
	beq.w closing
	move.l d1, State.PendingVariable(a5)
	bsr.w structuredOperand
	tst.l d1
	beq.w ordinary
	moveq #0, d0
	bra.w done
closing
	moveq #0, d0
	move.w State.Depth(a5), d0
	beq.w ordinary
	subq.w #1, d0
	mulu.w #SLOT_BYTES, d0
	movea.l State.Slots+memory.Block.Pointer(a5), a0
	tst.l Slot.Structured(a0, d0.l)
	beq.w ordinary
	moveq #0, d0
	bra.w done
ordinary
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; retainedStructuredLoop

; A3=slot,A4=frontend,A5=State. Snapshot the selected list once before any
; iteration can mutate its original local. D0/CCR=status; others preserved.
snapshotStructuredLoop	.block
	movem.l d1-d2/a0-a1, -(sp)
	bsr.w beginBatch
	movea.l a4, a0
	jsr frontend.structuredNewSlot
	bne.w done
	move.l d1, Slot.Snapshot(a3)
	bsr.w structuredDestination
	movea.l a4, a0
	move.l d1, d0
	move.l Slot.Structured(a3), d1
	jsr frontend.structuredSet
	bne.w done
	bsr.w appendScalar
	bne.w done
	bsr.w structuredDestination
	movea.l a4, a0
	move.l Slot.Snapshot(a3), d0
	jsr frontend.structuredCheckList
	bne.w done
	bsr.w appendScalar
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; snapshotStructuredLoop

; A3=slot. Find the next list candidate and materialize it under its immutable
; snapshot comparison. D0/CCR=status,D1=count or zero when candidates end.
selectStructuredCandidate	.block
	movem.l d2-d4/a0-a2, -(sp)
next
	move.l Slot.Choices(a3), d0
	beq.w exhausted
	movea.l a4, a0
	jsr frontend.nextStructuredChoice
	bne.w done
	move.l d2, Slot.Choices(a3)
	move.l d1, Slot.Structured(a3)
	movea.l frontend.Frame.QueryBody(a4), a2
	moveq #frontend.BODY_COUNT, d0
	jsr (a2)
	tst.l d0
	bne.w next  ; the runtime type check diagnoses a selected node candidate
	tst.l d1
	beq.w next
	cmpi.l #MAX_ITERATIONS, d1
	bhi.w bad
	move.l d1, d4
	bsr.w beginBatch
	bsr.w structuredDestination
	movea.l a4, a0
	moveq #frontend.STRUCTURED_EQUAL, d0
	move.l Slot.Snapshot(a3), d1
	move.l Slot.Structured(a3), d2
	jsr frontend.structuredBranch
	bne.w done
	bsr.w appendScalar
	bne.w done
	jsr frontend.enterStructuredLayout
	bne.w done
	move.w #1, Slot.Envelope(a3)
	move.l d4, d1
	moveq #0, d0
	bra.w done
exhausted
	clr.l Slot.Structured(a3)
	moveq #0, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d4/a0-a2
	tst.l d0
	rts
	.bend  ; selectStructuredCandidate

; A3=slot,A4=frontend,A5=State. Close one candidate after its final iteration.
; D0/CCR=status; other registers preserved.
closeStructuredCandidate	.block
	movem.l d1-d2/a0, -(sp)
	tst.w Slot.Envelope(a3)
	beq.w good
	movea.l a4, a0
	jsr frontend.leaveStructuredLayout
	bne.w done
	clr.w Slot.Envelope(a3)
	bsr.w beginBatch
	bsr.w structuredDestination
	movea.l a4, a0
	moveq #frontend.STRUCTURED_END, d0
	jsr frontend.structuredBranch
	bne.w done
	bsr.w appendScalar
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; closeStructuredCandidate

; A3=slot,A4=frontend,A5=State. Generated selection records retain the authored
; loop opener as their diagnostic source. A0 scratch; other registers preserved.
structuredDestination	.block
	bsr.w scalarDestination
	movea.l frontend.Frame.Output(a4), a0
	move.w Slot.Header+source.RecordHeader.Line(a3), source.RecordHeader.Line(a0)
	rts
	.bend  ; structuredDestination
