; @opforge-owner: opforge.assembler.source.control
; Recognize only an exact captured-value operand. Ordinary list/count loops
; retain their package grammar and evaluator.
	.priv
; A0=writer record,D0=loop kind,D2=operand offset,A4=frontend.
; D0/status,D1=captured handle or zero. Other registers preserved.
structuredOperand	.block
	movem.l d2-d4/a0-a2, -(sp)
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
	beq.w good
ordinary
	moveq #0, d1
good
	moveq #0, d0
	movem.l (sp)+, d2-d4/a0-a2
	rts
	.bend  ; structuredOperand
