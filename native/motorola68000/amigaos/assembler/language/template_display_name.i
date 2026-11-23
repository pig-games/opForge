; Prospective declaration spelling follows numeric body records. Scope lowering
; still decides whether an expanded token actually declares anything.

; A0=session,D1=body plan handle. D0/CCR=status. Other registers preserved.
bodyDisplayName	.block
	movem.l d1-d2/a0-a2, -(sp)
	movea.l a0, a2
	movea.l State.Plans(a2), a0
	jsr plans.displayView
	bne.w done
	tst.l d1
	beq.w done
	movea.l a2, a0
	move.l d2, State.DisplayNameToken(a0)
	bsr.w copyDisplayName
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	rts
	.bend  ; bodyDisplayName

; A0=session,A1=selected spelling,D1=bounded length. Preserves registers.
; Generated call preparation may grow the plan arena before publishing.
copyDisplayName	.block
	movem.l d1/a1-a2, -(sp)
	lea State.DisplayStorage(a0), a2
	move.l a2, State.DisplayName(a0)
	move.l d1, State.DisplayNameBytes(a0)
	bsr.w copyNameBytes
	movem.l (sp)+, d1/a1-a2
	rts
	.bend  ; copyDisplayName

; A6=session. Snapshot a labeled invocation before lookup can grow its owners.
rememberCallName	.block
	movem.l d1/a1-a2, -(sp)
	tst.l State.DisplayNameToken(a6)
	bne.w done
	move.l State.DisplayNameBytes(a6), d1
	move.l d1, State.CallNameBytes(a6)
	movea.l State.DisplayName(a6), a1
	lea State.CallNameStorage(a6), a2
	bsr.w copyNameBytes
done
	movem.l (sp)+, d1/a1-a2
	rts
	.bend  ; rememberCallName

; A6=session,A4=invocation. Bytes remain valid until this frame is drained.
frameCallName	.block
	movem.l d1/a1-a2, -(sp)
	move.l State.CallNameBytes(a6), d1
	move.l d1, CALL_NAME_BYTES(a4)
	lea State.CallNameStorage(a6), a1
	lea CALL_NAME_TEXT(a4), a2
	bsr.w copyNameBytes
	movem.l (sp)+, d1/a1-a2
	rts
	.bend  ; frameCallName

; A1=source,A2=destination,D1=bounded length.
copyNameBytes	.block
	subq.w #1, d1
	bmi.w done
copy
	move.b (a1)+, (a2)+
	dbra d1, copy
done
	rts
	.bend  ; copyNameBytes

; EmitRecord owns the numeric argument and the existing per-argument text.
; Only a single name replacing the first output token is a name candidate.
; A0=packed argument,D4=packed bytes,D7=zero-based formal. Other registers kept.
substitutedDisplayName	.block
	cmpi.w #source.NAME_TOKEN_BYTES, d4
	bne.w done
	cmpi.b #1, (a0)
	bhi.w done
	tst.b 3(a0)
	bne.w done
	movem.l d0-d2/a0-a2, -(sp)
	lea -256+source.RECORD_HEADER_BYTES(a1), a2
	cmpa.l a2, a5
	bne.w restore
	move.w d7, d0
	add.w d0, d0
	moveq #0, d2
	lea TEXT_END0(a6), a2
	tst.w d0
	beq.w ends
	move.w -2(a2, d0.w), d2
ends
	moveq #0, d1
	move.w 0(a2, d0.w), d1
	sub.l d2, d1
	bls.w restore
	lea TEXT(a6), a1
	adda.l d2, a1
	movea.l EmitLocal.Session+24(sp), a0
	clr.l State.DisplayNameToken(a0)
	bsr.w copyDisplayName
restore
	movem.l (sp)+, d0-d2/a0-a2
done
	rts
	.bend  ; substitutedDisplayName
