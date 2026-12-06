; @opforge-owner: opforge.assembler.layout.assembly
; Private capture cells retain handle and optional count. Neither allocates
; output, and unset or node-valued handles have no numeric count.
	.priv
; A0=packed record,D0=bytes,A2=context. D0/CCR=status; others preserved.
applyCaptureLocal	.block
	movem.l d1-d7/a0-a4, -(sp)
	cmpi.l #source.CAPTURE_LOCAL_BYTES, d0
	bne.w bad
	movea.l a0, a4
	moveq #0, d0
	move.w source.CaptureLocal.Slot(a4), d0
	bsr.w captureCellPair
	bne.w bad
	move.l d0, d4
	move.l d0, d5
	lsl.l #3, d5
	moveq #0, d3
	move.b source.CaptureLocal.Action(a4), d3
	movea.l pkg.Context.Defined(a2), a0
	cmpi.l #source.CAPTURE_REQUIRE_LIST, d3
	beq.w requireList
	movea.l pkg.Context.Values(a2), a1
	move.l source.CaptureLocal.Value(a4), d6
	move.l source.CaptureLocal.Length(a4), d7
	cmpi.l #source.CAPTURE_SET, d3
	beq.w store
	cmpi.l #source.CAPTURE_COPY, d3
	bne.w bad
	move.l d6, d0
	bsr.w captureCellPair
	bne.w bad
	move.l d0, d1
	lsl.l #3, d1
	move.l exprvm.Value.Low(a1, d1.l), d6
	moveq #source.CAPTURE_LENGTH_UNAVAILABLE, d7
	tst.b 1(a0, d0.l)
	beq.w store
	move.l exprvm.Value.Low+8(a1, d1.l), d7
store
	move.l d6, exprvm.Value.Low(a1, d5.l)
	clr.l exprvm.Value.High(a1, d5.l)
	move.l d7, exprvm.Value.Low+8(a1, d5.l)
	clr.l exprvm.Value.High+8(a1, d5.l)
	move.b #mutable.DEFINED, 0(a0, d4.l)
	clr.b 1(a0, d4.l)
	tst.l d7
	bmi.w section
	move.b #mutable.DEFINED, 1(a0, d4.l)
section
	movea.l pkg.Context.SectionIds(a2), a0
	clr.b 0(a0, d4.l)
	clr.b 1(a0, d4.l)
	bra.w good
requireList
	tst.b 1(a0, d4.l)
	bne.w good
	cmpi.w #1, pkg.Context.Pass(a2)
	beq.w good  ; sizing can reach a provisional branch
bad
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; applyCaptureLocal

; D0=capture slot,A2=context. Validate both adjacent cells; preserve D0.
captureCellPair	.block
	movea.l pkg.Context.Package(a2), a3
	moveq #0, d1
	move.w pkg.Header.NameCount(a3), d1
	cmp.l d1, d0
	blo.w bad
	move.l d0, d1
	addq.l #1, d1
	bcs.w bad
	cmp.l pkg.Context.Count(a2), d1
	bhs.w bad
	moveq #0, d1
	rts
bad
	moveq #1, d1
	rts
	.bend  ; captureCellPair
