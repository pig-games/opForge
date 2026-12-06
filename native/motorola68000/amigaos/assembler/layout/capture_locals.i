; @opforge-owner: opforge.assembler.layout.assembly
; Private capture cells retain handle, optional count and optional node text.
; String descriptors share the current sweep's value arena with ordinary values.
	.priv
; A0=packed record,D0=bytes,A1=stream end,A2=context.
; D0/CCR=status,D1=consumed stream bytes; other registers preserved.
applyCaptureLocal	.block
	movem.l d2-d7/a0-a4, -(sp)
	move.l d0, -(sp)
	cmpi.l #source.CAPTURE_TEXT_PREFIX_BYTES, d0
	blo.w bad
	cmpi.l #source.MAX_LINE, d0
	bhi.w bad
	move.l d0, d2
	movea.l a0, a4
	moveq #0, d0
	move.w source.CaptureLocal.Slot(a4), d0
	bsr.w captureCellTriple
	bne.w bad
	move.l d0, d4
	move.l d0, d5
	lsl.l #3, d5
	moveq #0, d3
	move.b source.CaptureLocal.Action(a4), d3
	cmpi.l #source.CAPTURE_SET_TEXT, d3
	beq.w setText
	cmpi.l #source.CAPTURE_LOCAL_BYTES, d2
	bne.w bad
	movea.l pkg.Context.Defined(a2), a0
	cmpi.l #source.CAPTURE_REQUIRE_LIST, d3
	beq.w requireList
	cmpi.l #source.CAPTURE_REQUIRE_TEXT, d3
	beq.w requireText
	movea.l pkg.Context.Values(a2), a1
	move.l source.CaptureLocal.Value(a4), d6
	move.l source.CaptureLocal.Length(a4), d7
	cmpi.l #source.CAPTURE_SET, d3
	beq.w store
	cmpi.l #source.CAPTURE_COPY, d3
	bne.w bad
	move.l d6, d0
	bsr.w captureCellTriple
	bne.w bad
	move.l d6, d2  ; source slot survives publication of handle/count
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
	cmpi.l #source.CAPTURE_COPY, d3
	beq.w copyText
	bsr.w clearCaptureText
	bra.w done
copyText
	move.l d2, d0
	bsr.w copyCaptureText
	bra.w done
setText
	bsr.w captureTextChunks
	move.l d1, (sp)
	bra.w done
requireList
	tst.b 1(a0, d4.l)
	bne.w good
	cmpi.w #1, pkg.Context.Pass(a2)
	beq.w good  ; sizing can reach a provisional branch
	bra.w bad
requireText
	tst.b source.CAPTURE_TEXT_CELL(a0, d4.l)
	beq.w provisionalText
	movea.l pkg.Context.Owner(a2), a0
	cmpa.w #0, a0
	beq.w bad
	move.l d4, d1
	addq.l #source.CAPTURE_TEXT_CELL, d1
	jsr values.getKind
	bne.w bad
	cmpi.l #values.STRING, d2
	beq.w good
	bra.w bad
provisionalText
	cmpi.w #1, pkg.Context.Pass(a2)
	bne.w bad
	; A provisional arm can reach this read before its selector settles.
	moveq #0, d0
	suba.l a1, a1
	bsr.w storeCaptureText
	bra.w done
bad
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	move.l (sp)+, d1
	movem.l (sp)+, d2-d7/a0-a4
	tst.l d0
	rts
	.bend  ; applyCaptureLocal

; A4=first text record,A1=bounded stream end,D2=first record bytes,
; D4=base slot,A2=context. Validate and gather a complete canonical sequence.
; D0/CCR=status,D1=consumed bytes. Publish one immutable value after all chunks
; validate. A bounded heap buffer is released on every exit.
captureTextChunks	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #memory.Block.Used+4, sp
	movea.l sp, a5
	clr.l memory.Block.Pointer(a5)
	clr.l memory.Block.Capacity(a5)
	clr.l memory.Block.Used(a5)
	movea.l a1, a6
	movea.l a4, a3
	move.l source.CaptureLocal.Value(a4), d6
	cmpi.l #source.MAX_SOURCE_LINE_BYTES, d6
	bhi.w bad
	moveq #0, d5
	cmpi.l #source.CAPTURE_TEXT_CHUNK_BYTES, d6
	bls.w begin
	movea.l a5, a0
	move.l d6, d0
	jsr memory.reserveExact
	bne.w bad
begin
	moveq #0, d7
chunk
	move.l a6, d0
	sub.l a3, d0
	bcs.w bad
	cmpi.l #source.CAPTURE_TEXT_PREFIX_BYTES, d0
	blo.w bad
	moveq #0, d2
	move.b source.RecordHeader.Length(a3), d2
	addq.l #1, d2
	cmp.l d0, d2
	bhi.w bad
	cmpi.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(a3)
	bne.w bad
	cmpi.b #source.LAYOUT_CAPTURE_LOCAL, source.CaptureLocal.Opcode(a3)
	bne.w bad
	cmp.w source.CaptureLocal.Slot(a3), d4
	bne.w bad
	move.w source.RecordHeader.Line(a4), d0
	cmp.w source.RecordHeader.Line(a3), d0
	bne.w bad
	tst.l d7
	beq.w first
	cmpi.b #source.CAPTURE_TEXT_CONTINUE, source.CaptureLocal.Action(a3)
	bne.w bad
	cmp.l source.CaptureLocal.Value(a3), d7
	bne.w bad
	bra.w width
first
	cmpi.b #source.CAPTURE_SET_TEXT, source.CaptureLocal.Action(a3)
	bne.w bad
width
	move.l d6, d3
	sub.l d7, d3
	bcs.w bad
	cmpi.l #source.CAPTURE_TEXT_CHUNK_BYTES, d3
	bls.w measured
	move.l #source.CAPTURE_TEXT_CHUNK_BYTES, d3
measured
	move.l d3, d0
	addi.l #source.CAPTURE_TEXT_PREFIX_BYTES, d0
	cmp.l d2, d0
	bne.w bad
	cmpi.l #source.CAPTURE_TEXT_CHUNK_BYTES, d6
	bls.w single
	lea source.CAPTURE_TEXT_PREFIX_BYTES(a3), a0
	movea.l memory.Block.Pointer(a5), a1
	adda.l d7, a1
	add.l d3, d7
copy
	tst.l d3
	beq.w copied
	move.b (a0)+, (a1)+
	subq.l #1, d3
	bra.w copy
copied
	adda.l d2, a3
	cmp.l d6, d7
	blo.w chunk
	move.l a3, d5
	sub.l a4, d5
	movea.l memory.Block.Pointer(a5), a1
	move.l d6, d0
	bsr.w storeCaptureText
	bra.w release
single
	move.l d2, d5
	lea source.CAPTURE_TEXT_PREFIX_BYTES(a3), a1
	move.l d6, d0
	bsr.w storeCaptureText
	bra.w release
bad
	moveq #1, d0
release
	move.l d0, d7
	movea.l a5, a0
	jsr memory.release
	move.l d5, d1
	move.l d7, d0
	adda.w #memory.Block.Used+4, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; captureTextChunks

; D0=capture slot,A2=context. Validate all three adjacent cells; preserve D0.
captureCellTriple	.block
	movea.l pkg.Context.Package(a2), a3
	moveq #0, d1
	move.w pkg.Header.NameCount(a3), d1
	cmp.l d1, d0
	blo.w bad
	move.l d0, d1
	addq.l #source.CAPTURE_TEXT_CELL, d1
	bcs.w bad
	cmp.l pkg.Context.Count(a2), d1
	bhs.w bad
	moveq #0, d1
	rts
bad
	moveq #1, d1
	rts
	.bend  ; captureCellTriple

; D4=base slot,A2=context. Clear text when a new handle is installed.
; D0/CCR=status; other registers preserved.
clearCaptureText	.block
	movem.l d1-d2/a0-a1, -(sp)
	move.l d4, d1
	addq.l #source.CAPTURE_TEXT_CELL, d1
	movea.l pkg.Context.Owner(a2), a0
	cmpa.w #0, a0
	beq.w clear
	moveq #values.SCALAR, d2
	jsr values.setKind
	bne.w done
clear
	movea.l pkg.Context.Defined(a2), a0
	clr.b 0(a0, d1.l)
	movea.l pkg.Context.SectionIds(a2), a0
	clr.b 0(a0, d1.l)
	lsl.l #3, d1
	movea.l pkg.Context.Values(a2), a1
	clr.l exprvm.Value.Low(a1, d1.l)
	clr.l exprvm.Value.High(a1, d1.l)
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; clearCaptureText

; D0=source base,D4=destination base,A2=context. Copy the immutable text
; descriptor with the handle, including an alias that refers to the same slot.
; D0/CCR=status; other registers preserved.
copyCaptureText	.block
	movem.l d1-d3/a0-a1, -(sp)
	move.l d0, d1
	addq.l #source.CAPTURE_TEXT_CELL, d1
	movea.l pkg.Context.Defined(a2), a0
	tst.b 0(a0, d1.l)
	beq.w clear
	movea.l pkg.Context.Owner(a2), a0
	cmpa.w #0, a0
	beq.w bad
	jsr values.getKind
	bne.w done
	cmpi.l #values.STRING, d2
	bne.w bad
	lsl.l #3, d1
	movea.l pkg.Context.Values(a2), a0
	tst.l exprvm.Value.High(a0, d1.l)
	bne.w bad
	move.l exprvm.Value.Low(a0, d1.l), d3
	bsr.w setCaptureTextCell
	bra.w done
clear
	bsr.w clearCaptureText
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; copyCaptureText

; A1/D0=decoded bytes/length,D4=base slot,A2=context.
; D0/CCR=status; other registers preserved. Empty sizing values are valid.
storeCaptureText	.block
	movem.l d1/d3/a0, -(sp)
	movea.l pkg.Context.Owner(a2), a0
	cmpa.w #0, a0
	beq.w bad
	jsr values.storeString
	bne.w done
	move.l d1, d3
	bsr.w setCaptureTextCell
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/d3/a0
	tst.l d0
	rts
	.bend  ; storeCaptureText

; D3=string descriptor,D4=base slot,A2=context. Publish its typed cell.
; D0/CCR=status; other registers preserved.
setCaptureTextCell	.block
	movem.l d1-d2/a0, -(sp)
	move.l d4, d1
	addq.l #source.CAPTURE_TEXT_CELL, d1
	movea.l pkg.Context.Owner(a2), a0
	moveq #values.STRING, d2
	jsr values.setKind
	bne.w done
	movea.l pkg.Context.Defined(a2), a0
	move.b #mutable.DEFINED+(1<<expr.COMPOUND_BIT)+(1<<CAPTURE_TEXT_BIT), 0(a0, d1.l)
	movea.l pkg.Context.SectionIds(a2), a0
	clr.b 0(a0, d1.l)
	lsl.l #3, d1
	movea.l pkg.Context.Values(a2), a0
	move.l d3, exprvm.Value.Low(a0, d1.l)
	clr.l exprvm.Value.High(a0, d1.l)
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; setCaptureTextCell
