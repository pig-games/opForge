; @opforge-owner: opforge.assembler.prepare.frontend
; A generated group borrows the active invocation's substitution machinery.
; Heap snapshots keep the in-flight call's arguments and lexical views alive.
	.priv
GeneratedCapture	.struct
Frame	.res FRAME_BYTES
Tokens	.res MACRO_PLANS-LINE_NUMBER
Plans	.res SCOPE_STATE-MACRO_FRAME
Source	.res SCRATCH_BYTES-RAW_SOURCE
FirstBound	.word ?
FirstExplicit	.word ?
BindingMode	.word ?
	.endstruct
GENERATED_CAPTURE_BYTES = GeneratedCapture.BindingMode+2
	.pub
; A0=frontend,A1=zero-initialized memory.Block. Snapshot borrowed preparation
; views while leaving arenas and scope identities with their current owners.
; D0/CCR=status; other registers preserved. End releases the snapshot.
beginGeneratedCapture	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	movea.l Frame.Scratch(a5), a6
	movea.l a4, a0
	move.l #GENERATED_CAPTURE_BYTES, d0
	jsr memory.reserveExact
	bne.w done
	move.l #GENERATED_CAPTURE_BYTES, memory.Block.Used(a4)
	movea.l memory.Block.Pointer(a4), a3
	movea.l a5, a0
	lea GeneratedCapture.Frame(a3), a1
	move.l #FRAME_BYTES, d0
	bsr.w copyCaptureBytes
	lea LINE_NUMBER(a6), a0
	lea GeneratedCapture.Tokens(a3), a1
	move.l #MACRO_PLANS-LINE_NUMBER, d0
	bsr.w copyCaptureBytes
	lea MACRO_FRAME(a6), a0
	lea GeneratedCapture.Plans(a3), a1
	move.l #SCOPE_STATE-MACRO_FRAME, d0
	bsr.w copyCaptureBytes
	movea.l a6, a0
	adda.l #RAW_SOURCE, a0
	lea GeneratedCapture.Source(a3), a1
	move.l #SCRATCH_BYTES-RAW_SOURCE, d0
	bsr.w copyCaptureBytes
	move.w SCOPE_STATE+layout.State.FirstBound(a6), GeneratedCapture.FirstBound(a3)
	move.w SCOPE_STATE+layout.State.FirstExplicit(a6), GeneratedCapture.FirstExplicit(a3)
	move.w SCOPE_STATE+layout.State.PreviewBinding(a6), GeneratedCapture.BindingMode(a3)
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; beginGeneratedCapture

; A0=frontend,A1=snapshot Block. Restore borrowed views and release the block.
; Preserve all registers and incoming CCR, including a failed capture's status.
endGeneratedCapture	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	movea.l memory.Block.Pointer(a4), a3
	cmpa.w #0, a3
	beq.w release
	cmpi.l #GENERATED_CAPTURE_BYTES, memory.Block.Used(a4)
	bne.w release
	movea.l Frame.Scratch(a5), a6
	lea GeneratedCapture.Frame(a3), a0
	movea.l a5, a1
	move.l #FRAME_BYTES, d0
	bsr.w copyCaptureBytes
	lea GeneratedCapture.Tokens(a3), a0
	lea LINE_NUMBER(a6), a1
	move.l #MACRO_PLANS-LINE_NUMBER, d0
	bsr.w copyCaptureBytes
	lea GeneratedCapture.Plans(a3), a0
	lea MACRO_FRAME(a6), a1
	move.l #SCOPE_STATE-MACRO_FRAME, d0
	bsr.w copyCaptureBytes
	lea GeneratedCapture.Source(a3), a0
	movea.l a6, a1
	adda.l #RAW_SOURCE, a1
	move.l #SCRATCH_BYTES-RAW_SOURCE, d0
	bsr.w copyCaptureBytes
	move.w GeneratedCapture.FirstBound(a3), SCOPE_STATE+layout.State.FirstBound(a6)
	move.w GeneratedCapture.FirstExplicit(a3), SCOPE_STATE+layout.State.FirstExplicit(a6)
	move.w GeneratedCapture.BindingMode(a3), SCOPE_STATE+layout.State.PreviewBinding(a6)
release
	movea.l a4, a0
	jsr memory.release
	clr.l memory.Block.Used(a4)
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; endGeneratedCapture

; A0=frontend,A1=capture.Frame with Arena set,A2=disjoint MAX_LINE preview,
; D1=parent body offset. D0/CCR=status,D1=next offset; other registers preserved.
; Capture only the substituted logical row, leaving its semantics deferred.
captureGeneratedRow	.block
	movem.l d2-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	movea.l a2, a3
	movea.l Frame.Scratch(a5), a6
	move.w #1, SCOPE_STATE+layout.State.PreviewBinding(a6)
	movea.l a6, a0
	adda.l #TEMPLATE_STATE, a0
	movea.l a3, a1
	lea SCOPE_STATE(a6), a2
	jsr templates.previewForCapture
	bne.w bad
	move.l d1, d7
	move.l d3, LINE_NUMBER(a6)
	move.l d4, Frame.Origin(a5)
	tst.l d2
	bne.w lexical
	cmpi.b #writer.RECORD_HEADER_BYTES-1, writer.RecordHeader.Length(a3)
	bne.w bad
	lea GeneratedCaptureEmpty, a0
	move.l a0, Frame.Source(a5)
	clr.l Frame.SourceBytes(a5)
	bra.w capture
lexical
	movea.l a6, a0
	adda.l #RAW_SOURCE, a0
	move.l (a0), Frame.Source(a5)
	move.l RAW_BYTES-RAW_SOURCE(a0), Frame.SourceBytes(a5)
capture
	move.l #CAPTURE_BODY, Frame.CaptureMode(a5)
	movea.l a5, a0
	movea.l a4, a1
	bsr.w captureLine
	bne.w bad
	move.l d7, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; captureGeneratedRow
	.priv
GeneratedCaptureEmpty	.byte 0
	.align 2
