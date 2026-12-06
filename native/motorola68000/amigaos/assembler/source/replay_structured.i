; Owned structured macro bodies. Physical capture scanning never executes rows.
; The replay owner retains token records and the original lexical caller context.
	.priv
Body	.struct
Start	.long ?
End	.long ?
File	.long ?
Scope	.res scopes.CAPTURE_SCOPE_BYTES
	.endstruct
BODY_BYTES = (Body.Scope+scopes.CAPTURE_SCOPE_BYTES+3)&$fffffffc
BodyCapture	.struct
Body	.res BODY_BYTES
Source	.long ?
SourceBytes	.long ?
Kind	.long ?
After	.long ?
Frame	.res capture.FRAME_BYTES
Text	.res source.MAX_LINE
	.endstruct
BODY_CAPTURE_BYTES = BodyCapture.Text+source.MAX_LINE
BodySuspension	.struct
Physical	.res SUSPENSION_BYTES
BodyReplay	.word ?
Padding	.word ?
Body	.res BODY_BYTES
Scope	.res scopes.CAPTURE_SCOPE_BYTES
Record	.res memory.Block.Used+4
File	.long ?
	.endstruct
BODY_SUSPENSION_BYTES = BodySuspension.File+4

; A0=Front,A1=exact argument,D1=0 empty/1 inline/2 grouped. D0=status,
; D1=owned nonzero body handle. Other registers preserved. A failed grouped
; capture leaves Cursor.Next and published descriptor extent unchanged.
captureBody	.block
	movem.l d2-d7/a0-a6, -(sp)
	suba.w #BODY_CAPTURE_BYTES, sp
	movea.l sp, a3
	movea.l a3, a2
	moveq #BODY_BYTES/4-1, d0
clearDescriptor
	clr.l (a2)+
	dbra d0, clearDescriptor
	movea.l a0, a5
	movea.l a1, a4
	move.l d1, d4
	move.l d1, BodyCapture.Kind(a3)
	clr.l BodyCapture.After(a3)
	movea.l frontend.Frame.SourceContext(a5), a6
	cmpa.w #0, a6
	beq.w missing
	move.l State.BodyRecords+memory.Block.Used(a6), d5
	move.l d5, Body.Start(a3)
	move.l State.File(a6), Body.File(a3)
	jsr frontend.scopeState
	movea.l a1, a0
	lea Body.Scope(a3), a1
	jsr scopes.captureScope
	bne.w bad
	tst.l d4
	beq.w publish
	cmpi.l #1, d4
	beq.w inline
	cmpi.l #2, d4
	bne.w bad
	movea.l a5, a0
	jsr frontend.expansionDepth
	cmp.w frontend.Frame.ExpansionFloor(a5), d0
	bhi.w bad
	jsr frontend.physicalCapture
	cmpa.w #0, a1
	beq.w bad
	move.l State.Cursor+Cursor.Next(a6), d6
	moveq #1, d4
scan
	cmp.l State.Cursor+Cursor.End(a6), d6
	bhs.w bad
	move.l d6, d1
	bsr.w peekCapturedBody
	bne.w bad
	move.l d1, d7
	move.l a1, -(sp)
	movea.l State.Front(a6), a0
	jsr frontend.scopeState
	movea.l (sp)+, a0
	jsr scopes.statementRole
	cmpi.l #scopes.KEY_ENDBLOCK, d0
	beq.w close
	cmpi.l #scopes.KEY_BLOCK, d0
	beq.w open
	movea.l State.Front(a6), a0
	lea State.Peek(a6), a1
	jsr frontend.groupedCall
	tst.l d0
	beq.w copy
open
	addq.l #1, d4
	bra.w copy
close
	subq.l #1, d4
	beq.w scanned
copy
	move.l d6, d1
	bsr.w copyBodyCapture
	bne.w bad
	move.l d7, d6
	bra.w scan
scanned
	move.l d7, BodyCapture.After(a3)  ; publish cursor only after descriptor
	bra.w publish
inline
	move.l frontend.Frame.Source(a5), BodyCapture.Source(a3)
	move.l frontend.Frame.SourceBytes(a5), BodyCapture.SourceBytes(a3)
	move.l named.Argument.TextBytes(a4), d2
	cmpi.l #source.MAX_LINE-1, d2
	bhi.w bad
	lea BodyCapture.Text(a3), a1
	move.l a1, frontend.Frame.Source(a5)
	move.b #32, (a1)+
	movea.l named.Argument.Text(a4), a0
	move.l d2, d0
inlineText
	tst.l d0
	beq.w inlineReady
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bra.w inlineText
inlineReady
	addq.l #1, d2
	move.l d2, frontend.Frame.SourceBytes(a5)
	lea BodyCapture.Frame(a3), a1
	movea.l a1, a0
	moveq #capture.FRAME_BYTES/4-1, d0
clearFrame
	clr.l (a0)+
	dbra d0, clearFrame
	lea State.BodyRecords(a6), a0
	move.l a0, capture.Frame.Arena(a1)
	movea.l a5, a0
	jsr frontend.captureLine
	move.l BodyCapture.Source(a3), frontend.Frame.Source(a5)
	move.l BodyCapture.SourceBytes(a3), frontend.Frame.SourceBytes(a5)
	tst.l d0
	bne.w bad
publish
	move.l State.BodyRecords+memory.Block.Used(a6), Body.End(a3)
	lea State.Bodies(a6), a0
	move.l memory.Block.Used(a0), d6
	move.l d6, d0
	addi.l #BODY_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d6, a1
	movea.l a3, a2
	moveq #BODY_BYTES/4-1, d0
descriptor
	move.l (a2)+, (a1)+
	dbra d0, descriptor
	addi.l #BODY_BYTES, memory.Block.Used(a0)
	cmpi.l #2, BodyCapture.Kind(a3)
	bne.w ready
	move.l BodyCapture.After(a3), State.Cursor+Cursor.Next(a6)
ready
	move.l d6, d1
	addq.l #1, d1
	moveq #0, d0
	bra.w done
bad
	move.l d5, State.BodyRecords+memory.Block.Used(a6)
missing
	moveq #0, d1
	moveq #1, d0
done
	adda.w #BODY_CAPTURE_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; captureBody

; A6=replay,D1=physical or owned-record offset. D0/status,A1=preview,D1=next.
; Other registers preserved. Physical leases close before the preview returns.
peekCapturedBody	.block
	movem.l d2-d7/a0/a2-a5, -(sp)
	move.l d1, d6
	tst.w State.BodyReplay(a6)
	bne.w owned
	bsr.w locate
	bne.w bad
	bsr.w acquire
	bne.w bad
	movea.l a0, a4
	move.l d1, d5
	jsr capture.resolve
	bne.w pinnedBad
	move.l capture.Record.Bytes(a1), d7
	add.l d6, d7
	bcs.w pinnedBad
	cmp.l State.Cursor+Cursor.End(a6), d7
	bhi.w pinnedBad
	movea.l State.Front(a6), a0
	movea.l a4, a1
	move.l d5, d1
	lea State.Peek(a6), a2
	jsr frontend.previewCapture
	move.l d6, d1
	bsr.w releaseView
	tst.l d0
	bne.w bad
	bra.w good
owned
	lea State.BodyRecords(a6), a0
	addq.l #1, d1
	jsr capture.resolve
	bne.w bad
	move.l capture.Record.Bytes(a1), d7
	add.l d6, d7
	bcs.w bad
	cmp.l State.Cursor+Cursor.End(a6), d7
	bhi.w bad
	lea State.BodyRecords(a6), a1
	movea.l State.Front(a6), a0
	move.l d6, d1
	addq.l #1, d1
	lea State.Peek(a6), a2
	jsr frontend.previewCapture
	bne.w bad
good
	move.l d7, d1
	moveq #0, d0
	bra.w done
pinnedBad
	move.l d6, d1
	bsr.w releaseView
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0/a2-a5
	tst.l d0
	rts
	.bend  ; peekCapturedBody

; A6=replay,D1=source offset. Copy one complete unbound capture into owned
; body storage. D0/CCR=status; other registers preserved. Same-arena copies
; rebuild the source pointer after growth and copy disjoint record extents.
copyBodyCapture	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l d1, d6
	tst.w State.BodyReplay(a6)
	bne.w owned
	bsr.w locate
	bne.w bad
	bsr.w acquire
	bne.w bad
	jsr capture.resolve
	bne.w pinnedBad
	bra.w copying
owned
	lea State.BodyRecords(a6), a0
	addq.l #1, d1
	jsr capture.resolve
	bne.w bad
copying
	movea.l a1, a4
	move.l capture.Record.Bytes(a4), d7
	lea State.BodyRecords(a6), a0
	move.l memory.Block.Used(a0), d5
	move.l d5, d0
	add.l d7, d0
	bcs.w copyBad
	move.l d0, d4
	jsr memory.reserve
	bne.w copyBad
	tst.w State.BodyReplay(a6)
	beq.w external
	movea.l memory.Block.Pointer(a0), a4
	adda.l d6, a4
external
	movea.l memory.Block.Pointer(a0), a1
	adda.l d5, a1
copy
	move.b (a4)+, (a1)+
	subq.l #1, d7
	bne.w copy
	move.l d4, memory.Block.Used(a0)
	moveq #0, d0
	bra.w release
copyBad
	moveq #1, d0
release
	tst.w State.BodyReplay(a6)
	bne.w done
	move.l d6, d1
	bsr.w releaseView
	bra.w done
pinnedBad
	move.l d6, d1
	bsr.w releaseView
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; copyBodyCapture

; A6=replay,D1=owned body handle. Execute in its captured caller scope and
; resume the suspended expansion afterward. D0/CCR=status; others preserved.
spliceBody	.block
	movem.l d1-d7/a0-a5, -(sp)
	suba.w #BODY_SUSPENSION_BYTES, sp
	movea.l sp, a5
	clr.l BodySuspension.Record+memory.Block.Pointer(a5)
	clr.l BodySuspension.Record+memory.Block.Capacity(a5)
	clr.l BodySuspension.Record+memory.Block.Used(a5)
	tst.l d1
	beq.w bad
	subq.l #1, d1
	move.l State.Bodies+memory.Block.Used(a6), d0
	sub.l d1, d0
	bcs.w bad
	cmpi.l #BODY_BYTES, d0
	blo.w bad
	movea.l State.Bodies+memory.Block.Pointer(a6), a0
	adda.l d1, a0
	lea BodySuspension.Body(a5), a1
	moveq #BODY_BYTES/4-1, d0
copyBody
	move.l (a0)+, (a1)+
	dbra d0, copyBody
	movea.l State.Front(a6), a0
	jsr frontend.scopeState
	movea.l a1, a0
	lea BodySuspension.Scope(a5), a1
	jsr scopes.captureScope
	bne.w bad
	lea State.Cursor(a6), a0
	lea Suspension.Cursor(a5), a1
	moveq #CURSOR_BYTES/4-1, d0
saveCursor
	move.l (a0)+, (a1)+
	dbra d0, saveCursor
	move.l State.Floor(a6), Suspension.Floor(a5)
	move.l State.Origin(a6), Suspension.Origin(a5)
	move.l State.Line(a6), Suspension.Line(a5)
	move.l State.Slice(a6), Suspension.Slice(a5)
	move.l State.File(a6), BodySuspension.File(a5)
	move.w State.BodyReplay(a6), BodySuspension.BodyReplay(a5)
	movea.l State.Front(a6), a0
	move.w frontend.Frame.SourceOwned(a0), Suspension.Owned(a5)
	move.w frontend.Frame.RootFile(a0), Suspension.RootFile(a5)
	move.w frontend.Frame.ExpansionFloor(a0), Suspension.ExpansionFloor(a5)
	jsr frontend.expansionDepth
	move.l d0, State.Floor(a6)
	move.w d0, frontend.Frame.ExpansionFloor(a0)
	jsr frontend.scopeState
	movea.l a1, a0
	lea BodySuspension.Body+Body.Scope(a5), a1
	jsr scopes.restoreScope
	bne.w restore
	move.w #1, State.BodyReplay(a6)
	move.l BodySuspension.Body+Body.File(a5), State.File(a6)
	move.l BodySuspension.Body+Body.Start(a5), State.Cursor+Cursor.Start(a6)
	move.l BodySuspension.Body+Body.Start(a5), State.Cursor+Cursor.Offset(a6)
	move.l BodySuspension.Body+Body.End(a5), State.Cursor+Cursor.End(a6)
next
	move.l State.Cursor+Cursor.Offset(a6), d6
	cmp.l State.Cursor+Cursor.End(a6), d6
	beq.w good
	bhi.w failed
	lea State.BodyRecords(a6), a0
	move.l d6, d1
	addq.l #1, d1
	jsr capture.resolve
	bne.w failed
	move.l capture.Record.Bytes(a1), d7
	add.l d6, d7
	bcs.w failed
	cmp.l State.Cursor+Cursor.End(a6), d7
	bhi.w failed
	move.l d7, State.Cursor+Cursor.Next(a6)
	movea.l a1, a4
	move.l capture.Record.Bytes(a4), d0
	lea BodySuspension.Record(a5), a0
	jsr memory.reserve
	bne.w failed
	movea.l memory.Block.Pointer(a0), a1
	move.l capture.Record.Bytes(a4), d0
	move.l d0, memory.Block.Used(a0)
copyRecord
	move.b (a4)+, (a1)+
	subq.l #1, d0
	bne.w copyRecord
	movea.l memory.Block.Pointer(a0), a1
	move.l capture.Record.Origin(a1), State.Origin(a6)
	moveq #0, d0
	move.w capture.Record.Line(a1), d0
	move.l d0, State.Line(a6)
	movea.l State.Front(a6), a0
	jsr frontend.replayLine
	bne.w failed
	movea.l a6, a0
	bsr.w drain
	bne.w failed
	move.l State.Cursor+Cursor.Next(a6), State.Cursor+Cursor.Offset(a6)
	bra.w next
good
	moveq #0, d0
	bra.w restore
failed
	moveq #1, d0
restore
	move.l d0, d7
	movea.l State.Front(a6), a0
	jsr frontend.scopeState
	movea.l a1, a0
	lea BodySuspension.Scope(a5), a1
	jsr scopes.restoreScope
	tst.l d0
	beq.w restoreCursor
	moveq #1, d7
restoreCursor
	lea Suspension.Cursor(a5), a0
	lea State.Cursor(a6), a1
	moveq #CURSOR_BYTES/4-1, d0
copyCursor
	move.l (a0)+, (a1)+
	dbra d0, copyCursor
	move.l Suspension.Floor(a5), State.Floor(a6)
	move.l Suspension.Slice(a5), State.Slice(a6)
	move.l BodySuspension.File(a5), State.File(a6)
	move.w BodySuspension.BodyReplay(a5), State.BodyReplay(a6)
	tst.l d7
	bne.w keepFailureLocation
	move.l Suspension.Origin(a5), State.Origin(a6)
	move.l Suspension.Line(a5), State.Line(a6)
keepFailureLocation
	movea.l State.Front(a6), a0
	move.w Suspension.Owned(a5), frontend.Frame.SourceOwned(a0)
	move.w Suspension.RootFile(a5), frontend.Frame.RootFile(a0)
	move.w Suspension.ExpansionFloor(a5), frontend.Frame.ExpansionFloor(a0)
	clr.l frontend.Frame.Used(a0)
	move.l d7, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l d0, d7
	lea BodySuspension.Record(a5), a0
	jsr memory.release
	move.l d7, d0
	adda.w #BODY_SUSPENSION_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; spliceBody
