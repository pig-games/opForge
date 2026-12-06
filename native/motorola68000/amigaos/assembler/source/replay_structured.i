; Owned structured macro bodies. Physical capture scanning never executes rows.
; The replay owner retains token records and the original lexical caller context.
	.priv
Body	.struct
Start	.long ?
End	.long ?
File	.long ?
Kind	.long ?  ; zero=list, one=immediate node view
Count	.long ?  ; immediate nonblank source nodes, zero for node views
Scope	.res scopes.CAPTURE_SCOPE_BYTES
	.endstruct
BODY_BYTES = (Body.Scope+scopes.CAPTURE_SCOPE_BYTES+3)&$fffffffc
BodyCapture	.struct
Body	.res BODY_BYTES
Source	.long ?
SourceBytes	.long ?
Kind	.long ?
After	.long ?
Generated	.word ?  ; parent invocation owns the grouped source cursor
Padding	.word ?
End	.long ?
RowStart	.long ?
Snapshot	.res memory.Block.Used+4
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
Iteration	.word ?
	.endstruct
BODY_SUSPENSION_BYTES = (BodySuspension.Iteration+2+3)&$fffffffc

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
	clr.w BodyCapture.Generated(a3)
	lea BodyCapture.Snapshot(a3), a2
	moveq #(memory.Block.Used+4)/4-1, d0
clearSnapshot
	clr.l (a2)+
	dbra d0, clearSnapshot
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
	bhi.w generated
	jsr frontend.physicalCapture
	cmpa.w #0, a1
	beq.w bad
	move.l State.Cursor+Cursor.Next(a6), d6
	move.l State.Cursor+Cursor.End(a6), BodyCapture.End(a3)
	bra.w beginScan
generated
	move.w #1, BodyCapture.Generated(a3)
	lea BodyCapture.Snapshot(a3), a1
	jsr frontend.beginGeneratedCapture
	bne.w bad
	moveq #frontend.EXPANSION_NEXT, d0
	jsr frontend.expansionCursor
	bne.w bad
	move.l d1, d6
	move.l d2, BodyCapture.End(a3)
	lea BodyCapture.Frame(a3), a1
	movea.l a1, a0
	moveq #capture.FRAME_BYTES/4-1, d0
clearGeneratedFrame
	clr.l (a0)+
	dbra d0, clearGeneratedFrame
	lea State.BodyRecords(a6), a0
	move.l a0, capture.Frame.Arena(a1)
beginScan
	moveq #1, d4
scan
	cmp.l BodyCapture.End(a3), d6
	bhs.w bad
	move.l d6, d1
	tst.w BodyCapture.Generated(a3)
	beq.w physicalRow
	move.l State.BodyRecords+memory.Block.Used(a6), BodyCapture.RowStart(a3)
	movea.l a5, a0
	lea BodyCapture.Frame(a3), a1
	lea State.Peek(a6), a2
	jsr frontend.captureGeneratedRow
	bne.w bad
	lea State.Peek(a6), a1
	bra.w classifyRow
physicalRow
	bsr.w peekCapturedBody
	bne.w bad
classifyRow
	move.l d1, d7
	cmp.l d6, d7
	bls.w bad
	cmp.l BodyCapture.End(a3), d7
	bhi.w bad
	moveq #0, d2
	move.b (a1), d2
	move.l a1, -(sp)
	movea.l State.Front(a6), a0
	jsr frontend.scopeState
	movea.l (sp)+, a0
	jsr scopes.statementRole
	cmpi.l #scopes.KEY_ENDBLOCK, d0
	beq.w close
	cmpi.l #1, d4
	bne.w countedRow
	cmpi.l #source.RECORD_HEADER_BYTES, d2
	bls.w countedRow
	addq.l #1, Body.Count(a3)
countedRow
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
	tst.w BodyCapture.Generated(a3)
	bne.w advance
	move.l d6, d1
	bsr.w copyBodyCapture
	bne.w bad
advance
	move.l d7, d6
	bra.w scan
scanned
	move.l d7, BodyCapture.After(a3)  ; publish cursor only after descriptor
	tst.w BodyCapture.Generated(a3)
	beq.w publish
	; The matching outer close belongs to the argument envelope, not its body.
	move.l BodyCapture.RowStart(a3), State.BodyRecords+memory.Block.Used(a6)
	moveq #0, d0
	bsr.w restoreGeneratedCapture
	bra.w publish
inline
	move.l #1, Body.Count(a3)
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
	; Inline actuals need the same whole-row spelling as grouped body rows.
	move.l frontend.Frame.CaptureMode(a5), -(sp)
	move.l #frontend.CAPTURE_BODY, frontend.Frame.CaptureMode(a5)
	movea.l a5, a0
	jsr frontend.captureLine
	move.l (sp)+, frontend.Frame.CaptureMode(a5)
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
	cmpi.l #2, BodyCapture.Kind(a3)
	bne.w descriptorReady
	tst.w BodyCapture.Generated(a3)
	beq.w physicalCursor
	movea.l a5, a0
	moveq #1, d0
	move.l BodyCapture.After(a3), d1
	jsr frontend.expansionCursor
	bne.w bad
	bra.w descriptorReady
physicalCursor
	move.l BodyCapture.After(a3), State.Cursor+Cursor.Next(a6)
descriptorReady
	addi.l #BODY_BYTES, State.Bodies+memory.Block.Used(a6)
ready
	move.l d6, d1
	addq.l #1, d1
	moveq #0, d0
	bra.w done
bad
	move.l d5, State.BodyRecords+memory.Block.Used(a6)
	moveq #1, d0
	bsr.w restoreGeneratedCapture
missing
	moveq #0, d1
	moveq #1, d0
done
	adda.w #BODY_CAPTURE_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a6
	tst.l d0
	rts
	.bend  ; captureBody

; A3=BodyCapture,A5=frontend. End a borrowed generated-row view exactly once.
; All registers and incoming status/CCR are preserved.
restoreGeneratedCapture	.block
	move.w ccr, -(sp)
	movem.l d0/a0-a1, -(sp)
	tst.l BodyCapture.Snapshot+memory.Block.Pointer(a3)
	beq.w done
	movea.l a5, a0
	lea BodyCapture.Snapshot(a3), a1
	jsr frontend.endGeneratedCapture
done
	movem.l (sp)+, d0/a0-a1
	move.w (sp)+, ccr
	rts
	.bend  ; restoreGeneratedCapture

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
	move.w frontend.Frame.SourceIteration(a0), BodySuspension.Iteration(a5)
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
	move.w scopeLayout.State.MaterializedLoops(a0), d0
	movea.l State.Front(a6), a0
	move.w d0, frontend.Frame.SourceIteration(a0)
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
	move.w BodySuspension.Iteration(a5), frontend.Frame.SourceIteration(a0)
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

; A0=frontend,D0=count/node/mnemonic/text,D1=handle,D2=zero-based index.
; D0/CCR=status,D1=result,A1=borrowed string for a node property. Others kept.
; Indexed views retain arena offsets and share immutable captures/caller scope.
QUERY_SCOPE = BODY_BYTES
QUERY_SCOPE_READY = QUERY_SCOPE+scopes.CAPTURE_SCOPE_BYTES
QUERY_SAVED_A1 = QUERY_SCOPE_READY+4
QUERY_OPERATION = QUERY_SAVED_A1+4
QUERY_HANDLE = QUERY_OPERATION+4
QUERY_BYTES = QUERY_HANDLE+4
queryBody	.block
	movem.l d2-d7/a0/a2-a6, -(sp)
	suba.w #QUERY_BYTES, sp
	movea.l sp, a5
	clr.l QUERY_SCOPE_READY(a5)
	move.l a1, QUERY_SAVED_A1(a5)
	move.l d0, QUERY_OPERATION(a5)
	move.l d1, QUERY_HANDLE(a5)
	move.l d0, d7
	move.l d2, d4
	movea.l frontend.Frame.SourceContext(a0), a6
	cmpa.w #0, a6
	beq.w bad
	tst.l d1
	beq.w bad
	subq.l #1, d1
	move.l d1, d0
	move.l #BODY_BYTES, d2
	divu.l d2, d0
	mulu.l #BODY_BYTES, d0
	cmp.l d1, d0
	bne.w bad
	move.l State.Bodies+memory.Block.Used(a6), d0
	sub.l d1, d0
	bcs.w bad
	cmpi.l #BODY_BYTES, d0
	blo.w bad
	movea.l State.Bodies+memory.Block.Pointer(a6), a0
	adda.l d1, a0
	movea.l a5, a2
	moveq #BODY_BYTES/4-1, d0
copyDescriptor
	move.l (a0)+, (a2)+
	dbra d0, copyDescriptor
	cmpi.l #frontend.BODY_COUNT, d7
	bne.w queryNotCount
	tst.l Body.Kind(a5)
	bne.w bad
	move.l Body.Count(a5), d1
	bra.w good
queryNotCount
	cmpi.l #frontend.BODY_NODE, d7
	bne.w queryScope
	cmp.l Body.Count(a5), d4
	bhs.w bad
queryScope
	cmpi.l #frontend.BODY_MNEMONIC, d7
	beq.w nodeString
	cmpi.l #frontend.BODY_TEXT, d7
	beq.w nodeString
	movea.l State.Front(a6), a0
	jsr frontend.scopeState
	movea.l a1, a0
	lea QUERY_SCOPE(a5), a1
	jsr scopes.captureScope
	bne.w bad
	move.l #1, QUERY_SCOPE_READY(a5)
	movea.l State.Front(a6), a0
	jsr frontend.scopeState
	movea.l a1, a0
	lea Body.Scope(a5), a1
	jsr scopes.restoreScope
	bne.w bad
	tst.l Body.Kind(a5)
	bne.w bad
	cmpi.l #frontend.BODY_NODE, d7
	bhi.w bad
	move.l Body.Start(a5), d6
	moveq #0, d5
	cmpi.l #frontend.BODY_NODE, d7
	bne.w nextNode
	move.l QUERY_HANDLE(a5), d0
	cmp.l State.QueryHandle(a6), d0
	bne.w resetIndex
	cmp.l State.QueryIndex(a6), d4
	blo.w resetIndex
	move.l State.QueryIndex(a6), d5
	move.l State.QueryOffset(a6), d6
	bra.w nextNode
resetIndex
	move.l d0, State.QueryHandle(a6)
	clr.l State.QueryIndex(a6)
	move.l d6, State.QueryOffset(a6)
nextNode
	cmp.l Body.End(a5), d6
	beq.w counted
	bhi.w bad
	move.l d6, d1
	bsr.w queryRecord
	bne.w bad
	moveq #0, d0
	move.b capture.Record.Count(a1), d0
	beq.w skipRow
	; Label-only rows remain nodes; comment/blank rows have no lexical tokens.
	move.l d6, d3
	moveq #0, d2
nodeRows
	move.l d6, d1
	bsr.w queryPreview
	bne.w bad
	move.l d1, d6
	cmp.l Body.End(a5), d6
	bhi.w bad
	move.l a1, -(sp)
	movea.l State.Front(a6), a0
	jsr frontend.scopeState
	movea.l (sp)+, a0
	jsr scopes.statementRole
	cmpi.l #scopes.KEY_ENDBLOCK, d0
	beq.w closing
	cmpi.l #scopes.KEY_BLOCK, d0
	beq.w opening
	movea.l State.Front(a6), a0
	lea State.Peek(a6), a1
	jsr frontend.groupedCall
	tst.l d0
	beq.w depthReady
opening
	addq.l #1, d2
	bra.w depthReady
closing
	subq.l #1, d2
depthReady
	tst.l d2
	ble.w nodeReady
	cmp.l Body.End(a5), d6
	bhs.w bad
	bra.w nodeRows
nodeReady
	cmpi.l #frontend.BODY_NODE, d7
	bne.w advance
	move.l d5, State.QueryIndex(a6)
	addq.l #1, State.QueryIndex(a6)
	move.l d6, State.QueryOffset(a6)
	cmp.l d4, d5
	beq.w publishNode
advance
	addq.l #1, d5
	bra.w nextNode
skipRow
	move.l capture.Record.Bytes(a1), d0
	add.l d0, d6
	bcs.w bad
	bra.w nextNode
counted
	tst.l d7
	bne.w bad
	move.l d5, d1
	bra.w good
publishNode
	move.l d3, Body.Start(a5)
	move.l d6, Body.End(a5)
	move.l #1, Body.Kind(a5)
	clr.l Body.Count(a5)
	lea State.Bodies(a6), a0
	move.l memory.Block.Used(a0), d6
	move.l d6, d0
	addi.l #BODY_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d6, a1
	movea.l a5, a2
	moveq #BODY_BYTES/4-1, d0
copyNode
	move.l (a2)+, (a1)+
	dbra d0, copyNode
	addi.l #BODY_BYTES, memory.Block.Used(a0)
	move.l d6, d1
	addq.l #1, d1
	bra.w good
nodeString
	cmpi.l #1, Body.Kind(a5)
	bne.w bad
	move.l Body.Start(a5), d1
	bsr.w queryRecord
	bne.w bad
	cmpi.l #frontend.BODY_TEXT, d7
	beq.w nodeText
	jsr capture.headView
	movea.l a0, a1
	move.l d0, d1
	; Desktop removes leading directive dots without normalizing authored case.
stripDot
	tst.l d1
	beq.w good
	cmpi.b #'.', (a1)
	bne.w good
	addq.l #1, a1
	subq.l #1, d1
	bra.w stripDot

nodeText
	; The first row owns its code spelling, including authored quotes and spaces.
	; TKVM recorded the unquoted comment boundary when the row was acquired.
	jsr capture.spellingView
	tst.l d1
	bne.w bad
	move.l capture.Record.CodeEnd(a1), d1
	cmp.l d0, d1
	bhi.w bad
	movea.l a0, a1
trimStart
	tst.l d1
	beq.w good
	move.b (a1), d0
	bsr.w nodeTextWhitespace
	bne.w trimEnd
	addq.l #1, a1
	subq.l #1, d1
	bra.w trimStart
trimEnd
	move.b -1(a1, d1.l), d0
	bsr.w nodeTextWhitespace
	bne.w good
	subq.l #1, d1
	bne.w trimEnd
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l d0, d7
	move.l d1, d6
	movea.l a1, a4
	tst.l QUERY_SCOPE_READY(a5)
	beq.w scopeRestored
	movea.l State.Front(a6), a0
	jsr frontend.scopeState
	movea.l a1, a0
	lea QUERY_SCOPE(a5), a1
	jsr scopes.restoreScope
	tst.l d0
	beq.w scopeRestored
	moveq #1, d7
scopeRestored
	move.l d6, d1
	movea.l a4, a1
	cmpi.l #frontend.BODY_MNEMONIC, QUERY_OPERATION(a5)
	beq.w resultReady
	cmpi.l #frontend.BODY_TEXT, QUERY_OPERATION(a5)
	beq.w resultReady
	movea.l QUERY_SAVED_A1(a5), a1
resultReady
	move.l d7, d0
	adda.w #QUERY_BYTES, sp
	movem.l (sp)+, d2-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; queryBody

; The line tokenizer accepts spaces and horizontal tabs outside tokens.
; D0=byte. Z if it is whitespace; other registers preserved.
nodeTextWhitespace	.block
	cmpi.b #' ', d0
	beq.w done
	cmpi.b #9, d0
done
	rts
	.bend  ; nodeTextWhitespace

; A6=replay,D1=owned offset. D0=status,A1=validated record. Others kept.
queryRecord	.block
	movem.l d1/a0, -(sp)
	lea State.BodyRecords(a6), a0
	addq.l #1, d1
	jsr capture.resolve
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; queryRecord

; Owned preview with no changes to the suspended physical cursor.
; A6=replay,D1=owned offset. D0=status,A1=preview,D1=next. Others kept.
queryPreview	.block
	movem.l d2/a0/a2, -(sp)
	move.l d1, d2
	bsr.w queryRecord
	bne.w done
	add.l capture.Record.Bytes(a1), d2
	bcs.w bad
	lea State.BodyRecords(a6), a1
	movea.l State.Front(a6), a0
	lea State.Peek(a6), a2
	addq.l #1, d1
	jsr frontend.previewCapture
	bne.w done
	move.l d2, d1
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2/a0/a2
	tst.l d0
	rts
	.bend  ; queryPreview

; A6=replay,A0=Front. Publish queued capture assignments and text checks before
; the current source record. Preserve its complete publication across the helper,
; including lexical occurrences and listing state. D0/CCR=status; others kept.
LOCAL_PUBLICATION_RECORD = frontend.FRAME_BYTES
LOCAL_PUBLICATION_BYTES = LOCAL_PUBLICATION_RECORD+source.MAX_LINE
publishStructuredLocal	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l frontend.Frame.PendingLocal(a0), d5
	moveq #0, d4
	move.w frontend.Frame.PendingTextReadCount(a0), d4
	move.l d5, d0
	or.l d4, d0
	beq.w good
	clr.w frontend.Frame.PendingTextReadCount(a0)
	move.l frontend.Frame.PendingLocalValue(a0), d6
	moveq #0, d3
	move.w frontend.Frame.PendingLocalCheck(a0), d3
	clr.l frontend.Frame.PendingLocal(a0)
	clr.l frontend.Frame.PendingLocalValue(a0)
	clr.w frontend.Frame.PendingLocalCheck(a0)
	suba.w #LOCAL_PUBLICATION_BYTES, sp
	movea.l sp, a5
	movea.l a0, a4
	movea.l a5, a1
	move.l #frontend.FRAME_BYTES/4-1, d2
saveFrame
	move.l (a0)+, (a1)+
	dbra d2, saveFrame
	movea.l frontend.Frame.Output(a4), a0
	lea LOCAL_PUBLICATION_RECORD(a5), a1
	moveq #source.MAX_LINE/4-1, d2
saveRecord
	move.l (a0)+, (a1)+
	dbra d2, saveRecord
	bsr.w publishTextReads
	bne.w restore
	tst.l d5
	beq.w restore
	movea.l frontend.Frame.Output(a4), a1
	move.w frontend.Frame.PendingLocalLine(a4), source.RecordHeader.Line(a1)
	movea.l a4, a0
	cmpi.w #frontend.STRUCTURED_CHECK_UNSET, d3
	beq.w missingLiteral
	cmpi.w #frontend.STRUCTURED_CHECK_SLOT, d3
	bne.w publish
	move.l d6, d1
	andi.l #$ffff, d1
	bsr.w appendStructuredPresence
	bne.w restore
	bra.w publish
missingLiteral
	jsr frontend.structuredError
	bne.w restore
	bsr.w appendStructuredRecord
	bne.w restore
publish
	move.l d5, d0
	move.l d6, d1
	jsr frontend.structuredSet
	bne.w restore
	bsr.w appendStructuredRecord
	bne.w restore
	bsr.w publishCaptureText
restore
	move.l d0, d7
	movea.l a5, a0
	movea.l a4, a1
	move.l #frontend.FRAME_BYTES/4-1, d2
restoreFrame
	move.l (a0)+, (a1)+
	dbra d2, restoreFrame
	lea LOCAL_PUBLICATION_RECORD(a5), a0
	movea.l frontend.Frame.Output(a4), a1
	moveq #source.MAX_LINE/4-1, d2
restoreRecord
	move.l (a0)+, (a1)+
	dbra d2, restoreRecord
	adda.w #LOCAL_PUBLICATION_BYTES, sp
	move.l d7, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; publishStructuredLocal

; A4=Front,A6=replay,D5=slot,D6=value. Borrow a literal node once and copy
; its text to consecutive rows. The prepared sink never grows BodyRecords.
; D0/CCR=status; other registers preserved.
publishCaptureText	.block
	movem.l d1-d2/a0-a2, -(sp)
	tst.l d6
	ble.w good  ; unset and copied values have no literal payload
	movea.l a4, a0
	moveq #frontend.BODY_TEXT, d0
	move.l d6, d1
	bsr.w queryBody
	bne.w good  ; list descriptors have no node text
	movea.l a1, a2
	moveq #0, d2
chunk
	movea.l a4, a0
	movea.l a2, a1
	move.l d5, d0
	jsr frontend.structuredTextChunk
	bne.w done
	bsr.w appendStructuredRecord
	bne.w done
	cmp.l d1, d2
	blo.w chunk
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	rts
	.bend  ; publishCaptureText

; A4=Front,A5=saved Frame,A6=replay,D4=read count. The handle guard keeps the
; authored unset diagnostic. A separate check supplies sizing's empty text.
publishTextReads	.block
	movem.l d1-d2/a0-a2, -(sp)
	move.l d4, d2
	lea frontend.Frame.PendingTextReads(a5), a2
next
	tst.l d2
	beq.w good
	moveq #0, d1
	move.w (a2)+, d1
	movea.l a4, a0
	movea.l frontend.Frame.Output(a4), a1
	move.w frontend.Frame.PendingTextReadLine(a5), source.RecordHeader.Line(a1)
	bsr.w appendStructuredPresence
	bne.w done
	move.l d1, d0
	jsr frontend.structuredCheckText
	bne.w done
	bsr.w appendStructuredRecord
	bne.w done
	subq.l #1, d2
	bra.w next
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d2/a0-a2
	tst.l d0
	rts
	.bend  ; publishTextReads

; A6=replay,A0=Front. Each possible immutable body is prepared in caller scope
; under a runtime slot comparison. Ordinary layout selection executes exactly
; the selected body. D0/CCR=status; other registers preserved.
spliceStructuredLocal	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l frontend.Frame.PendingStructuredSplice(a0), d5
	move.l frontend.Frame.PendingStructuredChoices(a0), d4
	clr.l frontend.Frame.PendingStructuredSplice(a0)
	clr.l frontend.Frame.PendingStructuredChoices(a0)
	movea.l frontend.Frame.Output(a0), a1
	moveq #0, d7
	move.w source.RecordHeader.Line(a1), d7
	move.l d5, d1
	bsr.w appendStructuredPresence
	bne.w done
next
	tst.l d4
	beq.w good
	movea.l State.Front(a6), a0
	move.l d4, d0
	jsr frontend.nextStructuredChoice
	bne.w done
	move.l d2, d4
	tst.l d1
	beq.w next
	move.l d1, d6
	movea.l frontend.Frame.Output(a0), a1
	move.w d7, source.RecordHeader.Line(a1)
	moveq #frontend.STRUCTURED_EQUAL, d0
	move.l d6, d2
	move.l d5, d1
	jsr frontend.structuredBranch
	bne.w done
	bsr.w appendStructuredRecord
	bne.w done
	movea.l State.Front(a6), a0
	jsr frontend.enterStructuredLayout
	bne.w done
	move.l d6, d1
	bsr.w spliceBody
	move.l d0, d3
	movea.l State.Front(a6), a0
	jsr frontend.leaveStructuredLayout
	or.l d3, d0
	bne.w done
	movea.l frontend.Frame.Output(a0), a1
	move.w d7, source.RecordHeader.Line(a1)
	moveq #frontend.STRUCTURED_END, d0
	jsr frontend.structuredBranch
	bne.w done
	bsr.w appendStructuredRecord
	bne.w done
	bra.w next
good
	movea.l State.Front(a6), a0
	clr.l frontend.Frame.Used(a0)
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; spliceStructuredLocal

; A6=replay,A0=Front,D1=slot identity. Retain the ordinary runtime guard
; and error before consuming a capture-valued slot. D0/CCR=status; others kept.
appendStructuredPresence	.block
	movem.l d1/a0, -(sp)
	moveq #frontend.STRUCTURED_PRESENT, d0
	jsr frontend.structuredBranch
	bne.w done
	bsr.w appendStructuredRecord
	bne.w done
	jsr frontend.structuredError
	bne.w done
	bsr.w appendStructuredRecord
	bne.w done
	moveq #frontend.STRUCTURED_END, d0
	jsr frontend.structuredBranch
	bne.w done
	bsr.w appendStructuredRecord
done
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; appendStructuredPresence

; A6=replay,A0=Front. Synthetic controls retain source origin and their authored
; line, without adding lexical occurrences or duplicate listing rows.
; D0/CCR=status; other registers preserved.
appendStructuredRecord	.block
	movem.l d1/a0-a1, -(sp)
	move.l frontend.Frame.Used(a0), d0
	movea.l State.Front(a6), a1
	movea.l frontend.Frame.Output(a1), a1
	move.l State.Origin(a6), d1
	movea.l State.Sink(a6), a0
	jsr sink.appendRecord
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; appendStructuredRecord
