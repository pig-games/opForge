; Semantic captured replay over explicit physical ownership and record sinks.
; @opforge-owner: opforge.assembler.source.replay
	.module opforge.assembler.source.replay
	.cpu 68020
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.assembler.prepare.output_metadata as outputMetadata
	.use opforge.assembler.prepare.library_namespace as libraryNamespace
	.use opforge.assembler.source.captures as captures
	.use opforge.assembler.source.capture as capture
	.use opforge.assembler.language.named_arguments as named
	.use opforge.assembler.source.records as source
	.use opforge.assembler.source.control as control
	.use opforge.assembler.source.record_sink as sink
	.use opforge.assembler.source.listing_rows as listing
	.use opforge.assembler.layout.state as layout
	.use opforge.assembler.symbols.scopes as scopes
	.use opforge.assembler.symbols.scope_layout as scopeLayout
	.use opforge.assembler.modules.configuration as configuration
	.use opforge.vm.prvm.abi as abi
	.use opforge.platform.memory as memory
	.include "../../debug/memory_telemetry.i"
	.pub
PATH_BYTES = 256
Cursor	.struct
Start	.long ?
Offset	.long ?
Next	.long ?
End	.long ?
	.endstruct
CURSOR_BYTES = Cursor.End+4
Suspension	.struct
Cursor	.res CURSOR_BYTES
Floor	.long ?
Origin	.long ?
Line	.long ?
Owned	.word ?
RootFile	.word ?
ExpansionFloor	.word ?
BodyReplay	.word ?
Slice	.long ?
	.endstruct
SUSPENSION_BYTES = Suspension.Slice+4
State	.struct
Front	.long ?
Captures	.long ?
Origins	.long ?  ; borrowed CAPACITY-byte origin rows in a Block
Sink	.long ?
Listing	.long ?  ; optional borrowed listing.State
ListingTail	.long ?  ; largest entry span end whose trailing trivia was considered
AuthoredTail	.long ?  ; a deferred include ended static template expansion
Cursor	.res CURSOR_BYTES
File	.long ?
Origin	.long ?
Line	.long ?
Floor	.long ?
Peek	.res PATH_BYTES
PendingOrigin	.long ?
PendingSearch	.long ?
PendingName	.res PATH_BYTES
Materialize	.long ?  ; A0=State,A1=Context; status; selected child only
Binary	.long ?  ; A0=Frontend,A1=file plan,A2=Context; status; binary only
Context	.long ?
Control	.res control.STATE_BYTES
Slice	.long ?  ; current physical acquired slice, zero without provenance
Library	.long ?  ; A0=Frontend,A1=name,A2=result,A3=Context
Namespace	.long ?  ; A0=request,A1=physical owner
Bodies	.res memory.Block.Used+4
BodyRecords	.res memory.Block.Used+4
QueryHandle	.long ?  ; last list queried by indexed iteration
QueryIndex	.long ?  ; next immediate node ordinal
QueryOffset	.long ?  ; next owned-record offset
BodyReplay	.word ?  ; owned capture records supply the current cursor
	.endstruct
STATE_BYTES = (State.BodyReplay+2+3)&$fffffffc
	.priv
NamespaceVisit	.struct
Replay	.long ?
Declaration	.long ?
	.endstruct
NAMESPACE_VISIT_BYTES = NamespaceVisit.Declaration+4
TAIL_DIRECTIVE_LENGTH = source.RECORD_HEADER_BYTES+abi.PackedDot.Name+source.NAME_TOKEN_BYTES-1
PLACEMENT_SCRATCH_BYTES = (source.PLACE_RECORD_BYTES+1)&$fffffffe
AUTHORED_TAIL_CREDIT_BIT = 8; replay-local flag above the capture's source byte
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=State with borrowed Front/Captures/Origins/Sink and optional callbacks.
; Install actual-owner callback contexts. D0/CCR=status; other registers kept.
begin	.block
	movem.l a0-a2, -(sp)
	clr.l State.ListingTail(a0)
	clr.l State.AuthoredTail(a0)
	clr.l State.Slice(a0)
	movea.l State.Front(a0), a1
	clr.l frontend.Frame.ListingCallCredits(a1)
	clr.w frontend.Frame.ListingAuthoredTail(a1)
	move.l a0, frontend.Frame.SourceContext(a1)
	clr.l frontend.Frame.ListingInvocation(a1)
	tst.l State.Listing(a0)
	beq.w listingReady
	move.l #reserveRuntimeListing, frontend.Frame.ListingInvocation(a1)
listingReady
	lea State.Control(a0), a2
	move.l a2, frontend.Frame.SourceControlContext(a1)
	move.l #position, frontend.Frame.SourceCursor(a1)
	move.l #peekWithMode, frontend.Frame.SourcePeek(a1)
	move.l #fileAction, frontend.Frame.FileInclude(a1)
	move.l #libraryPath, frontend.Frame.ResolveLibrary(a1)
	move.l #visitLibraryNamespace, frontend.Frame.VisitLibraryNamespace(a1)
	move.l #control.line, frontend.Frame.SourceControl(a1)
	move.l #captureBody, frontend.Frame.CaptureBody(a1)
	move.l #queryBody, frontend.Frame.QueryBody(a1)
	clr.l frontend.Frame.PendingSplice(a1)
	clr.w State.BodyReplay(a0)
	clr.l State.QueryHandle(a0)
	movea.l a1, a0
	jsr control.begin
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; begin

; A0=State. Release owned control and structured-body storage. All registers
; and original CCR/status survive; borrowed physical captures remain caller-owned.
finish	.block
	move.w ccr, -(sp)
	movem.l d0/a0-a1, -(sp)
	movea.l a0, a1
	lea State.Bodies(a1), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.BodyRecords(a1), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l State.Front(a1), a0
	cmpa.l #0, a0
	beq.w done
	jsr control.finish
	clr.l frontend.Frame.SourceContext(a0)
	clr.l frontend.Frame.ListingInvocation(a0)
	clr.l frontend.Frame.SourceControlContext(a0)
	clr.l frontend.Frame.SourceControl(a0)
	clr.l frontend.Frame.SourceCursor(a0)
	clr.l frontend.Frame.SourcePeek(a0)
	clr.l frontend.Frame.FileInclude(a0)
	clr.l frontend.Frame.AssetSearch(a0)
	clr.l frontend.Frame.ResolveLibrary(a0)
	clr.l frontend.Frame.VisitLibraryNamespace(a0)
	clr.l frontend.Frame.CaptureBody(a0)
	clr.l frontend.Frame.QueryBody(a0)
	clr.l frontend.Frame.PendingSplice(a0)
done
	movem.l (sp)+, d0/a0-a1
	move.w (sp)+, ccr
	rts
	.bend  ; finish

; A0=Frontend,A1=NUL library spelling,A2=resolved path buffer.
; D0 selects the archive guard kind.
; D0/CCR=status; other registers preserved by the physical resolver.
libraryPath	.block
	movem.l a3-a4, -(sp)
	movea.l frontend.Frame.SourceContext(a0), a4
	movea.l State.Library(a4), a3
	cmpa.l #0, a3
	beq.w bad
	move.l a3, -(sp)
	movea.l State.Context(a4), a3
	movea.l (sp)+, a4
	jsr (a4)
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a3-a4
	tst.l d0
	rts
	.bend  ; libraryPath

	.priv
; Bridge the lexical declaration, physical archive reader and prepared sink.
visitLibraryNamespace	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l outputMetadata.Lexical.Frontend(a0), a3
	movea.l frontend.Frame.SourceContext(a3), a3
	movea.l State.Namespace(a3), a4
	cmpa.l #0, a4
	beq.w missing
	lea -NAMESPACE_VISIT_BYTES(sp), sp
	move.l a3, NamespaceVisit.Replay(sp)
	move.l a2, NamespaceVisit.Declaration(sp)
	move.l #emitLibraryMember, libraryNamespace.Request.Emit(a1)
	move.l sp, libraryNamespace.Request.Context(a1)
	movea.l a1, a0
	movea.l State.Context(a3), a1
	jsr (a4)
	lea NAMESPACE_VISIT_BYTES(sp), sp
	bra.w done
missing
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; visitLibraryNamespace

; One pathless record per binding keeps the prepared line size bounded.
emitLibraryMember	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	movea.l a2, a5
	move.l d2, d7
	cmpi.l #source.MAX_LINE-source.LibraryRecord.Path-source.LibraryBinding.Name, d7
	bhi.w tooLarge
	movea.l NamespaceVisit.Declaration(a4), a3
	movea.l outputMetadata.NamespaceContext.Scope(a3), a6
	movea.l outputMetadata.NamespaceContext.Binder(a3), a2
	movea.l a1, a0
	movea.l a6, a1
	move.l d1, d0
	moveq #1, d2
	jsr (a2)
	bne.w done
	lea -source.MAX_LINE(sp), sp
	move.l d7, d0
	addi.l #source.LibraryRecord.Path+source.LibraryBinding.Name, d0
	move.l d0, d3
	subq.l #1, d0
	move.b d0, source.RecordHeader.Length(sp)
	move.b #source.FLAG_LAYOUT, source.RecordHeader.Flags(sp)
	movea.l outputMetadata.NamespaceContext.Record(a3), a0
	move.w source.RecordHeader.Line(a0), source.RecordHeader.Line(sp)
	move.b #source.LAYOUT_LINKLIB, source.LibraryRecord.Opcode(sp)
	clr.b source.LibraryRecord.PathBytes(sp)
	move.b #1, source.LibraryRecord.Count(sp)
	lea source.LibraryRecord.Path(sp), a1
	move.b d1, 1(a1)
	lsr.w #8, d1
	move.b d1, (a1)
	move.b d7, source.LibraryBinding.NameBytes(a1)
	lea source.LibraryBinding.Name(a1), a1
copyName
	move.b (a5)+, (a1)+
	subq.l #1, d7
	bne.w copyName
	movea.l NamespaceVisit.Replay(a4), a4
	movea.l State.Sink(a4), a0
	movea.l sp, a1
	move.l d3, d0
	move.l State.Origin(a4), d1
	jsr sink.appendRecord
	lea source.MAX_LINE(sp), sp
	bra.w done
tooLarge
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; emitLibraryMember
	.pub

; A0=State,D1=physical origin. D0/CCR=status,A1=bounded borrowed path row.
; Other registers kept. The view expires on origin-table append.
location	.block
	movem.l d1-d2/a0, -(sp)
	tst.l d1
	beq.w bad
	cmpi.l #memory.LIMIT/PATH_BYTES-1, d1
	bhi.w bad
	lsl.l #8, d1
	move.l d1, d2
	addi.l #PATH_BYTES, d2
	movea.l State.Origins(a0), a0
	cmp.l memory.Block.Used(a0), d2
	bhi.w bad
	movea.l memory.Block.Pointer(a0), a1
	adda.l d1, a1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0
	tst.l d0
	rts
	.bend  ; location

; A0=State,D0=logical prepared-record offset. D0/CCR=0 found,1 absent;
; D1=physical origin,A1=borrowed NUL path,D2=path bytes on success.
; Other registers preserved. No allocation; run/path views remain caller-owned.
; The path expires on origin-table growth or acquisition.finish, not retirement
; of captured source pages. The packed record supplies its own physical line.
preparedLocation	.block
	movem.l d3-d6/a0/a2-a3, -(sp)
	move.l d0, d6
	movea.l a0, a3
	movea.l State.Sink(a3), a0
	move.l a0, d0
	beq.w bad
	move.l sink.State.Origins(a0), d0
	beq.w bad
	movea.l d0, a0
	move.l memory.Block.Used(a0), d3
	cmp.l memory.Block.Capacity(a0), d3
	bhi.w bad
	move.l memory.Block.Pointer(a0), d0
	beq.w bad
	movea.l d0, a2
next
	cmpi.l #sink.SPAN_BYTES, d3
	blo.w bad
	cmp.l sink.Span.Start(a2), d6
	blo.w bad
	cmp.l sink.Span.End(a2), d6
	blo.w found
	adda.w #sink.SPAN_BYTES, a2
	subi.l #sink.SPAN_BYTES, d3
	bra.w next
found
	move.l sink.Span.File(a2), d1
	move.l State.Origins(a3), d0
	beq.w bad
	movea.l d0, a0
	move.l memory.Block.Used(a0), d3
	cmp.l memory.Block.Capacity(a0), d3
	bhi.w bad
	tst.l memory.Block.Pointer(a0)
	beq.w bad
	movea.l a3, a0
	bsr.w location
	bne.w bad
	movea.l a1, a2
	moveq #0, d2
	move.l #PATH_BYTES, d3
path
	tst.b (a2)+
	beq.w terminated
	addq.l #1, d2
	subq.l #1, d3
	bne.w path
	bra.w bad
terminated
	tst.l d2
	beq.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #0, d2
	suba.l a1, a1
	moveq #1, d0
done
	movem.l (sp)+, d3-d6/a0/a2-a3
	tst.l d0
	rts
	.bend  ; preparedLocation

; A0=Front,A1=place record destination,D1=after matching loop,D2=stream end.
; D0/CCR=0 for a proved physical root-tail placement, 1 otherwise. All other
; registers preserved. Only an already-owned capture is read.
previewPlacement	.block
	movem.l d1-d7/a0-a6, -(sp)
	suba.w #PLACEMENT_SCRATCH_BYTES, sp
	movea.l a0, a5
	movea.l a1, a4
	movea.l frontend.Frame.SourceContext(a5), a6
	cmpa.w #0, a6
	beq.w bad
	cmpa.l State.Front(a6), a5
	bne.w bad
	tst.w frontend.Frame.SourceOwned(a5)
	bne.w bad
	tst.w frontend.Frame.RootFile(a5)
	beq.w bad
	cmp.l State.Cursor+Cursor.End(a6), d2
	bne.w bad
	cmp.l State.Cursor+Cursor.Offset(a6), d1
	bls.w bad
	cmp.l d2, d1
	bhs.w bad
	jsr frontend.expansionDepth
	cmp.w frontend.Frame.ExpansionFloor(a5), d0
	bne.w bad
	jsr frontend.scopeState
	movea.l a1, a3
	bsr.w peekTail
	bne.w bad
	cmpa.w #0, a1
	beq.w bad
	moveq #scopes.KEY_ENDSECTION, d5
	bsr.w tailDirective
	bne.w bad
	bsr.w peekTail
	bne.w bad
	cmpa.w #0, a1
	beq.w bad
	movea.l a5, a0
	move.l d3, d1
	moveq #1, d0
	bsr.w peekWithMode
	bne.w bad
	movea.l sp, a2
	moveq #source.PLACE_RECORD_BYTES-1, d6
stage
	move.b (a1)+, (a2)+
	dbra d6, stage
	bsr.w peekTail
	bne.w bad
	cmpa.w #0, a1
	beq.w publish
	moveq #scopes.KEY_ENDMODULE, d5
	bsr.w tailDirective
	bne.w bad
	bsr.w peekTail
	bne.w bad
	cmpa.w #0, a1
	bne.w bad
publish
	movea.l sp, a2
	moveq #source.PLACE_RECORD_BYTES-1, d6
copy
	move.b (a2)+, (a4)+
	dbra d6, copy
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #PLACEMENT_SCRATCH_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; previewPlacement

; A0=actual Frontend,A1=selected file plan. D0/CCR=status; others kept.
; Missing action callbacks reject before queueing or I/O; root and private
; owners may borrow the same physical acquisition services.
fileAction	.block
	movem.l d1-d3/a0-a3/a6, -(sp)
	movea.l frontend.Frame.SourceContext(a0), a6
	cmpi.l #abi.FILE_ACTION_BINARY, abi.PRVM_FILE_ACTION(a1)
	beq.w binary
	cmpi.l #abi.FILE_ACTION_SOURCE, abi.PRVM_FILE_ACTION(a1)
	bne.w bad
	tst.l State.Materialize(a6)
	beq.w bad
	tst.w frontend.Frame.SourcePending(a0)
	bne.w bad
	move.l frontend.Frame.FileSearch(a0), State.PendingSearch(a6)
	move.l frontend.Frame.FileOrigin(a0), State.PendingOrigin(a6)
	beq.w bad
	move.l abi.PRVM_FILE_PATH_BYTES(a1), d0
	beq.w bad
	cmpi.l #PATH_BYTES-1, d0
	bhi.w bad
	movea.l frontend.Frame.Output(a0), a2
	adda.l abi.PRVM_FILE_PATH_OFFSET(a1), a2
	lea State.PendingName(a6), a3
copyName
	move.b (a2)+, d1
	cmpi.b #32, d1
	blo.w bad
	cmpi.b #126, d1
	bhi.w bad
	cmpi.b #':', d1
	beq.w bad
	cmpi.b #'\\', d1
	beq.w bad
	move.b d1, (a3)+
	subq.l #1, d0
	bne.w copyName
	clr.b (a3)
	move.w #1, frontend.Frame.SourcePending(a0)
	; A selected generated include is part of this module's authored
	; expansion. Acquired children have their own runtime source.
	tst.l State.Listing(a6)
	beq.w sourceQueued
	tst.w frontend.Frame.SourceOwned(a0)
	bne.w sourceQueued
	move.l d4, -(sp)
	jsr frontend.listingView
	move.l (sp)+, d4
	tst.l d1
	beq.w sourceQueued  ; physical includes use capture provenance
	move.l #1, State.AuthoredTail(a6)
sourceQueued
	moveq #0, d0
	bra.w done
binary
	movea.l State.Binary(a6), a3
	move.l a3, d0
	beq.w bad
	movea.l State.Context(a6), a2
	jsr (a3)
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a3/a6
	tst.l d0
	rts
	.bend  ; fileAction

; A0=Frontend,D0=0 view/1 seek,D1=offset. D0/CCR=status,D1=current,
; D2=end,D3=stream identity. Others kept; physical cursor belongs to SourceContext.
position	.block
	movem.l d4/a6, -(sp)
	movea.l frontend.Frame.SourceContext(a0), a6
	move.l d0, d4
	jsr frontend.expansionDepth
	cmp.w frontend.Frame.ExpansionFloor(a0), d0
	bls.w physical
	move.l d4, d0
	jsr frontend.expansionCursor
	movem.l (sp)+, d4/a6
	tst.l d0
	rts
physical
	move.l d4, d0
	cmpi.l #1, d0
	beq.w seek
	tst.l d0
	bne.w bad
	bra.w view
seek
	cmp.l State.Cursor+Cursor.Start(a6), d1
	blo.w bad
	cmp.l State.Cursor+Cursor.End(a6), d1
	bhi.w bad
	move.l d1, State.Cursor+Cursor.Next(a6)
view
	moveq #0, d3
	move.l State.Cursor+Cursor.Offset(a6), d1
	move.l State.Cursor+Cursor.End(a6), d2
	moveq #0, d0
	movem.l (sp)+, d4/a6
	rts
bad
	moveq #1, d0
	movem.l (sp)+, d4/a6
	rts
	.bend  ; position

; A0=Frontend,D1=offset. D0/CCR=status,A1=numeric preview,D1=next.
; Other registers kept. Preview expires on next peek; every physical lease closes.
	.priv
peek	.block
	moveq #0, d0
	bra.w peekWithMode
	.bend  ; peek

; D0=frontend.PEEK_* mode. The authored call mode publishes
; D2=net authored line credit and D3=source cutoff boolean.
peekWithMode	.block
	movem.l d4-d7/a0/a2-a6, -(sp)
	movem.l d2-d3, -(sp)
	move.l d0, d4
	movea.l a0, a5
	movea.l frontend.Frame.SourceContext(a5), a6
	jsr frontend.expansionDepth
	cmp.w frontend.Frame.ExpansionFloor(a0), d0
	bls.w physical
	cmpi.l #frontend.PEEK_PLACEMENT, d4
	beq.w bad
	lea State.Peek(a6), a2
	move.l d4, d0
	jsr frontend.previewExpansion
	move.l d2, (sp)
	move.l d3, 4(sp)
	bra.w done
physical
	tst.w State.BodyReplay(a6)
	bne.w ownedBody
	cmp.l State.Cursor+Cursor.Start(a6), d1
	blo.w bad
	cmp.l State.Cursor+Cursor.End(a6), d1
	bhs.w bad
	move.l d1, d6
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
	movea.l a5, a0
	movea.l a4, a1
	move.l d5, d1
	lea State.Peek(a6), a2
	cmpi.l #frontend.PEEK_PLACEMENT, d4
	beq.w placement
	cmpi.l #frontend.PEEK_AUTHORED_CALL, d4
	beq.w authored
	jsr frontend.previewCapture
	bra.w previewed
authored
	jsr frontend.previewAuthoredCall
	move.l d2, (sp)
	move.l d3, 4(sp)
	tst.l d0
	bra.w previewed
placement
	jsr frontend.previewCapturedPlace
previewed
	bne.w pinnedBad
	move.l d7, d1
	moveq #0, d0
	bra.w unpin
pinnedBad
	moveq #1, d0
unpin
	move.l d1, -(sp)
	move.l d6, d1
	bsr.w releaseView
	move.l (sp)+, d1
	bra.w done
ownedBody
	cmpi.l #frontend.PEEK_PLACEMENT, d4
	beq.w bad
	bsr.w peekCapturedBody
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d3
	movem.l (sp)+, d4-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; peekWithMode

; A5=Front,A6=replay,D1=offset. Skip empty writer records only. D0/CCR=status,
; A1=next nonempty preview (null at end), D1=next offset,D3=preview offset.
peekTail	.block
next
	cmp.l State.Cursor+Cursor.End(a6), d1
	beq.w end
	move.l d1, d3
	movea.l a5, a0
	bsr.w peek
	bne.w done
	cmpi.b #source.RECORD_HEADER_BYTES-1, source.RecordHeader.Length(a1)
	bne.w done
	tst.b source.RecordHeader.Flags(a1)
	beq.w next
	moveq #0, d0
	bra.w done
end
	suba.l a1, a1
	moveq #0, d0
done
	tst.l d0
	rts
	.bend  ; peekTail

; A1=preview,A3=scope,D5=required argument-free shared directive. D0/CCR=status.
tailDirective	.block
	cmpi.b #TAIL_DIRECTIVE_LENGTH, source.RecordHeader.Length(a1)
	beq.w role
	; Only the closing section may carry an exact label prefix.
	cmpi.l #scopes.KEY_ENDSECTION, d5
	bne.w bad
	cmpi.b #TAIL_DIRECTIVE_LENGTH+source.NAME_TOKEN_BYTES, source.RecordHeader.Length(a1)
	beq.w labeled
	cmpi.b #TAIL_DIRECTIVE_LENGTH+source.NAME_TOKEN_BYTES+1, source.RecordHeader.Length(a1)
	bne.w bad
	cmpi.b #source.TOKEN_LABEL_DECLARATION, source.RECORD_HEADER_BYTES+source.NAME_TOKEN_BYTES(a1)
	bne.w bad
labeled
	tst.b source.RecordHeader.Flags(a1)
	bne.w bad
	cmpi.b #1, source.RECORD_HEADER_BYTES(a1)
	bhi.w bad
role
	movea.l a1, a0
	movea.l a3, a1
	jsr scopes.statementRole
	cmp.l d5, d0
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; tailDirective

	.pub
; A0=State. Drain actual Front and its expansions above Floor, invoking
; materialization only for a selected queued child. D0/CCR=status; others kept.
drain	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
published
	movea.l State.Front(a6), a0
	bsr.w publishStructuredLocal
	bne.w bad
	tst.l State.Listing(a6)
	beq.w credits
	tst.l State.AuthoredTail(a6)
	bne.w expansionProvenance
	tst.w frontend.Frame.SourceOwned(a0)
	beq.w credits
expansionProvenance
	jsr frontend.expansionDepth
	cmp.l State.Floor(a6), d0
	bls.w credits
	jsr frontend.listingRecord
	tst.l d1
	bne.w credits
	movea.l State.Listing(a6), a1
	move.l #1, listing.State.UnknownExpansion(a1)
credits
	move.l frontend.Frame.ListingCallCredits(a0), d0
	beq.w extent
	clr.l frontend.Frame.ListingCallCredits(a0)
	bsr.w countHiddenListing
	bne.w bad
	movea.l State.Front(a6), a0
extent
	tst.w frontend.Frame.ListingIncludeExtent(a0)
	beq.w pendingSource
	tst.w frontend.Frame.SourceOwned(a0)
	bne.w pendingSource
	; This extent is authored even when no iteration visits the include.
	move.l #1, State.AuthoredTail(a6)
pendingSource
	tst.l frontend.Frame.PendingStructuredSplice(a0)
	beq.w ordinarySplice
	bsr.w spliceStructuredLocal
	bne.w bad
	bra.w expansion
ordinarySplice
	move.l frontend.Frame.PendingSplice(a0), d1
	beq.w pendingInclude
	clr.l frontend.Frame.PendingSplice(a0)
	bsr.w spliceBody
	bne.w bad
	bra.w expansion
pendingInclude
	tst.w frontend.Frame.SourcePending(a0)
	beq.w append
	bsr.w appendGeneratedAuthoredContext
	bne.w bad
	movea.l State.Materialize(a6), a2
	move.l a2, d0
	beq.w bad
	movea.l a6, a0
	movea.l State.Context(a6), a1
	jsr (a2)
	bne.w bad
	bra.w expansion
append
	tst.l frontend.Frame.Used(a0)
	bne.w publishFront
	tst.l frontend.Frame.HiddenListingRow(a0)
	beq.w expansion
publishFront
	.MEMORY_DETAIL_BEGIN #3
	bsr.w appendFront
	.MEMORY_DETAIL_END #3
	bne.w bad
expansion
	bsr.w appendSkippedGeneratedContext
	bne.w bad
	movea.l State.Front(a6), a0
	jsr frontend.expansionDepth
	cmp.l State.Floor(a6), d0
	bls.w good
	movea.l State.Front(a6), a0
	move.l State.AuthoredTail(a6), d0
	move.w d0, frontend.Frame.ListingAuthoredTail(a0)
	jsr frontend.nextExpansion
	bne.w bad
	bra.w published
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; drain

; A0=State. Replay [Cursor.Offset,Cursor.End), honoring source-control seeks.
; D0/CCR=status; others kept. Every pinned view closes on every return path.
slice	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
next
	move.l State.Cursor+Cursor.Offset(a6), d5
	move.l d5, d1
	cmp.l State.Cursor+Cursor.End(a6), d1
	beq.w good
	bhi.w bad
	move.l d1, State.Cursor+Cursor.Offset(a6)
	bsr.w locate
	bne.w bad
	bsr.w acquire
	bne.w bad
	jsr capture.resolve
	bne.w pinnedBad
	move.l capture.Record.Bytes(a1), d7
	move.l State.Cursor+Cursor.Offset(a6), d0
	add.l d7, d0
	bcs.w pinnedBad
	cmp.l State.Cursor+Cursor.End(a6), d0
	bhi.w pinnedBad
	move.l d0, State.Cursor+Cursor.Next(a6)
	move.l capture.Record.Origin(a1), State.Origin(a6)
	moveq #0, d0
	move.w capture.Record.Line(a1), d0
	move.l d0, State.Line(a6)
	movea.l a1, a3
	move.l State.Listing(a6), d4
	beq.w prepare
	moveq #0, d7
	move.b capture.Record.SourceFlags(a3), d7
	; The opener credited its whole extent. Keep display rows, but suppress
	; input counts from visits, nested loops and acquired child replay.
	movea.l State.Front(a6), a0
	tst.w frontend.Frame.SourceIteration(a0)
	beq.w countPolicyReady
	bset #capture.LISTING_NO_COUNT_BIT, d7
countPolicyReady
	tst.w frontend.Frame.SourceOwned(a0)
	bne.w snapshotCount
	tst.l State.AuthoredTail(a6)
	beq.w snapshotCount
	bset #AUTHORED_TAIL_CREDIT_BIT, d7
snapshotCount
	movea.l d4, a0
	movea.l listing.State.SourceCount(a0), a5
	btst #capture.LISTING_INCLUDE_CREDIT_BIT, d7
	beq.w prepare
	btst #capture.LISTING_NO_COUNT_BIT, d7
	bne.w releaseCredit
	move.l #1, State.AuthoredTail(a6)
	addq.l #1, listing.State.SourceCount(a0)
	bsr.w appendCreditContext
	bne.w unpinLine
releaseCredit
	move.l d5, d1
	moveq #0, d0
	bsr.w releaseView
	bra.w advance
prepare
	move.l State.Origin(a6), d1
	movea.l a6, a0
	bsr.w location
	bne.w pinnedBad
	movea.l State.Front(a6), a0
	move.l State.AuthoredTail(a6), d0
	move.w d0, frontend.Frame.ListingAuthoredTail(a0)
	movea.l a3, a1
	jsr frontend.replayLine
	bne.w unpinLine
	tst.l State.Listing(a6)
	beq.w unpinLine
	tst.w frontend.Frame.OmitListingRow(a0)
	bne.w recordListing
	; A live authored capture may mark the cutoff even in an inactive
	; arm. Includes stored in a template definition do not reach here.
	bclr #AUTHORED_TAIL_CREDIT_BIT, d7
	btst #capture.LISTING_HIDDEN_INCLUDE_BIT, d7
	beq.w recordListing
	btst #capture.LISTING_NO_COUNT_BIT, d7
	bne.w recordListing
	tst.w frontend.Frame.SourceOwned(a0)
	bne.w recordListing
	move.l #1, State.AuthoredTail(a6)
recordListing
	move.l d4, -(sp)
	bsr.w authoredContext
	bne.w contextChecked
	bsr.w appendListing
contextChecked
	move.l (sp)+, d4
unpinLine
	move.l d5, d1
	bsr.w releaseView
	tst.l d0
	bne.w bad
	movea.l a6, a0
	bsr.w drain
	bne.w bad
	tst.l d4
	beq.w advance
	bsr.w appendSkippedContext
	bne.w bad
	btst #capture.LISTING_NO_COUNT_BIT, d7
	bne.w restoreCount
	btst #capture.LISTING_HIDDEN_INCLUDE_BIT, d7
	bne.w authoredCredit
	btst #AUTHORED_TAIL_CREDIT_BIT, d7
	beq.w advance
authoredCredit
	addq.l #1, a5
restoreCount
	movea.l d4, a0
	move.l a5, listing.State.SourceCount(a0)
advance
	move.l State.Cursor+Cursor.Next(a6), State.Cursor+Cursor.Offset(a6)
	bra.w next
pinnedBad
	move.l d5, d1
	bsr.w releaseView
	bra.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; slice

; A0=State,D1=start,D2=end of one newly acquired child,D3=listing slice or 0.
; D0/CCR=status;
; others preserved. Suspend only this semantic cursor and parent expansions.
; Nested child execution keeps this Front's source-control slots alive. Physical
; acquisition/acknowledgement and retirement remain with the materializer.
child	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d1, d6
	move.l d2, d7
	suba.l #SUSPENSION_BYTES, sp
	movea.l sp, a5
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
	move.w State.BodyReplay(a6), Suspension.BodyReplay(a5)
	move.l d3, State.Slice(a6)
	movea.l State.Front(a6), a0
	move.w frontend.Frame.SourceOwned(a0), Suspension.Owned(a5)
	move.w frontend.Frame.RootFile(a0), Suspension.RootFile(a5)
	move.w frontend.Frame.ExpansionFloor(a0), Suspension.ExpansionFloor(a5)
	jsr frontend.expansionDepth
	moveq #0, d5
	cmp.l Suspension.Floor(a5), d0
	bls.w floorReady
	move.l State.Listing(a6), d5
	beq.w floorReady
	; Acquired rows only display. A materialized loop already counted
	; the generated include when it credited the authored body.
	movea.l d5, a1
	move.l listing.State.SourceCount(a1), d4
	tst.w frontend.Frame.SourceIteration(a0)
	bne.w floorReady
	move.l d0, -(sp)
	jsr frontend.listingSuppressed
	bne.w suppressedInclude
	addq.l #1, d4
suppressedInclude
	move.l (sp)+, d0
floorReady
	move.l d0, State.Floor(a6)
	move.w d0, frontend.Frame.ExpansionFloor(a0)
	move.w #1, frontend.Frame.SourceOwned(a0)
	clr.w frontend.Frame.SourcePending(a0)
	move.l d6, State.Cursor+Cursor.Start(a6)
	move.l d6, State.Cursor+Cursor.Offset(a6)
	move.l d7, State.Cursor+Cursor.End(a6)
	clr.w State.BodyReplay(a6)
	movea.l a6, a0
	bsr.w slice
	move.l d0, d7
	tst.l d5
	beq.w restoreParent
	movea.l d5, a1
	move.l d4, listing.State.SourceCount(a1)
restoreParent
	lea Suspension.Cursor(a5), a0
	lea State.Cursor(a6), a1
	moveq #CURSOR_BYTES/4-1, d0
restoreCursor
	move.l (a0)+, (a1)+
	dbra d0, restoreCursor
	move.l Suspension.Floor(a5), State.Floor(a6)
	move.l Suspension.Slice(a5), State.Slice(a6)
	move.w Suspension.BodyReplay(a5), State.BodyReplay(a6)
	tst.l d7
	bne.w childFailure
	move.l Suspension.Origin(a5), State.Origin(a6)
	move.l Suspension.Line(a5), State.Line(a6)
childFailure
	movea.l State.Front(a6), a0
	move.w Suspension.Owned(a5), frontend.Frame.SourceOwned(a0)
	move.w Suspension.RootFile(a5), frontend.Frame.RootFile(a0)
	move.w Suspension.ExpansionFloor(a5), frontend.Frame.ExpansionFloor(a0)
	clr.l frontend.Frame.Used(a0)
	move.l d7, d0
	adda.l #SUSPENSION_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; child

; A0=active replay at a selected physical .module opener. Seek the complete
; sibling's extent after the closing record, within this acquired file only.
; D0/CCR=status; other registers preserved. No body lowering or acquisition.
skipSibling	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	suba.w #configuration.ROLE_BYTES, sp
	movea.l sp, a5
	movea.l a5, a0
	movea.l State.Front(a6), a1
	jsr configuration.beginRoles
	move.l State.Cursor+Cursor.Next(a6), d5
next
	move.l d5, d1
	cmp.l State.Cursor+Cursor.End(a6), d1
	bhs.w bad
	bsr.w locate
	bne.w done
	bsr.w acquire
	bne.w done
	jsr capture.resolve
	bne.w release
	move.l capture.Record.Bytes(a1), d7
	movea.l a5, a0
	jsr configuration.outsideTemplateRole
	move.l d1, d6
release
	move.l d5, d1
	bsr.w releaseView
	tst.l d0
	bne.w done
	add.l d7, d5
	cmpi.l #scopes.KEY_MODULE, d6
	beq.w bad
	cmpi.l #scopes.KEY_ENDMODULE, d6
	bne.w next
	cmp.l State.Cursor+Cursor.End(a6), d5
	bhi.w bad
	move.l d5, State.Cursor+Cursor.Next(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	adda.w #configuration.ROLE_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; skipSibling

; A0=State,D3=selected normalized origin. D0/CCR=status,D1=slice
; handle (zero absent),D2=new boolean. Every other register preserved.
openChildListing	.block
	movem.l d3-d4/a0-a2, -(sp)
	movea.l a0, a2
	moveq #0, d1
	moveq #0, d2
	move.l State.Listing(a2), d0
	beq.w good
	movea.l d0, a1
	tst.l listing.State.UnknownExpansion(a1)
	bne.w good
	movea.l State.Front(a2), a0
	jsr frontend.expansionDepth
	cmp.l State.Floor(a2), d0
	bhi.w generated
	move.l State.Cursor+Cursor.Offset(a2), d2
	tst.w frontend.Frame.SourceOwned(a0)
	beq.w open
	move.l State.Slice(a2), d1
	beq.w unknown
	move.l State.Line(a2), d2
open
	movea.l a1, a0
	jsr listing.openSlice
	bra.w done
generated
	move.l d3, d4
	jsr frontend.listingRecord
	movea.l a1, a0
	jsr listing.generatedSite
	bne.w unknown
	move.l d4, d3
	bra.w open
unknown
	move.l #1, listing.State.UnknownExpansion(a1)
	moveq #0, d1
	moveq #0, d2
good
	moveq #0, d0
done
	movem.l (sp)+, d3-d4/a0-a2
	tst.l d0
	rts
	.bend  ; openChildListing

; A0=State,D1=emitting file,D2=physical origin,D3=line. Establish direct
; streaming location before frontend preparation. D0/CCR=0; others preserved.
physical	.block
	move.l d1, State.File(a0)
	move.l d2, State.Origin(a0)
	move.l d3, State.Line(a0)
	moveq #0, d0
	rts
	.bend  ; physical

; A0=State,A1=immutable sink.Span. D0/CCR=status; others kept.
; Replay into the actual frontend/record owner; physical origins stay in the sink.
span	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	clr.l State.AuthoredTail(a6)
	move.l sink.Span.Start(a1), State.Cursor+Cursor.Start(a6)
	move.l sink.Span.Start(a1), State.Cursor+Cursor.Offset(a6)
	move.l sink.Span.End(a1), State.Cursor+Cursor.End(a6)
	move.l sink.Span.File(a1), State.File(a6)
	move.l sink.Span.File(a1), State.Origin(a6)
	move.l State.File(a6), d1
	bsr.w location
	bne.w bad
	move.l State.Cursor+Cursor.Start(a6), d1
	bsr.w locate
	bne.w bad
	tst.l capture.Region.Derived(a0)
	beq.w replay
	movea.l a6, a0
	move.l State.File(a6), d1
	bsr.w location
	bne.w bad
	bsr.w stem
	beq.w bad
	movea.l State.Front(a6), a0
	jsr frontend.beginFileDerived
	bne.w bad
	tst.l frontend.Frame.Used(a0)
	beq.w replay
	bsr.w appendFront
	bne.w bad
replay
	tst.l State.Listing(a6)
	beq.w replayBody
	bsr.w listingBeforeSpan
	bne.w bad
replayBody
	clr.l State.Floor(a6)
	movea.l State.Front(a6), a0
	clr.w frontend.Frame.SourceOwned(a0)
	movea.l a6, a0
	bsr.w slice
	bne.w bad
	tst.l State.Listing(a6)
	beq.w endDerivation
	bsr.w listingAfterSpan
	bne.w bad
endDerivation
	movea.l State.Front(a6), a0
	jsr frontend.endFileDerived
	bne.w bad
	tst.l frontend.Frame.Used(a0)
	beq.w endFile
	bsr.w appendFront
	bne.w bad
endFile
	movea.l State.Front(a6), a0
	moveq #0, d0
	jsr frontend.endFile
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; span

	.priv
	.include "replay_template_listing.i"
	.include "replay_structured.i"

; A6=replay,A3=pinned capture,A0=frontend,D5=global capture offset.
; Return D4=signed listing context handle or zero if provenance is absent.
; Preserve A0 for physical display publication.
authoredContext	.block
	moveq #0, d4
	tst.w frontend.Frame.SourceOwned(a0)
	bne.w acquired
	btst #capture.LISTING_NO_COUNT_BIT, capture.Record.SourceFlags(a3)
	bne.w good
	tst.w frontend.Frame.OmitListingRow(a0)
	beq.w authored
	tst.l State.AuthoredTail(a6)
	beq.w good
authored
	; Use visit state before replay: the final closer restores its parent depth.
	btst #capture.LISTING_NO_COUNT_BIT, d7
	beq.w new
	bsr.w priorContext
	tst.l d4
	bne.w good
new
	bra.w captureContext
acquired
	move.l State.Slice(a6), d4
	beq.w good
	movem.l d1/a0, -(sp)
	move.l d4, d1
	move.l State.Line(a6), d4
	movea.l State.Listing(a6), a0
	jsr listing.sliceContext
	movem.l (sp)+, d1/a0
good
	moveq #0, d0
	rts
	.bend  ; authoredContext

; An authored include site may own no printed row. Keep its context index
; without changing the caller's saved listing state.
appendCreditContext	.block
	move.l d4, -(sp)
	bsr.w captureContext
	move.l (sp)+, d4
	tst.l d0
	rts
	.bend  ; appendCreditContext

; A6=replay,D5=global capture offset. D4=index or zero. Ordinary
; forward replay appends directly; only materialized visits look back.
priorContext	.block
	movem.l a0-a1, -(sp)
	movea.l State.Listing(a6), a0
	move.l listing.State.Context+memory.Block.Used(a0), d4
	beq.w done
	movea.l listing.State.Context+memory.Block.Pointer(a0), a1
	adda.l d4, a1
next
	cmpi.l #listing.PHYSICAL_CONTEXT_KEY, listing.Context.RecordKey-listing.CONTEXT_BYTES(a1)
	bne.w previous
	cmp.l listing.Context.CaptureOffset-listing.CONTEXT_BYTES(a1), d5
	beq.w found
previous
	suba.w #listing.CONTEXT_BYTES, a1
	subi.l #listing.CONTEXT_BYTES, d4
	bne.w next
	bra.w done
found
	lsr.l #listing.CONTEXT_SHIFT, d4
done
	movem.l (sp)+, a0-a1
	rts
	.bend  ; priorContext

; A6=State,A3=pinned capture,D5=global capture offset. Index the leased
; exact spelling. D0/CCR=status,D4=index; all other registers preserved.
captureContext	.block
	movem.l d1/a0-a1, -(sp)
	bsr.w captureSpelling
	bne.w done
	move.l d5, d1
	movea.l State.Listing(a6), a0
	jsr listing.appendContext
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; captureContext

; A6=State,A3=validated pinned capture,A0=successful frontend replay,
; D4=authored context index or zero. Match a physical row to the batch drain is about to publish. Template calls
; and definitions supply their own row sequence. D0/CCR=status.
appendListing	.block
	tst.w frontend.Frame.SourcePending(a0)
	bne.w good
	tst.w frontend.Frame.OmitListingRow(a0)
	bne.w good
	btst #capture.LISTING_HIDDEN_INCLUDE_BIT, capture.Record.SourceFlags(a3)
	bne.w good
	bsr.w listingRange
	bne.w done
	movea.l State.Front(a6), a0
	move.l frontend.Frame.HiddenListingRow(a0), d0
	bne.w appendHiddenListing
	bra.w appendCapturedListing
good
	moveq #0, d0
done
	rts
	.bend  ; appendListing

; A6=replay, D0=hidden authored count, D2/D3=prepared range.
; Hidden publications may carry private prepared bytes or only source count.
appendHiddenListing	.block
	bsr.w countHiddenListing
	bne.w done
	cmp.l d2, d3
	beq.w done
	movea.l State.Listing(a6), a0
	jmp listing.appendInvisible
done
	tst.l d0
	rts
	.bend  ; appendHiddenListing

; D0=authored line count (negative hides without credit), A6=replay.
; D0/CCR=status,A0 scratch.
countHiddenListing	.block
	tst.l d0
	bmi.w good
	movea.l State.Listing(a6), a0
	add.l d0, listing.State.SourceCount(a0)
	bcs.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; countHiddenListing

; A6=replay,A0=frontend. D2/D3=prepared range of the next publication.
; D0/CCR=status,A0 scratch.
listingRange	.block
	move.l frontend.Frame.Used(a0), d3
	movea.l State.Sink(a6), a0
	movea.l sink.State.Records(a0), a0
	move.l memory.Block.Used(a0), d2
	add.l d2, d3
	bcs.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; listingRange

; A6=State,A3=pinned capture,D2/D3=record interval,D4=context index.
; D0/CCR=status. Reuse stored text for attributed rows.
appendCapturedListing	.block
	tst.l d4
	beq.w uncaptured
	moveq #0, d1
	move.w capture.Record.Line(a3), d1
	movea.l State.Listing(a6), a0
	jmp listing.appendWithContext
uncaptured
	bsr.w captureSpelling
	bne.w done
	moveq #0, d1
	move.w capture.Record.Line(a3), d1
	movea.l State.Listing(a6), a0
	jmp listing.append
done
	rts
	.bend  ; appendCapturedListing

; A3=pinned capture. D0=exact spelling size, A1=borrow on success.
; CCR alone signals a partial spelling; D1/A0 scratch.
captureSpelling	.block
	movea.l a3, a1
	jsr capture.spellingView
	tst.l d1
	bne.w bad
	cmp.l capture.Record.SourceBytes(a3), d0
	bne.w bad
	movea.l a0, a1
	rts
bad
	moveq #1, d0
	rts
	.bend  ; captureSpelling

; The graph starts its entry span at the explicit module declaration.
; Preserve leading physical trivia without replaying it as semantic input.
listingBeforeSpan	.block
	cmpi.l #1, State.File(a6)  ; entry file is the first scheduled physical source
	bne.w good
	tst.l State.ListingTail(a6)
	bne.w good
	move.l State.Cursor+Cursor.Start(a6), d6
	move.l d6, d1
	bsr.w locate
	bne.w done
	move.l capture.Region.Base(a0), d5
	bra.w appendTrivia
good
	moveq #0, d0
done
	rts
	.bend  ; listingBeforeSpan

; Finish the entry span through the first nontrivia physical row or region end.
; The largest completed span boundary prevents repeated trivia publication.
listingAfterSpan	.block
	cmpi.l #1, State.File(a6)
	bne.w good
	move.l State.Cursor+Cursor.End(a6), d5
	cmp.l State.ListingTail(a6), d5
	bls.w good
	move.l d5, State.ListingTail(a6)
	move.l State.Cursor+Cursor.Start(a6), d1
	bsr.w locate
	bne.w done
	move.l capture.Region.End(a0), d6
	bra.w appendTrivia
good
	moveq #0, d0
done
	rts
	.bend  ; listingAfterSpan

; A6=State. Consume the source control's zero-visit physical extent after
; replay publishes its opener. No display rows or count are produced here.
; D0/CCR=status; other registers preserved.
appendSkippedContext	.block
	movem.l d1-d7/a0-a3, -(sp)
	lea State.Control(a6), a0
	move.l control.State.SkippedContextEnd(a0), d6
	beq.w good
	move.l control.State.SkippedContextStart(a0), d5
	clr.l control.State.SkippedContextEnd(a0)
	moveq #1, d4
	movea.l State.Front(a6), a0
	tst.w frontend.Frame.SourceIteration(a0)
	beq.w publish
	moveq #2, d4  ; an enclosing materialized loop may revisit this extent
publish
	bsr.w appendPhysicalRange
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; appendSkippedContext

; A6=State,D5/D6=bounded capture offsets. Publish only blank/comment records
; belonging to the entry physical origin. D0/CCR=status; D1-D3,D5,D7/A0-A3 scratch.
appendTrivia	.block
	move.l d4, -(sp)
	moveq #0, d4
	bsr.w appendPhysicalRange
	move.l (sp)+, d4
	tst.l d0
	rts
	.bend  ; appendTrivia

; Same inputs and clobbers as appendTrivia. D4=0 for entry trivia,
; 1 for context only, 2 for context only with materialized visit reuse.
appendPhysicalRange	.block
next
	cmp.l d6, d5
	beq.w good
	bhi.w bad
	move.l d5, d1
	bsr.w locate
	bne.w bad
	bsr.w acquire
	bne.w bad
	jsr capture.resolve
	bne.w unpin
	movea.l a1, a3
	move.l d5, d7
	add.l capture.Record.Bytes(a3), d7
	bcs.w invalid
	cmp.l d6, d7
	bhi.w invalid
	tst.l d4
	bne.w skipped
	move.l State.File(a6), d2
	cmp.l capture.Record.Origin(a3), d2
	bne.w stop
	btst #capture.LISTING_INCLUDE_CREDIT_BIT, capture.Record.SourceFlags(a3)
	beq.w triviaRow
	btst #capture.LISTING_NO_COUNT_BIT, capture.Record.SourceFlags(a3)
	bne.w unpin
	move.l #1, State.AuthoredTail(a6)
	bsr.w appendCreditContext
	bne.w unpin
	moveq #1, d0
	bsr.w countHiddenListing
	bra.w unpin
triviaRow
	tst.b capture.Record.Count(a3)
	bne.w stop
	movea.l State.Sink(a6), a0
	movea.l sink.State.Records(a0), a0
	move.l memory.Block.Used(a0), d2
	move.l d2, d3
	move.l d4, -(sp)
	bsr.w captureContext
	bne.w checkedTrivia
	bsr.w appendCapturedListing
checkedTrivia
	move.l (sp)+, d4
	tst.l d0
	bra.w unpin
skipped
	btst #capture.LISTING_NO_COUNT_BIT, capture.Record.SourceFlags(a3)
	bne.w skip
	cmpi.l #2, d4
	bne.w contextOnly
	move.l d4, -(sp)
	bsr.w priorContext
	tst.l d4
	beq.w noContext
	move.l (sp)+, d4
	bra.w skip
noContext
	move.l (sp)+, d4
contextOnly
	bsr.w appendCreditContext
	bra.w unpin
skip
	moveq #0, d0
unpin
	move.l d5, d1
	bsr.w releaseView
	tst.l d0
	bne.w bad
	move.l d7, d5
	bra.w next
invalid
	moveq #1, d0
	bra.w unpin
stop
	move.l d5, d1
	bsr.w releaseView
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; appendPhysicalRange

; A6=State,A0=frontend publication, possibly only hidden listing count.
; A generated line number distinguishes rows already handled by appendListing.
; D0/CCR=status.
appendFront	.block
	tst.l State.Listing(a6)
	beq.w append
	movem.l d2-d4/a0, -(sp)
	bsr.w listingRange
	bne.w checked
	bsr.w appendWarningAnchors
	bne.w checked
	movea.l State.Front(a6), a0
	jsr frontend.listingView
	tst.l d1
	beq.w noRow
	tst.l frontend.Frame.HiddenListingRow(a0)
	beq.w generated
	jsr frontend.listingSuppressed
	bne.w hiddenUncounted
	move.l frontend.Frame.HiddenListingRow(a0), d0
	bra.w hidden
hiddenUncounted
	moveq #-1, d0
hidden
	bsr.w appendHiddenListing
	bra.w checked
generated
	bsr.w appendGeneratedListing
	bne.w checked
	movea.l State.Front(a6), a0
	tst.w frontend.Frame.SourceIteration(a0)
	bne.w generatedUncounted
	jsr frontend.listingSuppressed
	beq.w noRow
generatedUncounted
	movea.l State.Listing(a6), a0
	subq.l #1, listing.State.SourceCount(a0)  ; replayed or runtime expansion
	bra.w noRow
noRow
	moveq #0, d0
checked
	movem.l (sp)+, d2-d4/a0
	bne.w failed
append
	tst.l frontend.Frame.Used(a0)
	beq.w good
	movea.l a0, a1
	move.l State.Origin(a6), d1
	movea.l State.Sink(a6), a0
	jmp sink.append
good
	moveq #0, d0
failed
	rts
	.bend  ; appendFront

; A6=replay,D2=start of the next prepared interval. Keep the numeric anchor
; after the frontend releases its borrowed spelling and token positions.
appendWarningAnchors	.block
	movem.l d1/d3/a0-a2, -(sp)
	movea.l State.Front(a6), a0
	jsr frontend.listingAnchors
	move.l d0, d3
	beq.w done
	movea.l a1, a2
	movea.l State.Listing(a6), a0
next
	moveq #0, d0
	move.w (a2)+, d0
	add.l d2, d0
	moveq #0, d1
	move.w (a2)+, d1
	jsr listing.appendAnchor
	bne.w done
	subq.l #1, d3
	bne.w next
done
	movem.l (sp)+, d1/d3/a0-a2
	tst.l d0
	rts
	.bend  ; appendWarningAnchors

; A6=replay,A0=front,A1=generated spelling,D0=bytes,D1=line,D2/D3=range.
; Pre-cutoff template output contributes authored context. Generated
; runtime visits retain only their original display text.
appendGeneratedListing	.block
	move.l d0, -(sp)
	bsr.w appendGeneratedAuthoredContext
	bne.w authoredFailed
	tst.l d4
	bne.w taggedAuthored
	move.l (sp)+, d0
	tst.l State.AuthoredTail(a6)
	bne.w displayOnly
	tst.w frontend.Frame.SourceOwned(a0)
	bne.w displayOnly
	tst.w frontend.Frame.SourceIteration(a0)
	bne.w displayOnly
	move.l d0, -(sp)
	jsr frontend.listingSuppressed
	beq.w authored
	move.l (sp)+, d0
	bra.w displayOnly
authored
	move.l (sp)+, d0
	movem.l d1/d4, -(sp)
	moveq #-1, d1  ; no physical capture offset for expansion text
	movea.l State.Listing(a6), a0
	jsr listing.appendContext
	bne.w checked
	move.l (sp), d1
	jsr listing.appendWithContext
checked
	movem.l (sp)+, d1/d4
	rts
authoredFailed
	addq.l #4, sp
	moveq #1, d0
	rts
taggedAuthored
	move.l (sp)+, d0
	movea.l State.Listing(a6), a0
	jmp listing.appendWithContext
displayOnly
	movem.l d0-d3, -(sp)
	jsr frontend.listingRecord
	movea.l State.Listing(a6), a0
	jsr listing.generatedContext
	movem.l (sp)+, d0-d3
	tst.l d4
	beq.w uncaptured
	jmp listing.appendWithContext
uncaptured
	jmp listing.append
	.bend  ; appendGeneratedListing

; A6=replay,A0=frontend. Retain the spelling of the current authored
; template row once. D0/CCR=status,D4=positive context, or zero if absent.
; No acquisition, row output, or source count effects. Other registers kept.
appendGeneratedAuthoredContext	.block
	movem.l d1-d3/d5/a0-a2, -(sp)
	movea.l a0, a2
	moveq #0, d4
	move.l State.Listing(a6), d0
	beq.w absent
	jsr frontend.listingRecord
	movea.l State.Listing(a6), a0
	jsr listing.authoredOccurrence
	beq.w absent
	move.l d1, d5
	movea.l a2, a0
	jsr frontend.listingView
	tst.l d1
	beq.w absent
	move.l d5, d1
	moveq #0, d3
	move.w frontend.Frame.SourceIteration(a2), d3
	movea.l State.Listing(a6), a0
	jsr listing.appendAuthoredGenerated
	bra.w done
absent
	moveq #0, d4
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/d5/a0-a2
	tst.l d0
	rts
	.bend  ; appendGeneratedAuthoredContext

; A6=State,D1=offset. D0/CCR=status,A0=region; other registers kept.
locate	.block
	move.l d2, -(sp)
	movea.l State.Captures(a6), a0
	move.l State.File(a6), d2
	jsr captures.locate
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; locate
; A6=State,A0=region,D1=offset. Same outputs as captures.acquire.
acquire	.block
	move.l a1, -(sp)
	movea.l a0, a1
	movea.l State.Captures(a6), a0
	jsr captures.acquire
	movea.l (sp)+, a1
	rts
	.bend  ; acquire
; A6=State,D1=original offset. Preserve all registers and original CCR/status.
releaseView	.block
	move.w ccr, -(sp)
	move.l a0, -(sp)
	movea.l State.Captures(a6), a0
	jsr captures.releaseView
	movea.l (sp)+, a0
	move.w (sp)+, ccr
	rts
	.bend  ; releaseView
; A1=bounded origin path,A6=State. D0/CCR=basename length,A1=name;
; digit-leading names borrow Peek until the next preview. Others preserved.
stem	.block
	movem.l d1-d2/a0/a2-a3, -(sp)
	movea.l a1, a0
	movea.l a0, a2
	suba.l a3, a3
	moveq #0, d1
scanStem
	cmpi.w #PATH_BYTES, d1
	bhs.w stemBad
	moveq #0, d2
	move.b (a0)+, d2
	beq.w stemEnd
	cmpi.b #'/', d2
	beq.w separator
	cmpi.b #':', d2
	beq.w separator
	cmpi.b #'.', d2
	bne.w stemNext
	movea.l a0, a3
	subq.l #1, a3
	bra.w stemNext
separator
	movea.l a0, a2
	suba.l a3, a3
stemNext
	addq.w #1, d1
	bra.w scanStem
stemEnd
	move.l a3, d0
	beq.w stemBad
	move.l a2, d2
	sub.l d2, d0
	ble.w stemBad
	movea.l a2, a1
	cmpi.b #'0', (a1)
	blo.w stemDone
	cmpi.b #'9', (a1)
	bhi.w stemDone
	lea State.Peek(a6), a0
	movea.l a0, a1
	move.b #'_', (a0)+
	move.l d0, d1
copyStem
	move.b (a2)+, (a0)+
	subq.l #1, d1
	bne.w copyStem
	clr.b (a0)
	addq.l #1, d0
	bra.w stemDone
stemBad
	moveq #0, d0
stemDone
	movem.l (sp)+, d1-d2/a0/a2-a3
	tst.l d0
	rts
	.bend  ; stem
	.endsection
	.endmodule
