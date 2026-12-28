; @opforge-owner: opforge.assembler.source.acquisition
	.priv
Selection	.struct
Replay	.long ? ; callback-local borrowed owner, never stored in acquisition.State
Start	.long ?
End	.long ?
Region	.long ?
ParentDepth	.long ?
Status	.long ?
Entered	.long ?
Slice	.long ?
Spec	.res FILE_SPEC_BYTES
	.endstruct
SELECTION_BYTES = Selection.Spec+FILE_SPEC_BYTES
	.pub
; replay.Materialize ABI: A0=actual replay.State,A1=Acquisition State.
; D0/CCR=status; other registers kept. Physical acquisition never changes replay
; identity. Only a failed acquisition copies its diagnostic location out. After
; read success, replay.child owns semantic suspension; retire only after its
; successful acknowledgement and restoration of the physical parent reader.
materialize	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a6
	suba.l #SELECTION_BYTES, sp
	movea.l sp, a4
	move.l a0, Selection.Replay(a4)
	clr.l Selection.Entered(a4)
	move.l State.Captures+captures.State.Current(a6), Selection.Region(a4)
	move.l State.Depth(a6), Selection.ParentDepth(a4)
	move.l #abi.FILE_ACTION_SOURCE, State.Lookup+Lookup.Kind(a6)
	move.l replay.State.File(a0), State.Lookup+Lookup.Owner(a6)
	move.l replay.State.PendingOrigin(a0), State.Lookup+Lookup.Author(a6)
	move.l replay.State.PendingSearch(a0), State.Lookup+Lookup.Search(a6)
	move.l replay.State.Origin(a0), State.Lookup+Lookup.Active(a6)
	lea replay.State.PendingName(a0), a1
	move.l a1, State.Lookup+Lookup.Name(a6)
	bsr.w find
	tst.l d0
	bne.w failed
	move.l State.Lookup+Lookup.Active(a6), d3
	bsr.w pushReader
	bne.w failed
	lea State.Selected(a6), a0
	move.l a0, Selection.Spec+FileSpec.Path(a4)
	move.l State.Lookup+Lookup.Owner(a6), Selection.Spec+FileSpec.Owner(a4)
	clr.l Selection.Spec+FileSpec.Origin(a4)
	clr.l Selection.Spec+FileSpec.Derived(a4)
	movea.l Selection.Replay(a4), a0
	movea.l replay.State.Front(a0), a5
	move.w frontend.Frame.RootFile(a5), Selection.Spec+FileSpec.RootFile(a4)
	move.w #BODY, Selection.Spec+FileSpec.Policy(a4)
	move.l a4, -(sp)
	lea Selection.Spec(a4), a4
	bsr.w constructReader
	movea.l (sp)+, a4
	bne.w acquiredFailure
	move.l #1, Selection.Entered(a4)
	move.l State.OpenHandle(a6), State.Current+Reader.Stream+lines.State.Handle(a6)
	clr.l State.OpenHandle(a6)
	movea.l a5, a0
	jsr frontend.activate
	bne.w acquiredFailure
	bsr.w retainOrigin
	bne.w acquiredFailure
	move.l State.Captures+captures.State.Bytes(a6), Selection.Start(a4)
	lea State.Captures(a6), a0
	move.l State.Current+Reader.Owner(a6), d1
	moveq #0, d2
	jsr captures.newRegion
	.CAPTURE_LIFE_REGION State.Captures+captures.State.Current(a6), State.Current+Reader.Owner(a6)
	bne.w acquiredFailure
	movea.l Selection.Replay(a4), a0
	move.l State.Current+Reader.Origin(a6), d3
	jsr replay.openChildListing
	bne.w acquiredFailure
	move.l d1, Selection.Slice(a4)
	tst.l d2
	beq.w readChild
	move.l replay.State.Listing(a0), State.Current+Reader.Listing(a6)
	move.l d1, State.Current+Reader.ListingSlice(a6)
readChild
	; A selected child executes after physical acquisition. Its caller's
	; imports live in the active scope, independent of the last reader.
	clr.l State.AutoImported(a6)
	move.l State.Depth(a6), d6
	bsr.w readPhysical
	bne.w acquiredFailure
	move.l State.Captures+captures.State.Bytes(a6), Selection.End(a4)
	movea.l Selection.Replay(a4), a0
	move.l Selection.Start(a4), d1
	move.l Selection.End(a4), d2
	move.l Selection.Slice(a4), d3
	jsr replay.child
	move.l d0, Selection.Status(a4)
	bsr.w publishResult
	bsr.w popReader
	tst.l Selection.Status(a4)
	bne.w restoreRegion
	tst.l d0
	bne.w saveFailure
	tst.l State.Settings+Request.RetireChildren(a6)
	beq.w restoreRegion
	move.l Selection.Start(a4), d1
	move.l Selection.End(a4), d2
	cmp.l d1, d2
	beq.w restoreRegion
	lea State.Captures(a6), a0
	jsr captures.retire
	bra.w saveFailure
acquiredFailure
	move.l d0, Selection.Status(a4)
	bsr.w publishResult
	tst.l Selection.Entered(a4)
	beq.w acquisitionClosed
	; This is the only location copy-out: caller owner remains the emitter.
	movea.l Selection.Replay(a4), a0
	move.l replay.State.File(a0), d1
	move.l State.Current+Reader.Origin(a6), d2
	move.l State.Current+Reader.Line(a6), d3
	jsr replay.physical
acquisitionClosed
	bsr.w closePending
	bsr.w closeCurrent
	bsr.w popReader
	bra.w restoreRegion
failed
	move.l d0, Selection.Status(a4)
	bsr.w publishResult
	bsr.w closePending
	bra.w done
saveFailure
	move.l d0, Selection.Status(a4)
restoreRegion
	lea State.Captures(a6), a0
	move.l Selection.Region(a4), d1
	jsr captures.select
	tst.l Selection.Status(a4)
	bne.w done
	move.l d0, Selection.Status(a4)
done
	move.l Selection.Status(a4), d0
	adda.l #SELECTION_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; materialize

; replay.Binary ABI: A0=actual Front,A1=PRVM-selected plan,A2=Acquisition State.
; D0/CCR=status; others kept. Author is the selected operand origin. Emit through
; that Front's actual replay context. Own/close the asset handle on every path.
binary	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a2, a6
	movea.l a0, a5
	suba.l #filedata.FRAME_BYTES, sp
	movea.l sp, a4
	move.l State.Settings+Request.Dos(a6), filedata.Frame.Dos(a4)
	clr.l filedata.Frame.Handle(a4)
	move.l frontend.Frame.Output(a5), filedata.Frame.Record(a4)
	move.l abi.PRVM_FILE_PREFIX_BYTES(a1), filedata.Frame.PrefixBytes(a4)
	movea.l frontend.Frame.Package(a5), a0
	move.w package.Header.ByteDirective(a0), filedata.Frame.ByteName(a4)
	clr.w filedata.Frame.Reserved(a4)
	move.l #appendData, filedata.Frame.Callback(a4)
	move.l a5, filedata.Frame.Context(a4)
	clr.l filedata.Frame.Spool(a4)
	; A private module can outlive this run. Keep its bytes self-contained.
	cmpa.l State.Settings+Request.AssetFront(a6), a5
	bne.w ready
	move.l State.Settings+Request.AssetBacking(a6), filedata.Frame.Directory(a4)
	beq.w ready
	lea State.Assets(a6), a0
	move.l a0, filedata.Frame.Spool(a4)
ready
	movea.l a5, a0
	bsr.w nameFromPlan
	bne.w done
	movea.l frontend.Frame.SourceContext(a5), a0
	cmpa.l #0, a0
	beq.w bad
	move.l #abi.FILE_ACTION_BINARY, State.Lookup+Lookup.Kind(a6)
	move.l replay.State.File(a0), State.Lookup+Lookup.Owner(a6)
	move.l replay.State.Origin(a0), State.Lookup+Lookup.Active(a6)
	move.l frontend.Frame.FileOrigin(a5), State.Lookup+Lookup.Author(a6)
	move.l frontend.Frame.FileSearch(a5), State.Lookup+Lookup.Search(a6)
	lea State.Name(a6), a0
	move.l a0, State.Lookup+Lookup.Name(a6)
	bsr.w find
	tst.l d0
	bne.w bad
	move.l State.OpenHandle(a6), filedata.Frame.Handle(a4)
	clr.l State.OpenHandle(a6)
	lea State.Selected(a6), a0
	bsr.w keepInput
	bne.w close
	move.l State.Lookup+Lookup.Owner(a6), d1
	bsr.w notifyAcquired
	movea.l a4, a0
	jsr filedata.stream
close
	move.l d0, d7
	move.l filedata.Frame.Handle(a4), d1
	clr.l filedata.Frame.Handle(a4)
	bsr.w closeHandle
	move.l d0, d6
	move.l d7, d0
	bne.w done
	tst.l d6
	beq.w ioFailed
	move.l d7, d0
	bra.w done
ioFailed
	moveq #IO_FAILED, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	adda.l #filedata.FRAME_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; binary

; A0=State, A1=live, admitted source journal Block. An incremental hit can
; bypass binary replay. Keep the approved inputs through object preflight,
; excluding archive presence probes. D0/CCR=status, other registers kept.
keepJournalInputs	.block
	movem.l d1-d2/a0-a2/a6, -(sp)
	movea.l a0, a6
	movea.l memory.Block.Pointer(a1), a2
	move.l memory.Block.Used(a1), d2
next
	moveq #OK, d0
	tst.l d2
	beq.w done
	moveq #INVALID, d0
	subi.l #cfg.SOURCE_BYTES, d2
	bcs.w done
	tst.l cfg.Source.Guard(a2)
	bne.w advance
	lea cfg.Source.Path(a2), a0
	bsr.w keepInput
	bne.w done
advance
	adda.w #cfg.SOURCE_BYTES, a2
	bra.w next
done
	movem.l (sp)+, d1-d2/a0-a2/a6
	tst.l d0
	rts
	.bend  ; keepJournalInputs

	.priv
; A0=resolved path, A6=State. Preserve the name even when caching is
; disabled. No origin IDs are allocated. D0/CCR=status, other registers kept.
keepInput	.block
	movem.l d1/a0-a2, -(sp)
	movea.l a0, a1
	lea State.AssetPaths(a6), a0
	move.l memory.Block.Used(a0), d1
	move.l d1, d0
	addi.l #PATH_BYTES, d0
	jsr memory.reserve
	bne.w allocation
	movea.l memory.Block.Pointer(a0), a2
	adda.l d1, a2
	move.w #PATH_BYTES-1, d0
copy
	move.b (a1)+, (a2)+
	beq.w saved
	dbra d0, copy
	moveq #INVALID, d0
	bra.w done
saved
	move.l a2, d1
	sub.l memory.Block.Pointer(a0), d1
	move.l d1, memory.Block.Used(a0)
	moveq #OK, d0
	bra.w done
allocation
	moveq #ALLOCATION_FAILED, d0
done
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; keepInput
	.pub
; A0=frontend,A1=relative name,A2=result,A3=acquisition,D1=optional producer.
; Borrow the author-directory and include-root policy of binary includes.
libraryPath	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d0, d7
	move.l d1, d6
	movea.l a3, a6
	movea.l a2, a4
	move.l a1, State.Lookup+Lookup.Name(a6)
	move.l #abi.FILE_ACTION_BINARY, State.Lookup+Lookup.Kind(a6)
	move.l frontend.Frame.Origin(a0), State.Lookup+Lookup.Author(a6)
	movea.l frontend.Frame.SourceContext(a0), a0
	move.l replay.State.Origin(a0), State.Lookup+Lookup.Active(a6)
	move.l replay.State.File(a0), State.Lookup+Lookup.Owner(a6)
	bsr.w find
	beq.w found
	cmpi.l #1, d0
	bne.w done
	tst.l d6
	beq.w done
	bsr.w queueArchive
	moveq #1, d0
	bra.w done
found
	move.l State.OpenHandle(a6), d1
	clr.l State.OpenHandle(a6)
	bsr.w closeHandle
	tst.l d0
	beq.w bad
	lea State.Selected(a6), a0
	movea.l a4, a1
	bsr.w copyPath
	bne.w done
	move.l State.Lookup+Lookup.Owner(a6), d1
	lea State.Selected(a6), a0
	move.l d7, d2
	tst.l State.Lookup+Lookup.Fallback(a6)
	beq.w notify
	; A search-root choice can be shadowed; retain normal acquisition guards.
	moveq #source.SOURCE_CONTENT, d2
notify
	bsr.w notifyInput
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; libraryPath

	.priv
; Only a miss reaches here. Snapshot the ordinary, authorized lookup paths
; before replacing the lookup name by the producer source.
queueArchive	.block
	move.l State.Settings+Request.ArchivePending(a6), d0
	beq.w done
	movea.l d0, a5
	tst.b archiveBuild.Dependency.Source(a5)
	bne.w done
	move.l State.Settings+Request.RootCount(a6), d0
	addq.l #1, d0
	lsl.l #8, d0
	movea.l a5, a0
	jsr memory.reserveExact
	bne.w done
	clr.l memory.Block.Used(a5)
	move.l a5, State.Lookup+Lookup.Candidates(a6)
	bsr.w find
	clr.l State.Lookup+Lookup.Candidates(a6)
	tst.l memory.Block.Used(a5)
	beq.w abandon
	move.l d6, State.Lookup+Lookup.Name(a6)
	bsr.w find
	bne.w abandon
	move.l State.OpenHandle(a6), d1
	clr.l State.OpenHandle(a6)
	bsr.w closeHandle
	tst.l d0
	beq.w abandon
	lea State.Selected(a6), a0
	lea archiveBuild.Dependency.Source(a5), a1
	bsr.w copyPath
	beq.w done
abandon
	movea.l a5, a0
	jsr archiveBuild.release
done
	rts
	.bend  ; queueArchive

	.pub
; A0=namespace request,A1=acquisition. The physical owner supplies DOS.
visitLibraryNamespace	.block
	move.l State.Settings+Request.Dos(a1), libraryNamespace.Request.Dos(a0)
	jmp libraryNamespace.visit
	.bend  ; visitLibraryNamespace
	.priv
; file_data callback borrows only its actual Front and that Front's sink. No
; acquisition state retains either owner or a record pointer after this call.
appendData	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a5
	movea.l a0, a2
	movea.l a5, a0
	movea.l a2, a1
	jsr frontend.data
	bne.w done
	movea.l frontend.Frame.SourceContext(a5), a6
	movea.l a5, a1
	move.l replay.State.Origin(a6), d1
	movea.l replay.State.Sink(a6), a0
	jsr sink.append
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; appendData

; A6=State. Static pending requests use the physical owner/current source,
; independent of any semantic replay or template definition context.
enterStatic	.block
	movem.l d1-d7/a0-a5, -(sp)
	suba.l #FILE_SPEC_BYTES, sp
	movea.l sp, a4
	move.l #abi.FILE_ACTION_SOURCE, State.Lookup+Lookup.Kind(a6)
	move.l State.Current+Reader.Owner(a6), State.Lookup+Lookup.Owner(a6)
	move.l State.PendingAuthor(a6), State.Lookup+Lookup.Author(a6)
	move.l State.Current+Reader.Origin(a6), State.Lookup+Lookup.Active(a6)
	movea.l State.Captures+captures.State.Line+memory.Block.Pointer(a6), a0
	btst #capture.UNIQUE_BIT, capture.Record.SourceFlags(a0)
	beq.w request
	move.l #paths.SEARCH_UNIQUE, State.Lookup+Lookup.Search(a6)
request
	lea State.PendingName(a6), a0
	move.l a0, State.Lookup+Lookup.Name(a6)
	bsr.w find
	tst.l d0
	bne.w bad
	lea State.Selected(a6), a0
	move.l a0, FileSpec.Path(a4)
	move.l State.Current+Reader.Owner(a6), FileSpec.Owner(a4)
	clr.l FileSpec.Origin(a4)
	move.l State.Current+Reader.Derived(a6), FileSpec.Derived(a4)
	move.w State.Current+Reader.RootFile(a6), FileSpec.RootFile(a4)
	move.w #CONFIGURE_RECORDS, FileSpec.Policy(a4)
	movea.l State.Current+Reader.Front(a6), a5
	move.l State.Current+Reader.ListingFlags(a6), d7
	tst.w State.Scanner+Scanner.ListingIncludeSeen(a6)
	beq.w listingChildReady
	moveq #capture.LISTING_NO_COUNT, d7
listingChildReady
	move.l State.Lookup+Lookup.Active(a6), d3
	bsr.w pushReader
	bne.w bad
	bsr.w constructReader
	bne.w bad
	move.l d7, State.Current+Reader.ListingFlags(a6)
	move.l State.OpenHandle(a6), State.Current+Reader.Stream+lines.State.Handle(a6)
	clr.l State.OpenHandle(a6)
	bsr.w retainOrigin
	bra.w done
bad
	moveq #INVALID, d0
done
	adda.l #FILE_SPEC_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; enterStatic
