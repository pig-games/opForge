; @opforge-owner: opforge.assembler.source.acquisition
; A4=FileSpec,A5=actual Front,A6=State. D0/CCR=status; others except A0-A3 kept.
constructReader	.block
	move.l FileSpec.Owner(a4), d0
	beq.w bad
	cmp.l State.Settings+Request.OriginSeed(a6), d0
	bhi.w bad
	cmpi.w #BODY, FileSpec.Policy(a4)
	bhi.w bad
	cmpi.w #1, FileSpec.RootFile(a4)
	bhi.w bad
	tst.w FileSpec.Policy(a4)
	bne.w policyReady
	tst.l State.Settings+Request.Configuration(a6)
	beq.w bad
policyReady
	move.l d0, State.Current+Reader.Owner(a6)
	movea.l FileSpec.Path(a4), a0
	lea State.Current+Reader.Path(a6), a1
	bsr.w copyPath
	bne.w bad
	move.l FileSpec.Origin(a4), d0
	bne.w explicit
	cmpi.w #BODY, FileSpec.Policy(a4)
	bne.w allocateOrigin
	bsr.w bodyOrigin
	tst.l d0
	bne.w identity
allocateOrigin
	bsr.w nextOrigin
	tst.l d0
	beq.w bad
	bra.w identity
explicit
	cmp.l State.Settings+Request.OriginSeed(a6), d0
	bhi.w bad
identity
	move.l d0, State.Current+Reader.Origin(a6)
	move.l d0, State.Current+Reader.ActiveOrigin(a6)
	clr.l State.Current+Reader.ListingFlags(a6)
	clr.l State.Current+Reader.Listing(a6)
	clr.l State.Current+Reader.ListingSlice(a6)
	clr.l State.Current+Reader.DefineDepth(a6)
	move.w State.Settings+Request.Syntax(a6), State.Current+Reader.Syntax(a6)
	clr.w State.Current+Reader.HeaderState(a6)
	lea State.Current+Reader.Profile(a6), a0
	move.w #translation.STATE_BYTES/4-1, d0
clearProfile
	clr.l (a0)+
	dbra d0, clearProfile
	clr.l State.Current+Reader.Review(a6)
	move.l #1, State.Current+Reader.Line(a6)
	move.l FileSpec.Derived(a4), State.Current+Reader.Derived(a6)
	move.w FileSpec.RootFile(a4), State.Current+Reader.RootFile(a6)
	move.w FileSpec.Policy(a4), State.Current+Reader.Policy(a6)
	move.l a5, State.Current+Reader.Front(a6)
	move.l State.Depth(a6), d0
	mulu.w #IO_BYTES, d0
	add.l State.Io+memory.Block.Pointer(a6), d0
	move.l d0, State.Current+Reader.Stream+lines.State.Buffer(a6)
	move.l d0, State.Current+Reader.Stream+lines.State.Cursor(a6)
	move.l d0, State.Current+Reader.Stream+lines.State.End(a6)
	move.l #IO_BYTES, State.Current+Reader.Stream+lines.State.Capacity(a6)
	move.l State.Settings+Request.Dos(a6), State.Current+Reader.Stream+lines.State.Dos(a6)
	clr.l State.Current+Reader.Stream+lines.State.Handle(a6)
	moveq #OK, d0
	rts
bad
	moveq #INVALID, d0
	rts
	.bend  ; constructReader

; A6=State. Allocate the next physical occurrence, independent of owner/module.
; D0/CCR=origin (positive), zero at the origin limit; other registers kept.
nextOrigin	.block
	move.l State.NextOrigin(a6), d0
	addq.l #1, d0
	cmpi.l #ORIGIN_LIMIT, d0
	bhi.w exhausted
	move.l d0, State.NextOrigin(a6)
	rts
exhausted
	moveq #0, d0
	rts
	.bend  ; nextOrigin

; A6=State. Reuse only physical authorship for a BODY reread; configuration
; allocation and explicit root IDs remain independent. D0=existing ID or zero.
; Other registers preserved. Normalize a disjoint candidate: comparison owns
; Resolver.Scratch and never changes the retained origin table.
bodyOrigin	.block
	movem.l d1-d3/a0-a3, -(sp)
	lea State.Current+Reader.Path(a6), a0
	lea State.Author(a6), a1
	bsr.w copyPath
	bne.w absent
	lea State.Author(a6), a0
	jsr paths.normalize
	bne.w absent
	moveq #1, d3
next
	move.l d3, d0
	lsl.l #8, d0
	cmp.l State.Origins+memory.Block.Used(a6), d0
	bhs.w absent
	movea.l State.Origins+memory.Block.Pointer(a6), a2
	adda.l d0, a2
	tst.b (a2)
	beq.w advance
	lea State.Resolver(a6), a0
	lea State.Author(a6), a1
	jsr paths.sameNormalized
	beq.w found
advance
	addq.l #1, d3
	bra.w next
found
	move.l d3, d0
	bra.w done
absent
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; bodyOrigin

; A6=State,D6=physical depth at which this selected read returns. Static child
; EOF restores the exact saved reader; the scanner remains transparent to files.
; D0/CCR=status; D6/A4-A6 kept. Owns no semantic cursor or frontend frame copy.
readPhysical	.block
next
	.MEMORY_INPUT_BEGIN State.SourceBytes(a6)
	lea State.Current+Reader.Stream(a6), a0
	movea.l State.Line(a6), a1
	move.l #LINE_BYTES, d0
	jsr lines.next
	add.l d2, State.SourceBytes(a6)
	move.l d1, State.LineUsed(a6)
	.MEMORY_INPUT_END State.SourceBytes(a6)
	clr.l State.LineOrigin(a6)
	clr.l State.LineNumber(a6)
	tst.l d1
	beq.w identityReady
	tst.l d0
	beq.w identity
	cmpi.l #lines.EOF, d0
	bne.w identityReady
identity
	move.l State.Current+Reader.Origin(a6), State.LineOrigin(a6)
	move.l State.Current+Reader.Line(a6), State.LineNumber(a6)
identityReady
	cmpi.l #lines.EOF, d0
	beq.w eof
	tst.l d0
	bne.w bad
line
	tst.l State.Current+Reader.Review(a6)
	beq.w header
	movea.l State.Line(a6), a0
	bsr.w verifyProvider
	bne.w done
header
	bsr.w readSyntaxHeader
	bne.w done
	bsr.w captureOne
	bne.w done
	addq.l #1, State.Current+Reader.Line(a6)
	cmpi.w #BODY, State.Current+Reader.Policy(a6)
	beq.w next
	tst.w State.Scanner+Scanner.Pending(a6)
	beq.w next
	clr.w State.Scanner+Scanner.Pending(a6)
	bsr.w enterStatic
	bne.w done
	bra.w next
eof
	tst.l d1
	bne.w line
	tst.l State.Current+Reader.Profile+translation.OPEN_GROUPS(a6)
	bne.w bad
	tst.l State.Current+Reader.Review(a6)
	beq.w closeFile
	suba.l a0, a0
	bsr.w verifyProvider
	bne.w done
closeFile
	bsr.w closeCurrent
	bne.w done
	cmp.l State.Depth(a6), d6
	beq.w good
	bsr.w popReader
	bne.w done
	bra.w next
good
	moveq #OK, d0
	bra.w done
bad
	moveq #IO_FAILED, d0
done
	rts
	.bend  ; readPhysical

; A6=State, A0=physical line or null at EOF. D0/CCR=status.
; The package advances its optional review cursor. Clobbers A0/A1.
verifyProvider	.block
	lea State.Current+Reader.Review(a6), a1
	move.l State.LineUsed(a6), d0
	jsr profileImport.review
	bne.w bad
	moveq #OK, d0
	rts
bad
	lea profileImport.Unverified, a0
	move.l a0, State.Result+Result.SyntaxDiagnostic(a6)
	moveq #INVALID, d0
	rts
	.bend  ; verifyProvider

; A6=State. D0/CCR=status. D1/A0 clobbered. Physical headers precede
; source selection, capture and definition expansion. Saving Reader across
; an include preserves both the caller's syntax and its declaration state.
HEADER_DECLARED = 1
HEADER_STARTED = 2
readSyntaxHeader	.block
	movea.l State.Line(a6), a0
	move.l State.LineUsed(a6), d0
	move.w State.Current+Reader.Syntax(a6), d1
	jsr profiles.classify
	beq.w code
	cmpi.l #profiles.TRIVIA, d0
	beq.w good
	cmpi.l #profiles.TITLE, d0
	beq.w consume
	lea profiles.DuplicateHeader, a0
	cmpi.w #HEADER_DECLARED, State.Current+Reader.HeaderState(a6)
	beq.w bad
	lea profiles.LateHeader, a0
	cmpi.w #HEADER_STARTED, State.Current+Reader.HeaderState(a6)
	beq.w bad
	lea profiles.InvalidHeader, a0
	cmpi.l #profiles.DECLARATION, d0
	bne.w bad
	move.w d1, State.Current+Reader.Syntax(a6)
	move.w #HEADER_DECLARED, State.Current+Reader.HeaderState(a6)
	tst.w d1
	bne.w consume
	move.l #1, State.Current+Reader.Review(a6)
consume
	clr.l State.LineUsed(a6)  ; blank capture retains the original line number
	bra.w good
code
	tst.w State.Current+Reader.HeaderState(a6)
	bne.w good
	move.w #HEADER_STARTED, State.Current+Reader.HeaderState(a6)
good
	moveq #OK, d0
	rts
bad
	move.l a0, State.Result+Result.SyntaxDiagnostic(a6)
	moveq #INVALID, d0
	rts
	.bend  ; readSyntaxHeader

; A6=State,D3=semantic caller origin. Save only the physical reader/context.
pushReader	.block
	move.l State.Depth(a6), d0
	cmpi.l #INCLUDE_LIMIT, d0
	bhs.w bad
	mulu.w #READER_BYTES, d0
	lea State.Stack(a6), a1
	adda.l d0, a1
	lea State.Current(a6), a0
	move.w #READER_BYTES/4-1, d0
copy
	move.l (a0)+, (a1)+
	dbra d0, copy
	move.l State.Depth(a6), d0
	mulu.w #READER_BYTES, d0
	lea State.Stack(a6), a1
	adda.l d0, a1
	move.l d3, Reader.ActiveOrigin(a1)
	clr.l State.Current+Reader.Stream+lines.State.Handle(a6)
	addq.l #1, State.Depth(a6)
	moveq #OK, d0
	rts
bad
	moveq #INVALID, d0
	rts
	.bend  ; pushReader

; A6=State. Current is closed; restore its suspended parent without I/O.
popReader	.block
	tst.l State.Current+Reader.Stream+lines.State.Handle(a6)
	bne.w bad
	tst.l State.Depth(a6)
	beq.w bad
	subq.l #1, State.Depth(a6)
	move.l State.Depth(a6), d0
	mulu.w #READER_BYTES, d0
	lea State.Stack(a6), a0
	adda.l d0, a0
	lea State.Current(a6), a1
	move.w #READER_BYTES/4-1, d0
copy
	move.l (a0)+, (a1)+
	dbra d0, copy
	moveq #OK, d0
	rts
bad
	moveq #INVALID, d0
	rts
	.bend  ; popReader

; A6=State. Clear ownership before DOS close; D0/CCR=status.
closeCurrent	.block
	move.l State.Current+Reader.Stream+lines.State.Handle(a6), d1
	beq.w good
	clr.l State.Current+Reader.Stream+lines.State.Handle(a6)
	bsr.w closeHandle
	tst.l d0
	beq.w bad
good
	moveq #OK, d0
	bra.w done
bad
	moveq #IO_FAILED, d0
done
	rts
	.bend  ; closeCurrent

; A6=State. Close a selected handle before ownership transfer; keep status/CCR.
closePending	.block
	move.w ccr, -(sp)
	movem.l d0-d2/a0-a1, -(sp)
	move.l State.OpenHandle(a6), d1
	beq.w done
	clr.l State.OpenHandle(a6)
	bsr.w closeHandle
done
	movem.l (sp)+, d0-d2/a0-a1
	move.w (sp)+, ccr
	rts
	.bend  ; closePending

; A6=State. Release every physical handle on partial failure. Preserve all
; registers and original CCR/status; cleanup cannot replace the first failure.
closeReaders	.block
	move.w ccr, -(sp)
	movem.l d0-d3/a0-a2, -(sp)
	move.l State.OpenHandle(a6), d1
	beq.w current
	clr.l State.OpenHandle(a6)
	bsr.w closeHandle
current
	bsr.w closeCurrent
parents
	tst.l State.Depth(a6)
	beq.w done
	bsr.w popReader
	bsr.w closeCurrent
	bra.w parents
done
	movem.l (sp)+, d0-d3/a0-a2
	move.w (sp)+, ccr
	rts
	.bend  ; closeReaders

; A0=path,A6=State. D0=handle or zero. DOS only borrows its library base.
openPath	.block
	move.l a0, d1
	move.l #dos.MODE_OLD_FILE, d2
	move.l a6, -(sp)
	movea.l State.Settings+Request.Dos(a6), a6
	.dos.open
	movea.l (sp)+, a6
	rts
	.bend  ; openPath
closeHandle	.block
	move.l a6, -(sp)
	movea.l State.Settings+Request.Dos(a6), a6
	.dos.close
	movea.l (sp)+, a6
	rts
	.bend  ; closeHandle

; A0/A1=bounded source/destination. D0/CCR=status; others kept. Never reads
; beyond PATH_BYTES. The last output byte is NUL even for invalid input.
copyPath	.block
	movem.l d1/a0-a1, -(sp)
	move.w #PATH_BYTES-1, d1
copy
	move.b (a0)+, (a1)+
	beq.w good
	dbra d1, copy
	clr.b -1(a1)
	moveq #INVALID, d0
	bra.w done
good
	moveq #OK, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; copyPath

; A6=State. Publish one physical origin path and notify only after selection.
retainOrigin	.block
	movem.l d1-d3/a0-a1, -(sp)
	move.l State.Current+Reader.Origin(a6), d2
	beq.w invalidInput
	cmpi.l #ORIGIN_LIMIT, d2
	bhi.w invalidInput
	lsl.l #8, d2
	move.l d2, d3
	addi.l #PATH_BYTES, d3
	lea State.Origins(a6), a0
	move.l d3, d0
	jsr memory.reserve
	bne.w done
	cmp.l memory.Block.Used(a0), d3
	bls.w copy
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	move.l d3, d0
	sub.l memory.Block.Used(a0), d0
clearGap
	clr.b (a1)+
	subq.l #1, d0
	bne.w clearGap
	move.l d3, memory.Block.Used(a0)
copy
	movea.l State.Origins+memory.Block.Pointer(a6), a1
	adda.l d2, a1
	lea State.Current+Reader.Path(a6), a0
	bsr.w copyPath
	bne.w done
	move.l State.Current+Reader.Owner(a6), d1
	lea State.Current+Reader.Path(a6), a0
	bsr.w notifyAcquired
	moveq #OK, d0
	bra.w done
invalidInput
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d3/a0-a1
	tst.l d0
	rts
	.bend  ; retainOrigin

; A6=State,D0=status. Scalars and bounded diagnostic path expire at finish.
publishResult	.block
	movem.l d0/a0-a1, -(sp)
	move.l d0, State.Result+Result.Status(a6)
	move.l State.Captures+captures.State.Bytes(a6), State.Result+Result.End(a6)
	move.l State.Current+Reader.Owner(a6), State.Result+Result.Owner(a6)
	move.l State.Current+Reader.Origin(a6), State.Result+Result.Origin(a6)
	move.l State.Current+Reader.Line(a6), State.Result+Result.Line(a6)
	lea State.Current+Reader.Path(a6), a0
	lea State.Result+Result.Path(a6), a1
	bsr.w copyPath
	movem.l (sp)+, d0/a0-a1
	tst.l d0
	rts
	.bend  ; publishResult
