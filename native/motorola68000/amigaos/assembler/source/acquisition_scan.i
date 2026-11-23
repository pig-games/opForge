; @opforge-owner: opforge.assembler.source.acquisition
; A0=State,A1=FileSpec(Path/Owner),A2=caller-owned declarations.State.
; D0/CCR=status; others preserved. Raw declaration scanning does not bind or
; capture bodies, register selected origins, or issue acquisition observations.
; Caller owns declarations.begin/fileDerived and later file selection. Lines
; exceeding LINE_BYTES are discarded through LF/EOF, matching discovery policy.
scanDeclarations	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a4
	movea.l a2, a5
	tst.l State.Configured(a6)
	beq.w invalidInput
	tst.l State.Depth(a6)
	bne.w invalidInput
	tst.l State.Current+Reader.Stream+lines.State.Handle(a6)
	bne.w invalidInput
	clr.l State.LineOrigin(a6)
	clr.l State.LineNumber(a6)
	clr.l State.LineUsed(a6)
	move.l FileSpec.Owner(a4), d0
	beq.w invalidInput
	cmp.l State.Settings+Request.OriginSeed(a6), d0
	bhi.w invalidInput
	move.l d0, State.Current+Reader.Owner(a6)
	clr.l State.Current+Reader.Origin(a6)
	clr.l State.Current+Reader.Derived(a6)
	clr.l State.Current+Reader.Front(a6)
	move.l #1, State.Current+Reader.Line(a6)
	movea.l FileSpec.Path(a4), a0
	lea State.Current+Reader.Path(a6), a1
	bsr.w copyPath
	bne.w invalidInput
	move.l State.Io+memory.Block.Pointer(a6), d0
	move.l d0, State.Current+Reader.Stream+lines.State.Buffer(a6)
	move.l d0, State.Current+Reader.Stream+lines.State.Cursor(a6)
	move.l d0, State.Current+Reader.Stream+lines.State.End(a6)
	move.l #IO_BYTES, State.Current+Reader.Stream+lines.State.Capacity(a6)
	move.l State.Settings+Request.Dos(a6), State.Current+Reader.Stream+lines.State.Dos(a6)
	lea State.Current+Reader.Path(a6), a0
	bsr.w openPath
	tst.l d0
	beq.w ioFailed
	move.l d0, State.Current+Reader.Stream+lines.State.Handle(a6)
	moveq #0, d7 ; discard the entire current line after any overflow
next
	lea State.Current+Reader.Stream(a6), a0
	movea.l State.Line(a6), a1
	move.l #LINE_BYTES, d0
	jsr lines.next
	add.l d2, State.ScannedBytes(a6)
	move.l d0, d6
	cmpi.l #lines.LIMIT, d0
	beq.w overflow
	cmpi.l #lines.ERROR, d0
	beq.w ioFailed
	tst.l d7
	bne.w boundary
	move.l d1, d0
	move.l State.Current+Reader.Owner(a6), d1
	movea.l State.Line(a6), a1
	movea.l a5, a0
	jsr declarations.line
	bne.w failed
boundary
	moveq #0, d7
	cmpi.l #lines.EOF, d6
	beq.w close
	addq.l #1, State.Current+Reader.Line(a6)
	bra.w next
overflow
	moveq #1, d7
	bra.w next
close
	bsr.w closeCurrent
	bra.w snapshot
ioFailed
	moveq #IO_FAILED, d0
	bra.w failed
invalidInput
	moveq #INVALID, d0
failed
	bsr.w publishResult
	bsr.w closeReaders
	bra.w done
snapshot
	bsr.w publishResult
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; scanDeclarations
