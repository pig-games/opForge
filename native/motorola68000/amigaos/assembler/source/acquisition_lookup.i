; @opforge-owner: opforge.assembler.source.acquisition
	.pub
; A0=actual Front, A1=its session-local Block of authorized origins,
; D1=origin, D0=1 register or 0 query. D0/CCR=0 enabled, 1 denied.
; Other registers kept. Reopening the same physical file may allocate
; a fresh origin, so compare paths too. Never retain origin row pointers.
assetSearch	.block
	movem.l d1-d7/a0-a6, -(sp)
	move.l d0, d7
	move.l d1, d6
	movea.l a1, a5
	movea.l frontend.Frame.SourceContext(a0), a0
	cmpa.l #0, a0
	beq.w denied
	movea.l replay.State.Context(a0), a6
	movea.l a6, a0
	bsr.w origin
	bne.w denied
	movea.l a1, a4
	movea.l memory.Block.Pointer(a5), a3
	move.l memory.Block.Used(a5), d5
next
	tst.l d5
	beq.w absent
	move.l (a3)+, d1
	cmp.l d6, d1
	beq.w found
	movea.l a6, a0
	bsr.w origin
	bne.w denied
	movea.l a4, a0
	jsr paths.same
	beq.w found
	subq.l #4, d5
	bra.w next
found
	; A second declaration is an error, a repeated lookup is fine.
	move.l d7, d0
	bra.w done
absent
	tst.l d7
	beq.w denied
	; The author directory alone does not grant fallback access.
	movea.l a4, a0
	lea State.Author(a6), a1
	jsr paths.directory
	bne.w denied
	movea.l a1, a0
	jsr paths.normalize
	bne.w denied
	lea State.Resolver(a6), a0
	movea.l State.Roots+memory.Block.Pointer(a6), a2
	move.l State.Settings+Request.RootCount(a6), d5
root
	tst.l d5
	beq.w denied
	jsr paths.sameNormalized
	bne.w enable
	adda.w #PATH_BYTES, a2
	subq.l #1, d5
	bra.w root
enable
	movea.l a5, a0
	move.l memory.Block.Used(a5), d5
	move.l d5, d0
	addq.l #4, d0
	jsr memory.reserve
	bne.w denied
	movea.l memory.Block.Pointer(a5), a0
	move.l d6, 0(a0, d5.l)
	addq.l #4, memory.Block.Used(a5)
	moveq #OK, d0
	bra.w done
denied
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; assetSearch

	.priv
; A6=State, State.Lookup is an explicit request. D0/CCR=0 selected and owned
; OpenHandle,1 missing/denied,-1 invalid. Others preserved. No source reader is
; entered here. Try the author directory, then configured search roots unless restricted.
find	.block
	movem.l d1-d7/a0-a5, -(sp)
	move.l State.Lookup+Lookup.Search(a6), d6
	clr.l State.Lookup+Lookup.Search(a6)
	movea.l State.Lookup+Lookup.Name(a6), a0
	lea State.Name(a6), a1
	bsr.w copyPath
	bne.w invalidInput
	movea.l a6, a0
	move.l State.Lookup+Lookup.Author(a6), d1
	bsr.w origin
	bne.w invalidInput
	movea.l a1, a0
	lea State.Author(a6), a1
	bsr.w copyPath
	bne.w invalidInput
	lea State.Author(a6), a0
	lea State.Selected(a6), a1
	jsr paths.directory
	bne.w invalidInput
	clr.l State.Lookup+Lookup.Fallback(a6)
	moveq #0, d4  ; first retained handle, only for unique searches
	moveq #-1, d7  ; local directory, then zero-based root index
candidate
	bsr.w tryPath
	bmi.w invalidSearch
	bne.w advance
	cmpi.l #paths.SEARCH_UNIQUE, d6
	blo.w done
	tst.l d7
	bpl.w unique
	cmpi.l #paths.SEARCH_FALLBACK, d6
	beq.w localWinner
unique
	tst.l d4
	bne.w compare
	; Reserve scratch only while one candidate is awaiting verification.
	suba.l #PATH_BYTES, sp
	move.l State.OpenHandle(a6), d4
	clr.l State.OpenHandle(a6)
	move.l State.Lookup+Lookup.Fallback(a6), d5
	lea State.Selected(a6), a0
	movea.l sp, a1
	bsr.w copyPath
	bne.w invalidSearch
	bra.w advance
compare
	bsr.w closePending
	lea State.Selected(a6), a0
	movea.l sp, a1
	jsr paths.same
	bne.w invalidSearch
advance
	tst.l d7
	bpl.w nextRoot
	cmpi.l #paths.SEARCH_LOCAL, d6
	beq.w missing
	move.l #1, State.Lookup+Lookup.Fallback(a6)
	bsr.w unsafeConfiguration
nextRoot
	addq.l #1, d7
	cmp.l State.Settings+Request.RootCount(a6), d7
	bhs.w exhausted
	move.l d7, d0
	lsl.l #8, d0
	movea.l State.Roots+memory.Block.Pointer(a6), a0
	adda.l d0, a0
	lea State.Selected(a6), a1
	jsr paths.base
	bne.w invalidSearch
	bra.w candidate
exhausted
	tst.l d4
	beq.w missing
	movea.l sp, a0
	lea State.Selected(a6), a1
	bsr.w copyPath
	bne.w invalidSearch
	adda.l #PATH_BYTES, sp
	move.l d5, State.Lookup+Lookup.Fallback(a6)
	move.l d4, State.OpenHandle(a6)
localWinner
	moveq #0, d0
	bra.w done
missing
	moveq #1, d0
	bra.w done
invalidSearch
	tst.l d4
	beq.w invalidInput
	adda.l #PATH_BYTES, sp
	move.l d4, State.OpenHandle(a6)
	bsr.w closePending
invalidInput
	moveq #-1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; find

; A6=State. Resolve/authorize/cycle-check through shared paths.
tryPath	.block
	movem.l d1-d7/a0-a5, -(sp)
	lea State.ResolveRequest(a6), a1
	lea State.Name(a6), a0
	move.l a0, paths.Request.Name(a1)
	lea State.Selected(a6), a0
	move.l a0, paths.Request.Path(a1)
	lea State.Author(a6), a0
	move.l a0, paths.Request.Author(a1)
	move.l State.Roots+memory.Block.Pointer(a6), paths.Request.Roots(a1)
	move.l State.Settings+Request.RootCount(a6), paths.Request.Count(a1)
	lea State.Resolver(a6), a0
	jsr paths.resolve
	tst.l d0
	bne.w done
	tst.l State.Lookup+Lookup.Candidates(a6)
	bne.w collectCandidate
	cmpi.l #abi.FILE_ACTION_SOURCE, State.Lookup+Lookup.Kind(a6)
	bne.w open
	move.l State.Lookup+Lookup.Active(a6), d1
	bsr.w isCycle
	beq.w invalidInput
	bmi.w invalidInput
	moveq #0, d5
ancestor
	cmp.l State.Depth(a6), d5
	bhs.w open
	move.l d5, d0
	mulu.w #READER_BYTES, d0
	lea State.Stack(a6), a0
	adda.l d0, a0
	move.l Reader.ActiveOrigin(a0), d1
	bsr.w isCycle
	beq.w invalidInput
	bmi.w invalidInput
	addq.l #1, d5
	bra.w ancestor
open
	lea State.Selected(a6), a0
	bsr.w openPath
	tst.l d0
	beq.w missing
	move.l d0, State.OpenHandle(a6)
	moveq #0, d0
	bra.w done
collectCandidate
	movea.l State.Lookup+Lookup.Candidates(a6), a3
	move.l memory.Block.Used(a3), d6
	movea.l memory.Block.Pointer(a3), a1
	adda.l d6, a1
	lea State.Selected(a6), a0
	bsr.w copyPath
	bne.w invalidInput
	addi.l #PATH_BYTES, memory.Block.Used(a3)
missing
	moveq #1, d0
	bra.w done
invalidInput
	moveq #-1, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; tryPath

; A6=State,D1=active origin. D0/CCR=0 cycle,1 distinct,-1 invalid origin.
; A2 is only a call-local borrowed row, never retained across a table append.
isCycle	.block
	movea.l a6, a0
	bsr.w origin
	bne.w distinct
	movea.l a1, a2
	lea State.Selected(a6), a1
	lea State.Resolver(a6), a0
	jsr paths.sameNormalized
	rts
distinct
	moveq #-1, d0
	rts
	.bend  ; isCycle

; A0=actual Front,A1=PRVM-selected plan,A6=State. Copy validated relative bytes
; from the bound writer, not from original source or a manually parsed spelling.
nameFromPlan	.block
	movem.l d1/a0-a2, -(sp)
	move.l abi.PRVM_FILE_PATH_BYTES(a1), d0
	beq.w bad
	cmpi.l #PATH_BYTES-1, d0
	bhi.w bad
	movea.l frontend.Frame.Output(a0), a2
	adda.l abi.PRVM_FILE_PATH_OFFSET(a1), a2
	lea State.Name(a6), a1
copy
	move.b (a2)+, d1
	cmpi.b #32, d1
	blo.w bad
	cmpi.b #126, d1
	bhi.w bad
	cmpi.b #':', d1
	beq.w bad
	cmpi.b #'\\', d1
	beq.w bad
	move.b d1, (a1)+
	subq.l #1, d0
	bne.w copy
	clr.b (a1)
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1/a0-a2
	tst.l d0
	rts
	.bend  ; nameFromPlan

; A0=selected PATH_BYTES-readable path,D1=emitting owner,A6=State.
; Callback borrows A1=path,A0=journal context,D1=owner synchronously; no retention
; or mutation. Its advisory result is ignored. All registers/CCR preserved.
notifyAcquired	.block
	move.w ccr, -(sp)
	move.l d2, -(sp)
	moveq #0, d2
	bsr.w notifyInput
	move.l (sp)+, d2
	move.w (sp)+, ccr
	rts
	.bend  ; notifyAcquired

; D2=0 for ordinary sources or nonzero for a link-only file.
notifyInput	.block
	move.w ccr, -(sp)
	movem.l d0-d7/a0-a6, -(sp)
	move.l State.Settings+Request.Acquired(a6), d0
	beq.w done
	movea.l d0, a3
	movea.l a0, a1
	movea.l State.Settings+Request.JournalContext(a6), a0
	jsr (a3)
done
	movem.l (sp)+, d0-d7/a0-a6
	move.w (sp)+, ccr
	rts
	.bend  ; notifyInput
