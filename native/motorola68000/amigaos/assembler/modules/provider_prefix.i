; Direct registered-prefix directory. Detached numeric links refer
; only to append-only Module rows; lexical names remain owned by the scope.
PREFIX_LINK_BYTES = 4
; Module rows are 8 bytes and links are 4: divide byte row offsets by two.
PREFIX_ROW_TO_LINK_SHIFT = 1
PREFIX_BUCKET_BYTES = 256*PREFIX_LINK_BYTES
PREFIX_MAX_BYTES = PREFIX_BUCKET_BYTES+(65536/MODULE_BYTES)*PREFIX_LINK_BYTES
PREFIX_UNAVAILABLE = 3

; A0/D0=spelling. D0=folded hash bucket byte offset; others preserved.
prefixHash	.block
	movem.l d1-d3/a0, -(sp)
	move.l d0, d3
	moveq #0, d2
next
	moveq #0, d1
	move.b (a0)+, d1
	cmpi.b #'A', d1
	blo.w folded
	cmpi.b #'Z', d1
	bhi.w folded
	addi.b #32, d1
folded
	rol.l #5, d2
	eor.l d1, d2
	subq.l #1, d3
	bne.w next
	andi.l #255, d2
	lsl.l #2, d2
	move.l d2, d0
	movem.l (sp)+, d1-d3/a0
	rts
	.bend  ; prefixHash

; A6=State,A4=scope. D0=OK, INVALID or unavailable; others preserved.
; Rebuild after a real registration append. Allocation failure disables this
; generation and permits the reference scan without retries;
; malformed lexical storage remains an error.
prefixPrepare	.block
	movem.l d1-d7/a0-a3, -(sp)
	suba.w #records.ENTRY_BYTES+records.NAME_BYTES, sp
	move.l State.Modules+memory.Block.Used(a6), d7
	beq.w unavailable
	cmp.l State.PrefixGeneration(a6), d7
	beq.w good
	cmp.l State.PrefixAttempt(a6), d7
	beq.w unavailable
	move.l d7, State.PrefixAttempt(a6)
	clr.l State.PrefixGeneration(a6)
	move.l d7, d0
	lsr.l #PREFIX_ROW_TO_LINK_SHIFT, d0
	addi.l #PREFIX_BUCKET_BYTES, d0
	move.l #PREFIX_MAX_BYTES, d1
	lea State.PrefixIndex(a6), a0
	jsr memory.reserveBounded
	bne.w allocationFailed
	movea.l State.PrefixIndex+memory.Block.Pointer(a6), a3
	movea.l a3, a0
	move.w #PREFIX_BUCKET_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	; Reverse insertion preserves the scan's first-registration tie winner.
	move.l d7, d6
row
	subi.l #MODULE_BYTES, d6
	movea.l State.Modules+memory.Block.Pointer(a6), a2
	adda.l d6, a2
	.HOTSPOT_COUNT HOTSPOT_PROVIDER_PREFIX_ROWS, #1
	move.l Module.Local(a2), d0
	subq.l #1, d0
	lea layout.LEXICAL_STATE(a4), a0
	movea.l sp, a1
	jsr lexical.readEntry
	bne.w bad
	moveq #0, d5
	move.w records.Entry.Length(sp), d5
	beq.w bad
	cmpi.l #records.NAME_BYTES-1, d5
	bhi.w bad
	move.l records.Entry.Name(sp), d0
	move.l d5, d1
	lea records.ENTRY_BYTES(sp), a1
	lea layout.LEXICAL_STATE(a4), a0
	.HOTSPOT_COUNT HOTSPOT_PROVIDER_PREFIX_BYTES, d5
	jsr lexical.copyName
	bne.w bad
	lea records.ENTRY_BYTES(sp), a0
	move.l d5, d0
	bsr.w prefixHash
	move.l d6, d1
	lsr.l #PREFIX_ROW_TO_LINK_SHIFT, d1
	addi.l #PREFIX_BUCKET_BYTES, d1
	lea 0(a3, d1.l), a0
	move.l 0(a3, d0.l), (a0)
	move.l d6, d1
	addq.l #1, d1
	move.l d1, 0(a3, d0.l)
	tst.l d6
	bne.w row
	move.l d7, State.PrefixGeneration(a6)
good
	moveq #OK, d0
	bra.w done
allocationFailed
	lea State.PrefixIndex(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
unavailable
	moveq #PREFIX_UNAVAILABLE, d0
	bra.w done
bad
	clr.l State.PrefixAttempt(a6)
	; Invalid lexical storage is an error, not optional-allocation fallback.
	lea State.PrefixIndex(a6), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	moveq #INVALID, d0
done
	adda.w #records.ENTRY_BYTES+records.NAME_BYTES, sp
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; prefixPrepare

; A6=State,A4=scope,A5/D7=owned full query. D0=status; D3/D4 and
; selection side effects exactly match the scan. OK includes an absent prefix.
; Other registers preserved. No name-result memo is consulted or populated.
prefixFind	.block
	movem.l d1-d2/d5-d6/a0-a3, -(sp)
	suba.w #records.ENTRY_BYTES+records.NAME_BYTES, sp
	bsr.w prefixPrepare
	bne.w done
	moveq #0, d3
	moveq #0, d4
	move.l d7, d5
component
	subq.l #1, d5
	beq.w good
	cmpi.b #'.', 0(a5, d5.l)
	bne.w component
	movea.l a5, a0
	move.l d5, d0
	bsr.w prefixHash
	movea.l State.PrefixIndex+memory.Block.Pointer(a6), a3
	move.l 0(a3, d0.l), d6
candidate
	tst.l d6
	beq.w component
	subq.l #1, d6
	movea.l State.Modules+memory.Block.Pointer(a6), a2
	adda.l d6, a2
	.HOTSPOT_COUNT HOTSPOT_PROVIDER_PREFIX_ROWS, #1
	move.l Module.Local(a2), d0
	subq.l #1, d0
	lea layout.LEXICAL_STATE(a4), a0
	movea.l sp, a1
	jsr lexical.readEntry
	bne.w bad
	moveq #0, d2
	move.w records.Entry.Length(sp), d2
	cmp.l d5, d2
	bne.w next
	move.l records.Entry.Name(sp), d0
	move.l d2, d1
	lea layout.LEXICAL_STATE(a4), a0
	lea records.ENTRY_BYTES(sp), a1
	.HOTSPOT_COUNT HOTSPOT_PROVIDER_PREFIX_BYTES, d2
	jsr lexical.copyName
	bne.w bad
	movea.l a5, a0
	move.l d2, d0
	bsr.w equal
	bne.w next
	move.l d5, d4
	move.l Module.Stored(a2), d3
	move.l Module.Local(a2), State.Demand+scope.DemandFrame.Module(a6)
	move.l Module.Local(a2), State.ResolveModule(a6)
	move.l Module.Local(a2), State.FallbackModule(a6)
	bra.w good
next
	lsr.l #PREFIX_ROW_TO_LINK_SHIFT, d6
	addi.l #PREFIX_BUCKET_BYTES, d6
	move.l 0(a3, d6.l), d6
	bra.w candidate
good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	adda.w #records.ENTRY_BYTES+records.NAME_BYTES, sp
	movem.l (sp)+, d1-d2/d5-d6/a0-a3
	tst.l d0
	rts
	.bend  ; prefixFind
