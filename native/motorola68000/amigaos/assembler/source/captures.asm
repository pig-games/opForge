; Physical capture ownership and global-offset views over bounded chunk storage.
; @opforge-owner: opforge.assembler.source.captures
	.module opforge.assembler.source.captures
	.cpu 68020
	.use opforge.assembler.source.capture as capture
	.use opforge.assembler.prepare.frontend as frontend
	.use opforge.platform.paged_store as store
	.use opforge.platform.memory as memory
	.pub
State	.struct
Store	.res store.STATE_BYTES
Regions	.res memory.Block.Used+4
Count	.long ?
Current	.long ?
Bytes	.long ?
Line	.res memory.Block.Used+4
Request	.res capture.FRAME_BYTES
HintRow	.long ?  ; cached directory byte offset plus one
HintOffset	.long ?  ; lowest offset proved by the ordered scan
	.endstruct
STATE_BYTES = State.HintOffset+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=State,D1=file,D2=derived binding. D0/CCR=status; others preserved.
; Commit a new empty numeric region. Descriptor borrows expire on append/newRegion.
newRegion	.block
	movem.l d1-d3/a0-a2, -(sp)
	movea.l a0, a2
	lea State.Regions(a2), a0
	move.l memory.Block.Used(a0), d0
	addi.l #capture.REGION_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	move.l State.Count(a2), State.Current(a2)
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	move.l State.Bytes(a2), capture.Region.Base(a1)
	move.l State.Bytes(a2), capture.Region.End(a1)
	move.l d1, capture.Region.File(a1)
	move.l d2, capture.Region.Derived(a1)
	clr.l capture.Region.Flags(a1)
	clr.l capture.Region.OriginStart(a1)
	clr.l capture.Region.OriginEnd(a1)
	clr.l capture.Region.Arena+memory.Block.Pointer(a1)
	clr.l capture.Region.Arena+memory.Block.Capacity(a1)
	clr.l capture.Region.Arena+memory.Block.Used(a1)
	addi.l #capture.REGION_BYTES, memory.Block.Used(a0)
	addq.l #1, State.Count(a2)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; newRegion

; A0=State,D1=region index. Seal successful source-backed acquisition only
; after its complete static include subtree returns. D0/CCR=status; others kept.
complete	.block
	movem.l d1/a0, -(sp)
	cmp.l State.Count(a0), d1
	bhs.w bad
	mulu.l #capture.REGION_BYTES, d1
	movea.l State.Regions+memory.Block.Pointer(a0), a0
	ori.l #capture.BODY_COMPLETE, capture.Region.Flags(a0, d1.l)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; complete

; A0=State,D1=start,D2=end,D3=file. D0/CCR=status,D1=complete boolean;
; other registers kept. A span must fit one complete region of the requested
; file. Query before retirement: the flag describes acquisition, not residency.
; Reversed, absent and out-of-bounds spans return false, without a lease.
spanComplete	.block
	movem.l d2-d5/a0-a1, -(sp)
	move.l d1, d4
	moveq #0, d1
	tst.l d3
	beq.w done
	cmp.l d4, d2
	blo.w done
	cmp.l State.Bytes(a0), d2
	bhi.w done
	move.l State.Count(a0), d5
	movea.l State.Regions+memory.Block.Pointer(a0), a1
next
	tst.l d5
	beq.w done
	cmp.l capture.Region.File(a1), d3
	bne.w advance
	cmp.l capture.Region.Base(a1), d4
	blo.w advance
	cmp.l capture.Region.End(a1), d2
	bhi.w advance
	move.l capture.Region.Flags(a1), d0
	andi.l #capture.BODY_COMPLETE, d0
	beq.w advance
	moveq #1, d1
	bra.w done
advance
	adda.l #capture.REGION_BYTES, a1
	subq.l #1, d5
	bra.w next
done
	moveq #0, d0
	movem.l (sp)+, d2-d5/a0-a1
	tst.l d0
	rts
	.bend  ; spanComplete

; A0=State,D1=file,D2=derived. D0/CCR=status; others preserved.
; Replace only the numeric region directory after all prior extents have been
; acknowledged/retired.
; Dense Store offsets/Bytes remain monotonic; every descriptor borrow expires.
beginExtent	.block
	clr.l State.Regions+memory.Block.Used(a0)
	clr.l State.Count(a0)
	clr.l State.Current(a0)
	clr.l State.HintRow(a0)
	bra.w newRegion
	.bend  ; beginExtent

; A0=State,A1=physical Front with source/origin/line and CaptureMode set.
; D0/CCR=status,D1=local line handle; others kept. Own the reusable token arena
; and request. The temporary complete record expires on the next tokenize call.
tokenize	.block
	movem.l a0-a2, -(sp)
	movea.l a0, a2
	movea.l a1, a0
	clr.l State.Line+memory.Block.Used(a2)
	lea State.Request(a2), a1
	lea State.Line(a2), a2
	move.l a2, capture.Frame.Arena(a1)
	jsr frontend.captureLine
	movem.l (sp)+, a0-a2
	tst.l d0
	rts
	.bend  ; tokenize

; A0=State,D1=saved region index. D0/CCR=status; others preserved.
; Resume a physical acquisition after an acknowledged nested source.
select	.block
	cmp.l State.Count(a0), d1
	bhs.w bad
	move.l d1, State.Current(a0)
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; select

; A0=State,A1=DOS base,A2=directory,D0=base budget,D2=extra Fast RAM headroom.
; D0/CCR=status; others kept. Spare Fast RAM holds live chunks until retirement.
configure	.block
	movem.l d1/a0, -(sp)
	lea State.Store(a0), a0
	move.l #store.RESIDENT_LIMIT, d1
	jsr store.configureAdaptive
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; configure
; A0=State. D0/CCR=status; others kept. Seal the active physical chunk.
seal	.block
	move.l a0, -(sp)
	lea State.Store(a0), a0
	jsr store.seal
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; seal
; A0=State,D1=start,D2=end. D0/CCR=status; others kept.
; Call only after successful semantic acknowledgement and all leases closed.
retire	.block
	move.l a0, -(sp)
	lea State.Store(a0), a0
	jsr store.retire
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; retire

; A0=State,A1=complete record,D0=bytes. D0/CCR=status,D1=global offset.
; Others preserved. Own the committed bytes and extend only the current region.
append	.block
	movem.l d2-d3/a0-a2, -(sp)
	movea.l a0, a2
	move.l State.Current(a2), d2
	cmp.l State.Count(a2), d2
	bhs.w bad
	move.l State.Bytes(a2), d3
	add.l d0, d3
	bcs.w bad
	lea State.Store(a2), a0
	jsr store.append
	bne.w done
	move.l d3, State.Bytes(a2)
	; A resumed acquisition can extend an earlier region across the hint.
	clr.l State.HintRow(a2)
	mulu.w #capture.REGION_BYTES, d2
	movea.l State.Regions+memory.Block.Pointer(a2), a0
	adda.l d2, a0
	move.l d3, capture.Region.End(a0)
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d3/a0-a2
	tst.l d0
	rts
	.bend  ; append

; A0=State,D1=offset,D2=file for empty-region disambiguation.
; D0/CCR=status,A0=borrowed region; other registers preserved.
; Nonempty regions match [Base,End); an empty region matches only its file.
locate	.block
	movem.l d3/a1, -(sp)
	movea.l a0, a1
	move.l State.HintRow(a1), d0
	beq.w scan
	; All earlier regions were skipped at HintOffset. Their ends and any
	; empty matches at that offset cannot win at a strictly higher offset.
	cmp.l State.HintOffset(a1), d1
	bls.w scan
	movea.l State.Regions+memory.Block.Pointer(a1), a0
	lea -1(a0, d0.l), a0
	cmp.l capture.Region.End(a0), d1
	blo.w good
scan
	move.l State.Count(a1), d3
	movea.l State.Regions+memory.Block.Pointer(a1), a0
next
	tst.l d3
	beq.w bad
	cmp.l capture.Region.Base(a0), d1
	blo.w bad
	cmp.l capture.Region.End(a0), d1
	blo.w found
	bne.w advance
	cmp.l capture.Region.Base(a0), d1
	bne.w advance
	cmp.l capture.Region.File(a0), d2
	beq.w good
advance
	adda.w #capture.REGION_BYTES, a0
	subq.l #1, d3
	bra.w next
found
	move.l a0, d0
	sub.l State.Regions+memory.Block.Pointer(a1), d0
	beq.w good  ; the first row already has a direct path
	addq.l #1, d0
	move.l d0, State.HintRow(a1)
	move.l d1, State.HintOffset(a1)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3/a1
	tst.l d0
	rts
	.bend  ; locate

; A0=State,A1=borrowed region,D1=global offset. D0/CCR=status,
; A0=pinned physical Block,D1=local handle,D2=global chunk/region end.
; Others preserved. Release with the original offset, before append/retire.
acquire	.block
	movem.l d3-d5/a1, -(sp)
	move.l d1, d5
	move.l capture.Region.End(a1), d4
	lea State.Store(a0), a0
	jsr store.acquireBlock
	bne.w done
	movea.l a1, a0
	addq.l #1, d1
	add.l d5, d2
	cmp.l d4, d2
	bls.w done
	move.l d4, d2
done
	movem.l (sp)+, d3-d5/a1
	tst.l d0
	rts
	.bend  ; acquire

; A0=State,D1=original global offset. Preserve every register and CCR,
; including the original consumer failure. Invalid lease is latched by Store.
releaseView	.block
	move.w ccr, -(sp)
	movem.l d0/a0, -(sp)
	lea State.Store(a0), a0
	jsr store.releaseOffset
	movem.l (sp)+, d0/a0
	move.w (sp)+, ccr
	rts
	.bend  ; releaseView

; A0=State after successful publication. Release all captures only when no
; physical lease remains; refusal preserves payload/regions for the borrower.
; D0/CCR=status, other registers preserved. Stable State descriptor becomes empty.
retireAll	.block
	move.l a0, -(sp)
	lea State.Store(a0), a0
	jsr store.quiescent
	movea.l (sp), a0
	bne.w done
	bsr.w cleanup
	moveq #0, d0
done
	movea.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; retireAll

; A0=State. Release all owned storage, including partial acquisition.
; All registers preserved; CCR unspecified. Safe after failure/repeated calls.
cleanup	.block
	movem.l d0-d2/a0-a2, -(sp)
	movea.l a0, a2
	lea State.Store(a2), a0
	jsr store.cleanup
	lea State.Regions(a2), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.Line(a2), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	clr.l State.Count(a2)
	clr.l State.Current(a2)
	clr.l State.Bytes(a2)
	clr.l State.HintRow(a2)
	lea State.Request(a2), a1
	move.w #capture.FRAME_BYTES-1, d0
clearRequest
	clr.b (a1)+
	dbra d0, clearRequest
	movem.l (sp)+, d0-d2/a0-a2
	rts
	.bend  ; cleanup
	.endsection
	.endmodule
