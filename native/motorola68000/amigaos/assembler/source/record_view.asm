; Borrowed packed-record views over contiguous buffers or a bounded page store.
; Frames own leases only; their buffer or store owner must outlive use.
; @opforge-owner: opforge.assembler.source.record_view
	.module opforge.assembler.source.record_view
	.cpu 68020
	.use opforge.platform.paged_store as store
	.pub
Frame	.struct
Bytes	.long ?
Offset	.long ?
Buffer	.long ?
Store	.long ?
Lease	.long ?
WindowStart	.long ?
WindowEnd	.long ?
WindowPointer	.long ?
.endstruct
FRAME_BYTES = Frame.WindowPointer+4
STATUS_OK = 0
STATUS_BAD = 1
STATUS_EOF = 2
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=zero/live Frame,A1=borrowed buffer,D0=bytes. D0/CCR=status;
; other registers preserved. Release an existing lease, then clear cache.
; A nonempty buffer requires a nonzero pointer. Frame owns no payload allocation.
initBuffer	.block
	movem.l d1-d2/a0-a1, -(sp)
	move.l d0, d2
	beq.w valid
	move.l a1, d0
	beq.w bad
	add.l d2, d0
	bcs.w bad
valid
	bsr.w finish
	bne.w done
	bsr.w clear
	move.l a1, Frame.Buffer(a0)
	move.l d2, Frame.Bytes(a0)
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	movem.l (sp)+, d1-d2/a0-a1
	tst.l d0
	rts
	.bend  ; initBuffer

; A0=zero/live Frame,A1=borrowed configured store State. D0/CCR=status;
; other registers preserved. Snapshot its logical extent; append after init is
; outside this view. Release an existing lease and clear all cache state.
initStore	.block
	movem.l d1/a0-a1, -(sp)
	move.l a1, d0
	beq.w bad
	bsr.w finish
	bne.w done
	bsr.w clear
	move.l a1, Frame.Store(a0)
	move.l store.State.LogicalUsed(a1), d1
	move.l d1, Frame.Bytes(a0)
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; initStore

; A0=Frame,D1=logical offset. D0/CCR=0 success,1 invalid,2 exact EOF.
; Success A1=borrowed pointer,D2=remaining contiguous bytes.
; Failure/EOF clear A1/D2. All other registers, including D1/D3, preserved.
; Repeated forward seeks reuse the current page lease.
seek	.block
	movem.l d1/d3-d7/a0/a2-a4, -(sp)
	movea.l a0, a4
	cmp.l Frame.Bytes(a4), d1
	bhi.w bad
	beq.w eof
	move.l d1, Frame.Offset(a4)
	move.l Frame.Bytes(a4), d6
	move.l d1, d5
	sub.l d1, d6
	move.l Frame.Store(a4), d0
	beq.w buffer
	move.l Frame.Lease(a4), d0
	beq.w fault
	cmp.l Frame.WindowStart(a4), d5
	blo.w fault
	cmp.l Frame.WindowEnd(a4), d5
	blo.w cached
fault
	movea.l a4, a0
	bsr.w finish
	bne.w failed
	movea.l Frame.Store(a4), a0
	move.l d5, d1
	jsr store.acquire
	bne.w failed
	move.l d3, Frame.Lease(a4)
	move.l a1, Frame.WindowPointer(a4)
	move.l d5, Frame.WindowStart(a4)
	add.l d5, d2
	move.l d2, Frame.WindowEnd(a4)
cached
	movea.l Frame.WindowPointer(a4), a1
	move.l d5, d0
	sub.l Frame.WindowStart(a4), d0
	adda.l d0, a1
	move.l Frame.WindowEnd(a4), d2
	sub.l d5, d2
	bra.w bounded
buffer
	movea.l Frame.Buffer(a4), a1
	adda.l d5, a1
	move.l Frame.Bytes(a4), d2
	sub.l d5, d2
bounded
	cmp.l d6, d2
	bls.w good
	move.l d6, d2
good
	moveq #STATUS_OK, d0
	bra.w done
eof
	move.l d1, Frame.Offset(a4)
	moveq #STATUS_EOF, d0
	bra.w noView
bad
	moveq #STATUS_BAD, d0
	bra.w noView
failed
	moveq #STATUS_BAD, d0
noView
	suba.l a1, a1
	moveq #0, d2
done
	movem.l (sp)+, d1/d3-d7/a0/a2-a4
	tst.l d0
	rts
	.bend  ; seek

; A0=Frame. Mark the current leased store page dirty; a buffer is already owned
; by its caller and needs no writeback. D0/CCR=status; others preserved.
changed	.block
	movem.l d1/a0, -(sp)
	move.l Frame.Store(a0), d0
	beq.w good
	move.l Frame.Lease(a0), d1
	beq.w bad
	movea.l d0, a0
	jsr store.commitView
	bra.w done
good
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_BAD, d0
done
	movem.l (sp)+, d1/a0
	tst.l d0
	rts
	.bend  ; changed

; A0=Frame. Release its current lease, preserving Bytes/Offset.
; D0/CCR=status; all other registers preserved. Idempotent; owns no payload.
finish	.block
	movem.l d1/a0-a1, -(sp)
	movea.l a0, a1
	move.l Frame.Lease(a1), d1
	beq.w good
	movea.l Frame.Store(a1), a0
	jsr store.releaseView
	bne.w done
	clr.l Frame.Lease(a1)
	clr.l Frame.WindowPointer(a1)
	clr.l Frame.WindowStart(a1)
	clr.l Frame.WindowEnd(a1)
good
	moveq #STATUS_OK, d0
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; finish
	.priv
; A0=Frame. Clear fields after lease release. D0 clobbered; others preserved.
clear	.block
	movem.l d1/a0, -(sp)
	move.w #FRAME_BYTES/4-1, d1
next
	clr.l (a0)+
	dbra d1, next
	movem.l (sp)+, d1/a0
	rts
	.bend  ; clear
	.endsection
	.endmodule
