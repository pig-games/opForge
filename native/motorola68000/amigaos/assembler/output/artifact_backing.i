; @opforge-owner: opforge.assembler.output.artifacts
; The measured Hunk payload is a dense logical byte image. Use the existing
; scratch owner for source-order writes and file-order reads, with no second
; image allocation. Flat projections, listings and the archive linker need
; directly addressable bytes and continue to use resident output.
	.pub
; Attach a bounded payload store and publish its callback in the assembly frame.
; A0=configured State, A1=existing capture directory, D0=measured bytes.
; D0/CCR=status, other registers preserved. finish owns cleanup on all paths.
configureBacking	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	move.l d0, d7
	ble.w bad
	movea.l a1, a2
	cmpa.l #0, a2
	beq.w bad
	move.w State.Options+Request.Kind(a6), d1
	cmpi.w #api.OUTPUT_SOURCE, d1
	beq.w hunkOutput
	cmpi.w #api.OUTPUT_HUNK, d1
	beq.w hunkOutput
	cmpi.w #api.OUTPUT_OBJECT, d1
	bne.w bad
hunkOutput
	movea.l State.Options+Request.Assembly(a6), a5
	tst.l assembly.Frame.Listing(a5)
	bne.w bad
	movea.l assembly.Frame.Sections(a5), a0
	tst.w sections.State.OutputSeen(a0)
	beq.w bad
	tst.w sections.State.FlatRequested(a0)
	bne.w bad
	movea.l State.Options+Request.Libraries(a6), a0
	cmpa.l #0, a0
	beq.w prepare
	tst.l linklib.State.Records+memory.Block.Used(a0)
	bne.w bad
prepare
	; Batch file writes independently of the payload store's page size.
	; Keep both the measured payload and mandatory headroom available.
	lea State.TextBuffer(a6), a0
	tst.l memory.Block.Pointer(a0)
	bne.w buffer
	move.l d7, d1
	move.l #PACKED_BYTES+STREAM_BYTES, d0
	jsr memory.tryOptionalFast
	beq.w buffer
	move.l #pages.PAGE_BYTES+STREAM_BYTES, d0
	jsr memory.tryOptionalFast
	beq.w buffer
	move.l #pages.PAGE_BYTES, d0
	jsr memory.tryOptionalFast
buffer
	; Only the first STREAM_BYTES are used as zeros during paged appends.
	bsr.w reserveStream
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	move.w #STREAM_BYTES/4-1, d0
clear
	clr.l (a1)+
	dbra d0, clear
	lea State.Backing(a6), a0
	jsr pages.cleanup
	movea.l State.Options+Request.DosBase(a6), a1
	; Payload replay scans the entire image. A partial cache can evict
	; the next read before it is used. Only defer writes if the measured
	; payload fits above the allocator's Fast RAM reserve. The page owner
	; still checks each allocation and can spill under memory pressure.
	jsr memory.optionalFastBytes
	cmp.l d7, d0
	blo.w stream
	move.l #pages.PAGE_BYTES, d0
	move.l #pages.RESIDENT_LIMIT, d1
	moveq #0, d2
	jsr pages.configureAdaptive
	bra.w configured
stream
	move.l #pages.PAGE_BYTES, d0
	jsr pages.configure
configured
	tst.l d0
	bne.w bad
	move.l d7, pages.State.Limit(a0)
	move.l d7, assembly.Frame.Capacity(a5)
	move.l a6, assembly.Frame.Output(a5)
	move.l #storePayload, assembly.Frame.Store(a5)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; configureBacking

	.priv
; A3=assembly.Frame, A0=bytes or zero, D0=count, D1=routed offset.
; D0/CCR=status, others preserved. Gaps arise when a later section is
; visited before all bytes of an earlier one. Fill them before seeking.
storePayload	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l assembly.Frame.Output(a3), a6
	movea.l State.TextBuffer+memory.Block.Pointer(a6), a4
	lea State.Backing(a6), a2
	movea.l a0, a5
	move.l d0, d7
	beq.w good
	move.l d1, d6
	add.l d1, d0
	bcs.w bad
	cmp.l pages.State.Limit(a2), d0
	bhi.w bad
next
	movea.l a2, a0
	move.l d6, d5
	sub.l pages.State.LogicalUsed(a2), d5
	bcs.w overwrite
	beq.w append
	movea.l a4, a1
	bsr.w appendChunk
	bne.w bad
	bra.w next
append
	move.l d7, d5
	movea.l a5, a1
	cmpa.l #0, a1
	bne.w sourceReady
	movea.l a4, a1
sourceReady
	bsr.w appendChunk
	bne.w bad
	bra.w advance
overwrite
	move.l d6, d1
	jsr pages.acquire
	bne.w bad
	move.l d2, d5
	cmp.l d7, d5
	bls.w span
	move.l d7, d5
span
	move.l d5, d0
	movea.l a5, a3
	cmpa.l #0, a3
	beq.w zero
	bsr.w copySpan
	bra.w changed
zero
	clr.b (a1)+
	subq.l #1, d0
	bne.w zero
changed
	move.l d3, d1
	jsr pages.commitView
	move.l d0, d4
	jsr pages.releaseView
	or.l d4, d0
	bne.w bad
advance
	cmpa.l #0, a5
	beq.w offset
	adda.l d5, a5
offset
	add.l d5, d6
	sub.l d5, d7
	bne.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; storePayload

; A0=pages.State, A1=bytes, D5=remaining. Return D5=chunk, D0/CCR=status, D1=handle.
; Stay within both the zero buffer and normal (non-dedicated) page appends.
appendChunk	.block
	cmpi.l #STREAM_BYTES, d5
	bls.w append
	move.l #STREAM_BYTES, d5
append
	move.l d5, d0
	jmp pages.append
	.bend  ; appendChunk

; A6=State, after successful generator initialization. Clobbers A0 and CCR.
bindHunkBacking	.block
	lea State.Backing(a6), a0
	tst.l pages.State.Configured(a0)
	beq.w done
	; Keep header validation independent of available RAM. Only replay
	; may use the extra space, after begin has checked the normal limit.
	move.l State.TextBuffer+memory.Block.Capacity(a6), State.HunkStream+hunk_stream.Frame.Capacity(a6)
	move.l #readPayload, State.HunkStream+hunk_stream.Frame.ReadPayload(a6)
	move.l a0, State.HunkStream+hunk_stream.Frame.ReadContext(a6)
done
	rts
	.bend  ; bindHunkBacking

; A3=pages.State, A2=address of section start, D1=relative offset.
; Fill A1 with up to D2 bytes and release the lease before DOS sees the
; chunk. D0/CCR=status, D1=positive count on success, others preserved.
readPayload	.block
	movem.l d2-d5/a0-a3, -(sp)
	movea.l a3, a0
	add.l (a2), d1
	bcs.w bad
	movea.l a1, a2
	move.l d2, d5
	jsr pages.acquire
	bne.w bad
	cmp.l d5, d2
	bhs.w span
	move.l d2, d5
span
	move.l d5, d0
	movea.l a1, a3
	movea.l a2, a1
	bsr.w copySpan
	move.l d3, d1
	jsr pages.releaseView
	bne.w bad
	move.l d5, d1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d5/a0-a3
	tst.l d0
	rts
	.bend  ; readPayload

; Copy D0 bytes from A3 to A1, advancing both. Scratch D4.
copySpan	.block
	; Bulk copies dominate full-page replay. Branch once per 32 bytes.
	move.l d0, d4
	lsr.l #5, d4
	beq.w remainder
groups
	.for 8
	move.l (a3)+, (a1)+
	.endfor
	subq.l #1, d4
	bne.w groups
remainder
	andi.l #31, d0
	move.l d0, d4
	lsr.l #2, d4
	beq.w tail
longs
	move.l (a3)+, (a1)+
	subq.l #1, d4
	bne.w longs
tail
	andi.l #3, d0
	beq.w done
bytes
	move.b (a3)+, (a1)+
	subq.l #1, d0
	bne.w bytes
done
	rts
	.bend  ; copySpan
