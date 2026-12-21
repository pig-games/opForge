; Focused storage checks, independent of target instruction semantics.
; @opforge-owner: opforge.tests.assembler.capture_store_probe
	.module opforge.tests.assembler.capture_store_probe
	.cpu 68020
	.use opforge.platform.paged_store as store
	.use opforge.platform.memory as memory
	.pub
	.section code, kind=code
; No inputs. D0/CCR=0 success,84 storage/handle failure,85 cleanup failure.
; Other registers preserved. Always releases probe allocations before returning.
run	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea State, a0
	jsr store.cleanup
	bsr.w copiedReads
	bne.w failed
	jsr store.cleanup
	lea Source, a1
	move.l #$12345678, (a1)
	move.l #4095, d0
	jsr store.append
	bne.w failed
	tst.l d1
	bne.w failed
	bsr.w resolved
	bne.w failed
	move.l memory.Block.Pointer(a1), d7
	cmpi.l #4095, d2
	bne.w failed
	; Enough rows to move the directory. Regions share the same global store;
	; no caller-region marker affects physical placement or handle allocation.
	moveq #1, d6
appendLoop
	lea Source, a1
	move.l #4095, d0
	jsr store.append
	bne.w failed
	move.l d6, d5
	lsl.l #8, d5
	lsl.l #4, d5
	sub.l d6, d5
	cmp.l d5, d1
	bne.w failed
	addq.l #1, d6
	cmpi.l #160, d6
	blo.w appendLoop
	cmpi.l #655200, store.State.LogicalUsed(a0)
	bne.w failed
	cmpi.l #655360, store.State.Reserved(a0)
	bne.w failed
	moveq #0, d1
	bsr.w resolved
	bne.w failed
	cmp.l memory.Block.Pointer(a1), d7
	bne.w failed
	cmpi.l #32760, d2
	bne.w failed
	movea.l d7, a2
	cmpi.l #$12345678, (a2)
	bne.w failed
	; Last byte of one chunk and first byte of the next are adjacent handles.
	move.l #32759, d1
	bsr.w resolved
	bne.w failed
	cmpi.l #32759, d1
	bne.w failed
	cmpi.l #1, d2
	bne.w failed
	moveq #2, d0
	move.l #32759, d1
	bsr.w rejectCopy
	bne.w failed
	move.l #32760, d1
	bsr.w resolved
	bne.w failed
	tst.l d1
	bne.w failed
	; A dedicated extent is exact (memory rounds allocation to eight bytes).
	lea Source, a1
	move.l #5000, d0
	jsr store.append
	bne.w failed
	cmpi.l #655200, d1
	bne.w failed
	bsr.w resolved
	bne.w failed
	cmpi.l #5000, memory.Block.Capacity(a1)
	bne.w failed
	cmpi.l #5000, d2
	bne.w failed
	; Small records following a dedicated record start a fresh shared chunk.
	lea Source, a1
	moveq #3, d0
	jsr store.append
	bne.w failed
	cmpi.l #660200, d1
	bne.w failed
	bsr.w resolved
	bne.w failed
	cmpi.l #3, d2
	bne.w failed
	cmpi.l #32768, memory.Block.Capacity(a1)
	bne.w failed
	move.l #660202, d1
	bsr.w resolved
	bne.w failed
	cmpi.l #2, d1
	bne.w failed
	cmpi.l #1, d2
	bne.w failed
	move.l #660203, d1
	bsr.w resolved
	beq.w failed
	moveq #-1, d1
	bsr.w resolved
	beq.w failed
	lea Source, a1
	moveq #0, d0
	jsr store.append
	beq.w failed
	move.l #memory.LIMIT+1, d0
	jsr store.append
	beq.w failed
	cmpi.l #660203, store.State.LogicalUsed(a0)
	bne.w failed
	; Three owners share one chunk and retire out of order. A failed lease
	; or overlapping retirement preserves ownership; appends keep global offsets.
	jsr store.cleanup
	moveq #3, d6
owners
	lea Source, a1
	moveq #4, d0
	jsr store.append
	bne.w failed
	subq.l #1, d6
	bne.w owners
	moveq #4, d1
	moveq #8, d2
	jsr store.retire
	bne.w failed
	cmpi.l #32768, store.State.Reserved(a0)
	bne.w failed
	lea Source, a2
	moveq #4, d0
	moveq #0, d1
	bsr.w expectCopy
	bne.w failed
	moveq #5, d0
	moveq #0, d1
	bsr.w rejectCopy
	bne.w failed
	cmpi.l #store.FAILURE_RANGE, store.State.Failure(a0)
	bne.w failed
	moveq #1, d0
	moveq #4, d1
	bsr.w rejectCopy
	bne.w failed
	lea Source, a2
	moveq #4, d0
	moveq #8, d1
	bsr.w expectCopy
	bne.w failed
	moveq #0, d1
	bsr.w resolved
	bne.w failed
	cmpi.l #4, d2
	bne.w failed
	moveq #4, d1
	bsr.w resolved
	beq.w failed
	moveq #8, d1
	jsr store.acquireBlock
	bne.w failed
	moveq #8, d1
	moveq #12, d2
	jsr store.retire
	beq.w failed
	jsr store.releaseOffset
	moveq #0, d1
	moveq #4, d2
	jsr store.retire
	bne.w failed
	jsr store.retire
	beq.w failed
	moveq #8, d1
	moveq #12, d2
	jsr store.retire
	bne.w failed
	tst.l store.State.Reserved(a0)
	bne.w failed
	moveq #8, d1
	bsr.w resolved
	beq.w failed
	lea Source, a1
	moveq #4, d0
	jsr store.append
	bne.w failed
	cmpi.l #12, d1
	bne.w failed
	jsr store.seal
	bne.w failed
	tst.l store.State.Active(a0)
	bne.w failed
	moveq #0, d4
	bra.w finish
failed
	moveq #84, d4
finish
	jsr store.cleanup
	movea.l a0, a1
	move.l #store.STATE_BYTES/4-1, d3
cleared
	tst.l (a1)+
	bne.w cleanupFailed
	dbra d3, cleared
	jsr store.cleanup
	move.l d4, d0
	bra.w done
cleanupFailed
	moveq #85, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; run
	.priv
; Assert copy's complete register/stack/status contract on one success and one
; rejection. Snapshots belong only to this component probe.
COPY_ABI	.macro expected, failure
	movem.l d1-d7/a0-a6, CopyBefore
	move.l sp, CopySp
	jsr store.copy
	move.w ccr, CopyFlags
	move.l d0, CopyStatus
	movem.l d1-d7/a0-a6, CopyAfter
	move.l sp, d0
	cmp.l CopySp, d0
	bne.w invalid
	cmpi.l #.expected, CopyStatus
	bne.w invalid
	move.w CopyFlags, d0
	andi.w #4, d0
.if .expected == 0
	cmpi.w #4, d0
.else
	tst.w d0
.endif
	bne.w invalid
	lea CopyBefore, a0
	lea CopyAfter, a1
	moveq #13, d0
compare
	move.l (a0)+, d1
	cmp.l (a1)+, d1
	bne.w invalid
	dbra d0, compare
	movea.l CopySp, sp
	movem.l CopyBefore, d1-d7/a0-a6
	moveq #0, d0
	bra.w done
invalid
	movea.l CopySp, sp
	movem.l CopyBefore, d1-d7/a0-a6
	bra.w .failure
done
.endmacro

; Exercise the longword group and every tail boundary with both addresses odd.
; A later full retirement rejects any leaked success or short-read pin.
copiedReads	.block
	lea Source, a1
	moveq #0, d0
fill
	move.b d0, (a1)+
	addq.l #1, d0
	cmpi.l #40, d0
	blo.w fill
	lea Source, a1
	moveq #40, d0
	jsr store.append
	bne.w bad
	lea CopyLengths, a4
	moveq #7, d7
length
	moveq #0, d0
	move.b (a4)+, d0
	moveq #1, d1
	lea Source+1, a2
	bsr.w expectCopy
	bne.w bad
	dbra d7, length
	moveq #4, d0
	moveq #1, d1
	lea CopyBuffer+1, a1
	.COPY_ABI 0, bad
	bsr.w clearCopyBuffer
	moveq #0, d0
	moveq #1, d1
	lea CopyBuffer+1, a1
	.COPY_ABI 1, bad
	cmpi.l #store.FAILURE_RANGE, store.State.Failure(a0)
	bne.w bad
	moveq #0, d0
	bsr.w copyGuards
	bne.w bad
	moveq #40, d0
	moveq #1, d1
	bsr.w rejectCopy
	bne.w bad
	cmpi.l #store.FAILURE_RANGE, store.State.Failure(a0)
	bne.w bad
	moveq #-1, d0
	moveq #0, d1
	bsr.w rejectCopy
	bne.w bad
	moveq #1, d0
	moveq #40, d1
	bsr.w rejectCopy
	bne.w bad
	moveq #1, d0
	moveq #-1, d1
	bsr.w rejectCopy
	bne.w bad
	; A successful copy and a short read must leave a caller's pin intact.
	moveq #1, d1
	jsr store.acquire
	bne.w bad
	lea Source+1, a2
	moveq #36, d0
	bsr.w expectCopy
	bne.w bad
	moveq #40, d0
	bsr.w rejectCopy
	bne.w bad
	move.l d3, d1
	jsr store.releaseView
	bne.w bad
	moveq #1, d1
	jsr store.releaseOffset
	beq.w bad
	cmpi.l #store.FAILURE_LEASE, store.State.Failure(a0)
	bne.w bad
	moveq #0, d1
	moveq #40, d2
	jsr store.retire
	rts
bad
	moveq #1, d0
	rts
	.bend  ; copiedReads

; A0=store,D0=count,D1=offset,A2=independent expected bytes.
; All non-status registers preserved. Prefix and every unwritten tail byte guard.
expectCopy	.block
	movem.l d1-d6/a1-a3, -(sp)
	move.l d0, d5
	bsr.w clearCopyBuffer
	lea CopyBuffer+1, a1
	jsr store.copy
	bne.w bad
	move.l d5, d6
compare
	move.b (a2)+, d0
	cmp.b (a1)+, d0
	bne.w bad
	subq.l #1, d6
	bne.w compare
	move.l d5, d0
	bsr.w copyGuards
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d6/a1-a3
	tst.l d0
	rts
	.bend  ; expectCopy

; Same request inputs. Any rejected copy must leave the entire guard untouched.
rejectCopy	.block
	movem.l d1-d6/a1-a3, -(sp)
	bsr.w clearCopyBuffer
	lea CopyBuffer+1, a1
	jsr store.copy
	beq.w bad
	moveq #0, d0
	bsr.w copyGuards
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d6/a1-a3
	tst.l d0
	rts
	.bend  ; rejectCopy

; Guard setup preserves request count and every caller register.
clearCopyBuffer	.block
	movem.l d6/a3, -(sp)
	lea CopyBuffer, a3
	moveq #39, d6
fill
	move.b #$a5, (a3)+
	dbra d6, fill
	movem.l (sp)+, d6/a3
	rts
	.bend  ; clearCopyBuffer

; D0=written bytes (zero for rejection). D0/CCR=status; other registers kept.
copyGuards	.block
	movem.l a3, -(sp)
	lea CopyBuffer, a3
	cmpi.b #$a5, (a3)+
	bne.w bad
	adda.l d0, a3
tail
	cmpa.l #CopyBuffer+40, a3
	bhs.w good
	cmpi.b #$a5, (a3)+
	bne.w bad
	bra.w tail
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, a3
	tst.l d0
	rts
	.bend  ; copyGuards

; Validate a temporary view and release its pin before the next test operation.
; Preserve the former copied lookup outputs while exercising the shared lease API.
resolved	.block
	move.l d3, -(sp)
	jsr store.acquireBlock
	bne.w done
	move.l d1, -(sp)
	move.l d3, d1
	jsr store.releaseView
	move.l (sp)+, d1
done
	move.l (sp)+, d3
	tst.l d0
	rts
	.bend  ; resolved
	.endsection
	.section data, kind=data
CopyLengths	.byte 1, 2, 3, 4, 31, 32, 33, 36
	.endsection
	.section bss, kind=bss
	.align 4
CopyBuffer	.res byte, 40
CopyBefore	.res long, 14
CopyAfter	.res long, 14
CopySp	.res long, 1
CopyStatus	.res long, 1
CopyFlags	.res word, 1
	.align 4
State	.res byte, store.STATE_BYTES
Source	.res byte, 5000
	.endsection
	.endmodule
