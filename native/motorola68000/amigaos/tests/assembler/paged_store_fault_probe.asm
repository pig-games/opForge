; Allocation rollback proof; its harness injects one failure at the second
; payload allocation in a copied pager source. Production has no fault switch.
; @opforge-owner: opforge.tests.assembler.paged_store_fault_probe
	.module opforge.tests.assembler.paged_store_fault_probe
	.cpu 68020
	.use opforge.platform.paged_store as store
	.use opforge.platform.memory as memory
	.pub
	.section code, kind=code
; No inputs. D0/CCR=status; others preserved. Always releases partial ownership.
run	.block
	movem.l d1-d7/a0-a3, -(sp)
	lea State, a0
	jsr store.cleanup
	move.l #8, store.State.Limit(a0)
	lea Source, a1
	moveq #4, d0
	jsr store.append
	bne.w bad
	tst.l d1
	bne.w bad
	jsr store.seal
	bne.w bad
	moveq #0, d1
	jsr store.acquire
	bne.w bad
	move.l a1, d7
	move.l d3, d1
	jsr store.releaseView
	bne.w bad
	bsr.w copiedFirst
	bne.w bad
	; Directory growth is allowed; a failed payload owns no published row.
	lea Source+4, a1
	moveq #4, d0
	jsr store.append
	beq.w bad
	tst.l d1
	bne.w bad
	cmpi.l #store.FAILURE_ALLOCATION, store.State.Failure(a0)
	bne.w bad
	cmpi.l #4, store.State.LogicalUsed(a0)
	bne.w bad
	cmpi.l #store.ROW_BYTES, store.State.Directory+memory.Block.Used(a0)
	bne.w bad
	cmpi.l #store.PAGE_BYTES, store.State.Reserved(a0)
	bne.w bad
	movea.l store.State.Directory+memory.Block.Pointer(a0), a2
	cmp.l store.Row.Storage+memory.Block.Pointer(a2), d7
	bne.w bad
	cmpi.l #4, store.Row.Storage+memory.Block.Used(a2)
	bne.w bad
	lea store.ROW_BYTES(a2), a3
	tst.l store.Row.Storage+memory.Block.Pointer(a3)
	bne.w bad
	tst.l store.Row.Storage+memory.Block.Capacity(a3)
	bne.w bad
	tst.l store.Row.Storage+memory.Block.Used(a3)
	bne.w bad
	bsr.w copiedFirst
	bne.w bad
	; Retry commits at the next dense offset and keeps every earlier byte.
	lea Source+4, a1
	moveq #4, d0
	jsr store.append
	bne.w bad
	cmpi.l #4, d1
	bne.w bad
	cmpi.l #8, store.State.LogicalUsed(a0)
	bne.w bad
	moveq #0, d1
	jsr store.acquire
	bne.w bad
	cmpa.l d7, a1
	bne.w bad
	cmpi.l #$12345678, (a1)
	bne.w bad
	move.l d3, d1
	jsr store.releaseView
	bne.w bad
	moveq #4, d1
	jsr store.acquire
	bne.w bad
	cmpi.l #4, d2
	bne.w bad
	cmpi.l #$abcdef01, (a1)
	bne.w bad
	move.l d3, d1
	jsr store.releaseView
	bne.w bad
	bsr.w copiedFirst
	bne.w bad
	; The owner limit remains independent of allocation and page budgets.
	lea Source, a1
	moveq #1, d0
	jsr store.append
	beq.w bad
	tst.l d1
	bne.w bad
	cmpi.l #8, store.State.LogicalUsed(a0)
	bne.w bad
	moveq #0, d6
	bra.w finish
bad
	moveq #1, d6
finish
	jsr store.cleanup
	move.l d6, d0
	movem.l (sp)+, d1-d7/a0-a3
	tst.l d0
	rts
	.bend  ; run

; Read the existing first row around the original append allocation fault.
; This is not a reload/IO fault: the preserved payload remains resident.
copiedFirst	.block
	movem.l d1/a1, -(sp)
	move.l #$a5a5a5a5, Copied
	lea Copied, a1
	moveq #0, d1
	moveq #4, d0
	jsr store.copy
	bne.w done
	cmpi.l #$12345678, Copied
	bne.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1/a1
	tst.l d0
	rts
	.bend  ; copiedFirst
	.endsection
	.priv
	.section data, kind=data
	.align 4
Source	.long $12345678, $abcdef01
	.endsection
	.section bss, kind=bss
	.align 4
State	.res byte, store.STATE_BYTES
Copied	.res long, 1
	.endsection
	.endmodule
