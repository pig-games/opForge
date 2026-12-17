; Growing a block must copy exactly Used bytes, even across a 16-bit group count.
; @opforge-owner: opforge.tests.assembler.memory_growth_probe
	.module opforge.tests.assembler.memory_growth_probe
	.cpu 68020
	.use opforge.platform.memory as memory
	.pub
	.section code, kind=code
; No inputs. D0/CCR=0 on success or the one-based failing case. Preserves
; other registers and releases the current block on all exits.
run	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea Storage, a0
	lea Lengths, a2
	moveq #0, d7
next
	move.l (a2)+, d3
	bmi.w passed
	addq.l #1, d7
	move.l d3, d0
	addq.l #8, d0
	jsr memory.reserveExact
	bne.w failed
	move.l d3, memory.Block.Used(a0)
	movea.l memory.Block.Pointer(a0), a1
	move.l d3, d1
	addq.l #8, d1
	; Poison eight unused bytes too, to catch rounded-up copies.
	moveq #1, d2
fill
	move.b d2, (a1)+
	ror.b #1, d2
	subq.l #1, d1
	bne.w fill
	move.l memory.Block.Capacity(a0), d4
	addq.l #8, d4
	move.l d4, d0
	jsr memory.reserveExact
	bne.w failed
	cmp.l memory.Block.Capacity(a0), d4
	bne.w failed
	cmp.l memory.Block.Used(a0), d3
	bne.w failed
	movea.l memory.Block.Pointer(a0), a1
	moveq #1, d2
	move.l d3, d1
	beq.w suffix
check
	cmp.b (a1)+, d2
	bne.w failed
	ror.b #1, d2
	subq.l #1, d1
	bne.w check
suffix
	moveq #7, d1
zero
	tst.b (a1)+
	bne.w failed
	dbra d1, zero
	jsr memory.release
	clr.l memory.Block.Used(a0)
	bra.w next
failed
	jsr memory.release
	move.l d7, d0
	bra.w done
passed
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; run
	.endsection
	.priv
	.section data, kind=data
	.align 4
Lengths	.long 0, 1, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17
	.long 65535, 65536, 65537, 524287, 524288, 524297, -1
	.endsection
	.section bss, kind=bss
	.align 4
Storage	.res byte, memory.Block.Used+4
	.endsection
	.endmodule
