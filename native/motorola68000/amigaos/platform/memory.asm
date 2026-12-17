; Bounded raw blocks owned by the assembler caller.
; @opforge-owner: opforge.platform.memory
	.module opforge.platform.memory
	.cpu 68020
	.use amigaos.exec as exec
	.include "../debug/memory_telemetry.i"
	.include "../debug/capture_telemetry.i"
	.include "../debug/capture_lifetime.i"
	.include "../debug/hotspot_telemetry.i"
	.pub
Block	.struct
Pointer	.long ?
Capacity	.long ?
Used	.long ?
.endstruct
LIMIT = 1048576
LIMIT_FAILURE = 64
ALLOC_FAILURE = 128
	.priv
FAST_HEADROOM = 8*1024*1024
	.pub
.ifdef OPFORGE_BUILD_HUNK_LIBRARY
	.section hunk_memory_code, kind=code
.else
	.section code, kind=code
.endif
; A0=zero-initialized Block, D0=minimum capacity. Preserves other registers.
; D0/CCR=status. Growth doubles from 256 bytes, capped at LIMIT. Old storage
; survives allocation failure; copy overlap contributes to telemetry peak.
reserve	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	cmp.l Block.Capacity(a4), d0
	bls.w good
	cmpi.l #LIMIT, d0
	bhi.w bad
	move.l #256, d4
sizeLoop
	cmp.l d0, d4
	bhs.w allocate
	add.l d4, d4
	bra.w sizeLoop
allocate
	bsr.w grow
	bra.w done
good
	moveq #0, d0
	bra.w done
bad
	.MEMORY_FAILURE #LIMIT_FAILURE, d0, Block.Capacity(a4), Block.Used(a4)
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; reserve

; A0=Block,D0=minimum capacity,D1=caller-owned capacity limit (unsigned).
; Preserves other registers; D0/CCR=status. Growth doubles from min(256,limit)
; and clamps to the limit without overflow. Existing capacity is never shrunk;
; an over-limit request or failed allocation leaves the block intact.
reserveBounded	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	cmp.l d1, d0
	bhi.w bad
	cmp.l Block.Capacity(a4), d0
	bls.w good
	move.l #256, d4
	cmp.l d1, d4
	bls.w sizeLoop
	move.l d1, d4
sizeLoop
	cmp.l d0, d4
	bhs.w allocate
	add.l d4, d4
	bcs.w capped
	cmp.l d1, d4
	bls.w sizeLoop
capped
	move.l d1, d4
	bra.w sizeLoop
allocate
	bsr.w grow
	bra.w done
good
	moveq #0, d0
	bra.w done
bad
	.MEMORY_FAILURE #LIMIT_FAILURE, d0, Block.Capacity(a4), Block.Used(a4)
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; reserveBounded

; A0=Block,D0=minimum capacity <=LIMIT. Preserve other registers; D0/CCR=status.
; Growth rounds up to eight bytes, retains Used and copies its existing bytes.
; Existing capacity is never shrunk; failed allocation leaves the block intact.
reserveExact	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	cmpi.l #LIMIT, d0
	bhi.w bad
	cmp.l Block.Capacity(a4), d0
	bls.w good
	move.l d0, d4
	addq.l #7, d4
	andi.l #$fffffff8, d4
	bsr.w grow
	bra.w done
good
	moveq #0, d0
	bra.w done
bad
	.MEMORY_FAILURE #LIMIT_FAILURE, d0, Block.Capacity(a4), Block.Used(a4)
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; reserveExact

; D0=free Fast RAM above the headroom for the ordinary build and other tasks.
; Other registers preserved. The amount is advisory.
optionalFastBytes	.block
	movem.l d1/a0-a1/a6, -(sp)
	movea.l exec.BASE_ADDRESS.w, a6
	moveq #exec.MEMF_FAST, d1
	.exec.availMem base=a6
	subi.l #FAST_HEADROOM, d0
	bcc.w done
	moveq #0, d0
done
	movem.l (sp)+, d1/a0-a1/a6
	tst.l d0
	rts
	.bend  ; optionalFastBytes

; A0=Block with no allocated payload, D0=checked eight-byte-aligned capacity.
; D0/CCR=status. Used and other registers preserved, including on a miss.
tryOptional	.block
	move.l d1, -(sp)
	moveq #0, d1
	bsr.w allocateOptional
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; tryOptional

; Same contract as tryOptional, using Fast RAM above the mandatory headroom
; and the caller's extra headroom in D1.
tryOptionalFast	.block
	movem.l d1-d2, -(sp)
	move.l d0, d2
	bsr.w optionalFastBytes
	sub.l d1, d0
	bcs.w miss
	cmp.l d2, d0
	blo.w miss
	move.l d2, d0
	moveq #exec.MEMF_FAST, d1
	bsr.w allocateOptional
	bra.w done
miss
	moveq #1, d0
done
	movem.l (sp)+, d1-d2
	tst.l d0
	rts
	.bend  ; tryOptionalFast

	.priv
; D1 adds an Exec memory requirement to the shared optional allocation.
allocateOptional	.block
	movem.l d1-d2/a0-a2/a6, -(sp)
	movea.l a0, a2
	move.l d0, d2
	ori.l #(exec.MEMF_CLEAR|exec.MEMF_PUBLIC), d1
	.exec.allocMem
	tst.l d0
	beq.w miss
	move.l d0, Block.Pointer(a2)
	move.l d2, Block.Capacity(a2)
	.MEMORY_ALLOC d2
	.CAPTURE_LIFE_ALLOC d2
	.CAPTURE_GROW #0, #0, d2
	moveq #0, d0
	bra.w done
miss
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a2/a6
	tst.l d0
	rts
	.bend  ; allocateOptional

	.pub
; A0=Block. Free owned allocation and clear pointer/capacity; Used retained.
; Preserves all registers; CCR unspecified. Safe for an empty block.
release	.block
	movem.l d0-d1/a0-a2/a6, -(sp)
	movea.l a0, a2
	move.l Block.Pointer(a0), d0
	beq.w done
	movea.l d0, a1
	move.l Block.Capacity(a0), d0
	.MEMORY_FREE d0
	.CAPTURE_LIFE_FREE d0
	.exec.freeMem
	clr.l Block.Pointer(a2)
	clr.l Block.Capacity(a2)
done
	movem.l (sp)+, d0-d1/a0-a2/a6
	rts
	.bend  ; release
	.priv

; A4=Block,D4=new capacity greater than its current capacity, caller-validated.
; D0/CCR=status; clobbers D1-D2/A0-A1/A5-A6. Used remains unchanged.
; Allocate before releasing old storage so failure preserves all block state.
grow	.block
	.HOTSPOT_ENTER #HOTSPOT_BLOCK_GROW
	.MEMORY_GROWTH_BEGIN #0, #1
	.MEMORY_GROWTH_END #0
	.MEMORY_GROWTH_BEGIN #1, d4
	.exec.allocMem bytes=d4, flags=#(exec.MEMF_CLEAR|exec.MEMF_PUBLIC)
	.MEMORY_GROWTH_END #1
	tst.l d0
	beq.w bad
	movea.l d0, a5
	.MEMORY_ALLOC d4
	.CAPTURE_LIFE_ALLOC d4
	.CAPTURE_GROW Block.Used(a4), Block.Capacity(a4), d4
	movea.l Block.Pointer(a4), a0
	movea.l a5, a1
	.MEMORY_GROWTH_BEGIN #2, Block.Used(a4)
	move.l Block.Used(a4), d2
	beq.w copied
	; The two live allocations are disjoint. Keep the longword pair
	; adjacent for hosts that fuse it. Large blocks need a 32-bit count.
	move.l d2, d1
	lsr.l #3, d1
	beq.s tail
pairs
	move.l (a0)+, (a1)+
	move.l (a0)+, (a1)+
	subq.l #1, d1
	bne.s pairs
	andi.l #7, d2
	beq.s copied
tail
	move.b (a0)+, (a1)+
	subq.l #1, d2
	bne.s tail
copied
	.MEMORY_GROWTH_END #2
	movea.l a4, a0
	.MEMORY_GROWTH_BEGIN #3, Block.Capacity(a4)
	bsr.w release
	.MEMORY_GROWTH_END #3
	move.l a5, Block.Pointer(a4)
	move.l d4, Block.Capacity(a4)
	moveq #0, d0
	.HOTSPOT_LEAVE #HOTSPOT_BLOCK_GROW
	rts
bad
	.MEMORY_FAILURE #ALLOC_FAILURE, d4, Block.Capacity(a4), Block.Used(a4)
	moveq #1, d0
	.HOTSPOT_LEAVE #HOTSPOT_BLOCK_GROW
	rts
	.bend  ; grow
	.endsection
	.endmodule
