; Check file identity before opening any member of an object output set.
; @opforge-owner: opforge.assembler.output.destinations
	.module opforge.assembler.output.destinations
	.cpu 68020
	.use amigaos.dos.interface as dos
	.use opforge.platform.memory as memory
	.use opforge.assembler.source.paths as paths
	.priv
Claim	.struct
Lock	.long ?
Tail	.res paths.CAPACITY
	.endstruct
CLAIM_BYTES = Claim.Tail+paths.CAPACITY
	.section code, kind=code
	.pub
; A0=NUL output path, A1=scratch Block, A2=physical origins Block,
; A3=packed asset paths Block, A6=DOS.
; D0/CCR=0 on success, 1 on conflict or error. Other registers preserved.
; The scratch block owns one shared lock per success until release.
claimPath	.block
	movem.l d1-d7/a0-a5, -(sp)
	movea.l a1, a5
	movea.l a2, a4
	move.l a3, d3
	move.l memory.Block.Used(a5), d7
	move.l d7, d0
	addi.l #CLAIM_BYTES, d0
	bcs.w bad
	move.l a0, -(sp)
	movea.l a5, a0
	jsr memory.reserve
	movea.l (sp)+, a0
	bne.w bad
	movea.l memory.Block.Pointer(a5), a3
	lea 0(a3, d7.l), a2
	bsr.w locate
	beq.w bad
	move.l d0, d6
	move.l d6, Claim.Lock(a2)
	addi.l #CLAIM_BYTES, memory.Block.Used(a5)
	lea Claim.Tail(a2), a2
previous
	tst.l d7
	beq.w inputs
	.dos.sameLock first=d6, second=Claim.Lock(a3)
	cmpi.l #dos.LOCK_SAME, d0
	bne.w advance
	movea.l a2, a0
	lea Claim.Tail(a3), a1
	jsr paths.same
	beq.w bad
advance
	adda.w #CLAIM_BYTES, a3
	subi.l #CLAIM_BYTES, d7
	bra.w previous
inputs
	; Only an existing file can also be one of the files just read.
	tst.b (a2)
	bne.w good
	cmpa.w #0, a4
	beq.w bad
	move.l memory.Block.Used(a4), d7
	movea.l memory.Block.Pointer(a4), a3
next
	subi.l #paths.CAPACITY, d7  ; skip reserved origin zero
	beq.w assets
	bcs.w bad
	adda.w #paths.CAPACITY, a3
	tst.b (a3)
	beq.w next
	bsr.w distinct
	bne.w next
	bra.w bad
assets
	movea.l d3, a4
	cmpa.w #0, a4
	beq.w bad
	move.l memory.Block.Used(a4), d7
	movea.l memory.Block.Pointer(a4), a4
asset
	tst.l d7
	beq.w good
	movea.l a4, a3
terminator
	subq.l #1, d7
	bcs.w bad
	tst.b (a4)+
	bne.w terminator
	bsr.w distinct
	bne.w asset
bad
	moveq #1, d0
	bra.w done
good
	moveq #0, d0
done
	movem.l (sp)+, d1-d7/a0-a5
	tst.l d0
	rts
	.bend  ; claimPath

; A0=scratch Block, A6=DOS. Drop all locks even after a failed claim.
; Retain the allocation for the stream buffer. Registers kept, CCR unspecified.
release	.block
	movem.l d0-d2/a0-a2, -(sp)
	movea.l a0, a2
next
	tst.l memory.Block.Used(a2)
	beq.w done
	subi.l #CLAIM_BYTES, memory.Block.Used(a2)
	movea.l memory.Block.Pointer(a2), a0
	adda.l memory.Block.Used(a2), a0
	.dos.unLock lock=Claim.Lock(a0)
	bra.w next
done
	movem.l (sp)+, d0-d2/a0-a2
	rts
	.bend  ; release

	.priv
; A3=input, D6=destination lock, A6=DOS. NE only for a proven distinct
; input. Clobbers D0-D2/D4-D5/A0-A1.
distinct	.block
	.dos.lock name=a3, accessMode=#dos.READ_LOCK
	move.l d0, d5
	beq.w done
	.dos.sameLock first=d6, second=d5
	move.l d0, d4
	.dos.unLock lock=d5
	cmpi.l #dos.LOCK_SAME, d4
done
	rts
	.bend  ; distinct

; A0=name, A2=claim, A6=DOS. Lock the deepest existing prefix so assigns,
; relative names and complete paths agree even for outputs yet to be created.
; D0/CCR=lock or zero. The remaining name is copied into the claim.
locate	.block
	movem.l d1-d5/a0-a4, -(sp)
	movea.l a0, a4
	lea Claim.Tail(a2), a3
	movea.l a3, a1
	moveq #0, d4
copy
	move.b (a0)+, (a1)+
	beq.w copied
	addq.l #1, d4
	cmpi.l #paths.CAPACITY, d4
	blo.w copy
	bra.w bad
copied
	tst.l d4
	beq.w bad
	cmpi.b #':', -1(a3, d4.l)
	beq.w bad
	cmpi.b #'/', -1(a3, d4.l)
	beq.w bad
probe
	clr.b 0(a3, d4.l)
	.dos.lock name=a3, accessMode=#dos.READ_LOCK
	tst.l d0
	bne.w found
	.dos.ioErr
	cmpi.l #dos.OBJECT_NOT_FOUND, d0
	beq.w shorter
	cmpi.l #dos.DIR_NOT_FOUND, d0
	bne.w bad
shorter
	tst.l d4
	beq.w bad
	cmpi.b #':', -1(a3, d4.l)
	beq.w bad
parent
	subq.l #1, d4
	beq.w probe
	cmpi.b #'/', -1(a3, d4.l)
	beq.w probe
	cmpi.b #':', -1(a3, d4.l)
	bne.w parent
	bra.w probe
found
	adda.l d4, a4
tail
	move.b (a4)+, (a3)+
	bne.w tail
	bra.w done
bad
	moveq #0, d0
done
	movem.l (sp)+, d1-d5/a0-a4
	tst.l d0
	rts
	.bend  ; locate
	.endsection
	.endmodule
