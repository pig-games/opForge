; Move completed exact geometry names at frontend retirement. The preparation
; owner alone knows its transactional tail and arena-owner bookkeeping.
	.pub
; A0=real State,A1=empty geometryNames.Snapshot. No allocation or source bytes
; copied. Validate every published row before transferring arena ownership.
; On success frontend release is safe; no further name acquisition is allowed.
; D0/CCR=status; other registers preserved. Failure leaves both owners intact.
takeGeometryNames	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l a1, a5
	tst.l geometryNames.Snapshot.Bank+memory.Block.Pointer(a5)
	bne.w bad
	tst.l geometryNames.Snapshot.Bank+memory.Block.Capacity(a5)
	bne.w bad
	tst.l geometryNames.Snapshot.Bank+memory.Block.Used(a5)
	bne.w bad
	cmpi.w #source.SECTION_CAPACITY, State.SlotCount(a6)
	bhi.w bad
	cmpi.w #source.REGION_CAPACITY, State.RegionCount(a6)
	bhi.w bad
	lea NAME_BLOCK(a6), a4
	cmpa.l NAME_OWNER(a6), a4
	bne.w bad
	move.l NAME_USED(a6), d6
	cmp.l memory.Block.Used(a4), d6
	bhi.w bad
	cmp.l memory.Block.Capacity(a4), d6
	bhi.w bad
	tst.l d6
	beq.w validateRows
	tst.l memory.Block.Pointer(a4)
	beq.w bad
validateRows
	moveq #0, d7
	lea NAME_ROWS(a6), a3
	moveq #0, d5
	move.w State.SlotCount(a6), d5
row
	tst.l d5
	beq.w nextDomain
	moveq #0, d1
	move.w geometryNames.Row.Bytes(a3), d1
	beq.w bad
	cmpi.l #geometryNames.NAME_BYTES, d1
	bhi.w bad
	tst.w geometryNames.Row.Reserved(a3)
	bne.w bad
	add.l geometryNames.Row.Offset(a3), d1
	bcs.w bad
	cmp.l d6, d1
	bhi.w bad
	adda.w #geometryNames.ROW_BYTES, a3
	subq.l #1, d5
	bra.w row
nextDomain
	tst.l d7
	bne.w transfer
	moveq #1, d7
	lea NAME_ROWS+geometryNames.REGION_ROWS(a6), a3
	moveq #0, d5
	move.w State.RegionCount(a6), d5
	bra.w row
transfer
	lea NAME_ROWS(a6), a0
	lea geometryNames.Snapshot.Rows(a5), a1
	moveq #geometryNames.ROW_COUNT*geometryNames.ROW_BYTES/4-1, d0
copyRows
	move.l (a0)+, (a1)+
	dbra d0, copyRows
	move.w State.SlotCount(a6), geometryNames.Snapshot.SlotCount(a5)
	move.w State.RegionCount(a6), geometryNames.Snapshot.RegionCount(a5)
	move.l memory.Block.Pointer(a4), geometryNames.Snapshot.Bank+memory.Block.Pointer(a5)
	move.l memory.Block.Capacity(a4), geometryNames.Snapshot.Bank+memory.Block.Capacity(a5)
	move.l d6, geometryNames.Snapshot.Bank+memory.Block.Used(a5)
	clr.l memory.Block.Pointer(a4)
	clr.l memory.Block.Capacity(a4)
	clr.l memory.Block.Used(a4)
	clr.l NAME_USED(a6)
	clr.l NAME_LENGTH(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
.bend  ; takeGeometryNames
	.priv
