; Exact keys, abandoned staged tail, reallocation and repeated release.
checkGeometryNames .block
	movem.l d1-d7/a0-a6, -(sp)
	move.l #$20416220, GeometryName
	lea GeometryName, a0
	lea GeometryCopy, a1
	moveq #4, d0
	move.l #255, d1
	move.l sp, d7
	jsr textNames.trim
	bne.w bad
	cmpi.l #2, d1
	bne.w bad
	cmpi.w #$4162, GeometryCopy
	bne.w bad
	cmp.l sp, d7
	bne.w bad
	moveq #4, d0
	move.l #255, d1
	jsr textNames.normalize
	bne.w bad
	cmpi.l #2, d1
	bne.w bad
	cmpi.w #$6162, GeometryCopy
	bne.w bad
	cmp.l sp, d7
	bne.w bad
	lea GeometryState, a0
	jsr geometry.begin
	lea GeometryName, a1
	move.w #254, d0
fill
	move.b #$61, (a1)+
	dbra d0, fill
	lea GeometryState, a0
	lea GeometryName, a1
	move.l #255, d0
	moveq #1, d1
	jsr geometry.bindReference
	bne.w bad
	tst.l d1
	bne.w bad
	lea GeometryState, a0
	lea GeometryStaged, a1
	move.w #geometry.SNAPSHOT_BYTES/4-1, d0
snapshot
	move.l (a0)+, (a1)+
	dbra d0, snapshot
	move.b #$41, GeometryName
	lea GeometryStaged, a0
	lea GeometryName, a1
	move.l #255, d0
	moveq #1, d1
	jsr geometry.bindReference
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	cmpi.w #1, GeometryState+geometry.State.SlotCount
	bne.w bad
	cmpi.l #255, GeometryState+geometry.NAME_USED
	bne.w bad
	cmpi.l #510, GeometryState+geometry.NAME_BLOCK+memory.Block.Used
	bne.w bad
	; Abandon staged rows. Reuse their initialized tail with a different key.
	move.b #$62, GeometryName
	lea GeometryState, a0
	lea GeometryName, a1
	move.l #255, d0
	moveq #1, d1
	jsr geometry.bindReference
	bne.w bad
	cmpi.l #1, d1
	bne.w bad
	moveq #2, d7
more
	addq.b #1, GeometryName
	lea GeometryState, a0
	lea GeometryName, a1
	move.l #255, d0
	moveq #1, d1
	jsr geometry.bindReference
	bne.w bad
	cmp.l d7, d1
	bne.w bad
	addq.w #1, d7
	cmpi.w #8, d7
	blo.w more
	; Same ordinary ID did not collapse exact keys; growth kept first bytes.
	lea GeometryState, a0
	moveq #0, d0
	lea GeometryCopy, a1
	move.l #255, d1
	jsr geometry.copySlotName
	bne.w bad
	cmpi.l #255, d1
	bne.w bad
	lea GeometryCopy, a1
	move.w #254, d0
verify
	cmpi.b #$61, (a1)+
	bne.w bad
	dbra d0, verify
	; Invalid row extent cannot read outside the bank or partially copy.
	move.l #$ffffffff, GeometryState+geometry.NAME_ROWS
	move.b #$55, GeometryCopy
	lea GeometryState, a0
	moveq #0, d0
	lea GeometryCopy, a1
	move.l #255, d1
	jsr geometry.copySlotName
	beq.w bad
	cmpi.b #$55, GeometryCopy
	bne.w bad
	moveq #0, d7
	bra.w cleanup
bad
	moveq #1, d7
cleanup
	lea GeometryState, a0
	jsr geometry.release
	jsr geometry.release
	move.l d7, d0
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend
