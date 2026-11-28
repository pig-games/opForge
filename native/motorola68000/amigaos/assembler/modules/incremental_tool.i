; Private implementation of modules.incremental; A6=explicit Session.

_toolIdentity	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -BLOCK_BYTES(sp), sp
	movea.l sp, a5
	clr.l memory.Block.Pointer(a5)
	clr.l memory.Block.Capacity(a5)
	clr.l memory.Block.Used(a5)
	movea.l a5, a0
	move.l #CACHE_TOOL_BUFFER_BYTES, d0
	jsr memory.reserveExact
	bne.w failed
	pea Session.ToolPath(a6)
	move.l (sp)+, d1
	move.l #dos.MODE_OLD_FILE, d2
	.enterDos
	.dos.open
	.leaveDos
	move.l d0, d7
	beq.w release
	move.l #$811c9dc5, d5
	move.l #$9e3779b9, d6
next
	move.l d7, d1
	move.l memory.Block.Pointer(a5), d2
	move.l #CACHE_TOOL_BUFFER_BYTES, d3
	.enterDos
	.dos.read
	.leaveDos
	tst.l d0
	bmi.w closeBad
	beq.w finish
	movea.l memory.Block.Pointer(a5), a0
	move.l d5, d1
	move.l d6, d2
	bsr.w _digestBytes
	move.l d1, d5
	move.l d2, d6
	bra.w next
finish
	move.l d7, d1
	.enterDos
	.dos.close
	.leaveDos
	tst.l d0
	beq.w release
	move.l d5, Session.ToolInfo(a6)
	move.l d6, Session.ToolInfo+4(a6)
	moveq #0, d7
	bra.w free
closeBad
	move.l d7, d1
	.enterDos
	.dos.close
	.leaveDos
release
	moveq #1, d7
free
	movea.l a5, a0
	jsr memory.release
	move.l d7, d0
	bra.w done
failed
	moveq #1, d0
done
	lea BLOCK_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; _toolIdentity
