; Sparse source guards for the origin carriers of an already validated OFMI.
; No source table is serialized: each nonzero carrier records its current path.
OriginGuard	.struct
Slot	.long ?
PathBytes	.long ?
	.endstruct
ORIGIN_GUARD_BYTES = OriginGuard.PathBytes+4
OriginWalk	.struct
Mode	.long ?
Cursor	.long ?
Remaining	.long ?
Bytes	.long ?
	.endstruct
ORIGIN_WALK_BYTES = OriginWalk.Bytes+4
ORIGIN_MEASURE = 0
ORIGIN_WRITE = 1
ORIGIN_CHECK = 2

; A0=validated OFMI,D0=its exact bytes,A6=Session. D0/CCR=status,
; D1=required bytes (zero on failure). All other registers preserved.
_measureOriginGuards	.block
	move.l d2, -(sp)
	moveq #ORIGIN_MEASURE, d2
	bsr.w _walkOriginGuards
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; _measureOriginGuards

; A0=validated OFMI,D0=its exact bytes,A1=destination,D1=capacity,A6=Session.
; D0/CCR=status,D1=written bytes (zero on failure). Others preserved.
; Failed writes may leave partial output; publish only after success.
_writeOriginGuards	.block
	move.l d2, -(sp)
	moveq #ORIGIN_WRITE, d2
	bsr.w _walkOriginGuards
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; _writeOriginGuards

; A0=validated OFMI,D0=its exact bytes,A1=saved guards,D1=exact guard bytes,
; A6=Session. D0/CCR=status,D1=consumed bytes (zero on failure); others kept.
; Call before hydration. Missing, extra, truncated or changed guards reject.
_checkOriginGuards	.block
	move.l d2, -(sp)
	moveq #ORIGIN_CHECK, d2
	bsr.w _walkOriginGuards
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; _checkOriginGuards

; One carrier order serves measurement, writing and checking. Exact image
; validation proves every directory/capsule/row extent before this walk.
_walkOriginGuards	.block
	movem.l d2-d7/a0-a5, -(sp)
	suba.w #ORIGIN_WALK_BYTES, sp
	movea.l sp, a5
	move.l d2, OriginWalk.Mode(a5)
	move.l a1, OriginWalk.Cursor(a5)
	move.l d1, OriginWalk.Remaining(a5)
	clr.l OriginWalk.Bytes(a5)
	tst.l d2
	beq.w image
	tst.l d1
	beq.w image
	move.l a1, d2
	beq.w bad
	add.l d1, d2
	bcs.w bad
image
	tst.l moduleImage.Header.SemanticsBytes(a0)
	beq.w finish
	adda.l moduleImage.Header.Semantics(a0), a0
	move.l assemblyInterface.Header.TemplateCount(a0), d7
	movea.l a0, a3
	adda.l assemblyInterface.Header.Templates(a0), a3
	movea.l a0, a2
	adda.l assemblyInterface.Header.Data(a0), a2
next
	tst.l d7
	beq.w finish
	movea.l a2, a0
	adda.l assemblyInterface.Template.Offset(a3), a0
	adda.l templateRecords.ClosedHeader.Definition(a0), a0
	move.l templateRecords.Def.Origin(a0), d0
	bsr.w _originGuard
	bne.w bad
	tst.l assemblyInterface.Template.StatementBytes(a3)
	beq.w advance
	movea.l a2, a0
	adda.l assemblyInterface.Template.Statement(a3), a0
	adda.l statementImage.Header.Row(a0), a0
	move.l statementRecords.Row.Origin(a0), d0
	bsr.w _originGuard
	bne.w bad
advance
	adda.w #assemblyInterface.TEMPLATE_BYTES, a3
	subq.l #1, d7
	bra.w next
finish
	cmpi.l #ORIGIN_CHECK, OriginWalk.Mode(a5)
	bne.w good
	tst.l OriginWalk.Remaining(a5)
	bne.w bad
good
	move.l OriginWalk.Bytes(a5), d1
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	adda.w #ORIGIN_WALK_BYTES, sp
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; _walkOriginGuards

; D0=carrier slot,A5=OriginWalk,A6=Session. D0/CCR=status.
; Clobbers D1-D6/A0-A1/A4; keeps directory cursor/count. Slot zero is the
; existing no-origin sentinel. Positive IDs directly index reserved 256-byte
; source rows; an unknown, empty or unterminated row makes reuse unavailable.
_originGuard	.block
	tst.l d0
	beq.w good
	move.l d0, d4
	cmpi.l #memory.LIMIT/PATH_BYTES-1, d0
	bhi.w bad
	mulu.l #PATH_BYTES, d0
	move.l d0, d1
	addi.l #PATH_BYTES, d1
	move.l Session.Current+Request.Origins+memory.Block.Used(a6), d2
	cmp.l Session.Current+Request.Origins+memory.Block.Capacity(a6), d2
	bhi.w bad
	cmp.l d2, d1
	bhi.w bad
	move.l Session.Current+Request.Origins+memory.Block.Pointer(a6), d2
	beq.w bad
	add.l d2, d1
	bcs.w bad
	add.l d2, d0
	movea.l d0, a0
	movea.l a0, a4
	moveq #0, d5
	move.l #PATH_BYTES, d1
path
	tst.b (a4)+
	beq.w pathReady
	addq.l #1, d5
	subq.l #1, d1
	bne.w path
	bra.w bad
pathReady
	tst.l d5
	beq.w bad
	move.l d5, d6
	addi.l #ORIGIN_GUARD_BYTES, d6
	move.l OriginWalk.Bytes(a5), d1
	add.l d6, d1
	bcs.w bad
	cmpi.l #memory.LIMIT, d1
	bhi.w bad
	move.l d1, OriginWalk.Bytes(a5)
	tst.l OriginWalk.Mode(a5)
	beq.w good
	cmp.l OriginWalk.Remaining(a5), d6
	bhi.w bad
	sub.l d6, OriginWalk.Remaining(a5)
	movea.l OriginWalk.Cursor(a5), a1
	cmpi.l #ORIGIN_CHECK, OriginWalk.Mode(a5)
	beq.w check
	move.l d4, OriginGuard.Slot(a1)
	move.l d5, OriginGuard.PathBytes(a1)
	adda.w #ORIGIN_GUARD_BYTES, a1
write
	move.b (a0)+, (a1)+
	subq.l #1, d5
	bne.w write
	bra.w consumed
check
	cmp.l OriginGuard.Slot(a1), d4
	bne.w bad
	cmp.l OriginGuard.PathBytes(a1), d5
	bne.w bad
	adda.w #ORIGIN_GUARD_BYTES, a1
compare
	move.b (a0)+, d1
	cmp.b (a1)+, d1
	bne.w bad
	subq.l #1, d5
	bne.w compare
consumed
	move.l a1, OriginWalk.Cursor(a5)
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; _originGuard
