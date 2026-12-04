; Caller-owned transcript of source acquisition guard decisions.
; @opforge-owner: opforge.assembler.source.acquisition_decisions
	.module opforge.assembler.source.acquisition_decisions
	.cpu 68020
	.use opforge.platform.memory as memory
	.pub
WHILE_GUARD = 0
IF_GUARD = 1
MATCH_SELECTOR = 2
MATCH_OPERAND = 3
MATCH_AVAILABLE = 4
Row	.struct
Offset	.long ?
Iteration	.long ?
Origin	.long ?
Line	.word ?
Kind	.word ?
Value	.long ?
Bytes	.long ?
	.endstruct
ROW_BYTES = Row.Bytes+4
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=Block,A1/A2=compiled guard outside Block. D0=record offset,
; D1=truth or match scalar,D2=line,D3=iteration,D4=origin,D5=guard kind.
; D0/CCR=status. Preserve other registers and commit only a complete row.
append	.block
	movem.l d1/d5-d7/a1-a3, -(sp)
	move.w d5, -(sp)
	move.l d0, d5
	move.l a2, d6
	sub.l a1, d6
	bls.w bad
	cmpi.l #memory.LIMIT-ROW_BYTES, d6
	bhi.w bad
	move.l memory.Block.Used(a0), d7
	cmp.l memory.Block.Capacity(a0), d7
	bhi.w bad
	btst #0, d7
	bne.w bad
	move.l d6, d0
	add.l #ROW_BYTES+1, d0
	andi.l #$fffffffe, d0
	add.l d7, d0
	bcs.w bad
	movea.l d0, a3
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a2
	adda.l d7, a2
	move.l d5, Row.Offset(a2)
	move.l d3, Row.Iteration(a2)
	move.l d4, Row.Origin(a2)
	move.w d2, Row.Line(a2)
	move.w (sp), d0
	move.w d0, Row.Kind(a2)
	cmpi.w #MATCH_SELECTOR, d0
	bhs.w valueReady
	tst.l d1
	sne d1
	andi.l #1, d1
valueReady
	move.l d1, Row.Value(a2)
	move.l d6, Row.Bytes(a2)
	lea ROW_BYTES(a2), a2
copy
	move.b (a1)+, (a2)+
	subq.l #1, d6
	bne.w copy
	move.l a3, memory.Block.Used(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	addq.l #2, sp
	movem.l (sp)+, d1/d5-d7/a1-a3
	tst.l d0
	rts
	.bend  ; append

; A0=Block,D0=relative row cursor. Return D0/CCR=status. On success,
; A1=Row or null at end, A2/A3=guard range, D1=next cursor.
; Other registers preserved. Returned views borrow the current Block.
read	.block
	move.l d2, -(sp)
	suba.l a1, a1
	move.l memory.Block.Used(a0), d2
	cmp.l memory.Block.Capacity(a0), d2
	bhi.w bad
	cmpi.l #memory.LIMIT, d2
	bhi.w bad
	sub.l d0, d2
	bcs.w bad
	beq.w good
	btst #0, d0
	bne.w bad
	cmpi.l #ROW_BYTES, d2
	blo.w bad
	move.l memory.Block.Pointer(a0), d1
	beq.w bad
	btst #0, d1
	bne.w bad
	movea.l d1, a1
	adda.l d0, a1
	move.l Row.Bytes(a1), d1
	beq.w bad
	cmpi.l #memory.LIMIT-ROW_BYTES, d1
	bhi.w bad
	lea ROW_BYTES(a1), a2
	lea 0(a2, d1.l), a3
	add.l #ROW_BYTES+1, d1
	andi.l #$fffffffe, d1
	cmp.l d2, d1
	bhi.w bad
	add.l d0, d1
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; read
	.endsection
	.endmodule
