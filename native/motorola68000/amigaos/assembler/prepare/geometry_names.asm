; Exact geometry keys over the section owner's existing bounded slot rows.
; @opforge-owner: opforge.assembler.prepare.geometry_names
	.module opforge.assembler.prepare.geometry_names
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.source.records as source
	.include "../../debug/memory_telemetry.i"
	.pub
Row	.struct
Offset	.long ?
Bytes	.word ?
Reserved	.word ?
.endstruct
ROW_BYTES = Row.Reserved+2
ROW_COUNT = source.SECTION_CAPACITY+source.REGION_CAPACITY
REGION_ROWS = source.SECTION_CAPACITY*ROW_BYTES
Snapshot	.struct
Bank	.res memory.Block.Used+4
Rows	.res ROW_COUNT*ROW_BYTES
SlotCount	.word ?
RegionCount	.word ?
	.endstruct
SNAPSHOT_BYTES = Snapshot.RegionCount+2
NAME_BYTES = 255
NAME_LIMIT = ROW_COUNT*NAME_BYTES
RESULT_EQUAL = 0
RESULT_DIFFERENT = 1
RESULT_INVALID = 2
.ifdef OPFORGE_BUILD_LIBOPFORGE
	.section front_code, kind=code
.else
	.section code, kind=code
.endif
; A0=owned Snapshot. Release its exact-name bank and clear published counts.
; D0/CCR=status; other registers preserved. Safe for an empty snapshot.
releaseSnapshot	.block
	move.l a0, -(sp)
	clr.w Snapshot.SlotCount(a0)
	clr.w Snapshot.RegionCount(a0)
	lea Snapshot.Bank(a0), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movea.l (sp)+, a0
	moveq #0, d0
	rts
	.bend  ; releaseSnapshot

; A0=real byte Block,D0=unpublished logical tail,A1=exact bytes,D1=length.
; D0/CCR=status; others preserved. Capacity/initialized bytes may grow on failure
; of an enclosing transaction, but the owning slot rows/logical tail do not.
; A1 must be disjoint from the owned bank and remain live across reserve.
; Section callers use State.NAME_TEXT; cross-owner seeding copies into VIEWS.
append	.block
	movem.l d1-d5/a0-a3, -(sp)
	movea.l a0, a3
	move.l d0, d4
	move.l d1, d5
	cmpi.l #1, d5
	blo.w bad
	cmpi.l #NAME_BYTES, d5
	bhi.w bad
	move.l d4, d0
	add.l d5, d0
	bcs.w bad
	cmpi.l #NAME_LIMIT, d0
	bhi.w bad
	move.l d0, d3
	move.l #NAME_LIMIT, d1
	jsr memory.reserveBounded
	bne.w bad
	movea.l memory.Block.Pointer(a3), a2
	adda.l d4, a2
copy
	.MEMORY_WORK #1, #1
	move.b (a1)+, (a2)+
	subq.l #1, d5
	bne.w copy
	cmp.l memory.Block.Used(a3), d3
	bls.w good
	move.l d3, memory.Block.Used(a3)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d5/a0-a3
	tst.l d0
	rts
	.bend  ; append

; A0=Block,A1=Row,A2=exact candidate,D0=length. D0/CCR=EQUAL/DIFFERENT/INVALID;
; others preserved. Offset bounds use initialized storage, not a lexical lease.
equal	.block
	movem.l d1-d3/a0-a2, -(sp)
	move.l d0, d3
	bsr.w view
	bne.w bad
	cmp.l d1, d3
	bne.w different
next
	.MEMORY_WORK #1, #1
	move.b (a0)+, d2
	cmp.b (a2)+, d2
	bne.w different
	subq.l #1, d1
	bne.w next
	moveq #RESULT_EQUAL, d0
	bra.w done
different
	moveq #RESULT_DIFFERENT, d0
	bra.w done
bad
	moveq #RESULT_INVALID, d0
done
	movem.l (sp)+, d1-d3/a0-a2
	tst.l d0
	rts
	.bend  ; equal

; A0=Block,A1=Row,A2=destination,D0=capacity. D0/status,D1=bytes;
; others preserved. Exact bytes only, without a terminator or partial failure.
copy	.block
	movem.l d2-d3/a0-a2, -(sp)
	move.l d0, d3
	bsr.w view
	bne.w bad
	cmp.l d3, d1
	bhi.w bad
	move.l d1, d2
next
	move.b (a0)+, (a2)+
	subq.l #1, d2
	bne.w next
	moveq #0, d0
	bra.w done
bad
	moveq #0, d1
	moveq #1, d0
done
	movem.l (sp)+, d2-d3/a0-a2
	tst.l d0
	rts
	.bend  ; copy
; A0=Block,A1=Row. D0/status,A0=borrowed bytes,D1=length; D2 scratch.
; The borrow is valid while the owning bank remains unchanged.
view	.block
	moveq #0, d1
	move.w Row.Bytes(a1), d1
	beq.w bad
	cmpi.l #NAME_BYTES, d1
	bhi.w bad
	move.l Row.Offset(a1), d2
	add.l d1, d2
	bcs.w bad
	cmp.l memory.Block.Used(a0), d2
	bhi.w bad
	movea.l memory.Block.Pointer(a0), a0
	adda.l Row.Offset(a1), a0
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; view
	.endsection
	.endmodule
