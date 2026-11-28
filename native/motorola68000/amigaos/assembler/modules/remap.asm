; Copy a retained semantic value through caller-owned numeric identity maps.
; @opforge-owner: opforge.assembler.modules.remap
	.module opforge.assembler.modules.remap
	.cpu 68020
	.use opforge.assembler.modules.semantic_exports as interface
	.use opforge.assembler.values.values as values
	.pub
Frame	.struct
Owner	.long ?
Resolve	.long ?
Context	.long ?
Export	.long ?  ; borrowed exact serialized export row
Low	.long ?
High	.long ?
Kind	.long ?
Provenance	.long ?
	.endstruct
FRAME_BYTES = Frame.Provenance+4
NOMINAL = 0
MEMBER = 1
SECTION = 2
OK = 0
INVALID = 1
	.section code, kind=code
	.pub
; A0=Frame with checked Export, destination values.Owner and Resolve/Context;
; A1=complete immutable descriptor,D0=bytes (null/zero for scalar).
; The source owner checks row/descriptor agreement and extent. Source pointers
; stay live through copying; values.copyRecord validates cells before allocation.
; Resolve(A0=Context,D0=NOMINAL/MEMBER/SECTION,D1=source ID) returns status in D0
; and destination ID in D1, preserving D2-D7/A1-A6. It cannot grow or mutate the
; destination arena, source descriptor or Frame. Callbacks begin after copying.
; D0/CCR=status; other registers preserved. Frame.Low/High/Kind/Provenance are
; the copied value, cleared on failure. The destination owns its data, including
; unused arena bytes after failure, and remains releasable; no source borrow escapes.
copyValue	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	movea.l a1, a4
	move.l d0, d6
	bsr.w clear
	movea.l Frame.Owner(a5), a0
	move.l a0, d0
	beq.w bad
	btst #0, d0
	bne.w bad
	move.l Frame.Resolve(a5), d0
	beq.w bad
	btst #0, d0
	bne.w bad
	movea.l Frame.Export(a5), a1
	move.l a1, d0
	beq.w bad
	btst #0, d0
	bne.w bad
	addi.l #interface.EXPORT_BYTES, d0
	bcs.w bad
	move.l interface.Export.Kind(a1), d3
	cmpi.l #values.STRING_LIST, d3
	bhi.w bad
	move.l d3, Frame.Kind(a5)
	move.l interface.Export.Low(a1), Frame.Low(a5)
	move.l interface.Export.High(a1), Frame.High(a5)
	move.l interface.Export.Provenance(a1), Frame.Provenance(a5)
	tst.l d3
	bne.w compound
	move.l Frame.Provenance(a5), d1
	beq.w good
	moveq #SECTION, d0
	bsr.w resolve
	bne.w bad
	cmpi.l #values.MAX_SECTION_ID, d1
	bhi.w bad
	move.l d1, Frame.Provenance(a5)
	bra.w good
compound
	movea.l a4, a1
	move.l d6, d0
	moveq #0, d1
	movea.l Frame.Owner(a5), a0
	jsr values.copyRecord
	bne.w bad
	move.l d2, Frame.Low(a5)
	movea.l a5, a1
	bsr.w record
	bne.w bad
good
	moveq #OK, d0
	bra.w done
bad
	bsr.w clear
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; copyValue
	.pub

; A0=destination Owner,D2=fresh validated copied offset,A1=resolver Frame.
; D0/CCR=status; other registers preserved. Rewrites numeric IDs/provenance
; in place without cloning. Caller owns partial mutation on mapping failure.
record	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a1, a5
	move.l d2, d1
	jsr values.view
	bne.w bad
	movea.l a1, a4
	move.l values.Record.Count(a4), d7
	move.l values.Record.Kind(a4), d6
	cmpi.l #values.STRING, d6
	bhs.w good
	cmpi.l #values.TYPED_LIST, d6
	blo.w good
	cmpi.l #values.STRUCT_TYPE, d6
	bhs.w mapNominal
	lea values.HEADER_BYTES(a4), a4
	cmpi.l #values.ADDRESS_RECORD, d6
	bne.w list
	bsr.w cell
	bne.w bad
	adda.w #values.CELL_BYTES, a4
	bra.w fields
mapNominal
	move.l values.StructRecord.Nominal(a4), d1
	moveq #NOMINAL, d0
	bsr.w resolve
	bne.w bad
	cmpi.l #65535, d1
	bhi.w bad
	move.l d1, values.StructRecord.Nominal(a4)
	lea values.STRUCT_BASE_BYTES(a4), a4
fields
	tst.l d7
	beq.w good
	move.l (a4), d1
	moveq #MEMBER, d0
	bsr.w resolve
	bne.w bad
	cmpi.l #65535, d1
	bhi.w bad
	move.l d1, (a4)
	cmpi.l #values.STRUCT_TYPE, d6
	beq.w schemaField
	addq.l #4, a4
	bsr.w cell
	bne.w bad
	adda.w #values.CELL_BYTES, a4
	bra.w nextField
schemaField
	adda.w #values.STRUCT_FIELD_BYTES, a4
nextField
	subq.l #1, d7
	bra.w fields
list
	tst.l d7
	beq.w good
	bsr.w cell
	bne.w bad
	adda.w #values.CELL_BYTES, a4
	subq.l #1, d7
	bra.w list
good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; record

	.priv
; A4=validated scalar Cell,A5=Frame. D0/CCR=status; other registers kept.
cell	.block
	move.l d1, -(sp)
	move.l values.Cell.Provenance(a4), d1
	beq.w good
	moveq #SECTION, d0
	bsr.w resolve
	bne.w done
	cmpi.l #values.MAX_SECTION_ID, d1
	bhi.w bad
	move.l d1, values.Cell.Provenance(a4)
good
	moveq #OK, d0
	bra.w done
bad
	moveq #INVALID, d0
done
	move.l (sp)+, d1
	tst.l d0
	rts
	.bend  ; cell

; A5=Frame,D0=namespace,D1=source identity. D0=status,D1=mapped identity.
resolve	.block
	movem.l a0/a2, -(sp)
	movea.l Frame.Context(a5), a0
	movea.l Frame.Resolve(a5), a2
	jsr (a2)
	movem.l (sp)+, a0/a2
	tst.l d0
	rts
	.bend  ; resolve

; Clear publication only; destination ownership never transfers on failure.
clear	.block
	clr.l Frame.Low(a5)
	clr.l Frame.High(a5)
	clr.l Frame.Kind(a5)
	clr.l Frame.Provenance(a5)
	rts
	.bend  ; clear
	.endsection
	.endmodule
