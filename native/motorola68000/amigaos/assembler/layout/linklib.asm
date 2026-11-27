; Active prepared library declarations and their external relocation identities.
; @opforge-owner: opforge.assembler.layout.linklib
	.module opforge.assembler.layout.linklib
	.cpu 68020
	.use opforge.assembler.source.records as source
	.use opforge.assembler.layout.dependency_layout as dependencies
	.use opforge.packages.format as pkg
	.use opforge.platform.memory as memory
	.pub
STATUS_OK = 0
STATUS_INVALID = 1
STATUS_MEMORY = 2
State	.struct
Records	.res memory.Block.Used+4
Count	.long ?
	.endstruct
STATE_BYTES = State.Count+4
	.section code, kind=code
; A0=exact prepared record,A1=exclusive end,A2=package Context,A3=State.
; Validate before copying the active record and publishing alias label cells.
; D0/CCR=status; all other registers preserved. Failure publishes no aliases.
; The owner clears Records.Used and Count at each sweep and releases Records.
observe	.block
	movem.l d1-d7/a0-a6, -(sp)
	cmpa.l #0, a3
	beq.w bad
	movea.l a0, a4
	movea.l a1, a5
	movea.l a2, a6
	move.l a1, d7
	sub.l a0, d7
	bcs.w bad
	cmpi.l #source.LibraryRecord.Path, d7
	blo.w bad
	moveq #0, d0
	move.b source.RecordHeader.Length(a4), d0
	addq.l #1, d0
	cmp.l d7, d0
	bne.w bad
	cmpi.b #source.LAYOUT_LINKLIB, source.LibraryRecord.Opcode(a4)
	bne.w bad
	moveq #0, d6
	move.b source.LibraryRecord.Count(a4), d6
	move.l State.Count(a3), d0
	add.l d6, d0
	bcs.w bad
	cmpi.l #source.LINKLIB_TARGET_LIMIT-source.LINKLIB_FIRST_TARGET, d0
	bhi.w bad
	moveq #0, d0
	move.b source.LibraryRecord.PathBytes(a4), d0
	lea source.LibraryRecord.Path(a4), a2
	tst.l d0
	bne.w pathSize
	tst.l d6
	beq.w bad
	bra.w bindings
pathSize
	cmpi.l #2, d0
	blo.w bad
	move.l a5, d1
	sub.l a2, d1
	cmp.l d1, d0
	bhi.w bad
	subq.l #1, d0
path
	tst.b (a2)+
	beq.w bad
	subq.l #1, d0
	bne.w path
	tst.b (a2)+
	bne.w bad
bindings
	movea.l a2, a1
	move.l d6, d5
validate
	tst.l d5
	beq.w validated
	move.l a5, d0
	sub.l a2, d0
	cmpi.l #source.LibraryBinding.Name+1, d0
	blo.w bad
	moveq #0, d1
	move.b (a2)+, d1
	lsl.w #8, d1
	move.b (a2)+, d1
	cmp.l pkg.Context.Count(a6), d1
	bhs.w bad
	moveq #0, d1
	move.b (a2)+, d1
	beq.w bad
	subi.l #source.LibraryBinding.Name, d0
	cmp.l d0, d1
	bhi.w bad
	adda.l d1, a2
	subq.l #1, d5
	bra.w validate
validated
	cmpa.l a5, a2
	bne.w bad
	move.l State.Records+memory.Block.Used(a3), d0
	add.l d7, d0
	bcs.w bad
	lea State.Records(a3), a0
	jsr memory.reserve
	bne.w noMemory
	movea.l State.Records+memory.Block.Pointer(a3), a0
	adda.l State.Records+memory.Block.Used(a3), a0
	movea.l a4, a2
	move.l d7, d0
copy
	move.b (a2)+, (a0)+
	subq.l #1, d0
	bne.w copy
	add.l d7, State.Records+memory.Block.Used(a3)
	move.l State.Count(a3), d4
	addi.l #source.LINKLIB_FIRST_TARGET+1, d4
publish
	tst.l d6
	beq.w good
	moveq #0, d1
	move.b (a1)+, d1
	lsl.w #8, d1
	move.b (a1)+, d1
	movea.l pkg.Context.Defined(a6), a0
	move.b #dependencies.LABEL, 0(a0, d1.l)
	movea.l pkg.Context.SectionIds(a6), a0
	move.b d4, 0(a0, d1.l)
	lsl.l #3, d1
	movea.l pkg.Context.Values(a6), a0
	clr.l 0(a0, d1.l)
	clr.l 4(a0, d1.l)
	moveq #0, d0
	move.b (a1)+, d0
	adda.l d0, a1
	addq.l #1, d4
	addq.l #1, State.Count(a3)
	subq.l #1, d6
	bra.w publish
good
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_INVALID, d0
	bra.w done
noMemory
	moveq #STATUS_MEMORY, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; observe

; A0=State,D0=normalized external target slot. D0/CCR=status; on success
; A1=name bytes,D1=length (without NUL), valid until Records grows or resets.
; Other registers preserved. Failure returns A1=0,D1=0.
lookup	.block
	movem.l d2-d4/a0/a2-a3, -(sp)
	subi.l #source.LINKLIB_FIRST_TARGET, d0
	bcs.w bad
	cmp.l State.Count(a0), d0
	bhs.w bad
	move.l d0, d4
	movea.l State.Records+memory.Block.Pointer(a0), a2
	movea.l a2, a3
	adda.l State.Records+memory.Block.Used(a0), a3
nextRecord
	cmpa.l a3, a2
	bhs.w bad
	moveq #0, d2
	move.b source.RecordHeader.Length(a2), d2
	addq.l #1, d2
	movea.l a2, a0
	adda.l d2, a0
	moveq #0, d3
	move.b source.LibraryRecord.Count(a2), d3
	cmp.l d3, d4
	blo.w foundRecord
	sub.l d3, d4
	movea.l a0, a2
	bra.w nextRecord
foundRecord
	moveq #0, d2
	move.b source.LibraryRecord.PathBytes(a2), d2
	lea source.LibraryRecord.Path(a2), a2
	adda.l d2, a2
nextBinding
	moveq #0, d1
	move.b source.LibraryBinding.NameBytes(a2), d1
	lea source.LibraryBinding.Name(a2), a1
	tst.l d4
	beq.w good
	movea.l a1, a2
	adda.l d1, a2
	subq.l #1, d4
	bra.w nextBinding
good
	moveq #STATUS_OK, d0
	bra.w done
bad
	suba.l a1, a1
	moveq #0, d1
	moveq #STATUS_INVALID, d0
done
	movem.l (sp)+, d2-d4/a0/a2-a3
	tst.l d0
	rts
	.bend  ; lookup
	.endsection
	.endmodule
