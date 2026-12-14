; Active prepared library declarations and their external relocation identities.
; @opforge-owner: opforge.assembler.layout.linklib
	.module opforge.assembler.layout.linklib
	.cpu 68020
	.use opforge.assembler.source.records as source
	.use opforge.assembler.layout.dependency_layout as dependencies
	.use opforge.assembler.layout.dependencies as resolution
	.use opforge.packages.format as pkg
	.use opforge.assembler.values.values as values
	.use opforge.vm.exprvm.runtime as exprvm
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
; A0=final Context,D1=constant ID. Require an absolute plain signed or
; unsigned 32-bit value. Reject section aliases and non-scalar cells.
absoluteValue	.block
	movem.l d1-d4/a0-a3, -(sp)
	cmp.l pkg.Context.Count(a0), d1
	bhs.w bad
	movea.l pkg.Context.SectionIds(a0), a1
	tst.b 0(a1, d1.l)
	bne.w bad
	movea.l pkg.Context.Values(a0), a1
	move.l d1, d3
	lsl.l #3, d3
	move.l exprvm.Value.High(a1, d3.l), d2
	beq.w kind
	cmpi.l #-1, d2
	bne.w bad
	tst.l exprvm.Value.Low(a1, d3.l)
	bpl.w bad
kind
	movea.l pkg.Context.Owner(a0), a0
	cmpa.w #0, a0
	beq.w good
	jsr values.getKind
	bne.w bad
	tst.l d2
	bne.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a3
	tst.l d0
	rts
	.bend  ; absoluteValue

; A0=cleared link state, A1=unit names, A2=Context after parameter load.
; Reuse external target identities, without creating archive dependencies.
; Absolute overrides remain ordinary declarations and receive no target.
; D0/CCR=status, other registers preserved.
seedImports	.block
	movem.l d1-d5/a1-a5, -(sp)
	move.l memory.Block.Used(a1), d5
	movea.l memory.Block.Pointer(a1), a1
	movea.l pkg.Context.Defined(a2), a3
	movea.l pkg.Context.SectionIds(a2), a4
	moveq #0, d4
next
	tst.l d5
	beq.w good
	cmpi.l #source.UnitName.Text, d5
	blo.w bad
	moveq #0, d2
	move.w source.UnitName.Length(a1), d2
	addi.l #source.UnitName.Text+1, d2
	bclr #0, d2
	sub.l d2, d5
	bcs.w bad
	tst.w source.UnitName.Mode(a1)
	beq.w advance
	moveq #0, d1
	move.w source.UnitName.Id(a1), d1
	cmp.l pkg.Context.Count(a2), d1
	bhs.w bad
	tst.b 0(a3, d1.l)
	bne.w bad
	cmpi.w #source.UNIT_ABSOLUTE, source.UnitName.Mode(a1)
	beq.w advance
	cmpi.l #source.LINKLIB_TARGET_LIMIT-source.LINKLIB_FIRST_TARGET, d4
	bhs.w bad
	move.l d4, d3
	addi.l #source.LINKLIB_FIRST_TARGET, d3
	move.w d3, source.UnitName.Target(a1)
	addq.l #1, d3
	move.b #resolution.RETAINED_ADDRESS, 0(a3, d1.l)
	move.b d3, 0(a4, d1.l)
	addq.l #1, d4
advance
	adda.l d2, a1
	bra.w next
good
	move.l d4, State.Count(a0)
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_INVALID, d0
done
	movem.l (sp)+, d1-d5/a1-a5
	tst.l d0
	rts
	.bend  ; seedImports

; A0=exact prepared record,A1=exclusive end,A2=package Context,A3=State.
; Validate before copying the active record and publishing alias label cells.
; D0/CCR=status; all other registers preserved. Failure publishes no aliases.
; The owner clears Records.Used and Count at each sweep and releases Records.
observe	.block
	movem.l d1-d7/a0-a6, -(sp)
	cmpa.l #0, a3
	beq.w bad
	movea.l a2, a6
	movea.l a0, a4
	move.l a1, d7
	sub.l a0, d7
	bsr.w record
	bne.w done
	move.l d1, d6
	move.l State.Count(a3), d4
	movea.l a4, a0
	move.l d7, d0
	bsr.w append
	bne.w done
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
	subq.l #1, d6
	bra.w publish
good
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_INVALID, d0
	bra.w done
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; observe

; A0=packed declarations,D0=byte count. D1=total bindings on success.
; Validates the exact extent independently of a caller's lexical IDs.
validate	.block
	movem.l d2-d4/a0-a2, -(sp)
	move.l d0, d3
	moveq #0, d4
	suba.l a2, a2
	tst.l d3
	beq.w good
	move.l a0, d0
	beq.w bad
	add.l d3, d0
	bcs.w bad
next
	tst.l d3
	beq.w good
	moveq #0, d2
	move.b source.RecordHeader.Length(a0), d2
	addq.l #1, d2
	cmp.l d3, d2
	bhi.w bad
	movea.l a0, a1
	adda.l d2, a1
	bsr.w record
	bne.w done
	add.l d1, d4
	cmpi.l #source.LINKLIB_TARGET_LIMIT-source.LINKLIB_FIRST_TARGET, d4
	bhi.w bad
	adda.l d2, a0
	sub.l d2, d3
	bra.w next
good
	move.l d4, d1
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_INVALID, d0
done
	movem.l (sp)+, d2-d4/a0-a2
	tst.l d0
	rts
	.bend  ; validate

; A0=validated declaration bytes,D0=size,D1=binding count,A3=destination.
; A1 is preserved so the source observer can still publish its lexical cells.
append	.block
	movem.l d1-d4/a0-a2, -(sp)
	move.l d1, d4
	add.l State.Count(a3), d4
	bcs.w bad
	cmpi.l #source.LINKLIB_TARGET_LIMIT-source.LINKLIB_FIRST_TARGET, d4
	bhi.w bad
	move.l d0, d2
	beq.w good
	movea.l a0, a2
	lea State.Records(a3), a0
	move.l memory.Block.Used(a0), d3
	add.l d3, d0
	bcs.w bad
	jsr memory.reserve
	bne.w noMemory
	movea.l memory.Block.Pointer(a0), a1
	adda.l d3, a1
	add.l d2, memory.Block.Used(a0)
copy
	move.b (a2)+, (a1)+
	subq.l #1, d2
	bne.w copy
	move.l d4, State.Count(a3)
good
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_INVALID, d0
	bra.w done
noMemory
	moveq #STATUS_MEMORY, d0
done
	movem.l (sp)+, d1-d4/a0-a2
	tst.l d0
	rts
	.bend  ; append

	.priv
; A0/A1=exact record extent,A2=optional lexical Context. D1=binding count,
; A1=first binding on success. All other inputs preserved.
record	.block
	movem.l d2-d7/a0/a2-a6, -(sp)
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
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a4)
	beq.w bad
	cmpi.b #source.LAYOUT_LINKLIB, source.LibraryRecord.Opcode(a4)
	bne.w bad
	moveq #0, d6
	move.b source.LibraryRecord.Count(a4), d6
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
	cmpa.w #0, a6
	beq.w name
	cmp.l pkg.Context.Count(a6), d1
	bhs.w bad
name
	moveq #0, d1
	move.b (a2)+, d1
	beq.w bad
	subi.l #source.LibraryBinding.Name, d0
	cmp.l d0, d1
	bhi.w bad
nameByte
	tst.b (a2)+
	beq.w bad
	subq.l #1, d1
	bne.w nameByte
	subq.l #1, d5
	bra.w validate
validated
	cmpa.l a5, a2
	bne.w bad
	move.l d6, d1
	moveq #STATUS_OK, d0
	bra.w done
bad
	moveq #STATUS_INVALID, d0
done
	movem.l (sp)+, d2-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; record

	.pub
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
