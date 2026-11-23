; Capture numeric inventory while the producer still owns lexical names.
inventory	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a2, a5
	bsr.w resetRecord
	bne.w bad
	movea.l frontend.Frame.Scratch(a0), a6
	adda.l #frontend.SCOPE_STATE, a6
	move.l a3, Attempt.InventoryRecords(a5)
	lea Attempt.SectionMeta(a5), a1
	move.l #sections.SLOT_COUNT*moduleImage.SECTION_BYTES, d0
	bsr.w clear
	lea scopes.SECTION_STATE(a6), a4
	moveq #0, d7
	move.w sectionPrepare.State.SlotCount(a4), d7
	cmpi.l #sections.SLOT_COUNT, d7
	bhi.w bad
	move.l d7, moduleCompile.Context.SectionCount(a5)
	lea Attempt.SectionMeta(a5), a0
	move.l a0, moduleCompile.Context.Sections(a5)
	moveq #0, d6
section
	cmp.l d7, d6
	bhs.w recordsBegin
	move.l d6, d5
	mulu.l #moduleImage.SECTION_BYTES, d5
	lea Attempt.SectionMeta(a5), a2
	adda.l d5, a2
	movea.l a4, a0
	move.l d6, d0
	movea.l a2, a1
	move.l #moduleImage.SECTION_BYTES-12-1, d1
	jsr sectionPrepare.copySlotName
	bne.w bad
	move.l d1, moduleImage.Section.Bytes(a2)
	clr.b 0(a2, d1.l)
	move.l #1, moduleImage.Section.Align(a2)
	addq.l #1, d6
	bra.w section
recordsBegin
	movea.l Attempt.InventoryRecords(a5), a3
	move.l memory.Block.Used(a3), d7
	movea.l memory.Block.Pointer(a3), a3
record
	tst.l d7
	beq.w good
	cmpi.l #source.RECORD_HEADER_BYTES, d7
	blo.w bad
	moveq #0, d6
	move.b source.RecordHeader.Length(a3), d6
	addq.l #1, d6
	cmpi.l #source.RECORD_HEADER_BYTES, d6
	blo.w bad
	cmp.l d7, d6
	bhi.w bad
	btst #source.FLAG_LAYOUT_BIT, source.RecordHeader.Flags(a3)
	beq.w advance
	cmpi.l #source.LayoutRecord.Opcode+1, d6
	blo.w bad
	cmpi.b #sections.CONTROL_SECTION, source.LayoutRecord.Opcode(a3)
	bne.w advance
sectionControl
	cmpi.l #source.CONCRETE_SECTION_BYTES, d6
	bne.w bad
	moveq #0, d0
	move.b source.ConcreteSection.Slot(a3), d0
	cmpi.l #sections.SLOT_COUNT, d0
	bhs.w bad
	mulu.l #moduleImage.SECTION_BYTES, d0
	lea Attempt.SectionMeta(a5), a2
	adda.l d0, a2
	moveq #0, d1
	move.b source.ConcreteSection.Kind(a3), d1
	cmpi.l #moduleImage.KIND_CODE, d1
	blo.w bad
	cmpi.l #moduleImage.KIND_BSS, d1
	bhi.w bad
	move.l source.ConcreteSection.Alignment(a3), d2
	beq.w bad
	move.l d2, d0
	subq.l #1, d0
	and.l d2, d0
	bne.w bad
	tst.l moduleImage.Section.Kind(a2)
	beq.w firstSection
	cmp.l moduleImage.Section.Kind(a2), d1
	bne.w bad
	cmp.l moduleImage.Section.Align(a2), d2
	bne.w bad
	bra.w advance
firstSection
	move.l d1, moduleImage.Section.Kind(a2)
	move.l d2, moduleImage.Section.Align(a2)
advance
	adda.l d6, a3
	sub.l d6, d7
	bra.w record
good
	moveq #0, d0
	bra.w done
bad
	moveq #moduleCompile.REPLAY_UNSUPPORTED, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; inventory
; Admission proves an unconditional reset before the first state-dependent
; statement. The object retains that admitted package-state reset as one flag.
; Inputs are the Inventory callback arguments; D0/CCR=status, others kept.
resetRecord	.block
	movem.l d1-d3/a0-a3, -(sp)
	movea.l moduleCompile.Context.Package(a2), a1
	moveq #0, d1
	move.w frontend.Frame.AsciiName(a0), d1
	moveq #0, d2
	move.w frontend.Frame.PetsciiName(a0), d2
	movea.l memory.Block.Pointer(a3), a0
	move.l memory.Block.Used(a3), d0
	jsr moduleAdmission.prepare
	bne.w done
	clr.l moduleCompile.Context.Reset(a5)
	tst.l d1
	beq.w done
	move.l #1, moduleCompile.Context.Reset(a5)
	moveq #0, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; resetRecord
