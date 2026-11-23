; Production targets are exact fragments; the raw image API retains opaque IDs.
; Imported recipes keep the existing admitted absolute/nonnegative-addend form.
eligible	.block
	movem.l d1-d2/a0-a3, -(sp)
	movea.l Attempt.Image+memory.Block.Pointer(a5), a2
	tst.l moduleImage.Header.BlockCount(a2)
	beq.w directoryReady
	tst.l moduleImage.Header.SectionCount(a2)
	beq.w bad
directoryReady
	move.l moduleImage.Header.RelocCount(a2), d2
	movea.l a2, a3
	adda.l moduleImage.Header.Relocs(a2), a3
next
	tst.l d2
	beq.w good
	move.l moduleImage.Reloc.Target(a3), d1
	bmi.w imported
	movea.l a2, a0
	jsr moduleImage.descriptorValidated
	bne.w bad
	bra.w advance
imported
	tst.l moduleImage.Reloc.Addend(a3)
	bmi.w bad
	cmpi.l #moduleImage.PROGRAM_ABSOLUTE, moduleImage.Reloc.Program(a3)
	bne.w bad
advance
	adda.w #moduleImage.RELOC_BYTES, a3
	subq.l #1, d2
	bra.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/a0-a3
	tst.l d0
	rts
	.bend  ; eligible
