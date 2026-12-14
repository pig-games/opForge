; @opforge-owner: opforge.assembler.output.artifacts
; Visit relocation groups in first-use order. A target can own separate
; groups for each field width. The high byte of its unit target word is
; private writer scratch, cleared between parts by objectDefinitions.
; D0=bytes of local relocation rows already handled, A6=State.
objectReferences	.block
	move.l d0, d6
	movea.l State.Options+Request.Relocs(a6), a0
	move.l memory.Block.Used(a0), d7
	movea.l memory.Block.Pointer(a0), a4
next
	tst.l d7
	beq.w complete
	cmpi.l #assembly.OUTPUT_RELOC_BYTES, d7
	blo.w bad
	move.l State.UnitSlot(a6), d0
	cmp.b assembly.OutputReloc.Source(a4), d0
	bne.w advance
	cmpi.b #source.LINKLIB_FIRST_TARGET, assembly.OutputReloc.Target(a4)
	bhs.w external
	subi.l #assembly.OUTPUT_RELOC_BYTES, d6
	bcs.w bad
	bra.w advance
external
	moveq #4, d0
	moveq #0, d4
	tst.w assembly.OutputReloc.Flags(a4)
	beq.w bounds
	cmpi.w #1<<assembly.OUTPUT_RELOC_WORD_BIT, assembly.OutputReloc.Flags(a4)
	bne.w bad
	moveq #2, d0
	moveq #1, d4
bounds
	add.l assembly.OutputReloc.Offset(a4), d0
	bcs.w bad
	movea.l State.UnitPart(a6), a0
	cmp.l hunk.Part.Used(a0), d0
	bhi.w bad
	movea.l State.UnitNames+memory.Block.Pointer(a6), a5
	move.l State.UnitNames+memory.Block.Used(a6), d0
lookup
	tst.l d0
	beq.w bad
	move.b assembly.OutputReloc.Target(a4), d1
	cmp.b source.UnitName.Target+1(a5), d1
	beq.w group
	moveq #0, d1
	move.w source.UnitName.Length(a5), d1
	addi.l #source.UnitName.Text+1, d1
	bclr #0, d1
	adda.l d1, a5
	sub.l d1, d0
	bcs.w bad
	bra.w lookup
group
	bset d4, source.UnitName.Target(a5)
	bne.w advance
	moveq #0, d5
	movea.l a4, a1
	move.l d7, d3
count
	move.l (a1), d0
	cmp.l (a4), d0
	bne.w step
	addq.l #1, d5
step
	adda.w #assembly.OUTPUT_RELOC_BYTES, a1
	subi.l #assembly.OUTPUT_RELOC_BYTES, d3
	bcs.w bad
	bne.w count
	lea State.HunkDebugBytes(a6), a0
	moveq #0, d1
	move.w source.UnitName.Length(a5), d1
	move.l d5, d0
	lsl.l #2, d0
	add.l d1, d0
	addi.l #15, d0
	add.l memory.Block.Used(a0), d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a3
	adda.l memory.Block.Used(a0), a3
	lea source.UnitName.Text(a5), a2
	move.l #$81000000, d0  ; EXT_REF32
	tst.w d4
	beq.w emit
	move.l #$83000000, d0  ; EXT_REF16
emit
	bsr.w objectName
	move.l d5, (a3)+
	movea.l a4, a1
offset
	move.l (a1), d0
	cmp.l (a4), d0
	bne.w skip
	move.l assembly.OutputReloc.Offset(a1), (a3)+
	subq.l #1, d5
	beq.w written
skip
	adda.w #assembly.OUTPUT_RELOC_BYTES, a1
	bra.w offset
written
	move.l a3, d0
	sub.l memory.Block.Pointer(a0), d0
	move.l d0, memory.Block.Used(a0)
advance
	adda.w #assembly.OUTPUT_RELOC_BYTES, a4
	subi.l #assembly.OUTPUT_RELOC_BYTES, d7
	bra.w next
complete
	tst.l d6
	bne.w bad
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; objectReferences
