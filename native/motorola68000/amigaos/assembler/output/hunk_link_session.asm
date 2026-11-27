; File ownership and relocation names for one final Hunk link.
; @opforge-owner: opforge.assembler.output.hunk_link_session
	.module opforge.assembler.output.hunk_link_session
	.cpu 68020
	.use opforge.assembler.layout.assembly as assembly
	.use opforge.assembler.layout.linklib as libraries
	.use opforge.assembler.source.records as source
	.use opforge.assembler.output.hunk_archive as archive
	.use opforge.assembler.output.hunk_link as link
	.use opforge.platform.files as files
	.use opforge.platform.memory as memory
	.pub
State	.struct
Entries	.res memory.Block.Used+4
Pointers	.res memory.Block.Used+4
References	.res memory.Block.Used+4
Link	.res link.FRAME_BYTES
	.endstruct
STATE_BYTES = State.Link+link.FRAME_BYTES
	.priv
Entry	.struct
Path	.long ?
Bytes	.res memory.Block.Used+4
Archive	.res archive.FRAME_BYTES
	.endstruct
ENTRY_BYTES = Entry.Archive+archive.FRAME_BYTES
	.section code, kind=code
	.pub
; A0=zeroed State, A1=library metadata, A2=project hunk.Frame, A3=relocation
; Block, A4=slot-to-part table, A5=DOS. Return D0/CCR=status, A1=linked Frame
; on success. Other inputs preserved. The State owns all link allocations.
build	.block
	movem.l d1-d7/a0/a2-a6, -(sp)
	movea.l a0, a6
	bsr.w release
	move.l a2, State.Link+link.Frame.Source(a6)
	movea.l a1, a2
	movea.l libraries.State.Records+memory.Block.Pointer(a2), a0
	move.l libraries.State.Records+memory.Block.Used(a2), d7
	moveq #0, d6
nextFile
	tst.l d7
	beq.w collectPointers
	tst.b source.LibraryRecord.PathBytes(a0)
	beq.w nextRecord
	lea source.LibraryRecord.Path(a0), a1
	bsr.w loadFile
	bne.w bad
	add.l d1, d6
nextRecord
	moveq #0, d0
	move.b source.RecordHeader.Length(a0), d0
	addq.l #1, d0
	sub.l d0, d7
	adda.l d0, a0
	bra.w nextFile
collectPointers
	lea State.Pointers(a6), a0
	move.l d6, d0
	lsl.l #2, d0
	jsr memory.reserve
	bne.w bad
	move.l d6, State.Link+link.Frame.ArchiveCount(a6)
	movea.l memory.Block.Pointer(a0), a1
	move.l a1, State.Link+link.Frame.Archives(a6)
	movea.l State.Entries+memory.Block.Pointer(a6), a0
pointer
	tst.l d6
	beq.w collectRefs
	move.l a0, d0
	addi.l #Entry.Archive, d0
	move.l d0, (a1)+
	adda.w #ENTRY_BYTES, a0
	subq.l #1, d6
	bra.w pointer
collectRefs
	movea.l memory.Block.Pointer(a3), a1
	move.l memory.Block.Used(a3), d7
	moveq #0, d6
nextRef
	tst.l d7
	beq.w linkOutput
	moveq #0, d0
	move.b assembly.OutputReloc.Target(a1), d0
	cmpi.l #source.LINKLIB_FIRST_TARGET, d0
	blo.w advance
	tst.w assembly.OutputReloc.Flags(a1)
	bne.w bad
	moveq #0, d2
	move.b assembly.OutputReloc.Source(a1), d2
	cmpi.l #source.SECTION_CAPACITY, d2
	bhs.w bad
	move.b 0(a4, d2.w), d2
	cmpi.b #$ff, d2
	beq.w advance
	move.l assembly.OutputReloc.Offset(a1), d3
	move.l a1, -(sp)
	movea.l a2, a0
	jsr libraries.lookup
	bne.w badLookup
	lea State.References(a6), a0
	move.l memory.Block.Used(a0), d0
	addi.l #link.REFERENCE_BYTES, d0
	jsr memory.reserve
	bne.w badLookup
	movea.l memory.Block.Pointer(a0), a3
	adda.l memory.Block.Used(a0), a3
	move.l d2, link.Reference.Part(a3)
	move.l d3, link.Reference.Offset(a3)
	move.l a1, link.Reference.Name(a3)
	move.l d1, link.Reference.NameBytes(a3)
	addi.l #link.REFERENCE_BYTES, memory.Block.Used(a0)
	addq.l #1, d6
	movea.l (sp)+, a1
advance
	adda.w #assembly.OUTPUT_RELOC_BYTES, a1
	subi.l #assembly.OUTPUT_RELOC_BYTES, d7
	bra.w nextRef
linkOutput
	move.l d6, State.Link+link.Frame.ReferenceCount(a6)
	move.l State.References+memory.Block.Pointer(a6), State.Link+link.Frame.References(a6)
	lea State.Link(a6), a0
	jsr link.build
	lea State.Link+link.Frame.Result(a6), a1
	bra.w done
badLookup
	addq.l #4, sp
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; build

; A0=State. Release temporary linker storage; preserve all registers.
release	.block
	movem.l d0-d2/a0-a3, -(sp)
	movea.l a0, a3
	lea State.Link(a3), a0
	jsr link.release
	movea.l State.Entries+memory.Block.Pointer(a3), a2
	move.l State.Entries+memory.Block.Used(a3), d2
next
	tst.l d2
	beq.w blocks
	lea Entry.Archive(a2), a0
	jsr archive.release
	lea Entry.Bytes(a2), a0
	jsr memory.release
	adda.w #ENTRY_BYTES, a2
	subi.l #ENTRY_BYTES, d2
	bra.w next
blocks
	lea State.Entries(a3), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.Pointers(a3), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	lea State.References(a3), a0
	jsr memory.release
	clr.l memory.Block.Used(a0)
	movem.l (sp)+, d0-d2/a0-a3
	rts
	.bend  ; release
	.priv

; A1=borrowed path, A5=DOS, A6=State. D1=1 when newly loaded or 0 if present.
; D0/CCR=status; preserve A0 and remaining registers.
loadFile	.block
	movem.l d2-d7/a0-a5, -(sp)
	movea.l a1, a4
	lea State.Entries(a6), a0
	movea.l memory.Block.Pointer(a0), a2
	move.l memory.Block.Used(a0), d6
search
	tst.l d6
	beq.w append
	movea.l a4, a1
	movea.l Entry.Path(a2), a3
compare
	move.b (a1)+, d0
	cmp.b (a3)+, d0
	bne.w advance
	tst.b d0
	bne.w compare
	moveq #0, d1
	bra.w good
advance
	adda.w #ENTRY_BYTES, a2
	subi.l #ENTRY_BYTES, d6
	bra.w search
append
	move.l memory.Block.Used(a0), d6
	move.l d6, d0
	addi.l #ENTRY_BYTES, d0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a3
	adda.l d6, a3
	addi.l #ENTRY_BYTES, memory.Block.Used(a0)
	movea.l a3, a0
	moveq #ENTRY_BYTES/4-1, d0
clear
	clr.l (a0)+
	dbra d0, clear
	move.l a4, Entry.Path(a3)
	movea.l a4, a0
	lea Entry.Bytes(a3), a1
	movea.l a5, a2
	jsr files.load
	bne.w bad
	lea Entry.Archive(a3), a0
	move.l Entry.Bytes+memory.Block.Pointer(a3), archive.Frame.Data(a0)
	move.l Entry.Bytes+memory.Block.Used(a3), archive.Frame.Bytes(a0)
	jsr archive.read
	bne.w bad
	moveq #1, d1
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d7/a0-a5
	tst.l d0
	rts
	.bend  ; loadFile
	.endsection
	.endmodule
