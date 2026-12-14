; Immutable section fragments and opaque bounded patch recipes; no grammar.
; @opforge-owner: opforge.assembler.modules.image
	.module opforge.assembler.modules.image
	.cpu 68020
	.use opforge.assembler.modules.assembly_interface as semantics
	.use opforge.platform.memory as memory
	.use opforge.assembler.source.paths as paths
	.use opforge.assembler.source.records as source
	.use opforge.assembler.layout.linklib as linklib
	.pub
Section	.struct
Name	.res paths.CAPACITY
Bytes	.long ?
Align	.long ?
Kind	.long ?
	.endstruct
SECTION_BYTES = Section.Kind+4
SECTION_LIMIT = source.SECTION_CAPACITY
Header	.struct
Magic	.long ?
Bytes	.long ?
BlockCount	.long ?
Blocks	.long ?
RelocCount	.long ?
Relocs	.long ?
Payload	.long ?
Semantics	.long ?
SemanticsBytes	.long ?
Sections	.long ?
SectionCount	.long ?
Reset	.long ?  ; exact package CPU reset admitted by the private compiler
	.endstruct
HEADER_BYTES = Header.Reset+4
MAGIC = $4f464d49; OFMI: integrity tag, not executor version dispatch
; Fragment section slots (0..31) and kinds fit in bytes. Keep the 32-byte
; row and use an explicit tag so zero fill is distinct from a gap.
FILL_PRESENT = $100
FRAGMENT_LAYOUT = $414c4e31; ALN1, included in the incremental invariant
Block	.struct
Id	.long ?
Offset	.long ?
Bytes	.long ?  ; initialized payload only
Owner	.long ?  ; whole lexical block; zero is unconditional module content
AlignmentOffset	.long ?
Fill	.word ?  ; zero for a gap, FILL_PRESENT plus one byte otherwise
Section	.byte ?
Kind	.byte ?
Alignment	.long ?  ; placement constraint, never frozen payload padding
Extent	.long ?  ; allocation extent; BSS has no initialized payload
	.endstruct
BLOCK_BYTES = Block.Extent+4
Input	.struct
Id	.long ?
Data	.long ?
Bytes	.long ?
Owner	.long ?
AlignmentOffset	.long ?
Fill	.word ?  ; zero for a gap, FILL_PRESENT plus one byte otherwise
Section	.byte ?
Kind	.byte ?
Alignment	.long ?
Extent	.long ?
	.endstruct
INPUT_BYTES = Input.Extent+4
KIND_CODE = 1
KIND_DATA = 2
KIND_BSS = 3
Reloc	.struct
Block	.long ?
Offset	.long ?
Target	.long ?
Addend	.long ?
Span	.long ?
Program	.long ?
Arguments	.long ?
	.endstruct
RELOC_BYTES = Reloc.Arguments+4
PATCH_CAPACITY = 4096
; High word distinguishes library ordinals from OFMA interface import ordinals.
LIBRARY_TARGET = $80010000
LIBRARY_TARGET_MASK = $ffff0000
PROGRAM_ABSOLUTE = $ffffffff
; Shared data recipes reserve IDs outside the package's u16 program domain.
PROGRAM_DATA_DELTA_BE = $fffffffe
PROGRAM_DATA_DELTA_LE = $fffffffd
PROGRAM_SIGNED_DELTA_BE = $fffffffc
PROGRAM_SIGNED_DELTA_LE = $fffffffb
; Delta Span2/4 stores low bits of target+Addend-(Base+Offset)+signed Arguments.
; Its base anchor was proved to share the field fragment; Resolve must prove
; that the target shares the field's final global placement section.
Frame	.struct
Blocks	.long ?
Count	.long ?
Relocs	.long ?
RelocCount	.long ?
Output	.long ?
Capacity	.long ?
Used	.long ?
Semantics	.long ?  ; optional borrowed prepared assembly-interface Frame
SemanticsBytes	.long ?
Sections	.long ?
SectionCount	.long ?
Reset	.long ?
Libraries	.long ?  ; packed .linklib records, before the first fragment payload
LibraryBytes	.long ?
	.endstruct
FRAME_BYTES = Frame.LibraryBytes+4
LinkFrame	.struct
Image	.long ?
ImageBytes	.long ?
BlockId	.long ?
Base	.long ?  ; placement input for the resolver; no implicit self relocation
Output	.long ?
Capacity	.long ?
Used	.long ?
Resolve	.long ?
Context	.long ?
Patch	.long ?
	.endstruct
LINK_FRAME_BYTES = LinkFrame.Patch+4
	.section code, kind=code
	.pub
; A0=Frame. Output=0 measures; otherwise Capacity must cover the result.
; D0/CCR=0 success,1 invalid/capacity. Other registers preserved. Used changes
; only on success; measurement certifies geometry, not complete interface semantics.
; Input rows, source bytes, Frame and output must not overlap. Inputs remain
; readable and immutable, except the writable prepared interface Frame.
; Blocks require strictly increasing unsigned IDs. Relocations require increasing
; (Block,Offset) order with disjoint bounded spans. Tables and payload are
; serialized in input order. Optional semantic data follows zero padding to an
; eight-byte boundary; no process pointers are serialized.
; Geometry and relocation checks precede writing. Interface rejection may leave
; output partially written. Publish only after a successful writing call;
; discard failed output even if a preceding measurement populated Used.
build	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a6
	movea.l Frame.Sections(a6), a0
	move.l Frame.SectionCount(a6), d0
	bsr.w validateSections
	bne.w bad
	cmpi.l #1, Frame.Reset(a6)
	bhi.w bad
	move.l Frame.Count(a6), d6
	move.l Frame.RelocCount(a6), d7
	; Multiplication is bounded before shifts/adds, never a truncated MULU.
	cmpi.l #$ffffffff/BLOCK_BYTES, d6
	bhi.w bad
	cmpi.l #$ffffffff/RELOC_BYTES, d7
	bhi.w bad
	move.l d6, d4
	mulu.l #BLOCK_BYTES, d4
	addi.l #HEADER_BYTES, d4
	move.l Frame.SectionCount(a6), d0
	mulu.l #SECTION_BYTES, d0
	add.l d0, d4
	bcs.w bad
	move.l d7, d0
	mulu.l #RELOC_BYTES, d0
	add.l d0, d4
	bcs.w bad
	move.l Frame.Blocks(a6), d0
	tst.l d6
	beq.w inputReady
	tst.l d0
	beq.w bad
inputReady
	movea.l d0, a2
	move.l d6, d1
	mulu.l #INPUT_BYTES, d1
	add.l d1, d0
	bcs.w bad
	move.l Frame.Relocs(a6), d0
	tst.l d7
	beq.w relocReady
	tst.l d0
	beq.w bad
relocReady
	move.l d7, d1
	mulu.l #RELOC_BYTES, d1
	add.l d1, d0
	bcs.w bad
	moveq #0, d5
checkBlock
	cmp.l d6, d5
	bhs.w checkRelocs
	bsr.w checkInputGeometry
	bne.w bad
	tst.l Frame.SectionCount(a6)
	beq.w declarationReady
	moveq #0, d0
	move.b Input.Section(a2), d0
	cmp.l Frame.SectionCount(a6), d0
	bhs.w bad
	mulu.l #SECTION_BYTES, d0
	movea.l Frame.Sections(a6), a0
	moveq #0, d1
	move.b Input.Kind(a2), d1
	adda.l d0, a0
	cmp.l Section.Kind(a0), d1
	bne.w bad
declarationReady
	move.l Input.Bytes(a2), d0
	add.l d0, d4
	bcs.w bad
	tst.l d0
	beq.w checkId
	move.l Input.Data(a2), d1
	beq.w bad
	add.l d0, d1
	bcs.w bad
checkId
	tst.l d5
	beq.w blockChecked
	move.l -INPUT_BYTES+Input.Id(a2), d0
	cmp.l Input.Id(a2), d0
	bhs.w bad
blockChecked
	adda.w #INPUT_BYTES, a2
	addq.l #1, d5
	bra.w checkBlock
checkRelocs
	movea.l Frame.Relocs(a6), a4
	movea.l Frame.Blocks(a6), a2
	moveq #0, d3
	moveq #0, d2
	moveq #0, d5
nextReloc
	cmp.l d7, d5
	bhs.w checked
locate
	cmp.l d6, d3
	bhs.w bad
	move.l Input.Id(a2), d0
	cmp.l Reloc.Block(a4), d0
	beq.w field
	bhi.w bad
	moveq #0, d2
	adda.w #INPUT_BYTES, a2
	addq.l #1, d3
	bra.w locate
field
	move.l Reloc.Span(a4), d1
	beq.w bad
	cmpi.l #PATCH_CAPACITY, d1
	bhi.w bad
	bsr.w checkRelocRecipe
	bne.w bad
	move.l Reloc.Offset(a4), d0
	cmp.l d2, d0
	blo.w bad
	add.l d1, d0
	bcs.w bad
	cmp.l Input.Bytes(a2), d0
	bhi.w bad
	move.l d0, d2
	adda.w #RELOC_BYTES, a4
	addq.l #1, d5
	bra.w nextReloc
checked
	move.l Frame.LibraryBytes(a6), d0
	add.l d0, d4
	bcs.w bad
	movea.l Frame.Libraries(a6), a0
	jsr linklib.validate
	bne.w bad
	movea.l d1, a3
	movea.l Frame.Semantics(a6), a0
	cmpa.w #0, a0
	beq.w noSemantics
	clr.l semantics.Frame.Output(a0)
	jsr semantics.build
	bne.w bad
	move.l semantics.Frame.Used(a0), Frame.SemanticsBytes(a6)
	move.l d4, d0
	addq.l #7, d0
	bcs.w bad
	andi.l #$fffffff8, d0
	move.l d0, d4
	add.l Frame.SemanticsBytes(a6), d4
	bcs.w bad
	bra.w outputReady
noSemantics
	clr.l Frame.SemanticsBytes(a6)
outputReady
	movea.l Frame.Relocs(a6), a4
	move.l d7, d5
importTarget
	tst.l d5
	beq.w importsChecked
	move.l Reloc.Target(a4), d0
	bpl.w nextImport
	move.l d0, d1
	andi.l #LIBRARY_TARGET_MASK, d1
	cmpi.l #LIBRARY_TARGET, d1
	beq.w libraryImport
	tst.l Frame.SemanticsBytes(a6)
	beq.w bad
	andi.l #$7fffffff, d0
	movea.l Frame.Semantics(a6), a0
	cmp.l semantics.Frame.ImportCount(a0), d0
	bhs.w bad
	bra.w nextImport
libraryImport
	cmpi.l #PROGRAM_ABSOLUTE, Reloc.Program(a4)
	bne.w bad
	andi.l #$ffff, d0
	cmpa.l d0, a3
	bls.w bad
nextImport
	adda.w #RELOC_BYTES, a4
	subq.l #1, d5
	bra.w importTarget
importsChecked
	move.l Frame.Output(a6), d0
	beq.w good
	cmp.l Frame.Capacity(a6), d4
	bhi.w bad
	; Check representable destination extent before constructing any pointers.
	add.l d4, d0
	bcs.w bad
	movea.l Frame.Output(a6), a5
	move.l #MAGIC, Header.Magic(a5)
	move.l d4, Header.Bytes(a5)
	move.l d6, Header.BlockCount(a5)
	clr.l Header.Semantics(a5)
	move.l Frame.SemanticsBytes(a6), Header.SemanticsBytes(a5)
	beq.w semanticHeaderReady
	move.l d4, d0
	sub.l Frame.SemanticsBytes(a6), d0
	move.l d0, Header.Semantics(a5)
semanticHeaderReady
	move.l #HEADER_BYTES, Header.Sections(a5)
	move.l Frame.SectionCount(a6), Header.SectionCount(a5)
	move.l Frame.Reset(a6), Header.Reset(a5)
	move.l Frame.SectionCount(a6), d0
	mulu.l #SECTION_BYTES, d0
	move.l d0, d1
	movea.l Frame.Sections(a6), a0
	lea HEADER_BYTES(a5), a1
	move.l d1, d0
	bsr.w copyBytes
	move.l Frame.SectionCount(a6), d0
	mulu.l #SECTION_BYTES, d0
	addi.l #HEADER_BYTES, d0
	move.l d0, Header.Blocks(a5)
	move.l d7, Header.RelocCount(a5)
	move.l d6, d0
	mulu.l #BLOCK_BYTES, d0
	add.l Header.Blocks(a5), d0
	move.l d0, Header.Relocs(a5)
	movea.l a5, a1
	adda.l d0, a1
	movea.l Frame.Relocs(a6), a0
	move.l d7, d0
	mulu.l #RELOC_BYTES, d0
	bsr.w copyBytes
	move.l d7, d1
	mulu.l #RELOC_BYTES, d1
	add.l Header.Relocs(a5), d1
	movea.l a5, a1
	adda.l d1, a1
	movea.l Frame.Libraries(a6), a0
	move.l Frame.LibraryBytes(a6), d0
	bsr.w copyBytes
	add.l Frame.LibraryBytes(a6), d1
	move.l d1, Header.Payload(a5)
	movea.l a5, a3
	adda.l Header.Blocks(a5), a3
	movea.l Frame.Blocks(a6), a2
	moveq #0, d5
writeBlock
	cmp.l d6, d5
	bhs.w writeSemantics
	move.l Input.Id(a2), Block.Id(a3)
	move.l d1, Block.Offset(a3)
	move.l Input.Bytes(a2), Block.Bytes(a3)
	move.l Input.Owner(a2), Block.Owner(a3)
	move.l Input.AlignmentOffset(a2), Block.AlignmentOffset(a3)
	move.w Input.Fill(a2), Block.Fill(a3)
	move.b Input.Section(a2), Block.Section(a3)
	move.b Input.Kind(a2), Block.Kind(a3)
	move.l Input.Alignment(a2), Block.Alignment(a3)
	move.l Input.Extent(a2), Block.Extent(a3)
	movea.l Input.Data(a2), a0
	movea.l a5, a1
	adda.l d1, a1
	move.l Input.Bytes(a2), d0
	bsr.w copyBytes
	add.l Input.Bytes(a2), d1
	adda.w #INPUT_BYTES, a2
	adda.w #BLOCK_BYTES, a3
	addq.l #1, d5
	bra.w writeBlock
writeSemantics
	tst.l Frame.SemanticsBytes(a6)
	beq.w good
	movea.l a5, a1
	adda.l d1, a1
padding
	cmp.l Header.Semantics(a5), d1
	bhs.w semanticPayload
	clr.b (a1)+
	addq.l #1, d1
	bra.w padding
semanticPayload
	movea.l Frame.Semantics(a6), a0
	move.l a1, semantics.Frame.Output(a0)
	move.l Frame.SemanticsBytes(a6), semantics.Frame.Capacity(a0)
	jsr semantics.build
	bne.w bad
good
	move.l d4, Frame.Used(a6)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; build

; A0=image,D0=exact bytes. D0/CCR=status; all other registers preserved.
; Canonical contiguous table/payload layout is required. Empty blocks are legal.
; All words use native 68020 big-endian order. Caller supplies readable bytes;
; base and length must form a nonwrapping address extent.
validate	.block
	movem.l d1-d7/a0-a6, -(sp)
	subq.l #4, sp  ; validated library binding count
	movea.l a0, a6
	move.l d0, d7
	move.l a0, d0
	beq.w bad
	cmpi.l #HEADER_BYTES, d7
	blo.w bad
	move.l a0, d0
	add.l d7, d0
	bcs.w bad
	cmpi.l #MAGIC, Header.Magic(a6)
	bne.w bad
	cmp.l Header.Bytes(a6), d7
	bne.w bad
	cmpi.l #HEADER_BYTES, Header.Sections(a6)
	bne.w bad
	cmpi.l #1, Header.Reset(a6)
	bhi.w bad
	move.l Header.SectionCount(a6), d0
	cmpi.l #SECTION_LIMIT, d0
	bhi.w bad
	mulu.l #SECTION_BYTES, d0
	addi.l #HEADER_BYTES, d0
	cmp.l d7, d0
	bhi.w bad
	cmp.l Header.Blocks(a6), d0
	bne.w bad
	lea HEADER_BYTES(a6), a0
	move.l Header.SectionCount(a6), d0
	bsr.w validateSections
	bne.w bad
	move.l Header.BlockCount(a6), d6
	move.l d7, d0
	sub.l Header.Blocks(a6), d0
	moveq #BLOCK_BYTES, d1
	divu.l d1, d0
	cmp.l d0, d6
	bhi.w bad
	move.l d6, d4
	mulu.l #BLOCK_BYTES, d4
	add.l Header.Blocks(a6), d4
	cmp.l Header.Relocs(a6), d4
	bne.w bad
	move.l d7, d0
	sub.l d4, d0
	moveq #RELOC_BYTES, d1
	divu.l d1, d0
	move.l Header.RelocCount(a6), d5
	cmp.l d0, d5
	bhi.w bad
	mulu.l #RELOC_BYTES, d5
	add.l d5, d4
	move.l Header.Payload(a6), d0
	cmp.l d7, d0
	bhi.w bad
	sub.l d4, d0
	bcs.w bad
	movea.l a6, a0
	adda.l d4, a0
	jsr linklib.validate
	bne.w bad
	move.l d1, (sp)
	move.l Header.Payload(a6), d4
	movea.l a6, a2
	adda.l Header.Blocks(a6), a2
	moveq #0, d5
nextBlock
	cmp.l d6, d5
	bhs.w relocs
	bsr.w checkBlockGeometry
	bne.w bad
	tst.l Header.SectionCount(a6)
	beq.w declarationReady
	moveq #0, d0
	move.b Block.Section(a2), d0
	cmp.l Header.SectionCount(a6), d0
	bhs.w bad
	mulu.l #SECTION_BYTES, d0
	lea HEADER_BYTES(a6), a0
	moveq #0, d1
	move.b Block.Kind(a2), d1
	adda.l d0, a0
	cmp.l Section.Kind(a0), d1
	bne.w bad
declarationReady
	cmp.l Block.Offset(a2), d4
	bne.w bad
	add.l Block.Bytes(a2), d4
	bcs.w bad
	cmp.l d7, d4
	bhi.w bad
	tst.l d5
	beq.w blockOk
	move.l -BLOCK_BYTES+Block.Id(a2), d0
	cmp.l Block.Id(a2), d0
	bhs.w bad
blockOk
	adda.w #BLOCK_BYTES, a2
	addq.l #1, d5
	bra.w nextBlock
relocs
	tst.l Header.SemanticsBytes(a6)
	beq.w noSemantics
	move.l d4, d0
	addq.l #7, d0
	bcs.w bad
	andi.l #$fffffff8, d0
	cmp.l Header.Semantics(a6), d0
	bne.w bad
	cmp.l d7, d0
	bhi.w bad
	move.l d7, d1
	sub.l d0, d1
	cmp.l Header.SemanticsBytes(a6), d1
	bne.w bad
	movea.l a6, a0
	adda.l d4, a0
padding
	cmp.l Header.Semantics(a6), d4
	bhs.w semanticPayload
	tst.b (a0)+
	bne.w bad
	addq.l #1, d4
	bra.w padding
semanticPayload
	move.l Header.SemanticsBytes(a6), d0
	jsr semantics.validate
	bne.w bad
	movea.l a0, a3
	move.l semantics.Header.SymbolCount(a3), d5
	adda.l semantics.Header.Symbols(a3), a3
symbolFragment
	tst.l d5
	beq.w relocationTable
	move.l semantics.Symbol.Fragment(a3), d1
	beq.w nextSymbol
	movea.l a6, a0
	bsr.w descriptorValidated
	bne.w bad
nextSymbol
	adda.w #semantics.SYMBOL_BYTES, a3
	subq.l #1, d5
	bra.w symbolFragment
noSemantics
	tst.l Header.Semantics(a6)
	bne.w bad
	cmp.l d7, d4
	bne.w bad
relocationTable
	movea.l a6, a4
	adda.l Header.Relocs(a6), a4
	movea.l a6, a2
	adda.l Header.Blocks(a6), a2
	moveq #0, d3
	moveq #0, d2
	moveq #0, d5
nextReloc
	cmp.l Header.RelocCount(a6), d5
	bhs.w good
locate
	cmp.l d6, d3
	bhs.w bad
	move.l Block.Id(a2), d0
	cmp.l Reloc.Block(a4), d0
	beq.w field
	bhi.w bad
	moveq #0, d2
	adda.w #BLOCK_BYTES, a2
	addq.l #1, d3
	bra.w locate
field
	move.l Reloc.Target(a4), d0
	bpl.w targetChecked
	move.l d0, d1
	andi.l #LIBRARY_TARGET_MASK, d1
	cmpi.l #LIBRARY_TARGET, d1
	beq.w storedLibraryImport
	tst.l Header.SemanticsBytes(a6)
	beq.w bad
	andi.l #$7fffffff, d0
	movea.l a6, a0
	adda.l Header.Semantics(a6), a0
	cmp.l semantics.Header.ImportCount(a0), d0
	bhs.w bad
	bra.w targetChecked
storedLibraryImport
	cmpi.l #PROGRAM_ABSOLUTE, Reloc.Program(a4)
	bne.w bad
	andi.l #$ffff, d0
	cmp.l (sp), d0
	bhs.w bad
targetChecked
	move.l Reloc.Span(a4), d1
	beq.w bad
	cmpi.l #PATCH_CAPACITY, d1
	bhi.w bad
	bsr.w checkRelocRecipe
	bne.w bad
	move.l Reloc.Offset(a4), d0
	cmp.l d2, d0
	blo.w bad
	add.l d1, d0
	bcs.w bad
	cmp.l Block.Bytes(a2), d0
	bhi.w bad
	move.l d0, d2
	adda.w #RELOC_BYTES, a4
	addq.l #1, d5
	bra.w nextReloc
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	addq.l #4, sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; validate

; A0=validated image. A1=borrowed library declarations, D2=bytes and
; D1=number of binding slots. D0/CCR=status, other registers preserved.
libraryView	.block
	move.l Header.RelocCount(a0), d0
	mulu.l #RELOC_BYTES, d0
	add.l Header.Relocs(a0), d0
	movea.l a0, a1
	adda.l d0, a1
	move.l Header.Payload(a0), d2
	sub.l d0, d2
	move.l a0, -(sp)
	movea.l a1, a0
	move.l d2, d0
	jsr linklib.validate
	movea.l (sp)+, a0
	rts
	.bend  ; libraryView

; A0=image,D0=bytes. Success A1=borrowed semantic image,D1=bytes.
; D0/CCR=status; missing semantics is NOT_FOUND; others preserved.
; The view owns no pointers and remains valid only while its image is retained.
semanticView	.block
	bsr.w validate
	bne.w done
	move.l Header.SemanticsBytes(a0), d0
	beq.w absent
	move.l d0, d1
	movea.l a0, a1
	adda.l Header.Semantics(a0), a1
	moveq #0, d0
	bra.w done
absent
	moveq #semantics.NOT_FOUND, d0
done
	tst.l d0
	rts
	.bend  ; semanticView

; A0=object,D0=exact bytes. D0/CCR=status,A1=borrowed flat interface,D1=bytes.
; Other registers preserved. View expires when the object owner is released.
valueView	.block
	movem.l a0, -(sp)
	bsr.w semanticView
	bne.w done
	movea.l a1, a0
	move.l d1, d0
	jsr semantics.valuesView
done
	movem.l (sp)+, a0
	tst.l d0
	rts
	.bend  ; valueView

; A0=image,D1=block ID. D0/CCR=status,A1=payload,D1=length; others preserved.
; Missing blocks are invalid; failure preserves A1/D1. Image MUST have passed validate for these exact
; bytes and remained immutable since then. No validation or table scan repeats.
findValidated	.block
	movem.l d1/a2, -(sp)
	bsr.w descriptorValidated
	bne.w done
	movea.l a1, a2
	movea.l a0, a1
	adda.l Block.Offset(a2), a1
	move.l Block.Bytes(a2), d0
	move.l d0, 0(sp)
	moveq #0, d0
done
	movem.l (sp)+, d1/a2
	tst.l d0
	rts
	.bend  ; findValidated

; A0=validated image,D1=fragment ID. A1=borrowed Block row on success.
; D0/CCR=status; other registers preserved, A1 unchanged on failure. The row
; contains only offsets and numeric geometry, and moves with the image.
descriptorValidated	.block
	movem.l d2-d5/a0/a2, -(sp)
	moveq #0, d2
	move.l Header.BlockCount(a0), d3
next
	cmp.l d3, d2
	bhs.w bad
	move.l d3, d4
	sub.l d2, d4
	lsr.l #1, d4
	add.l d2, d4
	move.l d4, d5
	mulu.l #BLOCK_BYTES, d5
	movea.l a0, a2
	adda.l Header.Blocks(a0), a2
	adda.l d5, a2
	cmp.l Block.Id(a2), d1
	beq.w found
	blo.w lower
	move.l d4, d2
	addq.l #1, d2
	bra.w next
lower
	move.l d4, d3
	bra.w next
found
	movea.l a2, a1
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d2-d5/a0/a2
	tst.l d0
	rts
	.bend  ; descriptorValidated

; A0=LinkFrame. Copies one selected block and executes bounded patch recipes.
; D0/CCR=status; other registers preserved. Used changes only on success.
; Resolve(A0=Context,D1=opaque target,D2=program)->D0=status,D1=address;
; Absolute recipes may resolve section-relative fields for a relocatable writer;
; other recipes require absolute targets. The consumer owns this choice.
; it preserves other registers and MUST be pure/stable across both passes.
; Base is available in the caller's context; targets never implicitly add Base.
; Address+unsigned Addend overflow is rejected. All selected resolutions and
; ranges are checked before output mutation. Atomic failure relies on the pure
; resolver/patcher precondition; changing callbacks violate this contract.
; Patch(A0=Context,A1=destination,D0=span capacity,D1=program,D2=arguments,
; D3=Base+field offset,D4=resolved target+addend)->D0=status,D1=written.
; Other registers preserved. Patch must be pure/stable across both passes and
; write only within its capacity. Exactly Span bytes must be produced.
; Shared data and signed fixed-field delta recipes write bytes without Patch.
; Other nonabsolute recipes require Patch and the producer's package identity.
; This private image does not yet serialize a package fingerprint.
; Preflight uses bounded stack scratch.
; Input/output/Frame do not overlap.
link	.block
	movem.l d1/a0-a1, -(sp)
	movea.l a0, a1
	move.l LinkFrame.ImageBytes(a1), d0
	movea.l LinkFrame.Image(a1), a0
	bsr.w validate
	bne.w done
	movea.l a1, a0
	bsr.w linkValidated
done
	movem.l (sp)+, d1/a0-a1
	tst.l d0
	rts
	.bend  ; link

; Same linking contract on a validated immutable image. A1/D1 return the
; borrowed relocation rows/count for this fragment, or zero/zero on failure.
; The range expires when the image owner retires or replaces its payload.
linkValidated	.block
	movem.l d2-d7/a0/a2-a6, -(sp)
	suba.l #PATCH_CAPACITY, sp
	movea.l a0, a6
	movea.l LinkFrame.Image(a6), a0
	move.l LinkFrame.ImageBytes(a6), d0
	move.l LinkFrame.BlockId(a6), d1
	bsr.w descriptorValidated
	bne.w bad
	move.l LinkFrame.Base(a6), d0
	move.l Block.Alignment(a1), d2
	subq.l #1, d2
	and.l d0, d2
	cmp.l Block.AlignmentOffset(a1), d2
	bne.w bad
	add.l Block.Extent(a1), d0
	bcs.w bad
	bsr.w findValidated
	bne.w bad
	movea.l a1, a5
	move.l d1, d7
	move.l LinkFrame.Base(a6), d0
	add.l d7, d0
	bcs.w bad
	cmp.l LinkFrame.Capacity(a6), d7
	bhi.w bad
	move.l LinkFrame.Output(a6), d0
	tst.l d7
	beq.w outputReady
	tst.l d0
	beq.w bad
outputReady
	add.l d7, d0
	bcs.w bad
	; Binary lower bound reads relocation metadata only; no payload is touched.
	movea.l LinkFrame.Image(a6), a4
	moveq #0, d2
	move.l Header.RelocCount(a4), d3
	adda.l Header.Relocs(a4), a4
lowerBound
	cmp.l d3, d2
	bhs.w rangeReady
	move.l d3, d4
	sub.l d2, d4
	lsr.l #1, d4
	add.l d2, d4
	move.l d4, d0
	mulu.l #RELOC_BYTES, d0
	movea.l a4, a2
	adda.l d0, a2
	move.l Reloc.Block(a2), d0
	cmp.l LinkFrame.BlockId(a6), d0
	bhs.w lowerHalf
	move.l d4, d2
	addq.l #1, d2
	bra.w lowerBound
lowerHalf
	move.l d4, d3
	bra.w lowerBound
rangeReady
	movea.l LinkFrame.Image(a6), a2
	move.l Header.RelocCount(a2), d3
	sub.l d2, d3
	mulu.l #RELOC_BYTES, d2
	adda.l d2, a4
	movea.l a4, a2
	moveq #0, d6
pass
	movea.l a2, a4
	move.l d3, d5
next
	tst.l d5
	beq.w passDone
	move.l Reloc.Block(a4), d0
	cmp.l LinkFrame.BlockId(a6), d0
	bne.w passDone
	move.l LinkFrame.Resolve(a6), d0
	beq.w bad
	movea.l d0, a3
	movea.l LinkFrame.Context(a6), a0
	move.l Reloc.Target(a4), d1
	move.l d2, -(sp)
	move.l Reloc.Program(a4), d2
	jsr (a3)
	move.l (sp)+, d2
	tst.l d0
	bne.w bad
	add.l Reloc.Addend(a4), d1
	bcs.w bad
	movea.l sp, a1
	tst.l d6
	beq.w destinationReady
	movea.l LinkFrame.Output(a6), a1
	adda.l Reloc.Offset(a4), a1
destinationReady
	cmpi.l #PROGRAM_ABSOLUTE, Reloc.Program(a4)
	beq.w absolute
	cmpi.l #PROGRAM_DATA_DELTA_BE, Reloc.Program(a4)
	beq.w dataDelta
	cmpi.l #PROGRAM_DATA_DELTA_LE, Reloc.Program(a4)
	beq.w dataDelta
	cmpi.l #PROGRAM_SIGNED_DELTA_BE, Reloc.Program(a4)
	beq.w signedDelta
	cmpi.l #PROGRAM_SIGNED_DELTA_LE, Reloc.Program(a4)
	bne.w program
signedDelta
	bsr.w signedDeltaValue
	bne.w bad
	bra.w writeDelta
dataDelta
	; The base anchor shares the field fragment. Their movement cancels;
	; resolve has already proved the target shares the final global section.
	; Word/long directives intentionally retain only the low output bits.
	sub.l LinkFrame.Base(a6), d1
	sub.l Reloc.Offset(a4), d1
	add.l Reloc.Arguments(a4), d1
writeDelta
	movem.l d2-d4, -(sp)
	move.l Reloc.Span(a4), d2
	cmpi.l #PROGRAM_DATA_DELTA_LE, Reloc.Program(a4)
	beq.w littleDelta
	cmpi.l #PROGRAM_SIGNED_DELTA_LE, Reloc.Program(a4)
	beq.w littleDelta
	move.l d2, d3
	subq.l #1, d3
	lsl.l #3, d3
bigDelta
	move.l d1, d4
	lsr.l d3, d4
	move.b d4, (a1)+
	subi.l #8, d3
	subq.l #1, d2
	bne.w bigDelta
	bra.w deltaDone
littleDelta
	move.b d1, (a1)+
	lsr.l #8, d1
	subq.l #1, d2
	bne.w littleDelta
deltaDone
	movem.l (sp)+, d2-d4
	bra.w advance
absolute
	; The native 68020 supports unaligned long stores; wire order is BE32.
	move.l d1, (a1)
	bra.w advance
program
	move.l LinkFrame.Patch(a6), d0
	beq.w bad
	movea.l d0, a3
	; D2/D3/D4 retain the relocation range across callback arguments.
	movem.l d2-d4, -(sp)
	move.l d1, d4
	move.l LinkFrame.Base(a6), d3
	add.l Reloc.Offset(a4), d3
	move.l Reloc.Arguments(a4), d2
	move.l Reloc.Program(a4), d1
	move.l Reloc.Span(a4), d0
	movea.l LinkFrame.Context(a6), a0
	jsr (a3)
	movem.l (sp)+, d2-d4
	tst.l d0
	bne.w bad
	cmp.l Reloc.Span(a4), d1
	bne.w bad
advance
	adda.w #RELOC_BYTES, a4
	subq.l #1, d5
	bra.w next
passDone
	tst.l d6
	bne.w good
	movea.l a5, a0
	movea.l LinkFrame.Output(a6), a1
	move.l d7, d0
	bsr.w copyBytes
	moveq #1, d6
	bra.w pass
good
	move.l d7, LinkFrame.Used(a6)
	movea.l a2, a1
	move.l d3, d1
	sub.l d5, d1
	moveq #0, d0
	bra.w done
bad
	suba.l a1, a1
	moveq #0, d1
	moveq #1, d0
done
	adda.l #PATCH_CAPACITY, sp
	movem.l (sp)+, d2-d7/a0/a2-a6
	tst.l d0
	rts
	.bend  ; linkValidated

	.priv
; A4=recipe,A6=LinkFrame,D1=resolved target+addend. D0=status,
; D1=signed adjusted difference on success; others preserved. Compare unsigned
; addresses before subtraction so crossing the sign bit is not false overflow.
signedDeltaValue	.block
	move.l d2, -(sp)
	move.l LinkFrame.Base(a6), d2
	add.l Reloc.Offset(a4), d2
	bcs.w bad
	cmp.l d2, d1
	bhs.w positive
	sub.l d2, d1
	bpl.w bad
	bra.w adjusted
positive
	sub.l d2, d1
	bmi.w bad
adjusted
	add.l Reloc.Arguments(a4), d1
	bvs.w bad
	move.l Reloc.Span(a4), d2
	cmpi.l #4, d2
	beq.w good
	cmpi.l #2, d2
	beq.w wordRange
	cmpi.l #1, d2
	bne.w bad
	cmpi.l #-128, d1
	blt.w bad
	cmpi.l #127, d1
	bgt.w bad
	bra.w good
wordRange
	cmpi.l #-32768, d1
	blt.w bad
	cmpi.l #32767, d1
	bgt.w bad
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	move.l (sp)+, d2
	tst.l d0
	rts
	.bend  ; signedDeltaValue

; A4=relocation row,D1=bounded nonzero span. D0/CCR=status;
; other registers preserved. Unknown opaque programs remain callback-owned.
checkRelocRecipe	.block
	cmpi.l #PROGRAM_ABSOLUTE, Reloc.Program(a4)
	beq.w absolute
	cmpi.l #PROGRAM_DATA_DELTA_BE, Reloc.Program(a4)
	beq.w dataDelta
	cmpi.l #PROGRAM_DATA_DELTA_LE, Reloc.Program(a4)
	beq.w dataDelta
	cmpi.l #PROGRAM_SIGNED_DELTA_BE, Reloc.Program(a4)
	beq.w signedDelta
	cmpi.l #PROGRAM_SIGNED_DELTA_LE, Reloc.Program(a4)
	bne.w good
signedDelta
	tst.l Reloc.Target(a4)
	ble.w bad
	cmpi.l #1, d1
	beq.w good
dataDelta
	; Only local targets and warning-free word/long narrowing are supported.
	tst.l Reloc.Target(a4)
	ble.w bad
	cmpi.l #2, d1
	beq.w good
absolute
	cmpi.l #4, d1
	bne.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; checkRelocRecipe

; A0=declared section rows,D0=count. Empty declarations retain their names.
; D0/CCR=status; other registers preserved. Zero rows needs no pointer.
validateSections	.block
	movem.l d1-d4/a0-a1, -(sp)
	cmpi.l #SECTION_LIMIT, d0
	bhi.w bad
	move.l d0, d4
	beq.w good
	move.l a0, d1
	beq.w bad
next
	move.l Section.Bytes(a0), d1
	beq.w bad
	cmpi.l #paths.CAPACITY, d1
	bhs.w bad
	tst.b 0(a0, d1.l)
	bne.w bad
	move.l Section.Kind(a0), d2
	cmpi.l #KIND_CODE, d2
	blo.w bad
	cmpi.l #KIND_BSS, d2
	bhi.w bad
	move.l Section.Align(a0), d2
	beq.w bad
	move.l d2, d3
	subq.l #1, d3
	and.l d2, d3
	bne.w bad
	movea.l a0, a1
name
	tst.b (a1)+
	beq.w bad
	subq.l #1, d1
	bne.w name
	adda.l #SECTION_BYTES, a0
	subq.l #1, d4
	bne.w next
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a1
	tst.l d0
	rts
	.bend  ; validateSections

; A2=input/serialized row. Their numeric geometry shares explicit offsets.
; D0/CCR=status; D1-D2 clobbered. No pointers or payload bytes are read.
checkInputGeometry	.block
	moveq #0, d0
	move.b Input.Kind(a2), d0
	move.l Input.Alignment(a2), d1
	move.l Input.Extent(a2), d2
	bra.w checkGeometry
	.bend  ; checkInputGeometry
checkBlockGeometry	.block
	moveq #0, d0
	move.b Block.Kind(a2), d0
	move.l Block.Alignment(a2), d1
	move.l Block.Extent(a2), d2
	bra.w checkGeometry
	.bend  ; checkBlockGeometry
; Both row layouts intentionally share the same geometry fields.
checkGeometry	.block
	cmpi.l #KIND_CODE, d0
	blo.w bad
	cmpi.l #KIND_BSS, d0
	bhi.w bad
	cmp.l Input.AlignmentOffset(a2), d1
	bls.w bad
	move.l d1, -(sp)
	subq.l #1, d1
	and.l (sp)+, d1
	bne.w bad
	move.w Input.Fill(a2), d1
	beq.w gap
	lsr.w #8, d1
	cmpi.w #1, d1
	bne.w bad
	cmpi.l #KIND_BSS, d0
	beq.w bad
	bra.w initialized
gap
	tst.l Input.AlignmentOffset(a2)
	bne.w bad
	cmpi.l #KIND_BSS, d0
	beq.w bss
initialized
	cmp.l Input.Bytes(a2), d2
	bne.w bad
	bra.w good
bss
	tst.l Input.Bytes(a2)
	bne.w bad
good
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; checkGeometry
; A0/A1=nonoverlapping readable/writable ranges,D0=bytes. Other data registers
; preserved. The caller validated extents; empty ranges need no valid pointer.
copyBytes	.block
	.include "../../platform/copy_longs.i"
	.bend  ; copyBytes
	.endsection
	.endmodule
