; Checked Hunk geometry over caller-owned section bytes and fixups.
; @opforge-owner: opforge.assembler.output.hunk_image
	.module opforge.assembler.output.hunk_image
	.cpu 68020
	.pub
Frame	.struct
Segments	.long ?
Count	.long ?
Used	.long ?
	.endstruct
Part	.struct
Kind	.word ?  ; 1=code, 2=data, 3=bss
Reserved	.word ?  ; memory flags in the high word of a Hunk size or type
Data	.long ?  ; borrowed bytes or reader handle for a streamed payload
Used	.long ?
Size	.long ?
Fixups	.long ?
FixupCount	.long ?
DebugData	.long ?  ; borrowed prevalidated HUNK_SYMBOL, HUNK_DEBUG or HUNK_EXT blocks
DebugBytes	.long ?  ; aligned byte count; zero means absent
	.endstruct
Reloc	.struct
Target	.long ?  ; zero-based index in Frame.Segments
Offset	.long ?  ; byte offset of an initialized absolute longword
	.endstruct
SEGMENT_BYTES = Part.DebugBytes+4
FIXUP_BYTES = Reloc.Offset+4
MAX_SEGMENTS = 32
HUNK_LIB = $3fa
HUNK_INDEX = $3fb
HUNK_HEADER = $3f3
HUNK_CODE = $3e9
HUNK_DATA = $3ea
HUNK_BSS = $3eb
HUNK_RELOC32 = $3ec
HUNK_END = $3f2
STATUS_OK = 0
STATUS_BAD = 1
	.pub
.ifdef OPFORGE_LINK_HUNK_SERVICES
	.priv
	.linklib "../../opforge-hunk.lib", validateFromArchive=opforge.assembler.output.hunk_image.validate
	.linklib "../../opforge-hunk.lib", validateUnitFromArchive=opforge.assembler.output.hunk_image.validateUnit
	.linklib "../../opforge-hunk.lib", validateLibraryFromArchive=opforge.assembler.output.hunk_image.validateLibrary
	.section code, kind=code
	.pub
; The dispatch entries form one public veneer table with ordinary fragment addresses.
validate
	jmp validateFromArchive
validateLibrary
	jmp validateLibraryFromArchive
validateUnit
	jmp validateUnitFromArchive
	.endsection
.else
.ifdef OPFORGE_BUILD_HUNK_LIBRARY
	.section hunk_image_code, kind=code
.else
	.section code, kind=code
.endif
	.pub

; A0=Frame. Validate input and publish the exact Hunk byte count in Used.
; D0/CCR=0 on success, 1 on failure; other registers preserved. Failure clears Used.
; Fixups require ascending byte offsets; interleaved target sections are allowed.
; Caller validates debug block contents and owns their storage until streaming ends.
validate	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a4
	clr.l Frame.Used(a4)
	suba.l a3, a3
	bsr.w measure
	bne.w done
	move.l d1, Frame.Used(a4)
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; validate
; A0=Frame. Measure library body (without LIB header or INDEX).
; Same status/preservation contract as validate; indexed sizes are 16-bit longs.
validateLibrary	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l #1, a3
	bra.w body
	.bend  ; validateLibrary

; A0=Frame. Units have no executable header or 16-bit library index.
validateUnit	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l #2, a3
	bra.w body
	.bend  ; validateUnit
	.priv
body	.block
	movea.l a0, a4
	clr.l Frame.Used(a4)
	bsr.w measure
	bne.w done
	move.l d1, Frame.Used(a4)
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; body
	.priv

; Validate the complete input and measure with checked 32-bit arithmetic.
; A4=Frame. D1=total byte count on success; D0/CCR=status.
measure	.block
	move.l Frame.Count(a4), d7
	beq.w bad
	cmpi.l #MAX_SEGMENTS, d7
	bhi.w bad
	movea.l Frame.Segments(a4), a5
	move.l a5, d0
	beq.w bad
	cmpa.l #0, a3
	bne.w libraryHeader
	cmpi.w #1, Part.Kind(a5)
	bne.w bad
	move.l d7, d1
	lsl.l #2, d1
	addi.l #20, d1  ; header, names terminator, range and table
	bra.w measuredHeader
libraryHeader
	moveq #0, d1
measuredHeader
	moveq #0, d6
segment
	movea.l a5, a6
	moveq #0, d2
	move.w Part.Kind(a6), d2
	beq.w bad
	cmpi.w #3, d2
	bhi.w bad
	move.l Part.Size(a6), d3
	addi.l #3, d3
	bcs.w bad
	lsr.l #2, d3
	cmpi.l #$3fffffff, d3
	bhi.w bad
	cmpa.l #1, a3
	bne.w sizeValid
	cmpi.l #$ffff, d3
	bhi.w bad
sizeValid
	move.l Part.Used(a6), d4
	cmpi.w #3, d2
	beq.w bss
	cmp.l Part.Size(a6), d4
	bhi.w bad
	cmpa.l #0, a3
	beq.w executablePayload
	cmp.l Part.Size(a6), d4
	bne.w bad
	tst.l d4
	beq.w payload
executablePayload
	tst.l d4
	beq.w payload  ; retained archive units can contain empty initialized parts
	tst.l Part.Data(a6)
	beq.w bad
	addi.l #3, d4
	bcs.w bad
	andi.l #$fffffffc, d4
	bra.w payload
bss
	tst.l d4
	bne.w bad
	tst.l Part.Data(a6)
	bne.w bad
	moveq #0, d4
payload
	add.l d4, d1
	bcs.w bad
	addi.l #12, d1  ; kind, payload size, end marker
	bcs.w bad
	move.l Part.FixupCount(a6), d5
	beq.w next
	cmpi.w #3, d2
	beq.w bad
	move.l Part.Used(a6), d0
	lsr.l #2, d0
	cmp.l d0, d5
	bhi.w bad  ; one absolute fixup per initialized longword at most
	movea.l Part.Fixups(a6), a0
	move.l a0, d0
	beq.w bad
	moveq #0, d2
	moveq #0, d3
fixup
	move.l Reloc.Target(a0), d4
	cmp.l d7, d4
	bhs.w bad
	move.l Reloc.Offset(a0), d4
	move.l Part.Used(a6), d0
	cmpi.l #4, d0
	blo.w bad
	subq.l #4, d0
	cmp.l d0, d4
	bhi.w bad
	tst.l d2
	beq.w firstOffset
	cmp.l d3, d4
	bls.w bad
firstOffset
	move.l d4, d3
	moveq #1, d2
	adda.l #FIXUP_BYTES, a0
	subq.l #1, d5
	bne.w fixup
	move.l Part.FixupCount(a6), d4
	lsl.l #2, d4
	bcs.w bad
	add.l d4, d1
	bcs.w bad
	addi.l #8, d1  ; HUNK_RELOC32 and zero group terminator
	bcs.w bad
	moveq #0, d2
group
	move.l d2, d3
	bsr.w countTarget
	tst.l d0
	beq.w emptyGroup
	addq.l #8, d1  ; count and target index
	bcs.w bad
emptyGroup
	addq.l #1, d2
	cmp.l d7, d2
	blo.w group
next
	move.l Part.DebugBytes(a6), d4
	beq.w noAuxiliaryBlocks
	move.l d4, d0
	andi.l #3, d0
	bne.w bad
	move.l Part.DebugData(a6), d0
	beq.w bad
	btst #0, d0
	bne.w bad
	add.l d4, d0
	bcs.w bad
	add.l d4, d1
	bcs.w bad
noAuxiliaryBlocks
	adda.l #SEGMENT_BYTES, a5
	addq.l #1, d6
	cmp.l d7, d6
	blo.w segment
	moveq #STATUS_OK, d0
	rts
bad
	moveq #STATUS_BAD, d0
	rts
	.bend  ; measure

; A6=source segment, D3=target index. Return D0=count, preserving D1-D7.
countTarget	.block
	move.l d4, -(sp)
	movea.l Part.Fixups(a6), a0
	move.l Part.FixupCount(a6), d0
	moveq #0, d4
loop
	tst.l d0
	beq.w done
	cmp.l Reloc.Target(a0), d3
	bne.w skip
	addq.l #1, d4
skip
	adda.l #FIXUP_BYTES, a0
	subq.l #1, d0
	bra.w loop
done
	move.l d4, d0
	move.l (sp)+, d4
	rts
	.bend  ; countTarget

	.endsection
.endif
	.endmodule
