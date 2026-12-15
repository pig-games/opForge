; Bounded HUNK_INDEX over borrowed section and export names.
; @opforge-owner: opforge.assembler.output.hunk_library
	.module opforge.assembler.output.hunk_library
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.output.hunk_image as hunk
	.use opforge.assembler.output.hunk_debug as debug
	.use opforge.assembler.output.ordinal_sort as ordering
	.priv
Context	.struct
Strings	.res memory.Block.Used+4
Records	.res memory.Block.Used+4
Ordinals	.res memory.Block.Used+4
Alias	.res memory.Block.Used+4
RowCount	.long ?
Destination	.long ?
Source	.long ?
Rows	.long ?
Views	.long ?
Unit	.long ?
UnitBytes	.long ?
Count	.long ?
RowBytes	.long ?
Slot	.long ?
Part	.long ?
Definitions	.long ?
Split	.long ?
Extras	.long ?
Refs	.long ?
BodyBytes	.long ?
Total	.long ?
	.endstruct
CONTEXT_BYTES = Context.Total+4
	.section code, kind=code
	.pub
; A0=destination Block,A1=validated hunk.Frame,A2=sorted export rows Block,
; A3=array of {name pointer,name byte length},A4=unit basename,D1=unit bytes.
; D2=0 for one unit, 1 for per-section members; A5=scratch Block for HUNK_EXT.
; Split mode updates the caller-owned parts and fixups after validating geometry.
; Rows use debug.Row; Slot is emitted part ordinal, Line must be zero. Caller
; supplies unique section names and globally unique exports. Rows may be unsorted;
; a temporary pointer array orders exact names without changing caller rows.
; Names and records must not alias destination. Appends complete HUNK_INDEX;
; failure leaves Used unchanged. D0/CCR=0 success or 1 failure; others preserved.
build	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -CONTEXT_BYTES(sp), sp
	movea.l sp, a6
	move.l a0, Context.Destination(a6)
	move.l a1, Context.Source(a6)
	move.l a2, Context.Rows(a6)
	move.l a3, Context.Views(a6)
	move.l a4, Context.Unit(a6)
	move.l d1, Context.UnitBytes(a6)
	move.l d2, Context.Split(a6)
	move.l a5, Context.Extras(a6)
	clr.l Context.BodyBytes(a6)
	lea Context.Alias(a6), a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	lea Context.Strings(a6), a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	lea Context.Records(a6), a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	lea Context.Ordinals(a6), a0
	clr.l memory.Block.Pointer(a0)
	clr.l memory.Block.Capacity(a0)
	clr.l memory.Block.Used(a0)
	move.l hunk.Frame.Count(a1), d7
	beq.w bad
	cmpi.l #hunk.MAX_SEGMENTS, d7
	bhi.w bad
	move.l d7, Context.Count(a6)
	move.l hunk.Frame.Segments(a1), Context.Part(a6)
	tst.l Context.Split(a6)
	beq.w checkExportBlock
	movea.l a1, a0
	jsr hunk.validateLibrary
	bne.w bad
	clr.l memory.Block.Used(a5)
checkExportBlock
	move.l memory.Block.Used(a2), d0
	beq.w bad
	cmp.l memory.Block.Capacity(a2), d0
	bhi.w bad
	cmpi.l #memory.LIMIT, d0
	bhi.w bad
	move.l d0, Context.RowBytes(a6)
	movea.l memory.Block.Pointer(a2), a2
	move.l a2, d2
	beq.w bad
	add.l d0, d2
	bcs.w bad
	moveq #0, d6
checkRows
	cmpi.l #debug.ROW_BYTES, d0
	blo.w bad
	tst.l debug.Row.Line(a2)
	bne.w bad
	move.l debug.Row.Slot(a2), d2
	cmp.l d7, d2
	bhs.w bad
	move.l debug.Row.NameBytes(a2), d2
	beq.w bad
	cmpi.l #65534, d2
	bhi.w bad
	move.l debug.Row.Name(a2), d3
	beq.w bad
	add.l d2, d3
	bcs.w bad
	addq.l #1, d6
	adda.l #debug.ROW_BYTES, a2
	subi.l #debug.ROW_BYTES, d0
	bne.w checkRows
	cmpi.l #65535, d6
	bhi.w bad
	move.l d6, Context.RowCount(a6)
	move.l d6, d0
	lsl.l #2, d0
	lea Context.Ordinals(a6), a0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a3
	movea.l Context.Rows(a6), a0
	movea.l memory.Block.Pointer(a0), a2
	move.l d6, d0
fillOrdinals
	move.l a2, (a3)+
	adda.l #debug.ROW_BYTES, a2
	subq.l #1, d0
	bne.w fillOrdinals
	lea Context.Ordinals(a6), a0
	movea.l memory.Block.Pointer(a0), a0
	move.l d6, d0
	lea debug.compareRows, a1
	jsr ordering.sort
	bne.w bad
	; Reserve index records up front so the record cursor stays stable.
	mulu.l #6, d6
	move.l d7, d0
	mulu.l #10, d0
	add.l d6, d0
	addq.l #6, d0
	tst.l Context.Split(a6)
	beq.w reserveRecords
	move.l d7, d1
	mulu.l #12+2*hunk.MAX_SEGMENTS, d1  ; unit header, alias and reference words
	add.l d1, d0
reserveRecords
	lea Context.Records(a6), a0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a5
	lea Context.Strings(a6), a0
	moveq #16, d0
	move.l #65536, d1
	jsr memory.reserveBounded
	bne.w bad
	movea.l memory.Block.Pointer(a0), a1
	clr.b (a1)
	move.l #1, memory.Block.Used(a0)
	clr.l Context.Slot(a6)
	tst.l Context.Split(a6)
	bne.w section
	movea.l Context.Unit(a6), a1
	move.l Context.UnitBytes(a6), d1
	tst.l d1
	beq.w bad
	bsr.w intern
	bne.w bad
	move.w d2, (a5)+
	clr.w (a5)+
	move.w d7, (a5)+
section
	move.l Context.Slot(a6), d0
	lsl.l #3, d0
	movea.l Context.Views(a6), a0
	adda.l d0, a0
	movea.l (a0)+, a1
	move.l (a0)+, d1
	bsr.w intern
	bne.w bad
	tst.l Context.Split(a6)
	beq.w sectionRecord
	move.l Context.BodyBytes(a6), d0
	lsr.l #2, d0
	cmpi.l #65535, d0
	bhi.w bad
	move.w d2, (a5)+
	move.w d0, (a5)+
	move.w #1, (a5)+
sectionRecord
	move.w d2, (a5)+
	movea.l Context.Part(a6), a4
	move.l hunk.Part.Size(a4), d3
	move.l d3, d0
	addq.l #3, d0
	bcs.w bad
	lsr.l #2, d0
	cmpi.l #65535, d0
	bhi.w bad
	move.w d0, (a5)+
	moveq #0, d0
	move.w hunk.Part.Kind(a4), d0
	cmpi.w #1, d0
	blo.w bad
	cmpi.w #3, d0
	bhi.w bad
	cmpi.w #3, d0
	beq.w bss
	cmp.l hunk.Part.Used(a4), d3
	bne.w bad
	bra.w shapeGood
bss
	tst.l hunk.Part.Used(a4)
	bne.w bad
shapeGood
	tst.l hunk.Part.DebugBytes(a4)
	bne.w bad
	addi.w #$3e8, d0
	or.w hunk.Part.Reserved(a4), d0
	move.w d0, (a5)+
	move.l a5, Context.Refs(a6)
	clr.w (a5)+
	tst.l Context.Split(a6)
	beq.w definitions
	bsr.w memberReferences
	bne.w bad
definitions
	move.l a5, Context.Definitions(a6)
	clr.w (a5)+
	movea.l Context.Ordinals+memory.Block.Pointer(a6), a3
	move.l Context.RowCount(a6), d7
exports
	movea.l (a3)+, a2
	move.l debug.Row.Slot(a2), d0
	cmp.l Context.Slot(a6), d0
	bne.w nextExport
	move.l debug.Row.Offset(a2), d0
	cmpi.l #65535, d0
	bhi.w bad
	cmp.l d3, d0
	bhi.w bad
	movea.l debug.Row.Name(a2), a1
	move.l debug.Row.NameBytes(a2), d1
	beq.w bad
	bsr.w intern
	bne.w bad
	move.w d2, (a5)+
	move.w debug.Row.Offset+2(a2), (a5)+
	move.w #1, (a5)+
	movea.l Context.Definitions(a6), a0
	addq.w #1, (a0)
nextExport
	subq.l #1, d7
	bne.w exports
	tst.l Context.Split(a6)
	beq.w nextSection
	move.l Context.Slot(a6), d0
	bsr.w internAlias
	bne.w bad
	move.w d2, (a5)+
	clr.w (a5)+
	move.w #1, (a5)+
	movea.l Context.Definitions(a6), a0
	addq.w #1, (a0)
	bcs.w bad
nextSection
	addi.l #hunk.SEGMENT_BYTES, Context.Part(a6)
	addq.l #1, Context.Slot(a6)
	move.l Context.Slot(a6), d0
	cmp.l Context.Count(a6), d0
	blo.w section
	lea Context.Records(a6), a0
	move.l a5, d0
	sub.l memory.Block.Pointer(a0), d0
	move.l d0, memory.Block.Used(a0)
	lea Context.Strings(a6), a0
	move.l memory.Block.Used(a0), d1
	addq.l #1, d1
	andi.l #$fffffffe, d1
	cmpi.l #65535, d1
	bhi.w bad
	move.l d0, -(sp)
	move.l d1, -(sp)
	move.l d1, d0
	move.l #65536, d1
	jsr memory.reserveBounded
	move.l (sp)+, d1
	move.l (sp)+, d2
	tst.l d0
	bne.w bad
	move.l d2, d0
	move.l memory.Block.Used(a0), d2
	cmp.l d1, d2
	beq.w stringsPadded
	movea.l memory.Block.Pointer(a0), a1
	adda.l d2, a1
	clr.b (a1)
stringsPadded
	move.l d1, memory.Block.Used(a0)
	add.l d1, d0
	addi.l #13, d0  ; header, string-size word and longword rounding
	andi.l #$fffffffc, d0
	move.l d0, Context.Total(a6)
	movea.l Context.Destination(a6), a0
	add.l memory.Block.Used(a0), d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a5
	adda.l memory.Block.Used(a0), a5
	move.l #$3fb, (a5)+
	move.l Context.Total(a6), d0
	subq.l #8, d0
	lsr.l #2, d0
	move.l d0, (a5)+
	move.w d1, (a5)+
	lea Context.Strings(a6), a0
	bsr.w copyBlock
	lea Context.Records(a6), a0
	bsr.w copyBlock
	move.l Context.Total(a6), d0
	movea.l Context.Destination(a6), a0
	movea.l memory.Block.Pointer(a0), a1
	adda.l memory.Block.Used(a0), a1
	adda.l d0, a1
padding
	cmpa.l a1, a5
	beq.w publish
	clr.b (a5)+
	bra.w padding
publish
	add.l d0, memory.Block.Used(a0)
	tst.l Context.Split(a6)
	beq.w success
	; Relocation metadata grew independently of the payload. Publish pointers
	; only after its allocation has reached its final size.
	movea.l Context.Extras(a6), a0
	move.l memory.Block.Pointer(a0), d0
	movea.l Context.Source(a6), a0
	movea.l hunk.Frame.Segments(a0), a1
	move.l Context.Count(a6), d1
publishMember
	tst.l hunk.Part.DebugBytes(a1)
	beq.w nextMember
	add.l d0, hunk.Part.DebugData(a1)
nextMember
	adda.l #hunk.SEGMENT_BYTES, a1
	subq.l #1, d1
	bne.w publishMember
success
	moveq #0, d7
	bra.w cleanup
bad
	moveq #1, d7
cleanup
	lea Context.Alias(a6), a0
	jsr memory.release
	lea Context.Ordinals(a6), a0
	jsr memory.release
	lea Context.Strings(a6), a0
	jsr memory.release
	lea Context.Records(a6), a0
	jsr memory.release
	move.l d7, d0
	lea CONTEXT_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; build
	.priv

; A4=current part, A5=index cursor, A6=context. Advance A5 over references,
; attach external records, and keep the source member's own fixups at ordinal 0.
; D0/CCR=status; other registers preserved.
memberReferences	.block
	movem.l d1-d7/a0-a4, -(sp)
	movea.l Context.Extras(a6), a0
	move.l memory.Block.Used(a0), hunk.Part.DebugData(a4)
	moveq #0, d7
target
	cmp.l Context.Slot(a6), d7
	beq.w advance
	movea.l hunk.Part.Fixups(a4), a1
	move.l hunk.Part.FixupCount(a4), d4
	moveq #0, d6
count
	tst.l d4
	beq.w counted
	cmp.l hunk.Reloc.Target(a1), d7
	bne.w countNext
	addq.l #1, d6
countNext
	adda.w #hunk.FIXUP_BYTES, a1
	subq.l #1, d4
	bra.w count
counted
	tst.l d6
	beq.w advance
	move.l d7, d0
	bsr.w internAlias
	bne.w bad
	move.w d2, (a5)+
	move.l d1, d5
	addq.l #3, d5
	andi.l #$fffffffc, d5
	move.l d6, d0
	lsl.l #2, d0
	add.l d5, d0
	addi.l #16, d0  ; reference header and count, optional EXT tag, terminator
	movea.l Context.Extras(a6), a0
	add.l memory.Block.Used(a0), d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a2
	adda.l memory.Block.Used(a0), a2
	movea.l Context.Refs(a6), a3
	tst.w (a3)
	bne.w reference
	move.l #$3ef, (a2)+  ; HUNK_EXT
reference
	addq.w #1, (a3)
	move.l d5, d0
	lsr.l #2, d0
	ori.l #$81000000, d0  ; EXT_REF32
	move.l d0, (a2)+
	movea.l Context.Strings+memory.Block.Pointer(a6), a1
	adda.l d2, a1
	move.l d1, d3
	bsr.w copyName
	sub.l d1, d5
padName
	tst.l d5
	beq.w offsets
	clr.b (a2)+
	subq.l #1, d5
	bra.w padName
offsets
	move.l d6, (a2)+
	movea.l hunk.Part.Fixups(a4), a1
	move.l hunk.Part.FixupCount(a4), d4
offset
	cmp.l hunk.Reloc.Target(a1), d7
	bne.w offsetNext
	move.l hunk.Reloc.Offset(a1), (a2)+
offsetNext
	adda.w #hunk.FIXUP_BYTES, a1
	subq.l #1, d4
	bne.w offset
	move.l a2, d0
	sub.l memory.Block.Pointer(a0), d0
	move.l d0, memory.Block.Used(a0)
advance
	addq.l #1, d7
	cmp.l Context.Count(a6), d7
	blo.w target
	movea.l Context.Extras(a6), a0
	move.l memory.Block.Used(a0), d5
	movea.l Context.Refs(a6), a3
	tst.w (a3)
	beq.w local
	movea.l memory.Block.Pointer(a0), a2
	clr.l 0(a2, d5.l)
	addq.l #4, d5
	move.l d5, memory.Block.Used(a0)
local
	sub.l hunk.Part.DebugData(a4), d5
	move.l d5, hunk.Part.DebugBytes(a4)
	movea.l hunk.Part.Fixups(a4), a1
	movea.l a1, a2
	move.l hunk.Part.FixupCount(a4), d4
	move.l Context.Slot(a6), d7
	moveq #0, d6
compact
	tst.l d4
	beq.w measure
	cmp.l hunk.Reloc.Target(a1), d7
	bne.w compactNext
	clr.l (a2)+  ; target is the member's own section
	move.l hunk.Reloc.Offset(a1), (a2)+
	addq.l #1, d6
compactNext
	adda.w #hunk.FIXUP_BYTES, a1
	subq.l #1, d4
	bra.w compact
measure
	move.l d6, hunk.Part.FixupCount(a4)
	beq.w payload
	lsl.l #2, d6
	addi.l #16, d6  ; HUNK_RELOC32, count, ordinal, terminator
	add.l d6, d5
payload
	move.l hunk.Part.Used(a4), d0
	addq.l #3, d0
	andi.l #$fffffffc, d0
	addi.l #12, d0  ; kind, size and HUNK_END
	add.l d5, d0
	add.l d0, Context.BodyBytes(a6)
	bcs.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a4
	tst.l d0
	rts
	.bend  ; memberReferences

; D0=target ordinal, A6=context. Intern first public export + ':' + section.
; Returns length D1, offset D2 and status D0/CCR. Other registers preserved.
internAlias	.block
	movem.l d3-d5/a0-a4, -(sp)
	movea.l Context.Views(a6), a3
	lsl.l #3, d0
	adda.l d0, a3
	movea.l Context.Ordinals+memory.Block.Pointer(a6), a1
	movea.l (a1), a4
	move.l debug.Row.NameBytes(a4), d4
	move.l 4(a3), d5
	move.l d4, d0
	add.l d5, d0
	addq.l #1, d0
	cmpi.l #65534, d0
	bhi.w bad
	lea Context.Alias(a6), a0
	move.l #65536, d1
	jsr memory.reserveBounded
	bne.w bad
	movea.l memory.Block.Pointer(a0), a2
	movea.l debug.Row.Name(a4), a1
	move.l d4, d3
	bsr.w copyName
	move.b #':', (a2)+
	movea.l (a3), a1
	move.l d5, d3
	bsr.w copyName
	movea.l memory.Block.Pointer(a0), a1
	move.l a2, d1
	sub.l a1, d1
	bsr.w intern
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d5/a0-a4
	tst.l d0
	rts
	.bend  ; internAlias

; A1=input, A2=output, D3=byte count. Advances A1/A2 and consumes D3.
copyName	.block
	tst.l d3
	beq.w done
next
	move.b (a1)+, (a2)+
	subq.l #1, d3
	bne.w next
done
	rts
	.bend  ; copyName

; Intern exact bytes. A1=name,D1=length,A6=context; D2=16-bit offset.
; D0/CCR=status. Preserves D1,D3-D7/A1-A6. Rejects embedded NUL.
intern	.block
	movem.l d3-d6/a0/a2-a4, -(sp)
	cmpi.l #65534, d1
	bhi.w bad
	move.l a1, d0
	beq.w bad
	add.l d1, d0
	bcs.w bad
	movea.l a1, a2
	move.l d1, d3
validate
	tst.l d3
	beq.w validated
	tst.b (a2)+
	beq.w bad
	subq.l #1, d3
	bra.w validate
validated
	lea Context.Strings(a6), a0
	movea.l memory.Block.Pointer(a0), a3
	move.l memory.Block.Used(a0), d6
	moveq #0, d2
candidate
	movea.l a3, a4
	movea.l a1, a2
	move.l d1, d3
compare
	tst.l d3
	beq.w endName
	move.b (a4)+, d4
	beq.w different
	cmp.b (a2)+, d4
	bne.w different
	subq.l #1, d3
	bra.w compare
endName
	tst.b (a4)
	beq.w good
different
	moveq #0, d5
skip
	addq.l #1, d5
	tst.b (a3)+
	bne.w skip
	add.l d5, d2
	cmp.l d6, d2
	blo.w candidate
	move.l d6, d0
	add.l d1, d0
	addq.l #1, d0
	cmpi.l #65535, d0
	bhi.w bad
	move.l d0, d5
	move.l d1, -(sp)
	move.l #65536, d1
	jsr memory.reserveBounded
	move.l (sp)+, d1
	tst.l d0
	bne.w bad
	movea.l memory.Block.Pointer(a0), a3
	adda.l d6, a3
	move.l d5, memory.Block.Used(a0)
	movea.l a1, a2
	move.l d1, d3
append
	tst.l d3
	beq.w terminate
	move.b (a2)+, (a3)+
	subq.l #1, d3
	bra.w append
terminate
	clr.b (a3)
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d3-d6/a0/a2-a4
	tst.l d0
	rts
	.bend  ; intern

; A0=nonempty scratch Block,A5=destination. Advances A5; clobbers D2/A1.
copyBlock	.block
	movea.l memory.Block.Pointer(a0), a1
	move.l memory.Block.Used(a0), d2
copy
	move.b (a1)+, (a5)+
	subq.l #1, d2
	bne.w copy
	rts
	.bend  ; copyBlock
	.endsection
	.endmodule
