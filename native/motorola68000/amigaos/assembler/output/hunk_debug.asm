; Opt-in Hunk symbols and LINE records over borrowed, caller-owned names.
; @opforge-owner: opforge.assembler.output.hunk_debug
	.module opforge.assembler.output.hunk_debug
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.output.ordinal_sort as ordering
	.pub
Row	.struct
Slot	.long ?
Name	.long ?
NameBytes	.long ?
Line	.long ?  ; zero=symbol; otherwise physical source line
Offset	.long ?
	.endstruct
ROW_BYTES = Row.Offset+4
	.priv
Context	.struct
Scratch	.long ?
ScratchCapacity	.long ?
ScratchUsed	.long ?
Rows	.long ?
Destination	.long ?
Slot	.long ?
Mode	.long ?
Count	.long ?
OriginalUsed	.long ?
Total	.long ?
	.endstruct
CONTEXT_BYTES = Context.Total+4
MODE_LINE = $12
MODE_FULL = $22
	.pub
.ifdef OPFORGE_LINK_HUNK_SERVICES
	.priv
	.linklib "../../opforge-hunk.lib", appendFromArchive=opforge.assembler.output.hunk_debug.append
	.linklib "../../opforge-hunk.lib", encodeFromArchive=opforge.assembler.output.hunk_debug.encode
	.linklib "../../opforge-hunk.lib", compareRowsFromArchive=opforge.assembler.output.hunk_debug.compareRows
	.section code, kind=code
	.pub
; The dispatch entries form one public veneer table with ordinary fragment addresses.
append
	jmp appendFromArchive
encode
	jmp encodeFromArchive
compareRows
	jmp compareRowsFromArchive
	.endsection
.else
.ifdef OPFORGE_BUILD_HUNK_LIBRARY
	.section hunk_debug_code, kind=code
.else
	.section code, kind=code
.endif
	.pub
; A0=rows Block,A1=borrowed name,D0=slot,D1=name bytes,D2=line,D3=offset.
; Append one row. D0/CCR=0 or 1; other registers preserved. Names must remain
; immutable and alive until encode completes. Failure leaves Used unchanged.
append	.block
	movem.l d1-d4/a0-a2, -(sp)
	move.l d0, d4
	tst.l d1
	beq.w bad
	move.l a1, d0
	beq.w bad
	add.l d1, d0
	bcs.w bad
	move.l d1, d0
	addq.l #4, d0  ; null terminator plus rounding
	bcs.w bad
	move.l memory.Block.Used(a0), d0
	addi.l #ROW_BYTES, d0
	bcs.w bad
	jsr memory.reserve
	bne.w done
	movea.l memory.Block.Pointer(a0), a2
	adda.l memory.Block.Used(a0), a2
	move.l d4, Row.Slot(a2)
	move.l a1, Row.Name(a2)
	move.l d1, Row.NameBytes(a2)
	move.l d2, Row.Line(a2)
	move.l d3, Row.Offset(a2)
	addi.l #ROW_BYTES, memory.Block.Used(a0)
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d4/a0-a2
	tst.l d0
	rts
	.bend  ; append

; A0=rows Block,A1=destination Block,D0=slot,D1=$12 LINE or $22 FULL.
; Append encoded records for this slot. D0/CCR=0 or 1; others preserved.
; Rows, borrowed names and destination storage must not alias.
; No matching rows allocates nothing. Temporary ordinals are released on every
; path. Failure rolls destination Used back; existing bytes remain intact.
encode	.block
	movem.l d1-d7/a0-a6, -(sp)
	lea -CONTEXT_BYTES(sp), sp
	movea.l sp, a6
	clr.l Context.Scratch+memory.Block.Pointer(a6)
	clr.l Context.Scratch+memory.Block.Capacity(a6)
	clr.l Context.Scratch+memory.Block.Used(a6)
	move.l a0, Context.Rows(a6)
	move.l a1, Context.Destination(a6)
	move.l d0, Context.Slot(a6)
	move.l d1, Context.Mode(a6)
	move.l memory.Block.Used(a1), Context.OriginalUsed(a6)
	clr.l Context.Count(a6)
	cmpi.l #MODE_LINE, d1
	beq.w modeGood
	cmpi.l #MODE_FULL, d1
	bne.w bad
modeGood
	move.l memory.Block.Used(a0), d7
	beq.w good
	cmpi.l #memory.LIMIT, d7
	bhi.w bad
	cmp.l memory.Block.Capacity(a0), d7
	bhi.w bad
	movea.l memory.Block.Pointer(a0), a2
	move.l a2, d0
	beq.w bad
	add.l d7, d0
	bcs.w bad
count
	cmpi.l #ROW_BYTES, d7
	blo.w bad
	bsr.w selected
	bne.w countNext
	bsr.w nameBytes
	bne.w bad
	addq.l #1, Context.Count(a6)
countNext
	adda.l #ROW_BYTES, a2
	subi.l #ROW_BYTES, d7
	bne.w count
	move.l Context.Count(a6), d0
	beq.w good
	lsl.l #2, d0
	lea Context.Scratch(a6), a0
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a3
	movea.l Context.Rows(a6), a0
	movea.l memory.Block.Pointer(a0), a2
	move.l memory.Block.Used(a0), d7
fill
	bsr.w selected
	bne.w fillNext
	move.l a2, (a3)+
fillNext
	adda.l #ROW_BYTES, a2
	subi.l #ROW_BYTES, d7
	bne.w fill
	movea.l Context.Scratch+memory.Block.Pointer(a6), a0
	move.l Context.Count(a6), d0
	lea compareRows(pc), a1
	jsr ordering.sort
	bne.w bad
	; Measure all bytes before reserving destination storage.
	clr.l Context.Total(a6)
	movea.l Context.Scratch+memory.Block.Pointer(a6), a3
	move.l Context.Count(a6), d7
	suba.l a4, a4  ; previous row, or zero
measure
	movea.l (a3)+, a2
	bsr.w nameBytes
	bne.w bad
	tst.l Row.Line(a2)
	bne.w measureLine
	addq.l #8, d1  ; name count and symbol offset
	bcs.w bad
	move.l a4, d0
	bne.w measured
	addq.l #8, d1  ; HUNK_SYMBOL and terminating zero
	bcs.w bad
	bra.w measured
measureLine
	move.l d1, d5
	moveq #8, d1  ; line and offset
	move.l a4, d0
	beq.w newFile
	tst.l Row.Line(a4)
	beq.w newFile
	move.l a4, d1
	move.l a2, d2
	bsr.w compareNames
	tst.l d3
	bne.w newFile
	moveq #8, d1
	bra.w measured
newFile
	moveq #8, d1
	add.l d5, d1
	bcs.w bad
	addi.l #20, d1  ; DEBUG, body size, base, LINE, name count
	bcs.w bad
measured
	add.l d1, Context.Total(a6)
	bcs.w bad
	movea.l a2, a4
	subq.l #1, d7
	bne.w measure
	movea.l Context.Destination(a6), a0
	move.l Context.OriginalUsed(a6), d0
	add.l Context.Total(a6), d0
	bcs.w bad
	jsr memory.reserve
	bne.w bad
	movea.l memory.Block.Pointer(a0), a5
	adda.l Context.OriginalUsed(a6), a5
	movea.l Context.Scratch+memory.Block.Pointer(a6), a3
	move.l Context.Count(a6), d7
	suba.l a4, a4
	; Symbols sort before all LINE rows; terminate their block at the transition.
write
	movea.l (a3)+, a2
	tst.l Row.Line(a2)
	bne.w writeLine
	move.l a4, d0
	bne.w symbol
	move.l #$3f0, (a5)+
symbol
	bsr.w writeName
	move.l Row.Offset(a2), (a5)+
	bra.w written
writeLine
	move.l a4, d0
	beq.w fileHeader
	tst.l Row.Line(a4)
	bne.w checkFile
	clr.l (a5)+  ; HUNK_SYMBOL terminator
	bra.w fileHeader
checkFile
	move.l a4, d1
	move.l a2, d2
	bsr.w compareNames
	tst.l d3
	beq.w linePair
fileHeader
	; Count the contiguous equal-file rows, preserving producer order.
	moveq #1, d6
	movea.l a3, a1
	move.l d7, d4
	subq.l #1, d4
fileCount
	tst.l d4
	beq.w counted
	move.l (a1)+, d1
	move.l a2, d2
	bsr.w compareNames
	tst.l d3
	bne.w counted
	addq.l #1, d6
	subq.l #1, d4
	bra.w fileCount
counted
	bsr.w nameBytes
	lsr.l #2, d1
	move.l #$3f1, (a5)+
	move.l d6, d0
	add.l d0, d0
	add.l d1, d0
	addq.l #3, d0
	move.l d0, (a5)+
	clr.l (a5)+
	move.l #$4c494e45, (a5)+
	bsr.w writeName
linePair
	move.l Row.Line(a2), (a5)+
	move.l Row.Offset(a2), (a5)+
written
	movea.l a2, a4
	subq.l #1, d7
	bne.w write
	tst.l Row.Line(a4)
	bne.w publish
	clr.l (a5)+
publish
	movea.l Context.Destination(a6), a0
	move.l Context.OriginalUsed(a6), d0
	add.l Context.Total(a6), d0
	move.l d0, memory.Block.Used(a0)
good
	moveq #0, d7
	bra.w cleanup
bad
	moveq #1, d7
cleanup
	lea Context.Scratch(a6), a0
	jsr memory.release
	move.l d7, d0
	lea CONTEXT_BYTES(sp), sp
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; encode
	.priv

; A2=row,A6=context. D0/CCR=0 when selected; no other registers changed.
selected	.block
	move.l Row.Slot(a2), d0
	cmp.l Context.Slot(a6), d0
	bne.w no
	tst.l Row.Line(a2)
	bne.w yes
	cmpi.l #MODE_FULL, Context.Mode(a6)
	bne.w no
yes
	moveq #0, d0
	rts
no
	moveq #1, d0
	rts
	.bend  ; selected

; A2=row. D1=padded name bytes including a null; D0/CCR=status.
nameBytes	.block
	move.l Row.NameBytes(a2), d1
	beq.w bad
	move.l Row.Name(a2), d0
	beq.w bad
	add.l d1, d0
	bcs.w bad
	addq.l #4, d1
	bcs.w bad
	andi.l #$fffffffc, d1
	moveq #0, d0
	rts
bad
	moveq #1, d0
	rts
	.bend  ; nameBytes

; A2=row,A5=output. Emit name count, bytes and zero padding. Names validated.
; Clobbers D0-D2/A0. Advances A5.
writeName	.block
	bsr.w nameBytes
	move.l d1, d0
	lsr.l #2, d0
	move.l d0, (a5)+
	move.l Row.NameBytes(a2), d2
	sub.l d2, d1
	movea.l Row.Name(a2), a0
copy
	move.b (a0)+, (a5)+
	subq.l #1, d2
	bne.w copy
zero
	clr.b (a5)+
	subq.l #1, d1
	bne.w zero
	rts
	.bend  ; writeName

; Sort callback: row pointers in D1/D2; symbols first, exact names then original
; row address. Address tie-break preserves producer order for equal file paths.
	.pub
compareRows	.block
	movem.l d1-d2/a1-a2, -(sp)
	movea.l d1, a1
	movea.l d2, a2
	tst.l Row.Line(a1)
	beq.w firstSymbol
	tst.l Row.Line(a2)
	beq.w greater
	bra.w names
firstSymbol
	tst.l Row.Line(a2)
	bne.w less
names
	bsr.w compareNames
	tst.l d3
	bne.w good
	cmp.l d2, d1
	blo.w less
	bhi.w greater
	bra.w good
less
	moveq #-1, d3
	bra.w good
greater
	moveq #1, d3
good
	moveq #0, d0
	movem.l (sp)+, d1-d2/a1-a2
	rts
	.bend  ; compareRows
	.priv

; D1/D2=row pointers. D3=unsigned lexicographic name comparison; others preserved.
compareNames	.block
	movem.l d0-d2/d4-d5/a0-a1, -(sp)
	movea.l d1, a0
	movea.l d2, a1
	move.l Row.NameBytes(a0), d4
	move.l Row.NameBytes(a1), d5
	movea.l Row.Name(a0), a0
	movea.l Row.Name(a1), a1
next
	tst.l d4
	beq.w firstEnd
	tst.l d5
	beq.w greater
	moveq #0, d0
	moveq #0, d1
	move.b (a0)+, d0
	move.b (a1)+, d1
	cmp.l d1, d0
	blo.w less
	bhi.w greater
	subq.l #1, d4
	subq.l #1, d5
	bra.w next
firstEnd
	tst.l d5
	bne.w less
	moveq #0, d3
	bra.w done
less
	moveq #-1, d3
	bra.w done
greater
	moveq #1, d3
done
	movem.l (sp)+, d0-d2/d4-d5/a0-a1
	rts
	.bend  ; compareNames
	.endsection
.endif
	.endmodule
