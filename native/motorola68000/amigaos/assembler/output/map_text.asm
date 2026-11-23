; Text only over completed geometry and output-symbol views.
; @opforge-owner: opforge.assembler.output.map_text
	.module opforge.assembler.output.map_text
	.cpu 68020
	.use opforge.platform.memory as memory
	.use opforge.assembler.output.numbers as numbers
	.use opforge.assembler.output.ordinal_sort as ordinalSort
	.include "../../debug/memory_telemetry.i"
	.pub
REGION = 0
SECTION = 1
SYMBOL = 2
NONE = 0
ALL = 1
PUBLIC = 2
NO_REGION = $ffffffff
NAME_BYTES = 255
MIN_CAPACITY = 2*NAME_BYTES+64
ITEM = 0
END = 1
INVALID = 2
STORAGE = 2
Row	.struct
NameBytes	.long ?
Value	.long ?  ; region start, section base, or completed symbol value
End	.long ?
UsedHigh	.long ?
UsedLow	.long ?
FreeHigh	.long ?
FreeLow	.long ?
Align	.long ?
Size	.long ?
BaseSet	.long ?
Kind	.long ?  ; section1=code,2=data,3=bss
Region	.long ?  ; section region ordinal or NO_REGION
Visibility	.long ?  ; symbol0=private,1=public
.endstruct
ROW_BYTES = Row.Visibility+4
Frame	.struct
Context	.long ?
Read	.long ?
RegionCount	.long ?
SectionCount	.long ?
SymbolCount	.long ?
Mode	.long ?
Buffer	.long ?
Capacity	.long ?
Order	.res memory.Block.Used+4
Counts	.res 3*4
Bases	.res 3*4
Group	.long ?
Index	.long ?
Phase	.long ?
Valid	.long ?
Cursor	.long ?
RowA	.res ROW_BYTES
RowB	.res ROW_BYTES
NameA	.res NAME_BYTES+1
NameB	.res NAME_BYTES+1
.endstruct
FRAME_BYTES = Frame.NameB+NAME_BYTES+1
MAGIC = $4d415031
	.section code, kind=code
; A0=Frame. Borrowed completed views stay fixed through END. Read callback:
; A0=Context,D0=group,D1=ordinal,A1=Row,A2=name destination,D2=NAME_BYTES.
; Buffer must be disjoint from Frame and input views. Callback copies fixed
; facts/name bytes, returns D0/status, preserves others.
; It may use expiring leases internally; no lease survives the call. Symbol
; values are already placed, and visibility is independent of import eligibility.
; D0/CCR=0 success,1 invalid,2 storage; other registers preserved.
begin	.block
	movem.l d1-d7/a0-a6, -(sp)
	movea.l a0, a5
	clr.l Frame.Valid(a5)
	tst.l Frame.Read(a5)
	beq.w bad
	cmpi.l #PUBLIC, Frame.Mode(a5)
	bhi.w bad
	cmpi.l #MIN_CAPACITY, Frame.Capacity(a5)
	blo.w bad
	move.l Frame.Buffer(a5), d0
	beq.w bad
	add.l Frame.Capacity(a5), d0
	bcs.w bad
	move.l Frame.RegionCount(a5), d3
	add.l Frame.SectionCount(a5), d3
	bcs.w bad
	tst.l Frame.Mode(a5)
	beq.w measured
	add.l Frame.SymbolCount(a5), d3
	bcs.w bad
measured
	cmpi.l #memory.LIMIT/4, d3
	bhi.w noSpace
	lsl.l #2, d3
	lea Frame.Order(a5), a0
	move.l d3, d0
	jsr memory.reserve
	bne.w noSpace
	move.l d3, memory.Block.Used(a0)
	clr.l Frame.Group(a5)
	movea.l memory.Block.Pointer(a0), a4
	moveq #0, d7
group
	move.l Frame.Group(a5), d0
	lsl.l #2, d0
	move.l d7, Frame.Bases(a5, d0.l)
	move.l Frame.RegionCount(a5, d0.l), d6
	cmpi.l #SYMBOL, Frame.Group(a5)
	bne.w build
	tst.l Frame.Mode(a5)
	bne.w build
	moveq #0, d6
build
	moveq #0, d5
	moveq #0, d4
row
	cmp.l d6, d5
	bhs.w built
	move.l d5, d1
	moveq #0, d2
	bsr.w read
	bne.w bad
	cmpi.l #SECTION, Frame.Group(a5)
	bne.w symbolPolicy
	cmpi.l #1, Frame.RowA+Row.Kind(a5)
	blo.w bad
	cmpi.l #3, Frame.RowA+Row.Kind(a5)
	bhi.w bad
	move.l Frame.RowA+Row.Region(a5), d0
	cmpi.l #NO_REGION, d0
	beq.w store
	cmp.l Frame.RegionCount(a5), d0
	bhs.w bad
	bra.w store
symbolPolicy
	cmpi.l #SYMBOL, Frame.Group(a5)
	bne.w store
	cmpi.l #1, Frame.RowA+Row.Visibility(a5)
	bhi.w bad
	cmpi.l #PUBLIC, Frame.Mode(a5)
	bne.w store
	tst.l Frame.RowA+Row.Visibility(a5)
	beq.w advance
store
	move.l d5, (a4)+
	addq.l #1, d4
advance
	addq.l #1, d5
	bra.w row
built
	move.l Frame.Group(a5), d0
	lsl.l #2, d0
	move.l d4, Frame.Counts(a5, d0.l)
	add.l d4, d7
	addq.l #1, Frame.Group(a5)
	cmpi.l #3, Frame.Group(a5)
	blo.w group
	clr.l Frame.Group(a5)
sortGroup
	bsr.w sort
	bne.w bad
	addq.l #1, Frame.Group(a5)
	cmpi.l #3, Frame.Group(a5)
	blo.w sortGroup
	clr.l Frame.Group(a5)
	clr.l Frame.Index(a5)
	clr.l Frame.Phase(a5)
	move.l #MAGIC, Frame.Valid(a5)
	moveq #0, d0
	bra.w done
noSpace
	moveq #STORAGE, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d7/a0-a6
	tst.l d0
	rts
	.bend  ; begin

; Same generator ABI as output.io: D0=ITEM/END/INVALID,A0=data,D1=bytes.
; Next invalidates the previous buffer view. Other registers preserved.
next	.block
	movem.l d2-d7/a1-a6, -(sp)
	movea.l a0, a5
	cmpi.l #MAGIC, Frame.Valid(a5)
	bne.w bad
	move.l Frame.Buffer(a5), Frame.Cursor(a5)
	cmpi.l #6, Frame.Phase(a5)
	bhs.w finished
	btst #0, Frame.Phase+3(a5)
	bne.w row
	move.l Frame.Phase(a5), d0
	lsr.l #1, d0
	lsl.l #2, d0
	lea Headers(pc), a0
	movea.l 0(a0, d0.l), a0
	bsr.w text
	addq.l #1, Frame.Phase(a5)
	bra.w publish
row
	move.l Frame.Group(a5), d0
	lsl.l #2, d0
	move.l Frame.Index(a5), d1
	cmp.l Frame.Counts(a5, d0.l), d1
	bhs.w nextGroup
	add.l Frame.Bases(a5, d0.l), d1
	lsl.l #2, d1
	movea.l Frame.Order+memory.Block.Pointer(a5), a0
	move.l 0(a0, d1.l), d1
	moveq #0, d2
	bsr.w read
	bne.w bad
	lea Frame.NameA(a5), a0
	move.l Frame.RowA+Row.NameBytes(a5), d0
	bsr.w bytes
	bsr.w space
	move.l Frame.RowA+Row.Value(a5), d0
	cmpi.l #SECTION, Frame.Group(a5)
	bne.w value
	tst.l Frame.RowA+Row.BaseSet(a5)
	bne.w value
	lea Unplaced(pc), a0
	bsr.w text
	bra.w sectionSize
value
	bsr.w address
	bne.w bad
	cmpi.l #SECTION, Frame.Group(a5)
	beq.w sectionSize
	cmpi.l #SYMBOL, Frame.Group(a5)
	beq.w symbolVisibility
	bsr.w space
	move.l Frame.RowA+Row.End(a5), d0
	bsr.w address
	bne.w bad
	bsr.w space
	move.l Frame.RowA+Row.UsedHigh(a5), d0
	move.l Frame.RowA+Row.UsedLow(a5), d1
	bsr.w decimal
	bne.w bad
	bsr.w space
	move.l Frame.RowA+Row.FreeHigh(a5), d0
	move.l Frame.RowA+Row.FreeLow(a5), d1
	bsr.w decimal
	bne.w bad
	bsr.w space
	move.l Frame.RowA+Row.Align(a5), d1
	moveq #0, d0
	bsr.w decimal
	bne.w bad
	bra.w line
sectionSize
	bsr.w space
	move.l Frame.RowA+Row.Size(a5), d1
	moveq #0, d0
	bsr.w decimal
	bne.w bad
	bsr.w space
	move.l Frame.RowA+Row.Kind(a5), d0
	subq.l #1, d0
	lsl.l #2, d0
	lea Kinds(pc), a0
	movea.l 0(a0, d0.l), a0
	bsr.w text
	bsr.w space
	move.l Frame.RowA+Row.Region(a5), d1
	cmpi.l #NO_REGION, d1
	beq.w absentRegion
	move.l Frame.Group(a5), -(sp)
	clr.l Frame.Group(a5)
	moveq #1, d2
	bsr.w read
	move.l (sp)+, Frame.Group(a5)
	tst.l d0
	bne.w bad
	lea Frame.NameB(a5), a0
	move.l Frame.RowB+Row.NameBytes(a5), d0
	bsr.w bytes
	bra.w line
absentRegion
	lea NoRegion(pc), a0
	bsr.w text
	bra.w line
symbolVisibility
	bsr.w space
	lea PrivateWord(pc), a0
	tst.l Frame.RowA+Row.Visibility(a5)
	beq.w visibilityReady
	lea PublicWord(pc), a0
visibilityReady
	bsr.w text
line
	moveq #10, d0
	bsr.w character
	addq.l #1, Frame.Index(a5)
publish
	move.l Frame.Cursor(a5), d1
	sub.l Frame.Buffer(a5), d1
	movea.l Frame.Buffer(a5), a0
	moveq #ITEM, d0
	bra.w done
nextGroup
	addq.l #1, Frame.Phase(a5)
	addq.l #1, Frame.Group(a5)
	clr.l Frame.Index(a5)
	cmpi.l #SYMBOL, Frame.Group(a5)
	bne.w resume
	tst.l Frame.Mode(a5)
	bne.w resume
	move.l #6, Frame.Phase(a5)
resume
	; Skip empty row groups without emitting an empty chunk.
	movea.l a5, a0
	movem.l (sp)+, d2-d7/a1-a6
	bra.w next
finished
	moveq #END, d0
	moveq #0, d1
	bra.w done
bad
	moveq #INVALID, d0
	moveq #0, d1
done
	movem.l (sp)+, d2-d7/a1-a6
	tst.l d0
	rts
	.bend  ; next

; A0=Frame. Release formatter workspace only; borrowed views/buffer survive.
; All registers and caller D0/CCR preserved.
release	.block
	move.w ccr, -(sp)
	move.l a0, -(sp)
	lea Frame.Order(a0), a0
	jsr memory.release
	movea.l (sp)+, a0
	clr.l Frame.Order+memory.Block.Used(a0)
	clr.l Frame.Valid(a0)
	move.w (sp)+, ccr
	rts
	.bend  ; release
	.priv
; A5=Frame,D1=ordinal,D2=side0/1. Preserve all except D0/status.
read	.block
	movem.l d1-d3/a0-a3, -(sp)
	movea.l Frame.Context(a5), a0
	lea Frame.RowA(a5), a1
	lea Frame.NameA(a5), a2
	tst.l d2
	beq.w selected
	lea Frame.RowB(a5), a1
	lea Frame.NameB(a5), a2
selected
	.MEMORY_WORK #1, #1
	clr.l Row.NameBytes(a1)
	move.l Frame.Group(a5), d0
	move.l #NAME_BYTES, d2
	movea.l Frame.Read(a5), a3
	jsr (a3)
	tst.l d0
	bne.w bad
	tst.l Row.NameBytes(a1)
	beq.w bad
	cmpi.l #NAME_BYTES, Row.NameBytes(a1)
	bhi.w bad
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d3/a0-a3
	tst.l d0
	rts
	.bend  ; read

sort	.block
	movem.l d1/a0-a2, -(sp)
	move.l Frame.Group(a5), d0
	lsl.l #2, d0
	move.l Frame.Bases(a5, d0.l), d1
	lsl.l #2, d1
	movea.l Frame.Order+memory.Block.Pointer(a5), a0
	adda.l d1, a0
	move.l Frame.Counts(a5, d0.l), d0
	lea compareGroup(pc), a1
	movea.l a5, a2
	jsr ordinalSort.sort
	movem.l (sp)+, d1/a0-a2
	rts
	.bend  ; sort

; A0=Frame, D1/D2=producer ordinals. D0/status,D3=ordering (-1/0/1).
compareGroup	.block
	movem.l d1-d2/d4-d7/a0-a2/a5, -(sp)
	movea.l a0, a5
	move.l d1, d6
	move.l d2, d7
	moveq #0, d2
	bsr.w read
	bne.w bad
	move.l d7, d1
	moveq #1, d2
	bsr.w read
	bne.w bad
	lea Frame.NameA(a5), a0
	lea Frame.NameB(a5), a1
	move.l Frame.RowA+Row.NameBytes(a5), d4
	move.l Frame.RowB+Row.NameBytes(a5), d5
next
	tst.l d4
	beq.w firstEnd
	tst.l d5
	beq.w greater
	moveq #0, d1
	move.b (a0)+, d1
	moveq #0, d2
	move.b (a1)+, d2
	cmpi.l #SYMBOL, Frame.Group(a5)
	bne.w folded
	bsr.w fold
	exg d1, d2
	bsr.w fold
	exg d1, d2
folded
	cmp.l d2, d1
	blo.w less
	bhi.w greater
	subq.l #1, d4
	subq.l #1, d5
	bra.w next
firstEnd
	tst.l d5
	bne.w less
	cmp.l d7, d6
	blo.w less
	bhi.w greater
	moveq #0, d3
	bra.w good
less
	moveq #-1, d3
	bra.w good
greater
	moveq #1, d3
good
	moveq #0, d0
	bra.w done
bad
	moveq #1, d0
done
	movem.l (sp)+, d1-d2/d4-d7/a0-a2/a5
	tst.l d0
	rts
	.bend  ; compareGroup
fold	.block
	cmpi.b #'A', d1
	blo.w done
	cmpi.b #'Z', d1
	bhi.w done
	addi.b #32, d1
done
	rts
	.bend  ; fold

; All text writes fit MIN_CAPACITY after bounded name/scalar validation.
text	.block
	movea.l Frame.Cursor(a5), a1
next
	move.b (a0)+, d0
	beq.w done
	move.b d0, (a1)+
	bra.w next
done
	move.l a1, Frame.Cursor(a5)
	rts
	.bend  ; text
bytes	.block
	movea.l Frame.Cursor(a5), a1
	tst.l d0
	beq.w done
next
	move.b (a0)+, (a1)+
	subq.l #1, d0
	bne.w next
done
	move.l a1, Frame.Cursor(a5)
	rts
	.bend  ; bytes
space	.block
	moveq #' ', d0
	bra.w character
	.bend  ; space
character	.block
	movea.l Frame.Cursor(a5), a1
	move.b d0, (a1)+
	move.l a1, Frame.Cursor(a5)
	rts
	.bend  ; character
address	.block
	movea.l Frame.Cursor(a5), a0
	moveq #numbers.ADDRESS_BYTES, d1
	jsr numbers.address
	add.l d1, Frame.Cursor(a5)
	tst.l d0
	rts
	.bend  ; address
decimal	.block
	movea.l Frame.Cursor(a5), a0
	moveq #numbers.DECIMAL_BYTES, d2
	jsr numbers.decimal
	add.l d1, Frame.Cursor(a5)
	tst.l d0
	rts
	.bend  ; decimal
Headers	.long RegionHeader, SectionHeader, SymbolHeader
Kinds	.long CodeWord, DataWord, BssWord
RegionHeader	.byte "Regions", 10, "name start end used free align", 10, 0
SectionHeader	.byte 10, "Sections", 10, "name base size kind region", 10, 0
SymbolHeader	.byte 10, "Symbols", 10, "name value visibility", 10, 0
Unplaced	.byte "----", 0
NoRegion	.byte "-", 0
CodeWord	.byte "code", 0
DataWord	.byte "data", 0
BssWord	.byte "bss", 0
PublicWord	.byte "public", 0
PrivateWord	.byte "private", 0
	.align 2
	.endsection
	.endmodule
